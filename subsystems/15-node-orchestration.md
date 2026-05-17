# 15 — Node orchestration

> Status: skeleton.

## Purpose

The "wiring" layer: how the node starts, how subsystems learn about each other, how validation events propagate to mempool/indexes/ZMQ, the scheduler for periodic work, signal handling, and shutdown.

This subsystem is mostly mechanical glue. But the *startup order* and the *ValidationInterface contract* are subtle and porting hazards.

## Source roots

- `src/bitcoind.cpp` — process entry point (just calls `AppInit`).
- `src/init.h` / `init.cpp` — `AppInit*` family + `Shutdown`.
- `src/node/` (broad — most files):
  - `context.h` / `context.cpp` — `NodeContext` (owning bundle of node-level subsystems).
  - `chainstate.h`, `coins_view_db.h`, `kernel_notifications.{h,cpp}` — node-level adapters around kernel APIs.
  - `interface_ui.{h,cpp}` — UI message routing (also used by `bitcoind` without GUI).
  - `connection_types.h`, `peerman_args.{h,cpp}` — option bundles.
  - `mempool_args.{h,cpp}`, `chainstatemanager_args.{h,cpp}`, `blockmanager_args.{h,cpp}` — option parsing per-subsystem.
- `src/scheduler.h` / `scheduler.cpp` — `CScheduler` (timer + thread).
- `src/validationinterface.h` / `validationinterface.cpp` — `CMainSignals`, the pub/sub event bus.
- `src/logging.h` / `logging.cpp` — `BCLog::Logger`, file rotation.
- `src/util/`:
  - `system.h` / `system.cpp` — ArgsManager, paths, signals.
  - `signalinterrupt.{h,cpp}` — Ctrl-C plumbing.
  - `threadnames.{h,cpp}` — `pthread_setname_np` per thread.
- `src/noui.h` / `noui.cpp` — wires `bitcoind`'s output (vs `bitcoin-qt`).
- `src/kernel/context.h` / `context.cpp` — `kernel::Context` (a minimal context used by libbitcoinkernel).
- `src/clientversion.h` / `clientversion.cpp` — version strings.

## Consensus-criticality

**Non-critical.** Startup bugs prevent the node from running; they don't corrupt consensus. But the *order* of subsystem init matters for correctness (e.g. logging must work before anything that logs; chainstate must be loaded before mempool can be populated).

## Startup sequence

`bitcoind.cpp:main` → `AppInit(argc, argv)` → these stages (in `src/init.cpp`):

| Stage | Function | What it does |
|-------|----------|-------------|
| 1 | `AppInitBasicSetup` | Signal handlers, locale, working dir, args parsing. |
| 2 | `AppInitParameterInteraction` | Resolve `-args` against each other (e.g. `-prune` + `-txindex` conflict). |
| 3 | `AppInitSanityChecks` | RNG self-test, libsecp256k1 self-test, ECDSA self-test, fs permissions. |
| 4 | `AppInitLockDirectories` | `.lock` files on `<datadir>` and `<datadir>/wallets/`. |
| 5 | `AppInitInterfaces` | Wire `interfaces::Node`, `BaseChain`. |
| 6 | `AppInitMain` | Open DBs, load block index, init chainstate, start P2P, start mempool, start indexes, start RPC. |
| — | (steady state) | Message handler + scheduler + worker threads run. |
| 99 | `Shutdown` | Reverse-order teardown. |

### `AppInitMain` substages

Roughly:
1. Init logging.
2. Init crypto contexts (libsecp256k1).
3. Init datadir, chainstate dir, indexes dir.
4. Open the kernel and validation framework (`ChainstateManager` ctor).
5. Open LevelDB (block-index + chainstate).
6. Reindex if requested.
7. Load block index from disk (`LoadBlockIndex` walks all `b` records).
8. Init the active chainstate's UTXO cache.
9. Verify the on-disk chainstate is consistent (`VerifyDB`).
10. Init mempool, register as validation subscriber.
11. Start the indexes (each registers as a validation subscriber).
12. Initialize the P2P layer (`CConnman` ctor; `PeerManager::make`).
13. Start the scheduler.
14. Bind RPC / REST / ZMQ.
15. Start net threads.
16. The node is "started"; `interfaces::Node::startShutdown` is now available.

### Order matters

If P2P starts before chainstate is loaded, peers can send blocks that hit a closed validation API. If indexes start before chainstate is loaded, they can't catch up. The order is enforced by sequential execution in `AppInitMain`.

## `NodeContext`

Pin: `src/node/context.h`. A struct holding pointers/refs to every subsystem:

```cpp
struct NodeContext {
    std::unique_ptr<CConnman> connman;
    std::unique_ptr<PeerManager> peerman;
    std::unique_ptr<ChainstateManager> chainman;
    std::unique_ptr<CTxMemPool> mempool;
    std::vector<std::shared_ptr<BaseIndex>> indexes;
    std::unique_ptr<BanMan> banman;
    AddrMan* addrman;
    CScheduler* scheduler;
    ...
};
```

Passed by reference into RPC handlers and other subsystems. Avoids "globals everywhere" while still giving easy access. A Lisp port can mirror this as a `defstruct node-context` instance threaded through the call graph (or stored in a single special variable scoped to the node's lifetime).

## `CScheduler`

Pin: `src/scheduler.h`. A single-threaded scheduler running on its own thread:

- `schedule(fn, delay)` — run `fn` once after delay.
- `scheduleEvery(fn, interval)` — periodic.
- `scheduleFromNow(fn, delay)` — like `schedule`.

Used for:
- `CConnman` periodic tasks (rotate seeded addresses, prune addrman, etc.).
- Mempool trim-by-fee checks.
- Index commit batching.
- AddrMan persistence.
- Log file rotation.

Order is FIFO for tasks with the same due time; one-task-at-a-time on the scheduler thread.

## `ValidationInterface` / `CMainSignals`

Pin: `src/validationinterface.h`. The pub/sub bus described in doc 00. Repeated here in detail.

### API

```cpp
class CValidationInterface {
    virtual void UpdatedBlockTip(const CBlockIndex* pindexNew,
                                  const CBlockIndex* pindexFork,
                                  bool fInitialDownload) {}
    virtual void TransactionAddedToMempool(const NewMempoolTransactionInfo& tx,
                                            uint64_t mempool_sequence) {}
    virtual void TransactionRemovedFromMempool(const CTransactionRef& tx,
                                                 MemPoolRemovalReason reason,
                                                 uint64_t mempool_sequence) {}
    virtual void BlockConnected(const kernel::ChainstateRole& role,
                                  const std::shared_ptr<const CBlock>& block,
                                  const CBlockIndex* pindex) {}
    virtual void BlockDisconnected(const std::shared_ptr<const CBlock>& block,
                                    const CBlockIndex* pindex) {}
    virtual void ChainStateFlushed(const kernel::ChainstateRole& role,
                                    const CBlockLocator& locator) {}
    virtual void BlockChecked(const std::shared_ptr<const CBlock>&,
                                 const BlockValidationState&) {}
    virtual void NewPoWValidBlock(const CBlockIndex* pindex,
                                    const std::shared_ptr<const CBlock>& block) {}
};
```

### Delivery semantics

- Subscribers register via `MainSignalsImpl::RegisterSharedValidationInterface`.
- Signals are emitted by `Chainstate` from inside `ConnectBlock` / `DisconnectBlock` / mempool acceptance.
- Delivery is **deferred** to a dedicated scheduler queue (`CMainSignals` owns a `CScheduler` for this purpose). Subscribers run **off the validation thread**, so they don't block consensus progress.
- Order is preserved per-emitter (`BlockConnected` for block N is delivered before `BlockConnected` for N+1).
- Subscribers must NOT call back into validation synchronously, or deadlock.

### Subscribers in a normal node

- `CTxMemPool` — reacts to `BlockConnected` (remove confirmed txs), `BlockDisconnected` (add back).
- Each `BaseIndex` subclass — catches up incrementally.
- `CZMQNotificationInterface` — re-emits to ZMQ subscribers.
- `PeerManager` — re-emits to P2P (compact-block announce on `NewPoWValidBlock`).
- Wallet — not in scope here.

## `kernel::Context`

Pin: `src/kernel/context.h`. The "lite" context for libbitcoinkernel users. Has just enough to run validation: signal handlers, libsecp256k1 contexts, kernel notifications. No P2P, no mempool, no RPC.

When `bitcoind` runs, the `kernel::Context` is created inside `NodeContext`'s init; libbitcoinkernel consumers create a `kernel::Context` standalone. See doc 16.

## Logging

`src/logging.cpp`. Singleton `BCLog::Logger`. Categories (`net`, `tor`, `mempool`, `http`, `bench`, `zmq`, `walletdb`, ...) are bitwise-enabled by `-debug=<cat>`. Output goes to `debug.log` in the datadir (rotated by the scheduler), optionally also stdout.

A Lisp port should follow:
- One logger object owned by `NodeContext`.
- Category-based filtering at log time (not at call site).
- Async flush so logging doesn't block hot paths.

## Signal handling

POSIX signals (`SIGTERM`, `SIGINT`, `SIGHUP`) → `util::SignalInterrupt` → main loop checks the flag and proceeds to shutdown. Avoids unsafe operations in the signal handler.

## Shutdown sequence

Reverse of startup, roughly:
1. Stop accepting new RPC requests.
2. Stop P2P (`CConnman::Stop`).
3. Stop scheduler.
4. Stop validation interface delivery.
5. Stop indexes.
6. Flush mempool to `mempool.dat`.
7. Flush chainstate.
8. Close LevelDB instances.
9. Release `.lock` files.
10. Exit.

Each step must wait for in-flight work in that subsystem to drain.

## Invariants & assumptions

1. **Startup is single-threaded** until the message-handler thread starts. Init steps don't race.
2. **All `ValidationInterface` callbacks run on the signal-delivery thread**, not on the validation thread.
3. **`NodeContext` is owned by `main`'s stack frame in `AppInit`**; subsystems hold pointers/refs but not ownership of each other.
4. **`Shutdown` is idempotent** — can be called multiple times safely.
5. **A subsystem registered as `ValidationInterface` must outlive any pending signal**; unregistration drains pending callbacks for that subscriber.

## Historical quirks

- **GUI vs CLI startup**: `bitcoin-qt` shares `AppInit*` with `bitcoind`; the Qt event loop drives the GUI thread separately. Out of scope here.
- **Multiple binaries from one source tree**: `bitcoind`, `bitcoin-cli`, `bitcoin-tx`, `bitcoin-util`, `bitcoin-wallet` all share parts of `src/`. The build system selects which `.cpp`s link into each binary.
- **Recent refactor**: `bitcoin.cpp` is a unified entry that dispatches to the right subcommand (intended to become a single binary `bitcoin`).
- **`BCLog::Logger` was a singleton** until recently; now it's owned by `NodeContext`. Some legacy globals remain.

## BIP references

None.

## Lisp considerations

- **`NodeContext` as a defstruct**, owned by the top-level `(start-node)` function. Pass it through; don't use special variables for it (special variables play badly with multi-threading in CL).
- **Scheduler.** Implement as a thread + priority queue. A periodic task is a closure plus `next-run-time`. The thread sleeps until the next run.
- **ValidationInterface.** A `defclass validation-interface` with generic functions (`update-tip`, `block-connected`, `mempool-added` etc.); each subsystem subclasses. A central `validation-bus` object holds a `bordeaux-threads:make-lock` and a queue of pending events; a dedicated thread drains the queue and dispatches.
- **Startup order.** Encode explicitly in `(start-node)` — top-down, easy to read. Don't paper over with dependency injection frameworks.
- **Logging.** `log4cl` is the standard CL choice and supports categories + async appenders. Fine.
- **Signal handling.** SBCL: `(sb-sys:enable-interrupt sb-unix:sigint #'handle-sigint)`. Set a "shutting down" flag the main loop checks.
- **No singletons.** The CL idiom is to take the node-context as a parameter everywhere. Singletons creep in via Bitcoin Core's history but aren't necessary.

## Open questions

- Whether the Lisp port runs as a single binary or as separate processes (multiprocess mode, see doc 16). Single binary is simpler; multiprocess is a future optimization.
- Whether to support hot reloading of config (some `-args` are runtime-mutable in Core). Probably not in milestone 1.
- Shutdown timeouts — how long to wait for each subsystem before forcing exit. Mirror Core's defaults (a few seconds each).
