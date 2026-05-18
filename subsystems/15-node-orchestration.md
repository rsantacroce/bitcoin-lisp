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
- `src/kernel/context.h` / `context.cpp` — `kernel::Context` in Core's source; in the Lisp impl we don't have a separate kernel context (no library boundary) — the equivalent state lives on the `node-context` struct.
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

## `kernel::Context` (Core's design — referenced, not consumed)

In Bitcoin Core, `kernel::Context` is a minimal struct for libbitcoinkernel users that holds: signal handlers, libsecp256k1 contexts, kernel-notification callbacks. It is created inside `NodeContext` for the full `bitcoind`, and standalone for kernel consumers.

The Lisp impl does **not** consume libbitcoinkernel, so we don't reproduce this split. Instead, `node-context` owns the libsecp256k1 verify context directly and exposes a "validate-only" entry point for tests that don't need the full P2P/mempool stack. See doc 16 for the architectural rationale.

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

## Algorithms (Lisp pseudocode)

### `start-node` — top-level orchestration

```lisp
(defun start-node (args)
  "Bootstrap a complete node. Returns a NODE-CONTEXT that the caller can
   STOP-NODE on. Stage order must mirror Bitcoin Core's AppInit*."
  (let ((ctx (make-node-context :args args)))
    ;; Stage 1: process signals, locale, working dir.
    (basic-setup ctx)
    ;; Stage 2: validate args, fail fast on conflicting flags.
    (parameter-interaction ctx)
    ;; Stage 3: crypto self-tests + RNG sanity.
    (sanity-checks ctx)
    ;; Stage 4: per-datadir .lock files.
    (lock-directories ctx)
    ;; Stage 5: wire interfaces (no I/O yet).
    (init-interfaces ctx)
    ;; Stage 6: the big one — load DBs, start subsystems.
    (handler-case (init-main ctx)
      (error (e)
        (log-error "Init failed: ~A" e)
        (stop-node ctx)
        (error e)))
    ctx))

(defun init-main (ctx)
  ;; 6.0 Logging
  (start-logger ctx)
  ;; 6.1 Crypto: long-lived libsecp256k1 verify context, randomized.
  (setf (node-context-secp-ctx ctx) (secp256k1-context-create-and-randomize))
  ;; 6.2 Open DBs.
  (open-block-tree-db ctx)
  (open-chainstate-db ctx)
  ;; 6.3 Reindex if requested.
  (when (node-context-reindex-p ctx)
    (clear-and-mark-reindex ctx))
  ;; 6.4 Load block index from disk.
  (load-block-index-db ctx)
  ;; 6.5 Init chainstate UTXO cache.
  (init-coins-cache ctx)
  ;; 6.6 Verify chainstate-on-disk consistency.
  (verify-db ctx :level (node-context-checklevel ctx)
                  :n-blocks (node-context-checkblocks ctx))
  ;; 6.7 Mempool.
  (setf (node-context-mempool ctx) (make-mempool ctx))
  (subscribe-validation (node-context-mempool ctx))
  ;; 6.8 Indexes.
  (dolist (idx (init-indexes ctx))
    (start-index idx (node-context-chainman ctx))
    (push idx (node-context-indexes ctx)))
  ;; 6.9 P2P.
  (setf (node-context-connman ctx) (start-connman ctx))
  (setf (node-context-peerman ctx) (start-peerman ctx))
  ;; 6.10 Scheduler.
  (setf (node-context-scheduler ctx) (start-scheduler ctx))
  ;; 6.11 RPC / REST / ZMQ.
  (when (node-context-rpc-enabled-p ctx)
    (setf (node-context-rpc-server ctx) (start-rpc-server ctx)))
  (when (node-context-zmq-enabled-p ctx)
    (setf (node-context-zmq ctx) (start-zmq-publisher ctx)))
  ;; 6.12 Net threads (last; once these start we're accepting peers).
  (start-net-threads ctx)
  (log-info "Node started; tip = ~A height = ~A"
            (chain-tip-hash (chainman-active-chain (node-context-chainman ctx)))
            (chain-tip-height (chainman-active-chain (node-context-chainman ctx)))))
```

### `stop-node` — reverse-order shutdown

```lisp
(defun stop-node (ctx)
  "Drain in-flight work in each subsystem before destruction.
   Idempotent — calling twice is safe."
  (when (node-context-shutdown-in-progress-p ctx) (return-from stop-node))
  (setf (node-context-shutdown-in-progress-p ctx) t)
  (log-info "Shutdown initiated")
  ;; 1. Stop accepting new RPC.
  (when (node-context-rpc-server ctx)
    (stop-rpc-server (node-context-rpc-server ctx)))
  ;; 2. Stop P2P.
  (when (node-context-peerman ctx) (stop-peerman (node-context-peerman ctx)))
  (when (node-context-connman ctx) (stop-connman (node-context-connman ctx)))
  ;; 3. Stop scheduler.
  (when (node-context-scheduler ctx)
    (stop-scheduler (node-context-scheduler ctx)))
  ;; 4. Stop validation-interface delivery.
  (drain-validation-bus (node-context-validation-bus ctx))
  ;; 5. Stop indexes.
  (dolist (idx (node-context-indexes ctx)) (stop-index idx))
  ;; 6. Flush mempool to mempool.dat.
  (when (node-context-mempool ctx) (mempool-save (node-context-mempool ctx)))
  ;; 7. Flush chainstate.
  (when (node-context-chainman ctx) (flush-chainstate (node-context-chainman ctx)))
  ;; 8. Close DBs.
  (close-databases ctx)
  ;; 9. Free libsecp256k1 context.
  (when (node-context-secp-ctx ctx)
    (secp256k1-context-destroy (node-context-secp-ctx ctx)))
  ;; 10. Release .lock files.
  (release-lock-files ctx)
  (log-info "Shutdown complete"))
```

### `CScheduler` — periodic-task thread

```lisp
(defstruct scheduler
  (queue (make-priority-queue :test #'<))
  (mutex (bordeaux-threads:make-lock))
  (cv    (bordeaux-threads:make-condition-variable))
  (thread nil)
  (stop-flag nil))

(defun start-scheduler (ctx)
  (declare (ignore ctx))
  (let ((s (make-scheduler)))
    (setf (scheduler-thread s)
          (bordeaux-threads:make-thread
           (lambda () (scheduler-loop s))
           :name "scheduler"))
    s))

(defun scheduler-schedule (s fn delay-seconds)
  (let ((due (+ (get-internal-real-time)
                (* delay-seconds internal-time-units-per-second))))
    (bordeaux-threads:with-lock-held ((scheduler-mutex s))
      (priority-queue-push (scheduler-queue s) (cons due fn))
      (bordeaux-threads:condition-notify (scheduler-cv s)))))

(defun scheduler-schedule-every (s fn interval-seconds)
  (labels ((tick ()
             (funcall fn)
             (scheduler-schedule s #'tick interval-seconds)))
    (scheduler-schedule s #'tick interval-seconds)))

(defun scheduler-loop (s)
  (loop until (scheduler-stop-flag s)
        do (bordeaux-threads:with-lock-held ((scheduler-mutex s))
             (cond
               ((priority-queue-empty-p (scheduler-queue s))
                (bordeaux-threads:condition-wait (scheduler-cv s)
                                                  (scheduler-mutex s)))
               (t (let* ((head (priority-queue-peek (scheduler-queue s)))
                         (due (car head))
                         (now (get-internal-real-time)))
                    (if (>= now due)
                        (let ((task (cdr (priority-queue-pop (scheduler-queue s)))))
                          (bordeaux-threads:release-lock (scheduler-mutex s))
                          (handler-case (funcall task)
                            (error (e) (log-warn "Scheduled task error: ~A" e)))
                          (bordeaux-threads:acquire-lock (scheduler-mutex s)))
                        (bordeaux-threads:condition-wait
                         (scheduler-cv s) (scheduler-mutex s)
                         :timeout (/ (- due now) internal-time-units-per-second)))))))))
```

### ValidationInterface emit/deliver

```lisp
(defstruct validation-bus
  (subscribers '())
  (queue (make-queue))
  (mutex (bordeaux-threads:make-lock))
  (cv    (bordeaux-threads:make-condition-variable))
  (thread nil)
  (stop-flag nil))

(defun start-validation-bus ()
  (let ((bus (make-validation-bus)))
    (setf (validation-bus-thread bus)
          (bordeaux-threads:make-thread
           (lambda () (validation-bus-loop bus))
           :name "validation-bus"))
    bus))

(defun subscribe-validation (bus subscriber)
  (bordeaux-threads:with-lock-held ((validation-bus-mutex bus))
    (push subscriber (validation-bus-subscribers bus))))

(defun emit-validation (bus signal-name &rest args)
  "Producer side: enqueue, don't dispatch. Returns immediately so the
   validation thread can continue."
  (bordeaux-threads:with-lock-held ((validation-bus-mutex bus))
    (queue-push (validation-bus-queue bus) (cons signal-name args))
    (bordeaux-threads:condition-notify (validation-bus-cv bus))))

(defun validation-bus-loop (bus)
  (loop until (validation-bus-stop-flag bus) do
    (let ((event nil))
      (bordeaux-threads:with-lock-held ((validation-bus-mutex bus))
        (loop while (and (queue-empty-p (validation-bus-queue bus))
                         (not (validation-bus-stop-flag bus)))
              do (bordeaux-threads:condition-wait (validation-bus-cv bus)
                                                    (validation-bus-mutex bus)))
        (unless (validation-bus-stop-flag bus)
          (setf event (queue-pop (validation-bus-queue bus)))))
      (when event
        ;; Snapshot subscribers under lock, then dispatch unlocked.
        (let ((subs (bordeaux-threads:with-lock-held ((validation-bus-mutex bus))
                       (copy-list (validation-bus-subscribers bus)))))
          (dolist (sub subs)
            (handler-case (apply (signal-handler-for sub (car event))
                                 sub (cdr event))
              (error (e)
                (log-warn "Subscriber error: ~A" e)))))))))
```

## Edge cases (explicit enumeration)

1. **Init order matters**: starting P2P before chainstate is loaded leads to incoming blocks hitting a half-initialized validation API. The `start-node` sequence is rigid.
2. **Partial init failure**: an exception mid-`init-main` must trigger `stop-node` of only the subsystems that started. Use `unwind-protect` per subsystem or a more elaborate cleanup-tracker.
3. **Re-entry of `start-node`**: not supported. The `node-context` is a value object; reuse means making a new one.
4. **Signal during init**: SIGTERM mid-`load-block-index` should set the stop flag; the loader checks it periodically and unwinds cleanly.
5. **Two nodes on the same datadir**: detected by `.lock` files (LevelDB also enforces). Refuse to start.
6. **Datadir not writable**: detect during `lock-directories`; clear error message.
7. **Validation-bus subscriber slow / blocked**: never block the producer; the queue grows. If it exceeds a sanity bound, log and drop oldest. Bitcoin Core has no such cap but in CL we should add one to prevent OOM.
8. **Signal handler must not call back into Lisp under SBCL safely from arbitrary contexts**: set a flag, return; main loop polls. Don't call `stop-node` from inside the handler directly.
9. **Scheduler task that takes longer than its interval**: subsequent runs back up. Bitcoin Core's behavior: serialized on the scheduler thread, so they queue. Mirror.
10. **A subsystem that registers `validation-interface` after a block is connected but before its subscription is added**: that block's event is lost for it. Best practice: subscribe before triggering activation in startup; index workers can replay from their best-block on register.
11. **Shutdown during reorg**: `stop-node` must wait for the current `connect-block` / `disconnect-block` to finish; don't interrupt mid-block.
12. **Flush during shutdown failure**: if the DB write fails, log loudly and exit with non-zero status. The data dir may need recovery.

## Test corpus

| Source | What |
|--------|------|
| Startup with empty datadir | New node, no `peers.dat`, no `blocks/`. Should complete `start-node` and start P2P. |
| Startup with corrupted block-index | Manually truncate `blocks/index/CURRENT`. Expect graceful error and recovery suggestion. |
| Concurrent shutdown | `start-node` then immediately `stop-node` while index catch-up is running. Expect clean exit, no DB corruption. |
| Signal during startup | Send SIGTERM during `verify-db`. Expect interrupt-and-exit within seconds. |
| Validation-bus stress | Emit 100k signals in a tight loop, expect no dropped messages and bounded queue size. |
| Scheduler regression | Schedule 100 tasks at random times; verify they all run within ±20ms of due time. |
| Two-instance lock | Start node 1 on a datadir; node 2 on the same dir must refuse. |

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
