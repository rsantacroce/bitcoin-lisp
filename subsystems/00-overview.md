# 00 — Overview & node lifecycle

> Status: skeleton. Will be revised after subsystem docs 01–16 are written.

## Purpose

A map of how Bitcoin Core fits together so that the per-subsystem docs can be read in any order without losing context. This is the only doc that crosses subsystem boundaries; everything else stays inside its own subsystem.

## What a Bitcoin full node actually does

The folk description ("P2P fetches blocks, verifies signatures, done") is missing most of the work. A correct full node performs at minimum:

1. **Peer discovery & connection management** — DNS seeds, hard-coded seeds, address gossip (`getaddr`/`addr[v2]`), Tor/I2P/CJDNS support, eviction logic, outbound peer selection by network group.
2. **Encrypted transport** (optional, BIP324) — handshake, key derivation, packet framing.
3. **Application-layer protocol** — version handshake, service flags, ping/pong, `inv`/`getdata`, headers sync, compact-block relay (BIP152), tx relay, orphan handling, ban scoring.
4. **Headers-first IBD** — fetch the entire header chain before committing to fetching blocks; protect against low-work header spam.
5. **Block download & validation** — fetch in parallel from multiple peers, validate every block fully (PoW, merkle root, transactions, scripts) before connecting it to the chain.
6. **Consensus rule enforcement** — every rule in `src/consensus/` plus every script-level rule plus every soft-fork activation. Any divergence from the network's consensus = chain split.
7. **UTXO set maintenance** — apply each block's spends and creations atomically; support reorgs by undoing in reverse.
8. **Mempool maintenance** — accept-policy-valid unconfirmed transactions, enforce RBF, package relay, ancestor/descendant limits, fee bumping, eviction.
9. **Persistent storage** — block files (`blk*.dat`), undo files (`rev*.dat`), block index DB, chainstate DB, optional indexes (tx, coinstats, block filter).
10. **Indexes** — `txindex`, `coinstats`, `blockfilter` (BIP157/158).
11. **External interfaces** — JSON-RPC, REST, ZMQ publishers; ValidationInterface for in-process subscribers.
12. **Operational concerns** — pruning, assumeutxo, reindex, signal handling, scheduler, logging, lock discipline.

Subsystems 01–16 each cover one slice.

## The data path: from byte-on-wire to UTXO-committed

```
                  +-------------------+
   peer socket -> | P2P transport     |  src/net.* (+ src/bip324.* if v2)
                  +-------------------+
                            v  raw P2P message
                  +-------------------+
                  | P2P protocol      |  src/net_processing.cpp
                  +-------------------+
                       /        \
                      v          v
              inv/headers      block/tx
                      \          /
                       \        v
                        +---------------------+
                        | Validation engine   |  src/validation.cpp
                        |                     |  + src/kernel/chainstatemanager*
                        +---------------------+
                            |          \
                            v           v
                   +-----------------+   +----------------+
                   | Script + cons.  |   | UTXO update    |
                   | rules           |   | (CCoinsView)   |
                   | src/script/     |   | src/coins.*    |
                   | src/consensus/  |   +----------------+
                   +-----------------+         |
                                               v
                                    +---------------------+
                                    | Persistent storage  |
                                    | blk/rev files +     |
                                    | LevelDB chainstate  |
                                    +---------------------+
                                               |
                                               v
                                    +---------------------+
                                    | ValidationInterface |
                                    | notifications       |
                                    +---------------------+
                                       |         |       |
                                       v         v       v
                                   Mempool  Indexes   ZMQ/RPC
```

## Threading model (high level)

Bitcoin Core is multi-threaded with a small set of long-lived threads and a scheduler for short tasks. Per-subsystem docs detail their own thread interaction; here is the cross-cutting picture.

| Thread | Created by | Role |
|--------|-----------|------|
| Main / init | `main()` in `bitcoind.cpp` | Runs `AppInit*`, then waits for shutdown. |
| Message handler | `CConnman::ThreadMessageHandler` | Drains per-peer recv queues; calls `PeerManager::ProcessMessages` and `SendMessages`. |
| Net (open/socket) | `CConnman` | Outbound connection opener; socket select/poll loop. |
| Scheduler | `CScheduler` | Periodic & deferred tasks (e.g. addrman serialization, mempool trimming). |
| ValidationInterface queue | `CMainSignals` | Serialized delivery of consensus events to subscribers. |
| Indexers | `BaseIndex` subclasses | One thread per index (txindex, coinstats, blockfilter). |
| RPC workers | `httpserver.cpp` | libevent-driven HTTP workers. |
| Script-verification workers | `CCheckQueue` | Parallel signature/script verification (pool, not per-request). |
| ZMQ | `CZMQNotificationInterface` | Publisher socket thread. |

The big lock is `cs_main` (declared in `src/kernel/cs_main.h`), held during most validation operations. Lock order is documented in `doc/developer-notes.md` and enforced at runtime by the `RECURSIVE_GUARDED_BY` / `EXCLUSIVE_LOCKS_REQUIRED` annotations.

## Startup sequence (where to start reading)

`bitcoind.cpp` → `AppInit` → calls into `init.cpp`:

| Stage | Function | Purpose |
|-------|----------|---------|
| 1 | `AppInitBasicSetup` (`src/init.cpp:887`) | Signals, locale, working dir. |
| 2 | `AppInitParameterInteraction` (`src/init.cpp:924`) | Resolve & validate args. |
| 3 | `AppInitSanityChecks` (`src/init.cpp:1181`) | RNG, crypto self-tests, fs perms. |
| 4 | `AppInitLockDirectories` (`src/init.cpp:1200`) | `.lock` files on datadir. |
| 5 | `AppInitInterfaces` (`src/init.cpp:1212`) | Wire up `interfaces::Node` etc. |
| 6 | `AppInitMain` (`src/init.cpp:1426`) | Open DBs, load block index, load chainstate, start P2P, start indexes, start RPC. |
| — | (run) | Message handler & scheduler loops. |
| 99 | `Shutdown` (`src/init.cpp:290`) | Reverse-order teardown. |

A Lisp implementation should mirror this layering — start by getting the *steady-state* validation path right, then layer the startup orchestrator on top.

## ValidationInterface — the in-process pub/sub bus

The bridge from "validation made a decision" to everything else (mempool reactions, indexes, ZMQ, RPC long-polling). Defined in `src/validationinterface.h`:

| Signal | Fires when |
|--------|-----------|
| `UpdatedBlockTip` (line 65) | Active chain tip changed. |
| `TransactionAddedToMempool` (line 75) | Tx accepted into mempool. |
| `TransactionRemovedFromMempool` (line 109) | Tx evicted/replaced/confirmed-out. |
| `BlockConnected` (line 123) | Block applied to active chain (or background chain under assumeutxo). |
| `BlockDisconnected` (line 131) | Block removed during reorg. |
| `ChainStateFlushed` (line 148) | Chainstate persisted to disk. |
| `BlockChecked` (line 155) | Block validation result (used by RPC `submitblock`). |
| `NewPoWValidBlock` (line 160) | Header has enough PoW; used to optimistically forward. |

Delivery is serialized through `CMainSignals`'s scheduler queue. Subscribers must not call back into validation synchronously.

## Glossary (terms that appear across multiple subsystems)

| Term | Meaning |
|------|---------|
| **txid** | `SHA256d` of the serialized tx *without* witness data. Stable across SegWit. |
| **wtxid** | `SHA256d` of the serialized tx *with* witness. Equal to txid for non-witness txs. |
| **outpoint** | `(txid, vout_index)` — identifies a transaction output. |
| **coin** | A single UTXO entry: `(value, scriptPubKey, height, is_coinbase)`. |
| **utxo set** | The set of unspent coins at a given block height. |
| **block index** | In-memory tree of all known block headers (`CBlockIndex` nodes). |
| **chainstate** | UTXO database + the block index entry of its tip. |
| **active chain** | The chainstate with the most accumulated PoW. |
| **MTP** | Median Time Past — median of the last 11 block timestamps. Many time-based rules use MTP, not the block's own nTime. |
| **nBits** | Compact-encoded 256-bit difficulty target. |
| **sighash** | Hash of the parts of a tx that a signature commits to. Multiple variants: legacy, BIP143 (SegWit v0), BIP341 (Taproot). |
| **sigops** | Counted signature-checking operations; bounded per block (and per tx in policy). |
| **assumeutxo** | A signed UTXO snapshot loaded at startup to skip historical validation. |
| **assumevalid** | A hash; signatures in ancestors of this block are not re-verified (only structure is). |
| **IBD** | Initial Block Download — node is catching up. |
| **cs_main** | The big global validation mutex. |

## Cross-cutting locks

| Lock | Guards |
|------|--------|
| `cs_main` (`src/kernel/cs_main.h`) | Block index, active chain, ChainstateManager, mempool (partially). |
| `cs_wallet` | Wallet state. (Out of scope here.) |
| `m_addr_send_times_mutex`, `cs_vNodes` etc. | Per-subsystem; documented in those subsystem docs. |

Bitcoin Core uses Clang Thread Safety Annotations (`GUARDED_BY`, `EXCLUSIVE_LOCKS_REQUIRED`). When porting, treat these annotations as part of the spec — a Lisp port can replace the mutex with whatever concurrency primitive matches its model, but the invariant ("X cannot be read without Y held") must be preserved or its absence justified.

## Lisp considerations (cross-cutting)

- **Determinism.** Every byte and every hash must be reproducible across implementations. Avoid hash-table iteration order, non-deterministic GC effects on serialization, etc. Where the C++ code uses `std::map`/`std::vector` order, replicate explicitly.
- **Fixed-width integers.** SBCL's native fixnum is 62-bit on 64-bit platforms; Bitcoin uses `uint32_t`/`int64_t`/`uint256` heavily. Use `(unsigned-byte 32)`, `(unsigned-byte 64)`, and a dedicated `uint256` (likely a `(simple-array (unsigned-byte 8) (32))` with helper routines).
- **Endianness.** Hashes and most struct fields are little-endian on the wire. Display order for txid/blockhash is reversed (big-endian). This is a frequent porting bug.
- **Hot loops.** Block validation iterates over every input × every script op. Use `(declare (optimize (speed 3) (safety 0)))` after thorough testing; prefer `simple-array` over generic vectors.
- **FFI.** Treat libsecp256k1 as a black box behind FFI; reimplementing curve math is out of scope and is a security/correctness risk. LevelDB FFI is reasonable for chainstate/blockindex DBs unless you choose a different store.

## Dependencies and trust boundary (cross-cutting)

The Lisp implementation is **independent of `libbitcoinkernel`**. The two external dependencies are:

- **`libsecp256k1`** (via CFFI) — ECDSA + Schnorr + ellswift. Reason: pure-CL ECC cannot be made reliably constant-time. See doc 02 for the FFI sketch.
- **`LevelDB`** (via CFFI) — chainstate + block-index DBs. Reason: on-disk compatibility with an existing Bitcoin Core data dir is invaluable during bring-up. Can be swapped later for a CL-native KV.

All other consensus-critical code lives in pure CL: hashing, serialization, script VM, validation engine, P2P, mempool, RPC.

## Testing strategy (cross-cutting)

Because we don't FFI to libbitcoinkernel, differential testing is out-of-process. The plan, referenced by every subsystem doc:

```
Lisp-impl                Bitcoin Core (bitcoind, regtest)
   |                              |
   | ---- shared P2P link ----    |
   | (or replay from blk*.dat) -- |
   |                              |
   v                              v
 chainstate                  chainstate
 (Lisp's UTXO)                (Core's UTXO)
   |                              |
   +-----------+   +--------------+
               v   v
            diff harness:
              gettxoutsetinfo.hash_serialized_3
              getblockchaininfo.bestblockhash, work, mediantime
              getrawmempool (when relevant)
              getrawtransaction <txid> (consensus-level fields)
```

Layers:

1. **Static JSON vectors** from `src/test/data/` + published BIP vectors (unit-test scale).
2. **Regtest co-sim** — controlled scenarios, fast iteration.
3. **Mainnet historical replay** — catches BIP30/BIP66/etc. activation-boundary bugs (slow, in CI).
4. **Property tests** — round-trip every serialization; reorg-invariance; idempotence of `ProcessNewBlock`.
5. **Grammar fuzzing** — generate adversarial tx/block/script inputs, compare divergence.

Each subsystem doc enumerates the test inputs that exercise its surface.

## Open questions for the overview pass

- Whether to model `cs_main` as a global SBCL `bordeaux-threads` mutex or to redesign with an actor/queue model (single validation thread consuming a message queue). The actor model is more idiomatic in CL and eliminates lock-ordering bugs; the cost is rewriting Core's invariants in queue-message form. Tentative: actor model, since the cross-implementation diff harness gives us strong end-to-end checks against Core's behavior anyway.
- Pruning vs. archival mode — decide which is the initial reimplementation target. Archival is simpler; pruning adds "what files do I have" complexity. Tentative: archival.
- Whether the Lisp node, once stable, advertises itself as a peer to the network (`/Satoshi:.../` vs `/BitcoinLisp:.../`). Cosmetic but worth committing on day 1 so monitoring tools recognize it.
