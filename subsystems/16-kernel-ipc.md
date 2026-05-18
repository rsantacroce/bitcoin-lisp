# 16 — Consensus-boundary design (lessons from libbitcoinkernel)

> Status: rewritten — this doc no longer describes consuming libbitcoinkernel. It distills the *design lessons* from Core's kernel-extraction effort and codifies the analogous boundary inside the Lisp implementation.

## Purpose

The Lisp implementation does not link, FFI, or otherwise consume `libbitcoinkernel`. The kernel exists in this codebase as a *reference point*: it tells us where Bitcoin Core has drawn the consensus/non-consensus boundary after years of effort. We mirror that boundary in our own package structure so that:

1. The **consensus surface** is small, self-contained, and identifiable — a prerequisite for the later formal-verification pass.
2. Tests can exercise consensus paths without standing up the full P2P/RPC stack.
3. Non-consensus subsystems (mempool, P2P, RPC, indexes) can change independently without risking a chain split.

This doc enumerates Core's kernel scope, justifies the boundary, and lays out the equivalent Lisp package structure.

## Reference: Core's libbitcoinkernel scope

Bitcoin Core's `src/kernel/` plus selectively-copied parts of `src/consensus/`, `src/script/`, `src/primitives/`, `src/pow.*`, `src/coins.*`, `src/validation.cpp`, and bits of `src/node/` constitute the library that gets shipped as `libbitcoinkernel`. The header `src/kernel/bitcoinkernel.h` defines the C API exposed to consumers.

What's IN:
- Block & transaction primitives (serialization, hashing).
- Script interpreter (`EvalScript`, `VerifyScript`).
- All consensus rules (`CheckTransaction`, `CheckTxInputs`, sigop counting, BIP9 versionbits, etc.).
- Block validation engine (`ConnectBlock`, `DisconnectBlock`, `ActivateBestChain`, `ChainstateManager`).
- UTXO database (`CCoinsView*`).
- Block storage (block files, undo files, block-index DB).
- libsecp256k1 (vendored).

What's OUT:
- P2P (`src/net*`, `src/net_processing*`).
- Mempool (`src/txmempool*`, `src/policy/*`).
- RPC / REST / ZMQ.
- Wallet, Qt GUI.
- Indexes (`src/index/*`).
- Multiprocess machinery (`src/ipc/*`).

The cut is principled: **what an honest node MUST agree on to follow the same chain as the network** is IN; **operational choices that may differ across implementations or releases without consensus impact** are OUT.

## Why we don't consume libbitcoinkernel

The original draft of this project considered libbitcoinkernel as an FFI dep for differential testing. We rejected this for several reasons:

1. **API stability**: the header itself says "expect breaking changes." Pinning to a SHA buys time but doesn't solve the problem.
2. **Goal alignment**: a Lisp reimplementation with the kernel embedded isn't really independent. The formal-verification goal in particular requires that *every* consensus decision be expressible in the Lisp source — a black-box C library defeats that.
3. **Diff harness is sufficient**: the out-of-process RPC + chainstate-hash diff approach (doc 00, doc 08) gives us the same regression protection without the linking complexity.
4. **Build surface**: building libbitcoinkernel requires a C++ toolchain, Cap'n Proto for some configurations, depends tree integration. Adding this to the Lisp build chain is friction we don't need.

The kernel remains an excellent reference *as source*: when we're unsure what's "really" consensus, the answer is "if it's pulled into libbitcoinkernel's build, it is."

## The Lisp implementation's package boundary

We mirror Core's kernel/non-kernel split as a Common Lisp package structure. Each package has its own ASDF system; the consensus package transitively depends only on its own files plus libsecp256k1 and LevelDB FFI.

```
+----------------------------------------------------+
| :bitcoin-lisp/consensus  ← THE CONSENSUS PACKAGE   |
|                                                    |
|   primitives, hashing, serialization               |
|   script interpreter, sighash variants             |
|   consensus rules, sigop counting, versionbits     |
|   PoW, chain params                                |
|   UTXO + coins-view                                |
|   block storage (formats + LevelDB FFI)            |
|   validation engine (ConnectBlock/DisconnectBlock) |
|                                                    |
|   Public API: process-block, verify-tx,            |
|               verify-script, gettxoutsetinfo-hash  |
+----------------------------------------------------+
                          ↑
                          | depends on
                          |
+----------------------------------------------------+
| :bitcoin-lisp/mempool  (policy, RBF, packages)     |
| :bitcoin-lisp/p2p      (net + net-processing)      |
| :bitcoin-lisp/index    (txindex, coinstats, ...)   |
| :bitcoin-lisp/rpc      (JSON-RPC, REST, ZMQ)       |
| :bitcoin-lisp/node     (orchestration; AppInit)    |
+----------------------------------------------------+
```

### Rules of the consensus package

1. **No outbound dependency on the other packages.** `:bitcoin-lisp/consensus` can be loaded standalone and used by the test harness or any embedding tool.
2. **No I/O outside LevelDB / block files.** Logging is acceptable. RPC, sockets, ZMQ are not.
3. **Strictly typed boundaries.** Every public function takes a `node-context` (or smaller subsumer like `consensus-context`) plus immutable inputs (blocks, txs, hashes) and returns either a value or a typed condition. No globals.
4. **Determinism.** Same inputs → same outputs, byte-exact. No hash-table iteration order in the public API; no GC-observable state.
5. **No `defmethod` polymorphism on consensus inputs.** Plain functions; CLOS may appear in non-consensus packages for I/O abstraction.

### Public API surface (sketch)

```lisp
(defpackage :bitcoin-lisp/consensus
  (:use :cl)
  (:export
   ;; Bootstrap
   #:make-consensus-context
   #:open-chainstate
   #:close-chainstate
   ;; Block ingestion
   #:process-block               ; called by P2P, RPC submitblock, reindex
   #:process-headers
   ;; Queries
   #:get-tip
   #:get-block-index
   #:lookup-block
   #:lookup-coin
   #:gettxoutsetinfo-hash        ; canonical hash for differential testing
   ;; Script-level
   #:verify-script
   #:signature-hash-legacy
   #:signature-hash-bip143
   #:signature-hash-taproot
   ;; Conditions
   #:consensus-error
   #:bad-pow
   #:bad-merkle-root
   ;; ... etc
   ))
```

This is the surface a P2P-less test harness (or a future formal-verification entry point) drives directly. The `process-block` entry point is the consensus-only equivalent of Bitcoin Core's `ChainstateManager::ProcessNewBlock` minus mempool side effects.

### Validate-only test mode

```lisp
(defun validate-block-only (block view params)
  "A pure consensus check: given a VIEW (a CCoinsViewCache) at the right tip,
   would BLOCK be valid? Returns (VALUES OK ERR). Does NOT mutate VIEW.
   This is the entry point for replaying mainnet history without booting P2P."
  (let ((temp-view (make-overlay view)))           ; no-op on flush
    (multiple-value-bind (ok err) (check-block block params)
      (unless ok (return-from validate-block-only (values nil err))))
    ;; ConnectBlock without persistent side effects.
    (multiple-value-bind (ok err _) (connect-block-readonly block temp-view params)
      (declare (ignore _))
      (values ok err))))
```

This is the foundation for:
- Replaying `src/test/data/tx_valid.json` style vectors.
- Replaying mainnet `blk*.dat` from a Core data dir for differential testing.
- The future formal-verification harness, which can prove `validate-block-only` matches a specification.

## How Core's `interfaces::` patterns translate

Core's `src/interfaces/` defines abstract C++ interfaces (`Chain`, `Node`, `Wallet`, `Mining`, `Handler`) so callers don't depend on concrete classes. The Lisp impl borrows the *pattern* but realizes it as CLOS generic functions:

```lisp
(defgeneric chain-tip (chain))
(defgeneric chain-find-ancestor (chain hash height))
(defgeneric chain-is-in-main (chain hash))

(defclass real-chain () ((chainman :initarg :chainman)))
(defmethod chain-tip ((c real-chain))
  (chain-tip-hash (chainman-active-chain (slot-value c 'chainman))))

(defclass mock-chain () ((blocks :initarg :blocks)))
(defmethod chain-tip ((c mock-chain))
  (first (last (slot-value c 'blocks))))
```

This lets us:
- Mock chain state in tests without `cs_main` overhead.
- Wire future integrations (a Lisp wallet, a UI) against an abstract interface.

The pattern is the same one Bitcoin Core uses; we just trade `virtual void` for `defgeneric`.

## Multiprocess: deferred indefinitely

Bitcoin Core's multiprocess work splits `bitcoind` into `bitcoin-node`, `bitcoin-gui`, `bitcoin-wallet` communicating via Cap'n Proto over a Unix socket. This solves: process-level isolation (a crashed wallet doesn't kill the node), independent restarts, future mobility (wallet on a different host than node).

For the Lisp impl, we **defer this indefinitely**. Justifications:

1. **Single-binary suffices** for our scope (no wallet → no privilege boundary to worry about).
2. **CL has no equivalent of `fork+exec+Cap'n Proto`** that would be idiomatic; introducing an IPC layer would be more friction than it's worth at our stage.
3. **The `defgeneric` interfaces above** already give us testability — they don't need a process boundary.

If, much later, a Lisp wallet were ever in scope, the interface seams to make it a separate process exist on day one — just not the Cap'n Proto bridge.

## Lessons from Core's kernel extraction (applied to our design)

| Lesson from Core | Our application |
|------------------|-----------------|
| Consensus + storage form one inseparable unit. | `:bitcoin-lisp/consensus` owns the LevelDB FFI. Mempool and indexes never touch it directly. |
| Mempool is *not* consensus. | `:bitcoin-lisp/mempool` is a separate package. Its tests can break, but `:bitcoin-lisp/consensus` cannot. |
| Indexes are observers, not participants. | All indexes consume the validation-bus, never reach into the chainstate from outside the package. |
| Validation events need a serialized delivery queue. | `validation-bus` (doc 15) provides this; subscribers are dispatched off the validation thread. |
| Consensus needs a runtime context (libsecp256k1 contexts, signal handlers). | We keep this on `node-context` (no separate `kernel-context` struct — we have no library boundary). |
| The C API in `bitcoinkernel.h` is intentionally small (~20 functions). | The public API of `:bitcoin-lisp/consensus` should be similarly small. Resist exposing internals as a convenience. |
| Stability of the consensus surface > convenience of mempool callers. | If a mempool feature wants to peek into validation internals, that's a smell — refactor the consensus API to expose the right query instead. |

## Invariants & assumptions

1. **`:bitcoin-lisp/consensus` is the *only* package whose behavior must match Bitcoin Core byte-for-byte.** Other packages may diverge in design as long as they call into consensus correctly.
2. **Public consensus API never returns CL conditions for consensus-invalid inputs**: it returns `(VALUES NIL :error-key)`. Conditions are reserved for *programmer errors* (out-of-context calls, type mismatches).
3. **No cyclic dependencies.** The package graph above is a DAG.
4. **Tests live in `:bitcoin-lisp/consensus.test`** (a separate ASDF system) and depend on the corresponding production package. Tests for non-consensus packages similarly mirror their package structure.
5. **A consensus bug in a non-consensus package is a categorization error.** If a P2P bug allows accepting an invalid block, the root cause is that the consensus surface let it through — fix in consensus, not in P2P.

## Historical quirks

- Bitcoin Core's kernel extraction has been incremental since ~2018; the C API only stabilized to a draft form in 2024. Earlier abstraction (the `interfaces::` layer) predates it and was originally for the multiprocess effort.
- Some files live in both `src/kernel/` and `src/node/` because the kernel needs them but they predate the cleanup. Examples: `chainstate.h`, `coins_view_db.h`.
- The `bitcoin-chainstate.cpp` example consumer is a minimalist demonstration of the kernel API; useful as inspiration for our `validate-block-only` test harness.

## BIP references

None directly; this is implementation architecture.

## Lisp considerations

- **ASDF system layout**: one system per package. Use `defsystem` with explicit `:depends-on` lists; don't `:use` other internal packages — only `:cl` and the standard external libraries (cffi, bordeaux-threads).
- **Avoid `defmacro` magic at the consensus boundary**. Macros that expand into consensus rules are hard to verify formally. Keep the consensus package boring CL code; reserve macro use for the non-consensus DSL parts.
- **Documentation strings on every exported symbol**, with a `(declaim (ftype (function ...) ...))` declaration immediately above for type-checked compilation.
- **Compile-time settings**: `(declaim (optimize (speed 3) (safety 1) (debug 1)))` in consensus files after the test pass; safety can drop to 0 only after the diff harness has been green for weeks.
- **No reader macros** in consensus files. Reader-macro-driven syntax is delightful but makes formal-verification tooling harder to write.

## Open questions

- Whether to expose `connect-block` directly to non-consensus callers or only via `process-block`. Tentative: only `process-block`; if a caller wants more granularity, they invoke the validate-only path on a temp view.
- Whether `:bitcoin-lisp/consensus` should be uploaded to Quicklisp as a standalone library. Possibly useful as a reference impl for tools that want consensus checks without a full node. But: API stability is a commitment we may not want to make pre-1.0.
- Should non-consensus packages be free to add new features without bumping the consensus package version? Yes — that's the entire point of the boundary.
- A formal-verification pass on `:bitcoin-lisp/consensus` could use ACL2, Coq (via lispy frontends), or homegrown CL theorem-prover tooling. Out of scope here, but the boundary is *what makes that pass possible at all*.
