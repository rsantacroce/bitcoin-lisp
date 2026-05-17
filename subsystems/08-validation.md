# 08 — Validation engine

> Status: skeleton.

## Purpose

The orchestrator. Takes blocks and headers from `net_processing` (doc 12), runs them through the consensus rules (doc 04), maintains the active chain, handles reorganizations, and emits `ValidationInterface` signals (doc 15).

This is the largest C++ source file in Bitcoin Core (`src/validation.cpp` is ~6000 lines) and the most intricate piece of orchestration. The consensus rules themselves are simple predicates; the trick is *when* they are applied, in *what order*, with *which* state, and how to recover from failures.

## Source roots

- `src/validation.h` / `validation.cpp` — `Chainstate`, `ChainstateManager`, `CheckBlock`, `ContextualCheckBlock*`, `ConnectBlock`, `DisconnectBlock`, `ActivateBestChain`, `ProcessNewBlock`, `ProcessNewBlockHeaders`.
- `src/kernel/chainstatemanager_opts.h` — startup options.
- `src/kernel/cs_main.h` / `cs_main.cpp` — the big lock.
- `src/kernel/chain.h` / `chain.cpp` — `ChainstateRole`.
- `src/checkqueue.h` — `CCheckQueue` (parallel script verification).
- `src/headerssync.h` / `headerssync.cpp` — `HeadersSyncState` (anti-DoS for header floods).
- `src/policy/policy.h` (for the policy-vs-consensus split, also see doc 10).
- `src/consensus/validation.h` — `BlockValidationState`, `TxValidationState`, validation result enums.

## Consensus-criticality

**Critical orchestration.** Bugs here can cause: forks, accidental hard forks (e.g. CVE-2018-17144), failure to recover from reorgs, accepting blocks that should be rejected, or the inverse.

## High-level API surface

### `ProcessNewBlock`

Pin: `src/validation.h:1261`. Entry point called when a complete block is received from a peer (or RPC `submitblock`).

```
ProcessNewBlock(block, force_processing, min_pow_checked, *new_block):
  CheckBlock(block, ...)                // context-free
  AcceptBlock(block, ...)               // adds to block index, writes to disk
  ActivateBestChain(...)                // possibly connects, possibly reorgs
```

### `ProcessNewBlockHeaders`

Pin: `src/validation.h:1275`. Entry point for headers-only message processing (the dominant case during IBD: we receive `headers` long before bodies).

Headers are validated independently (no chain context other than parent linkage and PoW), added to the block index, and noted as "header known, body not yet."

### `ActivateBestChain`

Pin: `src/validation.h:772` (declared at `Chainstate`). The function that owns chain selection. Loops:

```
ActivateBestChain:
  while true:
    pindexMostWork = FindMostWorkChain()        // walks block index for highest nChainWork
    if pindexMostWork == m_chain.Tip(): return  // already there
    ActivateBestChainStep(pindexMostWork)       // moves tip toward pindexMostWork by ≤1 block
```

`ActivateBestChainStep` handles **one step**: either connect a child of current tip, or disconnect the current tip (if reorganizing to a sibling).

### `ConnectBlock`

Pin: `src/validation.h:781`. The core of consensus validation. Given an `(block, pindex, view)`:

1. `CheckBlock` if not cached.
2. Apply BIP30 / BIP34 height-in-coinbase checks.
3. Compute script-verification flags from `GetBlockScriptFlags(pindex)`.
4. For each tx:
   - `CheckTxInputs` against the view (doc 04).
   - Increment sigop budget; reject if exceeded.
   - If not coinbase, dispatch each input's script verification to `CCheckQueue` (parallel).
   - `AddCoins` to the view; record undo entries.
5. Validate the block reward: `coinbase_value ≤ subsidy(height) + sum_fees`.
6. Validate witness commitment (BIP141).
7. Persist undo file segment.
8. Wait for all `CCheckQueue` workers to drain; abort if any signature failed.
9. Update the view's `BestBlock`.

### `DisconnectBlock`

Pin: `src/validation.h:779`. Mirror of `ConnectBlock`:

1. Read the corresponding `CBlockUndo` from `rev*.dat`.
2. For each tx (reversed):
   - Remove each of its outputs from the view.
   - Restore each of its inputs' prevouts from the undo data.
3. Update the view's `BestBlock` to the parent.

Returns a `DisconnectResult` indicating clean / failure / partial (the last is fatal: a partial disconnect means the chainstate is inconsistent on disk).

## `Chainstate` — one of possibly two chain states

Pin: `class Chainstate` — `src/validation.h:550`. Owns:

- `m_chain` — the active `CChain` (active-block-list).
- `m_coins_views` — the `CCoinsViewDB` + `CCoinsViewCache` stack.
- `m_mempool` — pointer to the mempool, **only** if this is the active chainstate (the background snapshot-validating chainstate has none).
- `m_blockman` (reference) — shared `BlockManager`.
- `m_chainman` (reference) — owning `ChainstateManager`.
- `m_from_snapshot_blockhash` — `nullopt` for the IBD chainstate; set if loaded via assumeutxo.

A node may have:
- **One chainstate** in steady state (the normal case).
- **Two chainstates** when an assumeutxo snapshot has been loaded but the background validation chain (validating from genesis through the snapshot height) hasn't caught up yet.

Methods (besides the ones above):
- `LoadGenesisBlock` — first-time init.
- `ResetBlockFailureFlags(pindex)` — clear `BLOCK_FAILED_*` on a subtree.
- `InvalidateBlock` — manually fail a block (for `invalidateblock` RPC, used in reorg testing).
- `PreciousBlock` — bump a block's sequence id so it wins tiebreakers.

## `ChainstateManager` — owner of one or two chainstates

Pin: `class ChainstateManager` — `src/validation.h:939`. The top-level object validation hangs off. Responsibilities:

- Owns the block index map (`m_block_index`, shared with `BlockManager`).
- Owns the optional **snapshot chainstate** and the **active chainstate** (which is either of the two).
- Provides `ProcessNewBlock`, `ProcessNewBlockHeaders`.
- Holds `m_options` — `ChainstateManagerOpts` bundle (network, datadir, signals).
- Owns the `CMainSignals` queue (ValidationInterface bus, doc 15).
- `LoadBlockIndexDB` / `LoadBlockIndex` — startup walk.

Threading: the manager itself doesn't add locks; methods declare what they need (`cs_main`, `m_chainstate_mutex`).

## `ChainstateRole`

Each chainstate is one of (`src/kernel/chain.h`):
- `NORMAL` — single chainstate (no snapshot).
- `ASSUMEDVALID` — the assumeutxo-loaded snapshot chainstate.
- `BACKGROUND` — the IBD chainstate running behind, validating ancestors of the snapshot.

`ValidationInterface::BlockConnected(role, …)` gets the role so subscribers (mempool, indexes) can decide whether to react.

## Script verification flags — `GetBlockScriptFlags`

Pin: `src/validation.cpp`. Computes the `SCRIPT_VERIFY_*` bitmask for a given block, based on:

- Buried-deployment heights for P2SH (BIP16), DERSIG (BIP66), CLTV (BIP65), CSV (BIP68/112/113), SegWit (BIP141), Taproot (BIP341).
- Always-on flags by current upstream defaults.

This is one of the highest-leverage functions to verify rigorously: a wrong flag at a given height = chain split.

## `CCheckQueue` — parallel script verification

Pin: `src/checkqueue.h`. A bounded-buffer thread pool. `ConnectBlock` enqueues per-input script checks; workers consume; results are aggregated. If any check fails, the queue short-circuits and all pending checks are cancelled.

Key invariant: scripts are dispatched in a fixed order so a deterministic "first failing input" can be reported in the error.

Worker count: `-par=<n>`, defaulting to CPU cores. CL port should mirror with `bordeaux-threads` or `lparallel`.

## `HeadersSyncState` — anti-DoS for header floods

Pin: `src/headerssync.h`. During IBD, an attacker could waste resources by sending a 80M-byte stream of low-work headers. Mitigation:

1. **Phase 1**: download the entire header chain, **compute total work**, *do not* store the headers persistently. Save only commitments (every Nth header's hash).
2. If total work < `nMinimumChainWork`: drop the peer.
3. **Phase 2**: re-download the same headers and now store + index them, cross-checked against the commitments from phase 1.

This means an attacker has to spend the full work to make a node accept their header chain.

## Mempool interaction

`Chainstate` has a back-pointer to `CTxMemPool`. On `ConnectBlock`:
- Remove block's txs from the mempool (`MempoolRemovalReason::BLOCK`).
- Trigger reorganization checks for any txs that conflict.

On `DisconnectBlock`:
- Add disconnected txs back to the mempool (subject to acceptance — they may no longer be valid).
- Reorged-out txs go through `DisconnectedBlockTransactions` (`src/kernel/disconnected_transactions.cpp`).

Pin: `DisconnectTip` — `src/validation.h:785` (note `EXCLUSIVE_LOCKS_REQUIRED(cs_main, m_mempool->cs)` — both locks held).

## State transitions on receive

```
Peer sends headers       → ProcessNewBlockHeaders
                           → headers added to block index with BLOCK_VALID_HEADER
                           → ChainstateManager possibly starts downloading bodies

Peer sends a block       → ProcessNewBlock
                           → CheckBlock (basic structure, PoW)
                           → AcceptBlock (write to disk, mark BLOCK_VALID_TRANSACTIONS)
                           → ActivateBestChain (possibly connect, possibly reorg)
                              → ConnectBlock for each step toward MostWork tip
                                 → CheckTxInputs, scripts via CCheckQueue
                                 → AddCoins / SpendCoin
                                 → write rev file
                                 → emit BlockConnected
                           → BLOCK_VALID_CHAIN
```

`BLOCK_VALID_*` and `BLOCK_FAILED_*` statuses live in `CBlockIndex::nStatus`. Status escalation is monotonic — once `BLOCK_FAILED_VALID`, never recoverable except via `reconsiderblock` RPC.

## Invariants & assumptions

1. **`cs_main` is held during all validation state mutations.** Reads of mutable state without `cs_main` are bugs.
2. **`Chainstate::m_chain` reflects `m_coins_views->BestBlock()`** at all stable points. Between `ConnectBlock` calls within `ActivateBestChainStep`, the chain has moved forward but the cache may have unflushed entries.
3. **`m_chain.Tip()` always has `BLOCK_VALID_CHAIN`** status.
4. **A reorg disconnects from the current tip to the common ancestor first**, then connects toward the new tip — atomic in failure semantics, but each disconnect/connect persists separately.
5. **Script verification is order-independent** across inputs (within a block); `CCheckQueue` exploits this.
6. **`ProcessNewBlock` is idempotent** for already-known blocks (does nothing if `pindex->IsValid(BLOCK_VALID_TRANSACTIONS)`).

## Historical quirks

- **CVE-2018-17144**: combining `assumevalid` (which skips signature checks) with a missing duplicate-input check let a hand-crafted block double-spend within itself and have it accepted by older nodes. Fix: re-check no-duplicate-inputs unconditionally, even in `CheckTransaction` and again in `CheckTxInputs`.
- **BIP30 enforcement edge**: between height 91 880 (last grandfathered BIP30 collision) and BIP34 activation (227 931), there's a window where BIP30 must be checked. After BIP34, it's structurally impossible.
- **`assumevalid` interacts with full reindex**: when `-reindex` runs over historical chain, signatures are not re-checked for blocks ancestral to `assumevalid`. This is fine *iff* the historical chain hasn't been tampered with — and the block-hash chain commitment makes tampering detectable.
- **Older code had a "premature spend of coinbase" check at one place and a "BIP30 duplicate" check at another**; these have been consolidated.

## BIP references

| Subject | BIP |
|---------|-----|
| Headers-first IBD | (no BIP; design choice) |
| Reorg semantics | (no BIP; design choice) |
| Buried deployments | BIP90 |
| Soft fork activation | BIP9 / BIP8 |

## Lisp considerations

- **Single chainstate first.** Get the normal-mode path working. Add background/snapshot chainstates only after assumeutxo (doc 09) is implemented.
- **Lock granularity.** `cs_main` is convenient but coarse. A Lisp port can model state inside an actor (single-threaded "validation thread" that processes a queue of `(:process-block …)` / `(:process-headers …)` / `(:flush) …` messages). The actor model eliminates the lock entirely — at the cost of explicit message handling. Trade-off worth a separate design decision.
- **`CCheckQueue` analog.** A thread pool with a single shared queue per `ConnectBlock` call. `lparallel:pmap` is simple to use here; cancellation on first failure needs explicit signal flag.
- **State machine for block status.** Define a `defstruct block-index` with an explicit `status` keyword + bitset. Status transitions through a small `(set-block-status pindex …)` helper that enforces monotonicity.
- **Validation result type.** A condition hierarchy: `validation-failure` → `consensus-failure` / `policy-failure` / `error-state`. Make sure consensus failures are clearly distinguishable from system errors (DB read fail, etc.) — different remediation.
- **Differential testing against Bitcoin Core.** This subsystem is the highest-value to drive against Core. A "shadow validator" mode where the Lisp impl runs every block through both Core (via libbitcoinkernel FFI) and itself, comparing every consensus output, is the gold-standard test harness. See doc 16.

## Open questions

- Headers-first sync — implement immediately or do blocks-first first? Headers-first is the modern path; blocks-first is simpler but slow and unsafe for IBD. Recommendation: blocks-first for early reorg testing, headers-first before mainnet IBD.
- Reorg testing — building a regtest-flavored harness that drives reorgs of various depths is critical infrastructure. Probably a sibling project (`bitcoin-lisp-tests`) but informed by what's here.
- Script verification cancellation latency — when a block's first input fails, how aggressively to cancel the rest. Worth measuring.
- assumevalid handling — at what block to default. A configuration knob, but the default should track Bitcoin Core's `Consensus::Params::defaultAssumeValid`.
