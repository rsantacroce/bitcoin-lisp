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

## Algorithms (Lisp pseudocode)

### `process-new-block` — top-level entry from net_processing

```lisp
(defun process-new-block (chainman block
                          &key force-processing min-pow-checked)
  "Validate a complete block. Adds it to the block index, writes to disk,
   and triggers chain activation. Idempotent for known blocks."
  (with-lock-held ((chainman-cs-main chainman))
    ;; 1) Context-free structural check + PoW.
    (multiple-value-bind (ok err)
        (check-block block (chainman-params chainman))
      (unless ok
        (return-from process-new-block (values nil err))))
    ;; 2) Header acceptance: add header to block index (if new).
    (let ((index (accept-block-header (block-header block) chainman
                                      :min-pow-checked min-pow-checked)))
      (when (null index)
        (return-from process-new-block (values nil :duplicate-or-invalid-header)))
      ;; 3) Block-body acceptance: write to disk, mark VALID_TRANSACTIONS.
      (accept-block block index chainman :force force-processing)
      ;; 4) Try to activate the best chain.
      (activate-best-chain chainman))))
```

### `check-block` — context-free

```lisp
(defun check-block (block params &key (check-pow t) (check-merkle t))
  (let ((hdr (block-header block)))
    (cond
      ;; PoW.
      ((and check-pow
            (not (check-proof-of-work (compute-block-hash hdr)
                                       (cblockheader-nbits hdr) params)))
       (values nil :bad-pow))
      ;; First tx must be the coinbase, only one coinbase.
      ((or (null (block-txs block))
           (not (coinbase-p (first (block-txs block))))
           (some #'coinbase-p (rest (block-txs block))))
       (values nil :bad-cb-structure))
      ;; Each tx is well-formed.
      ((some (lambda (tx)
               (multiple-value-bind (ok err) (check-transaction tx)
                 (declare (ignore err))
                 (not ok)))
             (block-txs block))
       (values nil :bad-tx-in-block))
      ;; Weight ≤ MAX_BLOCK_WEIGHT.
      ((> (block-weight block) +max-block-weight+)
       (values nil :bad-blk-weight))
      ;; Merkle root commits to txids.
      ((and check-merkle
            (not (equalp (block-merkle-root (mapcar #'compute-txid (block-txs block)))
                         (cblockheader-merkle-root hdr))))
       (values nil :bad-merkle-root))
      ;; Pessimistic sigop check (legacy + P2SH bounded; witness too late at this stage).
      ((> (block-sigop-cost-pessimistic block) +max-block-sigops-cost+)
       (values nil :bad-blk-sigops))
      (t (values t nil)))))
```

### `connect-block` — main consensus loop

```lisp
(defun connect-block (chainstate block index view)
  "Apply BLOCK to VIEW. Computes script-verify flags, dispatches to
   the check queue, persists undo. Returns (VALUES OK ERR FEES SIGOPS)."
  (let* ((params (chainstate-params chainstate))
         (height (cblockindex-height index))
         (flags  (get-block-script-flags index params))
         (check-queue (chainstate-check-queue chainstate))
         (block-undo (make-block-undo))
         (total-fees 0)
         (total-sigops 0))
    ;; 1) check-block (idempotent if cached).
    (unless (cblockindex-checked-p index)
      (multiple-value-bind (ok err) (check-block block params)
        (unless ok (return-from connect-block (values nil err 0 0)))))
    ;; 2) BIP30 enforcement (the *coinbase* must not produce a duplicate
    ;;    txid colliding with an unspent UTXO).
    (cond
      ((or (>= height (consensus-params-bip34-height params))
           (bip30-grandfather-p (compute-txid (first (block-txs block))) height))
       ;; OK — skip BIP30 check (BIP34 makes collisions impossible, or
       ;; the block is grandfathered).
       )
      ((some (lambda (i)
               (let ((coin (get-coin view
                                     (make-outpoint
                                       (compute-txid (first (block-txs block)))
                                       i))))
                 (and coin (not (coin-spent-p coin)))))
             (loop for i below (length (tx-outputs (first (block-txs block))))
                   collect i))
       (return-from connect-block (values nil :bad-bip30 0 0))))
    ;; 3) Per-tx checks.
    (loop for tx in (block-txs block)
          for tx-idx from 0
          for tx-undo = (make-tx-undo)
          do (cond
               ((coinbase-p tx)
                ;; Coinbase has no inputs to verify and no script verification.
                (add-coins view tx height)
                (incf total-sigops (get-legacy-sigop-count tx)))
               (t (multiple-value-bind (ok fee err)
                      (check-tx-inputs tx view height)
                    (unless ok
                      (return-from connect-block (values nil err 0 0))))
                  (incf total-fees fee)
                  (incf total-sigops (get-transaction-sigop-cost tx view flags))
                  (when (> total-sigops +max-block-sigops-cost+)
                    (return-from connect-block (values nil :bad-blk-sigops 0 0)))
                  ;; Sequence locks.
                  (multiple-value-bind (h t-)
                      (calculate-sequence-locks tx view index)
                    (unless (evaluate-sequence-locks (list h t-) index)
                      (return-from connect-block
                        (values nil :bad-non-final 0 0))))
                  ;; Spend inputs, record undo.
                  (loop for in in (tx-inputs tx)
                        for spent = (make-coin)
                        do (cache-spend-coin view (txin-prevout in)
                                              (lambda (c) (setf spent c)))
                           (push spent (tx-undo-prevouts tx-undo)))
                  ;; Dispatch script checks to the parallel queue.
                  (loop for in in (tx-inputs tx)
                        for in-idx from 0
                        for coin = (get-coin view (txin-prevout in))
                        do (enqueue-script-check check-queue
                             (make-script-check
                               :tx tx :input-index in-idx
                               :script-pubkey (coin-script-pubkey coin)
                               :amount (coin-value coin)
                               :flags flags
                               :sigversion (compute-sig-version coin flags))))
                  (add-coins view tx height)))
             (push tx-undo (block-undo-tx-undos block-undo)))
    ;; 4) Wait for script-check queue to drain.
    (multiple-value-bind (ok err) (drain-script-checks check-queue)
      (unless ok (return-from connect-block (values nil err 0 0))))
    ;; 5) Coinbase reward correctness.
    (let* ((subsidy (get-block-subsidy height params))
           (cb-out (reduce #'+ (tx-outputs (first (block-txs block)))
                           :key #'txout-value)))
      (when (> cb-out (+ subsidy total-fees))
        (return-from connect-block (values nil :bad-cb-amount 0 0))))
    ;; 6) Witness commitment (BIP141).
    (unless (verify-witness-commitment block)
      (return-from connect-block (values nil :bad-witness-commitment 0 0)))
    ;; 7) Persist block-undo.
    (write-undo (chainstate-blockman chainstate) block-undo
                (cblockheader-prev-hash (block-header block)))
    ;; 8) Update view's best block.
    (setf (coins-view-best-block view) (compute-block-hash (block-header block)))
    (values t nil total-fees total-sigops)))
```

### `disconnect-block`

```lisp
(defun disconnect-block (chainstate block index view)
  "Roll back BLOCK from VIEW using the on-disk block-undo. Returns one of
   :ok / :failure / :unclean (latter means partial disconnect — chainstate
   is now inconsistent and must be re-synced)."
  (let ((block-undo (read-undo (chainstate-blockman chainstate)
                               (cblockindex-undo-pos index)
                               (cblockheader-prev-hash (block-header block)))))
    (handler-case
        (progn
          (undo-block view block block-undo)
          (setf (coins-view-best-block view)
                (cblockheader-prev-hash (block-header block)))
          :ok)
      (error () :unclean))))
```

### `activate-best-chain` — main loop

```lisp
(defun activate-best-chain (chainman &key force-tip)
  "Move the active chain toward FindMostWorkChain. Releases cs_main
   between steps so other threads (network, RPC) can make progress."
  (with-lock-held ((chainman-cs-main chainman))
    (loop
      (let* ((chainstate (chainman-active-chainstate chainman))
             (target (or force-tip (find-most-work-chain chainstate))))
        (when (or (null target)
                  (eq target (chain-tip (chainstate-chain chainstate))))
          (return))                              ; already at target
        ;; One step toward target.
        (activate-best-chain-step chainstate target)
        ;; Briefly drop the lock to let other threads advance.
        (with-lock-released ((chainman-cs-main chainman))
          (sleep 0))))))

(defun activate-best-chain-step (chainstate target)
  "Either disconnect the current tip or connect a child toward TARGET."
  (let* ((chain (chainstate-chain chainstate))
         (current-tip (chain-tip chain))
         (fork (find-fork chain target)))
    (cond
      ;; If target is an ancestor of current tip → impossible (target should
      ;; have more work). Treated as a no-op.
      ((null fork)
       (error "activate-best-chain-step: target has no fork with active chain"))
      ;; If current tip is not at fork → disconnect.
      ((not (eq current-tip fork))
       (disconnect-tip chainstate))
      ;; Else connect the next-block-after-fork-toward-target.
      (t (let ((next (next-block-toward chain target)))
           (connect-tip chainstate next))))))
```

### `find-most-work-chain`

```lisp
(defun find-most-work-chain (chainstate)
  "Walk the block index looking for the leaf with highest nChainWork
   that has the data we need to apply. Skips BLOCK_FAILED_VALID subtrees."
  (let ((best nil))
    (maphash (lambda (hash index)
               (declare (ignore hash))
               (when (and (cblockindex-has-data-p index)
                          (not (block-failed-p index))
                          (or (null best)
                              (> (cblockindex-chain-work index)
                                 (cblockindex-chain-work best))))
                 (setf best index)))
             (chainman-block-index (chainstate-chainman chainstate)))
    best))
```

### `headers-sync-state` two-phase

```lisp
(defstruct headers-sync-state
  (peer-id nil)
  (phase :pre-sync)                              ; :pre-sync or :redownload
  (commitments '())                              ; locator: every Nth header hash
  (total-work 0)
  (commit-stride 600)
  (downloaded-since-last 0))

(defun process-headers (state headers params)
  "Drive the two-phase header-sync. Returns one of:
     :need-more   — keep pulling
     :enough      — total work ≥ minimum-chain-work, switch to redownload
     :fail        — peer is sending low-work garbage, drop them
     :done        — re-download phase complete, headers are now stored."
  (case (headers-sync-state-phase state)
    (:pre-sync
     (loop for h in headers do
       (incf (headers-sync-state-total-work state)
             (get-block-proof (cblockheader-nbits h)
                              (consensus-params-pow-limit params)))
       (incf (headers-sync-state-downloaded-since-last state))
       (when (zerop (mod (headers-sync-state-downloaded-since-last state)
                         (headers-sync-state-commit-stride state)))
         (push (compute-block-hash h) (headers-sync-state-commitments state))
         (setf (headers-sync-state-downloaded-since-last state) 0)))
     (cond
       ((>= (headers-sync-state-total-work state)
            (consensus-params-min-chain-work params))
        (setf (headers-sync-state-phase state) :redownload)
        (setf (headers-sync-state-commitments state)
              (nreverse (headers-sync-state-commitments state)))
        :enough)
       (t :need-more)))
    (:redownload
     ;; Re-fetch headers; cross-check against commitments at stride boundaries.
     ...)))
```

## Edge cases (explicit enumeration)

1. **A reorg that disconnects below `assumevalid`**: at this depth, ancestors were validated without re-checking scripts. After disconnect, scripts must be re-checked on the *new* tip's path. Bitcoin Core handles this by NOT skipping checks during disconnect/reconnect.
2. **A block that is structurally valid but its parent is `BLOCK_FAILED_VALID`**: must be rejected without trying to validate it (`BLOCK_FAILED_CHILD`). Failure-propagation through the index tree.
3. **`reconsiderblock` RPC**: clears `BLOCK_FAILED_*` flags on a subtree. Don't forget to re-trigger `activate-best-chain` after.
4. **A peer feeding low-work headers**: the two-phase headers-sync drops them in phase 1; never spends memory on storage.
5. **Equal-work tips**: tiebreak by `nSequenceId` (the order of first acceptance). Once tied, *prefer the existing tip* — don't reorg for no work gain (anti-thrash).
6. **`PreciousBlock` RPC**: bumps a block's sequence id to make it win the tiebreaker on the next `activate-best-chain`. Used for testing.
7. **`InvalidateBlock` RPC**: marks `BLOCK_FAILED_VALID` and triggers a reorg back to the next-best valid tip.
8. **Mempool re-insertion after disconnect**: each tx from the disconnected block is reconsidered for the mempool. Some will fail (no longer valid against new chain state — e.g. their parent was double-spent in the new chain).
9. **`cs_main` is held during `connect-block` and `disconnect-block`**: but released between activate-best-chain-step iterations so other threads can make progress. A correctness-preserving Lisp port can simplify by serializing all chain mutations through a single thread (no lock needed).
10. **Partial disconnect = `DISCONNECT_UNCLEAN`**: chainstate is now inconsistent on disk. Recovery: refuse to start until repaired (reindex).
11. **A new block whose body arrives before the headers**: in modern Core, this is impossible (headers-first). Defensive: reject + request headers first.
12. **`assumevalid = 0`**: turns off the optimization entirely. All scripts re-verified.
13. **`min-pow-checked = false`**: the caller hasn't verified PoW. `process-new-block` must do it.
14. **A block that "wins" by sequence-id but loses by chain-work**: tiebreaker only fires on EQUAL chain-work. A higher-work block always wins.
15. **Concurrent `submitblock` and P2P `block` for the same hash**: idempotent — second call returns "duplicate" without re-validating.

## Test corpus

| Source | What |
|--------|------|
| Regtest reorg unit test | Mine 5 on chain A, mine 6 on chain B, expect reorg to B. Both Lisp and Core should reach the same tip hash. |
| Mainnet replay through height 481 824 (SegWit activation) | Two months of mainnet data; lots of fork-activation edge cases. |
| `validation_tests.cpp` (Core test) | Translate the scenarios into Lisp unit tests. |
| `assumevalid` edge | Set `assumevalid` to a high block, validate a chain through it, then to a slightly *lower* block — script-check skipping windows differ. |
| Cross-impl RPC diff | After every regtest block, assert all of these match Core: `getblockchaininfo.bestblockhash`, `getblockchaininfo.work`, `getblockchaininfo.size_on_disk`, `gettxoutsetinfo.hash_serialized_3`, `gettxoutsetinfo.total_amount`, `getblock <h> 0` (raw hex). |
| Headers-sync flood test | Have a fake peer feed 1M low-work headers; the Lisp impl must drop the peer in phase 1 (verify no memory growth). |
| Reorg-invariance property test | apply A, apply B, disconnect B, disconnect A → UTXO hash equals pre-A value. |

## Differential testing harness (replaces the kernel oracle)

This subsystem is the highest-value differential target. The recommended harness:

```
+------------------+         +------------------+
| Lisp Bitcoin     |         | bitcoind         |
| impl (validator) |         | -regtest         |
| started fresh    |         | -server          |
|                  |         | -rpcport=18443   |
+--------+---------+         +--------+---------+
         |                            |
         |  diff-test harness         |
         | -----+------------+------- |
         |      |            |        |
         v      v            v        v
   identical    identical    identical
   tx stream    block stream RPC queries
        |            |            |
        |    "submitblock <hex>"  |
        |  ----+--------------+-> |
        |      |              |   |
        |      v              v   |
        |   chainstate     chainstate
        |      |              |   |
        +------+              +---+---+
               v                      v
       gettxoutsetinfo            gettxoutsetinfo
       getblockchaininfo          getblockchaininfo
       getrawmempool              getrawmempool
       (lisp-side equivalents)
                  \             /
                   compare bytes
                       |
                   on mismatch:
                       |
                  capture (block-hash, tx, …) →
                   bisect to a single transaction →
                   capture (script, sighash, flags) →
                   add to script_tests.json-style regression
```

Implementation: a single CL function `(verify-against-core block)` that calls Core via JSON-RPC over a local HTTP socket, gets back the canonical answer, validates the Lisp impl produces the same chain state, and signals a `divergence` condition on any mismatch. Run continuously during dev; gate CI on it.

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
- **Differential testing against Bitcoin Core, out-of-process.** This subsystem is the highest-value to drive against Core. The harness: launch `bitcoind -regtest -server` alongside the Lisp impl, drive both with identical block sequences (either by P2P, by `submitblock`, or by replaying `blk*.dat` from disk), and after every block compare `gettxoutsetinfo.hash_serialized_3`, `getblockchaininfo`, `getrawmempool` (when in scope), and `getrawtransaction` outputs. First divergence is the bug. See doc 16 and the cross-cutting testing section in doc 00.

## Open questions

- Headers-first sync — implement immediately or do blocks-first first? Headers-first is the modern path; blocks-first is simpler but slow and unsafe for IBD. Recommendation: blocks-first for early reorg testing, headers-first before mainnet IBD.
- Reorg testing — building a regtest-flavored harness that drives reorgs of various depths is critical infrastructure. Probably a sibling project (`bitcoin-lisp-tests`) but informed by what's here.
- Script verification cancellation latency — when a block's first input fails, how aggressively to cancel the rest. Worth measuring.
- assumevalid handling — at what block to default. A configuration knob, but the default should track Bitcoin Core's `Consensus::Params::defaultAssumeValid`.
