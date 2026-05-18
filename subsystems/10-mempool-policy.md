# 10 — Mempool & policy

> Status: skeleton.

## Purpose

The mempool is the staging area for unconfirmed transactions: where a node holds txs it has accepted as **policy-valid** but that haven't been mined yet. **Policy** (this layer) is a strict superset of consensus — every policy-valid tx is consensus-valid, but a tx may be consensus-valid and still policy-rejected (e.g. non-standard scripts, dust, too-low feerate).

Mempool decisions are **operational, not consensus**: two nodes with different policy can disagree about which unconfirmed transactions to keep, but as long as they both honor consensus when a block arrives, they stay in sync.

The mempool also feeds block-template construction (for miners and stratum-like services), drives fee estimation, and provides input to RBF / package relay / TRUC v3 logic.

## Source roots

- `src/txmempool.h` / `txmempool.cpp` — `CTxMemPool`, `CTxMemPoolEntry`, mempool data structures and queries.
- `src/validation.cpp` — `MemPoolAccept`, `AcceptToMemoryPool`, `ProcessNewPackage` (yes — policy lives partly inside validation.cpp).
- `src/policy/` — policy primitives:
  - `policy.h` / `policy.cpp` — standardness checks (`IsStandardTx`, `IsStandardScriptPubKey`), dust threshold, `STANDARD_SCRIPT_VERIFY_FLAGS`.
  - `rbf.h` / `rbf.cpp` — Replace-By-Fee (BIP125).
  - `packages.h` / `packages.cpp` — package validation.
  - `truc_policy.h` / `truc_policy.cpp` — TRUC v3 transactions (BIP431, package limits).
  - `ephemeral_policy.h` / `ephemeral_policy.cpp` — ephemeral anchors.
  - `feerate.h` / `feerate.cpp` — `CFeeRate` type.
  - `fees/` — fee estimator.
  - `settings.h` / `settings.cpp` — `-policy*` argument plumbing.
- `src/cluster_linearize.h` — chunk-based cluster linearization (the post-2024 mempool ordering algorithm).
- `src/txgraph.h` / `txgraph.cpp` — the cluster graph data structure.
- `src/kernel/disconnected_transactions.h` / `disconnected_transactions.cpp` — reorg-induced re-acceptance.
- `src/kernel/mempool_*` — kernel-exposed types (`mempool_options.h`, `mempool_limits.h`, `mempool_removal_reason.h`, `mempool_entry.h`).
- `src/node/mempool_persist.h` — mempool.dat save/load.
- `src/node/mini_miner.h` — fee-tip estimator used by RBF.
- `doc/policy/` — design docs: `mempool-design.md`, `mempool-replacements.md`, `mempool-terminology.md`, `packages.md`.

## Consensus-criticality

**Non-critical (policy/operational).** None of these rules is enforced when validating an incoming block. They affect what a *miner* will include, what is *relayed*, and what is *evicted* under pressure.

The split between consensus and policy is a deliberate design property. Any reimplementation must keep it clean — adding a "policy check" to the block-acceptance path is a chain split.

## `CTxMemPoolEntry`

Per-tx record. Fields (`src/kernel/mempool_entry.h`):

- `tx` — `CTransactionRef`.
- `nFee`, `nTxWeight`, `nUsageSize` (memory footprint).
- `nTime` (when accepted).
- `nHeight` (chain tip at acceptance).
- `entry_sequence` (monotonic ID for ordering ties).
- `m_count_with_descendants`, `m_size_with_descendants`, `m_mod_fees_with_descendants` (cached cluster statistics).
- Same with ancestors.
- `m_sig_op_cost` — total sigop cost.

The cached aggregates allow O(1) checks against ancestor/descendant limits without re-walking.

## `CTxMemPool`

Pin: `class CTxMemPool` — `src/txmempool.h:186`. Lock: `mempool_cs_mempool` (often `pool.cs`). Holds:

- `mapTx` — multi-indexed container (boost.multi_index): by txid, by wtxid, by time, by descendant fee score, by ancestor fee score.
- `mapNextTx` — outpoint → tx that spends it (for conflict detection).
- `mapDeltas` — manual fee deltas (for `prioritisetransaction` RPC).
- A `TxGraph` — the cluster graph (post-cluster-mempool refactor).

Operations:

- `addUnchecked(entry)` — bypasses validation (caller has already done it).
- `removeRecursive(tx, reason)` — evicts a tx and all descendants.
- `removeForBlock(vtx, height)` — after a block confirms, drop those txs and any conflicts.
- `TrimToSize(sizelimit)` — eviction by ascending feerate-tip until under limit.
- `Expire(time)` — drop txs older than `DEFAULT_MEMPOOL_EXPIRY = 336h` (2 weeks).
- `info(txid)` — query.

## `MemPoolAccept` — the acceptance pipeline

Pin: `src/validation.cpp` (`class MemPoolAccept`). Implements `AcceptToMemoryPool`. Per-tx phases:

1. **PreChecks** — `CheckTransaction` (consensus), non-standardness check, locktime check, sigop cost vs standardness limit, signal flags compatibility (RBF, TRUC).
2. **PolicyScriptChecks** — script verification under `STANDARD_SCRIPT_VERIFY_FLAGS` (stricter than consensus; rejects e.g. unknown witness programs).
3. **ConsensusScriptChecks** — script verification under `MANDATORY_SCRIPT_VERIFY_FLAGS` (the actual consensus flags for the next block). Splitting these allows non-standard-but-consensus-valid txs to be rejected from the mempool without faking consensus-invalidity.
4. **PackageChecks** — if a package (set of related txs submitted together), recheck against package-level limits.
5. **Replace** — if the tx replaces conflicting mempool txs, run RBF logic.
6. **Finalize** — insert into `mapTx`, update graph, fire `TransactionAddedToMempool`.

Failures yield `MempoolAcceptResult::ResultType` values (success / invalid / mempool-limit / package-failure / etc.).

## Policy checks (`policy.cpp`)

### Standardness

`IsStandardTx`:
- Version in {1, 2, 3} (TRUC adds 3 conditionally).
- Weight ≤ `MAX_STANDARD_TX_WEIGHT` (400 000).
- No more than `MAX_P2SH_SIGOPS` (15) per P2SH input.
- Each input's scriptSig is push-only AND no more than 1650 bytes.
- Each output's scriptPubKey is one of a fixed set of recognized patterns (`IsStandardScriptPubKey`):
  - P2PKH, P2SH, P2WPKH, P2WSH, P2TR.
  - `OP_RETURN` with ≤ 80 bytes of data, exactly one allowed per tx.
  - "Bare" multisig with up to 3 keys (configurable).
  - Witness programs of unknown future versions (relayed but not actively created).
- No output is "dust" (below `GetDustThreshold(out)`).

### Dust

`GetDustThreshold(out, dustRelayFee)` ≈ `(serialized_output_size + estimated_input_size) * dustRelayFee / 1000`. The intuition: a "dust" output costs more to spend (in fees) than it's worth.

### `STANDARD_SCRIPT_VERIFY_FLAGS` vs `MANDATORY_SCRIPT_VERIFY_FLAGS`

`MANDATORY_*` = consensus flags. `STANDARD_*` = mandatory + every active "discourage upgradable" flag + `WITNESS_PUBKEYTYPE`, `CONST_SCRIPTCODE`, `NULLDUMMY`, etc. Pin: `src/policy/policy.h`.

## RBF — Replace-By-Fee (BIP125)

`src/policy/rbf.h`. A tx can replace conflicting mempool txs if and only if:

1. (BIP125 signaling) At least one input of the *original* tx has `nSequence < 0xfffffffe` (i.e. it "opts in" to replacement). Bitcoin Core now also supports **full-RBF** (`-mempoolfullrbf=1`), which removes this gate.
2. The replacement has strictly higher feerate than every replaced tx.
3. The replacement's absolute fee ≥ sum(replaced fees) + min-relay-fee × replacement_size (pays for its own relay).
4. The number of evicted txs (`MAX_REPLACEMENT_CANDIDATES = 100`) is bounded.
5. The replacement doesn't introduce new unconfirmed parents that weren't in the original's ancestry (anti-pin protection).
6. The replacement is not "TRUC v3" replacing a non-TRUC tx (and vice versa).

### TRUC (BIP431, "topologically restricted until confirmation")

Tx version 3. Restrictive package limits (single parent, single child, max weight) but in exchange has a more permissive RBF: a child can be replaced regardless of feerate ranking by an unrelated higher-fee tx. Pin: `src/policy/truc_policy.cpp`.

## Packages

`src/policy/packages.cpp`. A package = a small group (≤ 25) of related transactions that should be accepted as a unit. Use case: lightning-channel CPFP where a low-fee parent and a high-fee child must travel together.

Package acceptance rules:
- All txs are linked (each is an ancestor or descendant of at least one other).
- Aggregate feerate (sum_fees / sum_size) must meet relay threshold.
- Per-tx and per-package weight limits.

`ProcessNewPackage` is the entrypoint. The current implementation is "1-parent-1-child" only (the most common CPFP shape); broader package types are roadmap.

## Cluster mempool & linearization

Post-2024, the mempool is internally represented as a graph of **clusters** (connected components under "spends" relation). Each cluster is **linearized** into chunks, ordered by chunk feerate. Chunks become the units of:

- **Block-template construction**: the miner takes chunks in order until the block fills.
- **Eviction**: low-feerate chunks at the back of the linearization are dropped first.
- **RBF**: replacement evaluated by comparing feerate diagrams (cumulative-fee vs cumulative-size curves).

Pin: `src/cluster_linearize.h`, `src/txgraph.h`, `doc/policy/mempool-design.md`.

## Disconnected transactions

When a block is disconnected (reorg), its txs were already removed from the mempool when it was first connected. The undo provides them back. They are pushed to `DisconnectedBlockTransactions` (`src/kernel/disconnected_transactions.cpp`), which trims to size and tries to re-add each tx to the mempool after the reorg settles.

## Persistence

`src/node/mempool_persist.cpp`: `mempool.dat` saved on shutdown, restored on startup. Format: a vector of `(tx, fee, time, height, delta)` plus the mapDeltas. Versioned.

## Fee estimation

`src/policy/fees/` (separate directory). Estimates the fee rate likely to get a tx confirmed within N blocks. Used by wallet RPC `estimatesmartfee`. Independent of the mempool's eviction logic.

## Algorithms (Lisp pseudocode)

### `accept-to-mempool` — pipeline entry

```lisp
(defun accept-to-mempool (mempool tx chainstate)
  "Returns (VALUES STATUS DETAIL) — STATUS one of :ok :invalid :package-needed
   :replaced :too-low-fee. DETAIL is a keyword for the rejection reason."
  ;; 1) PreChecks: context-free + cheap policy.
  (multiple-value-bind (ok err) (pre-checks tx chainstate)
    (unless ok (return-from accept-to-mempool (values :invalid err))))
  ;; 2) Inputs available?
  (multiple-value-bind (view ok err) (build-view-for-tx tx mempool chainstate)
    (unless ok (return-from accept-to-mempool (values :invalid err)))
    ;; 3) Standardness of script-pubkeys (output sides + dust).
    (multiple-value-bind (ok err) (policy-output-checks tx view)
      (unless ok (return-from accept-to-mempool (values :invalid err))))
    ;; 4) Conflicts → RBF eligibility.
    (let ((conflicts (find-conflicting-mempool-txs mempool tx)))
      (when conflicts
        (multiple-value-bind (ok err)
            (check-rbf-eligibility mempool tx conflicts)
          (unless ok (return-from accept-to-mempool (values :invalid err))))))
    ;; 5) Fee / feerate threshold.
    (let* ((fee (calculate-tx-fee tx view))
           (size (tx-virtual-size tx))
           (feerate (/ fee size)))
      (when (< feerate (mempool-min-relay-feerate mempool))
        (return-from accept-to-mempool (values :too-low-fee :min-relay-fee))))
    ;; 6) Policy script checks (stricter flags).
    (multiple-value-bind (ok err)
        (policy-script-checks tx view +standard-script-verify-flags+)
      (unless ok (return-from accept-to-mempool (values :invalid err))))
    ;; 7) Consensus script checks (would the next block accept it?).
    (multiple-value-bind (ok err)
        (consensus-script-checks tx view (get-next-block-script-flags chainstate))
      (unless ok (return-from accept-to-mempool (values :invalid err))))
    ;; 8) Ancestor / descendant limits.
    (multiple-value-bind (ok err) (check-cluster-limits mempool tx view)
      (unless ok (return-from accept-to-mempool (values :invalid err))))
    ;; 9) Commit: remove conflicts, insert tx, emit TransactionAddedToMempool.
    (when conflicts (mempool-remove-recursive mempool conflicts :replaced))
    (mempool-insert mempool tx :view view :fee fee :size size)
    (emit-validation-signal :transaction-added-to-mempool tx)
    (values :ok nil)))
```

### `is-standard-tx`

```lisp
(defun is-standard-tx (tx mempool-config)
  "Pre-input policy. Returns (VALUES OK REASON)."
  (cond
    ((not (member (tx-version tx) (mempool-allowed-tx-versions mempool-config)))
     (values nil :tx-version-not-standard))
    ((> (tx-weight tx) +max-standard-tx-weight+)
     (values nil :tx-too-large))
    ((some (lambda (in)
             (or (> (length (txin-script-sig in)) +max-standard-scriptsig-size+)
                 (not (script-push-only-p (txin-script-sig in)))))
           (tx-inputs tx))
     (values nil :scriptsig-not-pushonly-or-too-large))
    (t
     (let ((op-return-count 0))
       (dolist (out (tx-outputs tx))
         (unless (is-standard-script-pubkey-p (txout-script-pubkey out))
           (return-from is-standard-tx (values nil :scriptpubkey-not-standard)))
         (when (op-return-p (txout-script-pubkey out))
           (incf op-return-count)
           (when (> (op-return-data-size (txout-script-pubkey out))
                    +max-op-return-relay+)
             (return-from is-standard-tx (values nil :op-return-too-large))))
         (when (is-dust-p out (mempool-dust-relay-fee mempool-config))
           (return-from is-standard-tx (values nil :dust))))
       (when (> op-return-count 1)
         (return-from is-standard-tx (values nil :multi-op-return)))
       (values t nil)))))
```

### RBF eligibility (BIP125 + full-RBF + TRUC)

```lisp
(defun check-rbf-eligibility (mempool replacement conflicts)
  "BIP125 + full-RBF rules. Returns (VALUES OK REASON)."
  (let* ((full-rbf-enabled (mempool-full-rbf-p mempool))
         (any-signaling
           (some (lambda (tx)
                   (some (lambda (in) (< (txin-sequence in) #xfffffffe))
                         (tx-inputs tx)))
                 conflicts)))
    (cond
      ;; BIP125 rule 1: must signal (unless full-RBF is on).
      ((and (not full-rbf-enabled) (not any-signaling))
       (values nil :replacement-not-signaled))
      ;; Number of evicted txs cap.
      ((> (count-descendants-of-set mempool conflicts)
          +max-bip125-replacement-candidates+)
       (values nil :too-many-replacements))
      ;; Feerate must strictly exceed each replaced.
      ((let ((repl-feerate (tx-feerate replacement)))
         (some (lambda (tx) (<= repl-feerate (tx-feerate tx))) conflicts))
       (values nil :replacement-not-higher-feerate))
      ;; Absolute fee must cover relay of replacement on top of sum-of-replaced.
      ((< (tx-fee replacement)
          (+ (reduce #'+ conflicts :key #'tx-fee)
             (mempool-min-relay-fee-for replacement)))
       (values nil :replacement-fee-too-low))
      ;; Pin defence: no new unconfirmed parents that weren't in the originals.
      ((replacement-introduces-new-unconfirmed-parent-p mempool replacement conflicts)
       (values nil :replacement-adds-new-parent))
      ;; TRUC mixing.
      ((not (truc-compatible-p replacement conflicts))
       (values nil :truc-mismatch))
      (t (values t nil)))))
```

### Cluster linearization (conceptual)

For each cluster (connected component under "spends" relation):

```
linearize(cluster):
  while cluster non-empty:
    chunk ← highest-feerate topologically-prefix subset of cluster
    emit chunk
    remove chunk from cluster
```

Chunks are emitted in monotonically-decreasing feerate order; the union of clusters is merge-sorted by chunk feerate to give the mempool's global linearization. Block-template construction = prefix of this linearization that fits in `MAX_BLOCK_WEIGHT`. Eviction = suffix.

The "highest-feerate prefix" subproblem is solved by an LP relaxation in `cluster_linearize.h`. Implementing in CL is a moderate undertaking (~300 lines). First milestone: use a simpler "highest ancestor-feerate" approximation; replace later.

### Eviction-by-chunk-feerate

```lisp
(defun mempool-trim-to-size (mempool target-bytes)
  "Evict chunks from the lowest-feerate end until usage ≤ TARGET-BYTES.
   Returns the list of evicted txids."
  (let ((evicted '()))
    (loop while (> (mempool-bytes-used mempool) target-bytes) do
      (let ((lowest-chunk (lowest-feerate-chunk mempool)))
        (when (null lowest-chunk) (return))
        (dolist (tx lowest-chunk)
          (push (compute-txid tx) evicted)
          (mempool-remove-recursive mempool (list tx) :size-limit))))
    (nreverse evicted)))
```

### Reorg handling

```lisp
(defun reapply-disconnected-txs (mempool disconnected-txs chainstate)
  "After a reorg, try to re-accept each tx from disconnected blocks.
   Some will fail (the new chain double-spends them, or they're stale)."
  (let ((failed '()))
    (dolist (tx disconnected-txs)
      (multiple-value-bind (status err)
          (accept-to-mempool mempool tx chainstate)
        (when (not (eq status :ok))
          (push (cons tx err) failed))))
    failed))
```

## Edge cases (explicit enumeration)

1. **A tx that becomes invalid after a reorg**: e.g. its parent was double-spent in the new chain. Drop silently on the re-acceptance attempt.
2. **A child of an evicted parent**: the eviction is recursive — children leave with the parent.
3. **`feerate` measured per virtual byte, not byte**: virtual size = `weight / 4`. Always confirm which you're dividing by.
4. **`MAX_STANDARD_TX_WEIGHT = 400 000`**: 1/10 of `MAX_BLOCK_WEIGHT`. A tx larger than this is policy-rejected even if consensus-valid.
5. **Dust threshold is fee-rate dependent**: `(out_size + estimated_input_size) * dust_relay_fee / 1000`. If the relay fee changes, dust threshold changes.
6. **`OP_RETURN` output limit**: at most 1 per tx by default, ≤ 80 bytes of data. Some node operators relax via `-acceptnonstdtxn`.
7. **P2WSH "bare" scripts**: a bare multisig (`OP_2 ... OP_3 OP_CHECKMULTISIG`) in a P2WSH script is non-standard at the *witness*-script-size limit (only 3 keys for bare-multisig standardness, vs 20 for consensus). Confusing because the rule applies to witness scripts but isn't a consensus rule.
8. **A tx whose script verifies under MANDATORY_FLAGS but fails STANDARD_FLAGS**: rejected by mempool, accepted in a block.
9. **The reverse — script fails MANDATORY_FLAGS but a peer relayed it**: never happens for honest peers; impossible by construction.
10. **`prioritisetransaction` RPC**: adds a manual fee delta. Not a real fee — just affects the linearization for our local block template.
11. **A package where the parent is in the mempool but the child arrives via P2P**: the child enters the orphan pool (in net_processing); when the parent is confirmed/relayed, the child is reconsidered.
12. **Mempool expiry**: `DEFAULT_MEMPOOL_EXPIRY = 336h` (2 weeks). Txs older than this are dropped on the periodic trim.
13. **`mempool.dat` save format mismatch**: on version upgrade, dump-and-skip vs partial-load. Bitcoin Core skips on incompatible version; we should too.
14. **TRUC restrictions**: tx version 3 — max 2 txs in a cluster (1 parent, 1 child), tighter weight cap, and a more permissive RBF. Defer.
15. **Cluster linearization equality vs strictly-better**: two linearizations may be incomparable (curves cross). The replacement-feerate-diagram check defines "strictly better" — must be Bitcoin Core-bit-identical.

## Test corpus

| Source | What |
|--------|------|
| `src/test/data/replace_by_fee_*.json` (if present) | Replacement scenarios. |
| BIP125 test vectors | Specific signaling and replacement edges. |
| Regtest mempool diff | Submit identical txs to Lisp impl + Core, compare `getrawmempool`, `getmempoolinfo`, `getmempoolentry` per tx. |
| Reorg-replay-mempool | Mine 5 blocks of txs in Core, generate a 6-block competing chain, force reorg, expect mempool to re-fill with un-double-spent txs. |
| Property test | For a random sequence of accept/replace/evict operations, mempool size invariants hold (no negative size, no orphan parents, conflict map consistent). |
| Standardness | A curated list of "non-standard but consensus-valid" txs (huge `OP_RETURN`, non-push-only scriptSig, etc.) — Lisp impl must reject from mempool but accept in a block. |

## Invariants & assumptions

1. **Mempool acceptance is independent of consensus**: a tx may be valid for the next block (`MANDATORY_*`) but rejected by mempool policy. Never the reverse.
2. **Mempool txs are all individually consensus-valid** at the current tip. After a reorg they're re-checked.
3. **No tx in the mempool spends another tx not in the mempool or chain** — orphans go to a separate orphan pool in `net_processing`.
4. **Topological order**: if a child is in the mempool, its parent is in the mempool or in the chain.
5. **Conflict detection is by outpoint**: a tx replacing another is detected via `mapNextTx`.
6. **Sigop cost is checked against a standardness limit** (`MAX_STANDARD_TX_SIGOPS_COST = 80 000 / 5 = 16 000`), tighter than consensus.

## Historical quirks

- **CPFP (child-pays-for-parent)** is implicit, not a special mechanism. The linearization computes ancestor-feerate when ranking children for mining inclusion.
- **Full-RBF flag's introduction** caused community debate (signaling-RBF was the original BIP125 behavior). Both modes coexist.
- **Cluster mempool** is recent (2024+); pre-cluster-mempool the data structure used `boost::multi_index` views and ancestor-descendant traversal each time. Code paths still exist for fallback.
- **BIP125 signaling subtlety**: `nSequence < 0xfffffffe` signals RBF. `nSequence == 0xfffffffe` does NOT (note off-by-one). This was a frequent wallet-implementer bug.
- **Mempool DoS history**: descendant chain limits (`-limitdescendantcount=25`) were added after attacks built deep chains to slow validation.

## BIP references

| Subject | BIP |
|---------|-----|
| BIP125 (signaling-RBF) | BIP125 |
| BIP152 compact-block + mempool interactions | BIP152 (see doc 12) |
| BIP431 TRUC | BIP431 |
| BIP141 weight-aware sigop cost | BIP141 |

## Lisp considerations

- **This is a big subsystem.** A first-pass Lisp mempool can be quite simple: a hash table from txid to entry, a hash table from outpoint to spender, no clusters, no RBF. A real mempool needs the graph/linearization machinery.
- **Multi-index in CL.** No direct equivalent of boost.multi_index, but unnecessary if cluster-mempool is the model: a single `txid → entry` map plus a `txgraph` structure that owns the linearization. Sorted views are derived from the chunk order.
- **Separate the package code path from single-tx code path.** Bitcoin Core unified them; a Lisp port can keep them separate for clarity (a package of 1 is just a tx).
- **Standardness checks as a separate function from consensus.** `is-standard-tx` and `is-consensus-tx` should be different functions, sharing helpers but never each other's results.
- **Defer fee estimation.** Until you have miners or wallet support, the estimator is unnecessary.
- **TRUC, packages, ephemeral anchors — defer.** These are needed for full ecosystem compatibility but not for being a correct verifier.
- **Mempool persistence.** Useful for restart performance but not correctness. Implement after the basics work.

## Open questions

- Whether to implement cluster-linearization or fall back to the simpler ancestor-feerate approach. Cluster-linearization is correct and future-proof; ancestor-feerate is straightforward and gets you 90% of the way. Tentative: ancestor-feerate first, cluster later.
- Whether to support full-RBF only, or also BIP125-signaling-RBF. Full-RBF is the modern default; supporting only it simplifies.
- Sigop-counting in policy vs consensus: the standardness sigop limit is per-tx; consensus is per-block. Both need to be correct.
- Whether to enforce TRUC at all in milestone 1. Probably no — it's recent and only affects a small fraction of txs.
