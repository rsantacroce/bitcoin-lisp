# 09 — Assumeutxo & snapshots

> Status: skeleton.

## Purpose

`assumeutxo` is the mechanism that lets a node skip the historical chain by loading a trusted UTXO snapshot, then catching up to the tip from that point — while *also* running a background full validation of the snapshot's ancestors. Once background validation completes, the node has the same state as if it had done full IBD, but it reached the tip much faster.

This is a relatively new (and consensus-adjacent) subsystem. The mechanism is not consensus itself (the snapshot is a starting point, not a rule), but its correctness affects whether the node ends up at the correct chain state.

## Source roots

- `src/node/utxo_snapshot.h` / `utxo_snapshot.cpp` — `SnapshotMetadata` (file format), helpers.
- `src/validation.h` / `validation.cpp` — `ChainstateManager::ActivateSnapshot`, `PopulateAndValidateSnapshot`, `LoadAssumeutxoChainstate`, `MaybeRebalanceCaches`, `MaybeCompleteSnapshotValidation`.
- `src/kernel/chain.h` — `ChainstateRole` enum.
- `src/rpc/blockchain.cpp` — `loadtxoutset`, `dumptxoutset` RPCs.
- `doc/design/assumeutxo.md`, `doc/assumeutxo.md` — upstream documentation.

## Consensus-criticality

**Indirectly critical.** The snapshot itself is **trusted input** (signed metadata in `CChainParams`); a bad snapshot does not get past `PopulateAndValidateSnapshot` because that function hashes the snapshot contents and compares against the hard-coded `AssumeutxoData::hash_serialized` for the base block hash. So an attacker can't feed an arbitrary UTXO set.

Once loaded, the snapshot chainstate proceeds with normal consensus rules. The background validator independently re-verifies the entire historical chain through the snapshot base block, ensuring the snapshot was correct.

If background validation ever disagrees with the snapshot, the node aborts.

## Snapshot file format

Magic bytes `'utxo\xff'` (5 bytes, `SNAPSHOT_MAGIC_BYTES` — `src/node/utxo_snapshot.h:30`). Followed by:

```
SnapshotMetadata:
  uint16_t  version (= 2)
  4 bytes   network magic (must match running network)
  uint256   m_base_blockhash      // tip of UTXO set's chain
  uint64_t  m_coins_count

For coins_count times:
  uint256   txid                  // group key
  CompactSize coin_count_for_txid
  For each:
    uint32_t vout_index
    Coin    (using the standard Coin serialization w/ TxOutCompression)
```

The coins are grouped by txid to share serialization of the txid (the dominant cost). Within a group, `vout_index` is delta-encoded against the previous (not always — check src).

## Phases

(Cribbed and condensed from `doc/design/assumeutxo.md`.)

### Phase 0: Normal IBD

One chainstate. `ChainstateRole::NORMAL`. No snapshot.

### Phase 1: User runs `loadtxoutset` RPC

A second chainstate is created (in `chainstate_snapshot/` LevelDB directory). It is `ChainstateRole::ASSUMEDVALID`. The snapshot contents are streamed into its `CCoinsViewDB`.

While streaming, the node computes `hash_serialized` over the loaded coins (the same canonical hash defined in `coinstats.h`). At the end, this is compared against the hard-coded `m_assumeutxo_data` for the base block hash. Mismatch → snapshot rejected, chainstate discarded.

On success, the snapshot chainstate is promoted to active. Two chainstates now exist: the snapshot (active) and the original IBD chainstate (background). The original keeps validating from where it was; the snapshot drives the tip-following.

### Phase 2: Snapshot reaches tip

Cache is reallocated to favor the **background** chainstate now (it's the bottleneck). Both chainstates emit `ValidationInterface::BlockConnected` with their respective roles, and subscribers (mempool, indexes) must filter accordingly:

- **Mempool**: only follows the active (snapshot) chainstate.
- **Indexes**: follow the active chainstate; some may rebuild from the snapshot base after background completes.

### Phase 3: Background reaches snapshot base block

When `background.m_chain.Tip()->GetBlockHash() == snapshot.m_from_snapshot_blockhash`, the node:

1. Computes the UTXO set hash for the background chainstate at the snapshot base height.
2. Compares it to the hash recorded in the snapshot chainstate at that height (or to the hard-coded `hash_serialized`).
3. If they match: the background chainstate is destroyed; the snapshot chainstate becomes the sole chainstate; `ChainstateRole::NORMAL`. Done.
4. If they don't match: **abort the node** with a fatal error. Two possible disagreement chains; the chainstate-snapshot dir is now suspect.

### Failure / shutdown

Both chainstates are persisted independently. On restart, `LoadAssumeutxoChainstate` detects the `chainstate_snapshot/` directory and reconstructs the dual-chainstate setup.

## `m_assumeutxo_data`

In `CChainParams` (`src/kernel/chainparams.cpp`), a list of `(base_height, AssumeutxoData)` pairs. Each `AssumeutxoData`:

```
hash_serialized:  uint256  -- canonical SHA256 of the snapshot's UTXO set
nChainTx:         uint64   -- total tx count up to and including base block
```

These are the hardcoded "trust anchors" that future snapshots must match. They are part of each release.

A Lisp port should embed these for the networks it supports; treat them as a configuration table, not code.

## `MaybeRebalanceCaches`

When two chainstates exist, the in-memory `CCoinsViewCache` budgets are reshuffled depending on which chainstate is the bottleneck. `src/validation.cpp` — implementation; the policy is "during snapshot-to-tip phase, give cache to snapshot; once snapshot reaches tip, give cache to background."

## `MaybeCompleteSnapshotValidation`

Called after every `ConnectBlock` on the background chainstate. If it just reached the base block, runs the comparison hash and either retires the background chainstate or aborts.

## Interaction with indexes

When the snapshot is loaded:
- `txindex` cannot work for pre-snapshot history (the bodies aren't validated yet); it pauses or runs only over the snapshot's known UTXOs.
- `coinstatsindex` similarly cannot back-fill until the background chain catches up.
- `blockfilter` index can do filter generation forward from the snapshot, and back-fill once background catches up.

Pin: subscribers check `kernel::ChainstateRole` on each `BlockConnected` callback and decide.

## Interaction with pruning

`-prune` is compatible with assumeutxo: a node can load a snapshot and never download pre-snapshot block bodies (which the snapshot ostensibly replaces). This is a major user benefit: a working node with limited disk space, started from a recent snapshot.

## Algorithms (Lisp pseudocode)

### Snapshot streaming reader

```lisp
(defun load-snapshot (snapshot-path chainman params)
  "Stream-load a UTXO snapshot file into a new snapshot chainstate.
   Validates the hash_serialized_3 against the hardcoded m_assumeutxo_data."
  (with-open-file (s snapshot-path :element-type '(unsigned-byte 8))
    ;; 1) Magic bytes.
    (let ((magic (read-bytes s 5)))
      (unless (equalp magic +snapshot-magic-bytes+)
        (error "Snapshot magic mismatch")))
    ;; 2) Metadata.
    (let* ((version       (read-le-uint16 s))
           (network-magic (read-bytes s 4))
           (base-hash     (read-bytes s 32))
           (coins-count   (read-le-uint64 s)))
      (unless (member version +snapshot-supported-versions+)
        (error "Unsupported snapshot version: ~A" version))
      (unless (equalp network-magic (chainparams-network-magic params))
        (error "Snapshot is for a different network"))
      ;; 3) Look up the trust-anchor for this base hash.
      (let ((anchor (find-assumeutxo-data params base-hash)))
        (unless anchor
          (error "Base block hash ~A not in m_assumeutxo_data" base-hash))
        ;; 4) Create a new chainstate.
        (let ((snapshot-chainstate
                (make-snapshot-chainstate chainman base-hash)))
          ;; 5) Stream coins and feed the MuHash + hash_serialized accumulator.
          (let ((muhash (make-muhash3072))
                (hasher (make-hash-writer))
                (loaded 0))
            (loop until (= loaded coins-count) do
              (let ((txid (read-bytes s 32))
                    (coin-count (read-compact-size s)))
                (loop repeat coin-count do
                  (let* ((vout (read-le-uint32 s))
                         (coin (deserialize-coin s))
                         (outpoint (make-outpoint txid vout)))
                    (apply-coin-hash muhash hasher outpoint coin)
                    (insert-coin-to-snapshot-db snapshot-chainstate outpoint coin)
                    (incf loaded)))))
            ;; 6) Compare against the anchor's recorded hash.
            (let ((computed-hash (hash-writer-finalize-sha256 hasher)))
              (unless (equalp computed-hash
                              (assumeutxo-data-hash-serialized anchor))
                (error "Snapshot UTXO-set hash mismatch — possibly tampered")))
            ;; 7) Set best-block on the new chainstate.
            (setf (chainstate-best-block snapshot-chainstate) base-hash)
            ;; 8) Promote the snapshot to active.
            (promote-snapshot-to-active chainman snapshot-chainstate)
            t))))))
```

### Canonical hash_serialized_3 iteration order

The hash commits to a specific ordering. The order is:

```
sort all (outpoint, coin) pairs by (txid byte-lex, vout-LE-uint32) ascending,
emit each as (txid || vout || compressed-coin-bytes),
SHA256 the concatenation
```

```lisp
(defun hash-serialized-3 (coins-view)
  "Compute the canonical UTXO-set hash. CRITICAL: iteration order must
   match Core's exactly; this is the primary differential checkpoint."
  (let ((entries '()))
    ;; 1) Gather every (outpoint, coin) pair (full scan).
    (with-cursor (cur coins-view)
      (loop while (cursor-valid-p cur) do
        (push (cons (cursor-outpoint cur) (cursor-coin cur)) entries)
        (cursor-advance cur)))
    ;; 2) Sort by (txid bytes, vout asc).
    (setf entries
          (sort entries
                (lambda (a b)
                  (or (octet-vector< (outpoint-txid (car a))
                                     (outpoint-txid (car b)))
                      (and (octet-vector= (outpoint-txid (car a))
                                          (outpoint-txid (car b)))
                           (< (outpoint-vout (car a))
                              (outpoint-vout (car b))))))))
    ;; 3) Feed a single SHA-256 hash.
    (with-hash-writer (hw)
      (dolist (pair entries)
        (write-bytes hw (outpoint-txid (car pair)))
        (write-le-uint32 hw (outpoint-vout (car pair)))
        (write-bytes hw (serialize-coin-compressed (cdr pair)))))))
```

### Background validation completion

```lisp
(defun maybe-complete-snapshot-validation (chainman)
  "Called after every ConnectBlock on the background chainstate. If
   background.tip == snapshot.base, hash-compare and retire one chainstate."
  (let* ((bg (chainman-background-chainstate chainman))
         (snap (chainman-snapshot-chainstate chainman)))
    (when (and bg snap
               (equalp (chain-tip-hash (chainstate-chain bg))
                       (chainstate-snapshot-base-hash snap)))
      (let ((bg-hash (hash-serialized-3 (chainstate-coins-view bg))))
        (cond
          ((equalp bg-hash
                   (assumeutxo-data-hash-serialized
                     (find-assumeutxo-data (chainstate-params bg)
                                            (chainstate-snapshot-base-hash snap))))
           ;; Match → background chainstate is now redundant.
           (retire-background-chainstate chainman bg)
           (setf (chainstate-snapshot-base-hash snap) nil)
           (log-info "Assumeutxo background validation completed; snapshot is now canonical."))
          (t
           ;; Catastrophic: the snapshot disagreed with the validated history.
           ;; Two possibilities: snapshot is malicious / chainstate-snapshot dir is corrupt.
           (abort-node "Snapshot hash mismatched with background validation."))))))))
```

### Role-aware ValidationInterface dispatch

```lisp
(defun on-block-connected (subscriber role block index)
  "ValidationInterface subscribers must filter by ROLE.
   :assumed-valid   — coming from the snapshot chainstate (the active chain)
   :background      — coming from the background validation chainstate
   :normal          — single-chainstate mode"
  (case (subscriber-type subscriber)
    (:mempool
     ;; Mempool only follows the active chain.
     (when (member role '(:normal :assumed-valid))
       (mempool-on-block-connected subscriber block index)))
    (:index
     (cond
       ((member role '(:normal :assumed-valid))
        ;; Index can follow the active chain.
        (index-on-block-connected subscriber block index))
       ((eq role :background)
        ;; Background — only useful once the snapshot is retired.
        ;; Most indexes defer until then.
        )))
    (:zmq
     (when (member role '(:normal :assumed-valid))
       (zmq-publish subscriber block)))))
```

## Edge cases (explicit enumeration)

1. **Snapshot hash mismatch**: must abort cleanly without modifying the active chainstate. The temporary `chainstate_snapshot/` LevelDB is removed.
2. **Network mismatch**: `network_magic` in the snapshot header must equal the running network's magic. Different network = drop with clear error.
3. **Unsupported version**: snapshot file version not in `m_supported_versions` (currently `{2}`). Error.
4. **Base block hash not in `m_assumeutxo_data`**: no trust anchor exists for this snapshot. Reject.
5. **Streaming I/O errors mid-load**: snapshot chainstate left in a half-built state. Recovery: remove the dir and let the user retry.
6. **Loading a snapshot when both chainstates already exist**: should not happen; assert.
7. **Background chainstate reaches snapshot base but hash disagrees**: catastrophic. Two divergent chains; the only safe action is to halt and let the user investigate.
8. **Pruning after snapshot**: blocks below the snapshot base height can be pruned immediately if pruning is enabled. The background chainstate still validates them as it catches up (it reads the bodies from blk files first).
9. **Pre-snapshot indexes**: `txindex` and `coinstats` cannot index blocks the background chainstate hasn't validated yet. They wait.
10. **Snapshot at a height with a soft fork mid-activation**: the snapshot's UTXO-set was generated with the activation rules at that height. Replaying that activation is the background chainstate's job; both chainstates eventually converge.
11. **Iteration-order subtlety**: the `hash_serialized_3` order is `(txid byte-lex, vout)`, NOT LevelDB key order (which is `C` || serialized-outpoint, also lex but with the `C` prefix). The Lisp impl must sort explicitly; can't just iterate the DB cursor.
12. **Per-coin Coin serialization in the snapshot file**: uses the same `TxOutCompression` as on-disk chainstate (doc 06).

## Test corpus

| Source | What |
|--------|------|
| Regtest dumptxoutset / loadtxoutset roundtrip | Mine some blocks, `dumptxoutset` in Core, `loadtxoutset` in the Lisp impl, assert the snapshot loads and chain advances. |
| Tampered snapshot | Flip a byte in a regtest snapshot; loading must error with hash mismatch. |
| Two-network reject | Try loading a regtest snapshot into a testnet node; must reject on network-magic check. |
| `hash_serialized_3` equivalence | After applying N blocks to a fresh chainstate, `hash-serialized-3` matches `gettxoutsetinfo.hash_serialized_3` from Core on the same chain. (This is also the primary doc 08 differential test — used here as a unit test for the hash function alone.) |
| Background completion sim | Load snapshot at height H, then sync ancestors, hand-verify the completion check fires and retires background. |

## Invariants & assumptions

1. **Snapshot validation is non-optional.** No way to load an unverified snapshot in the consensus path.
2. **Two chainstates share one `BlockManager`** (one block-index map). Block files / undo files are shared on disk; only the UTXO set is per-chainstate.
3. **The background chainstate has no mempool**: `m_mempool == nullptr`. Only the active chainstate has one.
4. **`UpdatedBlockTip` signals come from the active chainstate only**; `BlockConnected` comes from both with `ChainstateRole` to disambiguate.
5. **Snapshot magic bytes prefix + serialized network magic** prevents cross-network mistakes.
6. **`hash_serialized` is stable for a given UTXO set** — depends on canonical iteration order, which is `(txid, vout_index)` lexicographic. The Lisp port must reproduce this.

## Historical quirks

- `assumeutxo` shipped in Bitcoin Core 26 (2023). Earlier releases either had no equivalent or used a different mechanism (`assumevalid` only).
- `SnapshotMetadata` is at version 2; version 1 existed during development but is not in production.
- The "background chainstate fails to match" error is a never-happened in practice. The code path is tested in functional tests but has no field history.

## BIP references

No BIP. This is an implementation-level optimization; the consensus rules are unchanged.

## Lisp considerations

- **Defer to milestone 3+**. Get normal IBD + reorg + mempool working first. Assumeutxo is a *speedup*, not a correctness requirement.
- **When implemented**, treat `ChainstateManager` as having an `:active-chainstate` and an optional `:background-chainstate`. Most code only sees the active one; cross-chainstate operations (validation completion check, cache rebalance) live in `ChainstateManager`.
- **Snapshot file format.** A streaming reader/writer. The format is straightforward; round-trip-test by dumping a regtest chain and reloading.
- **`hash_serialized` reproduction.** Critical — this is what gates snapshot acceptance. The iteration order is the implementation's choice as long as it's canonical; mirror Core's exactly.
- **`AssumeutxoData` table.** Per-network, embedded at build time. Refresh on each Bitcoin Core release.

## Open questions

- Whether the Lisp port should *produce* snapshots (the `dumptxoutset` side) or only consume. Producing is straightforward once `coinstats` (doc 13) works; consuming is independent and probably more useful.
- Multi-snapshot loading (different base blocks across time) is not currently supported by Core; not a concern for a port.
- Subtle question: if two snapshots for the same base block exist (e.g. one from Core, one from elsewhere) and both pass `hash_serialized`, they must be byte-identical when serialized. The grouping/delta encoding could theoretically differ. Worth checking against the spec.
