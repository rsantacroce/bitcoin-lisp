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
