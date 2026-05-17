# 13 — Indexes

> Status: skeleton.

## Purpose

Auxiliary indexes built from the canonical chainstate, providing queries that the chainstate itself doesn't directly support:

- **txindex** — `txid → block_position_and_offset`. Needed to look up arbitrary historical transactions.
- **coinstatsindex** — incremental running hash of the UTXO set at every height (using MuHash3072).
- **blockfilterindex** — per-block GCS filters (BIP157/158) for light-client serving.
- **txospenderindex** — `outpoint → txid_that_spent_it`. Mostly debugging/forensic.

All indexes are optional and disabled by default. Their state is maintained in LevelDB databases under `<datadir>/indexes/`.

## Source roots

- `src/index/base.h` / `base.cpp` — `BaseIndex`, the common machinery.
- `src/index/txindex.{h,cpp}` — `TxIndex`.
- `src/index/coinstatsindex.{h,cpp}` — `CoinStatsIndex`.
- `src/index/blockfilterindex.{h,cpp}` — `BlockFilterIndex`.
- `src/index/txospenderindex.{h,cpp}` — `TxoSpenderIndex`.
- `src/index/db_key.h`, `src/index/disktxpos.h` — common key types.
- `src/blockfilter.h` / `blockfilter.cpp` — `BlockFilter` and `GCSFilter` (the BIP158 GCS implementation).
- `src/merkleblock.{h,cpp}` — partial merkle tree (BIP37; used in `merkleblock` P2P messages).
- `src/crypto/muhash.{h,cpp}` — the set hash used by coinstats.
- `src/dbwrapper.h` — LevelDB wrapper used by every index.

## Consensus-criticality

**Non-critical.** Indexes are derivations from chainstate. If an index is wrong, queries return wrong answers; consensus is unaffected. If an index is rebuilt from chain, it converges.

## `BaseIndex` — the common machinery

Pin: `class BaseIndex` — `src/index/base.h`. Provides:

- A per-index LevelDB (`<datadir>/indexes/<name>/`).
- `ValidationInterface` integration: subscribes to `BlockConnected` / `BlockDisconnected` / `ChainStateFlushed`.
- A worker thread that catches up the index from the last persisted height to the chain tip on startup.
- Persistence of "last indexed block hash" so resume after restart is safe.
- Pruning protection: an enabled index prevents the chainstate from pruning past its tip.

Subclasses override:
- `CustomInit()` — open the DB.
- `CustomCommit(batch)` — finalize a batch.
- `CustomAppend(block_info)` — handle a connected block.
- `CustomRemove(block_info)` — handle a disconnect.
- `CustomRewind(...)` — rebuild from a specific block.

## `txindex`

A per-tx record: `txid → (file_number, block_data_pos, tx_offset_within_block)`. Lets you read a tx's raw bytes off disk given just its txid.

Used by the `getrawtransaction` RPC (when `verbose=true` and txid isn't in the mempool) and the REST `/tx/<txid>` endpoint.

Key prefix in LevelDB: `t` (matching the original `CBlockTreeDB` `t` records — historically these used to live in the block-index DB).

Size: ~50 GB on mainnet as of 2024+.

Pin: `class TxIndex` — `src/index/txindex.h`.

## `coinstatsindex`

An incremental version of the `gettxoutsetinfo` data. At every block, stores:
- Total supply (sum of all UTXO amounts).
- Total UTXO count.
- `muhash3072` of the UTXO set (or `hash_serialized` — both modes supported).
- Block subsidy, block fees, unspendable amounts (OP_RETURNs, mining-fee-burn).

The MuHash variant supports O(1) update per Coin add/remove, making per-block updates cheap.

Used by `gettxoutsetinfo` to return historical UTXO snapshots instantly instead of re-scanning.

Pin: `class CoinStatsIndex` — `src/index/coinstatsindex.h`.

## `blockfilterindex` (BIP157/158)

For each block, computes and stores a **compact block filter**: a Golomb-Coded Set of all scriptPubKeys touched by the block (inputs being spent + outputs being created).

The filter is a probabilistic data structure: a light client can query "does this filter match any of my addresses?" with a known false-positive rate; if yes, it requests the full block. This is the basis of **BIP157 neutrino-mode** wallets.

### `GCSFilter` (`src/blockfilter.h:29`)

Golomb-coded set parameters:
- `P` = false-positive rate parameter (`2^-19` per element for `BASIC` filter).
- `M` = a derived divisor for the modular reduction.
- Elements: keyed SipHash + GCS encoding.

The key for SipHash is derived from the block hash: filter key = first 16 bytes of `SHA256d(block_hash)`. (This commits the filter to a specific block.)

### `BlockFilterType::BASIC` (`src/blockfilter.h:93`)

The single defined filter type. Contains: all spent scripts (from each input's previous output) and all newly-created scriptPubKeys.

Serialization is `CompactSize(n)` followed by the GCS bit string.

### Filter headers (BIP157)

Each filter has a `filter_header`: `SHA256d(SHA256d(filter) || prev_filter_header)`. Filter headers chain analogously to block headers, so a light client can verify the integrity of a chain of filters cheaply.

### Network exposure

If `-blockfilterindex=basic` is set, the node serves `getcfilters` / `cfilter` / `getcfheaders` / `cfheaders` / `getcfcheckpt` / `cfcheckpt` P2P messages (doc 12). The advertised service flag is `NODE_COMPACT_FILTERS = 64`.

Pin: `class BlockFilterIndex` — `src/index/blockfilterindex.h`.

## `txospenderindex`

For each `(prev_txid, vout_index)` outpoint, stores the txid of the tx that spent it. Lets you trace "who spent this output." Mostly forensic; not widely used.

Pin: `class TxoSpenderIndex` — `src/index/txospenderindex.h`.

## `merkleblock` (BIP37)

`src/merkleblock.h`. A "partial merkle tree" containing just the branches needed to prove that a specific set of txids was in a given block. Used by the legacy SPV protocol (`getdata MSG_FILTERED_BLOCK` → server returns `merkleblock`).

Format:
- The full block header.
- The total tx count.
- A flag bitset that walks the merkle tree (1 = recurse, 0 = include hash and stop).
- The hashes encountered.

Light client reconstructs the merkle root and verifies it matches the header.

## Index startup behavior

1. Node startup loads each enabled index.
2. If the index's last-indexed block is behind the chain tip, the worker thread "catches up" by reading each block from disk and calling `CustomAppend`.
3. After catch-up, the index registers as a `ValidationInterface` subscriber and follows along.
4. On `BlockConnected`, the index updates incrementally; on `BlockDisconnected`, it rolls back.

Indexes that fall behind can re-catch-up automatically. If their DB is corrupt, manual `-reindex-<index>` rebuilds from chain.

## Assumeutxo interaction

When a snapshot is loaded, the historical chain is not yet validated. Indexes have two choices:
- **Forward-only** (blockfilterindex): start indexing forward from the snapshot tip; back-fill once background chainstate completes.
- **Defer entirely** (txindex, coinstatsindex): wait for background chainstate to catch up, then index from genesis forward.

Pin: `BaseIndex` checks `ChainstateRole` in its `BlockConnected` handler.

## Invariants & assumptions

1. **Index DB last-indexed-hash and chainstate tip are independent**; the index follows lazily, may be behind by an unbounded number of blocks at any moment.
2. **Disconnect handling is mandatory** — every index must implement rollback for reorg correctness.
3. **Pruning protection**: enabling any index prevents `-prune` from removing block bodies the index needs.
4. **Atomic commits**: each block update is written as a single LevelDB `WriteBatch` that includes the updated "last indexed hash" key.
5. **Filter format is canonical**: same block hash + same content set ⇒ same filter bytes. Light clients verify against header chain commitment.

## Historical quirks

- **BIP37 vs BIP157**: BIP37 (legacy bloom filters) is server-side filtering — the server applies a per-client filter and sends `merkleblock` + matching `tx`s. BIP157 is client-side filtering — the server sends a per-block filter and the client decides whether to fetch. BIP157 is privacy-preserving (server doesn't learn the client's addresses); BIP37 is not.
- **`coinstatsindex` MuHash3072** is a 3072-bit accumulator (not just 256-bit) because the 256-bit version of multiplicative-set hashes has been broken; 3072 is the safe size.
- **`txospenderindex`** is the youngest index and is sometimes called the "forensic" index.

## BIP references

| Subject | BIP |
|---------|-----|
| BIP37 bloom + merkleblock | BIP37 |
| Compact filters | BIP157, BIP158 |
| Service flag for filters | BIP157 (`NODE_COMPACT_FILTERS`) |
| Set-hash for UTXO set | (no BIP; design) |

## Lisp considerations

- **Indexes are optional, defer all of them.** Get validation + P2P working without any index first.
- **When implementing, follow the `BaseIndex` pattern**: a ValidationInterface subscriber with its own LevelDB and a catch-up worker. Don't try to share DB instances across indexes.
- **txindex first.** Smallest format, useful for RPC, easy to validate against Bitcoin Core.
- **GCSFilter implementation.** Modest amount of code; well-specified by BIP158. Round-trip-test against Core's `getblockfilter` RPC outputs.
- **MuHash3072.** Bind via FFI to libsecp256k1's scalar/field primitives if possible. Reimplementing in pure CL is straightforward (~200 lines) but slow on initial build (millions of UTXOs to apply during catch-up).
- **One DB per index.** Easier to reason about; LevelDB FFI is light.

## Open questions

- Which indexes does a "Lisp Bitcoin node" need to be useful? For most users: none. For wallet support: txindex. For light-client serving: blockfilterindex. For full forensics: all.
- Whether to expose indexes over the REST endpoint or only RPC. Mirror Core (both available when enabled).
- Coin stats hash compatibility: the muhash hash for the same UTXO set must match Core's exactly. This is a useful cross-check during development.
