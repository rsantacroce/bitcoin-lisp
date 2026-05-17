# 06 — UTXO / coins view

> Status: skeleton.

## Purpose

The Unspent Transaction Output set is Bitcoin's authoritative state. Every block adds new coins (outputs of its transactions) and removes spent ones (the prevouts each input claims). The `CCoinsView` hierarchy is Bitcoin Core's abstraction over this set, supporting fast lookups during validation, batched writes after each block, and an in-memory cache stacked over a persistent LevelDB backend.

## Source roots

- `src/coins.h` / `coins.cpp` — `Coin`, `CCoinsView`, `CCoinsViewBacked`, `CCoinsViewCache`, `CoinsViewEmpty`, `CCoinsViewErrorCatcher`, `CoinsViewOverlay`, `AddCoins`.
- `src/txdb.h` / `txdb.cpp` — `CCoinsViewDB`, `CBlockTreeDB` (LevelDB-backed implementations).
- `src/compressor.h` / `compressor.cpp` — `TxOutCompression`, `CompressAmount`, `CompressScript` (storage-side compaction of amounts and well-known script forms).
- `src/kernel/coinstats.h` / `coinstats.cpp` — set-hash and statistics over a `CCoinsView`.
- `src/coins.cpp` `AccessByTxid` (helper).
- `src/undo.h` — `CTxUndo` / `CBlockUndo` — what gets persisted to `rev*.dat` so disconnects can restore prior coins (see doc 07 for storage).

## Consensus-criticality

**Critical.** The serialized form of a `Coin` is byte-level critical because the chainstate DB uses the obfuscated bytes for set hashing in `coinstats` (and many tools assume a stable on-disk format). The *semantics* (which coins exist at which height) are absolutely consensus — disagreement here is a chain split.

## `Coin` — a single UTXO entry

A `Coin` is an `(amount, scriptPubKey, height, is_coinbase)` tuple (`src/coins.h:34`). On-disk serialization:

```
Coin = VARINT((height << 1) | (coinbase?1:0))
     || Using<TxOutCompression>(CTxOut)
```

Where `TxOutCompression`:
- Compresses `nValue` using a base-10 mantissa/exponent scheme (smaller for round-number satoshi amounts).
- Recognizes common script types (P2PKH/P2SH/P2WPKH/P2WSH/P2TR, compressed and uncompressed pubkeys) and stores only the discriminator + key/hash bytes, restoring the full script on decompression.

This compression yields ~50% chainstate-disk savings over storing the raw `CTxOut`.

Pins:
- `Coin::Serialize` — `src/coins.h:63`
- `TxOutCompression` — `src/compressor.h`
- `CompressAmount` / `DecompressAmount` — `src/compressor.cpp`
- `CompressScript` / `DecompressScript` — `src/compressor.cpp`

### Spent vs. unspent

In memory, a "spent" coin is represented by a `Coin` whose `out.IsNull()` (i.e. `nValue == -1`). On disk, spent coins are not stored — they're simply absent from the DB. The cache may carry spent entries transiently (between spending and flushing).

Pin: `Coin::IsSpent` — `src/coins.h:83`.

### `nHeight` packed with `fCoinBase`

The on-disk record stores `(nHeight << 1) | fCoinBase` as a single `VARINT`, exploiting that height fits in 31 bits.

## `CCoinsView` hierarchy

```
                    CCoinsView (abstract)
                   /            \           \
                  /              \           \
       CCoinsViewBacked      CCoinsViewDB  CoinsViewEmpty
            |                     |
       CCoinsViewCache       (LevelDB-backed)
            |
       CoinsViewOverlay
            |
       CCoinsViewErrorCatcher
```

Pin: `class CCoinsView` — `src/coins.h:307`.

### `CCoinsView` — the abstract interface

Methods (paraphrased):
- `GetCoin(outpoint, &coin) → bool` — lookup, returning a copy.
- `HaveCoin(outpoint) → bool`.
- `GetBestBlock() → uint256` — the block whose state is reflected by this view.
- `BatchWrite(coins_map, hashBlock, …) → bool` — apply a set of changes atomically; called by the cache when flushing down to the backing view.
- `Cursor() → CCoinsViewCursor*` — iterator over all UTXOs (used for snapshots, coinstats).
- `EstimateSize() → size_t`.

### `CCoinsViewDB` — LevelDB-backed

Pin: `class CCoinsViewDB` — `src/txdb.h:34`. Reads/writes the `chainstate/` LevelDB instance. Records are stored with a key prefix `C` (for "coin") followed by the outpoint serialization. The DB is **obfuscated** with a per-database random XOR key (stored under a `obfuscate_key` record) — done to avoid antivirus false-positives matching known Bitcoin transaction patterns.

### `CCoinsViewCache` — write-through cache

Pin: `class CCoinsViewCache` — `src/coins.h:393`. The bulk of validation interaction goes here:

- Backed by another `CCoinsView` (typically `CCoinsViewDB`).
- Holds a `std::unordered_map<COutPoint, CCoinsCacheEntry>` of dirty/fresh/clean entries.
- `AddCoin` — insert a new coin (validates non-overwrite per BIP30 unless `possible_overwrite`).
- `SpendCoin` — mark spent (optionally move the old coin out, to populate `CBlockUndo`).
- `Flush()` / `Sync()` — push dirty entries to the backing view.

Cache entries track three flags:
| Flag | Meaning |
|------|---------|
| `DIRTY` | Differs from backing view; must be written. |
| `FRESH` | Backing view has no record (was never written); if spent before flush, can be discarded entirely. |
| Neither | Coin was read from backing view, unmodified. |

`FRESH` is the key optimization: short-lived coins (added and spent within one block, or within a block range that fits in cache) never touch the DB.

### `CoinsViewOverlay`

A second-layer cache used for mempool acceptance — accepts a tx against an overlay of "what would the chainstate look like if these mempool txs confirmed?" without disturbing the real chainstate cache.

### `CCoinsViewErrorCatcher`

Wraps the backing view to convert read errors into AbortNode signals — used at startup so DB corruption surfaces immediately.

## The flow per block

```
ConnectBlock(block, view):
  for tx in block.vtx (skip coinbase for spends):
    for input in tx.vin:
      coin = view.AccessCoin(input.prevout)
      ... checks ...
      view.SpendCoin(input.prevout, &undo_entry)
    AddCoins(view, tx, height)        // adds outputs as new Coins
  ...

DisconnectBlock(block, view, blockUndo):
  for i in reverse(range(len(block.vtx))):
    tx = block.vtx[i]
    for output_index in reverse:
      view.SpendCoin(COutPoint(tx.txid, output_index))   // undo the AddCoin
    if i != 0 (not coinbase):
      for input_index, input in reverse(enumerate(tx.vin)):
        view.AddCoin(input.prevout, blockUndo.vtxundo[i-1].vprevout[input_index], …)
```

Pin: `AddCoins` — `src/coins.h:582`; `ConnectBlock` / `DisconnectBlock` orchestration — `src/validation.cpp`.

## `CBlockUndo` and `CTxUndo`

Defined in `src/undo.h`. For each tx in a block (except the coinbase), the node stores the previous-output `Coin`s it spent, so disconnects can restore them without re-reading the chain.

Layout:
```
CTxUndo  = vector<Coin>      (one per input)
CBlockUndo = vector<CTxUndo>  (one per non-coinbase tx)
```

Persisted to `rev*.dat` (see doc 07).

## BIP30 interaction

Adding a coin for an outpoint that already exists in the view normally aborts (assertion). The `possible_overwrite` flag at `AddCoin` is set when we know a coinbase txid duplicate is legitimately allowed (the two pre-BIP30 grandfathered blocks). Pin: `AddCoin` declaration — `src/coins.h:465`.

## `coinstats` — set hashing

`src/kernel/coinstats.h`. Three hashing modes:

| Mode | Meaning |
|------|---------|
| `HASH_SERIALIZED` | SHA256 of a canonical concatenation of all UTXO records. Sensitive to enumeration order. |
| `MUHASH` | MuHash3072 of all records; commutative, supports incremental update on reorgs. |
| `NONE` | No hash; just count. |

Used by the `coinstatsindex` index (doc 13) and by RPCs like `gettxoutsetinfo`.

Pin: `CoinStatsHashType` — `src/kernel/coinstats.h:26`; `ApplyCoinHash`/`RemoveCoinHash` — `:77`.

## Invariants & assumptions

1. **A `Coin` in the chainstate is always unspent** — spent coins are removed from the DB. The cache may carry spent entries transiently (with `out.IsNull()`).
2. **The `Coin` on-disk encoding is stable across versions**: chainstate written by one Bitcoin Core release must be readable by the next, and the obfuscation key roundtrips.
3. **`hashBlock` in `CCoinsView` ↔ the latest block the view fully reflects.** Validation reads it on startup to know where to resume.
4. **`AddCoin` rejects overwrites** of unspent outpoints (BIP30) unless explicitly told otherwise (the two grandfathered blocks, plus assumeutxo loading).
5. **`SpendCoin` produces enough info to undo**: copy of the prior coin moved into the supplied `Coin*` parameter for `CBlockUndo`.
6. **Cache flushes are atomic** — if a `BatchWrite` partially fails, the DB rejects the whole batch (LevelDB write atomicity).

## Historical quirks

- **Obfuscation key.** Added in Bitcoin Core 0.10ish to dodge antivirus signatures. Stored under the literal key `\x0e\x00obfuscate_key`. The XOR is applied to every byte of every value read/written.
- **Pre-0.15 chainstate format**: older releases stored UTXOs per-transaction (one record per tx with bitmap of unspent outputs); 0.15 migrated to per-output records. This is the "obfuscation + per-coin" format we have now. A Lisp port that reads existing Core data dirs must handle the modern format only (the migration is one-way; old data is rare).
- **`AccessByTxid` in `coins.cpp`** is a helper to find "any coin from this txid" — used by RPCs that ask "does this txid exist in the UTXO set?".
- **CVE-2018-17144** lived partly in this layer (combined with assumevalid and double-input not being re-checked). The fix tightened invariants in `CheckTxInputs` and the cache.

## BIP references

| Subject | BIP |
|---------|-----|
| BIP30 (no coinbase txid collision with unspent UTXO) | BIP30 |
| BIP34 (pre-empts BIP30 going forward) | BIP34 |

(The UTXO set itself is not BIP-specified beyond what's in the consensus rules above.)

## Lisp considerations

- **`Coin` as a `defstruct`.** Fields: `out` (a CTxOut struct), `height` (`(unsigned-byte 31)`), `coinbase-p` (boolean). Don't bit-pack; clarity > 4 bytes per coin in CL.
- **`COutPoint` as an `eq`-comparable cons of `(txid . vout)`.** Hashing is done by a custom hash function on the 36-byte concatenation; the in-memory map uses an `equalp` or custom hash table.
- **CCoinsView via generic functions.** Define a `cl-defprotocol` `coins-view` with `get-coin`, `have-coin`, `get-best-block`, `batch-write`, `cursor`. Concrete impls: `db-coins-view`, `cache-coins-view`, `empty-coins-view`, `overlay-coins-view`.
- **Cache flag encoding.** A small bitfield on each entry (DIRTY, FRESH); a single byte is enough.
- **Backing LevelDB.** Two reasonable choices:
  1. FFI to LevelDB. Keeps on-disk format compatible with Bitcoin Core; you can swap a Lisp node onto an existing Core data dir.
  2. Use a different KV store (sqlite, lmdb). Loses cross-compatibility but avoids FFI pain.

  For early development pick (1) so you can sanity-check your validation against a real Bitcoin Core chainstate.
- **Compressor.** Implement `tx-out-compress` / `tx-out-decompress` as pure functions; round-trip-test exhaustively.
- **MuHash3072.** Implement via FFI to libsecp256k1's `secp256k1_modinverse` and scalar arithmetic — or defer until you implement the `coinstats` index (doc 13). Not needed for basic consensus.
- **Obfuscation.** Apply at the `db-coins-view` boundary; the rest of the system never sees obfuscated bytes.

## Open questions

- Memory pool sizing — Bitcoin Core defaults to a 450 MiB UTXO cache (`-dbcache=450`), with flush triggered when the cache nears the limit. A Lisp port needs an equivalent. Memory accounting is non-trivial; `Coin::DynamicMemoryUsage` (`src/coins.h:87`) is per-coin.
- Whether to support pruned-mode chainstate operations (e.g. `gettxoutsetinfo` is expensive on full nodes; on pruned nodes the block files aren't all there). See doc 07.
- Whether to keep `CoinsViewOverlay` separate from `CCoinsViewCache` or unify them — the two have separate lifetime models in Core and merging them in Lisp may complicate ownership.
- Cursor iteration order. LevelDB returns lexicographic key order, which (after the `C` prefix and the outpoint serialization) is *not* a useful "natural" UTXO order. The `coinstats hash_serialized` mode commits to a specific iteration order — make sure to follow it exactly.
