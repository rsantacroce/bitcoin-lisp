# 07 — Block storage

> Status: skeleton.

## Purpose

How blocks, undo data, and the block-index are persisted on disk. Defines the file formats (`blk*.dat`, `rev*.dat`), the LevelDB wrappers (`blocks/index/` and `chainstate/`), and the rotation/pruning logic.

The on-disk format is **not** a consensus contract — two nodes can use different storage strategies and still agree on consensus, as long as the in-memory semantics match. But if you want your Lisp node to be able to read an existing Bitcoin Core data directory (very useful for development), the formats here must be honored.

## Source roots

- `src/node/blockstorage.h` / `blockstorage.cpp` — `BlockManager`, the central block-storage owner; `WriteBlock`, `ReadBlock`, undo I/O, pruning.
- `src/flatfile.h` / `flatfile.cpp` — `FlatFilePos`, `FlatFileSeq` — sequenced disk files with preallocation.
- `src/dbwrapper.h` / `dbwrapper.cpp` — `CDBWrapper`, `CDBBatch`, `CDBIterator` — LevelDB-on-disk wrappers (`obfuscation` lives here).
- `src/leveldb/` — vendored upstream LevelDB.
- `src/kernel/blockmanager_opts.h` — startup options bundle for `BlockManager`.
- `src/txdb.h` / `txdb.cpp` — `CBlockTreeDB` (block-index LevelDB layer), `CCoinsViewDB` (chainstate, see doc 06).
- `src/undo.h` — `CTxUndo` / `CBlockUndo` (serialized per-block undo data).
- `src/streams.h` — `AutoFile`, `BufferedFile` (file-stream wrappers).

## Consensus-criticality

**Non-critical** — implementation detail. But: the in-memory data structures (`CBlockIndex`, undo records) populated from these files participate in consensus reads (e.g. lookups for `GetAncestor`, parent-block validation).

## Directory layout

```
<datadir>/
├── bitcoin.conf
├── debug.log
├── peers.dat
├── anchors.dat
├── mempool.dat
├── banlist.json
├── blocks/
│   ├── blk00000.dat    block bodies, append-only, ~128 MiB each
│   ├── blk00001.dat
│   ├── …
│   ├── rev00000.dat    per-block undo data, parallel index to blk files
│   ├── rev00001.dat
│   ├── …
│   ├── xor.dat         32-byte obfuscation key (added in recent versions)
│   └── index/          LevelDB: block index (B keys), file info (f keys), flags
├── chainstate/         LevelDB: UTXO set (see doc 06)
└── indexes/
    ├── txindex/        (if enabled)
    ├── coinstats/      (if enabled)
    └── blockfilter/    (if enabled)
```

## `blk*.dat` (block files)

Append-only flat files containing one or more serialized blocks. Each block on disk:

```
4 bytes  network magic (CChainParams::pchMessageStart)
4 bytes  serialized block length (little-endian uint32)
N bytes  CBlock serialization with witness (TX_WITH_WITNESS)
```

Multiple blocks are simply concatenated. A new file is opened when the current one's size would exceed `MAX_BLOCKFILE_SIZE` (128 MiB by default).

Pin: `WriteBlock` — `src/node/blockstorage.h:397`; magic-and-length framing — `src/node/blockstorage.cpp` `WriteBlockToDisk`.

### Block file preallocation

`FlatFileSeq` preallocates in `BLOCKFILE_CHUNK_SIZE` (16 MiB) increments so the OS can lay out files contiguously, avoiding fragmentation. The "used size" is tracked in `CBlockFileInfo` (`src/node/blockstorage.h:59`) and persisted in the block-index DB.

Pin: `FlatFileSeq::Allocate` — `src/flatfile.h:73`.

## `rev*.dat` (undo files)

One undo record per non-genesis block. Each record:

```
4 bytes  network magic
4 bytes  serialized undo length
N bytes  CBlockUndo (vector<CTxUndo>, one entry per non-coinbase tx)
32 bytes SHA256d checksum (over: hashPrev || undo bytes)
```

The checksum binds the undo to its parent block hash, so an undo applied to the wrong block is detected.

Undo data is only needed to **disconnect** a block during reorgs. Once a block is deeply buried (and pruning is enabled), its rev file segment can be freed.

Pin: `UndoWriteToDisk` / `UndoReadFromDisk` — `src/node/blockstorage.cpp`.

## `xor.dat` (obfuscation key)

A 32-byte random key used to XOR all bytes written to `blk*.dat` and `rev*.dat` files. The chainstate DB has its own obfuscation key. Purpose: avoid antivirus signatures matching well-known blocks. Initialized once per datadir; never changes.

A Lisp port reading an existing data dir must honor this XOR.

## `blocks/index/` LevelDB

Records (key prefix → meaning):

| Prefix | Key | Value |
|--------|-----|-------|
| `b` | block hash | `CDiskBlockIndex` — header + file pointers + status |
| `f` | file number | `CBlockFileInfo` — used size, height range, time range |
| `l` | (none) | last block file number |
| `B` | (none) | "reindexing" flag |
| `t` | txid | `CDiskTxPos` (only if `-txindex` enabled; recorded by the index, not here) |
| `F` | flag name | bool flag (e.g. `-prune` was enabled) |

Pin: `CBlockTreeDB` — `src/txdb.h`. Iteration: on startup, all `b` keys are read to rebuild the in-memory `m_block_index` map; all `f` keys are read into `m_blockfile_info`.

## `BlockManager` — the central owner

Pin: `class BlockManager` — `src/node/blockstorage.h:195`. Holds:

- `m_block_index` — `unordered_map<uint256, CBlockIndex>` of every header ever seen.
- `m_blockfile_info` — `vector<CBlockFileInfo>` indexed by file number.
- The `CBlockTreeDB` (`blocks/index`).
- The `FlatFileSeq` for both `blk` and `rev`.

Threading: `BlockManager` is owned by `ChainstateManager`. Read access generally requires `cs_main`; some methods take their own internal locks.

Key methods:
- `FindBlockPos(...)`, `FindUndoPos(...)` — allocate disk space, opening a new file if needed.
- `WriteBlock(block, height) → FlatFilePos` — append to current block file.
- `ReadBlock(block, pos)` — load a block back from disk (with witness).
- `ReadRawBlock(...)` — same but returns raw bytes (used to forward to peers without re-serialization).
- `FlushBlockFile(...)` — fsync (`-blocksonly`/`-disablefastlogs`/`-blocksdir`).
- `PruneBlockFiles(...)` — delete files entirely below the prune height.

## Pruning

`-prune=N` (where N is target disk usage in MiB) causes the node to delete `blk`/`rev` files whose contents are all below the prune height. The block-index entries remain (the headers are tiny); only block bodies and undo data are deleted. Pruning is incompatible with `-txindex`, `-coinstatsindex`, `-rest`, and serving historical blocks to peers.

Pruning interacts with assumeutxo: when a snapshot is loaded, the node can prune everything below the snapshot base block.

## Reindex

`-reindex` rebuilds the block-index DB and chainstate from scratch by re-reading every `blk*.dat`. `-reindex-chainstate` only rebuilds chainstate (faster but needs index intact).

The reindex process walks every blk file in order, parses each block, validates it as if newly received, and reconnects it. Slow but recoverable.

## `dbwrapper` — LevelDB abstraction

Pin: `class CDBWrapper` — `src/dbwrapper.h:176`. Used for `blocks/index/`, `chainstate/`, every index. Provides:

- `Read<K, V>(key) → optional<V>` / `Write(key, value)` / `Erase(key)`.
- `WriteBatch(batch) → bool` — atomic multi-record write.
- `NewIterator()` — `CDBIterator`.
- Obfuscation key support (XOR'd into values on read/write).
- Per-DB tuning (cache size, write buffer, max open files).

LevelDB is single-process — only one bitcoin instance may have any of these DBs open at once. Locking is enforced by `LOCK` files in each LevelDB directory.

## `AutoFile` and `BufferedFile`

`src/streams.h`. RAII wrappers around `FILE*`:
- `AutoFile` — owning, fclose on destruction; can chain to a Hasher to compute on-the-fly checksum.
- `BufferedFile` — readahead buffer for sequential reads (used by `ReadBlock`).

## Algorithms (Lisp pseudocode)

### Write a block to disk

```lisp
(defun write-block (blockman block height)
  "Append BLOCK to the current blk file, opening a new one if needed.
   Returns (file-num, position) — the location at which the block starts."
  (let* ((serialized (serialize-block block :witness :auto))
         (frame-size (+ 4 4 (length serialized))))  ; magic + length + body
    (multiple-value-bind (file-num pos)
        (find-next-block-pos blockman frame-size height (block-time block))
      (with-blk-file-stream (s blockman file-num :append t)
        (file-position s pos)
        (write-bytes s (blockman-network-magic blockman))   ; 4 bytes
        (write-le-uint32 s (length serialized))             ; 4 bytes
        (write-bytes s (xor-with-obfuscation-key serialized blockman))
        (finish-output s))
      (update-block-file-info blockman file-num
                              :add-size frame-size
                              :height height
                              :time (block-time block))
      (values file-num pos))))
```

### Read a block from disk

```lisp
(defun read-block (blockman pos)
  "Open the blk file at POS, read magic + length, then the body."
  (with-blk-file-stream (s blockman (flatfile-pos-file pos))
    (file-position s (flatfile-pos-pos pos))
    (let ((magic (read-bytes s 4)))
      (unless (equalp magic (blockman-network-magic blockman))
        (error "Block file framing magic mismatch at ~A" pos)))
    (let* ((len (read-le-uint32 s))
           (obfuscated (read-bytes s len))
           (body (xor-with-obfuscation-key obfuscated blockman)))
      (deserialize-block (make-byte-stream body)))))
```

### XOR obfuscation

```lisp
(defun xor-with-obfuscation-key (bytes blockman)
  "XOR every byte with the rotating obfuscation key. Idempotent — call again
   to undo. If no key is set (legacy data dir), returns BYTES unchanged."
  (let ((key (blockman-obfuscation-key blockman)))
    (cond
      ((null key) bytes)
      (t (let* ((klen (length key))
                (out (make-array (length bytes)
                                 :element-type '(unsigned-byte 8))))
           (loop for i below (length bytes) do
             (setf (aref out i)
                   (logxor (aref bytes i) (aref key (mod i klen)))))
           out)))))
```

### Reindex (recover blocks from blk files without index)

```lisp
(defun reindex-blocks (blockman validator)
  "Walk every blk*.dat in order, find each block by magic-byte scan,
   parse, validate, connect."
  (loop for file-num from 0
        for path = (blk-file-path blockman file-num)
        while (file-exists-p path)
        do (with-blk-file-stream (s blockman file-num :read-only t)
             (loop while (not (stream-at-eof-p s)) do
               (scan-for-magic s (blockman-network-magic blockman))
               (let* ((len (read-le-uint32 s))
                      (body (xor-with-obfuscation-key (read-bytes s len)
                                                      blockman))
                      (block (deserialize-block (make-byte-stream body))))
                 (process-new-block validator block
                                    :force-processing t
                                    :min-pow-checked t))))))

(defun scan-for-magic (stream magic)
  "Advance STREAM until we see the magic bytes (or EOF). Tolerant to
   trailing zeros from preallocation."
  (let ((window (make-array (length magic) :element-type '(unsigned-byte 8))))
    (loop until (equalp window magic) do
      (let ((b (read-byte stream nil :eof)))
        (when (eq b :eof) (return-from scan-for-magic nil))
        (rotate-left window)
        (setf (aref window (1- (length magic))) b)))))
```

### Undo write/read

```lisp
(defun write-undo (blockman block-undo prev-block-hash)
  "Append block-undo to the current rev file, with a SHA256d checksum
   binding it to the parent block hash."
  (let* ((body  (serialize-block-undo block-undo))
         (chksum (sha256d (concatenate 'octet-vector prev-block-hash body))))
    (multiple-value-bind (file-num pos)
        (find-next-undo-pos blockman (+ 4 4 (length body) 32))
      (with-rev-file-stream (s blockman file-num :append t)
        (file-position s pos)
        (write-bytes s (blockman-network-magic blockman))
        (write-le-uint32 s (length body))
        (write-bytes s (xor-with-obfuscation-key body blockman))
        (write-bytes s chksum))                  ; checksum NOT obfuscated
      (values file-num pos))))

(defun read-undo (blockman pos prev-block-hash)
  (with-rev-file-stream (s blockman (flatfile-pos-file pos))
    (file-position s (flatfile-pos-pos pos))
    (read-bytes s 4)                              ; skip magic
    (let* ((len (read-le-uint32 s))
           (body (xor-with-obfuscation-key (read-bytes s len) blockman))
           (chksum (read-bytes s 32))
           (expected (sha256d (concatenate 'octet-vector prev-block-hash body))))
      (unless (equalp chksum expected)
        (error "Undo file checksum mismatch — file corruption or wrong prev hash"))
      (deserialize-block-undo (make-byte-stream body)))))
```

### Pruning

```lisp
(defun prune-block-files (blockman keep-tip-window prune-target-bytes)
  "Delete blk and rev files whose entire content is below the tip's
   KEEP-TIP-WINDOW depth, until disk usage drops below PRUNE-TARGET-BYTES."
  (let ((files-to-delete '()))
    (loop for info in (blockman-blockfile-info blockman)
          for file-num from 0
          when (< (cblockfileinfo-height-last info)
                  (- (chain-tip-height blockman) keep-tip-window))
          do (push file-num files-to-delete))
    ;; Sort by height — delete oldest first.
    (setf files-to-delete (sort files-to-delete #'<))
    (let ((freed 0))
      (loop while (and files-to-delete
                       (> (current-disk-usage blockman)
                          prune-target-bytes))
            do (let ((file-num (pop files-to-delete)))
                 (delete-file (blk-file-path blockman file-num))
                 (delete-file (rev-file-path blockman file-num))
                 (incf freed (cblockfileinfo-size
                              (elt (blockman-blockfile-info blockman) file-num)))
                 (mark-block-file-pruned blockman file-num)))
      freed)))
```

## Edge cases (explicit enumeration)

1. **Magic-byte appearance in block payload**: extremely rare but possible (it's just 4 bytes). Reindex scan must read length and skip *the full block*, not just continue byte-by-byte after the first magic match.
2. **Preallocation padding**: blk files are preallocated in 16 MiB chunks. The "used size" is tracked in `CBlockFileInfo`; trailing bytes after the used size may be NUL or stale data. Reindex must respect file-info bounds.
3. **Partial write on crash**: a block is written before its index entry is updated. On startup with a corrupted final block, the block-index DB doesn't know about it; reindex finds and re-applies. Don't assume blk + index are atomically consistent.
4. **Undo file written before the block is committed**: same recovery — if the rev entry exists but the corresponding block-index entry is missing, the rev entry is orphaned. Acceptable since undo is only read during disconnect, never during forward play.
5. **Obfuscation key absent**: pre-0.10 data dirs (or freshly created without obfuscation). Treat missing key as "no XOR" — don't apply, don't error.
6. **`MAX_BLOCKFILE_SIZE` (128 MiB)**: a single block ≥ this size is a consensus violation anyway (`MAX_BLOCK_WEIGHT = 4M`), but defensively `find-next-block-pos` should error rather than overflow.
7. **`nFile` is signed `int32_t`**: a `-1` value means "unknown / not yet on disk." Sentinel for `CBlockIndex` entries whose body hasn't been received.
8. **Cross-file blocks**: a single block never spans two files. If the current file can't fit, the entire block goes to a new file.
9. **LevelDB cursor iteration order = byte lex order**: when walking the `b` prefix to rebuild the block index, results are NOT in height order. Sort after the load.
10. **Read errors from LevelDB**: wrapped by `CCoinsViewErrorCatcher` to abort the node. The Lisp impl should do the same — a DB-read error during validation is unrecoverable; surface immediately rather than continue and possibly corrupt chainstate.
11. **Pruning with active indexes**: blocked by pruning protection — an enabled txindex/coinstats/blockfilter must finish indexing past the prune horizon before files are deletable.
12. **Reindex after prune**: requires the blk files; pruning destroyed them. The Lisp impl should refuse `--reindex` if the prune horizon is set.

## Test corpus

| Source | What |
|--------|------|
| Round-trip on regtest | Mine 1000 blocks via Core's `generate`, then read the blk files with the Lisp impl, and assert every block hash matches. |
| `xor.dat` honoring | Take a real Bitcoin Core data dir, load the obfuscation key from `<datadir>/blocks/xor.dat`, read a block, and assert the body deserializes to a valid block. |
| Reindex from corrupted index | Move/delete `blocks/index/` and re-run; node should rebuild from blk files. |
| Crash-recovery sim | Truncate a blk file mid-block, restart, expect graceful recovery (drop the partial block; reindex regenerates). |
| Property test | Round-trip every `CBlockUndo`: write, read, compare bytes. |
| Disk-format compatibility | A Lisp node started on an existing Core data dir should pass `getblockheader <tip-hash>` agreement with Core run on the same dir. |

## Invariants & assumptions

1. **Block files are append-only** in steady state. A reindex rewrites them but never modifies in place.
2. **Network magic at the start of each disk block** is the same as the P2P wire magic. Useful as a sync marker for reindex recovery (skip junk bytes until magic).
3. **`hashBlock` in chainstate corresponds to the last applied block.** On startup, if it's an unknown hash, the node aborts.
4. **`CDiskBlockIndex` is `CBlockIndex` minus the parent pointer + plus `nVersion` of the serialized form.** Parent pointers are rebuilt in memory.
5. **The block-index map is keyed by block hash, but the iteration order at startup is arbitrary** (LevelDB key order). Tree reconstruction sorts by `nHeight` after loading.
6. **`FlatFilePos.IsNull()` (file = -1, pos = 0) means "no data on disk"** — pre-block-download or pruned.

## Historical quirks

- **The leading network-magic bytes were originally intended as a "find the start of a block within a corrupt file" marker** — now mostly a vestige but still serves that purpose during reindex.
- **`obfuscate_key` did not always exist** — early data dirs had no obfuscation. A version flag in chainstate signals which mode is in use. On modern Bitcoin Core a freshly created datadir always has obfuscation enabled.
- **Pruning vs assumeutxo**: pre-assumeutxo, a pruned node had to do full IBD then prune; with assumeutxo, the historical chain can be skipped entirely if the snapshot is trusted (see doc 09).
- **`-reindex` after a prune** is destructive — it requires the `blk` files to be present, which prune deleted. Documented in `doc/reduce-traffic.md`.

## BIP references

No BIPs cover on-disk format. Closest: BIP157/158 (block-filter index format) — see doc 13.

## Lisp considerations

- **Reading existing Bitcoin Core datadir.** The pragmatic dev path. Implement just enough to read: the obfuscation key, the LevelDB block-index, the `blk*.dat` framing. Then validate the same chain Core sees, end-to-end. Cross-check by piping the same chain through both.
  - LevelDB FFI: `cl-leveldb` or hand-rolled CFFI. The API surface is tiny (4-5 calls).
- **Writing.** Can come later. A read-only Lisp node that follows Core's data is a useful early milestone.
- **`FlatFilePos` ≡ `(file . pos)` cons.** Don't make a struct; it's everywhere.
- **`CBlockUndo` round-trip-test.** Take a real block, compute undo via `ConnectBlock`, serialize, deserialize, compare. This is high-leverage testing.
- **fsync discipline.** Bitcoin Core fsyncs at well-defined points (end of block apply, before chainstate flush). A Lisp impl that follows the same pattern is good citizenship; one that doesn't risks corrupted chainstate on power loss.
- **AutoFile/BufferedFile.** Use `with-open-file` and explicit buffer reads; CL's standard streams are heavyweight but workable. For perf, FFI to `read(2)` on Linux/Mac is reasonable.

## Open questions

- Whether to bind to LevelDB via FFI or replace with sqlite / a CL-native KV. FFI keeps on-disk compatibility with Core; CL-native is easier to verify. Tentative answer: FFI for chainstate (so we can swap data dirs with Core), CL-native for *new* indexes if any.
- Whether the Lisp node should support pruning in milestone 1. Probably no; archival is simpler and pruning adds complexity around "which files do I have." Pruning is a milestone-3 feature.
- Reindex semantics — do we want it? Useful for debugging and recovery. Implement once a full sync works.
- 32-bit nFile cap — historically a constraint on number of block files; with 128 MiB files, mainnet today has ~5000 files, well below cap.
