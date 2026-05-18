# 01 — Serialization & primitives

> Status: skeleton. Source pins reflect upstream SHA in `../.upstream-ref`.

## Purpose

Define the **byte-exact** wire and disk format for every primitive in Bitcoin: integers, variable-length sizes, byte strings, hashes, scripts, transactions, blocks. A Lisp reimplementation must reproduce these formats bit-for-bit — divergence here cascades into wrong txids, wrong merkle roots, wrong block hashes, and consensus failure.

## Source roots

- `src/serialize.h` — `Serialize`/`Unserialize`, `CompactSize`, `VarInt`, the `SERIALIZE_METHODS` macro, `SizeComputer`, parameter-passing streams.
- `src/streams.h` / `src/streams.cpp` — concrete stream classes (`DataStream`, `VectorReader`, `AutoFile`, `BufferedFile`, `HashedSourceWriter`).
- `src/primitives/transaction.h` / `src/primitives/transaction.cpp` — `COutPoint`, `CTxIn`, `CTxOut`, `CScriptWitness`, `CTransaction`, `CMutableTransaction`, txid/wtxid computation.
- `src/primitives/block.h` / `src/primitives/block.cpp` — `CBlockHeader`, `CBlock`, `CBlockLocator`.
- `src/primitives/transaction_identifier.h` — `Txid`, `Wtxid` typed-hash wrappers.
- `src/uint256.h` / `src/uint256.cpp` — `base_blob<BITS>`, `uint160`, `uint256`.
- `src/hash.h` / `src/hash.cpp` — `CHash256` (double SHA-256), `CHash160`, `HashWriter`, `TaggedHash` (BIP340).
- `src/compressor.h` / `src/compressor.cpp` — UTXO-storage compression of amounts and scripts (see also doc 06).

## Consensus-criticality

**Critical — byte-exact.** Every byte produced by serialization is observable: hashes, network messages, on-disk format. A single off-by-one or endianness flip will fork the chain.

## Primitive encodings

### Fixed-width integers — little-endian

All integer fields in Bitcoin's wire/disk formats are **little-endian**, regardless of host byte order.

| Type | Bytes | Notes |
|------|-------|-------|
| `uint8_t` / `unsigned char` | 1 | |
| `uint16_t` | 2 | |
| `uint32_t` | 4 | Block header `nVersion` (signed), `nTime`, `nBits`, `nNonce`; tx `version` (note: unsigned per recent refactors), `nLockTime`, `nSequence`. |
| `int32_t` | 4 | Block `nVersion` is signed but practically only positive values used. |
| `int64_t` / `uint64_t` | 8 | `CAmount` is `int64_t`, denominated in satoshis. |

Source: `ser_writedata*` / `ser_readdata*` functions in `src/serialize.h` (around line 240).

### CompactSize (varint used for vector lengths)

Used for the length prefix of every vector/string in the wire format.

| First byte | Encoding | Effective range |
|------------|----------|-----------------|
| `0x00..0xFC` | The byte itself | `0..252` |
| `0xFD` | followed by `uint16_t` LE | `253..0xFFFF` |
| `0xFE` | followed by `uint32_t` LE | `0x10000..0xFFFFFFFF` |
| `0xFF` | followed by `uint64_t` LE | `0x100000000..` |

The decoder enforces **canonical encoding** (smallest prefix that fits the value) and rejects sizes above `MAX_SIZE = 0x02000000` (32 MiB) when reading sizes for containers.

Pins:
- `WriteCompactSize` — `src/serialize.h:300`
- `ReadCompactSize` — `src/serialize.h:332` (canonical check at `:344`, `:350`, `:356`; range check at `:358`)
- `MAX_SIZE` — `src/serialize.h:34`

### VarInt (internal, NOT used on the wire)

A different varint scheme (`src/serialize.h:364+`): MSB base-128 with bias. Used internally for some compact on-disk records (notably in the UTXO compressor); **never** appears on the P2P wire. Two flavors: `VARINT_MODE::DEFAULT` and `VARINT_MODE::NONNEGATIVE_SIGNED`. Don't confuse this with CompactSize.

### Byte strings & vectors

A `std::vector<T>` is `CompactSize(length) || T[0] || T[1] || ... || T[length-1]`.
A `std::string` is the same with byte elements. A `CScript` is a `std::vector<unsigned char>` under the hood.

### Hashes (`uint256`)

32 raw bytes, transmitted little-endian (in the sense of: stored in memory the same way they are written to the wire). The hex display convention used by RPC and explorers is **byte-reversed** — txids and block hashes you copy/paste from a block explorer are the LE bytes printed in reverse order.

Source: `base_blob<BITS>` at `src/uint256.h:25`. `uint256 = base_blob<256>`.

## Hashing primitives

| Primitive | Definition | Source |
|-----------|------------|--------|
| `SHA256(x)` | NIST SHA-256 | `src/crypto/sha256.cpp` |
| `SHA256d(x)` = `SHA256(SHA256(x))` | "Double-SHA-256"; used for txid, wtxid (with witness data), block hash, merkle nodes | `CHash256` — `src/hash.h:24` |
| `Hash160(x)` = `RIPEMD160(SHA256(x))` | Used for legacy P2PKH/P2SH addresses | `CHash160` — `src/hash.h:49` |
| `HashWriter` | Streaming `SHA256d` over arbitrary serialized data | `src/hash.h:100` |
| `TaggedHash(tag)` | BIP340: `SHA256(SHA256(tag) || SHA256(tag) || msg)` — domain-separated single-SHA-256 | `src/hash.h:219` |

Note that **txid/blockhash use SHA256d (double SHA-256)** but **Taproot uses single tagged SHA-256**. They are different cryptographic primitives that happen to share the underlying compression function.

## The transaction format

### Basic (pre-SegWit) format

```
uint32        version
CompactSize   |vin|
CTxIn[]       vin     // for each: COutPoint(32+4) + CompactSize(|scriptSig|) + scriptSig + uint32 nSequence
CompactSize   |vout|
CTxOut[]      vout    // for each: int64 nValue + CompactSize(|scriptPubKey|) + scriptPubKey
uint32        nLockTime
```

### Extended (SegWit, BIP141/BIP144) format

If the SegWit marker bytes appear, the format becomes:

```
uint32                version
0x00                  marker     // must be 0; placed where |vin| CompactSize would be
0x01                  flags      // currently only bit 0 ("has witness") is valid
CompactSize           |vin|
CTxIn[]               vin        // same as basic, scriptWitness NOT included here
CompactSize           |vout|
CTxOut[]              vout
CScriptWitness[]      witnesses  // |vin| witnesses, each: CompactSize(|stack|) + stack items
uint32                nLockTime
```

Each stack item is itself a length-prefixed byte string.

A transaction is serialized **with** witness when it goes on the wire / in a block, and serialized **without** witness when computing the legacy **txid**.

Source pins:
- Format comment block — `src/primitives/transaction.h:184` (basic) and `:190` (extended).
- `SerializeTransaction` — `src/primitives/transaction.h:241`
- `UnserializeTransaction` — `src/primitives/transaction.h:201`
- "Superfluous witness record" rejection — `src/primitives/transaction.h:230`
- `TX_WITH_WITNESS` / `TX_NO_WITNESS` params — `src/primitives/transaction.h:180`

### txid vs wtxid

| Hash | What is hashed | Used for |
|------|----------------|----------|
| `txid` | Tx serialized **without** witness, then `SHA256d` | Outpoints (spent by future tx), merkle root in non-segwit-aware view, mempool keys |
| `wtxid` | Tx serialized **with** witness, then `SHA256d` (for coinbase: defined as all-zeros) | Witness merkle root (in coinbase OP_RETURN commitment), p2p `wtxid` relay |

Source:
- `CTransaction::ComputeHash` — `src/primitives/transaction.cpp` (search for `ComputeHash`)
- `CTransaction::ComputeWitnessHash` — same file

Implementation note: `CTransaction` caches both hashes at construction time; they are `const` members. A Lisp port should follow this — recompute on mutation is too easy to get wrong.

### Coinbase transaction

Identified by exactly one input whose outpoint is `(0x00…00, 0xFFFFFFFF)`. Its `scriptSig` is unconstrained data (typically including the block height per BIP34). It has no signature to check; the `scriptSig` is not a script that gets executed.

Source: `CTransaction::IsCoinBase` — `src/primitives/transaction.h:341`.

## The block format

```
CBlockHeader (80 bytes total):
  int32     nVersion          // little-endian (also carries soft-fork signaling bits, see versionbits)
  uint256   hashPrevBlock     // 32 bytes
  uint256   hashMerkleRoot    // 32 bytes (over txids; NOT wtxids)
  uint32    nTime
  uint32    nBits             // compact-encoded difficulty target
  uint32    nNonce

CompactSize  |vtx|
CTransaction[] vtx            // first entry is the coinbase; serialized with witness if any tx has witness
```

The 80-byte fixed header is what gets hashed for proof-of-work (`SHA256d` of those 80 bytes); the result must be ≤ target derived from `nBits`. See doc 05.

Source pins:
- `CBlockHeader` — `src/primitives/block.h:26`
- `CBlock` — `src/primitives/block.h:73`
- `CBlockHeader::GetHash` — `src/primitives/block.cpp`

### Witness commitment

Located inside the coinbase transaction as an `OP_RETURN`-style output with a specific magic prefix (`0xaa 0x21 0xa9 0xed`) followed by `SHA256d(witness_merkle_root || nonce)`. Computed and validated in `src/validation.cpp` (`GenerateCoinbaseCommitment`, `CheckWitnessCommitment` paths) — covered in doc 04/08.

## `SERIALIZE_METHODS` macro and field ordering

Bitcoin Core uses a macro-driven serialization framework where each class declares the *fields it includes and their order* in a single `SERIALIZE_METHODS` invocation. Example (`COutPoint`):

```cpp
SERIALIZE_METHODS(COutPoint, obj) { READWRITE(obj.hash, obj.n); }
```

This expands to symmetric `Serialize` and `Unserialize` methods. The macro guarantees that read order matches write order — the lisp equivalent is to have a single `defmethod serialize`/`defmethod deserialize` pair declared from one source of truth (e.g. a `define-bitcoin-struct` macro).

Source: `SERIALIZE_METHODS` definition — `src/serialize.h:170` (approx).

## Parameter-passing streams (`SerParams`)

Some types serialize differently depending on context. Example: `CTransaction` needs to know whether witness is allowed. Bitcoin Core attaches typed parameter objects to streams via `WithParams`/`GetParams`:

```cpp
DataStream ss;
ss << TX_WITH_WITNESS(tx);  // serialize with witness
```

Source: `SER_PARAMS_OPFUNC` & `ParamsWrapper` — `src/serialize.h` around line 1100.

### Implications for porting

A Lisp port should pass an explicit context object (e.g. an `&key witness-allowed` argument or a special variable) rather than mimicking C++ template-stream params. The important property is that *every* call site of transaction (de)serialization is explicit about whether witness is included.

## `SizeComputer` — measure without writing

`src/serialize.h` defines a `SizeComputer` stream that pretends to serialize but only counts bytes. Used to determine block weight, fee rates, sigop budgets without actually allocating buffers.

A Lisp port should provide an equivalent `(serialize-size obj)` function. The naive approach (serialize to a discard buffer) is fine for correctness but wasteful; production code should mirror the dedicated path.

## `MAX_SIZE` and other resource limits at the deserialization layer

| Constant | Value | Purpose |
|----------|-------|---------|
| `MAX_SIZE` (`src/serialize.h:34`) | `0x02000000` = 32 MiB | Upper bound on any single CompactSize-prefixed container. |
| `MAX_VECTOR_ALLOCATE` | varies per call | Caller-side limit, often stricter than `MAX_SIZE`. |

These limits are *deserialization* defenses, not consensus rules — they prevent OOM on malicious input. Consensus has its own (tighter) limits applied after deserialization.

## Algorithms (Lisp pseudocode)

### CompactSize write

```lisp
(defun write-compact-size (stream n)
  "Write a CompactSize-encoded length prefix to STREAM. N must be a
   non-negative integer ≤ 2^64-1."
  (declare (type (unsigned-byte 64) n))
  (cond
    ((< n 253)
     (write-byte n stream))
    ((<= n #xFFFF)
     (write-byte 253 stream)
     (write-le-uint16 n stream))
    ((<= n #xFFFFFFFF)
     (write-byte 254 stream)
     (write-le-uint32 n stream))
    (t
     (write-byte 255 stream)
     (write-le-uint64 n stream))))
```

### CompactSize read (with canonical-encoding check)

```lisp
(define-condition non-canonical-compact-size (consensus-error) ())
(define-condition compact-size-too-large    (consensus-error) ())

(defun read-compact-size (stream &key (range-check t))
  "Read a CompactSize-encoded length. Signals NON-CANONICAL-COMPACT-SIZE
   if the encoding is not the shortest form, and COMPACT-SIZE-TOO-LARGE
   if RANGE-CHECK is true and the value exceeds +max-size+."
  (let ((tag (read-byte stream)))
    (let ((n (cond
               ((< tag 253) tag)
               ((= tag 253)
                (let ((v (read-le-uint16 stream)))
                  (when (< v 253)
                    (error 'non-canonical-compact-size))
                  v))
               ((= tag 254)
                (let ((v (read-le-uint32 stream)))
                  (when (< v #x10000)
                    (error 'non-canonical-compact-size))
                  v))
               (t                            ; tag = 255
                (let ((v (read-le-uint64 stream)))
                  (when (< v #x100000000)
                    (error 'non-canonical-compact-size))
                  v)))))
      (when (and range-check (> n +max-size+))
        (error 'compact-size-too-large))
      n)))

(defconstant +max-size+ #x02000000)         ; 32 MiB — see src/serialize.h:34
```

### Transaction serialize (BIP141-aware)

```lisp
(defun serialize-transaction (tx stream &key (witness :auto))
  "Serialize TX to STREAM. WITNESS is :ALWAYS, :NEVER, or :AUTO (include
   witness data iff any input has a non-empty witness)."
  (let ((include-witness
          (ecase witness
            (:always t)
            (:never  nil)
            (:auto   (some #'non-empty-witness-p (tx-inputs tx))))))
    (write-le-uint32 (tx-version tx) stream)
    (when include-witness
      (write-byte 0 stream)                  ; marker
      (write-byte 1 stream))                 ; flags (only bit 0 defined)
    (write-compact-size (length (tx-inputs tx)) stream)
    (dolist (in (tx-inputs tx))
      (serialize-outpoint   (txin-prevout in)    stream)
      (write-var-bytes      (txin-script-sig in) stream)
      (write-le-uint32      (txin-sequence in)   stream))
    (write-compact-size (length (tx-outputs tx)) stream)
    (dolist (out (tx-outputs tx))
      (write-le-int64       (txout-value out)         stream)
      (write-var-bytes      (txout-script-pubkey out) stream))
    (when include-witness
      (dolist (in (tx-inputs tx))
        (serialize-witness-stack (txin-witness in) stream)))
    (write-le-uint32 (tx-locktime tx) stream)))
```

### Transaction deserialize (with marker disambiguation)

```lisp
(defun deserialize-transaction (stream &key (allow-witness t))
  "Read a serialized transaction from STREAM. Detects the SegWit marker
   sequence and reads the witness section accordingly. Signals
   SUPERFLUOUS-WITNESS-RECORD if flags=1 but all witnesses are empty,
   and UNKNOWN-TX-FLAGS for any flag bit other than 1."
  (let ((version (read-le-uint32 stream))
        flags
        vin
        vout)
    (setf vin (read-vector-of #'deserialize-txin stream))
    (cond
      ((and allow-witness (null vin))
       ;; SegWit marker: vin was actually the 0x00 marker; flags follow.
       (setf flags (read-byte stream))
       (unless (= (logand flags 1) flags)
         (error 'unknown-tx-flags :flags flags))
       (setf vin  (read-vector-of #'deserialize-txin stream)
             vout (read-vector-of #'deserialize-txout stream)))
      (t
       (setf vout (read-vector-of #'deserialize-txout stream))))
    (when (and flags (= (logand flags 1) 1))
      (dolist (in vin)
        (setf (txin-witness in)
              (read-vector-of #'read-var-bytes stream)))
      (unless (some #'non-empty-witness-p vin)
        (error 'superfluous-witness-record)))
    (let ((locktime (read-le-uint32 stream)))
      (make-transaction :version  version
                        :inputs   vin
                        :outputs  vout
                        :locktime locktime))))
```

### HashWriter (streaming SHA256d)

```lisp
(defstruct hash-writer
  (state (sha256-init) :type sha256-state))

(defun hash-writer-update (hw bytes)
  (sha256-update (hash-writer-state hw) bytes))

(defun hash-writer-finalize-sha256 (hw)
  "Single SHA-256 of all bytes written. Used for BIP340 tagged hashes."
  (sha256-final (hash-writer-state hw)))

(defun hash-writer-finalize (hw)
  "Double SHA-256 (SHA256d) of all bytes written. Used for txid, wtxid,
   block hash, merkle nodes."
  (sha256 (hash-writer-finalize-sha256 hw)))

(defmacro with-hash-writer ((var) &body body)
  `(let ((,var (make-hash-writer)))
     ,@body
     (hash-writer-finalize ,var)))

;; Example: txid computation
(defun compute-txid (tx)
  (with-hash-writer (hw)
    (serialize-transaction tx (make-hash-sink hw) :witness :never)))
```

### Tagged hash with precomputed midstate (BIP340)

```lisp
(defun make-tagged-hasher (tag)
  "Precompute the SHA-256 midstate after SHA256(tag) || SHA256(tag).
   Returns a thunk that, given a message, computes the tagged hash."
  (let* ((tag-hash (sha256 (string-to-octets tag :ascii)))
         (prefix   (concatenate '(simple-array (unsigned-byte 8) (*))
                                tag-hash tag-hash))
         (midstate (sha256-state-after prefix)))
    (lambda (msg)
      (let ((state (copy-sha256-state midstate)))
        (sha256-update state msg)
        (sha256-final state)))))

(defvar +tagged-tapsighash+ (make-tagged-hasher "TapSighash"))
(defvar +tagged-tapleaf+    (make-tagged-hasher "TapLeaf"))
(defvar +tagged-tapbranch+  (make-tagged-hasher "TapBranch"))
(defvar +tagged-taptweak+   (make-tagged-hasher "TapTweak"))
```

### SizeComputer-equivalent

```lisp
(defstruct size-sink
  (count 0 :type (unsigned-byte 64)))

(defmethod write-bytes ((sink size-sink) bytes)
  (incf (size-sink-count sink) (length bytes)))

(defun serialized-size (obj)
  "Compute the serialized size of OBJ without allocating a buffer."
  (let ((sink (make-size-sink)))
    (serialize obj sink)
    (size-sink-count sink)))
```

## Edge cases (explicit enumeration)

Bugs in this layer manifest as wrong hashes, which silently fork the chain. Tests for each must be in the suite from day one.

1. **CompactSize non-canonical encodings**: `0xFD 0x00 0x00`, `0xFD 0x01 0x00`, …, `0xFD 0xFC 0x00` must all be rejected. Same pattern for 0xFE / 0xFF prefixes.
2. **CompactSize > `MAX_SIZE`** in container-length contexts: must error.
3. **Empty `vin` with witness flag = 1**: legal SegWit *marker* placement; reader must reinterpret as marker+flags. **Empty vin without flag**: legal pre-SegWit "empty" tx (should still error later on consensus grounds).
4. **`flags` byte with any bit other than bit 0 set**: must be rejected with `UNKNOWN_TX_FLAGS`.
5. **`flags=1` but all witness stacks empty**: must be rejected as `SUPERFLUOUS_WITNESS_RECORD`.
6. **A SegWit tx with `vin = []`** is malformed because the marker-disambiguation breaks (you can't tell marker+flags from real empty-vin). Consensus rejects empty-vin txs at a higher level, but the deserializer must not crash.
7. **Trailing bytes after a transaction** in a network message: must be detected (the caller knows how many bytes the transport gave them).
8. **`uint256` byte order**: little-endian in memory and on the wire; reversed only for human display. Confirm with the genesis block hash: as a hex string for display, the leading zeros come on the *left*; in the file on disk and in network messages, they come on the *right*.
9. **txid is computed without witness** even for a witness transaction; wtxid is computed with witness. They MUST give the same result for non-witness transactions.
10. **Coinbase wtxid is defined as `0x0000…0000`** (NOT computed) — the witness merkle root uses this convention.
11. **`CScript` is a length-prefixed byte string** (`var_bytes`) — the script bytes themselves are not CompactSize-prefixed internally.
12. **Length-zero `var_bytes`**: legal; serializes as just the byte `0x00`. Tests must cover (e.g. P2SH `scriptSig = empty + redeem` patterns).
13. **`CTxOut::nValue = -1` is the sentinel** for "spent / cleared" in `CCoinsView` semantics (doc 06) — never appears on the wire but may appear in chainstate-internal serialization paths.
14. **`CBlockLocator::nVersion = 70016`** is hard-coded; readers must accept any value but not change behavior on it.
15. **Hash of a missing or unknown tag** in `TaggedHash` is still a valid 32-byte value — the function is total. Tag mismatches manifest as wrong sighashes (silent failure), so tests must pin the tag strings.

## Test corpus

| Source | What it exercises |
|--------|-------------------|
| `src/test/data/script_tests.json` | Script execution; indirectly exercises tx serialization for sighash. |
| `src/test/data/sighash.json` | Legacy and BIP143 sighash byte streams. |
| `src/test/data/tx_valid.json` / `tx_invalid.json` | Tx-level acceptance. Each entry includes the raw tx bytes — round-trip them. |
| BIP143 / BIP341 vectors | Witness sighash, Taproot sighash. |
| Genesis block | Byte-exact serialization of the canonical first block. |
| Random mainnet block (e.g. #500000) | Full block round-trip; assert `block_hash(deserialize(b)) == known_hash`. |
| Property test | For random tx/block, `serialize(deserialize(b)) == b` AND `hash(serialize(t)) == known_txid`. |

## Invariants & assumptions

1. **Byte-exact round trip.** `serialize(deserialize(b)) == b` for every well-formed input. Tested by the `BasicFuzzer` family in `src/test/fuzz/`.
2. **Canonical CompactSize.** Decoders MUST reject non-minimal encodings (else txids and block hashes become malleable in unintended ways).
3. **No trailing data.** Wire/disk readers in consensus paths must verify the stream is fully consumed.
4. **Witness flag discipline.** A non-zero flags byte must imply at least one non-empty witness stack; an all-empty witness stacks but flags=1 must be rejected ("Superfluous witness record").
5. **txid never includes witness.** This is the property that makes pre-SegWit txids stable.
6. **Endianness is always little-endian on the wire**, never host-dependent.

## Historical quirks

- **Block hash byte order in displays.** The "human" hex form is the LE bytes printed in reverse — but the actual hash, the merkle nodes that contain it, the file storage, all use the natural LE order. Two display conventions (`ToString` on `uint256` reverses; raw stream does not).
- **Transaction version field is now treated as unsigned uint32** even though older code (and BIP literature) refers to it as `int32_t`. Recent refactors changed `CTransaction::version` to `uint32_t`. Pre-Taproot only versions 1 and 2 had meaning; post-Taproot the field is largely consensus-irrelevant but is still committed-to in some sighash variants.
- **`CBlockLocator` has a vestigial version field.** Hard-coded to `70016`; never used. See `src/primitives/block.h:125`.
- **`CTxOut::IsNull()` uses `nValue == -1`** as a sentinel for "empty/unfilled" output, not a wire-format thing — relevant only for `CCoinsView` semantics where missing/spent outputs are represented that way (see doc 06).

## BIP references

| Subject | BIP |
|---------|-----|
| Block header format | (pre-BIP, Satoshi original) |
| SegWit serialization (witness section + wtxid) | BIP141, BIP144 |
| Witness commitment in coinbase | BIP141 |
| Taproot uses single tagged SHA-256 | BIP340/341/342 |
| BIP34 height-in-coinbase | BIP34 |
| Tx `version` semantics (BIP68 requires version ≥ 2) | BIP68 |

## Lisp considerations

- **`uint256` type.** Define as `(simple-array (unsigned-byte 8) (32))`. Helpers: `make-uint256-from-hex` (reversing bytes for the human convention), `uint256-to-hex`, `uint256=`. Do **not** model as a bignum integer except for arithmetic on the PoW target — the byte order semantics will trip you up.
- **CompactSize.** Implement both `(write-compact-size stream n)` and `(read-compact-size stream &key (range-check t))`. Make the canonical-check failures distinguishable exception types so consensus paths can react.
- **Serialization macro.** A `define-bitcoin-struct` macro that generates `serialize`, `deserialize`, `serialize-size`, and `cached-hash` slots from one declaration is high-value early infrastructure — every primitive uses it.
- **No-copy buffers.** Bitcoin Core uses streams over byte arrays; in SBCL prefer `(simple-array (unsigned-byte 8) (*))` plus index cursors. A wrapper struct `(defstruct byte-stream data position)` mirroring `DataStream` is sufficient.
- **Hash caching.** `CTransaction` caches txid and wtxid. The Lisp equivalent: an immutable record with lazy `cached-txid` / `cached-wtxid` slots that are populated once on first access. Don't recompute per call.
- **Witness flag handling.** Make the `with-witness` / `without-witness` choice a required argument to `serialize-transaction` — no default. This catches the most common porting bug (computing the wrong txid).

## Open questions

- Do we want to store hashes in the "natural" LE byte order (matches Bitcoin Core internal representation) or the BE/display order (matches RPC output)? Recommendation: LE internally, BE only at display boundaries. Pick once, document everywhere.
- Should the deserialization path return a discriminated union (`(:ok . obj)` vs `(:err :non-canonical-compact-size)`) or signal CL conditions? Conditions are idiomatic but conditions across an FFI boundary to libsecp256k1 are awkward — pick a single style.
- How to handle the `SERIALIZE_METHODS` macro's compile-time symmetry guarantee in Lisp? Macros are easy; the harder question is how to express the *invariant* ("read order = write order") in a way that survives refactoring. A property-based test (round-trip every type) gives runtime coverage; a static check is harder.
