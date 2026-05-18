# 05 — Proof-of-work & chain parameters

> Status: skeleton.

## Purpose

How a block proves it cost real-world work, how the network adjusts difficulty, and the per-network parameter bundles that distinguish mainnet/testnet/testnet4/signet/regtest. Also: the in-memory block-index tree (`CBlockIndex`) and the active-chain abstraction (`CChain`).

## Source roots

- `src/pow.h` / `pow.cpp` — `CheckProofOfWork`, `GetNextWorkRequired`, `DeriveTarget`, `PermittedDifficultyTransition`.
- `src/arith_uint256.h` / `arith_uint256.cpp` — 256-bit integer arithmetic for target/work math.
- `src/chain.h` / `chain.cpp` — `CBlockIndex` (per-block in-memory record), `CChain` (active-chain vector), `GetBlockProof`.
- `src/chainparams.h` / `chainparams.cpp` — `CChainParams` bundling consensus params + network magic + DNS seeds + checkpoints.
- `src/chainparamsbase.h` / `chainparamsbase.cpp` — base-58/bech32 prefixes, ports, datadir suffix.
- `src/kernel/chainparams.{h,cpp}` — consensus-only subset of chainparams in Core's source tree (just the params, no DNS seeds or messaging). The Lisp impl mirrors this split: a `consensus-params` struct and a separate `chain-network-info` struct.
- `src/chainparamsseeds.h` — hard-coded IP seeds.
- `src/signet.{h,cpp}` — signet-specific PoW challenge handling.
- `src/util/check.h` — `Assume`/`Assert` macros used throughout.

## Consensus-criticality

**Critical.** PoW check, target derivation, difficulty retarget, MTP — all consensus. Chain params on a per-network basis define which set of rules apply.

## `nBits` — compact-encoded target

A 32-bit field in the block header that encodes a 256-bit target. The 256-bit target is the upper bound for a valid `SHA256d(header)`.

### Encoding

```
nBits is a uint32 = exp(8 bits) || mantissa(24 bits)
target = mantissa * 256^(exp - 3)
```

With caveats:
- The sign bit (bit 23 of the mantissa) MUST be 0; sign-set targets are invalid.
- The mantissa MUST NOT be zero unless the whole nBits is 0.
- `target ≤ powLimit` (per-network max target).

Pin: `DeriveTarget` — `src/pow.cpp` (return `std::optional` — invalid `nBits` yields `std::nullopt`).

### Validity check

```
CheckProofOfWork(hash, nBits, params):
  target = DeriveTarget(nBits, params.powLimit)
  if target.has_no_value: return false
  if UintToArith256(hash) > target: return false
  return true
```

Pin: `CheckProofOfWork` — `src/pow.h:30`. The hash here is the `SHA256d` of the 80-byte header.

## Difficulty retargeting

Every **2016 blocks** (one "retarget period"), the network adjusts difficulty so that the average block interval over the *next* period targets `nPowTargetSpacing` (10 minutes on mainnet).

```
expected_timespan = nPowTargetTimespan        // 2 weeks on mainnet
actual_timespan   = pindexLast.nTime - pindexFirst.nTime
                    // pindexFirst is the block 2016 back from pindexLast
                    // (NOTE: off-by-one — see "Off-by-one quirk" below)
actual_timespan   = clamp(actual_timespan,
                          expected_timespan / 4,
                          expected_timespan * 4)
new_target        = old_target * actual_timespan / expected_timespan
new_target        = min(new_target, powLimit)
```

Pin: `CalculateNextWorkRequired` — `src/pow.cpp`.

### Off-by-one quirk

`pindexFirst` is the block 2016 blocks back from `pindexLast`, but the **time difference window is only 2015 blocks**, not 2016. The first block of the new period is included in the calculation that targets it. This is the Satoshi off-by-one and is preserved as consensus.

### BIP94 timewarp limit

Post-BIP94, the first block of a retarget period may not be more than `MAX_TIMEWARP = 600 s` earlier than the last block of the prior period (`consensus.h:39`). This caps the historical "timewarp attack" surface. Mainnet activation status: see `Consensus::Params`.

### Min-difficulty exception (testnet)

`fPowAllowMinDifficultyBlocks`: on testnet, if a block's timestamp exceeds the previous's by > 2 × `nPowTargetSpacing` (20 min), the difficulty can drop to `powLimit` for *that one block*. Re-engages prior difficulty afterward. Useful for keeping testnet usable when miners disappear, complicates chain-following logic.

### Regtest

`fPowNoRetargeting`: regtest never adjusts; difficulty stays at `powLimit`.

### Signet

Replaces the "raw PoW" check entirely. A signet block must additionally contain a valid signature (in a special witness commitment) under the signet challenge. PoW is still checked but the threshold is much lower; the gate is the signature. Pin: `src/signet.cpp`.

## `PermittedDifficultyTransition`

Used during headers-first sync **before** the full chain context is known (sliding window of headers that have been received but not connected). Acts as a sanity filter:

- At a retarget boundary, the new `nBits` must be within factor 4 of the old (clamp bound).
- Off a retarget boundary, `nBits` must equal previous.
- Always-permits on `fPowAllowMinDifficultyBlocks` networks.

Pin: `src/pow.h:48`. Allows peers to spam low-work headers to be efficiently rejected.

## `CBlockIndex` — in-memory block record

A node in the block-index tree. One per known header (whether or not the block body is downloaded).

Fields (`src/chain.h:93+`):

| Field | Meaning |
|-------|---------|
| `phashBlock` | Pointer into the block-index map (the key). |
| `pprev` | Parent. |
| `pskip` | Skip-list parent (every-power-of-two backjumps for fast `GetAncestor`). |
| `nHeight` | 0 = genesis. |
| `nChainWork` | Cumulative work up to and including this block (256-bit integer). |
| `nVersion`, `hashMerkleRoot`, `nTime`, `nBits`, `nNonce` | Header fields. |
| `nStatus` | Bitfield: `BLOCK_VALID_*`, `BLOCK_FAILED_*`, `BLOCK_HAVE_DATA`, `BLOCK_HAVE_UNDO`, etc. |
| `nDataPos`, `nUndoPos`, `nFile` | Location in `blk*.dat` / `rev*.dat`. |
| `nTx`, `nChainTx` | Tx count this block, cumulative tx count for this chain. |
| `nSequenceId` | Order-of-acceptance tie-breaker for equal-work tips. |

Skip-list pointers (`pskip`) make `GetAncestor(height)` O(log n) instead of O(n).

### Chain work formula

`GetBlockProof(block) = 2^256 / (target + 1)` (using exact integer arithmetic). The `+1` is to avoid the corner case `target == 2^256 - 1`. Cumulative `nChainWork` is the sum of proofs from genesis.

Pin: `GetBlockProof` — `src/chain.h:305`; `GetBitsProof` impl — `src/chain.cpp`.

## `CChain` — the active chain

A `std::vector<CBlockIndex*>` indexed by height. Tip = back of vector. Used to ask "is X in my active chain at all, and at what height?" — O(1) by reading `pindex->nHeight` and comparing to `vChain[h]`.

Pin: `class CChain` — `src/chain.h:379`.

There can be multiple `CChain` instances active simultaneously (assumeutxo: background + active). The ChainstateManager owns them; see doc 09.

## MTP (Median Time Past)

`MTP(block) = median(timestamps of block and its 10 ancestors)`.

Used by:
- Locktime checks (BIP113).
- Sequence-lock checks (BIP68/112).
- BIP9 / BIP8 deployment state transitions.
- Block timestamp validity ("nTime > MTP" is the lower bound).

Block timestamp upper bound is the network-adjusted time + 2 hours (the "future timestamp" rule), which is NOT MTP-based.

Pin: `CBlockIndex::GetMedianTimePast` — `src/chain.h`.

## `Consensus::Params` (network parameter bundle)

Already enumerated in doc 04. The PoW-specific fields:

| Field | Mainnet value | Meaning |
|-------|---------------|---------|
| `powLimit` | `00000000ffff….` | Maximum allowed target. |
| `nPowTargetSpacing` | 600 s | Block interval target. |
| `nPowTargetTimespan` | 14 × 24 × 3600 s | Retarget window length. |
| `DifficultyAdjustmentInterval` (computed) | 2016 | `nPowTargetTimespan / nPowTargetSpacing`. |
| `fPowAllowMinDifficultyBlocks` | false (mainnet) | Testnet variant. |
| `fPowNoRetargeting` | false (mainnet) | Regtest variant. |
| `nMinimumChainWork` | (hardcoded; updates per release) | Reject chains below this work. |
| `defaultAssumeValid` | (hardcoded; updates per release) | Skip signature checks in ancestors. |
| `hashGenesisBlock` | `000000000019d6689c…` | Pinned. |

## `CChainParams` (network wiring)

`src/chainparams.h` adds non-consensus per-network info on top of `Consensus::Params`:

| Field | Meaning |
|-------|---------|
| `pchMessageStart` | 4-byte magic bytes for P2P (mainnet: `0xf9 0xbe 0xb4 0xd9`). |
| `defaultPort` | 8333 on mainnet. |
| `vSeeds` | DNS seed hostnames. |
| `vFixedSeeds` | Hard-coded IP fallbacks (`chainparamsseeds.h`). |
| `chainTxData` | Estimated total tx count at a reference height (for IBD progress display). |
| `bech32_hrp` | "bc" on mainnet, "tb" on testnet, "bcrt" on regtest. |
| `base58Prefixes` | P2PKH and P2SH version bytes. |
| `m_assumeutxo_data` | Assumeutxo snapshot metadata (see doc 09). |
| `m_assumed_chain_state_size` / `m_assumed_blocks_size` | Disk-size estimates for `-prune` and similar. |

## `arith_uint256` — 256-bit arithmetic

Bitcoin Core uses two distinct 256-bit types:
- `uint256` (`src/uint256.h`): byte container; no arithmetic. Used for hashes, txids, block hashes.
- `arith_uint256` (`src/arith_uint256.h`): integer arithmetic. Used for targets, work, comparison `hash ≤ target`.

Conversion: `UintToArith256(uint256)` and `ArithToUint256(arith_uint256)`.

The separation is enforced because mixing byte-views and arithmetic-views is a frequent porting bug. A Lisp port should follow the same discipline (don't use a bignum integer to represent a hash that you also compare byte-wise).

## Algorithms (Lisp pseudocode)

### nBits encoding/decoding

```lisp
(defun derive-target (nbits pow-limit)
  "Convert an nBits compact-encoded target to a 256-bit integer.
   Returns NIL if the encoding is invalid (sign bit set, mantissa = 0,
   or target > pow-limit)."
  (let* ((exp (ash nbits -24))                 ; high byte
         (mantissa (logand nbits #x007fffff))
         (sign-bit (logand nbits #x00800000)))
    (cond
      ((not (zerop sign-bit))                  nil)   ; sign bit invalid
      ((and (zerop mantissa) (not (zerop nbits)))
                                                nil)   ; zero mantissa with nonzero nbits
      (t (let ((target (if (<= exp 3)
                           (ash mantissa (* -8 (- 3 exp)))
                           (ash mantissa (* 8 (- exp 3))))))
           (cond
             ((zerop target) nil)
             ((> target (uint256->arith pow-limit)) nil)
             (t target)))))))

(defun encode-target (target)
  "Inverse of DERIVE-TARGET; produces the canonical compact-encoded nBits."
  (when (zerop target) (return-from encode-target 0))
  (let* ((nbytes (ceiling (integer-length target) 8))
         (mantissa (if (<= nbytes 3)
                       (ash target (* 8 (- 3 nbytes)))
                       (ash target (* -8 (- nbytes 3))))))
    ;; If the high bit is set, mantissa is "negative" — bump exp by 1
    ;; and shift mantissa down 8 bits so the sign bit stays clear.
    (when (logtest mantissa #x800000)
      (setf mantissa (ash mantissa -8))
      (incf nbytes))
    (logior (ash nbytes 24) (logand mantissa #x007fffff))))
```

### CheckProofOfWork

```lisp
(defun check-proof-of-work (block-hash nbits params)
  (let ((target (derive-target nbits (consensus-params-pow-limit params))))
    (and target
         (<= (uint256-le->integer block-hash) target))))
```

Note: `uint256-le->integer` interprets the 32-byte hash bytes in *little-endian* order. The block's wire hash and the on-disk hash use the same byte order; only human display reverses.

### Difficulty retarget

```lisp
(defconstant +retarget-window-clamp+ 4)

(defun calculate-next-work-required (last-index first-block-time params)
  "Implements Bitcoin's 2016-block retarget. LAST-INDEX is the parent of
   the block being computed; FIRST-BLOCK-TIME is the nTime of the block
   2016 back from LAST-INDEX (note the Satoshi off-by-one — the actual
   window covers only 2015 inter-block intervals)."
  (let* ((actual (- (cblockindex-time last-index) first-block-time))
         (expected (consensus-params-pow-target-timespan params))
         ;; Clamp ±factor 4.
         (clamped (clamp actual
                         (/ expected +retarget-window-clamp+)
                         (* expected +retarget-window-clamp+)))
         (old-target (derive-target (cblockindex-nbits last-index)
                                    (consensus-params-pow-limit params)))
         (new-target (floor (* old-target clamped) expected))
         (pow-limit (uint256->arith (consensus-params-pow-limit params))))
    (encode-target (min new-target pow-limit))))

(defun get-next-work-required (last-index pblock params)
  "Top-level: chooses between retarget, no-retarget, min-difficulty exception."
  (cond
    ((zerop (mod (1+ (cblockindex-height last-index))
                 (consensus-params-difficulty-adjustment-interval params)))
     (let* ((first-height
              (- (cblockindex-height last-index)
                 (1- (consensus-params-difficulty-adjustment-interval params))))
            (first-index (block-at-height first-height)))
       (calculate-next-work-required last-index
                                     (cblockindex-time first-index)
                                     params)))
    ((consensus-params-pow-no-retargeting params)
     (cblockindex-nbits last-index))            ; regtest
    ((and (consensus-params-pow-allow-min-difficulty-blocks params)
          (> (cblockheader-time pblock)
             (+ (cblockindex-time last-index)
                (* 2 (consensus-params-pow-target-spacing params)))))
     ;; Testnet min-difficulty exception.
     (encode-target
       (uint256->arith (consensus-params-pow-limit params))))
    (t (cblockindex-nbits last-index))))
```

### BIP94 timewarp check

```lisp
(defun check-bip94-timewarp (header parent-period-last params)
  "First block of a retarget period must have nTime ≥ parent-period-last.nTime
   - MAX_TIMEWARP. Applied only on retarget boundaries."
  (let ((diff (- (cblockindex-time parent-period-last)
                 (cblockheader-time header))))
    (<= diff +max-timewarp+)))                  ; 600 s
```

### MTP (Median Time Past)

```lisp
(defun median-time-past (index)
  "Median of the last 11 block timestamps including INDEX itself.
   Returns 0 for nil INDEX."
  (when (null index) (return-from median-time-past 0))
  (let ((times '())
        (walk index)
        (n 0))
    (loop while (and walk (< n 11)) do
      (push (cblockindex-time walk) times)
      (incf n)
      (setf walk (cblockindex-prev walk)))
    (median (sort times #'<))))
```

### Skip-list pointer for `GetAncestor`

```lisp
(defun get-skip-height (height)
  "Compute the height to set as 'pskip' for the node at HEIGHT.
   The skip backjumps by a power-of-two distance to make GetAncestor O(log H)."
  (cond
    ((zerop height) 0)
    ((evenp height) (logand (1- height) height))  ; clear lowest set bit
    (t              (logand (1- (- height 1)) (- height 1)))))

(defun get-ancestor (index target-height)
  "Walk parent / skip pointers to reach TARGET-HEIGHT in O(log)."
  (when (or (null index)
            (> target-height (cblockindex-height index))
            (< target-height 0))
    (return-from get-ancestor nil))
  (loop while (> (cblockindex-height index) target-height) do
    (let* ((skip   (cblockindex-skip index))
           (skip-h (and skip (cblockindex-height skip)))
           (height-step (cblockindex-height-skip-step
                          (cblockindex-height index)
                          target-height)))
      (if (and skip (>= skip-h target-height)
               (or (> skip-h (1- height-step))
                   (= height-step target-height)))
          (setf index skip)
          (setf index (cblockindex-prev index)))))
  index)
```

### Chain work (`get-block-proof`)

```lisp
(defun get-block-proof (nbits pow-limit)
  "Cumulative 'work' for a block. Higher target = lower work, so we use
   2^256 / (target + 1). +1 avoids the 'target = 2^256-1' boundary."
  (let ((target (derive-target nbits pow-limit)))
    (if (null target) 0
        (floor (expt 2 256) (1+ target)))))
```

`nChainWork` for a `CBlockIndex` is the sum of `get-block-proof` for itself and all ancestors. Stored as an `arith-uint256` (a bignum in CL) — can exceed 2^96 on mainnet.

## Edge cases (explicit enumeration)

1. **`nBits` with sign bit set**: invalid. `derive-target` returns nil.
2. **`nBits` with zero mantissa but nonzero exponent**: invalid.
3. **`nBits` decoding to a target above `pow_limit`**: invalid even if the encoding is well-formed.
4. **Off-by-one retarget window**: the 2016 blocks of a retarget period span only 2015 inter-block intervals (Satoshi's mistake, preserved). The `first-block-time` is taken from the block 2015 back, not 2016 back. **Verify with the historical mainnet retargets** — first three retargets (post-genesis) are easy to recompute from public data.
5. **Difficulty clamp ±4**: actual_timespan is clamped to [expected/4, expected*4] *before* the multiplication. A naïve impl that clamps the resulting target also passes most tests but produces different numbers on extreme inputs.
6. **Testnet min-difficulty rule**: triggers on `block.nTime > parent.nTime + 2*target_spacing`. *During* a retarget, the difficulty resets to `pow_limit` for the next block then re-engages prior difficulty. Tricky on testnet replays.
7. **Regtest no-retarget**: difficulty always equals `pow_limit`. `get-next-work-required` just returns the parent's nBits.
8. **Block timestamp upper bound**: `nTime ≤ network_adjusted_time + 2h`. This is *not* MTP. Critical: don't substitute MTP here.
9. **Block timestamp lower bound**: `nTime > MTP(parent)`. Strict, not ≥.
10. **BIP94 only fires on retarget boundary**: don't apply to mid-period blocks (no-op).
11. **MTP for a chain shorter than 11 blocks**: median of available; at genesis returns 0 (some impls return -inf or signal — Core returns 0; we follow).
12. **Block hash byte order**: the 32-byte SHA256d output is compared as a little-endian integer to the target. The "leading zeros" you see in mainnet block hashes (`000000...`) are at the *end* of the byte vector in memory.
13. **`nChainWork` on a chain with a 0-work block**: impossible (block can't pass PoW with target ≥ 2^256 - 1 → work 0). But pre-validation code paths may compute `get-block-proof` on a header that hasn't been validated; handle gracefully.
14. **Genesis block's `nChainWork`**: equal to `get-block-proof(genesis.nbits)`. Some impls start the cumulative sum at 0 + genesis-work; some start at genesis-work directly. Either convention is fine as long as comparisons are consistent.
15. **`PermittedDifficultyTransition` is advisory, not consensus-equivalent**: a header that passes the permitted-transition check may still be rejected by full validation; one that fails is definitely invalid.
16. **Signet replaces PoW with a signed challenge**: `CheckProofOfWork` must dispatch on `params.signet_challenge` and verify a signature against the witness commitment in addition to (or instead of) the work check.

## Test corpus

| Source | What |
|--------|------|
| Mainnet retargets at heights 2016, 4032, 6048, … | Recompute `calculate-next-work-required` and assert match. The off-by-one is easiest to catch here. |
| Genesis block hash | SHA256d of the 80-byte genesis header must equal `000000000019d6689c085ae165831e934ff763ae46a2a6c172b3f1b60a8ce26f`. |
| BIP94 unit test (Core's `pow_tests.cpp`) | Reuse the input scenarios. |
| Block 1 timestamp | nTime > MTP(genesis); easy. |
| Testnet min-difficulty edges | Heights where the 20-min timeout fires. |
| Property test | `derive-target` then `encode-target` round-trips for all valid nBits values, and rejects all sign-bit-set values. |
| RPC diff | `getdifficulty`, `getblockchaininfo.bits`, `getblockheader.bits` across Lisp and Core for any block. |

## Invariants & assumptions

1. **`SHA256d(header_bytes)` is little-endian** in memory; the "≤ target" comparison interprets it as a 256-bit unsigned integer in **little-endian** byte order (or equivalently, as a big-endian integer when reversed for display).
2. **`nBits` with sign bit set or zero mantissa is invalid** — `DeriveTarget` returns `nullopt`.
3. **Target ≤ `powLimit`** at every block. Mining cannot create blocks with `nBits` below the network limit.
4. **`nChainWork` is monotonically non-decreasing** along any chain from a parent.
5. **`nMinimumChainWork`** is the floor below which a chain is not even considered a candidate to follow. Defends against eclipse-attack-induced low-work splits.
6. **Block timestamp**: `nTime > MTP(pprev)` (strict) **AND** `nTime ≤ network_adjusted_time + 7200 s`.

## Historical quirks

- **The Satoshi off-by-one in retarget** (2015-block window for the 2016-block period).
- **Block 91 880 special-case**: a difficulty transition there is grandfathered.
- **`fPowAllowMinDifficultyBlocks`** on testnet has caused chain "stalls and crashes" patterns that are part of why testnet4 exists.
- **The `nVersion` field is signed (`int32_t`) in the header**, but version-bits semantics treat it as unsigned. Negative versions are theoretically valid headers (PoW only cares about the 80 bytes); in practice never occur.
- **CVE-2018-17144 (inflation bug)**: a `db_dropped` flag in `assumevalid` logic could be combined with duplicate-input checks. Fixed; preserved as test-case in fuzz suite.

## BIP references

| Subject | BIP |
|---------|-----|
| Timewarp cap | BIP94 |
| BIP9/BIP8 deployments | (signal via header nVersion) |
| Signet challenge | BIP325 |

## Lisp considerations

- **`uint256` and `arith-uint256` are separate types** in the port. Equality on `uint256` is byte-wise; comparison/arithmetic on `arith-uint256` is via bignum after `(uint256->arith ...)`.
- **`nBits` decoding.** A small pure function `(derive-target nbits pow-limit)` returning either an `arith-uint256` or `nil` for invalid input. Easy to unit-test.
- **Block index storage.** A hash table `(equal hash → CBlockIndex)` plus a parent pointer; rebuild skip pointers on load. The "skip" is `(- height (logand height (- height 1)))` — power-of-two backstep.
- **Active chain.** A `(simple-array CBlockIndex (*))` indexed by height. `vector-push-extend` on extension; truncate on reorg.
- **MTP as a method on CBlockIndex.** Walk the 11 ancestors, sort their timestamps, return the median. Cache if benchmarks show it matters (it does — many callers).
- **Time source.** Bitcoin Core uses `NodeClock::now()`, which on mainnet is system time but is monkey-patchable for tests. The Lisp port should have a single `(node-time)` accessor everyone uses.
- **Chain work as `arith-uint256`.** Don't try to fit it in a fixnum — it can exceed 2^96 on mainnet.

## Open questions

- Should `pskip` be eagerly precomputed at index-load time or lazily on `GetAncestor`? Bitcoin Core precomputes. Probably mirror.
- For signet support — do we need it in milestone 1? Probably yes for testing without burning mainnet bandwidth, but it's a moderate extra surface (additional script verify with a fixed challenge).
- `nMinimumChainWork` updates with each Bitcoin Core release. The Lisp port needs a process for updating it — embed the latest known value but treat upgrades as a deliberate action.
- `arith_uint256` is operator-heavy in C++; can we replace it with native CL bignums in arithmetic contexts (since we only convert to byte form for hash comparisons)? Possibly yes; verify with benchmarks.
