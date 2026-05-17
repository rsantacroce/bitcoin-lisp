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
- `src/kernel/chainparams.{h,cpp}` — alternate consensus-only chainparams used by libbitcoinkernel (see doc 16).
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
