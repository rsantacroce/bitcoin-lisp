# 03 — Script & witness

> Status: skeleton.

## Purpose

Bitcoin's script system: the stack-based language that authorizes spending of UTXOs. Covers:

1. The script byte language and opcode set.
2. The interpreter (`EvalScript`, `VerifyScript`).
3. The four script versions (`SigVersion::{BASE, WITNESS_V0, TAPROOT, TAPSCRIPT}`) and the rules that differ between them.
4. Signature hashing: legacy, BIP143 (SegWit v0), BIP341 (Taproot).
5. Per-version policy + consensus flags (`SCRIPT_VERIFY_*`).
6. The relationship between script execution and the rest of consensus (when scripts are run, what context they get).

Script is the single most intricate consensus surface. Any soft fork that touches script (CSV, CLTV, SegWit, Taproot) lives partly here.

## Source roots

- `src/script/script.h` / `script.cpp` — `CScript`, opcode enum, `CScriptNum`, script-size constants.
- `src/script/interpreter.h` / `interpreter.cpp` — `EvalScript`, `VerifyScript`, `SignatureHash`, `SignatureHashSchnorr`, `BaseSignatureChecker`, `PrecomputedTransactionData`, `ScriptExecutionData`, `SigHashCache`.
- `src/script/verify_flags.h` — typed bitset for `SCRIPT_VERIFY_*`.
- `src/script/script_error.h/cpp` — error enum.
- `src/script/sigcache.h/cpp` — successful-signature cache for the validation hot path.
- `src/script/sign.h/cpp` — signing (out of scope for a verifying-only port, but useful for tests).
- `src/script/solver.h/cpp` — pattern detection (P2PKH, P2SH, P2WPKH, P2WSH, P2TR, …).
- `src/script/descriptor.h/cpp`, `miniscript.h/cpp` — script descriptors and miniscript; mostly wallet-side, can be deferred.
- `src/script/signingprovider.h/cpp` — key/script availability abstraction; wallet-side.

## Consensus-criticality

**Critical — semantic.** Every opcode must behave identically across implementations. Subtle differences (e.g. how `OP_CHECKMULTISIG` consumes its dummy element) have historically caused near-forks. Bug-for-bug compatibility is sometimes required.

## The four script versions

```
SigVersion::BASE        legacy + P2SH (BIP16) wrapped redeem scripts
SigVersion::WITNESS_V0  P2WPKH and P2WSH (BIP141/143)
SigVersion::TAPROOT     witness v1 key-path spend (BIP341)
SigVersion::TAPSCRIPT   witness v1 script-path spend, leaf version 0xc0 (BIP342)
```

Pin: `enum class SigVersion` — `src/script/interpreter.h:200`.

| Behavior | BASE | WITNESS_V0 | TAPROOT | TAPSCRIPT |
|----------|------|------------|---------|-----------|
| Script bytecode executed | yes | yes | **no** (key-path: single Schnorr verify) | yes |
| Sighash algorithm | legacy (per-input scan) | BIP143 (cached midstates) | BIP341 (single hash, all inputs/outputs committed) | BIP341 |
| Signatures | ECDSA, strict DER+low-S | ECDSA, strict DER+low-S | Schnorr (BIP340) | Schnorr (BIP340) |
| Stack item size limit | 520 bytes | 520 bytes | n/a | 520 bytes |
| `OP_CHECKMULTISIG[VERIFY]` | yes | yes | n/a | **disallowed** (use `OP_CHECKSIGADD`) |
| Minimal `OP_IF` operand | optional (policy via flag) | optional (policy via flag) | n/a | **consensus** |
| `OP_CODESEPARATOR` effect | splits `scriptCode` | splits `scriptCode` | n/a | records position only |
| Resource budget | sigops counted | sigops counted | n/a | validation-weight budget |
| Unknown pubkey types | error | error | n/a | **upgradable** (verify succeeds) |
| Unknown `OP_SUCCESSx` | n/a | n/a | n/a | **upgradable** (script succeeds, no execution) |

The single most important porting hazard is making sure version-specific behavior lives in well-named branches, not implicit fallthroughs.

## Script structure

A `CScript` is a `std::vector<unsigned char>` whose bytes form opcodes and push-data instructions. There is no separate AST. Iteration uses `GetOp` to walk one instruction at a time.

### Push-data instructions

| Bytes | Encoding |
|-------|----------|
| `0x01..0x4b` | Push that many bytes (the opcode byte *is* the length). |
| `OP_PUSHDATA1` (`0x4c`) | Next byte is length (max 255). |
| `OP_PUSHDATA2` (`0x4d`) | Next 2 bytes LE are length (max 65535). |
| `OP_PUSHDATA4` (`0x4e`) | Next 4 bytes LE are length. |
| `OP_0` (`0x00`) | Pushes an empty byte string (treated as numeric 0). |
| `OP_1NEGATE` (`0x4f`) | Pushes the value −1. |
| `OP_1`..`OP_16` (`0x51..0x60`) | Pushes the values 1..16 directly. |

`MINIMALDATA` rule: pushes must use the shortest available form. Non-minimal pushes are non-standard (policy), and consensus in Taproot (`OP_PUSHDATA1` to push 1 byte where a direct byte push would do, etc.).

### Numbers — `CScriptNum`

Stack items are byte strings. Arithmetic ops interpret them as signed magnitudes using a specific endianness/representation (see `CScriptNum`, `src/script/script.h:226`).

- Little-endian magnitude.
- The high bit of the **last** byte is the sign bit.
- Inputs must be ≤ 4 bytes (consensus). Outputs may produce up to 5 bytes (intermediate); they must shrink to ≤ 4 bytes to be re-used as input.
- The empty byte string is the integer 0.

### Constants

| Name | Value | Pin |
|------|-------|-----|
| `MAX_SCRIPT_ELEMENT_SIZE` | 520 | `src/script/script.h:28` |
| `MAX_OPS_PER_SCRIPT` | 201 | `src/script/script.h:31` |
| `MAX_PUBKEYS_PER_MULTISIG` | 20 | `src/script/script.h:34` |
| `MAX_SCRIPT_SIZE` | 10000 | `src/script/script.h:40` |
| `MAX_STACK_SIZE` | 1000 | `src/script/script.h:43` |
| `MAX_OPS_PER_SCRIPT` does NOT count push opcodes | | `EvalScript` accounting |

Tapscript uses a different limit model: a per-input "validation weight" budget instead of sigops.

## Opcode catalog (summary)

Subgroups (see `src/script/script.h:76+` for full list):

| Range | Group |
|-------|-------|
| `0x00..0x60` | Push-data and small integers (`OP_0`, `OP_PUSHDATA*`, `OP_1NEGATE`, `OP_1..OP_16`) |
| `OP_NOP` (`0x61`) and `OP_NOP1..OP_NOP10` (`0xb0..0xb9`) | No-ops; reserved for future soft forks |
| `OP_IF/NOTIF/ELSE/ENDIF/VERIFY/RETURN` | Control flow |
| `OP_TOALTSTACK..OP_TUCK` (`0x6b..0x7d`) | Stack manipulation |
| `OP_SIZE` | String/length |
| `OP_EQUAL/OP_EQUALVERIFY` | Equality |
| `OP_1ADD..OP_WITHIN` (`0x8b..0xa5`) | Arithmetic (many are **disabled**: `OP_2MUL`, `OP_2DIV`, `OP_MUL`, `OP_DIV`, `OP_MOD`, `OP_LSHIFT`, `OP_RSHIFT`, `OP_AND`, `OP_OR`, `OP_XOR`, `OP_INVERT`) |
| `OP_RIPEMD160..OP_HASH256` | Hashes |
| `OP_CODESEPARATOR` | Marks where sighash `scriptCode` resumes |
| `OP_CHECKSIG`, `OP_CHECKSIGVERIFY`, `OP_CHECKMULTISIG`, `OP_CHECKMULTISIGVERIFY` | ECDSA signature verify (legacy, SegWit v0) |
| `OP_CHECKLOCKTIMEVERIFY` (`OP_NOP2`, BIP65) | Absolute timelock |
| `OP_CHECKSEQUENCEVERIFY` (`OP_NOP3`, BIP112) | Relative timelock |
| `OP_CHECKSIGADD` (only Tapscript, BIP342) | Multisig replacement, one-pubkey-at-a-time |
| `OP_SUCCESS80..OP_SUCCESSx` (Tapscript only) | Unknown opcodes that make the script succeed unconditionally (soft-fork extension surface) |

**Disabled opcodes** (`OP_CAT`, `OP_SUBSTR`, `OP_LEFT`, `OP_RIGHT`, `OP_INVERT`, `OP_AND`, `OP_OR`, `OP_XOR`, `OP_2MUL`, `OP_2DIV`, `OP_MUL`, `OP_DIV`, `OP_MOD`, `OP_LSHIFT`, `OP_RSHIFT`) — encountering one **anywhere in the script, even in an unexecuted branch**, fails the script (in BASE/WITNESS_V0). Tapscript treats unknown opcodes (including most of these by re-purposing) as `OP_SUCCESSx`.

## The interpreter

### `VerifyScript`

Top-level entry point for verifying that a `scriptSig`/`witness` satisfies a `scriptPubKey`.

```
VerifyScript(scriptSig, scriptPubKey, witness, flags, checker, &error)
  if (flags & SCRIPT_VERIFY_SIGPUSHONLY) and !IsPushOnly(scriptSig): fail
  stack <- []
  EvalScript(stack, scriptSig, flags, checker, SigVersion::BASE)
  if (P2SH-pattern in scriptPubKey) and (flags & SCRIPT_VERIFY_P2SH):
      ... redeem-script logic ...
  EvalScript(stack, scriptPubKey, flags, checker, SigVersion::BASE)
  if top of stack is false: fail
  if (flags & SCRIPT_VERIFY_WITNESS):
      ... handle native witness program (P2WPKH/P2WSH or P2TR) ...
  if (flags & SCRIPT_VERIFY_CLEANSTACK) and stack size > 1: fail
  ok
```

Pin: declaration — `src/script/interpreter.h:378`; implementation — `src/script/interpreter.cpp` (search `VerifyScript`).

### `EvalScript`

The main per-version interpreter loop. Maintains an execution stack and an "exec" branching stack for `OP_IF`/`OP_ELSE` nesting. Each opcode dispatch is in a giant `switch` (`src/script/interpreter.cpp` around line 600+).

Critical bookkeeping the interpreter maintains across the loop:

- `opcount` — counts non-push opcodes; reject when > `MAX_OPS_PER_SCRIPT` (BASE/WITNESS_V0 only).
- `pbegincodehash` — pointer into the script where the current `scriptCode` for `OP_CHECKSIG` begins; advanced by `OP_CODESEPARATOR`.
- `vfExec` — branch enable stack (one bool per nested IF).
- `ScriptExecutionData` (`src/script/interpreter.h:208`) — Tapscript bookkeeping: tapleaf hash, codeseparator position, annex presence, validation weight remaining, output hash.

Pin: `EvalScript` declaration — `src/script/interpreter.h:376`.

### `SCRIPT_VERIFY_*` flags

All defined in `src/script/interpreter.h:49+`. Each one corresponds to a soft fork's activation; before activation, the flag was off and the behavior was permissive. Listed in roughly historical order:

| Flag | Soft fork | Pin |
|------|-----------|-----|
| `SCRIPT_VERIFY_P2SH` | BIP16 (2012) | `:51` |
| `SCRIPT_VERIFY_STRICTENC` | BIP62-era | `:56` |
| `SCRIPT_VERIFY_DERSIG` | BIP66 | `:59` |
| `SCRIPT_VERIFY_LOW_S` | BIP146 | `:63` |
| `SCRIPT_VERIFY_NULLDUMMY` | BIP147 | `:66` |
| `SCRIPT_VERIFY_SIGPUSHONLY` | BIP62-era | `:69` |
| `SCRIPT_VERIFY_MINIMALDATA` | BIP62-era | `:75` |
| `SCRIPT_VERIFY_DISCOURAGE_UPGRADABLE_NOPS` | policy | `:87` |
| `SCRIPT_VERIFY_CLEANSTACK` | BIP62-era | `:96` |
| `SCRIPT_VERIFY_CHECKLOCKTIMEVERIFY` | BIP65 | `:101` |
| `SCRIPT_VERIFY_CHECKSEQUENCEVERIFY` | BIP112 | `:106` |
| `SCRIPT_VERIFY_WITNESS` | BIP141 SegWit | `:110` |
| `SCRIPT_VERIFY_DISCOURAGE_UPGRADABLE_WITNESS_PROGRAM` | policy | `:114` |
| `SCRIPT_VERIFY_MINIMALIF` | BIP141 | `:120` |
| `SCRIPT_VERIFY_NULLFAIL` | BIP146 | `:124` |
| `SCRIPT_VERIFY_WITNESS_PUBKEYTYPE` | policy | `:128` |
| `SCRIPT_VERIFY_CONST_SCRIPTCODE` | policy | `:132` |
| `SCRIPT_VERIFY_TAPROOT` | BIP341 | `:136` |
| `SCRIPT_VERIFY_DISCOURAGE_UPGRADABLE_TAPROOT_VERSION` | policy | `:140` |
| `SCRIPT_VERIFY_DISCOURAGE_OP_SUCCESS` | policy | `:143` |
| `SCRIPT_VERIFY_DISCOURAGE_UPGRADABLE_PUBKEYTYPE` | policy | `:146` |

Note "DISCOURAGE_*" flags are **policy only** — they reject non-standard patterns in the mempool but consensus still accepts them. A reimplementation MUST distinguish consensus flags from policy flags for every flag, or it will reject blocks the network considers valid (or accept what other nodes reject in the mempool).

## Signature hashing

The signed message in Bitcoin is not the raw transaction; it's a derived hash that excludes the signature bytes themselves (otherwise the signature would commit to itself). There are **three different sighash algorithms**.

### Legacy (`SigVersion::BASE` / P2SH)

`SignatureHash(scriptCode, txTo, nIn, nHashType, …)` — `src/script/interpreter.h:272`.

For each signature in the script:
1. Build a "txTmp" that is a modified copy of the spending transaction.
2. Replace all input `scriptSig`s with empty scripts, then put `scriptCode` into the input being signed.
3. Apply sighash flags (ALL/NONE/SINGLE, optional ANYONECANPAY) to selectively zero/clear fields.
4. Append `nHashType` as a uint32 (little-endian).
5. `SHA256d` of the serialization.

**O(N²) hashing cost** in pathological cases — this is the bug BIP143 fixes. Pin: implementation around `src/script/interpreter.cpp:1260+`.

Sighash bytes (`src/script/interpreter.h:29+`):
- `SIGHASH_ALL = 1`
- `SIGHASH_NONE = 2`
- `SIGHASH_SINGLE = 3`
- `SIGHASH_ANYONECANPAY = 0x80` (combinable with above)

### `SIGHASH_SINGLE` bug

If `nIn >= |vout|`, the legacy sighash for `SIGHASH_SINGLE` returns `uint256(1)` instead of erroring. This is a Satoshi-era bug preserved for consensus. Verifying code therefore must never reject the sighash result `uint256(1)` as malformed; signing tools must avoid generating such signatures.

### BIP143 (SegWit v0)

`SignatureHash` with `SigVersion::WITNESS_V0`. Replaces the legacy algorithm with one that computes per-tx midstates (hashPrevouts, hashSequence, hashOutputs) once and reuses them across inputs. O(N) total cost instead of O(N²).

The signed serialization is:
```
nVersion (uint32)
hashPrevouts (uint256)        // SHA256d of all input outpoints, or 0 if ANYONECANPAY
hashSequence (uint256)        // SHA256d of all input nSequences, or 0 if ANYONECANPAY|NONE|SINGLE
outpoint of input being signed (32+4)
scriptCode (length-prefixed)
amount of input being signed (int64)
nSequence of input being signed (uint32)
hashOutputs (uint256)         // depends on sighash type
nLockTime (uint32)
nHashType (uint32)
```

Then `SHA256d` of that.

Pin: implementation around `src/script/interpreter.cpp:1480+` (look for `nVersion = 0` in the BIP143 branch).

### BIP341 (Taproot)

`SignatureHashSchnorr` — `src/script/interpreter.h:310`. Implementation around `src/script/interpreter.cpp:1510`.

A tagged hash with the tag `"TapSighash"`. Single-pass SHA-256 (not double). Commits to:
- A version byte (0).
- `nHashType` (1 byte).
- All inputs' outpoints, amounts, scriptPubKeys, sequences (subject to ANYONECANPAY).
- All outputs (subject to SIGHASH_SINGLE).
- The "spent output" being signed.
- Whether an annex is present, plus its hash.
- For TAPSCRIPT: tapleaf hash, key version byte, codeseparator position.

This commits to **far more context** than legacy — notably the amounts of *all* inputs, which prevents the "no commitment to amount" attack class.

Note the asymmetric default: when the sighash byte is *absent* on a Schnorr signature, it implies `SIGHASH_DEFAULT (=0)`, which is equivalent to `SIGHASH_ALL`. This saves 1 byte per signature in the common case.

Pin: tag literals like `HASHER_TAPSIGHASH` — `src/script/interpreter.h:248`.

## P2SH (BIP16) and P2WSH (BIP141) wrapping

- **P2SH** (`HASH160(redeemScript) == hash` form in scriptPubKey): the *last* item on the stack after `scriptSig` evaluation is treated as the redeemScript, deserialized into a new `CScript`, and evaluated. The wrapped script does *not* re-run scriptSig.
- **P2WSH**: the *witness's last element* is the script; previous elements are its inputs. `SHA256` of the script must equal the 32-byte witness program.
- **P2WPKH**: a 20-byte witness program; the witness is `[sig, pubkey]`; effective scriptPubKey is `OP_DUP OP_HASH160 <pubkey-hash> OP_EQUALVERIFY OP_CHECKSIG`.
- **P2TR key-path**: 32-byte witness program (an x-only pubkey, optionally tweaked); witness has 1 element (a Schnorr signature). No script bytecode runs. Verify Schnorr against the tweaked output key.
- **P2TR script-path**: witness has ≥ 2 elements; the last is the **control block** (33 + 32·k bytes), the second-to-last is the **leaf script**, preceding elements are its inputs. Verify the Merkle path from the leaf to the output key.

## `OP_CHECKMULTISIG` — historical quirks

- Has the famous "off-by-one bug" where it pops one extra element from the stack (the "dummy" element). BIP147's `SCRIPT_VERIFY_NULLDUMMY` requires the dummy to be the empty byte string. Cannot be removed.
- Disallowed in Tapscript (BIP342); use `OP_CHECKSIGADD` instead, which checks one signature at a time and adds to a counter.
- Pin: disallow check — `src/script/interpreter.cpp:1108`.

## `OP_IF` minimality — version-dependent

In `WITNESS_V0`, the `MINIMALIF` rule (require condition operand to be exactly `0x` or `0x01`) is *policy* under flag `SCRIPT_VERIFY_MINIMALIF`. In `TAPSCRIPT`, it is **consensus** (`src/script/interpreter.cpp:618`). A reimplementation that gets this wrong for tapscript will fork.

## Signature cache (`sigcache`)

`src/script/sigcache.cpp` — a fixed-size cache of `(sighash, signature, pubkey) -> bool` for successful verifications. Hit in the validation hot path: a tx in the mempool, then in a block, only re-verifies signatures that aren't cached. The cache uses SipHash to avoid hash-flooding attacks.

Not consensus-critical (it's a performance cache), but if you implement it wrong you can introduce false-positive hits and accept bad signatures — so test it.

## Resource limits — tapscript validation weight

Tapscript replaces "sigop count" with a per-input **validation weight budget** (`m_validation_weight_left` in `ScriptExecutionData`). Each successful non-empty signature check decrements the budget by a fixed amount; budget < 0 aborts the script with `SCRIPT_ERR_TAPSCRIPT_VALIDATION_WEIGHT` (`src/script/interpreter.cpp:364`).

The budget is sized so that an attacker can't make script verification take more CPU per byte of witness than a legacy script can per byte of scriptSig.

## Invariants & assumptions

1. **`SCRIPT_VERIFY_P2SH` is always on in consensus** since BIP16 activation (2012-04-01). All scripts validated post-activation use it.
2. **`SCRIPT_VERIFY_DERSIG` and `SCRIPT_VERIFY_LOW_S` are always on** post-BIP66 / BIP146.
3. **The witness is part of the transaction commitment via the coinbase witness commitment**, not part of the block-header merkle root directly.
4. **scriptCode in BIP143** is constructed from the *witness script* for P2WSH and a synthesized P2PKH script for P2WPKH — not the raw scriptPubKey.
5. **A signature opcode in Tapscript may succeed but consume budget**; an unbudgeted check is a script failure even if the signature is mathematically valid.
6. **Unknown opcodes in Tapscript (`OP_SUCCESSx`) succeed unconditionally** — they make the entire script succeed without executing remaining ops. This is the soft-fork extensibility mechanism.
7. **The interpreter never throws for legitimate stack-state issues** — it sets a `ScriptError` and returns false. Throws indicate programmer error (e.g. missing transaction context with `MissingDataBehavior::ASSERT_FAIL`).

## Historical quirks (incomplete; deepen later)

- `SIGHASH_SINGLE` returning `uint256(1)` when out of range.
- `OP_CHECKMULTISIG` off-by-one dummy element.
- BIP30 vs BIP34 interaction with coinbase txids (see doc 04/08).
- `OP_CODESEPARATOR` interaction with P2SH inner scripts.
- Pre-strict-DER blocks. Numerous mainnet blocks before BIP66 contain signatures that today's strict parser would reject; verifying historical chain requires the lax DER path in libsecp256k1 (see doc 02).
- "Push-only" rule for scriptSig was introduced in SegWit (`SCRIPT_VERIFY_SIGPUSHONLY` in consensus for witness inputs). Pre-SegWit blocks have scriptSigs with ops.
- Tapscript's repurposing of `OP_CHECKMULTISIG{,VERIFY}` from "do multisig" to "always fail" (in addition to most disabled opcodes becoming `OP_SUCCESSx`).

## BIP references

| Subject | BIP |
|---------|-----|
| P2SH | BIP16 |
| Strict DER signatures | BIP66 |
| `OP_CHECKLOCKTIMEVERIFY` | BIP65 |
| Relative locktimes / `OP_CHECKSEQUENCEVERIFY` | BIP68, BIP112, BIP113 |
| SegWit v0 (P2WPKH, P2WSH) | BIP141 |
| BIP143 sighash | BIP143 |
| Witness commitment in coinbase | BIP141 |
| `OP_NULLDUMMY` for `OP_CHECKMULTISIG` | BIP147 |
| Low-S, `NULLFAIL` | BIP146 |
| Taproot | BIP341 |
| Tapscript | BIP342 |
| Schnorr | BIP340 |

## Lisp considerations

- **Opcode dispatch.** A `(case op …)` form is fine; for speed, build a fixed-size jump table (vector of closures) keyed by opcode byte. Avoid per-call CLOS dispatch.
- **`CScript` representation.** `(simple-array (unsigned-byte 8) (*))` plus a cursor for iteration. Don't materialize an AST.
- **`CScriptNum`.** Define an explicit type with `(simple-array (unsigned-byte 8) (*))` storage + sign bit, with helpers `(make-scriptnum n)`, `(scriptnum->integer x)`. Don't use CL's `integer` directly — the byte form is observable and re-roundtripped.
- **`ScriptExecutionData`.** Implement as a defstruct with all lazy fields; populate on demand.
- **Sighash midstates.** Precompute the tagged-hash midstates for `"TapSighash"`, `"TapLeaf"`, `"TapBranch"`, `"TapTweak"`, `"BIP0340/aux"`, `"BIP0340/nonce"`, `"BIP0340/challenge"` at module load time. Reuse forever.
- **Two-phase verifier.** Many script verifications are deferred to a `CCheckQueue` worker pool. The Lisp port should do the same (a thread pool of script-verifier workers fed from a queue), but only once correctness is locked down.
- **Differential testing.** This subsystem benefits enormously from running Bitcoin Core's `tests/data/script_tests.json` and `tests/data/sighash.json` through the Lisp interpreter and asserting bit-equality. Plan that test harness into the Lisp port from day one.
- **Avoid early dispatch on script "type".** Bitcoin Core uses `Solver` to recognize standard patterns for *policy* purposes, but consensus does not branch on type — it just runs `EvalScript` and the witness-version handlers. Mirror this; do not introduce a P2PKH/P2WPKH/P2TR class hierarchy on the consensus path.

## Open questions

- How to model `BaseSignatureChecker` polymorphism in Lisp — protocol with `check-ecdsa-signature` / `check-schnorr-signature` generic functions, or first-class closures captured in a struct? Generic functions are slow; closures are faster but harder to test.
- Whether to implement miniscript at all. It is a *wallet-side* compositional language over script, used to build complex spending conditions safely. Not consensus. Can be deferred to milestone N.
- Whether to support `descriptors.cpp`. Same answer — wallet/policy, not consensus.
- How to expose error codes (`script_error.h`) in Lisp — a keyword for each `SCRIPT_ERR_*`, mirrored 1:1 in name, is the simplest.
