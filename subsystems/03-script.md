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

## Algorithms (Lisp pseudocode)

### `verify-script` — top-level orchestration

```lisp
(defun verify-script (script-sig script-pubkey witness flags checker)
  "Top-level: return T if the script-sig + witness satisfies script-pubkey.
   Mirrors VerifyScript in src/script/interpreter.cpp."
  (when (and (flag-set-p flags :script-verify-sigpushonly)
             (not (push-only-p script-sig)))
    (return-from verify-script (values nil :sig-pushonly)))
  (let ((stack '()))
    ;; 1) Run scriptSig (BASE).
    (multiple-value-bind (ok err)
        (eval-script stack script-sig flags checker :base)
      (unless ok (return-from verify-script (values nil err))))
    ;; 2) Save a copy of the stack (needed for P2SH redeem-script extraction
    ;;    and to detect Witness-V0 patterns).
    (let ((stack-copy (copy-list stack)))
      ;; 3) Run scriptPubKey (BASE).
      (multiple-value-bind (ok err)
          (eval-script stack script-pubkey flags checker :base)
        (unless ok (return-from verify-script (values nil err))))
      ;; 4) Bare result check.
      (when (or (null stack) (not (cast-to-bool (first stack))))
        (return-from verify-script (values nil :eval-false)))
      ;; 5) Native witness program in scriptPubKey?
      (when (and (flag-set-p flags :script-verify-witness)
                 (witness-program-p script-pubkey))
        ;; scriptSig must be empty for native witness spends.
        (unless (zerop (length (cscript-bytes script-sig)))
          (return-from verify-script (values nil :witness-malleated)))
        (return-from verify-script
          (verify-witness-program (parse-witness-program script-pubkey)
                                  witness flags checker)))
      ;; 6) P2SH wrapping?
      (when (and (flag-set-p flags :script-verify-p2sh)
                 (p2sh-pattern-p script-pubkey))
        ;; Last pushed item on the saved stack is the redeem script.
        (let* ((redeem-bytes (or (first (last stack-copy))
                                 (return-from verify-script
                                   (values nil :p2sh-no-redeem))))
               (redeem-script (make-script redeem-bytes))
               (inner-stack (butlast stack-copy)))
          ;; Run redeem script.
          (multiple-value-bind (ok err)
              (eval-script inner-stack redeem-script flags checker :base)
            (unless ok (return-from verify-script (values nil err))))
          (when (or (null inner-stack) (not (cast-to-bool (first inner-stack))))
            (return-from verify-script (values nil :eval-false)))
          ;; P2SH-wrapped witness program?
          (when (and (flag-set-p flags :script-verify-witness)
                     (witness-program-p redeem-script))
            ;; scriptSig must be a single push (the redeem-script).
            (unless (singleton-push-p script-sig)
              (return-from verify-script (values nil :witness-malleated-p2sh)))
            (return-from verify-script
              (verify-witness-program (parse-witness-program redeem-script)
                                      witness flags checker)))))
      ;; 7) CLEANSTACK.
      (when (and (flag-set-p flags :script-verify-cleanstack)
                 (> (length stack) 1))
        (return-from verify-script (values nil :cleanstack)))
      (values t nil))))
```

### `verify-witness-program`

```lisp
(defun verify-witness-program (program witness flags checker)
  "Dispatch on the witness version + program length.
   PROGRAM is (witness-version, witness-program-bytes)."
  (destructuring-bind (version bytes) program
    (case version
      (0 (cond
           ((= (length bytes) +witness-v0-keyhash-size+)             ; 20 bytes
            (verify-p2wpkh bytes witness flags checker))
           ((= (length bytes) +witness-v0-scripthash-size+)          ; 32 bytes
            (verify-p2wsh bytes witness flags checker))
           (t (values nil :witness-program-wrong-length))))
      (1 (cond
           ((not (flag-set-p flags :script-verify-taproot))
            ;; Unknown version: succeed (forward compatibility) unless
            ;; the discourage policy flag rejects it.
            (if (flag-set-p flags :script-verify-discourage-upgradable-witness)
                (values nil :discourage-upgradable-witness)
                (values t nil)))
           ((/= (length bytes) +witness-v1-taproot-size+)
            (values nil :witness-program-wrong-length))
           ((= (length (witness-stack witness)) 0)
            (values nil :witness-program-witness-empty))
           ((and (= (length (witness-stack witness)) 1)
                 (not (has-annex-p witness)))
            ;; Key-path spend.
            (verify-taproot-key-path bytes (witness-stack witness) checker))
           (t
            ;; Script-path spend.
            (verify-taproot-script-path bytes witness flags checker))))
      (t
       ;; Unknown witness version: succeed for forward compat.
       (if (flag-set-p flags :script-verify-discourage-upgradable-witness)
           (values nil :discourage-upgradable-witness)
           (values t nil))))))
```

### `eval-script` main loop (sketch)

```lisp
(defun eval-script (stack script flags checker sigversion
                    &optional (execdata (make-script-execution-data)))
  "Execute SCRIPT against STACK. Mutates STACK in place. Returns
   (VALUES OK ERR)."
  (let* ((bytes  (cscript-bytes script))
         (len    (length bytes))
         (pc     0)
         (op-count 0)
         (vfexec  '())                   ; conditional execution stack
         (alt    '())
         (pbegincodehash 0))             ; start of current scriptCode
    (block dispatch
      (loop while (< pc len) do
        ;; Read next opcode + optional immediate push.
        (multiple-value-bind (opcode push-data new-pc)
            (read-opcode bytes pc)
          (setf pc new-pc)
          ;; Stack size cap.
          (when (> (+ (length stack) (length alt)) +max-stack-size+)
            (return-from eval-script (values nil :stack-size)))
          ;; In legacy/SegWit-v0: count non-push opcodes; cap is 201.
          (when (and (member sigversion '(:base :witness-v0))
                     (> opcode op-16))
            (incf op-count)
            (when (> op-count +max-ops-per-script+)
              (return-from eval-script (values nil :op-count))))
          ;; Execution-mask check: skip body of non-taken IF branches,
          ;; but still parse opcodes for structural validation.
          (let ((exec? (every #'identity vfexec)))
            (when (or exec? (control-op-p opcode))
              ;; Disabled opcodes fail even in unexecuted branches (legacy/v0).
              (when (disabled-op-p opcode sigversion)
                (return-from eval-script (values nil :disabled-opcode)))
              ;; Dispatch.
              (multiple-value-bind (ok err)
                  (dispatch-opcode opcode push-data stack alt vfexec
                                   flags checker sigversion execdata
                                   pbegincodehash)
                (unless ok
                  (return-from eval-script (values nil err)))
                (when (eq opcode 'op-codeseparator)
                  (setf pbegincodehash pc)
                  (when (eq sigversion :tapscript)
                    (setf (sed-codeseparator-pos execdata) pc)))))))))
    ;; End-of-script checks.
    (unless (null vfexec)
      (return-from eval-script (values nil :unbalanced-conditional)))
    (values t nil)))
```

`dispatch-opcode` is a giant case statement keyed by `opcode`. For maintainability, group by category (push, control, stack, bitwise, arithmetic, crypto, locktime, witness/tapscript-specific).

### Legacy sighash (`SigVersion::BASE`)

```lisp
(defun signature-hash-legacy (script-code tx in-idx hash-type)
  "Compute the pre-image hash for an ECDSA signature in legacy/P2SH.
   Returns the 32-byte SHA256d of the constructed pre-image."
  ;; Handle the SIGHASH_SINGLE-out-of-range quirk.
  (when (and (= (logand hash-type +sighash-output-mask+) +sighash-single+)
             (>= in-idx (length (tx-outputs tx))))
    (return-from signature-hash-legacy
      (let ((bytes (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
        (setf (aref bytes 0) 1)
        bytes)))                                ; uint256(1) sentinel
  (with-hash-writer (hw)
    ;; Build a modified tx-tmp:
    ;;  - every input's scriptSig is cleared
    ;;  - the input being signed gets script-code (with OP_CODESEPARATORs stripped)
    ;;  - SIGHASH_NONE / SIGHASH_SINGLE / ANYONECANPAY mutate further
    (let ((scrubbed-tx (sighash-scrub-tx tx in-idx script-code hash-type)))
      (write-bytes hw (serialize-tx-no-witness scrubbed-tx))
      (write-le-uint32 hw hash-type))))         ; full uint32, NOT just byte
```

### BIP143 sighash (`SigVersion::WITNESS_V0`)

```lisp
(defstruct precomputed-tx-data
  hash-prevouts        ; SHA256d of all input outpoints
  hash-sequence        ; SHA256d of all input nSequences
  hash-outputs)        ; SHA256d of all outputs

(defun precompute-tx-data (tx)
  (let ((pp (with-hash-writer (hw)
              (dolist (in (tx-inputs tx))
                (serialize-outpoint (txin-prevout in) hw))))
        (ps (with-hash-writer (hw)
              (dolist (in (tx-inputs tx))
                (write-le-uint32 (txin-sequence in) hw))))
        (po (with-hash-writer (hw)
              (dolist (out (tx-outputs tx))
                (write-le-int64 (txout-value out) hw)
                (write-var-bytes (txout-script-pubkey out) hw)))))
    (make-precomputed-tx-data :hash-prevouts pp
                              :hash-sequence ps
                              :hash-outputs  po)))

(defun signature-hash-bip143 (script-code tx in-idx amount hash-type cache)
  (with-hash-writer (hw)
    (write-le-uint32 hw (tx-version tx))
    ;; hashPrevouts
    (write-bytes hw
      (if (anyone-can-pay-p hash-type)
          (zero-uint256)
          (precomputed-tx-data-hash-prevouts cache)))
    ;; hashSequence
    (write-bytes hw
      (if (or (anyone-can-pay-p hash-type)
              (member (logand hash-type +sighash-output-mask+)
                      (list +sighash-none+ +sighash-single+)))
          (zero-uint256)
          (precomputed-tx-data-hash-sequence cache)))
    ;; The input being signed
    (let ((in (elt (tx-inputs tx) in-idx)))
      (serialize-outpoint (txin-prevout in) hw)
      (write-var-bytes script-code hw)
      (write-le-int64 amount hw)
      (write-le-uint32 (txin-sequence in) hw))
    ;; hashOutputs
    (write-bytes hw (compute-hash-outputs hash-type tx in-idx cache))
    (write-le-uint32 hw (tx-locktime tx))
    (write-le-uint32 hw hash-type)))
```

### BIP341 sighash (Taproot)

```lisp
(defun signature-hash-taproot
    (tx in-idx hash-type cache execdata sigversion)
  "Compute the BIP341 Taproot sighash. Tagged-hash with 'TapSighash';
   SINGLE SHA-256, not double."
  (let ((hw (make-hash-writer)))
    ;; Epoch byte (always 0).
    (hash-writer-write hw (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0))
    ;; Hash type.
    (hash-writer-write hw (vector hash-type))
    ;; nVersion, nLockTime.
    (write-le-uint32 hw (tx-version tx))
    (write-le-uint32 hw (tx-locktime tx))
    ;; Per-tx commitments (cached: SHA256, not SHA256d, on each).
    (unless (anyone-can-pay-p hash-type)
      (hash-writer-write hw (taproot-cache-prevouts   cache))
      (hash-writer-write hw (taproot-cache-amounts    cache))
      (hash-writer-write hw (taproot-cache-scripts    cache))
      (hash-writer-write hw (taproot-cache-sequences  cache)))
    ;; Output commitments.
    (let ((out-type (if (= hash-type +sighash-default+)
                        +sighash-all+
                        (logand hash-type +sighash-output-mask+))))
      (when (= out-type +sighash-all+)
        (hash-writer-write hw (taproot-cache-outputs cache))))
    ;; Per-input
    (let ((annex-present? (sed-annex-present? execdata)))
      (hash-writer-write hw (vector (if annex-present? 1 0)))
      (if (anyone-can-pay-p hash-type)
          (serialize-input-in-place hw tx in-idx)
          (write-le-uint32 hw in-idx))
      (when annex-present?
        (hash-writer-write hw (sed-annex-hash execdata))))
    ;; Per-output (SIGHASH_SINGLE only)
    (when (= (logand hash-type +sighash-output-mask+) +sighash-single+)
      (hash-writer-write hw (sha256
                              (serialize-output (elt (tx-outputs tx) in-idx)))))
    ;; Tapscript extra
    (when (eq sigversion :tapscript)
      (hash-writer-write hw (sed-tapleaf-hash execdata))
      (hash-writer-write hw (vector 0))      ; key version
      (write-le-uint32 hw (or (sed-codeseparator-pos execdata) #xFFFFFFFF)))
    ;; Single SHA-256 wrapped in the "TapSighash" tag.
    (funcall *tap-sighash* (hash-writer-bytes hw))))
```

### Sigcache check

```lisp
(defparameter *sig-cache*
  (make-lru-cache :max-bytes (* 32 1024 1024)
                  :key-equal #'equalp))

(defun cached-check-ecdsa (sig pubkey sighash)
  "Verify an ECDSA signature, hitting a fixed-size LRU cache on success."
  (let ((key (siphash *sig-cache-key* (concat sig pubkey sighash))))
    (or (lru-get *sig-cache* key)
        (let ((ok (verify-ecdsa-strict sighash sig pubkey)))
          (when ok
            (lru-put *sig-cache* key t))
          ok))))
```

The cache stores *only* successes (failures are unbounded; cache poisoning would matter). The SipHash key is randomized per process so a peer can't precompute collisions to evict useful entries.

### Tapscript validation weight

```lisp
(defun tapscript-check-sig (sig pubkey hash-type execdata stack flags checker)
  "Decrement m_validation_weight_left and verify."
  (when (zerop (length sig))
    ;; Empty signature → fail, but no budget cost.
    (return-from tapscript-check-sig nil))
  (decf (sed-validation-weight-left execdata)
        +tapscript-validation-weight-base+)   ; 50
  (when (< (sed-validation-weight-left execdata) 0)
    (signal-script-error :tapscript-validation-weight))
  (when (zerop (length pubkey))
    (signal-script-error :tapscript-empty-pubkey))
  (case (length pubkey)
    (32  (verify-schnorr (taproot-sighash hash-type ...) sig pubkey))
    (t   ;; Unknown pubkey type — succeed for forward compat, may be discouraged.
         (when (flag-set-p flags :script-verify-discourage-upgradable-pubkeytype)
           (signal-script-error :discourage-upgradable-pubkey))
         t)))
```

## Edge cases (explicit enumeration)

1. **Disabled opcodes in unexecuted IF branch (BASE/WITNESS_V0)**: still fail. `dispatch-opcode` must check disabled before checking exec-mask.
2. **`OP_RESERVED`, `OP_VER`, `OP_VERIF`, `OP_VERNOTIF`**: fail when executed; legal in unexecuted branch.
3. **`OP_VERIF` / `OP_VERNOTIF` in an unexecuted branch**: still fail (they are *executed* even inside dead IF arms, per Satoshi's original bytecode walk). Many implementers get this wrong; the Lisp impl must verify against `script_tests.json`.
4. **`OP_CHECKMULTISIG` dummy element**: with `NULLDUMMY` active, must be the empty byte string.
5. **`OP_CHECKMULTISIG` sigop count**: legacy/P2SH counting uses `MAX_PUBKEYS_PER_MULTISIG = 20` pessimistically. Witness-V0 counting uses the exact `n` from the immediately preceding push (1..16 only — 17+ would be encoded as `OP_PUSH 1 17` and is therefore not recognized).
6. **`OP_CODESEPARATOR`** inside a P2SH redeem script: legal but rarely seen; affects `scriptCode` for subsequent `OP_CHECKSIG`s within the redeem-script execution.
7. **`SIGHASH_SINGLE` out of range**: legacy returns `uint256(1)` (the bytes `01 00 … 00`); BIP143 simply puts `hashOutputs = 0`. Verifying a real ECDSA signature against `uint256(1)` only succeeds if the signer knew the trick — but accepting the result is consensus.
8. **`MINIMALIF` in TAPSCRIPT**: consensus. Condition operand must be exactly `0x` or `0x01`. In BASE/WITNESS_V0 the same rule is policy-only.
9. **Push-data overlength**: an opcode like `OP_PUSHDATA1 0xFF` declares 255 bytes but the script ends earlier — fail.
10. **Stack item size > 520 bytes** (BASE/WITNESS_V0/TAPSCRIPT): fail.
11. **Total stack size > 1000 elements** (stack + altstack): fail.
12. **Unknown `OP_SUCCESSx` opcode** in Tapscript: script succeeds, execution stops. The `DISCOURAGE_OP_SUCCESS` flag (policy) rejects in the mempool.
13. **Annex-marked witness item** (last witness element starts with `0x50`): legal in Taproot; treated as the annex; not pushed onto the script stack. Tapscript script-path verification commits to the annex in the sighash.
14. **P2SH with `scriptSig` containing non-push operations**: rejected by `SIGPUSHONLY` (always-on consensus rule for witness inputs; pre-witness was policy).
15. **P2WPKH and P2WSH inside P2SH**: the outer scriptSig contains a single push of the inner witness program; the witness goes in the witness field. Common compatibility wrapper for old wallets.
16. **`OP_IF` / `OP_NOTIF` on empty stack**: fail (insufficient inputs).
17. **`OP_RETURN`**: makes the script fail immediately when executed. Used to encode unspendable data outputs.
18. **Maximum script size**: 10 000 bytes (BASE/WITNESS_V0). Tapscript leaf scripts have no hard size cap separate from witness weight.
19. **Sighash byte = 0 in BIP143**: invalid (must be one of `ALL/NONE/SINGLE`, possibly with `ANYONECANPAY`). Sighash byte = 0 in BIP341 means `SIGHASH_DEFAULT` and is the "implied SIGHASH_ALL" common case.
20. **Tapscript empty pubkey** in `OP_CHECKSIG[VERIFY]`: fails with `TAPSCRIPT_EMPTY_PUBKEY` (do not interpret as "succeed for forward compat" — only unknown *length* pubkeys do that).

## Test corpus

| Source | What |
|--------|------|
| `src/test/data/script_tests.json` | Each entry: scriptSig, scriptPubKey, witness, flags, expected_error_or_OK. Run through `verify-script` and assert. **Most important file in the test set.** |
| `src/test/data/sighash.json` | Tuples of (tx, scriptCode, in_idx, hash_type, expected_hash) covering legacy and BIP143. |
| BIP341 wallet-test-vectors.json | Full Taproot key-path + script-path examples with intermediate hashes. |
| BIP342 vectors | Tapscript opcodes including `OP_CHECKSIGADD` and `OP_SUCCESS`. |
| Curated mainnet historical | A handful of "interesting" mainnet inputs: P2PK from genesis-era, the first SegWit tx, the first Taproot key-path tx, the first Taproot script-path tx. |
| Property test | For random consensus-shaped tx, `verify-script(sig, pub, wit, flags, …) == verify-script(sig, pub, wit, flags, …)` is stable across implementations of the same data. |
| Differential RPC | `validateaddress`, `decodescript`, and (where available) `verifyscript` outputs across Lisp impl and Core. |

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
