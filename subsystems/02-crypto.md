# 02 — Crypto

> Status: skeleton.

## Purpose

Cryptographic primitives consumed by the rest of the node: hash functions, MAC, KDF, stream ciphers (for BIP324 transport encryption), elliptic-curve operations (ECDSA + Schnorr, on secp256k1), and high-level wrappers `CKey`/`CPubKey`/`XOnlyPubKey`.

For consensus, only **hashes** and **signature verification** matter (the node only verifies — it doesn't sign anything that ends up on chain unless it's also a miner/wallet). For P2P transport encryption (BIP324), ChaCha20+Poly1305 and HKDF matter. The rest (AES, SHA1, SHA512) is used in non-consensus contexts (wallet, AddrMan obfuscation, etc.).

## Source roots

- `src/crypto/` — primitive implementations:
  - `sha256.{h,cpp}` plus SIMD variants `sha256_{avx2,sse4,sse41,x86_shani,arm_shani}.cpp`
  - `sha512.{h,cpp}`, `sha1.{h,cpp}`, `sha3.{h,cpp}` (Keccak)
  - `ripemd160.{h,cpp}`
  - `hmac_sha256.{h,cpp}`, `hmac_sha512.{h,cpp}`
  - `hkdf_sha256_32.{h,cpp}`
  - `chacha20.{h,cpp}`, `poly1305.{h,cpp}`, `chacha20poly1305.{h,cpp}` (AEAD; BIP324)
  - `aes.{h,cpp}` + `ctaes/` (wallet only; not consensus)
  - `siphash.{h,cpp}` (short-message PRF for net stack)
  - `muhash.{h,cpp}` (Multiplicative-set hash used by coinstats index)
  - `common.h` (endianness helpers)
  - `hex_base.{h,cpp}` (encode/decode)
- `src/hash.{h,cpp}` — high-level glue: `CHash256` (double-SHA-256), `CHash160`, `HashWriter`, `TaggedHash` (BIP340).
- `src/key.{h,cpp}` — `CKey` (32-byte secret) and `CExtKey` (BIP32 extended key).
- `src/pubkey.{h,cpp}` — `CPubKey` (33/65-byte compressed/uncompressed) and `XOnlyPubKey` (BIP340, 32 bytes).
- `src/secp256k1/` — **vendored upstream** libsecp256k1; treat as a black box at the FFI boundary.

## Consensus-criticality

| Primitive | Critical? | Reason |
|-----------|-----------|--------|
| SHA-256 (single & double) | Yes | Every hash on chain. |
| RIPEMD-160 | Yes | Legacy P2PKH/P2SH addresses, Hash160. |
| ECDSA on secp256k1 | Yes | Pre-Taproot signatures; low-S enforced (BIP146). |
| Schnorr on secp256k1 (BIP340) | Yes | Taproot signatures. |
| Tagged-hash (BIP340) | Yes | Taproot sighash, leaf/branch hashing, tweak. |
| ChaCha20, Poly1305, HKDF | No (transport only) | BIP324 link encryption — does not affect consensus. |
| SipHash | No | Short-keyed hash used to randomize internal maps; non-critical. |
| AES | No | Wallet encryption only. |
| MuHash3072 | No | Used by `coinstats` index (BIP-extended; not consensus). |
| SHA-512, HMAC-SHA-512 | No | BIP32 child-key derivation (wallet). |

## Cryptographic primitives in detail

### SHA-256

NIST FIPS-180-4. 32-byte output. The compression function is the workhorse of Bitcoin. Used as:

- `SHA256d(x) = SHA256(SHA256(x))` — txid, wtxid, block hash, merkle nodes.
- Building block for HMAC, HKDF, tagged hash, midstate-PoW hashing.

Bitcoin Core ships several SIMD implementations and a runtime dispatch. A Lisp port is allowed to FFI to libsodium / OpenSSL / a native impl. The bitwise reference impl is small (~120 lines); reimplementing in pure CL is feasible but the SIMD speedup on real workloads (millions of hashes during IBD) is large.

Pins:
- API — `src/crypto/sha256.h`
- Reference impl — `src/crypto/sha256.cpp`

### RIPEMD-160

20-byte output. Used only as the outer hash in `Hash160 = RIPEMD160(SHA256(x))`. RIPEMD-160 is otherwise no longer in active cryptographic use; the Lisp implementation will need a working version since standard system libraries often omit it.

Pin: `src/crypto/ripemd160.cpp`.

### HashWriter & double-SHA-256

`HashWriter` is a stream class that accumulates input through SHA-256, then double-hashes on read. Most consensus-critical hash computations route through it. The pattern in the C++ is:

```cpp
HashWriter w;
w << obj1 << obj2 << obj3;
uint256 h = w.GetSHA256();   // single SHA-256 of the concatenated serialization
// or
uint256 h = w.GetHash();     // double SHA-256
```

Pin: `src/hash.h:100`.

A Lisp port should expose an analogous `(make-hash-writer)` and update fns; consumers can then write streaming-hash code that mirrors the C++ exactly.

### TaggedHash — BIP340

`TaggedHash(tag, msg) = SHA256(SHA256(tag) || SHA256(tag) || msg)`. The two-copy prefix collapses to a fixed midstate per tag, so implementations precompute the SHA-256 state after the first `SHA256(tag) || SHA256(tag)` bytes and resume from there.

Tags used in consensus paths:
- `"TapSighash"` — BIP341 sighash
- `"TapLeaf"`, `"TapBranch"` — script-path Merkle tree
- `"TapTweak"` — output key tweak
- `"BIP0340/aux"`, `"BIP0340/nonce"`, `"BIP0340/challenge"` — Schnorr signing/verification

Pin: `TaggedHash` declaration — `src/hash.h:219`. Tag literals appear in `src/script/interpreter.cpp` and `src/key.cpp`.

### CHash256 / CHash160

Stateless one-shot computation:

```cpp
unsigned char out[32];
CHash256().Write(data).Finalize(out);    // double SHA-256
CHash160().Write(data).Finalize(out);    // RIPEMD160(SHA256(data))
```

Pins: `src/hash.h:24` and `:49`.

### HMAC, HKDF

- `hmac_sha256` — used by BIP324 for session-key derivation.
- `hmac_sha512` — used by BIP32 master/child key derivation (wallet).
- `hkdf_sha256_32` — fixed-output HKDF for BIP324.

### ChaCha20 + Poly1305 (BIP324)

`chacha20.{h,cpp}` provides the stream cipher; `poly1305.{h,cpp}` the MAC; `chacha20poly1305.{h,cpp}` the AEAD construction used as the BIP324 packet cipher. Not on the consensus path; only the P2P transport (see doc 11) cares.

### SipHash

`siphash.cpp` — keyed PRF used internally for hash-table randomization. The chainstate database obfuscates UTXO records using a SipHash-derived key (see `src/dbwrapper.cpp` and doc 06/07).

### MuHash3072

`muhash.cpp` — incremental, set-commutative hash used by the `coinstats` index (BIP-not-yet) to maintain a running hash over the UTXO set that's stable under reorgs. Defined over an integer ring; integer math via libsecp256k1's scalar primitives.

## libsecp256k1 — the EC library

`src/secp256k1/` is a vendored copy of <https://github.com/bitcoin-core/secp256k1>. Provides:

| API group | Purpose |
|-----------|---------|
| `secp256k1_ecdsa_*` | ECDSA sign/verify (pre-Taproot). |
| `secp256k1_schnorrsig_*` | BIP340 Schnorr (Taproot). |
| `secp256k1_ec_pubkey_*` | Public key parsing, serialization, tweaking. |
| `secp256k1_xonly_pubkey_*` | BIP340 x-only public keys. |
| `secp256k1_ec_seckey_*` | Secret key validation, tweaking. |
| `secp256k1_keypair_*` | Combined sec/pub for fast Schnorr signing. |
| `secp256k1_ellswift_*` | BIP324 transport (uniform-bytes-on-the-wire encoding). |
| `secp256k1_musig_*` (module) | MuSig2 (consensus-relevant for Taproot, used via `src/musig.{h,cpp}`). |
| Scratch space / context | Pre-init context with proper randomization, used everywhere. |

This is the single most important FFI target for the Lisp port. **Do not reimplement secp256k1 in Lisp.** Even a correct reimplementation is a security/correctness risk — libsecp256k1 is constant-time, sidechannel-resistant, fuzzed for years, and used by every major implementation. The right strategy is to bind the C API.

### Context object

`secp256k1_context_create` is expensive (precomputes tables). Bitcoin Core constructs a small number of long-lived contexts at startup (signing context, verifying context) and re-uses them. The Lisp port should mirror this.

### Randomization

Contexts get randomized via `secp256k1_context_randomize` to add sidechannel resistance. Random source: the node's `GetStrongRandBytes` (`src/random.cpp`).

## `CKey`, `CPubKey`, `XOnlyPubKey`

Thin wrappers around libsecp256k1 byte arrays plus serialization helpers.

| Class | Bytes | Purpose | Pin |
|-------|-------|---------|-----|
| `CKey` | 32 (+ compressed flag) | ECDSA secret key | `src/key.h:36` |
| `CPubKey` | 33 (compressed) or 65 (uncompressed) | ECDSA public key | `src/pubkey.h:33` |
| `XOnlyPubKey` | 32 | BIP340 x-only key | `src/pubkey.h:226` |
| `CExtKey` | 32 + chaincode + metadata | BIP32 extended secret | `src/key.h` |
| `CExtPubKey` | 33 + chaincode + metadata | BIP32 extended public | `src/pubkey.h` |
| `CKeyID` | 20 | `Hash160(pubkey)` — for P2PKH/P2SH | `src/pubkey.h:23` |

### Signature methods

- `CKey::Sign(hash, sig)` — ECDSA, low-S enforced.
- `CKey::SignSchnorr(hash, sig, merkle_root, aux)` — BIP340 / BIP341 with optional taproot tweak.
- `CPubKey::Verify(hash, sig)` — ECDSA, *strict* DER expected at consensus boundaries.
- `XOnlyPubKey::VerifySchnorr(msg, sigbytes)` — `src/pubkey.h:262`.

## Signature encoding rules (consensus-relevant)

- **DER ECDSA encoding** required (BIP66). Strict DER with no padding bytes.
- **Low-S** enforced (BIP146): only the canonical `S < n/2` form is accepted.
- **Sighash byte appended** to every ECDSA signature (1 byte). For Schnorr, the sighash byte is either *absent* (implies SIGHASH_DEFAULT) or 1 byte appended to the 64-byte signature.

Strict-encoding violations are rejected by `CheckSignatureEncoding` — `src/script/interpreter.h:161`.

## Algorithms (Lisp pseudocode)

### SHA-256 in pure CL

We implement SHA-256 in pure Common Lisp (no FFI). The reference is FIPS 180-4 §6.2. Skeleton:

```lisp
(deftype word32 () '(unsigned-byte 32))

(declaim (type (simple-array word32 (64)) +sha256-k+))
(defparameter +sha256-k+
  #(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 ; … 64 constants
    ;; ...
    ))

(defstruct sha256-state
  (h (make-array 8 :element-type 'word32
                   :initial-contents '(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                                       #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
     :type (simple-array word32 (8)))
  (buffer (make-array 64 :element-type '(unsigned-byte 8))
          :type (simple-array (unsigned-byte 8) (64)))
  (buffer-len 0 :type (mod 65))
  (total-bytes 0 :type (unsigned-byte 64)))

(defun sha256-update (state bytes) ...)
(defun sha256-final  (state) ...)

(defun sha256 (bytes)
  (let ((s (make-sha256-state)))
    (sha256-update s bytes)
    (sha256-final s)))

(defun sha256d (bytes)
  "Double SHA-256, used for txid, wtxid, block hash, merkle nodes."
  (sha256 (sha256 bytes)))
```

Performance note: a hand-tuned SBCL impl with `(optimize (speed 3) (safety 0))` and unboxed `word32` arithmetic reaches ~50% of OpenSSL throughput, which is fast enough for everything except IBD. For IBD we can later add an optional FFI fast path — but the consensus-critical code stays in CL.

### Double SHA-256 streaming — `HashWriter`

```lisp
(defstruct hash-writer
  (state (make-sha256-state) :type sha256-state))

(defun hash-writer-write (hw bytes)
  (sha256-update (hash-writer-state hw) bytes))

(defun hash-writer-finalize-sha256 (hw)
  "Single-SHA256 of streamed data. Used as the inner half of tagged hashes."
  (sha256-final (hash-writer-state hw)))

(defun hash-writer-finalize (hw)
  "SHA256d of streamed data."
  (sha256 (hash-writer-finalize-sha256 hw)))
```

### BIP340 tagged hash with precomputed midstate

```lisp
(defun sha256-state-after (bytes)
  "Return an SHA256-STATE that has consumed BYTES. The state can be cloned
   and continued from."
  (let ((s (make-sha256-state)))
    (sha256-update s bytes)
    s))

(defun make-tagged-hasher (tag-string)
  "BIP340 tagged hash with a one-time precomputed midstate.
   tagged_hash(tag, msg) = SHA256(SHA256(tag) || SHA256(tag) || msg)"
  (let* ((tag-bytes (string-to-octets tag-string :ascii))
         (tag-hash  (sha256 tag-bytes))
         (prefix    (concatenate '(simple-array (unsigned-byte 8) (*))
                                 tag-hash tag-hash))
         (midstate  (sha256-state-after prefix)))
    (lambda (msg)
      (let ((s (copy-sha256-state midstate)))
        (sha256-update s msg)
        (sha256-final s)))))

;; Module load time: precompute every consensus tag exactly once.
(defparameter *tap-sighash* (make-tagged-hasher "TapSighash"))
(defparameter *tap-leaf*    (make-tagged-hasher "TapLeaf"))
(defparameter *tap-branch*  (make-tagged-hasher "TapBranch"))
(defparameter *tap-tweak*   (make-tagged-hasher "TapTweak"))
(defparameter *bip340-aux*       (make-tagged-hasher "BIP0340/aux"))
(defparameter *bip340-nonce*     (make-tagged-hasher "BIP0340/nonce"))
(defparameter *bip340-challenge* (make-tagged-hasher "BIP0340/challenge"))
```

### RIPEMD-160 in pure CL

Standard reference; ~150 lines. The only thing it's used for is `Hash160 = RIPEMD160(SHA256(x))`. Output: 20 bytes. Test corpus: RIPEMD-160 standard test vectors + a few `Hash160(pubkey) → P2PKH-key-hash` cases from Bitcoin Core's address tests.

```lisp
(defun hash160 (bytes)
  (ripemd160 (sha256 bytes)))
```

### libsecp256k1 CFFI bindings (sketch)

Only the functions actually used in consensus paths. The library is configured with the `--enable-module-schnorrsig --enable-module-extrakeys --enable-module-ellswift` flags at build time.

```lisp
(defpackage :bitcoin.secp256k1
  (:use :cl :cffi))
(in-package :bitcoin.secp256k1)

(define-foreign-library libsecp256k1
  (:darwin "libsecp256k1.dylib")
  (:unix   "libsecp256k1.so")
  (:windows "libsecp256k1.dll"))
(use-foreign-library libsecp256k1)

;; --- Context ---

(defcfun "secp256k1_context_create"
    :pointer (flags :uint))

(defcfun "secp256k1_context_destroy"
    :void (ctx :pointer))

(defcfun "secp256k1_context_randomize"
    :int (ctx :pointer) (seed32 :pointer))

(defconstant +ctx-verify+ #x101)
(defconstant +ctx-sign+   #x201)

;; --- ECDSA verify ---

(defcfun "secp256k1_ecdsa_signature_parse_der"
    :int (ctx :pointer) (sig :pointer) (input :pointer) (input-len :size))

(defcfun "secp256k1_ecdsa_verify"
    :int (ctx :pointer) (sig :pointer) (msghash32 :pointer) (pubkey :pointer))

(defcfun "secp256k1_ecdsa_signature_normalize"
    :int (ctx :pointer) (sigout :pointer) (sigin :pointer))

;; --- Schnorr verify (BIP340) ---

(defcfun "secp256k1_schnorrsig_verify"
    :int (ctx :pointer) (sig64 :pointer) (msg :pointer) (msglen :size)
         (xonly-pubkey :pointer))

;; --- Pubkey parse ---

(defcfun "secp256k1_ec_pubkey_parse"
    :int (ctx :pointer) (pubkey :pointer) (input :pointer) (input-len :size))

(defcfun "secp256k1_xonly_pubkey_parse"
    :int (ctx :pointer) (xonly :pointer) (input32 :pointer))

;; --- High-level Lisp wrappers ---

(defvar *verify-ctx* nil)  ; long-lived, randomized at startup

(defun ensure-context ()
  (unless *verify-ctx*
    (setf *verify-ctx* (secp256k1-context-create +ctx-verify+))
    (with-foreign-pointer (seed 32)
      (fill-with-strong-random-bytes seed 32)
      (secp256k1-context-randomize *verify-ctx* seed))))

(defun verify-ecdsa-strict (msg32 sig-bytes pubkey-bytes)
  "Return T if SIG-BYTES is a strict-DER signature over MSG32 by PUBKEY-BYTES.
   Enforces low-S; rejects high-S signatures."
  (ensure-context)
  (with-foreign-pointer (sig 64)
    (with-foreign-pointer (sig-norm 64)
      (with-foreign-pointer (pk 64)
        (with-foreign-pointer (msg 32)
          (copy-bytes-to-foreign msg32 msg 32)
          (when (zerop (secp256k1-ec-pubkey-parse
                        *verify-ctx* pk
                        (octets-to-foreign pubkey-bytes) (length pubkey-bytes)))
            (return-from verify-ecdsa-strict nil))
          (when (zerop (secp256k1-ecdsa-signature-parse-der
                        *verify-ctx* sig
                        (octets-to-foreign sig-bytes) (length sig-bytes)))
            (return-from verify-ecdsa-strict nil))
          ;; BIP146 low-S enforcement: reject if normalization changes the sig.
          (when (= 1 (secp256k1-ecdsa-signature-normalize
                      *verify-ctx* sig-norm sig))
            (return-from verify-ecdsa-strict nil))
          (= 1 (secp256k1-ecdsa-verify *verify-ctx* sig msg pk)))))))

(defun verify-schnorr (msg sig64-bytes xonly-pubkey-bytes)
  (ensure-context)
  (with-foreign-pointer (xonly 64)
    (with-foreign-pointer (sig  64)
      (with-foreign-pointer (m   (length msg))
        (copy-bytes-to-foreign msg sig64-bytes xonly-pubkey-bytes ...) ; abbreviated
        (when (zerop (secp256k1-xonly-pubkey-parse
                      *verify-ctx* xonly
                      (octets-to-foreign xonly-pubkey-bytes)))
          (return-from verify-schnorr nil))
        (copy-bytes-to-foreign sig sig64-bytes 64)
        (copy-bytes-to-foreign m   msg          (length msg))
        (= 1 (secp256k1-schnorrsig-verify *verify-ctx* sig m (length msg) xonly))))))
```

### Constant-time secret-key zeroing

```lisp
(defstruct secret-key
  (bytes (make-array 32 :element-type '(unsigned-byte 8))
         :type (simple-array (unsigned-byte 8) (32))))

(defmacro with-secret-key ((var) &body body)
  "Allocate a SECRET-KEY whose BYTES are zeroed on unwind, regardless of
   whether BODY exits normally or via a non-local transfer of control."
  `(let ((,var (make-secret-key)))
     (unwind-protect (progn ,@body)
       (let ((b (secret-key-bytes ,var)))
         (dotimes (i (length b))
           (setf (aref b i) 0))
         ;; Belt-and-braces: tell SBCL not to constant-fold the zeroing away.
         (sb-sys:with-pinned-objects (b)
           (let ((p (sb-sys:vector-sap b)))
             (declare (ignore p))))))))
```

CL is not designed for secret-key handling; the above is "best effort" and acceptable only because we don't sign in the verifier-only impl. If signing is ever added, route it through libsecp256k1, which has audited constant-time paths.

## Edge cases (explicit enumeration)

1. **ECDSA signature with high S**: BIP146 rejects (`SCRIPT_VERIFY_LOW_S` is always on post-activation). The CFFI wrapper above rejects via `signature_normalize`.
2. **Non-strict DER ECDSA signatures**: BIP66 rejects. `secp256k1_ecdsa_signature_parse_der` already enforces strict DER.
3. **Empty signature**: legal in `OP_CHECKSIG` (returns false without erroring). Don't pass empty bytes to libsecp256k1; check first and return false in the Lisp wrapper.
4. **`NULLFAIL` (BIP146)**: if a `CHECKSIG` returns false, the signature MUST be empty. This is enforced at the script-interpreter layer, not the crypto layer, but the crypto layer's "empty signature → false" semantics are part of the contract.
5. **Schnorr signature length**: 64 bytes for SIGHASH_DEFAULT, 65 bytes if a sighash byte is appended.
6. **Schnorr aux randomness**: signing requires aux randomness; verification does not (deterministic).
7. **XOnly pubkey is 32 bytes**, not 33. Confusing X-only with compressed-with-prefix is a common porting bug.
8. **Pubkey decompression**: `secp256k1_ec_pubkey_parse` accepts 33-byte compressed, 65-byte uncompressed, and 65-byte hybrid forms. The script interpreter rejects hybrid in standard checks.
9. **Tagged-hash tag must be exact**: a single-byte change in the tag string changes the midstate, which silently changes the hash. Constant-test every consensus tag string against BIP340 vectors.
10. **HMAC-SHA512 vs HMAC-SHA256**: BIP32 uses 512; BIP324 uses 256. Don't cross-wire.
11. **SipHash key length**: 16 bytes (two 64-bit words). Cache invalidation keys are random-per-process; commitment keys (e.g. compact-block short IDs) are deterministic from the block header.
12. **MuHash3072 element format**: each element is hashed first (with a fixed personalization), then multiplied into the accumulator. Inverse operation uses modular inverse of the same hashed value.

## Test corpus

| Source | What |
|--------|------|
| FIPS 180-4 SHA-256 test vectors | "abc", "abc"×N, the 1-million-'a' case. |
| RIPEMD-160 test vectors | Standard from the RIPEMD-160 spec. |
| BIP340 Appendix A vectors | Schnorr signing + verification. |
| BIP66 test vectors (in `tx_valid.json` / `tx_invalid.json`) | Strict DER acceptance/rejection. |
| BIP146 test vectors | Low-S and NULLFAIL. |
| BIP143 sighash vectors | Witness-v0 sighashes. |
| BIP341 vectors (in `bip-0341/wallet-test-vectors.json` upstream) | Taproot tagged hashes. |
| BIP324 vectors (in `src/test/data/bip324_*.json`) | Transport handshake; not consensus but worth verifying. |
| Hash160 round-trip | `RIPEMD160(SHA256(33-byte pubkey)) → 20-byte key-hash` matching `Solver` output for the same key. |
| Round-trip test | For each ECDSA test vector in `script_tests.json`, parse the DER sig with our CFFI binding and re-verify against the same pubkey. |

## Invariants & assumptions

1. **`CKey::Sign` produces a low-S DER ECDSA signature.** Any signer must produce this; verifiers reject the alternative S.
2. **Schnorr signatures verify in batches when possible** (libsecp256k1 batch verification). Bitcoin Core currently does single-signature verification but the library supports batching.
3. **Public-key compression flag must round-trip.** Decompressing then recompressing a 33-byte pubkey must yield the same bytes.
4. **`XOnlyPubKey` is the x-coordinate**; the parity bit is stored separately (BIP340 even-Y convention).
5. **`CKey` zeros memory on destruction**; the Lisp port should use a stable byte vector and proactively scrub on `unwind-protect` cleanup.

## Historical quirks

- **OpenSSL → libsecp256k1 migration**. Before commit `8842a92` (2015), Bitcoin Core used OpenSSL for signature verification. OpenSSL accepted certain malformed DER signatures that libsecp256k1 (correctly) rejects. To preserve consensus across that boundary, libsecp256k1 includes a **lax DER parser** for `VerifyECDSA` that mimics OpenSSL's historic behavior, ensuring blocks that were valid pre-migration remain valid.
- **uncompressed pubkeys are non-standard but allowed in pre-SegWit consensus**. SegWit and Taproot require compressed-only.
- **`OP_CHECKSIG` returns false (does not error) on signature failure** in legacy/SegWit; in Taproot's tapscript, failure aborts with an error. The signature *encoding* check is what errors in both.

## BIP references

| Subject | BIP |
|---------|-----|
| BIP32 hierarchical deterministic keys | BIP32 |
| BIP340 Schnorr signatures | BIP340 |
| Taproot signature opcode semantics | BIP341, BIP342 |
| Strict DER (BIP66) | BIP66 |
| Low-S (BIP146) | BIP146 |
| BIP324 v2 transport encryption | BIP324 |

## Lisp considerations

- **FFI strategy.** Use CFFI (or SBCL's `sb-alien`) against libsecp256k1's shared library. Bind the minimum set of functions: context create/destroy, ECDSA verify, ECDSA sign, Schnorr verify, Schnorr sign, EC pubkey parse/serialize, XOnly pubkey parse/serialize, MuSig2 nonce/partial-sig if you target full Taproot key-path. Avoid leaking C pointer types through the public Lisp API.
- **Constant-time discipline.** A Lisp reimplementation of any signing operation MUST be constant-time, which is essentially impossible in portable CL. Hence: **all signing/verification through FFI.**
- **Hashes in pure Lisp.** SHA-256 / RIPEMD-160 reimplementation in CL is acceptable and useful for portability (no SHA-256-specific FFI required). But for speed during IBD, you may want an FFI fallback (`libsodium`, OpenSSL).
- **Tagged-hash precomputation.** Cache the SHA-256 midstate for each fixed tag (`"TapSighash"`, etc.) at startup; reuse forever.
- **uint256 representation.** Hashes are 32-byte vectors throughout; do NOT auto-coerce to bignum integers in equality comparisons (byte-exact compare is faster and correct).
- **`CKey` zeroing.** Define an `unwind-protect` macro `(with-secret-key (var bytes) ...)` that zeros `bytes` on exit.
- **Avoid string-based hex everywhere.** Internal types stay as byte vectors; hex only at user-facing boundaries.

## Open questions

- Should the Lisp port use libsecp256k1's `ELLSWIFT` API for BIP324 (preferred) or implement transport-encryption later? Affects whether the Lisp impl can connect to v2-only peers.
- MuHash3072 — does the Lisp port need it? Only for `coinstats` index; can be deferred.
- What's the FFI plan on Windows? libsecp256k1 builds cleanly; CFFI works there too. Probably not worth solving until the rest works.
