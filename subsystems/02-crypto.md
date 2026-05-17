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
