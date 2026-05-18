# Scope, trust boundary, and testing strategy

What the Lisp reimplementation depends on, what it does not, and how we plan to verify it.

## Dependencies and trust boundary

The Lisp implementation is **fully independent of `libbitcoinkernel`**. We do not link against, FFI to, or consume any consensus code from Bitcoin Core. The kernel exists in this codebase as a reference for *what consensus contains*, never as an oracle.

What we *do* take as external dependencies (via CFFI):

| Library | Why | Risk if reimplemented in pure CL |
|---------|-----|----------------------------------|
| `libsecp256k1` | ECDSA, Schnorr (BIP340), x-only keys, MuSig2, ellswift (BIP324). | Pure-CL EC is hard to make constant-time, sidechannel-resistant. Reimplementing the curve math is a security regression even when arithmetically correct. |
| `LevelDB` | Chainstate and block-index DBs. | Avoidable — but FFI keeps the on-disk format compatible with an existing Bitcoin Core data dir, which is invaluable during development (drop into a real node's datadir, observe what we get). |

Everything else (hashing, serialization, script interpreter, validation engine, P2P, mempool, RPC) is **pure Common Lisp**. SHA-256, RIPEMD-160, HMAC, HKDF, ChaCha20+Poly1305, SipHash, MuHash, the entire script VM — all written in CL. This is a deliberate choice: it keeps the *consensus surface* in one language so later formal verification has a single source of truth.

## Testing strategy

Because we don't FFI to `libbitcoinkernel`, our differential-testing strategy is **out-of-process** and built on stable, observable Bitcoin Core surfaces:

1. **Static test vectors** (fast, runs on every commit):
   - `src/test/data/script_tests.json` — script execution.
   - `src/test/data/sighash.json` — sighash construction.
   - `src/test/data/tx_valid.json` / `tx_invalid.json` — tx-level consensus checks.
   - `src/test/data/base58_*.json` / `bip*_*.json` — encodings.
   - Published BIP test vectors (BIP143, BIP341, BIP66, BIP340, BIP324, …).
2. **Regtest co-simulation** (run a real `bitcoind -regtest` next to the Lisp impl):
   - Drive both with identical block sequences (mine N blocks in Core, replay into the Lisp impl from disk).
   - After every block, compare:
     - `gettxoutsetinfo`'s `hash_serialized_3` (UTXO-set hash).
     - `getblockchaininfo`'s tip, work, MTP, deployments.
     - `getrawmempool` (if mempool is in scope at that milestone).
   - First divergence is the bug.
3. **Mainnet historical replay** (slow, runs in CI nightly or pre-release):
   - Same as regtest, but against a real Bitcoin Core archival data dir at a pinned block height. Catches historical-edge-case bugs (BIP30 grandfathered blocks, the CVE-2010-5139 inflation block, BIP66/65/68 activation boundaries, the BIP16 P2SH-ambiguity blocks).
4. **Property-based testing** (CL has `cl-quickcheck`, `check-it`):
   - Round-trip every serialization (`serialize(deserialize(b)) == b`).
   - Idempotence of `ProcessNewBlock` on already-known blocks.
   - Reorg-invariance: `ApplyBlock(B); UndoBlock(B)` returns to the prior UTXO hash.
5. **Fuzzing**: SBCL doesn't have AFL parity, but we can hand-roll grammar-based generators for tx/block/script and run them through both Core and the Lisp impl, exiting on divergence.

The cross-implementation diff is the load-bearing test. Every doc in `subsystems/` enumerates concrete test inputs that exercise its subsystem.

## Not in scope

- `src/wallet/` — wallet (keys, descriptors, coin selection, signing UI).
- `src/qt/` — Qt graphical interface.
- `src/bench/`, `src/test/`, `src/wallet/test/` — tests and benchmarks. The JSON vectors under `src/test/data/` are referenced as **test inputs** but not reimplemented as a test framework.
- Vendored libraries inside Bitcoin Core (`secp256k1`, `leveldb`, `crc32c`, `minisketch`, `univalue`) are upstream projects. We FFI to two of them; the rest are out of scope.
- **`libbitcoinkernel`** — explicitly out of scope as an oracle or FFI dep. See [`../subsystems/16-kernel-ipc.md`](../subsystems/16-kernel-ipc.md) for why and what we keep from the design instead.
