# Bitcoin Core — Architecture & Consensus Notes (for a Common Lisp Reimplementation)

This repository holds a per-subsystem architecture decomposition of Bitcoin Core, extracted from the C++ source at `~/projects/bitcoin`, written with two downstream uses in mind:

1. **Reimplementation in Common Lisp (SBCL).** Each doc must contain enough byte-level and algorithmic detail that the subsystem can be re-built in another language without re-reading the C++.
2. **Formal verification of consensus rules.** Each consensus-critical claim is pinned to a source location (`file:line`) and, where applicable, the BIP that introduces it, so the rules can later be lifted into a machine-checkable specification.

## Getting started

If you're new to the project, read [`setup.md`](setup.md) for instructions
on installing SBCL, Quicklisp, Lem, and the C dependencies
(libsecp256k1, LevelDB). It walks through a verifiable end-to-end install
and scaffolds the sibling implementation repo.

## Upstream pin

The C++ source these notes describe is pinned in `.upstream-ref` to a specific commit on the canonical Bitcoin Core repo. Always reconcile against that SHA — Bitcoin Core master moves, line numbers drift, and consensus-adjacent code occasionally changes.

## Layout

```
subsystems/
  00-overview.md              Top-level map; node lifecycle; threads & locks; glossary
  01-serialization.md         Byte-level encoding, primitives, hashing
  02-crypto.md                SHA256/RIPEMD160/ChaCha20, ECDSA, Schnorr, key types
  03-script.md                Script interpreter, opcodes, sighash, witness, Taproot
  04-consensus-rules.md       tx/block consensus checks, BIP activation, sigops
  05-pow-chain.md             Proof-of-work, retargeting, chain parameters, MTP
  06-utxo-coinsview.md        CCoinsView hierarchy, Coin record, UTXO set semantics
  07-block-storage.md         blk/rev files, LevelDB wrappers, block index, pruning
  08-validation.md            ConnectBlock/DisconnectBlock, reorg, headers-first
  09-assumeutxo.md            Snapshot loading, dual-chainstate model
  10-mempool-policy.md        Mempool, RBF, package relay, standardness
  11-p2p-transport.md         net.*, addrman, BIP324, Tor/I2P/CJDNS
  12-p2p-protocol.md          net_processing, compact blocks, headers sync
  13-indexes.md               txindex, coinstats, blockfilter (BIP157/158)
  14-rpc-rest-zmq.md          JSON-RPC, REST, ZMQ publishers
  15-node-orchestration.md    init, scheduler, ValidationInterface, shutdown
  16-kernel-ipc.md            consensus-boundary design, lessons from Core's kernel extraction
```

## Doc template

Every subsystem doc follows the same skeleton:

```markdown
# NN — Subsystem name

## Purpose
One paragraph: what this subsystem is responsible for, and where it sits in the data flow.

## Source roots
Bullet list of `src/...` paths included in this subsystem.

## Consensus-criticality
One of: "Critical — byte-exact", "Critical — semantic", "Non-critical (policy/operational)", "Mixed".
If mixed, name what is and isn't critical.

## Data structures
For each major type: fields, invariants, wire format, in-memory vs on-disk form.
Pin each type to `file:line`.

## Key algorithms
Pseudocode (Lisp-flavored, not C++) plus source pins. Cover happy path AND edge cases the
C++ code is defending against.

## Invariants & assumptions
Hard invariants the rest of the system relies on. Mark which are enforced and where.

## BIP references
Table mapping rules to BIPs (with link to bitcoin/bips).

## Historical quirks
Forks, BIP30, BIP34, the 1-May-2017 cases, accidental hard forks, MTP rules,
testnet/signet/regtest divergences.

## Lisp considerations
- Endianness, integer widths, deterministic hashing.
- FFI vs reimplementation calls (mainly: libsecp256k1, LevelDB, system crypto).
- CL-specific concerns (consing in hot paths, type declarations for fixnums, etc.).

## Open questions
Things that need a second pass before they can be implemented or verified.
```

## Source-pinning convention

When pinning to Bitcoin Core, use a relative path under `src/` with line number:

> `src/validation.cpp:2847` — `ConnectBlock` BIP30 check

If line numbers drift later, the symbol name in the citation makes it grep-able.

## Working order

Documents are produced **bottom-up** (01 → 16), with `00-overview.md` revised at the
end of each pass. First pass is **skeleton depth** — section headers, key types, source
pins, open questions. Later passes deepen each doc to implementation-ready detail.

## Dependencies and trust boundary

The Lisp implementation is **fully independent of `libbitcoinkernel`**. We do not
link against, FFI to, or consume any consensus code from Bitcoin Core. The kernel
exists in this codebase as a reference for *what consensus contains*, never as an
oracle.

What we *do* take as external dependencies (via CFFI):

| Library | Why | Risk if reimplemented in pure CL |
|---------|-----|----------------------------------|
| `libsecp256k1` | ECDSA, Schnorr (BIP340), x-only keys, MuSig2, ellswift (BIP324). | Pure-CL EC is hard to make constant-time, sidechannel-resistant. Reimplementing the curve math is a security regression even when arithmetically correct. |
| `LevelDB` | Chainstate and block-index DBs. | Avoidable — but FFI keeps the on-disk format compatible with an existing Bitcoin Core data dir, which is invaluable during development (drop into a real node's datadir, observe what we get). |

Everything else (hashing, serialization, script interpreter, validation engine,
P2P, mempool, RPC) is **pure Common Lisp**. SHA-256, RIPEMD-160, HMAC, HKDF,
ChaCha20+Poly1305, SipHash, MuHash, the entire script VM — all written in CL.
This is a deliberate choice: it keeps the *consensus surface* in one language so
later formal verification has a single source of truth.

## Testing strategy (replaces "kernel oracle")

Because we don't FFI to `libbitcoinkernel`, our differential-testing strategy is
**out-of-process** and built on stable, observable Bitcoin Core surfaces:

1. **Static test vectors** (fast, runs on every commit):
   - `src/test/data/script_tests.json` — script execution.
   - `src/test/data/sighash.json` — sighash construction.
   - `src/test/data/tx_valid.json` / `tx_invalid.json` — tx-level consensus checks.
   - `src/test/data/base58_*.json` / `bip*_*.json` — encodings.
   - Published BIP test vectors (BIP143, BIP341, BIP66, BIP340, BIP324, ...).
2. **Regtest co-simulation** (run a real `bitcoind -regtest` next to the Lisp impl):
   - Drive both with identical block sequences (mine N blocks in Core, replay
     into the Lisp impl from disk).
   - After every block, compare:
     - `gettxoutsetinfo`'s `hash_serialized_3` (UTXO-set hash).
     - `getblockchaininfo`'s tip, work, MTP, deployments.
     - `getrawmempool` (if mempool is in scope at that milestone).
   - First divergence is the bug.
3. **Mainnet historical replay** (slow, runs in CI nightly or pre-release):
   - Same as regtest, but against a real Bitcoin Core archival data dir at a
     pinned block height. Catches historical-edge-case bugs (BIP30 grandfathered
     blocks, the CVE-2010-5139 inflation block, BIP66/65/68 activation
     boundaries, the BIP16 P2SH-ambiguity blocks).
4. **Property-based testing** (CL has `cl-quickcheck`, `check-it`):
   - Round-trip every serialization (`serialize(deserialize(b)) == b`).
   - Idempotence of `ProcessNewBlock` on already-known blocks.
   - Reorg-invariance: `ApplyBlock(B); UndoBlock(B)` returns to the prior UTXO
     hash.
5. **Fuzzing**: SBCL doesn't have AFL parity, but we can hand-roll grammar-based
   generators for tx/block/script and run them through both Core and the Lisp
   impl, exiting on divergence.

The cross-implementation diff is the load-bearing test. Every doc in this
collection enumerates concrete test inputs that exercise its subsystem.

## Not in scope

- `src/wallet/` — wallet (keys, descriptors, coin selection, signing UI).
- `src/qt/` — Qt graphical interface.
- `src/bench/`, `src/test/`, `src/wallet/test/` — tests and benchmarks. The JSON
  vectors under `src/test/data/` are referenced as **test inputs** but not
  reimplemented as a test framework.
- Vendored libraries inside Bitcoin Core (`secp256k1`, `leveldb`, `crc32c`,
  `minisketch`, `univalue`) are upstream projects. We FFI to two of them; the
  rest are out of scope.
- **`libbitcoinkernel`** — explicitly out of scope as an oracle or FFI dep.
