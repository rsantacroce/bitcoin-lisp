# Bitcoin Core — Architecture & Consensus Notes (for a Common Lisp Reimplementation)

This repository holds a per-subsystem architecture decomposition of Bitcoin Core, extracted from the C++ source at `~/projects/bitcoin`, written with two downstream uses in mind:

1. **Reimplementation in Common Lisp (SBCL).** Each doc must contain enough byte-level and algorithmic detail that the subsystem can be re-built in another language without re-reading the C++.
2. **Formal verification of consensus rules.** Each consensus-critical claim is pinned to a source location (`file:line`) and, where applicable, the BIP that introduces it, so the rules can later be lifted into a machine-checkable specification.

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
  16-kernel-ipc.md            libbitcoinkernel boundary, multiprocess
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

## Not in scope

- `src/wallet/` — wallet (keys, descriptors, coin selection, signing UI).
- `src/qt/` — Qt graphical interface.
- `src/bench/`, `src/test/`, `src/wallet/test/` — tests and benchmarks (read them as
  oracle/reference but they are not architecture).
- Vendored libraries (`secp256k1`, `leveldb`, `crc32c`, `minisketch`, `univalue`) — these
  are upstream projects with their own documentation. They appear in this repo only at
  the FFI/boundary level.
