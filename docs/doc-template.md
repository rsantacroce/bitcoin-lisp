# Doc template & conventions

How each `subsystems/NN-*.md` is structured, how source pins are written, and the order in which the docs are produced.

## Skeleton

Every subsystem doc follows the same shape:

```markdown
# NN — Subsystem name

> Status: skeleton.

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

When pinning to Bitcoin Core, use a relative path under `src/` plus a line number:

> `src/validation.cpp:2847` — `ConnectBlock` BIP30 check

If line numbers drift later, the symbol name in the citation makes it grep-able. The upstream SHA the line numbers are valid for is recorded in [`../.upstream-ref`](../.upstream-ref) at the repo root; always reconcile against that SHA — Bitcoin Core master moves.

## Working order

Documents are produced **bottom-up** (01 → 16), with `00-overview.md` revised at the end of each pass. First pass is **skeleton depth** — section headers, key types, source pins, open questions. Later passes deepen each doc to implementation-ready detail.
