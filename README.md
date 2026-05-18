# Bitcoin Core — architecture & consensus notes

A per-subsystem decomposition of Bitcoin Core, written so it can be reimplemented in Common Lisp (SBCL) without re-reading the C++, and so each consensus-critical claim is pinned to a source location (`file:line`) plus its BIP — ready to be lifted into a machine-checkable specification later.

## Layout

```
README.md                      You are here.
.upstream-ref                  Bitcoin Core SHA the source pins are valid for.
docs/
  setup.md                     Install SBCL + Quicklisp + Lem + the C deps; scaffold the impl repo.
  doc-template.md              Skeleton every subsystem doc follows; source-pinning convention.
  scope.md                     Trust boundary, dependencies, testing strategy, what's out of scope.
subsystems/
  00-overview.md               Top-level map; node lifecycle; threads & locks; glossary.
  01-serialization.md          Byte-level encoding, primitives, hashing.
  02-crypto.md                 SHA256/RIPEMD160/ChaCha20, ECDSA, Schnorr, key types.
  03-script.md                 Script interpreter, opcodes, sighash, witness, Taproot.
  04-consensus-rules.md        tx/block consensus checks, BIP activation, sigops.
  05-pow-chain.md              Proof-of-work, retargeting, chain parameters, MTP.
  06-utxo-coinsview.md         CCoinsView hierarchy, Coin record, UTXO-set semantics.
  07-block-storage.md          blk/rev files, LevelDB wrappers, block index, pruning.
  08-validation.md             ConnectBlock/DisconnectBlock, reorg, headers-first.
  09-assumeutxo.md             Snapshot loading, dual-chainstate model.
  10-mempool-policy.md         Mempool, RBF, package relay, standardness.
  11-p2p-transport.md          net.*, addrman, BIP324, Tor/I2P/CJDNS.
  12-p2p-protocol.md           net_processing, compact blocks, headers sync.
  13-indexes.md                txindex, coinstats, blockfilter (BIP157/158).
  14-rpc-rest-zmq.md           JSON-RPC, REST, ZMQ publishers.
  15-node-orchestration.md     init, scheduler, ValidationInterface, shutdown.
  16-kernel-ipc.md             Consensus-boundary design; lessons from Core's kernel extraction.
```

## Where to start

1. [`docs/setup.md`](docs/setup.md) — get a working SBCL + Lem + C-deps environment, then scaffold the sibling implementation repo.
2. [`subsystems/00-overview.md`](subsystems/00-overview.md) — node lifecycle, data path, threads, locks.
3. [`docs/scope.md`](docs/scope.md) — what we (don't) depend on and how we plan to verify.
4. [`docs/doc-template.md`](docs/doc-template.md) — the skeleton every subsystem doc follows; read before adding a new one.
5. [`subsystems/01-serialization.md`](subsystems/01-serialization.md) — bottom of the dependency stack; the right first implementation target.

## Upstream pin

`.upstream-ref` holds the Bitcoin Core SHA the source pins were taken from. Always reconcile against that SHA — Core master moves, line numbers drift, and consensus-adjacent code occasionally changes.

## License

MIT — see [`LICENSE`](LICENSE).
