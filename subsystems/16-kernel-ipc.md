# 16 — Kernel & IPC boundary

> Status: skeleton.

## Purpose

Two related-but-distinct features:

1. **libbitcoinkernel** (`src/kernel/`) — an in-progress effort to extract Bitcoin Core's consensus-critical code into a reusable, C-API'd library. Other software can validate blocks/scripts/transactions against the *exact* Core consensus implementation without linking the whole node. For a Lisp reimplementation, this is the **gold-standard oracle**: every validation decision in the Lisp impl can be cross-checked against libbitcoinkernel.

2. **Multiprocess Bitcoin** (`src/ipc/`, `src/interfaces/`) — splitting the monolithic `bitcoind` into separate processes (`bitcoin-node`, `bitcoin-gui`, `bitcoin-wallet`) communicating over Cap'n Proto IPC. This isolates wallet code from node code, allows independent restarts, and is a stepping-stone toward future architectures.

These two are independent: libbitcoinkernel is a library boundary; multiprocess is a process boundary. They share the `interfaces::` abstractions.

## Source roots

### libbitcoinkernel
- `src/kernel/bitcoinkernel.h` / `bitcoinkernel.cpp` — the C API surface.
- `src/kernel/bitcoinkernel_wrapper.h` — C++ RAII helpers around the C API.
- `src/kernel/` (rest) — the C++ types reachable from the kernel: `Chainstate`, `ChainstateManager`, validation, but **not** P2P / RPC / wallet / GUI.
- `src/bitcoin-chainstate.cpp` — a small example consumer.
- `libbitcoinkernel.pc.in` — pkg-config template; installed shared library.

### Multiprocess
- `src/interfaces/` — abstract interfaces (`Node`, `Chain`, `Wallet`, `Handler`, `Mining`, `Ipc`, `Echo`).
- `src/ipc/` — IPC machinery:
  - `capnp/` — `.capnp` schema definitions for each interface.
  - `libmultiprocess/` — vendored upstream (a generic Cap'n Proto-to-C++ bridge).
  - `process.{h,cpp}` — spawn/communicate with child processes.
  - `protocol.h` — protocol wrappers.
  - `interfaces.cpp` — `interfaces::Ipc` implementation.
- `src/bitcoin.cpp` — the dispatcher (`bitcoin -m node ...`).
- `src/init/` — init flavors for monolithic vs multiprocess.
- `doc/multiprocess.md`, `doc/design/multiprocess.md` — docs.

## Consensus-criticality

**libbitcoinkernel**: critical (it *is* the consensus path).
**Multiprocess**: non-critical (just process structure).

## libbitcoinkernel — what's in scope

From `bitcoinkernel.h` documentation, the API exposes:

| Capability | Purpose |
|------------|---------|
| `kernel_context_create` / destroy | Long-lived state container. |
| Chainstate loading | Open block & chainstate DBs. |
| Block validation | Validate a serialized block against the loaded chainstate. |
| Script verification | Run script consensus checks standalone. |
| Block index iteration | Walk known headers. |
| Read block/undo from disk | Access existing data. |
| Notification callbacks | Receive validation events. |

What's **out of scope** for kernel:
- P2P / `net.cpp` / `net_processing.cpp`.
- RPC / REST / ZMQ.
- Wallet.
- Qt GUI.
- Mempool (currently — there's discussion about including it).
- Indexes.

The kernel is designed to be embeddable in non-C++ codebases (Rust bindings exist; Python bindings via cffi are reasonable; **a Common Lisp binding is a perfect fit**).

### API style

C ABI with opaque handles:

```c
kernel_Context* kernel_context_create(const kernel_ContextOptions* opts);
void kernel_context_destroy(kernel_Context*);

kernel_BlockValidationResult kernel_chainstate_manager_process_block(
    kernel_ChainstateManager* chainman,
    const kernel_Block* block);
```

Errors are status codes; output-pointer parameters carry detail.

### Pointer ownership

Documented in the header preamble: pointers returned by `*_create` must be `*_destroy`'d by the user. Pointers passed in are not retained beyond the call.

### Headers stability

Currently **unstable** — breaking changes expected. The header itself notes this. Not yet shipped in releases.

## Multiprocess architecture

```
            +--------------+
            | bitcoin -m   |   (the dispatcher)
            +------+-------+
                   |
        spawns one of:
                   |
   +---------------+----------------+
   |                                |
   v                                v
+----------+                  +-------------+
| bitcoin- |                  | bitcoin-gui |
|   node   | <-- Cap'n Proto--+             |
+----+-----+                  +-------------+
     |
     | spawns:
     v
+--------------+
| bitcoin-     |
|   wallet     |
+--------------+
```

(Today's state: only `bitcoin-node` is wired up as a separate process; wallet and GUI live in the same process for most setups but the infrastructure supports separation.)

### Cap'n Proto

Each `interfaces::` C++ interface has a corresponding `.capnp` schema. `libmultiprocess` generates the boilerplate to:
- Marshal C++ calls into Cap'n Proto messages.
- Send over a Unix-domain socket.
- Unmarshal in the other process.
- Apply to a local impl.

Bidirectional: the node can also call into wallet, e.g. for tx signing.

### Why

Long-term goals:
- Process-level isolation (a buggy wallet doesn't crash the node).
- Independent restarts.
- Future: node and wallet on different machines.
- Memory safety: the wallet process can run with reduced privileges (seccomp, dropped capabilities) without affecting node performance.

## `interfaces::` abstractions

Pin: `src/interfaces/*.h`. Each subsystem has an abstract interface so callers don't see the implementation:

| Interface | Purpose |
|-----------|---------|
| `interfaces::Chain` | Wallet's view of the chain (height, isInMainChain, find ancestor). |
| `interfaces::Node` | UI's view of the node (startShutdown, getNetworkInfo). |
| `interfaces::Wallet` | Node's view of wallets (createTx, etc.). |
| `interfaces::Mining` | Mining-pool tools' view (block templates). |
| `interfaces::Handler` | A subscription that can be cancelled. |
| `interfaces::Init` | Bootstrap factory. |
| `interfaces::Ipc` | IPC plumbing. |

These exist independently of multiprocess: in monolithic mode, the impls are C++ classes in the same process; in multiprocess mode, they're Cap'n Proto proxies.

A Lisp port can mirror this by defining CL protocols for each interface, then implementing them either as direct method calls (in-process) or as RPC proxies (out-of-process).

## libbitcoinkernel as a Lisp validation oracle

This is the highest-leverage cross-check for a Lisp reimplementation.

### Strategy

1. Build libbitcoinkernel as a shared library (`cmake -DBUILD_KERNEL_LIB=ON ...`).
2. Write CFFI bindings for the C API in CL.
3. For every Lisp validation entry point (`check-block`, `connect-block`, `verify-script`), also call libbitcoinkernel with the same inputs.
4. Assert that the results match (including specific error codes for failures).
5. Run this against a wide corpus: synthetic regtest chains, mainnet historical blocks, fuzz-generated inputs.

Any divergence reveals a porting bug in the Lisp impl with the C++ as ground truth.

### Pitfall: side effects

Some kernel APIs mutate state (loading a chainstate, validating a block updates the UTXO DB). The oracle harness needs to either:
- Keep two parallel chainstate dirs (one for Core, one for the Lisp impl), or
- Use libbitcoinkernel in "no-write" mode (script verification, individual `CheckBlock`) and replay blocks separately.

The second is simpler and recommended for early development.

## Invariants & assumptions (from kernel header preamble)

1. **`kernel_context_create` is required** for state-rich operations. Stateless ones (e.g. script verification with caller-supplied PrecomputedTransactionData) can use the static context.
2. **The user owns memory** returned by `*_create` and must `*_destroy` it.
3. **Pointers passed in are not retained** past the call.
4. **Thread safety** is per-context; concurrent calls on the same context require coordination.
5. **Error handling** is via return codes; some functions accept out-params for more detail.

## Historical quirks

- libbitcoinkernel was years in development; the C API only stabilized in a 2024-era PR series. Earlier abstraction efforts (the `interfaces::` layer) predate it and focus more on intra-process abstraction.
- Multiprocess work has been incremental — the dispatcher (`bitcoin -m`), the build options (`-DENABLE_IPC=ON`), Cap'n Proto schemas, libmultiprocess — landed in multiple PR series over several years.
- Currently `bitcoin-gui` and `bitcoin-node` exist as separate multiprocess binaries; `bitcoin-wallet` is closer to a CLI tool but is being wired up.
- The `bitcoin` dispatcher (`src/bitcoin.cpp`) is the longer-term plan: one binary that subsumes `bitcoind`, `bitcoin-cli`, `bitcoin-tx`, `bitcoin-util`, `bitcoin-wallet`, selecting subcommand by argv.

## BIP references

None. These are implementation choices.

## Lisp considerations

- **Use libbitcoinkernel as oracle from day one.** This is the single most valuable testing strategy. Build the kernel; write CFFI bindings (minimal — start with `kernel_block_create`, `kernel_chainstate_manager_process_block`, `kernel_script_verify`); diff every Lisp result against it.
- **Don't try to *be* libbitcoinkernel.** It's a moving target with unstable API. Use it as ground truth, but the Lisp impl is independent.
- **`interfaces::` patterns translate well to CL protocols.** Define `defgeneric chain-tip`, `defgeneric chain-find-block`, etc. Decouple wallet/UI from node internals through these.
- **Multiprocess: defer indefinitely.** Multiprocess solves problems (isolation, restartability) that aren't yet pressing for a port. A single-binary Lisp node is simpler and sufficient.
- **Cap'n Proto** is a great choice if/when multiprocess matters. CL has `cl-capnproto` and similar — workable, though less mature than the C++ bindings.
- **For wallet — out of scope** but worth noting that if it gets in scope, the right path is to define `interfaces::Wallet`-equivalent in CL and not let the wallet code reach into chainstate directly.

## Open questions

- What exact libbitcoinkernel API subset does the Lisp port need for differential testing? Probably: context create/destroy, block parse, full-block validation, script verify with flags, block-index iteration. That's <20 functions.
- Are there breaking-change schedules for the kernel API to worry about? The header says yes ("expect breaking changes"). Strategy: pin to a specific Bitcoin Core SHA for the kernel build; bump deliberately.
- Would the Lisp impl ever *be* a library others depend on? If so, expose a Lisp-flavored "Bitcoin Lisp Kernel" API. Not a milestone-1 concern.
- Multiprocess: probably never in the Lisp port — but if we ever want wallet isolation, define interfaces cleanly now.
