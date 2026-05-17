# 11 — P2P transport

> Status: skeleton.

## Purpose

The lower half of the peer-to-peer stack: socket I/O, connection management, address book, banning, optional encrypted transport (BIP324), and anonymity overlays (Tor, I2P, CJDNS). Above this layer is `net_processing` (doc 12), which deals with Bitcoin-level messages.

The split: **transport** delivers bytes; **protocol** interprets them. Bitcoin Core mixes some concerns in `CConnman`, but for porting they're worth separating cleanly.

## Source roots

- `src/net.h` / `net.cpp` — `CNode`, `CConnman`, `Transport`, `V1Transport`, `V2Transport`. The big file (~3000 lines).
- `src/netbase.h` / `netbase.cpp` — DNS resolution, socket connect/listen helpers.
- `src/netaddress.h` / `netaddress.cpp` — `CNetAddr`, `CService`, network-type discrimination (IPv4/IPv6/Onion/I2P/CJDNS).
- `src/netgroup.h` / `netgroup.cpp` — ASN-based netgroup mapping for diversity-of-outbound logic.
- `src/addrman.h` / `addrman.cpp` / `addrman_impl.h` — `AddrMan` (the address book; "tried" and "new" tables).
- `src/banman.h` / `banman.cpp` — persistent ban list.
- `src/bip324.h` / `bip324.cpp` — BIP324 v2 encrypted transport handshake & cipher.
- `src/i2p.h` / `i2p.cpp` — I2P SAM bridge.
- `src/torcontrol.h` / `torcontrol.cpp` — Tor ControlPort, ephemeral hidden services.
- `src/mapport.h` / `mapport.cpp` — UPnP/NAT-PMP automatic port forwarding.
- `src/netmessagemaker.h` — outbound message assembly helper.
- `src/protocol.h` / `protocol.cpp` — wire format of `CMessageHeader` and `NetMsgType` constants (shared with doc 12).
- `src/chainparamsseeds.h` — hard-coded IP fallback seeds.

## Consensus-criticality

**Non-critical.** Nothing here touches the validation path. Bad behavior here causes failure to sync, eclipse attacks, or DoS exposure — not chain splits.

## Connection lifecycle

```
1. Outbound:
   CConnman::ThreadOpenConnections picks an address from AddrMan filtered by
       - per-network outbound quota (don't put all peers in one /16 or /32)
       - "tried" / "new" tier preference (BIP155)
       - service flags (NODE_NETWORK, NODE_WITNESS, NODE_COMPACT_FILTERS)
   Open TCP socket
   Create CNode in pre-handshake state
   Schedule a v2 (BIP324) handshake attempt; fall back to v1 if rejected

2. Inbound:
   CConnman::ThreadSocketHandler accept(2)s a new socket
   Apply per-source rate limit (banscore, recent-disconnect)
   Create CNode

3. Both:
   Transport completes; Bitcoin VERSION/VERACK exchange (in net_processing)
   Connection becomes "active"; peer participates in normal message exchange

4. Teardown:
   On error / misbehavior / shutdown:
     PeerManager::FinalizeNode
     CConnman drops CNode, closes socket
```

## `Transport` abstraction

Pin: `class Transport` — `src/net.h:261`. A polymorphic interface over the bytes-on-the-wire encoding.

Two implementations:

### `V1Transport` (`src/net.h:374`)

The original 2009 framing:
```
4 bytes  pchMessageStart (network magic)
12 bytes command name, NUL-padded
4 bytes  payload length (LE uint32)
4 bytes  payload SHA256d checksum (first 4 bytes)
N bytes  payload
```

Max message size: 32 MiB (`MAX_PROTOCOL_MESSAGE_LENGTH`).

### `V2Transport` (BIP324, `src/net.h:456`)

Encrypted, authenticated transport using ChaCha20+Poly1305 (see doc 02). Handshake:

1. Both parties exchange ECDH public keys ("ellswift" encoding: uniformly random-looking 64 bytes).
2. Shared secret derived via ECDH on secp256k1.
3. HKDF-SHA256 to produce session keys (separate send/recv keys).
4. The session opens with a "garbage" prefix of variable length, hashed into the session, used as part of the AAD on subsequent packets — preventing replay across connections.
5. Each packet thereafter:
   - 3-byte length (encrypted under aes-like-ChaCha20 keystream).
   - N-byte payload (ChaCha20-encrypted).
   - 16-byte Poly1305 tag.

Pin: `src/bip324.h`, `src/bip324.cpp`. The handshake design protects against passive observers identifying "this is Bitcoin traffic."

### Detection / fallback

A node trying v2 first sends the ellswift bytes immediately on connection. A v1 peer receiving those bytes interprets them as a (garbage) v1 header that doesn't match `pchMessageStart` and rejects. The v2-attempting peer then opens a *new* connection with v1.

## `CNode`

Per-peer state. Pin: `src/net.h:679`. Holds:

- The `Transport` (v1 or v2).
- Receive buffer, send queue.
- `CService` (remote address).
- `CAddress` (peer's self-advertised reachable address).
- Service flags, version, user agent.
- Stats: bytes sent/received, ping time, last-message time.
- `nMisbehavior` (legacy ban score) and `m_should_discourage` flag.
- Permissions bitset (`-whitelist` / `-permissions`).
- Connection type (see below).

### Connection types (`ConnectionType`)

Defined around `src/net.h`:

| Type | Purpose | Quota |
|------|---------|-------|
| `INBOUND` | They connected to us | up to ~125 |
| `OUTBOUND_FULL_RELAY` | Standard outbound peer | 8 |
| `MANUAL` | User-configured via `-connect` or `-addnode` | unlimited |
| `FEELER` | Probe new addresses for liveness | 1 at a time |
| `BLOCK_RELAY` | Block-only outbound; doesn't relay txs | 2 |
| `ADDR_FETCH` | Connect, ask for addresses, disconnect | bursty |

The mix of types is anti-eclipse: block-relay-only connections continue working even if all your tx-relay peers conspire.

## `CConnman`

Pin: `src/net.h:1070`. Owns all `CNode`s. Provides:

- `OpenNetworkConnection` — initiate outbound.
- `ForNode(NodeId, fn)` — apply fn to a peer.
- `PushMessage(node, msg)` — enqueue outbound.
- `DisconnectNode(NodeId)` / `DisconnectNode(CSubNet)`.
- `GetAddresses(...)` — for `getaddr` response.

Threads owned:
- **`ThreadSocketHandler`** — select/poll loop, dispatches reads/writes.
- **`ThreadOpenConnections`** — picks addresses and opens outbound.
- **`ThreadOpenAddedConnections`** — handles `-addnode` peers.
- **`ThreadDNSAddressSeed`** — bootstraps from DNS seeds when AddrMan is empty.
- **`ThreadMessageHandler`** — invoked into by `PeerManager`; not strictly owned by `CConnman` but tightly coupled.

## `AddrMan` — the address book

Pin: `src/addrman.h`. Stores known peer addresses with a freshness/quality model.

Two tables:
- **`new`** — recently-heard-of addresses, not yet successfully connected.
- **`tried`** — addresses we've successfully connected to.

Each address has a "bucket" derived from:
- Source peer's network group (so a single peer can't fill our table).
- Address's own network group.
- A salt randomized per-instance.

Pin: `BIP155` ("addrv2") for the modern serialization with non-IPv4/IPv6 networks.

Eviction: when a bucket fills, a random member is dropped. "Terrible" addresses (long since unreachable) are dropped preferentially.

Persistence: `peers.dat` and `anchors.dat`.

## `BanMan`

Pin: `src/banman.h:63`. Two lists:
- **Manually banned subnets** (`setban` RPC, persistent in `banlist.json`).
- **Discouraged peers** (in-memory only; rolling bloom filter of misbehaving peers).

A discouraged peer can still connect if explicitly added; the discouragement causes the node to prefer dropping that peer when an inbound slot is needed.

## `NetGroupManager`

Pin: `src/netgroup.h:17`. Maps an IP address to an "ASN-based netgroup" using an asmap file (`asmap.dat`). Used by `AddrMan` bucket selection and by outbound diversity (don't give all outbound slots to one ASN).

## Tor / I2P / CJDNS support

- **Tor**: Bitcoin Core connects to a local Tor SOCKS proxy and (optionally) registers an ephemeral v3 hidden service via `torcontrol`. Onion addresses look like `*.onion`; the address-book handles them as a separate network.
- **I2P**: Communicates with a local I2P router via the SAM protocol (`src/i2p.cpp`).
- **CJDNS**: IPv6 routing inside the CJDNS overlay; treated as a separate network for AddrMan bucketing.

## Eviction logic (anti-eclipse)

When the inbound connection count exceeds the limit, `CConnman` picks a connection to evict. The choice prefers connections to peers that:
- Haven't sent us a block recently.
- Are not on a slow ping time.
- Are not in a unique network group (preserve diversity).

Pin: `CConnman::AttemptToEvictConnection`.

## Invariants & assumptions

1. **`Transport` is bidirectional but `CNode` has independent send/receive buffers.** Receive parsing produces complete messages; send queue handles backpressure.
2. **Outbound connection set never exceeds quotas.** Quotas defend against rogue config (`-maxconnections=10000`).
3. **`AddrMan` randomness is seeded per-instance**; two nodes starting from the same `peers.dat` will diverge on bucket assignments after one save cycle.
4. **No PII leakage**: `peers.dat` does not store our own IP; ban list does not get sent to peers.
5. **`pchMessageStart` mismatch on v1** = drop the connection immediately. Useful as a wrong-network check.

## Historical quirks

- **Pre-BIP324**, all P2P traffic was plaintext (and identifiable by the network-magic prefix). BIP324 makes traffic look like random bytes to a passive observer; identifies as "Bitcoin" only after the handshake completes.
- **`addrv2`** (BIP155) added support for Tor v3 + I2P addresses; old `addr` messages only carry IPv4/IPv6.
- **`asmap`** is shipped optionally by node operators; default is to bucket by /16 (IPv4) or /32 (IPv6), which the asmap variant outperforms.
- **`ThreadSocketHandler` historically used `select(2)`** which has limits around 1024 fds on some systems. Modern code uses `poll(2)`.

## BIP references

| Subject | BIP |
|---------|-----|
| BIP324 v2 transport encryption | BIP324 |
| `addrv2` | BIP155 |
| (none for raw P2P) | — |

## Lisp considerations

- **Skip BIP324 in milestone 1.** Connect v1 only; you can still talk to every Bitcoin Core node and most others. Add v2 after the protocol layer (doc 12) works.
- **Sockets in SBCL.** `usocket` is portable and works fine for blocking I/O. For high concurrency, `sb-bsd-sockets` + IO multiplexing via `iolib` is preferable. Connection counts of <200 are not stressful.
- **`AddrMan` is non-trivial.** A first pass: a simple list of (address, last-seen) tuples, persisted as text. Bucket-based addrman comes after the protocol works end-to-end.
- **Banman**: a hash set of subnets, persisted in JSON. Bloom filter only matters at scale.
- **Tor/I2P/CJDNS**: defer.
- **`CConnman` doesn't translate one-to-one.** Consider building the Lisp port around an actor that owns sockets + queues, with one task per peer. Saves on locking.
- **`netmessagemaker.h`** is a builder pattern; in CL just a function `(make-message :verack)` etc.

## Open questions

- Do we connect to mainnet from the Lisp impl during dev, or only regtest? Regtest is dramatically simpler (no NAT, no Tor, controlled peers). Recommendation: regtest until the protocol layer is solid.
- Whether to support seed DNS at all in milestone 1. Hard-coded `-connect=127.0.0.1` to a local Core suffices for development.
- Single-thread-per-peer (actor) vs single-thread-for-all (poll loop). Actors are easier in CL with `bordeaux-threads`; poll loops are more efficient. Probably actors at first.
