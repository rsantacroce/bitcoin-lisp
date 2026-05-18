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

## Algorithms (Lisp pseudocode)

### V1 message framing — read loop

```lisp
(defun read-v1-message (peer)
  "Read one P2P message from PEER's V1 stream. Returns
   (VALUES COMMAND PAYLOAD) or signals a transport error."
  (let* ((magic (read-bytes peer 4)))
    (unless (equalp magic (peer-network-magic peer))
      (error 'wrong-network :got magic :expected (peer-network-magic peer))))
  (let* ((command (read-fixed-string peer 12 :nul-padded t))
         (payload-len (read-le-uint32 peer))
         (checksum (read-bytes peer 4)))
    (when (> payload-len +max-protocol-message-length+)
      (error 'oversized-message :len payload-len))
    (let* ((payload (read-bytes peer payload-len))
           (actual-checksum (subseq (sha256d payload) 0 4)))
      (unless (equalp checksum actual-checksum)
        (error 'bad-checksum :command command))
      (values command payload))))

(defun write-v1-message (peer command payload)
  (write-bytes peer (peer-network-magic peer))
  (write-fixed-string peer command 12 :nul-padded t)
  (write-le-uint32 peer (length payload))
  (write-bytes peer (subseq (sha256d payload) 0 4))
  (write-bytes peer payload))
```

### V2 (BIP324) handshake

```lisp
(defun perform-v2-handshake (peer outbound-p)
  "BIP324 v2 transport handshake. Returns a session structure with the
   four keys derived (send-cipher, recv-cipher, send-auth, recv-auth)."
  ;; 1) Generate ephemeral keypair.
  (let* ((priv (random-secret-key 32))
         (pub  (secp256k1-ec-pubkey-create priv))
         (our-ellswift (secp256k1-ellswift-encode pub)))
    ;; 2) Optionally send a random "garbage" prefix (1..4095 bytes) to
    ;;    further obscure traffic patterns.
    (let* ((garbage-len (random-integer 0 4096))
           (garbage (random-bytes garbage-len)))
      (write-bytes peer our-ellswift)
      (write-bytes peer garbage)
      ;; 3) Read peer's ellswift + garbage.
      (let* ((their-ellswift (read-bytes peer 64))
             ;; Decoding ellswift to a pubkey is via secp256k1_ellswift_decode.
             (their-pubkey (secp256k1-ellswift-decode their-ellswift))
             (shared-x (secp256k1-ecdh priv their-pubkey
                                        :hashfn :x-only))
             ;; HKDF: extract + expand with deterministic salts.
             (initial-salt
               (concatenate 'octet-vector
                            (if outbound-p our-ellswift their-ellswift)
                            (if outbound-p their-ellswift our-ellswift)))
             (prk (hkdf-extract initial-salt shared-x))
             (send-cipher-key (hkdf-expand prk "initiator_F" 32))
             (recv-cipher-key (hkdf-expand prk "responder_F" 32))
             (send-auth-key   (hkdf-expand prk "initiator_V" 32))
             (recv-auth-key   (hkdf-expand prk "responder_V" 32))
             ;; Garbage commitment: hash the garbage to prevent injection.
             (garbage-commit  (sha256 (concatenate 'octet-vector
                                                   garbage shared-x))))
        (write-bytes peer garbage-commit)
        ;; Read peer's commitment (verify it matches their garbage when we
        ;; finally know it from the first ciphertext frame).
        (make-v2-session :send-cipher-key send-cipher-key
                         :recv-cipher-key recv-cipher-key
                         :send-auth-key send-auth-key
                         :recv-auth-key recv-auth-key
                         ;; ...
                         )))))
```

Note: the actual handshake details (specifically the garbage commitment, the version packet, the encoding of swap-direction-on-rekey) are subtle; refer to BIP324 directly and verify against `src/test/data/bip324_*.json` vectors.

### V2 packet read/write

```lisp
(defun read-v2-packet (peer)
  "Read one encrypted packet from a V2 session."
  (let* ((session (peer-session peer))
         ;; The 3-byte length is encrypted with the cipher keystream; decrypt to learn length.
         (enc-len-bytes (read-bytes peer 3))
         (len (chacha20-decrypt-length-bytes
                (v2-session-recv-cipher-key session)
                enc-len-bytes
                (v2-session-recv-counter session))))
    (when (> len +max-packet-length+)
      (error 'v2-packet-oversize))
    (let* ((ciphertext (read-bytes peer len))
           (tag (read-bytes peer 16))
           (plaintext (chacha20-poly1305-decrypt
                        (v2-session-recv-auth-key session)
                        ciphertext tag
                        (v2-session-recv-aad session))))
      (incf (v2-session-recv-counter session))
      plaintext)))
```

### AddrMan bucket math

```lisp
(defun addrman-bucket-new (addr source &key (asmap nil) salt)
  "Assign ADDR to a 'new' bucket based on ADDR's group and SOURCE's group.
   Returns a bucket index in [0, +new-bucket-count+)."
  (let* ((addr-group (address-group addr asmap))
         (src-group  (address-group source asmap))
         (h1 (sha256d (concatenate 'octet-vector
                                   salt addr-group src-group)))
         (h2 (uint64-from-le (subseq h1 0 8))))
    (mod h2 +new-bucket-count+)))

(defun addrman-bucket-tried (addr &key (asmap nil) salt)
  "Tried-bucket assignment depends only on ADDR's own group."
  (let* ((addr-group (address-group addr asmap))
         (h (sha256d (concatenate 'octet-vector
                                  salt
                                  (serialize-address addr)
                                  addr-group)))
         (n (uint64-from-le (subseq h 0 8))))
    (mod n +tried-bucket-count+)))

(defun addrman-bucket-position (addr bucket-index salt)
  "Within a bucket, position is determined by ADDR + bucket + salt."
  (mod (uint64-from-le (subseq (sha256d (concatenate 'octet-vector
                                                      salt
                                                      (serialize-address addr)
                                                      (uint64-to-le bucket-index)))
                                 0 8))
       +bucket-size+))
```

### Connection eviction selection

```lisp
(defun attempt-to-evict-connection (connman)
  "Pick the inbound connection most worth evicting. Preserve:
   - Recent block senders.
   - Best latency.
   - Network-group diversity."
  (let* ((candidates (inbound-peers connman))
         ;; Step 1: protect peers that recently delivered a block.
         (after-block-protect
           (drop-best-by candidates #'peer-last-block-time
                         :keep +protect-peers-block+))
         ;; Step 2: protect best 4 by min-ping-time.
         (after-ping-protect
           (drop-best-by after-block-protect
                         (lambda (p) (- (peer-min-ping-time p)))
                         :keep +protect-peers-ping+))
         ;; Step 3: protect one representative from each network group.
         (after-group-protect
           (let ((per-group (make-hash-table :test 'equalp))
                 (remaining '()))
             (dolist (p after-ping-protect)
               (let ((g (peer-network-group p)))
                 (unless (gethash g per-group)
                   (setf (gethash g per-group) t)
                   (push p remaining))))
             (set-difference after-ping-protect remaining))))
    ;; Step 4: from what remains, pick by lowest "score" (combination of
    ;; recent-block-receipt, ping time, ban score).
    (when after-group-protect
      (first (sort after-group-protect #'< :key #'peer-eviction-score)))))
```

## Edge cases (explicit enumeration)

1. **V1 message with wrong magic bytes**: drop the connection immediately. Common cause: peer is on a different network (mainnet vs testnet).
2. **V1 message with payload length > `MAX_PROTOCOL_MESSAGE_LENGTH`**: drop with `MaybeMisbehaving`.
3. **V1 checksum mismatch**: drop. Usually indicates an MITM or a buggy peer.
4. **V2 garbage prefix > 4095 bytes**: drop. Hard upper bound.
5. **V2 ECDH shared point at infinity**: extremely unlikely but possible — drop on detection.
6. **V2 session-key reuse across rekeys**: BIP324 specifies a deterministic rekey schedule. Don't reuse keys.
7. **A peer connecting to itself**: detected via the `nNonce` in the `version` message. Drop, don't process VERACK.
8. **Multiple inbound from the same IP**: throttle. Bitcoin Core allows configurable per-address limits.
9. **Tor v3 onion addresses**: 32-byte ed25519 pubkey + 2-byte version + 1-byte checksum. AddrMan handles them as a separate network for bucket math.
10. **I2P addresses**: 256-byte b32-encoded "destination". Bucket math treats the whole network as one group (no useful sub-grouping).
11. **Self-IP not advertised on Tor**: privacy concern; never put our public IP in `addr_me` on a Tor connection.
12. **`-connect=<host>` mode**: outbound-only, no DNS seeds, no peer discovery. The Lisp impl should support this; it's how dev connects to a known local Core.
13. **Manual disconnect mid-handshake**: a peer that fails to send VERSION within ~60s is dropped.
14. **`MAX_OUTBOUND_FULL_RELAY = 8`** outbound peers. The Lisp impl must enforce this; opening more is a DoS amplifier.
15. **`-permissions=noban@127.0.0.1`** (etc.): per-source permission flags. Useful for trusted local connections (your own miner).

## Test corpus

| Source | What |
|--------|------|
| `src/test/data/bip324_*.json` | V2 handshake test vectors. |
| Live regtest pair-up | Run two nodes (one Lisp, one Core) configured to `-connect` each other; assert handshake completes; assert headers/blocks flow. |
| Wrong-network test | Try V1 connect with `mainnet` magic to a `testnet` node; expect immediate disconnect. |
| AddrMan determinism | Given a fixed salt and the same address inputs, bucket placement is reproducible. |
| Eviction unit test | Simulate 125 inbound, force eviction, assert the protected peers (recent block, lowest ping, unique group) survive. |
| Property test | Round-trip a `CAddress` via `addrv2` serialize/deserialize for IPv4/IPv6/Tor/I2P/CJDNS variants. |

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
