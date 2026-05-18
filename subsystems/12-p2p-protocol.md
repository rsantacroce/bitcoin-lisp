# 12 — P2P protocol

> Status: skeleton.

## Purpose

The Bitcoin application protocol that runs over the transport (doc 11). Defines the message vocabulary (`version`, `verack`, `inv`, `getdata`, `headers`, `block`, `tx`, `cmpctblock`, …), the version handshake, headers-first IBD orchestration, compact-block relay (BIP152), and the anti-DoS state per peer.

## Source roots

- `src/net_processing.h` / `net_processing.cpp` — `PeerManager`, the message dispatcher; `Peer` (per-peer protocol state); orphan tx pool; tx-request scheduler.
- `src/protocol.h` / `protocol.cpp` — `NetMsgType` constants, `CMessageHeader`, `CAddress`, `CInv`.
- `src/headerssync.h` / `headerssync.cpp` — anti-DoS during header download.
- `src/blockencodings.h` / `blockencodings.cpp` — BIP152 compact blocks (`CBlockHeaderAndShortTxIDs`, `BlockTransactionsRequest`, `BlockTransactions`, `PartiallyDownloadedBlock`).
- `src/txrequest.h` / `txrequest.cpp` — `TxRequestTracker` (which peer to ask for a missing tx, with timeouts).
- `src/private_broadcast.h` / `private_broadcast.cpp` — submit-local-tx through Tor.
- `src/util/check.h`, `src/util/time.h` — common utility.

## Consensus-criticality

**Non-critical.** Protocol bugs cause failure to download / propagate, not consensus violation. But: aggressive misbehavior can trigger the validation layer (e.g. sending a chain of low-work headers that gets rejected).

## The message header

`CMessageHeader` (`src/protocol.h`):

```
4 bytes  pchMessageStart (network magic, same as block files)
12 bytes command name (NUL-padded ASCII)
4 bytes  payload length (LE uint32, ≤ 32 MiB)
4 bytes  payload SHA256d checksum (first 4 bytes)
N bytes  payload
```

In V2 transport (BIP324), the framing is different — the command name is encoded in 1 or 13 bytes and there's no checksum (the AEAD provides authentication).

## Message catalog

Pin: `NetMsgType` constants — `src/protocol.h:271+`. Grouped:

### Handshake
- `version`, `verack` — initial exchange.
- `wtxidrelay` — opt into BIP339 wtxid-based tx relay.
- `sendaddrv2` — opt into BIP155 `addrv2` format.
- `sendheaders` — request headers (not inv) for new blocks.
- `sendcmpct` — opt into BIP152 compact blocks.
- `feefilter` — share min-relay feerate (don't bother sending me txs below this).
- `sendtxrcncl` — opt into Erlay tx reconciliation (BIP330; not yet active).

### Block & header sync
- `getheaders` / `headers` — request and response for header chain.
- `getblocks` / `inv` — legacy block-locator (mostly superseded by headers-first).
- `getdata` / `block` — fetch a full block.
- `cmpctblock`, `getblocktxn`, `blocktxn` — BIP152 compact block.

### Transaction relay
- `inv` (tx) / `getdata` (tx) / `tx` — pull-based tx relay.
- `notfound` — peer doesn't have the requested item.
- `mempool` — request peer's mempool inv.

### Address gossip
- `addr` / `addrv2` (BIP155) — peer addresses.
- `getaddr` — solicit addresses.

### Liveness
- `ping` / `pong` — heartbeat & RTT measurement.

### Filter/BIP157 (light client support)
- `getcfilters` / `cfilter` / `getcfheaders` / `cfheaders` / `getcfcheckpt` / `cfcheckpt` (BIP157/158, see doc 13).

### Legacy bloom filter (BIP37)
- `filterload`, `filteradd`, `filterclear`, `merkleblock` — superseded; only some peers support.

## Version handshake

```
A → B: version {nVersion, services, nTime, addrYou, addrMe, nNonce, userAgent, startHeight, relay}
B → A: version
B → A: verack
A → B: verack
(post-VERACK opt-ins):
... wtxidrelay, sendaddrv2, sendheaders, sendcmpct, feefilter ...
```

After verack, a "version handshake done" flag is set on `CNode`. Most other messages are only valid after.

The `nNonce` in `version` is a random number used to detect self-connections (a peer's nonce in our outbound matches our own nonce → we're connected to ourselves, disconnect).

## `PeerManager` and `Peer`

Pin: `class PeerManager` — `src/net_processing.h:76`. The brain of the protocol layer. Inherits both `CValidationInterface` (so it reacts to block/tx events) and `NetEventsInterface` (so `CConnman` calls it on receive).

For each connected peer, a `Peer` struct (in `net_processing.cpp`) holds:
- Version handshake state.
- Opt-in flags (compact blocks, wtxidrelay, sendheaders, etc.).
- Block download state (which blocks we're requesting from this peer).
- Tx download state (which tx invs we've asked for).
- Orphan tx tracker.
- Misbehavior score and discouragement flag.

Methods:
- `ProcessMessages(node)` — dispatch one or more queued messages.
- `SendMessages(node)` — drain outbound state into messages.

Both are invoked from `ThreadMessageHandler` in a loop.

## Headers-first IBD

The modern sync pattern:

1. On verack with a peer that has more chainwork than us, send `getheaders(locator, 0)`.
2. Receive `headers` (up to `MAX_HEADERS_RESULTS = 2000`; `src/net_processing.h:50`).
3. If headers form a valid extension of our header chain (`ProcessNewBlockHeaders`), accept and continue.
4. If they don't form a full extension (still > 0 received), the peer has more — send another `getheaders` for the next batch.
5. Once headers reach the chain tip:
   - Identify which blocks we need (we have headers but not bodies for blocks beyond our chain tip).
   - Distribute requests across peers in parallel via `getdata` (`block` items).
   - Validate received blocks via `ProcessNewBlock`.

### Anti-DoS for header floods — `HeadersSyncState`

Pin: `src/headerssync.h:102`. Two-phase:

1. **Phase PRESYNC**: don't store headers persistently; just accumulate work and remember commitments (hashes of every Nth header).
2. **Decision**: if total work < `nMinimumChainWork`, drop the peer.
3. **Phase REDOWNLOAD**: re-fetch the same headers, cross-check against commitments, and now store them in the block-index.

This forces an attacker to mine ≥ `nMinimumChainWork` to make a node spend memory on header storage.

### `getheaders` locator

A `CBlockLocator` is a list of block hashes, exponentially spaced (most recent, then every 2nd, 4th, …, then genesis). Lets the peer find the "deepest common ancestor" with O(log N) hash lookups.

## Block download

`net_processing` tracks `vBlockInFlight` per peer. Constraints:
- Per-peer in-flight cap (`MAX_BLOCKS_IN_TRANSIT_PER_PEER = 16`).
- Per-block one-peer-at-a-time (no duplicate downloads).
- Timeout if a peer is slow; reassign to another peer.

After receiving the block, `ProcessNewBlock` (doc 08) is called.

## Compact blocks (BIP152)

Sending a full block on relay is expensive (1-4 MB). Compact blocks shrink to ~20 KB:

1. New block found by miner. Peer A relays `cmpctblock` to B: header + short tx IDs + a few "prefilled" txs (typically the coinbase).
2. B reconstructs the block by looking up each short ID in its mempool.
3. If any tx is missing: B sends `getblocktxn` with the missing indices; A replies with `blocktxn` containing those txs.

`short tx ID` = a 48-bit SipHash of the wtxid, keyed by `SHA256(block_header || nonce)`. Pin: `src/blockencodings.h:90`.

`PartiallyDownloadedBlock` (`src/blockencodings.h:133`) holds reconstruction state. Successful reconstruction is fed back into `ProcessNewBlock`.

### High-bandwidth vs low-bandwidth mode

`sendcmpct` carries a flag:
- Mode 1 (high-bandwidth): peer pushes `cmpctblock` for every new block immediately.
- Mode 0 (low-bandwidth): peer announces with `headers`/`inv` first, recipient asks via `getdata`.

Each peer can have up to 3 high-bandwidth-mode senders selected.

## Tx relay

### Inv-based

```
Peer A has tx T:
  A → B: inv {MSG_WTX, wtxid_T}
  B: do I have this? (check mempool, recently-rejected cache, etc.)
  if no: B → A: getdata {MSG_WTX, wtxid_T}
  A → B: tx T
```

The recipient asks `MempoolAccept` (doc 10); on success, it announces to other peers (excluding the source).

### wtxid-relay (BIP339)

Pre-BIP339, txs were announced by txid. With wtxid-relay (opt-in via `wtxidrelay` message), txs are announced by wtxid — which disambiguates witness-malleated txs. Avoids redundant relay of the same logical tx with a different witness.

### `TxRequestTracker`

Pin: `src/txrequest.h`. Tracks "we want tx X from peer Y, give up after T seconds and ask peer Z." A scheduler keyed by tx-id with peer fallback. Avoids redundant `getdata`s when multiple peers announce the same tx simultaneously.

### Orphan handling

A received tx whose inputs reference unknown txids is an "orphan". Bitcoin Core holds a small pool (`m_orphanage`) of orphans for a limited time. When a parent appears (in a block or as a separate tx), orphans are reconsidered.

## Tx push (post-version) discipline

To prevent passive observers from tracking a tx originating at a particular IP, Bitcoin Core implements **trickling**:
- Outbound tx announcements are delayed by a per-peer Poisson schedule (mean ~2s outbound, ~5s inbound).
- Combined with random ordering, this obscures origin.

`private_broadcast.cpp` (`src/private_broadcast.h`) extends this: a node can submit-and-relay a tx through a separate Tor-only connection set without tying it to its public identity.

## Address gossip

- New peers learn addresses from `addr`/`addrv2` messages.
- A peer sending an `addr` message with > 1 address is presumed to be gossiping (vs sharing self).
- A node only gossips its own self-address (a "self-announce") periodically and only to "anchor" peers.

## Anti-DoS / misbehavior scoring

`Peer::Misbehaving(score)` — accumulator. Various protocol violations (bad PoW header, invalid checksum, oversized message) add to the score; above 100, the peer is discouraged (= preferred for eviction).

Pin: search `Misbehaving` in `src/net_processing.cpp` for the catalogue of scores.

## Algorithms (Lisp pseudocode)

### Version handshake — outbound side

```lisp
(defun perform-version-handshake-outbound (peer chainman)
  "Send VERSION, wait for VERSION+VERACK, send VERACK, then send opt-ins."
  ;; 1) Send our VERSION.
  (write-message peer "version"
                 (serialize-version-message
                   :version +protocol-version+
                   :services (our-services)
                   :timestamp (current-unix-time)
                   :addr-you (peer-address peer)
                   :addr-me (zero-address)
                   :nonce (random-uint64)
                   :user-agent +our-user-agent+
                   :start-height (chain-tip-height chainman)
                   :relay-txs t))
  ;; 2) Read peer VERSION (or drop on timeout).
  (let ((msg (read-message peer :timeout 60)))
    (unless (string= (msg-command msg) "version")
      (error 'protocol-violation :got (msg-command msg)))
    (process-version-message peer (msg-payload msg)))
  ;; 3) Self-connection check.
  (when (= (peer-self-nonce peer) (our-nonce))
    (drop-peer peer :self-connection))
  ;; 4) Send VERACK.
  (write-message peer "verack" #())
  ;; 5) Receive VERACK.
  (let ((msg (read-message peer :timeout 60)))
    (unless (string= (msg-command msg) "verack")
      (error 'protocol-violation :got (msg-command msg))))
  ;; 6) Send opt-ins (order-sensitive, post-VERACK).
  (write-message peer "wtxidrelay"   #())
  (write-message peer "sendaddrv2"   #())
  (write-message peer "sendheaders"  #())
  (write-message peer "sendcmpct"    (serialize-sendcmpct :high-bandwidth t :version 2))
  (write-message peer "feefilter"    (serialize-feefilter (our-min-relay-feerate)))
  (setf (peer-handshake-complete-p peer) t))
```

### `process-messages` dispatch

```lisp
(defun process-messages (peer state)
  "Drain one or more queued messages from PEER and dispatch."
  (loop while (peer-recv-buffer-nonempty-p peer)
        for msg = (read-message peer)
        do (handler-case
               (case (intern (msg-command msg) :keyword)
                 (:|version|      (handle-version peer state msg))
                 (:|verack|       (handle-verack peer state))
                 (:|inv|          (handle-inv peer state msg))
                 (:|getdata|      (handle-getdata peer state msg))
                 (:|headers|      (handle-headers peer state msg))
                 (:|block|        (handle-block peer state msg))
                 (:|tx|           (handle-tx peer state msg))
                 (:|cmpctblock|   (handle-cmpctblock peer state msg))
                 (:|getblocktxn|  (handle-getblocktxn peer state msg))
                 (:|blocktxn|     (handle-blocktxn peer state msg))
                 (:|getheaders|   (handle-getheaders peer state msg))
                 (:|getaddr|      (handle-getaddr peer state))
                 (:|addr|         (handle-addr peer state msg))
                 (:|addrv2|       (handle-addrv2 peer state msg))
                 (:|ping|         (handle-ping peer state msg))
                 (:|pong|         (handle-pong peer state msg))
                 (:|sendheaders|  (setf (peer-prefers-headers-p peer) t))
                 (:|sendcmpct|    (handle-sendcmpct peer state msg))
                 (:|feefilter|    (handle-feefilter peer state msg))
                 (:|wtxidrelay|   (setf (peer-wtxid-relay-p peer) t))
                 (:|sendaddrv2|   (setf (peer-addrv2-p peer) t))
                 (:|notfound|     (handle-notfound peer state msg))
                 (:|mempool|      (handle-mempool peer state))
                 ;; Filter / BIP157 messages
                 (:|getcfilters|  (handle-getcfilters peer state msg))
                 ;; ... etc
                 (t (peer-misbehave peer 10 :unknown-message)))
             (protocol-violation (e)
               (peer-misbehave peer (violation-score e) (violation-reason e))))))
```

### Headers-first IBD orchestration

```lisp
(defun maybe-pull-headers (peer state)
  "If PEER advertised higher chainwork than our tip, request more headers."
  (when (and (peer-handshake-complete-p peer)
             (> (peer-start-height peer)
                (chain-tip-height (state-chainman state)))
             (< (- (current-time)
                   (peer-last-getheaders-time peer))
                +getheaders-retry-interval+))
    (write-message peer "getheaders"
                   (serialize-getheaders
                     :locator (block-locator (state-chain state))
                     :stop-hash (zero-uint256)))
    (setf (peer-last-getheaders-time peer) (current-time))))

(defun handle-headers (peer state msg)
  (let ((headers (deserialize-headers-vector (msg-payload msg))))
    (when (> (length headers) +max-headers-results+)
      (return-from handle-headers (peer-misbehave peer 20 :too-many-headers)))
    ;; Use the two-phase headers-sync state machine.
    (let ((sync-state (or (peer-headers-sync-state peer)
                          (setf (peer-headers-sync-state peer)
                                (make-headers-sync-state :peer-id (peer-id peer))))))
      (case (process-headers sync-state headers (state-params state))
        (:fail (drop-peer peer :insufficient-headers-work))
        (:need-more (maybe-pull-headers peer state))
        (:enough    ; switch to redownload phase
         (maybe-pull-headers peer state))
        (:done      ; persist headers, start block download
         (process-new-block-headers (state-chainman state) headers
                                    :min-pow-checked t)
         (maybe-request-blocks peer state))))))
```

### Block-download scheduling

```lisp
(defparameter +max-blocks-in-transit-per-peer+ 16)

(defun maybe-request-blocks (peer state)
  "Identify blocks we need (have headers, lack body, no other peer fetching),
   request from PEER up to the per-peer in-flight cap."
  (let* ((in-flight (peer-blocks-in-flight peer))
         (budget    (- +max-blocks-in-transit-per-peer+ (length in-flight)))
         (want      (blocks-to-download (state-chainman state)
                                         (peer-best-known-block peer)
                                         :limit budget
                                         :exclude-from-flight (state-block-flight-map state))))
    (when want
      (let ((items (mapcar (lambda (h) (make-inv :type :msg-block :hash h))
                           want)))
        (write-message peer "getdata" (serialize-inv-vector items))
        (dolist (h want)
          (push (cons h (current-time)) (peer-blocks-in-flight peer))
          (setf (gethash h (state-block-flight-map state)) peer))))))
```

### Compact block reconstruction (BIP152)

```lisp
(defun reconstruct-compact-block (cmpctblock mempool prefilled)
  "Build a full block from a CBlockHeaderAndShortTxIDs. Returns either
   (VALUES :ok block) or (VALUES :missing indices) where INDICES are the
   tx positions we still need."
  (let* ((header (cmpctblock-header cmpctblock))
         (nonce  (cmpctblock-nonce cmpctblock))
         (siphash-key (compute-short-id-key header nonce))
         (n-txs  (cmpctblock-total-txs cmpctblock))
         (block-txs (make-array n-txs :initial-element nil))
         ;; Build a (short-id -> mempool-tx) index from our mempool.
         (mempool-by-id (make-hash-table)))
    (dolist (tx (mempool-snapshot mempool))
      (setf (gethash (siphash siphash-key (compute-wtxid tx))
                     mempool-by-id)
            tx))
    ;; Place prefilled txs first.
    (dolist (pf prefilled)
      (setf (aref block-txs (prefilled-index pf)) (prefilled-tx pf)))
    ;; Match short IDs to mempool.
    (let ((sids (cmpctblock-short-ids cmpctblock))
          (sid-index 0)
          (missing '()))
      (loop for i from 0 below n-txs do
        (when (null (aref block-txs i))
          (let ((tx (gethash (elt sids sid-index) mempool-by-id)))
            (incf sid-index)
            (if tx
                (setf (aref block-txs i) tx)
                (push i missing)))))
      (cond
        ((null missing)
         (values :ok (make-block :header header :txs (coerce block-txs 'list))))
        (t (values :missing (nreverse missing)))))))

(defun compute-short-id-key (header nonce)
  "BIP152: key = first 16 bytes of SHA256(header || nonce)."
  (subseq (sha256 (concatenate 'octet-vector
                                 (serialize-block-header header)
                                 (le-uint64 nonce)))
            0 16))
```

### `tx-request-tracker`

```lisp
(defstruct tx-request-state
  (announcements (make-hash-table :test 'equalp))    ; wtxid → list of (peer, time)
  (in-flight     (make-hash-table :test 'equalp)))    ; wtxid → (peer, expiry)

(defun on-inv-received (state peer wtxid)
  "Record that PEER announced WTXID."
  (push (cons peer (current-time))
        (gethash wtxid (tx-request-state-announcements state))))

(defun tick-tx-requests (state)
  "Periodically: time out in-flight requests, send getdata for ready announcements."
  ;; Time out.
  (maphash (lambda (wtxid (peer . expiry))
             (when (>= (current-time) expiry)
               (remhash wtxid (tx-request-state-in-flight state))))
           (tx-request-state-in-flight state))
  ;; Issue new requests.
  (maphash (lambda (wtxid announcements)
             (unless (gethash wtxid (tx-request-state-in-flight state))
               (let ((peer (pick-best-peer announcements)))
                 (when peer
                   (request-tx peer wtxid)
                   (setf (gethash wtxid (tx-request-state-in-flight state))
                         (cons peer
                               (+ (current-time) +tx-request-timeout+)))))))
           (tx-request-state-announcements state)))
```

## Edge cases (explicit enumeration)

1. **VERACK received before VERSION**: protocol violation, drop.
2. **Two VERSIONs from one peer**: drop.
3. **`nVersion < MIN_PEER_PROTO_VERSION`**: drop (too old to be useful).
4. **`addr` message with > 1000 addresses**: drop with misbehave score (anti-spam).
5. **`headers` message with > 2000 headers**: drop with misbehave score.
6. **A peer announces a wtxid we already have**: silently ignore the inv (don't request).
7. **A peer fails to deliver a requested tx within timeout**: re-request from a different announcing peer.
8. **`mempool` request before BIP37 setup**: rejected (we don't serve bloom filters by default).
9. **`getheaders` for an unknown locator**: respond with as many headers as we have starting from genesis. Standard locator-mismatch recovery.
10. **Compact-block reconstruction fails (missing tx)**: send `getblocktxn` for the missing indices; expect `blocktxn` with the txs.
11. **Compact-block fingerprint collision (two txs hash to the same short ID in the same block)**: extremely rare (48-bit ID space) but possible; treat as reconstruction failure and request full block.
12. **`feefilter` from a peer**: stop announcing txs below the indicated rate to that peer. Advisory; we still validate.
13. **Trickling delay distribution**: outbound INV announcements use a per-peer Poisson with mean ~2s; inbound ~5s. Don't make the delay zero — that leaks tx origin to a network observer.
14. **Self-announce** (sending our own `addr` to peers): rate-limited to once a day per peer.
15. **A peer that asks for the same block twice in quick succession**: serve it both times (idempotent); don't penalize.

## Test corpus

| Source | What |
|--------|------|
| Functional tests `feature_compact_blocks.py` (translate) | BIP152 reconstruction. |
| Wireshark capture of regtest exchange | Cross-check our wire bytes match Core's. |
| BIP339 wtxid-relay test | Two peers, one with wtxidrelay, one without; expect different inv types per peer. |
| Property test | `process-messages` is total: any byte sequence either yields a known dispatch result or a protocol-violation, never a crash. |
| Cross-impl handshake | Two regtest pairs (Lisp ↔ Core, Lisp ↔ Lisp, Core ↔ Core); all three should successfully exchange headers and one block. |
| Headers flood | Have a fake peer send 1M random low-work headers; expect the Lisp impl to drop after phase-1 work computation. No memory growth. |

## Invariants & assumptions

1. **No message is processed before VERSION/VERACK** (except those that *are* VERSION/VERACK).
2. **`pchMessageStart` mismatch immediately drops the peer** with the wrong-network error.
3. **A peer that returns invalid PoW on a header is misbehaving** (`Misbehaving(100)` → eventually evicted).
4. **The same block is never requested from two peers simultaneously** (peer-aware download scheduling).
5. **`MAX_PROTOCOL_MESSAGE_LENGTH = 32 MiB`** — anything larger is malformed.
6. **`feefilter`** is advisory; we don't ban peers that ignore it, just stop relaying low-fee txs to them.

## Historical quirks

- **`reject` messages** were deprecated and removed. Older clients send them; modern Bitcoin Core ignores them.
- **`alert`** was removed entirely. The signing key was published.
- **BIP37 bloom filters** are still supported by some peers but disabled by default in Bitcoin Core (they leak privacy + impose DoS).
- **The `version` message's `addr_me`** is often `0.0.0.0` because the peer's local IP from inside NAT isn't useful — Bitcoin Core ignores it.
- **`sendheaders` opt-in** changed default behavior from inv-relay to headers-relay for new blocks. All modern peers send it.

## BIP references

| Subject | BIP |
|---------|-----|
| Version handshake | (no BIP) |
| `sendheaders` | BIP130 |
| Headers-first IBD | (no BIP, design doc) |
| Compact blocks | BIP152 |
| Bloom filter (BIP37) | BIP37 |
| `feefilter` | BIP133 |
| `addrv2` | BIP155 |
| wtxid-relay | BIP339 |
| Compact block filters | BIP157, BIP158 |
| Erlay (tx reconciliation) | BIP330 (not yet active) |

## Lisp considerations

- **Message dispatch.** A `(case (peer-message-type msg) …)` is fine — the cost is dwarfed by deserialization.
- **Per-peer state.** A `defstruct peer` mirroring `Peer` in C++; one per `CNode`-equivalent. Owned by the peer-actor thread.
- **`ProcessNewBlockHeaders` and friends.** Cross-cut to validation engine (doc 08). The Lisp port should have a clean API surface for that, not have the protocol layer reaching into chainstate internals.
- **Header sync state machine.** Implement straightforwardly: enum `:pre-sync` / `:redownload` / `:done`. Use a `defmethod handle-headers-message peer headers`.
- **Compact block reconstruction.** Significant code but mechanical: SipHash by the block-specific key, look up each ID in mempool, request missing. Defer past milestone 1 — full block relay works fine, just slower.
- **Tx-request scheduler.** Non-trivial. First pass can just ask the first peer to announce, fall back if it doesn't respond in 60s. Real Bitcoin Core has subtle anti-leak logic worth porting later.
- **Orphan pool.** A small LRU keyed by txid. Eviction by time or by parent-resolution.
- **No `private_broadcast`** in milestone 1. It's a privacy feature, not a correctness one.

## Open questions

- Whether the Lisp port needs to support legacy bloom-filter clients (BIP37). Probably no — they're disabled by default in Core.
- Erlay (BIP330) — implement when active on the network. Currently optional and not deployed widely.
- Compact-block high-bandwidth mode is a real perf knob for miners; for a verifier-only node, low-bandwidth mode is fine.
- Tx-request-tracker correctness is subtle — recommend porting Core's behavior wholesale via the algorithm described in the source comments, rather than redesigning.
