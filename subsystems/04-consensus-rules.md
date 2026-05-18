# 04 — Consensus rules

> Status: skeleton.

## Purpose

The rules that determine whether a transaction or block is valid **as defined by the network**, independent of operational concerns (mempool policy, fee, relay). This is the contract every full node must honor; any divergence forks the chain.

The validation engine (doc 08) calls into the predicates here. This doc enumerates the rules; doc 08 covers the orchestration around them.

## Source roots

- `src/consensus/consensus.h` — block-level constants (`MAX_BLOCK_WEIGHT`, `MAX_BLOCK_SIGOPS_COST`, `COINBASE_MATURITY`, `WITNESS_SCALE_FACTOR`).
- `src/consensus/amount.h` — `CAmount` typedef, `MAX_MONEY` and `MoneyRange`.
- `src/consensus/tx_check.h` / `tx_check.cpp` — context-free `CheckTransaction` (single tx, no chain state needed).
- `src/consensus/tx_verify.h` / `tx_verify.cpp` — context-dependent `CheckTxInputs` (needs UTXO set + height), `GetLegacySigOpCount`, `GetP2SHSigOpCount`, `GetTransactionSigOpCost`, `CalculateSequenceLocks`, `EvaluateSequenceLocks`, `IsFinalTx`.
- `src/consensus/merkle.h` / `merkle.cpp` — block merkle root computation, witness merkle root, BIP141 commitment.
- `src/consensus/params.h` — `Consensus::Params`, `BIP9Deployment`, deployment IDs.
- `src/consensus/validation.h` — `TxValidationState` / `BlockValidationState` (error reporting).
- `src/versionbits.{h,cpp}` and `src/versionbits_impl.h` — BIP9/BIP8 activation state machine.
- `src/deploymentinfo.{h,cpp}` — human-readable deployment metadata.
- `src/deploymentstatus.{h,cpp}` — wrapper around `versionbits` for "is X active at this index?".

## Consensus-criticality

**Critical — semantic.** Every rule here defines the valid/invalid boundary. Sigop counting in particular is a frequent source of subtle bugs.

## Hard block-level constants

| Constant | Value | Source | Rule |
|----------|-------|--------|------|
| `MAX_BLOCK_SERIALIZED_SIZE` | 4 000 000 bytes | `consensus.h:13` | Buffer limit; not the operative consensus limit (weight is). |
| `MAX_BLOCK_WEIGHT` | 4 000 000 | `consensus.h:15` | BIP141 weight: `3 * base_size + total_size`. |
| `MAX_BLOCK_SIGOPS_COST` | 80 000 | `consensus.h:17` | Per-block sigop budget. |
| `COINBASE_MATURITY` | 100 | `consensus.h:19` | Coinbase outputs unspendable until height+100. |
| `WITNESS_SCALE_FACTOR` | 4 | `consensus.h:21` | Multiplier for non-witness bytes in weight. |
| `MIN_TRANSACTION_WEIGHT` | 240 (= 4·60) | `consensus.h:23` | Smallest valid tx weight. |
| `MAX_MONEY` | 2.1e15 sat | `amount.h` | Total supply ceiling (any output amount > this is invalid). |
| `MAX_TIMEWARP` | 600 s | `consensus.h:39` | BIP94: first block of a retarget period may not be more than 600s earlier than the last block of the prior period. |

## Block weight & size

A block's **weight** is `3 × base_size + total_size`, where:
- `base_size` = size of the block *without* witness data (i.e. the tx-encoded-without-witness sum + the 80-byte header + the CompactSize for tx count).
- `total_size` = size of the block *with* witness data.

Equivalently: each non-witness byte counts 4 weight units, each witness byte counts 1. Weight ≤ `MAX_BLOCK_WEIGHT = 4 000 000`.

A pre-SegWit block has no witness data, so `base_size == total_size`, and the constraint is effectively the old "≤ 1 MB serialized" via weight = 4 × serialized.

## Sigop cost

Per-block ≤ `MAX_BLOCK_SIGOPS_COST = 80 000`. Each tx contributes:

```
sigop_cost(tx) = WITNESS_SCALE_FACTOR * GetLegacySigOpCount(tx)            // legacy sigops (×4)
               + WITNESS_SCALE_FACTOR * GetP2SHSigOpCount(tx, utxos)        // P2SH-input sigops (×4)
               + GetWitnessSigOpCount(tx, utxos, flags)                     // witness sigops (×1)
```

Pin: `GetTransactionSigOpCost` — `src/consensus/tx_verify.cpp`.

- **`OP_CHECKSIG[VERIFY]`** counts as 1.
- **`OP_CHECKMULTISIG[VERIFY]`** counts as `MAX_PUBKEYS_PER_MULTISIG = 20` in legacy/P2SH counting (pessimistic upper bound), but as the *exact* `n` in P2WSH witness counting when the immediate preceding push is `OP_1..OP_16`.
- **Tapscript signature checks do NOT contribute to the sigop budget** — they're constrained by the per-input validation weight budget (see doc 03).

## Context-free tx checks — `CheckTransaction`

Pin: `src/consensus/tx_check.cpp`. Run on every tx before any chain context is known. Conditions:

1. `tx.vin` non-empty.
2. `tx.vout` non-empty.
3. `tx_weight ≤ MAX_BLOCK_WEIGHT`.
4. For each output: `0 ≤ nValue ≤ MAX_MONEY`.
5. Sum of `nValue` over outputs `≤ MAX_MONEY` (overflow check).
6. No duplicate inputs (same outpoint twice).
7. If coinbase: scriptSig length ∈ [2, 100].
8. Otherwise: no prevout `IsNull` (i.e. no input is a "fake coinbase" outpoint).

These are pure functions of the tx bytes — perfect formal-verification target.

## Context-dependent tx checks — `CheckTxInputs`

Pin: `src/consensus/tx_verify.h:25`. Run when validating a non-coinbase tx against a `CCoinsViewCache` at a given spend height. Conditions:

1. All inputs are present in the UTXO view (`!coin.IsSpent()`); else `bad-txns-inputs-missingorspent`.
2. Each input's coin is mature: if coin is from a coinbase, `nSpendHeight - coin.nHeight ≥ COINBASE_MATURITY` (else `bad-txns-premature-spend-of-coinbase`).
3. Each input amount is in range; sum of input amounts is in range.
4. Sum of input amounts ≥ sum of output amounts; else `bad-txns-in-belowout`.
5. Fee = inputs − outputs; must be in `MoneyRange`.

Note: this does NOT run scripts. Script verification is invoked separately (and possibly in parallel via `CCheckQueue`).

## Locktime & sequence — `IsFinalTx`, sequence locks

A tx may be **non-final** at a given height/time. Two mechanisms:

### Absolute locktime (`nLockTime`)

If `nLockTime != 0`, the tx is non-final until block height/time reaches it. Disabled if *all* inputs have `nSequence == SEQUENCE_FINAL (0xFFFFFFFF)`.

The threshold for height-vs-time interpretation is `LOCKTIME_THRESHOLD = 500_000_000`. Below: block height. At or above: Unix time (compared against MTP, post-BIP113).

Pin: `IsFinalTx` — `src/consensus/tx_verify.cpp`.

### Relative locktime / `nSequence` (BIP68/112)

Enforced for tx version ≥ 2. Each input's `nSequence` may encode either a block-count or a time-count relative to the spending input's confirmation:

- If `SEQUENCE_LOCKTIME_DISABLE_FLAG` (bit 31) set: no relative timelock for that input.
- Else if `SEQUENCE_LOCKTIME_TYPE_FLAG` (bit 22) set: low 16 bits are a count of 512-second units.
- Else: low 16 bits are a count of blocks.

`CalculateSequenceLocks` returns `(min_height, min_time)`; `EvaluateSequenceLocks` checks them against the block being included in.

Pins: `CTxIn::SEQUENCE_*` constants — `src/primitives/transaction.h:75+`.

### BIP113

Pre-BIP113, locktime was compared against the block's own nTime (manipulable by ±2h). Post-BIP113 (activated 2016), it's compared against MTP (median of last 11 timestamps), which is much harder to game.

## Block-level consensus checks

Run from `CheckBlock` / `ContextualCheckBlock` / `ConnectBlock` (doc 08). The split:

| Check | Where | Context required |
|-------|-------|-----------------|
| Header well-formed | `CheckBlockHeader` | none |
| PoW (`SHA256d(header) ≤ target`) | `CheckBlockHeader` | nBits target |
| Block ≥ 1 tx, first is coinbase, only one coinbase | `CheckBlock` | block bytes |
| Merkle root matches `hashMerkleRoot` | `CheckBlock` | block bytes |
| Each tx `CheckTransaction` | `CheckBlock` | per-tx only |
| `MAX_BLOCK_SIGOPS_COST` not exceeded (rough check) | `CheckBlock` | per-tx only |
| Weight ≤ `MAX_BLOCK_WEIGHT` | `CheckBlock` | block bytes |
| Witness commitment present when needed | `CheckWitnessCommitment` in `validation.cpp` | block + flags |
| nTime > MTP and < network-adjusted-time + 2h | `ContextualCheckBlockHeader` | chain |
| nBits matches the calculated next-required-work | `ContextualCheckBlockHeader` | chain |
| BIP34: coinbase contains height (when activated) | `ContextualCheckBlock` | chain + flags |
| All non-coinbase txs `CheckTxInputs` against UTXO at parent height | `ConnectBlock` | UTXO |
| All scripts verify | `ConnectBlock` (via `CCheckQueue`) | UTXO + flags |
| Coinbase output ≤ subsidy + fees | `ConnectBlock` | block + fees |
| BIP30: coinbase txid not duplicating an existing unspent UTXO | `ConnectBlock` | UTXO |

The detailed orchestration of these is doc 08.

## Soft-fork deployments

### Buried deployments (BIP90)

After a soft fork has been active for a long time and is past the last block where it might *not* have been active, its activation rule moves from "version-bits signal" to "height ≥ X". The list (`src/consensus/params.h:25+`):

| Buried deployment | Activation rule (mainnet height) |
|-------------------|----------------------------------|
| `DEPLOYMENT_HEIGHTINCB` (BIP34) | 227 931 |
| `DEPLOYMENT_DERSIG` (BIP66) | 363 725 |
| `DEPLOYMENT_CLTV` (BIP65) | 388 381 |
| `DEPLOYMENT_CSV` (BIPs 68/112/113) | 419 328 |
| `DEPLOYMENT_SEGWIT` (BIPs 141/143/147) | 481 824 |

A Lisp implementation should mirror this — check height before doing any version-bits dance.

### Active deployments (BIP9 / BIP8)

`enum DeploymentPos` is currently almost empty on mainnet (Taproot activated and was buried; only `DEPLOYMENT_TESTDUMMY` remains as a testing scaffold). Pin: `src/consensus/params.h:38`.

The activation state machine has five states: `DEFINED → STARTED → LOCKED_IN → ACTIVE`, with `FAILED` for timed-out attempts. State transitions happen at retarget boundaries (every 2016 blocks). Pin: `src/versionbits.h`, `src/versionbits_impl.h`.

#### `BIP9Deployment` fields (`params.h:50`)

```
bit               1..28: which nVersion bit signals.
nStartTime        MTP must be ≥ this to start signaling.
nTimeout          MTP past this without lock-in → FAILED.
min_activation_height  Even after lock-in, don't activate before this height.
period            Window length (default 2016).
threshold         Signaling blocks required for lock-in (default 1916 = ~95%).
```

### Soft fork rules currently active on mainnet (cheat sheet)

| Rule | BIP | Active since |
|------|-----|--------------|
| Strict DER (BIP66) | BIP66 | block 363 725 |
| `OP_CLTV` (BIP65) | BIP65 | block 388 381 |
| BIP68/112/113 sequence + MTP | BIP68/112/113 | block 419 328 |
| SegWit, MINIMALIF (policy → soft fork) | BIP141/143/147 | block 481 824 |
| Taproot (BIP340/341/342) | BIP340-342 | block 709 632 |
| BIP94 timewarp fix | BIP94 | recent (testnet4/regtest config; mainnet status varies) |

## BIP30 — duplicate coinbase txids

Two pre-2012 blocks contain coinbase transactions whose txids collide with later coinbases. The fix (BIP30) requires that no block contain a coinbase whose txid collides with an unspent UTXO. Implemented as a check in `ConnectBlock`. After BIP34 activated (which puts the block height in the coinbase scriptSig), duplicates become impossible *for new blocks* — so BIP30 enforcement is conditional on the block index height and special-cases the two grandfathered blocks. Pin: `src/validation.cpp` — search for `BIP30`.

## BIP34 — height in coinbase

After activation, the coinbase scriptSig must begin with a `CScriptNum` push of the block height. Prevents the BIP30 collision class going forward. Tightening rule: `enforce_BIP34` is bound to a height (mainnet 227 931).

## Witness commitment (BIP141)

In any block containing a tx with witness, the coinbase must commit to the **witness merkle root**. The commitment lives in one of the coinbase outputs:

```
scriptPubKey = OP_RETURN || OP_PUSH36 || 0xaa21a9ed || SHA256d(witnessMerkleRoot || witnessReservedValue)
```

`witnessReservedValue` is the 32 bytes in the coinbase witness (a single element). The "witness merkle root" treats the coinbase's wtxid as `0x00…00`, then merkles the rest.

Pin: `GenerateCoinbaseCommitment`, `GetWitnessCommitmentIndex` — `src/validation.cpp`.

Failure modes (consensus errors):
- Witness present but commitment missing → `bad-witness-merkle-match`.
- Commitment present but wrong hash → `bad-witness-merkle-match`.
- Coinbase witness ≠ exactly one element → `bad-witness-nonce-size`.

## Merkle root computation

Pin: `src/consensus/merkle.cpp`. Algorithm:

1. List of leaves = txids (or wtxids for the witness root).
2. While list length > 1:
   - If odd, **duplicate the last leaf** (the "Merkle duplication malleability" — see below).
   - Pair adjacent leaves; each pair → `SHA256d(left || right)`.
   - Replace with new shorter list.
3. The single remaining hash is the root.

### Merkle malleability (CVE-2012-2459)

If a block's tx count is non-power-of-two, an attacker could in principle craft a structurally different tx list with the same merkle root by exploiting the duplication. `BlockHasDuplicateTxids`-style checks prevent this. Pin: `BlockMerkleRoot` — `src/consensus/merkle.cpp`; `CheckMerkleRoot` validation guard — `src/validation.cpp`.

## Coinbase value

Coinbase output total ≤ subsidy(height) + sum_of_fees(non-coinbase txs).

The **subsidy schedule** halves every `nSubsidyHalvingInterval = 210 000` blocks:

```
subsidy(h) = 50e8 sat >> (h / 210_000)
```

For h ≥ 64 · 210_000 = 13.44M, subsidy becomes 0 (the right shift goes below 1 satoshi).

Pin: `GetBlockSubsidy` — `src/validation.cpp`.

## `Consensus::Params`

The per-network parameter bundle (`src/consensus/params.h`):

| Field | Meaning |
|-------|---------|
| `hashGenesisBlock` | Hash of the genesis block. |
| `nSubsidyHalvingInterval` | 210 000 on mainnet. |
| `vDeployments[]` | Per-deployment `BIP9Deployment`. |
| `BIP34Height`, `BIP65Height`, `BIP66Height`, `CSVHeight`, `SegwitHeight` | Buried deployment heights. |
| `MinBIP9WarningHeight` | When to start warning about unknown version bits. |
| `nMinimumChainWork` | Refuse to consider chains with less cumulative work than this. |
| `defaultAssumeValid` | Default assumevalid block hash. |
| `powLimit` | `uint256` — max target (min difficulty). |
| `fPowAllowMinDifficultyBlocks` | Testnet: re-targeting after 20-min stall. |
| `fPowNoRetargeting` | Regtest: never retarget. |
| `nPowTargetSpacing` | 10 min on mainnet. |
| `nPowTargetTimespan` | 2 weeks on mainnet. |
| `signet_blocks`, `signet_challenge` | Signet-specific. |

## Algorithms (Lisp pseudocode)

### `check-transaction` (context-free)

```lisp
(defun check-transaction (tx)
  "Pure function on the tx bytes. Pre-UTXO consensus check.
   Returns (VALUES OK ERROR-KEY) where ERROR-KEY is a keyword on failure."
  (cond
    ((null (tx-inputs tx))                       (values nil :bad-txns-vin-empty))
    ((null (tx-outputs tx))                      (values nil :bad-txns-vout-empty))
    ((> (tx-weight tx) +max-block-weight+)       (values nil :bad-txns-oversize))
    ((some (lambda (o) (or (< (txout-value o) 0)
                           (> (txout-value o) +max-money+)))
           (tx-outputs tx))                      (values nil :bad-txns-vout-outofrange))
    ((not (money-range-p (reduce #'+ (tx-outputs tx) :key #'txout-value)))
     (values nil :bad-txns-txouttotal-toolarge))
    ((has-duplicate-inputs-p tx)                 (values nil :bad-txns-inputs-duplicate))
    ((coinbase-p tx)
     (let ((ss (txin-script-sig (first (tx-inputs tx)))))
       (if (<= 2 (length ss) 100)
           (values t nil)
           (values nil :bad-cb-length))))
    ((some (lambda (in) (outpoint-null-p (txin-prevout in)))
           (tx-inputs tx))
     (values nil :bad-txns-prevout-null))
    (t (values t nil))))

(defun has-duplicate-inputs-p (tx)
  "CVE-2018-17144 defense: never trust a tx with duplicate inputs."
  (let ((seen (make-hash-table :test 'equalp)))
    (dolist (in (tx-inputs tx))
      (let ((op (txin-prevout in)))
        (when (gethash op seen)
          (return-from has-duplicate-inputs-p t))
        (setf (gethash op seen) t)))
    nil))
```

### `check-tx-inputs` (context-dependent)

```lisp
(defun check-tx-inputs (tx view spend-height)
  "Tx-level checks that require chain state. Does NOT run scripts.
   Returns (VALUES OK FEE ERROR-KEY)."
  (let ((total-in 0))
    (dolist (in (tx-inputs tx))
      (let ((coin (get-coin view (txin-prevout in))))
        (cond
          ((or (null coin) (coin-spent-p coin))
           (return-from check-tx-inputs
             (values nil 0 :bad-txns-inputs-missingorspent)))
          ;; Coinbase maturity (BIP30 not handled here; see ConnectBlock).
          ((and (coin-coinbase-p coin)
                (< (- spend-height (coin-height coin)) +coinbase-maturity+))
           (return-from check-tx-inputs
             (values nil 0 :bad-txns-premature-spend-of-coinbase)))
          ((not (money-range-p (coin-value coin)))
           (return-from check-tx-inputs
             (values nil 0 :bad-txns-inputvalues-outofrange))))
        (incf total-in (coin-value coin))
        (unless (money-range-p total-in)
          (return-from check-tx-inputs
            (values nil 0 :bad-txns-inputvalues-outofrange)))))
    (let ((total-out (reduce #'+ (tx-outputs tx) :key #'txout-value)))
      (when (< total-in total-out)
        (return-from check-tx-inputs (values nil 0 :bad-txns-in-belowout)))
      (let ((fee (- total-in total-out)))
        (unless (money-range-p fee)
          (return-from check-tx-inputs (values nil 0 :bad-txns-fee-outofrange)))
        (values t fee nil)))))
```

### `is-final-tx` and sequence locks (BIP68/112/113)

```lisp
(defun is-final-tx (tx block-height block-time)
  "BIP113: block-time is MTP, not the block's own nTime."
  (cond
    ((zerop (tx-locktime tx)) t)               ; never locked
    ((< (tx-locktime tx) +locktime-threshold+) ; height mode
     (or (> block-height (tx-locktime tx))
         (every (lambda (in) (= (txin-sequence in) +sequence-final+))
                (tx-inputs tx))))
    (t                                          ; time mode
     (or (> block-time (tx-locktime tx))
         (every (lambda (in) (= (txin-sequence in) +sequence-final+))
                (tx-inputs tx))))))

(defun calculate-sequence-locks (tx view block-index)
  "Returns (VALUES MIN-HEIGHT MIN-MEDIAN-TIME-PAST).
   Only meaningful for tx-version ≥ 2."
  (when (< (tx-version tx) 2)
    (return-from calculate-sequence-locks (values -1 -1)))
  (let ((min-h -1) (min-t -1))
    (loop for in in (tx-inputs tx) and idx from 0
          do (let ((seq (txin-sequence in)))
               (unless (logtest seq +seq-disable-flag+)
                 (let* ((coin (get-coin view (txin-prevout in)))
                        (input-height (coin-height coin))
                        (units (logand seq +seq-mask+)))
                   (if (logtest seq +seq-type-flag+)
                       ;; Time-based: 512-second units, relative to input parent's MTP.
                       (let* ((parent (block-index-at (1- input-height)))
                              (parent-mtp (median-time-past parent)))
                         (setf min-t (max min-t
                                          (+ parent-mtp
                                             (1- (ash units 9))))))
                       ;; Block-based.
                       (setf min-h (max min-h
                                        (+ input-height units -1))))))))
    (values min-h min-t)))

(defun evaluate-sequence-locks (locks block-index)
  (multiple-value-bind (h t-) (values-list locks)
    (and (< h (block-index-height block-index))
         (< t- (median-time-past block-index)))))
```

### `get-block-subsidy`

```lisp
(defun get-block-subsidy (height params)
  (let* ((interval (consensus-params-subsidy-halving-interval params))
         (halvings (floor height interval)))
    (if (>= halvings 64)                       ; right shift below 1 satoshi
        0
        (ash 5000000000 (- halvings)))))       ; 50 BTC = 5e9 satoshis
```

### Witness commitment construction (BIP141)

```lisp
(defconstant +witness-commitment-magic+
  #(#x6a #x24 #xaa #x21 #xa9 #xed))            ; OP_RETURN OP_PUSH36 "aa21a9ed"

(defun compute-witness-commitment (block witness-reserved-value)
  "Returns the 32-byte commitment hash to embed in the coinbase output."
  (let* ((witness-merkle-root
           (block-merkle-root
             (cons (zero-uint256)              ; coinbase wtxid = 0x00…00
                   (mapcar #'compute-wtxid (rest (block-txs block)))))))
    (sha256d (concatenate '(simple-array (unsigned-byte 8) (*))
                          witness-merkle-root
                          witness-reserved-value))))

(defun verify-witness-commitment (block)
  "Block is valid iff witness commitment matches OR no tx has witness."
  (let ((has-witness (some #'has-witness-p (rest (block-txs block)))))
    (cond
      ((not has-witness) t)                    ; no commitment required
      (t (let ((commitment-output
                 (find-witness-commitment-output (first (block-txs block)))))
           (cond
             ((null commitment-output) nil)
             (t (let* ((reserved (coinbase-witness-reserved (first (block-txs block))))
                       (expected (compute-witness-commitment block reserved)))
                  (equalp commitment-output expected)))))))))
```

### Block merkle root (with duplicate-collision check)

```lisp
(defun block-merkle-root (txids &key (mutated-p nil))
  "Compute the merkle root over TXIDS. The MUTATED-P out-flag is set if
   any pair-step encounters two identical siblings (CVE-2012-2459 — the
   merkle tree is malleable for non-power-of-two leaf counts, so callers
   that care must reject the block on MUTATED-P = T)."
  (let ((level (copy-list txids)))
    (loop while (> (length level) 1) do
      (when (oddp (length level))
        (setf level (append level (list (car (last level))))))
      (let ((next '()))
        (loop for (a b) on level by #'cddr while b do
          (when (equalp a b)
            (when mutated-p (setf mutated-p t)))
          (push (sha256d (concatenate 'octet-vector a b)) next))
        (setf level (nreverse next))))
    (values (first level) mutated-p)))
```

In `CheckBlock`, both the regular merkle root and the witness merkle root use this function. The witness root substitutes `0x00…00` for the coinbase wtxid.

### Sigop cost

```lisp
(defun get-block-sigop-cost (block view flags)
  (loop for tx in (block-txs block)
        sum (get-transaction-sigop-cost tx view flags)))

(defun get-transaction-sigop-cost (tx view flags)
  (+ (* +witness-scale-factor+ (get-legacy-sigop-count tx))
     (* +witness-scale-factor+ (get-p2sh-sigop-count tx view))
     (get-witness-sigop-count tx view flags)))

(defun get-legacy-sigop-count (tx)
  "Count OP_CHECKSIG[VERIFY] = 1 each, OP_CHECKMULTISIG[VERIFY] = 20 each."
  (+ (sigop-count-in-script (txin-script-sig (first (tx-inputs tx))) :accurate nil)
     (loop for o in (tx-outputs tx)
           sum (sigop-count-in-script (txout-script-pubkey o) :accurate nil))))

(defun get-witness-sigop-count (tx view flags)
  (when (not (flag-set-p flags :script-verify-witness))
    (return-from get-witness-sigop-count 0))
  (loop for in in (tx-inputs tx)
        for coin = (get-coin view (txin-prevout in))
        for script = (and coin (coin-script-pubkey coin))
        sum (witness-input-sigop-count
              script
              (txin-script-sig in)
              (txin-witness in))))
```

### BIP9 / BIP8 deployment state

```lisp
(defun versionbits-state (deployment index params)
  "Return one of :defined :started :locked-in :active :failed for the
   block represented by INDEX.

   State transitions only occur at retarget boundaries (every 2016 blocks)."
  (let* ((period   (bip9-deployment-period deployment))
         (period-start (* period (floor (1+ (cblockindex-height index)) period)))
         (state-index (block-at-height (1- period-start))))
    (if (null state-index)
        :defined
        (let ((prior (versionbits-state deployment state-index params))
              (mtp   (median-time-past state-index)))
          (case prior
            (:defined
             (cond ((>= mtp (bip9-deployment-timeout deployment)) :failed)
                   ((>= mtp (bip9-deployment-start-time deployment)) :started)
                   (t :defined)))
            (:started
             (cond ((>= mtp (bip9-deployment-timeout deployment)) :failed)
                   ((>= (count-signaling-blocks period state-index
                                                (bip9-deployment-bit deployment))
                        (bip9-deployment-threshold deployment))
                    :locked-in)
                   (t :started)))
            (:locked-in
             (if (>= (cblockindex-height index)
                     (bip9-deployment-min-activation-height deployment))
                 :active
                 :locked-in))
            (:active  :active)
            (:failed  :failed))))))
```

A pure function of the block index — easy to memoize and easy to verify.

## Edge cases (explicit enumeration)

1. **CVE-2018-17144 (inflation bug)**: a tx with duplicate inputs combined with `assumevalid` skipping signature checks could double-spend within itself. Fix: `check-transaction` rejects duplicates *before* any chain context.
2. **BIP30 grandfathered blocks**: heights 91 722 and 91 880 contain coinbase duplicates that are explicitly exempt. The check is `assert allow-bip30-collision || !coin.exists()`.
3. **BIP16 ambiguity blocks**: a few blocks near the BIP16/P2SH activation date are exempt from strict P2SH evaluation. List is hard-coded.
4. **`SIGHASH_SINGLE` out-of-range**: legacy sighash returns `uint256(1)` instead of erroring. See doc 03.
5. **`COINBASE_MATURITY = 100`**: a coinbase output at height H is spendable starting at height H+100 (`spend-height - coin-height >= 100`).
6. **Coinbase reward overpayment**: enforced in `ConnectBlock`, not in this layer. Coinbase value ≤ subsidy + fees.
7. **Empty witness commitment**: legal if no tx has any witness. Required + correct hash otherwise.
8. **Witness merkle root with `coinbase.wtxid = 0`**: defined by BIP141; coinbase witness is "reserved value", not a real wtxid.
9. **Locktime threshold 500_000_000**: under = height mode, ≥ = Unix-time mode. BIP113 made the time comparison use MTP, not block nTime.
10. **`nSequence = 0xfffffffe` enables nLockTime but not relative locktimes** (bit 31 cleared = relative-lock enabled; bit 22 = type-flag). Common porting confusion.
11. **Sequence-lock height units are 1**: i.e. `nSequence & 0xFFFF = 1` means "must wait 1 block past the parent's confirmation."
12. **Sequence-lock time units are 512 seconds**: `1 << 9`. A value of 1 = 512 s wait, NOT 1 s.
13. **Subsidy halving boundary**: at exactly height 210000, `floor(210000/210000) = 1`, so the new (halved) subsidy applies. Off-by-one is a common bug.
14. **Block weight is computed in units, not bytes**: `weight = 3 * base_size + total_size`. Some engineers conflate "weight" with "size."
15. **A block with zero witness transactions** is valid without any witness commitment in the coinbase. Adding an empty witness commitment is also valid (idempotent).
16. **BIP34's height-in-coinbase is a `CScriptNum`-encoded push**: variable length, signed-magnitude. The decoder must accept any valid `CScriptNum` encoding of the height.
17. **BIP65/CLTV operates on `nLockTime`**, not block height directly; the script-side operand is interpreted against the spending tx's locktime.
18. **`OP_CSV` operates on `nSequence`**: the input being spent must have a sequence ≥ the operand, AND not have the disable flag set.
19. **MTP for a chain shorter than 11 blocks**: returns the median of whatever's available (or 0 for genesis). Real impact: testnet edge cases.
20. **Sigop cost over-counts `OP_CHECKMULTISIG` in legacy**: as 20 even if the script uses fewer keys. P2WSH (witness v0) counts accurately; tapscript counts 0.

## Test corpus

| Source | What |
|--------|------|
| `src/test/data/tx_valid.json` / `tx_invalid.json` | Comprehensive tx-level acceptance vectors, including value overflows, duplicate inputs, locktimes, BIP66/68/112 edges. |
| `src/test/data/sighash.json` | Sighash construction. |
| Heights 91722, 91880, 209921, 363725, 388381, 419328, 481824 | BIP30 collision + BIP34/66/65/CSV/SegWit activation boundaries. Replay one block before and one after each boundary. |
| Height 74638 | The CVE-2010-5139 value-overflow block (rolled back); included as a defense-in-depth test against re-introduction. |
| Block 363731 | The first block with a BIP66-rejected signature (used as the BIP66-trigger test in many node bootstraps). |
| BIP9 state-machine vectors | Functional test: simulate 12 retarget periods with various signaling patterns, assert state transitions. |
| Property test | For random tx + random view, `check-transaction` is total (no crash, signals known error or success). |
| RPC diff | Compare `getblockstats <height>` between Lisp impl and Core for `subsidy`, `total_fee`, `total_size`, `total_weight`, `sigops`. |

## Invariants & assumptions

1. **`CheckTransaction` is a pure function of the tx bytes** — no side effects, no chain state.
2. **`CheckTxInputs` does not run scripts** — script verification is invoked separately in `ConnectBlock` (`CheckInputScripts`).
3. **Sigop counting is conservative for non-witness** — it over-counts `OP_CHECKMULTISIG` as 20. P2WSH counts the exact n. Tapscript counts none.
4. **`MoneyRange(amount)` is `0 ≤ amount ≤ MAX_MONEY`** — applied at every level (input, output, sum).
5. **Locktime threshold of 500 000 000** distinguishes height from time mode for `nLockTime`. Sequence numbers use bit 22 instead.
6. **Witness commitment is mandatory for any block with any witness**; absence with witness present is an error.
7. **Merkle root commits to txids (not wtxids)** — the witness merkle root lives only in the coinbase commitment.

## Historical quirks

- **BIP30 grandfather**: two specific blocks at heights 91 722 and 91 880 contain duplicate coinbases. Their existence is hard-coded as an exception.
- **The "value overflow" bug (CVE-2010-5139)**: a 184-billion-bitcoin transaction in block 74 638 (rolled back the same day). The current overflow checks prevent recurrence; the historical exception is a single block.
- **BIP16 ambiguity** in early P2SH activation (April 2012) — a small fixed list of blocks at activation were accepted under the old rules even though their content would have failed P2SH. Documented in code as the BIP16 exception block.
- **SIGHASH_SINGLE-out-of-range** returns `uint256(1)` (see doc 03).
- **Coinbase scriptSig length**: 2 ≤ len ≤ 100. The lower bound was inadvertent in early Bitcoin; the upper bound prevents miners from packing arbitrary data.

## BIP references

| Subject | BIP |
|---------|-----|
| Block-format soft forks (above) | various |
| Activation framework | BIP9, BIP8, BIP90, BIP135 |
| BIP30 duplicate txid prevention | BIP30 |
| BIP34 height in coinbase | BIP34 |
| Strict DER | BIP66 |
| `OP_CLTV` | BIP65 |
| Relative locktime | BIP68 |
| MTP for locktimes | BIP113 |
| `OP_CSV` | BIP112 |
| SegWit weight rule | BIP141 |
| SegWit witness merkle commit | BIP141 |
| SegWit sighash | BIP143 |
| `NULLDUMMY` | BIP147 |
| Taproot consensus | BIP341 |
| Timewarp limit | BIP94 |

## Lisp considerations

- **Rules as data, not code, where possible.** Define a `defrule` form that captures (rule-id, predicate, error-code) so the rule catalog is enumerable for the future formal-verification pass. Example:

  ```lisp
  (defrule :tx-coinbase-script-length
    :context :tx-check
    :predicate (lambda (tx) (or (not (coinbase-p tx))
                                (<= 2 (length (input-script (first (tx-inputs tx)))) 100)))
    :error :bad-cb-length
    :bip nil)
  ```

  This pays off enormously when you start writing formal specs.
- **Money is an integer.** `(deftype satoshis () '(integer 0 2100000000000000))`. Use direct integers; do not introduce a CLOS class.
- **`MoneyRange` should be a single predicate** reused in many places — make sure it's inlined.
- **Buried deployments → a height table.** A simple per-network alist (`((:bip34 . 227931) (:bip66 . 363725) …)`) avoids the C++ enum complexity.
- **BIP9/BIP8 state machine.** A pure function `(versionbits-state deployment block-index) → :defined / :started / :locked-in / :active / :failed`. Easy to verify when written this way.
- **`Consensus::Params` as a `defstruct`** with one slot per field; one instance per network.
- **MTP** is a simple operation: median of last 11 timestamps in the chain. Implement as `(median-time-past block-index)`.

## Open questions

- What does a rule catalog look like that's simultaneously useful for the impl and the verifier? Tentative answer: an s-expression DSL where each rule is `(rule :id :predicate :on-violation :bip :since-height)`, and the impl evaluates `predicate` while the verifier elaborates it into a theorem.
- Do we model `TxValidationState` as a CL condition, a return value, or a struct? Recommendation: a struct, because we want to be able to gather *all* violations in fuzz testing without unwinding.
- Should `CheckTransaction` and `CheckTxInputs` be merged or kept distinct? Distinct — preserves the "context-free vs context-dependent" boundary which matters for verification.
- BIP94 — what's its mainnet activation status as of upstream pin? (To be checked; relevant for testnet4 and regtest, mainnet may still be pre-activation.)
