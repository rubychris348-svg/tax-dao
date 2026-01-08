;; TaxDAO - A single-contract DAO tax treasury and governance system
;; No cross-contract calls or trait usage

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and Error Codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-PAUSED u101)
(define-constant ERR-NOT-FOUND u102)
(define-constant ERR-BAD-PARAMS u103)
(define-constant ERR-INSUFFICIENT-POWER u104)
(define-constant ERR-ACTIVE-PROPOSAL u105)
(define-constant ERR-NOT-ACTIVE u106)
(define-constant ERR-ALREADY-VOTED u107)
(define-constant ERR-NOT-QUEUED u108)
(define-constant ERR-NOT-PASSED u109)
(define-constant ERR-TOO-EARLY u110)
(define-constant ERR-INSUFFICIENT-TREASURY u111)
(define-constant ERR-WRONG-STATUS u112)
(define-constant ERR-ZERO-AMOUNT u113)
(define-constant ERR-NOT-INITIALIZED u114)

(define-constant MAX-BPS u10000)

;; Proposal status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-QUEUED u2)
(define-constant STATUS-DEFEATED u3)
(define-constant STATUS-EXECUTED u4)
(define-constant STATUS-CANCELED u5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var owner (optional principal) none)
(define-data-var paused bool false)

(define-data-var next-proposal-id uint u1)
(define-data-var total-power uint u0)
(define-data-var treasury-ustx uint u0)

;; Governance parameters (can be tuned by owner)
(define-data-var quorum-bps uint u2000)            ;; 20% of total power must vote
(define-data-var pass-threshold-bps uint u5000)    ;; >50% yes of votes cast
(define-data-var voting-period uint u100)          ;; blocks
(define-data-var timelock-period uint u20)         ;; blocks after queue before execute
(define-data-var min-proposal-stake uint u1000)    ;; minimum power to propose
(define-data-var tax-bps uint u500)                ;; 5% tax applied to minted voting power

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Internal voting power ledger
(define-map power-ledger { who: principal } { balance: uint })

;; One active proposal per proposer while status is ACTIVE
(define-map active-proposal-of { who: principal } { id: uint })

;; Proposals
(define-map proposals
  { id: uint }
  {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-utf8 1024),
    recipient: principal,
    amount: uint,
    start-height: uint,
    end-height: uint,
    eta: (optional uint),
    status: uint,
    yes: uint,
    no: uint
  })

;; Votes
(define-map votes { id: uint, voter: principal } { support: bool, weight: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events (via print)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (emit (event (string-ascii 32)) (data (string-utf8 200)))
  (begin (print { event: event, data: data }) (ok true)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Internal Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (only-owner)
  (let ((ow (var-get owner)))
    (match ow
      owner-p
        (if (is-eq tx-sender owner-p)
            (ok true)
            (err ERR-NOT-OWNER))
      (err ERR-NOT-INITIALIZED))))

(define-private (not-paused)
  (if (var-get paused) (err ERR-PAUSED) (ok true)))

(define-private (get-contract-principal) (as-contract tx-sender))

(define-private (power-of (who principal))
  (default-to u0 (get balance (map-get? power-ledger { who: who }))))

(define-private (set-power (who principal) (amount uint))
  (begin (map-set power-ledger { who: who } { balance: amount }) true))

(define-private (inc-total-power (delta uint))
  (var-set total-power (+ (var-get total-power) delta)))

(define-private (dec-total-power (delta uint))
  (var-set total-power (- (var-get total-power) delta)))

(define-private (inc-treasury (delta uint))
  (var-set treasury-ustx (+ (var-get treasury-ustx) delta)))

(define-private (dec-treasury (delta uint))
  (var-set treasury-ustx (- (var-get treasury-ustx) delta)))

(define-private (mint-power (who principal) (amount uint))
  (let ((current (power-of who)))
    (begin (set-power who (+ current amount)) (inc-total-power amount) (+ current amount))))

(define-private (burn-power (who principal) (amount uint))
  (let ((current (power-of who)))
    (if (>= current amount)
        (begin (set-power who (- current amount)) (dec-total-power amount) (ok (- current amount)))
        (err ERR-INSUFFICIENT-POWER))))

(define-private (calc-minted (amount uint))
  ;; minted voting power is reduced by tax-bps
  (let ((bps (var-get tax-bps)))
    (/ (* amount (- MAX-BPS bps)) MAX-BPS)))

(define-private (has-active-proposal (who principal))
  (is-some (map-get? active-proposal-of { who: who })))

(define-private (clear-active-proposal (who principal))
  (begin (map-delete active-proposal-of { who: who }) (ok true)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialization
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (init (new-owner principal))
  (let ((ow (var-get owner)))
    (match ow
      some-owner (err ERR-BAD-PARAMS)
      (begin (var-set owner (some new-owner)) (ok true)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Administration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (set-paused (p bool))
  (begin
    (asserts! (is-ok (only-owner)) (err ERR-NOT-OWNER))
    (var-set paused p)
    (ok p)))

(define-public (set-params (new-quorum-bps uint) (new-pass-bps uint) (new-voting-period uint) (new-timelock uint) (new-min-stake uint) (new-tax-bps uint))
  (begin
    (asserts! (is-ok (only-owner)) (err ERR-NOT-OWNER))
    (asserts! (and (<= new-quorum-bps MAX-BPS) (<= new-pass-bps MAX-BPS) (<= new-tax-bps MAX-BPS)) (err ERR-BAD-PARAMS))
    (var-set quorum-bps new-quorum-bps)
    (var-set pass-threshold-bps new-pass-bps)
    (var-set voting-period new-voting-period)
    (var-set timelock-period new-timelock)
    (var-set min-proposal-stake new-min-stake)
    (var-set tax-bps new-tax-bps)
    (ok true)))

(define-public (grant-power (who principal) (amount uint))
  (begin
    (asserts! (is-ok (only-owner)) (err ERR-NOT-OWNER))
    (asserts! (> amount u0) (err ERR-ZERO-AMOUNT))
    (ok (mint-power who amount))))

(define-public (revoke-power (who principal) (amount uint))
  (begin
    (asserts! (is-ok (only-owner)) (err ERR-NOT-OWNER))
    (asserts! (> amount u0) (err ERR-ZERO-AMOUNT))
    (burn-power who amount)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Funding and Taxed Contribution -> Voting Power
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (contribute-for-power (amount uint))
  (begin
    (asserts! (is-ok (not-paused)) (err ERR-PAUSED))
    (asserts! (> amount u0) (err ERR-ZERO-AMOUNT))
    (let ((cp (get-contract-principal)))
      (match (stx-transfer? amount tx-sender cp)
        ok
          (let ((minted (calc-minted amount)))
            (begin
              (inc-treasury amount)
              (mint-power tx-sender minted)
              (ok minted)))
        err (err err)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proposals and Voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (propose (title (string-ascii 128)) (description (string-utf8 1024)) (recipient principal) (amount uint))
  (begin
    (asserts! (is-ok (not-paused)) (err ERR-PAUSED))
    (asserts! (> amount u0) (err ERR-ZERO-AMOUNT))
    (asserts! (not (has-active-proposal tx-sender)) (err ERR-ACTIVE-PROPOSAL))
    (let ((stake (var-get min-proposal-stake)))
      (asserts! (>= (power-of tx-sender) stake) (err ERR-INSUFFICIENT-POWER))
      (let (
            (pid (var-get next-proposal-id)))
        (begin
          (map-set proposals { id: pid }
            {
              proposer: tx-sender,
              title: title,
              description: description,
              recipient: recipient,
              amount: amount,
              start-height: u0,
              end-height: (+ u0 (var-get voting-period)),
              eta: none,
              status: STATUS-ACTIVE,
              yes: u0,
              no: u0
            })
          (map-set active-proposal-of { who: tx-sender } { id: pid })
          (var-set next-proposal-id (+ pid u1))
          (ok pid)))))
        )

(define-public (vote (id uint) (support bool))
  (begin
    (asserts! (is-ok (not-paused)) (err ERR-PAUSED))
    (let ((mprop (map-get? proposals { id: id })))
      (match mprop prop
        (let ((status (get status prop)))
          (begin
            (asserts! (is-eq status STATUS-ACTIVE) (err ERR-NOT-ACTIVE))
            (asserts! (is-none (map-get? votes { id: id, voter: tx-sender })) (err ERR-ALREADY-VOTED))
            (let ((weight (power-of tx-sender)))
              (asserts! (> weight u0) (err ERR-INSUFFICIENT-POWER))
              (begin
                (map-set votes { id: id, voter: tx-sender } { support: support, weight: weight })
                (if support
                  (map-set proposals { id: id }
                    {
                      proposer: (get proposer prop),
                      title: (get title prop),
                      description: (get description prop),
                      recipient: (get recipient prop),
                      amount: (get amount prop),
                      start-height: (get start-height prop),
                      end-height: (get end-height prop),
                      eta: (get eta prop),
                      status: (get status prop),
                      yes: (+ (get yes prop) weight),
                      no: (get no prop)
                    })
                  (map-set proposals { id: id }
                    {
                      proposer: (get proposer prop),
                      title: (get title prop),
                      description: (get description prop),
                      recipient: (get recipient prop),
                      amount: (get amount prop),
                      start-height: (get start-height prop),
                      end-height: (get end-height prop),
                      eta: (get eta prop),
                      status: (get status prop),
                      yes: (get yes prop),
                      no: (+ (get no prop) weight)
                    }))
                (ok true)))))
        (err ERR-NOT-FOUND))))
)

(define-private (passed? (yes uint) (no uint))
  (let ((total (+ yes no))
        (q (var-get quorum-bps))
        (thr (var-get pass-threshold-bps))
        (tp (var-get total-power)))
    (and
      (>= (* total MAX-BPS) (* tp q))                ;; total >= quorum% of total power
      (>= (* yes MAX-BPS) (* total thr)))))          ;; yes >= threshold% of votes cast

(define-public (queue (id uint))
  (begin
    (asserts! (is-ok (not-paused)) (err ERR-PAUSED))
    (let ((mprop (map-get? proposals { id: id })))
      (match mprop prop
        (let ((status (get status prop))
              (yes (get yes prop))
              (no (get no prop))
              (who (get proposer prop)))
          (begin
            (asserts! (is-eq status STATUS-ACTIVE) (err ERR-WRONG-STATUS))
            (if (passed? yes no)
                (begin
                  (map-set proposals { id: id }
                    {
                      proposer: (get proposer prop),
                      title: (get title prop),
                      description: (get description prop),
                      recipient: (get recipient prop),
                      amount: (get amount prop),
                      start-height: (get start-height prop),
                      end-height: (get end-height prop),
                      eta: none,
                      status: STATUS-QUEUED,
                      yes: (get yes prop),
                      no: (get no prop)
                    })
                  (map-delete active-proposal-of { who: who })
                  (ok u0))
                (begin
                  (map-set proposals { id: id }
                    {
                      proposer: (get proposer prop),
                      title: (get title prop),
                      description: (get description prop),
                      recipient: (get recipient prop),
                      amount: (get amount prop),
                      start-height: (get start-height prop),
                      end-height: (get end-height prop),
                      eta: (get eta prop),
                      status: STATUS-DEFEATED,
                      yes: (get yes prop),
                      no: (get no prop)
                    })
                  (map-delete active-proposal-of { who: who })
                  (err ERR-NOT-PASSED)))))
        (err ERR-NOT-FOUND))))
)

(define-public (execute (id uint))
  (begin
    (asserts! (is-ok (not-paused)) (err ERR-PAUSED))
    (err ERR-NOT-QUEUED)))

(define-public (cancel (id uint))
  (begin
    (let ((mprop (map-get? proposals { id: id })))
      (if (is-some mprop)
          (let ((prop (unwrap-panic mprop))
                (status (get status (unwrap-panic mprop)))
                (who (get proposer (unwrap-panic mprop))))
            (begin
              (asserts! (or (is-eq tx-sender who) (is-ok (only-owner))) (err ERR-NOT-OWNER))
              (asserts! (or (is-eq status STATUS-ACTIVE) (is-eq status STATUS-QUEUED)) (err ERR-WRONG-STATUS))
              (map-set proposals { id: id }
                {
                  proposer: (get proposer prop),
                  title: (get title prop),
                  description: (get description prop),
                  recipient: (get recipient prop),
                  amount: (get amount prop),
                  start-height: (get start-height prop),
                  end-height: (get end-height prop),
                  eta: (get eta prop),
                  status: STATUS-CANCELED,
                  yes: (get yes prop),
                  no: (get no prop)
                })
              (map-delete active-proposal-of { who: who })
              (ok true)))
          (err ERR-NOT-FOUND))))
)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-Only Views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-owner) (var-get owner))

(define-read-only (get-config)
  {
    quorum-bps: (var-get quorum-bps),
    pass-threshold-bps: (var-get pass-threshold-bps),
    voting-period: (var-get voting-period),
    timelock-period: (var-get timelock-period),
    min-proposal-stake: (var-get min-proposal-stake),
    tax-bps: (var-get tax-bps)
  })

(define-read-only (get-total-power) (var-get total-power))

(define-read-only (get-power (who principal)) (power-of who))

(define-read-only (get-treasury) (var-get treasury-ustx))

(define-read-only (get-proposal (id uint)) (map-get? proposals { id: id }))

(define-read-only (get-vote (id uint) (who principal)) (map-get? votes { id: id, voter: who }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
