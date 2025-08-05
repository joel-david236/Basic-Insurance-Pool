;; Basic Insurance Pool Contract
;; A mutual insurance system where members contribute to a shared pool
;; and can claim payouts for covered events

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-INSUFFICIENT-CONTRIBUTION (err u103))
(define-constant ERR-INSUFFICIENT-POOL-FUNDS (err u104))
(define-constant ERR-CLAIM-ALREADY-EXISTS (err u105))
(define-constant ERR-CLAIM-NOT-FOUND (err u106))
(define-constant ERR-CLAIM-ALREADY-PROCESSED (err u107))
(define-constant ERR-INVALID-CLAIM-AMOUNT (err u108))
(define-constant ERR-COOLING-PERIOD-ACTIVE (err u109))

;; Data Variables
(define-data-var total-pool-balance uint u0)
(define-data-var next-claim-id uint u1)
(define-data-var minimum-contribution uint u1000000) ;; 1 STX in microSTX
(define-data-var claim-cooling-period uint u144) ;; ~24 hours in blocks
(define-data-var max-claim-percentage uint u20) ;; Max 20% of pool per claim

;; Data Maps
(define-map members
  principal
  {
    contribution: uint,
    join-block: uint,
    active: bool
  }
)

(define-map claims
  uint
  {
    claimant: principal,
    amount: uint,
    description: (string-ascii 256),
    status: (string-ascii 20), ;; "pending", "approved", "rejected", "paid"
    submitted-block: uint,
    processed-block: (optional uint)
  }
)

(define-map member-claims principal (list 10 uint))

;; Read-only functions
(define-read-only (get-pool-balance)
  (var-get total-pool-balance)
)

(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

(define-read-only (get-claim-info (claim-id uint))
  (map-get? claims claim-id)
)

(define-read-only (get-member-claims (member principal))
  (default-to (list) (map-get? member-claims member))
)

(define-read-only (get-minimum-contribution)
  (var-get minimum-contribution)
)

(define-read-only (get-max-claim-amount)
  (/ (* (var-get total-pool-balance) (var-get max-claim-percentage)) u100)
)

(define-read-only (is-member (address principal))
  (match (map-get? members address)
    member (get active member)
    false
  )
)

(define-read-only (can-submit-claim (member principal))
  (match (map-get? members member)
    member-data
    (and
      (get active member-data)
      (>= (- stacks-block-height (get join-block member-data)) (var-get claim-cooling-period))
    )
    false
  )
)

;; Private functions
(define-private (add-claim-to-member (member principal) (claim-id uint))
  (let ((current-claims (default-to (list) (map-get? member-claims member))))
    (map-set member-claims member (unwrap-panic (as-max-len? (append current-claims claim-id) u10)))
  )
)

;; Public functions

;; Join the insurance pool with a contribution
(define-public (join-pool)
  (let (
    (contribution (stx-get-balance tx-sender))
    (current-member (map-get? members tx-sender))
  )
    (asserts! (>= contribution (var-get minimum-contribution)) ERR-INSUFFICIENT-CONTRIBUTION)
    (asserts! (is-none current-member) ERR-ALREADY-MEMBER)

    ;; Transfer STX to contract
    (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))

    ;; Add member to map
    (map-set members tx-sender {
      contribution: contribution,
      join-block: stacks-block-height,
      active: true
    })

    ;; Update pool balance
    (var-set total-pool-balance (+ (var-get total-pool-balance) contribution))

    (ok contribution)
  )
)

;; Add additional contribution to the pool
(define-public (add-contribution (amount uint))
  (let ((member-data (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER)))
    (asserts! (get active member-data) ERR-NOT-MEMBER)
    (asserts! (> amount u0) ERR-INSUFFICIENT-CONTRIBUTION)

    ;; Transfer additional STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update member contribution
    (map-set members tx-sender (merge member-data {
      contribution: (+ (get contribution member-data) amount)
    }))

    ;; Update pool balance
    (var-set total-pool-balance (+ (var-get total-pool-balance) amount))

    (ok amount)
  )
)

;; Submit a claim for covered events
(define-public (submit-claim (amount uint) (description (string-ascii 256)))
  (let (
    (claim-id (var-get next-claim-id))
    (max-claim (get-max-claim-amount))
  )
    (asserts! (can-submit-claim tx-sender) ERR-NOT-MEMBER)
    (asserts! (and (> amount u0) (<= amount max-claim)) ERR-INVALID-CLAIM-AMOUNT)

    ;; Create claim record
    (map-set claims claim-id {
      claimant: tx-sender,
      amount: amount,
      description: description,
      status: "pending",
      submitted-block: stacks-block-height,
      processed-block: none
    })

    ;; Add claim to member's claim list
    (add-claim-to-member tx-sender claim-id)

    ;; Increment claim ID counter
    (var-set next-claim-id (+ claim-id u1))

    (ok claim-id)
  )
)

;; Approve a claim (contract owner only)
(define-public (approve-claim (claim-id uint))
  (let ((claim-data (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR-CLAIM-ALREADY-PROCESSED)
    (asserts! (>= (var-get total-pool-balance) (get amount claim-data)) ERR-INSUFFICIENT-POOL-FUNDS)

    ;; Update claim status
    (map-set claims claim-id (merge claim-data {
      status: "approved",
      processed-block: (some stacks-block-height)
    }))

    (ok true)
  )
)

;; Reject a claim (contract owner only)
(define-public (reject-claim (claim-id uint))
  (let ((claim-data (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR-CLAIM-ALREADY-PROCESSED)

    ;; Update claim status
    (map-set claims claim-id (merge claim-data {
      status: "rejected",
      processed-block: (some stacks-block-height)
    }))

    (ok true)
  )
)

;; Payout an approved claim
(define-public (payout-claim (claim-id uint))
  (let ((claim-data (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status claim-data) "approved") ERR-CLAIM-ALREADY-PROCESSED)
    (asserts! (>= (var-get total-pool-balance) (get amount claim-data)) ERR-INSUFFICIENT-POOL-FUNDS)

    ;; Transfer payout to claimant
    (try! (as-contract (stx-transfer? (get amount claim-data) tx-sender (get claimant claim-data))))

    ;; Update pool balance
    (var-set total-pool-balance (- (var-get total-pool-balance) (get amount claim-data)))

    ;; Update claim status
    (map-set claims claim-id (merge claim-data {
      status: "paid",
      processed-block: (some stacks-block-height)
    }))

    (ok (get amount claim-data))
  )
)

;; Leave the pool (deactivate membership)
(define-public (leave-pool)
  (let ((member-data (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER)))
    (asserts! (get active member-data) ERR-NOT-MEMBER)

    ;; Deactivate member
    (map-set members tx-sender (merge member-data {
      active: false
    }))

    (ok true)
  )
)

;; Admin functions

;; Update minimum contribution (contract owner only)
(define-public (set-minimum-contribution (new-minimum uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set minimum-contribution new-minimum)
    (ok new-minimum)
  )
)

;; Update claim cooling period (contract owner only)
(define-public (set-claim-cooling-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set claim-cooling-period new-period)
    (ok new-period)
  )
)

;; Update maximum claim percentage (contract owner only)
(define-public (set-max-claim-percentage (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (<= new-percentage u100) ERR-INVALID-CLAIM-AMOUNT)
    (var-set max-claim-percentage new-percentage)
    (ok new-percentage)
  )
)
