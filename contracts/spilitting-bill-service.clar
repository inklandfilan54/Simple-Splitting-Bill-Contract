;; Simple Splitting Bill Contract
;; A group expense sharing system for restaurants and shared purchases
;; Supports cost division, receipt uploads, and payment tracking

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-BILL-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-PAID (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-NOT-PARTICIPANT (err u104))
(define-constant ERR-BILL-ALREADY-SETTLED (err u105))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u106))
(define-constant ERR-INVALID-PARTICIPANTS (err u107))

;; Data structures
(define-map bills
  { bill-id: uint }
  {
    creator: principal,
    total-amount: uint,
    description: (string-ascii 256),
    receipt-hash: (optional (string-ascii 64)),
    participants: (list 20 principal),
    amount-per-person: uint,
    created-at: uint,
    settled-at: (optional uint),
    is-settled: bool
  }
)

(define-map payments
  { bill-id: uint, participant: principal }
  {
    amount-paid: uint,
    paid-at: uint,
    is-fully-paid: bool
  }
)

;; Contract state
(define-data-var next-bill-id uint u1)

;; Read-only functions

(define-read-only (get-bill (bill-id uint))
  (map-get? bills { bill-id: bill-id })
)

(define-read-only (get-payment (bill-id uint) (participant principal))
  (map-get? payments { bill-id: bill-id, participant: participant })
)

(define-read-only (get-next-bill-id)
  (var-get next-bill-id)
)

(define-read-only (is-participant (bill-id uint) (participant principal))
  (match (get-bill bill-id)
    bill-data (is-some (index-of (get participants bill-data) participant))
    false
  )
)

(define-read-only (get-remaining-balance (bill-id uint) (participant principal))
  (match (get-bill bill-id)
    bill-data
      (let ((payment-data (get-payment bill-id participant)))
        (match payment-data
          payment-info
            (if (>= (get amount-paid payment-info) (get amount-per-person bill-data))
              u0
              (- (get amount-per-person bill-data) (get amount-paid payment-info))
            )
          (get amount-per-person bill-data)
        )
      )
    u0
  )
)

(define-read-only (is-bill-fully-paid (bill-id uint))
  (match (get-bill bill-id)
    bill-data
      (let ((participants (get participants bill-data)))
        (fold check-participant-paid participants { bill-id: bill-id, all-paid: true })
      )
    false
  )
)

(define-private (check-participant-paid (participant principal) (acc { bill-id: uint, all-paid: bool }))
  (let ((bill-id (get bill-id acc))
        (current-status (get all-paid acc)))
    (merge acc {
      all-paid: (and current-status
        (match (get-payment bill-id participant)
          payment-data (get is-fully-paid payment-data)
          false
        )
      )
    })
  )
)

;; Private functions

(define-private (calculate-amount-per-person (total-amount uint) (num-participants uint))
  (/ total-amount num-participants)
)

(define-private (validate-participants (participants (list 20 principal)))
  (and
    (> (len participants) u0)
    (<= (len participants) u20)
  )
)

;; Public functions

(define-public (create-bill
  (total-amount uint)
  (description (string-ascii 256))
  (participants (list 20 principal))
  (receipt-hash (optional (string-ascii 64)))
)
  (let (
    (bill-id (var-get next-bill-id))
    (num-participants (len participants))
    (amount-per-person (calculate-amount-per-person total-amount num-participants))
  )
    (asserts! (> total-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (validate-participants participants) ERR-INVALID-PARTICIPANTS)

    ;; Store the bill
    (map-set bills
      { bill-id: bill-id }
      {
        creator: tx-sender,
        total-amount: total-amount,
        description: description,
        receipt-hash: receipt-hash,
        participants: participants,
        amount-per-person: amount-per-person,
        created-at: stacks-block-height,
        settled-at: none,
        is-settled: false
      }
    )

    ;; Initialize payment records for all participants
    (map init-participant-payment participants)

    ;; Increment bill ID counter
    (var-set next-bill-id (+ bill-id u1))

    (ok bill-id)
  )
)

(define-private (init-participant-payment (participant principal))
  (let ((bill-id (var-get next-bill-id)))
    (map-set payments
      { bill-id: bill-id, participant: participant }
      {
        amount-paid: u0,
        paid-at: u0,
        is-fully-paid: false
      }
    )
    true
  )
)

(define-public (make-payment (bill-id uint) (amount uint))
  (let (
    (bill-data (unwrap! (get-bill bill-id) ERR-BILL-NOT-FOUND))
    (current-payment (default-to
      { amount-paid: u0, paid-at: u0, is-fully-paid: false }
      (get-payment bill-id tx-sender)
    ))
  )
    (asserts! (is-participant bill-id tx-sender) ERR-NOT-PARTICIPANT)
    (asserts! (not (get is-settled bill-data)) ERR-BILL-ALREADY-SETTLED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)

    (let (
      (new-total-paid (+ (get amount-paid current-payment) amount))
      (amount-per-person (get amount-per-person bill-data))
      (is-now-fully-paid (>= new-total-paid amount-per-person))
    )
      ;; Update payment record
      (map-set payments
        { bill-id: bill-id, participant: tx-sender }
        {
          amount-paid: new-total-paid,
          paid-at: stacks-block-height,
          is-fully-paid: is-now-fully-paid
        }
      )

      ;; Check if bill should be settled
      (if (get all-paid (is-bill-fully-paid bill-id))
        (settle-bill bill-id)
        (ok true)
      )
    )
  )
)

(define-private (settle-bill (bill-id uint))
  (match (get-bill bill-id)
    bill-data
      (begin
        (map-set bills
          { bill-id: bill-id }
          (merge bill-data {
            is-settled: true,
            settled-at: (some stacks-block-height)
          })
        )
        (ok true)
      )
    ERR-BILL-NOT-FOUND
  )
)

(define-public (update-receipt (bill-id uint) (receipt-hash (string-ascii 64)))
  (let ((bill-data (unwrap! (get-bill bill-id) ERR-BILL-NOT-FOUND)))
    (asserts! (is-eq (get creator bill-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-settled bill-data)) ERR-BILL-ALREADY-SETTLED)

    (map-set bills
      { bill-id: bill-id }
      (merge bill-data { receipt-hash: (some receipt-hash) })
    )

    (ok true)
  )
)

;; Admin functions (for bill creator)

(define-public (force-settle-bill (bill-id uint))
  (let ((bill-data (unwrap! (get-bill bill-id) ERR-BILL-NOT-FOUND)))
    (asserts! (is-eq (get creator bill-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-settled bill-data)) ERR-BILL-ALREADY-SETTLED)

    (settle-bill bill-id)
  )
)

;; Utility functions for frontend integration

(define-read-only (get-bill-summary (bill-id uint))
  (match (get-bill bill-id)
    bill-data
      (some {
        bill-id: bill-id,
        creator: (get creator bill-data),
        total-amount: (get total-amount bill-data),
        description: (get description bill-data),
        amount-per-person: (get amount-per-person bill-data),
        participant-count: (len (get participants bill-data)),
        is-settled: (get is-settled bill-data),
        created-at: (get created-at bill-data),
        settled-at: (get settled-at bill-data)
      })
    none
  )
)

(define-read-only (get-user-bills (user principal))
  ;; This would need to be implemented with a more complex data structure
  ;; for production use, possibly using a map of user -> bill-ids
  ;; For now, this is a placeholder that would require off-chain indexing
  (ok "Use off-chain indexing to get user bills")
)
