;; Peer-to-Peer Equipment Financing Smart Contract
;; Community funding for expensive tools and machinery

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u101))
(define-constant ERR_FUNDING_COMPLETE (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_ALREADY_FUNDED (err u104))
(define-constant ERR_FUNDING_EXPIRED (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_EQUIPMENT_FUNDED (err u107))
(define-constant ERR_NOT_CONTRIBUTOR (err u108))
(define-constant ERR_REFUND_NOT_AVAILABLE (err u109))
(define-constant ERR_INVALID_RENTAL_PERIOD (err u110))
(define-constant ERR_EQUIPMENT_NOT_AVAILABLE (err u111))

;; Data Variables
(define-data-var next-equipment-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Equipment Status
(define-constant STATUS_FUNDING u0)
(define-constant STATUS_FUNDED u1)
(define-constant STATUS_DELIVERED u2)
(define-constant STATUS_AVAILABLE_FOR_RENT u3)
(define-constant STATUS_RENTED u4)
(define-constant STATUS_EXPIRED u5)

;; Data Maps
(define-map equipment-registry
  { equipment-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    target-amount: uint,
    raised-amount: uint,
    funding-deadline: uint,
    status: uint,
    category: (string-ascii 50),
    rental-price-per-day: uint,
    current-renter: (optional principal),
    rental-end-block: (optional uint)
  }
)

(define-map contributions
  { equipment-id: uint, contributor: principal }
  { amount: uint, timestamp: uint }
)

(define-map contributor-totals
  { equipment-id: uint, contributor: principal }
  { total-contributed: uint }
)

(define-map rental-history
  { equipment-id: uint, renter: principal, rental-start: uint }
  { rental-duration: uint, amount-paid: uint, rental-end: uint }
)

;; Public Functions

;; Create new equipment funding request
(define-public (create-equipment-request 
    (name (string-ascii 100))
    (description (string-ascii 500))
    (target-amount uint)
    (funding-duration-blocks uint)
    (category (string-ascii 50))
    (rental-price-per-day uint))
  (let 
    (
      (equipment-id (var-get next-equipment-id))
      (funding-deadline (+ block-height funding-duration-blocks))
    )
    (asserts! (> target-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> funding-duration-blocks u0) ERR_INVALID_AMOUNT)
    (asserts! (> rental-price-per-day u0) ERR_INVALID_AMOUNT)
    
    (map-set equipment-registry
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        target-amount: target-amount,
        raised-amount: u0,
        funding-deadline: funding-deadline,
        status: STATUS_FUNDING,
        category: category,
        rental-price-per-day: rental-price-per-day,
        current-renter: none,
        rental-end-block: none
      }
    )
    
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Contribute to equipment funding
(define-public (contribute-to-equipment (equipment-id uint) (amount uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
      (current-raised (get raised-amount equipment-data))
      (target-amount (get target-amount equipment-data))
      (funding-deadline (get funding-deadline equipment-data))
      (equipment-status (get status equipment-data))
      (existing-contribution (default-to u0 (get total-contributed (map-get? contributor-totals { equipment-id: equipment-id, contributor: tx-sender }))))
    )
    
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq equipment-status STATUS_FUNDING) ERR_FUNDING_COMPLETE)
    (asserts! (<= block-height funding-deadline) ERR_FUNDING_EXPIRED)
    (asserts! (<= (+ current-raised amount) target-amount) ERR_FUNDING_COMPLETE)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update contribution records
    (map-set contributions
      { equipment-id: equipment-id, contributor: tx-sender }
      { amount: amount, timestamp: block-height }
    )
    
    (map-set contributor-totals
      { equipment-id: equipment-id, contributor: tx-sender }
      { total-contributed: (+ existing-contribution amount) }
    )
    
    ;; Update equipment raised amount
    (let ((new-raised-amount (+ current-raised amount)))
      (map-set equipment-registry
        { equipment-id: equipment-id }
        (merge equipment-data { raised-amount: new-raised-amount })
      )
      
      ;; Check if funding target is reached
      (if (is-eq new-raised-amount target-amount)
        (map-set equipment-registry
          { equipment-id: equipment-id }
          (merge equipment-data { raised-amount: new-raised-amount, status: STATUS_FUNDED })
        )
        true
      )
    )
    
    (ok true)
  )
)

;; Mark equipment as delivered (only owner)
(define-public (mark-equipment-delivered (equipment-id uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
    )
    
    (asserts! (is-eq tx-sender (get owner equipment-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status equipment-data) STATUS_FUNDED) ERR_EQUIPMENT_FUNDED)
    
    (map-set equipment-registry
      { equipment-id: equipment-id }
      (merge equipment-data { status: STATUS_AVAILABLE_FOR_RENT })
    )
    
    (ok true)
  )
)

;; Rent equipment
(define-public (rent-equipment (equipment-id uint) (rental-days uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
      (rental-price (get rental-price-per-day equipment-data))
      (total-rental-cost (* rental-price rental-days))
      (rental-end-block (+ block-height (* rental-days u144))) ;; Assuming ~144 blocks per day
    )
    
    (asserts! (> rental-days u0) ERR_INVALID_RENTAL_PERIOD)
    (asserts! (is-eq (get status equipment-data) STATUS_AVAILABLE_FOR_RENT) ERR_EQUIPMENT_NOT_AVAILABLE)
    (asserts! (is-none (get current-renter equipment-data)) ERR_EQUIPMENT_NOT_AVAILABLE)
    
    ;; Transfer rental payment to equipment owner
    (try! (stx-transfer? total-rental-cost tx-sender (get owner equipment-data)))
    
    ;; Update equipment status
    (map-set equipment-registry
      { equipment-id: equipment-id }
      (merge equipment-data { 
        status: STATUS_RENTED,
        current-renter: (some tx-sender),
        rental-end-block: (some rental-end-block)
      })
    )
    
    ;; Record rental history
    (map-set rental-history
      { equipment-id: equipment-id, renter: tx-sender, rental-start: block-height }
      { 
        rental-duration: rental-days,
        amount-paid: total-rental-cost,
        rental-end: rental-end-block
      }
    )
    
    (ok true)
  )
)

;; Return equipment (end rental)
(define-public (return-equipment (equipment-id uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
    )
    
    (asserts! (is-eq (get status equipment-data) STATUS_RENTED) ERR_EQUIPMENT_NOT_AVAILABLE)
    (asserts! (is-eq (some tx-sender) (get current-renter equipment-data)) ERR_UNAUTHORIZED)
    
    ;; Update equipment status back to available
    (map-set equipment-registry
      { equipment-id: equipment-id }
      (merge equipment-data { 
        status: STATUS_AVAILABLE_FOR_RENT,
        current-renter: none,
        rental-end-block: none
      })
    )
    
    (ok true)
  )
)

;; Refund contributors if funding fails
(define-public (refund-contribution (equipment-id uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
      (contributor-data (unwrap! (map-get? contributor-totals { equipment-id: equipment-id, contributor: tx-sender }) ERR_NOT_CONTRIBUTOR))
      (refund-amount (get total-contributed contributor-data))
    )
    
    (asserts! (> block-height (get funding-deadline equipment-data)) ERR_REFUND_NOT_AVAILABLE)
    (asserts! (< (get raised-amount equipment-data) (get target-amount equipment-data)) ERR_REFUND_NOT_AVAILABLE)
    (asserts! (> refund-amount u0) ERR_NOT_CONTRIBUTOR)
    
    ;; Transfer refund to contributor
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    ;; Clear contribution record
    (map-delete contributor-totals { equipment-id: equipment-id, contributor: tx-sender })
    
    (ok refund-amount)
  )
)

;; Read-only functions

(define-read-only (get-equipment-details (equipment-id uint))
  (map-get? equipment-registry { equipment-id: equipment-id })
)

(define-read-only (get-contribution-amount (equipment-id uint) (contributor principal))
  (get total-contributed (map-get? contributor-totals { equipment-id: equipment-id, contributor: contributor }))
)

(define-read-only (get-funding-progress (equipment-id uint))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-data 
    (ok {
      raised: (get raised-amount equipment-data),
      target: (get target-amount equipment-data),
      percentage: (/ (* (get raised-amount equipment-data) u100) (get target-amount equipment-data))
    })
    ERR_EQUIPMENT_NOT_FOUND
  )
)

(define-read-only (is-funding-expired (equipment-id uint))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-data (ok (> block-height (get funding-deadline equipment-data)))
    ERR_EQUIPMENT_NOT_FOUND
  )
)

(define-read-only (get-rental-status (equipment-id uint))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-data 
    (ok {
      status: (get status equipment-data),
      current-renter: (get current-renter equipment-data),
      rental-end-block: (get rental-end-block equipment-data)
    })
    ERR_EQUIPMENT_NOT_FOUND
  )
)

;; Admin functions (Contract owner only)

(define-public (update-platform-fee (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    (var-set platform-fee-rate new-fee-rate)
    (ok true)
  )
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)