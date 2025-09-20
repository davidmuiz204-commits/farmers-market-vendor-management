;; Farmers Market Vendor Management System
;; Manages vendor applications, space allocation, fee collection, and sales tracking

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u103))
(define-constant ERR-SPACE-UNAVAILABLE (err u104))
(define-constant ERR-INVALID-INPUT (err u105))

;; Data variables
(define-data-var market-manager principal tx-sender)
(define-data-var next-vendor-id uint u1)
(define-data-var next-space-id uint u1)
(define-data-var season-fee uint u5000000) ;; 5 STX per season

;; Vendor statuses
(define-constant STATUS-PENDING u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-REJECTED u2)
(define-constant STATUS-SUSPENDED u3)

;; Space types
(define-constant SPACE-SMALL u1) ;; 10x10 feet
(define-constant SPACE-MEDIUM u2) ;; 10x20 feet  
(define-constant SPACE-LARGE u3) ;; 20x20 feet

;; Data maps
(define-map vendor-applications
  { vendor-id: uint }
  {
    applicant: principal,
    business-name: (string-ascii 100),
    product-type: (string-ascii 50),
    contact-info: (string-ascii 200),
    status: uint,
    applied-at: uint,
    season-fee-paid: bool
  }
)

(define-map market-spaces
  { space-id: uint }
  {
    space-type: uint,
    location: (string-ascii 100),
    daily-fee: uint,
    occupied: bool,
    assigned-vendor: (optional uint)
  }
)

(define-map vendor-assignments
  { vendor-id: uint }
  {
    assigned-space: uint,
    start-date: uint,
    end-date: uint,
    total-sales: uint,
    days-attended: uint
  }
)

(define-map daily-sales
  { sale-id: { vendor-id: uint, date: uint } }
  {
    sales-amount: uint,
    items-sold: uint,
    recorded-by: principal
  }
)

(define-map approved-vendors
  { vendor: principal }
  { vendor-id: uint, approved: bool }
)

;; Public functions
(define-public (apply-as-vendor (business-name (string-ascii 100)) (product-type (string-ascii 50)) (contact-info (string-ascii 200)))
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (asserts! (> (len business-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len product-type) u0) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? approved-vendors { vendor: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Create vendor application
    (map-set vendor-applications
      { vendor-id: vendor-id }
      {
        applicant: tx-sender,
        business-name: business-name,
        product-type: product-type,
        contact-info: contact-info,
        status: STATUS-PENDING,
        applied-at: stacks-block-height,
        season-fee-paid: false
      }
    )
    
    ;; Increment vendor ID
    (var-set next-vendor-id (+ vendor-id u1))
    
    (ok vendor-id)
  )
)

(define-public (pay-season-fee (vendor-id uint))
  (let
    (
      (application (unwrap! (map-get? vendor-applications { vendor-id: vendor-id }) ERR-NOT-FOUND))
      (fee-amount (var-get season-fee))
    )
    (asserts! (is-eq (get applicant application) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get season-fee-paid application)) ERR-ALREADY-EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) fee-amount) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Transfer fee to market manager
    (try! (stx-transfer? fee-amount tx-sender (var-get market-manager)))
    
    ;; Update application with payment
    (map-set vendor-applications
      { vendor-id: vendor-id }
      (merge application { season-fee-paid: true })
    )
    
    (ok true)
  )
)

(define-public (process-vendor-application (vendor-id uint) (approve bool))
  (let
    (
      (application (unwrap! (map-get? vendor-applications { vendor-id: vendor-id }) ERR-NOT-FOUND))
      (new-status (if approve STATUS-APPROVED STATUS-REJECTED))
    )
    (asserts! (is-eq tx-sender (var-get market-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status application) STATUS-PENDING) ERR-INVALID-INPUT)
    (asserts! (get season-fee-paid application) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Update application status
    (map-set vendor-applications
      { vendor-id: vendor-id }
      (merge application { status: new-status })
    )
    
    ;; If approved, add to approved vendors
    (if approve
      (map-set approved-vendors
        { vendor: (get applicant application) }
        { vendor-id: vendor-id, approved: true }
      )
      true
    )
    
    (ok new-status)
  )
)

(define-public (create-market-space (space-type uint) (location (string-ascii 100)) (daily-fee uint))
  (let
    (
      (space-id (var-get next-space-id))
    )
    (asserts! (is-eq tx-sender (var-get market-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (<= space-type SPACE-LARGE) ERR-INVALID-INPUT)
    (asserts! (>= space-type SPACE-SMALL) ERR-INVALID-INPUT)
    
    ;; Create market space
    (map-set market-spaces
      { space-id: space-id }
      {
        space-type: space-type,
        location: location,
        daily-fee: daily-fee,
        occupied: false,
        assigned-vendor: none
      }
    )
    
    ;; Increment space ID
    (var-set next-space-id (+ space-id u1))
    
    (ok space-id)
  )
)

(define-public (assign-vendor-to-space (vendor-id uint) (space-id uint) (duration-days uint))
  (let
    (
      (application (unwrap! (map-get? vendor-applications { vendor-id: vendor-id }) ERR-NOT-FOUND))
      (space (unwrap! (map-get? market-spaces { space-id: space-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get market-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status application) STATUS-APPROVED) ERR-NOT-AUTHORIZED)
    (asserts! (not (get occupied space)) ERR-SPACE-UNAVAILABLE)
    
    ;; Assign space to vendor
    (map-set vendor-assignments
      { vendor-id: vendor-id }
      {
        assigned-space: space-id,
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height duration-days),
        total-sales: u0,
        days-attended: u0
      }
    )
    
    ;; Mark space as occupied
    (map-set market-spaces
      { space-id: space-id }
      (merge space {
        occupied: true,
        assigned-vendor: (some vendor-id)
      })
    )
    
    (ok true)
  )
)

(define-public (record-daily-sales (vendor-id uint) (sales-amount uint) (items-sold uint))
  (let
    (
      (assignment (unwrap! (map-get? vendor-assignments { vendor-id: vendor-id }) ERR-NOT-FOUND))
      (sale-id { vendor-id: vendor-id, date: stacks-block-height })
    )
    (asserts! (is-eq tx-sender (var-get market-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (< stacks-block-height (get end-date assignment)) ERR-INVALID-INPUT)
    
    ;; Record daily sales
    (map-set daily-sales
      { sale-id: sale-id }
      {
        sales-amount: sales-amount,
        items-sold: items-sold,
        recorded-by: tx-sender
      }
    )
    
    ;; Update vendor assignment totals
    (map-set vendor-assignments
      { vendor-id: vendor-id }
      (merge assignment {
        total-sales: (+ (get total-sales assignment) sales-amount),
        days-attended: (+ (get days-attended assignment) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (set-season-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get market-manager)) ERR-NOT-AUTHORIZED)
    (var-set season-fee new-fee)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-vendor-application (vendor-id uint))
  (map-get? vendor-applications { vendor-id: vendor-id })
)

(define-read-only (get-market-space (space-id uint))
  (map-get? market-spaces { space-id: space-id })
)

(define-read-only (get-vendor-assignment (vendor-id uint))
  (map-get? vendor-assignments { vendor-id: vendor-id })
)

(define-read-only (get-daily-sales (vendor-id uint) (date uint))
  (map-get? daily-sales { sale-id: { vendor-id: vendor-id, date: date } })
)

(define-read-only (is-approved-vendor (vendor principal))
  (match (map-get? approved-vendors { vendor: vendor })
    some-vendor (get approved some-vendor)
    false
  )
)

(define-read-only (get-season-fee)
  (var-get season-fee)
)

(define-read-only (get-available-spaces)
  ;; This would need to be implemented with a fold function in a real system
  ;; Returning next space ID as a simple indicator
  (var-get next-space-id)
)
