;; Work Desk - Collaborative Workspace Management Protocol
;;
;; A decentralized platform for booking, sharing, and monetizing collaborative workspaces
;; Built on Stacks blockchain technology with Clarity smart contracts
;; 
;; Created for the future of decentralized work environments


;; ========================================
;; Protocol Parameters
;; ========================================
;; Hourly booking rate in microSTX (1 STX = 1,000,000 microSTX)
(define-data-var hourly-rate uint u500)

;; Maximum timeslots any individual user can book
(define-data-var user-timeslot-quota uint u100)

;; Platform service fee as percentage (e.g., 5 represents 5%)
(define-data-var service-fee-percentage uint u5)

;; Early cancellation compensation rate as percentage (e.g., 90 means user gets 90% back)
(define-data-var cancellation-compensation-rate uint u90)

;; Total timeslots available in the system
(define-data-var global-timeslot-capacity uint u10000)

;; Currently allocated timeslots across all users
(define-data-var allocated-timeslots uint u0)

;; ========================================
;; Error Code Definitions
;; ========================================
(define-constant admin-only-error (err u100))
(define-constant insufficient-timeslots-error (err u101))
(define-constant booking-failure-error (err u102))
(define-constant invalid-rate-error (err u103))
(define-constant invalid-timeframe-error (err u104))
(define-constant invalid-percentage-error (err u105))
(define-constant compensation-failure-error (err u106))
(define-constant self-operation-error (err u107))
(define-constant quota-exceeded-error (err u108))
(define-constant invalid-quota-error (err u109))

;; ========================================
;; Protocol Administrator Configuration
;; ========================================
(define-constant protocol-admin tx-sender)

;; ========================================
;; Data Storage Maps
;; ========================================
;; Tracks each user's booked timeslots
(define-map user-timeslot-registry principal uint)

;; Tracks each user's microSTX balance in the protocol
(define-map user-funds-registry principal uint)

;; Tracks timeslots listed for subletting by users
(define-map available-sublets {owner: principal} {timeslots: uint, rate: uint})

;; ========================================
;; Private Utility Functions
;; ========================================

;; Calculate platform fee from transaction amount
(define-private (determine-platform-fee (transaction-amount uint))
  (/ (* transaction-amount (var-get service-fee-percentage)) u100))

;; Calculate refundable amount for cancellations
(define-private (calculate-cancellation-refund (timeslots uint))
  (/ (* timeslots (var-get hourly-rate) (var-get cancellation-compensation-rate)) u100))

;; Manage global timeslot allocation
(define-private (adjust-global-timeslots (timeslot-change int))
  (let (
    (existing-allocation (var-get allocated-timeslots))
    (new-allocation-value (if (< timeslot-change 0)
                           (if (>= existing-allocation (to-uint (- 0 timeslot-change)))
                               (- existing-allocation (to-uint (- 0 timeslot-change)))
                               u0)
                           (+ existing-allocation (to-uint timeslot-change))))
  )
    (asserts! (<= new-allocation-value (var-get global-timeslot-capacity)) quota-exceeded-error)
    (var-set allocated-timeslots new-allocation-value)
    (ok true)))

;; ========================================
;; Public Interface Functions
;; ========================================

;; Configure protocol parameters (admin only function)
(define-public (configure-protocol-parameters 
                (new-rate (optional uint))
                (new-fee-percentage (optional uint))
                (new-compensation-rate (optional uint))
                (new-user-quota (optional uint))
                (new-global-capacity (optional uint)))
  (begin
    ;; Protocol admin authorization check
    (asserts! (is-eq tx-sender protocol-admin) admin-only-error)

    ;; Update hourly rate if provided
    (if (is-some new-rate)
        (begin
          (asserts! (> (unwrap-panic new-rate) u0) invalid-rate-error)
          (var-set hourly-rate (unwrap-panic new-rate)))
        true)

    ;; Update service fee percentage if provided
    (if (is-some new-fee-percentage)
        (begin
          (asserts! (< (unwrap-panic new-fee-percentage) u100) invalid-percentage-error)
          (var-set service-fee-percentage (unwrap-panic new-fee-percentage)))
        true)

    ;; Update cancellation compensation rate if provided
    (if (is-some new-compensation-rate)
        (begin
          (asserts! (<= (unwrap-panic new-compensation-rate) u100) invalid-percentage-error)
          (var-set cancellation-compensation-rate (unwrap-panic new-compensation-rate)))
        true)

    ;; Update user timeslot quota if provided
    (if (is-some new-user-quota)
        (begin
          (asserts! (> (unwrap-panic new-user-quota) u0) invalid-quota-error)
          (var-set user-timeslot-quota (unwrap-panic new-user-quota)))
        true)

    ;; Update global timeslot capacity if provided
    (if (is-some new-global-capacity)
        (begin
          (asserts! (>= (unwrap-panic new-global-capacity) (var-get allocated-timeslots)) invalid-quota-error)
          (var-set global-timeslot-capacity (unwrap-panic new-global-capacity)))
        true)

    (ok true)))

;; Book timeslots from another user's listing
(define-public (book-sublet-timeslots (provider principal) (timeslots uint))
  (let (
    (listing-data (default-to {timeslots: u0, rate: u0} (map-get? available-sublets {owner: provider})))
    (booking-cost (* timeslots (get rate listing-data)))
    (platform-fee (determine-platform-fee booking-cost))
    (total-payment (+ booking-cost platform-fee))
    (provider-timeslots (default-to u0 (map-get? user-timeslot-registry provider)))
    (booker-balance (default-to u0 (map-get? user-funds-registry tx-sender)))
    (provider-balance (default-to u0 (map-get? user-funds-registry provider)))
    (admin-balance (default-to u0 (map-get? user-funds-registry protocol-admin)))
  )
    (asserts! (not (is-eq tx-sender provider)) self-operation-error)
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (>= (get timeslots listing-data) timeslots) insufficient-timeslots-error)
    (asserts! (>= provider-timeslots timeslots) insufficient-timeslots-error)
    (asserts! (>= booker-balance total-payment) insufficient-timeslots-error)

    ;; Update provider's timeslot allocation and listing
    (map-set user-timeslot-registry provider (- provider-timeslots timeslots))
    (map-set available-sublets {owner: provider} 
             {timeslots: (- (get timeslots listing-data) timeslots), rate: (get rate listing-data)})

    ;; Update booker's funds and timeslot registry
    (map-set user-funds-registry tx-sender (- booker-balance total-payment))
    (map-set user-timeslot-registry tx-sender 
             (+ (default-to u0 (map-get? user-timeslot-registry tx-sender)) timeslots))

    ;; Distribute payment between provider and protocol admin
    (map-set user-funds-registry provider (+ provider-balance booking-cost))
    (map-set user-funds-registry protocol-admin (+ admin-balance platform-fee))

    (ok true)))

;; List timeslots for subletting to other users
(define-public (list-timeslots-for-sublet (timeslots uint) (hourly-price uint))
  (let (
    (current-timeslots (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (existing-listing (get timeslots (default-to {timeslots: u0, rate: u0} 
                                      (map-get? available-sublets {owner: tx-sender}))))
    (updated-listing-total (+ timeslots existing-listing))
  )
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (> hourly-price u0) invalid-rate-error)
    (asserts! (>= current-timeslots updated-listing-total) insufficient-timeslots-error)
    (try! (adjust-global-timeslots (to-int timeslots)))
    (map-set available-sublets {owner: tx-sender} {timeslots: updated-listing-total, rate: hourly-price})
    (ok true)))

;; Process early cancellation and refund
(define-public (process-timeslot-cancellation (timeslots uint))
  (let (
    (user-timeslots (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (refund-amount (calculate-cancellation-refund timeslots))
    (admin-funds (default-to u0 (map-get? user-funds-registry protocol-admin)))
  )
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (>= user-timeslots timeslots) insufficient-timeslots-error)
    (asserts! (>= admin-funds refund-amount) compensation-failure-error)

    ;; Update user's timeslot registry
    (map-set user-timeslot-registry tx-sender (- user-timeslots timeslots))

    ;; Process refund
    (map-set user-funds-registry tx-sender (+ (default-to u0 (map-get? user-funds-registry tx-sender)) refund-amount))
    (map-set user-funds-registry protocol-admin (- admin-funds refund-amount))

    (ok true)))

;; Reassign timeslots to another user
(define-public (reassign-timeslots (beneficiary principal) (timeslots uint))
  (let (
    (sender-timeslots (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (recipient-timeslots (default-to u0 (map-get? user-timeslot-registry beneficiary)))
    (new-recipient-total (+ recipient-timeslots timeslots))
  )
    ;; Validate operation parameters
    (asserts! (not (is-eq tx-sender beneficiary)) self-operation-error)
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (>= sender-timeslots timeslots) insufficient-timeslots-error)
    (asserts! (<= new-recipient-total (var-get user-timeslot-quota)) quota-exceeded-error)

    ;; Update sender's timeslot registry
    (map-set user-timeslot-registry tx-sender (- sender-timeslots timeslots))

    ;; Update recipient's timeslot registry
    (map-set user-timeslot-registry beneficiary new-recipient-total)

    (ok true)))

;; Transfer allocated timeslots to another user
;; This enables flexibility in workspace utilization
;; @param recipient: account to receive timeslots
;; @param timeslots: number of timeslots to transfer
(define-public (transfer-allocated-timeslots (recipient principal) (timeslots uint))
  (let (
    (sender-timeslots (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (recipient-timeslots (default-to u0 (map-get? user-timeslot-registry recipient)))
    (recipient-new-total (+ recipient-timeslots timeslots))
  )
    (asserts! (not (is-eq tx-sender recipient)) self-operation-error)
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (>= sender-timeslots timeslots) insufficient-timeslots-error)
    (asserts! (<= recipient-new-total (var-get user-timeslot-quota)) quota-exceeded-error)

    ;; Update sender allocation
    (map-set user-timeslot-registry tx-sender (- sender-timeslots timeslots))

    ;; Update recipient allocation
    (map-set user-timeslot-registry recipient recipient-new-total)

    (ok true)))

;; Acquire new timeslots directly from the protocol
(define-public (acquire-new-timeslots (timeslots uint))
  (let (
    (acquisition-cost (* timeslots (var-get hourly-rate)))
    (user-balance (default-to u0 (map-get? user-funds-registry tx-sender)))
    (user-allocation (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (new-allocation-total (+ user-allocation timeslots))
  )
    ;; Validate request parameters and state
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (>= user-balance acquisition-cost) insufficient-timeslots-error)
    (asserts! (<= new-allocation-total (var-get user-timeslot-quota)) quota-exceeded-error)

    ;; Update user's fund balance
    (map-set user-funds-registry tx-sender (- user-balance acquisition-cost))

    ;; Update user's timeslot allocation
    (map-set user-timeslot-registry tx-sender new-allocation-total)

    ;; Update protocol admin's fund balance
    (map-set user-funds-registry protocol-admin 
             (+ (default-to u0 (map-get? user-funds-registry protocol-admin)) acquisition-cost))

    (ok true)))

;; Allocate timeslots to another user account
(define-public (allocate-timeslots-to-account (recipient principal) (timeslots uint))
  (let (
    (sender-allocation (default-to u0 (map-get? user-timeslot-registry tx-sender)))
    (recipient-allocation (default-to u0 (map-get? user-timeslot-registry recipient)))
    (updated-recipient-total (+ recipient-allocation timeslots))
  )
    ;; Validate operation parameters and state
    (asserts! (> timeslots u0) invalid-timeframe-error)
    (asserts! (not (is-eq tx-sender recipient)) self-operation-error)
    (asserts! (>= sender-allocation timeslots) insufficient-timeslots-error)
    (asserts! (<= updated-recipient-total (var-get user-timeslot-quota)) quota-exceeded-error)

    ;; Update sender's timeslot allocation
    (map-set user-timeslot-registry tx-sender (- sender-allocation timeslots))

    ;; Update recipient's timeslot allocation
    (map-set user-timeslot-registry recipient updated-recipient-total)

    (ok true)))


;; Withdraw available funds from protocol
(define-public (withdraw-available-funds (amount uint))
  (let (
    (user-available-funds (default-to u0 (map-get? user-funds-registry tx-sender)))
  )
    ;; Validate withdrawal parameters
    (asserts! (> amount u0) invalid-rate-error)
    (asserts! (>= user-available-funds amount) insufficient-timeslots-error)

    ;; Update user's fund registry
    (map-set user-funds-registry tx-sender (- user-available-funds amount))

    ;; Process STX transfer to user
    (as-contract 
      (try! (stx-transfer? amount tx-sender tx-sender))
    )

    ;; Return success response
    (ok true)))

;; Protocol emergency shutdown with compensation (admin only)
(define-public (execute-emergency-protocol-shutdown)
  (let (
    (admin-funds (default-to u0 (map-get? user-funds-registry protocol-admin)))
    (total-allocated (var-get allocated-timeslots))
    (total-compensation-required (* total-allocated (var-get hourly-rate)))
  )
    ;; Verify protocol admin authorization
    (asserts! (is-eq tx-sender protocol-admin) admin-only-error)

    ;; Verify sufficient funds for compensation
    (asserts! (>= admin-funds total-compensation-required) compensation-failure-error)

    ;; Reset global allocation counter
    (var-set allocated-timeslots u0)

    ;; Update admin fund balance for compensation distribution
    (map-set user-funds-registry protocol-admin (- admin-funds total-compensation-required))

    ;; Return success - actual refund distribution would require additional implementation
    ;; with iterative processing or event-based architecture
    (ok true)))

