;; Fee Calculator Contract
;; Dynamic fee calculation based on network conditions
;; Implements adaptive fee structure for optimal transaction processing

;; Define constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-amount (err u101))
(define-constant err-invalid-congestion-level (err u102))

;; Fee calculation parameters
(define-data-var base-fee uint u1000) ;; Base fee in microSTX (0.001 STX)
(define-data-var congestion-multiplier uint u150) ;; 1.5x multiplier (150/100)
(define-data-var network-congestion-level uint u1) ;; 1 = low, 2 = medium, 3 = high

;; Network condition tracking
(define-data-var total-transactions uint u0)
(define-data-var last-update-timestamp uint u0)

;; Transaction fee history for analytics
(define-map fee-history uint {timestamp: uint, fee-amount: uint, congestion-level: uint})

;; Function 1: Calculate dynamic fee based on network conditions
(define-public (calculate-dynamic-fee (transaction-size uint))
  (let (
    (current-base-fee (var-get base-fee))
    (current-congestion (var-get network-congestion-level))
    (multiplier (var-get congestion-multiplier))
    (size-factor (if (> transaction-size u1000) 
                    (/ transaction-size u1000) 
                    u1))
    (congestion-factor (if (is-eq current-congestion u1) 
                         u100 
                         (if (is-eq current-congestion u2) 
                           u125 
                           u200))) ;; 1x, 1.25x, 2x for low, medium, high
    (calculated-fee (* (* current-base-fee size-factor) 
                      (/ congestion-factor u100)))
  )
    (begin
      ;; Update transaction counter
      (var-set total-transactions (+ (var-get total-transactions) u1))
      
      ;; Store fee calculation in history
      (map-set fee-history 
               (var-get total-transactions)
               {timestamp: (var-get total-transactions), 
                fee-amount: calculated-fee, 
                congestion-level: current-congestion})
      
      (ok calculated-fee))))

;; Function 2: Update network congestion level (only owner can call)
(define-public (update-network-conditions (new-congestion-level uint) (new-base-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= new-congestion-level u1) (<= new-congestion-level u3)) err-invalid-congestion-level)
    (asserts! (> new-base-fee u0) err-invalid-amount)
    
    ;; Update network conditions
    (var-set network-congestion-level new-congestion-level)
    (var-set base-fee new-base-fee)
    (var-set last-update-timestamp (var-get total-transactions))
    
    ;; Adjust multiplier based on congestion level
    (var-set congestion-multiplier 
             (if (is-eq new-congestion-level u1) 
               u100  ;; Low congestion: no multiplier
               (if (is-eq new-congestion-level u2) 
                 u150  ;; Medium congestion: 1.5x
                 u250))) ;; High congestion: 2.5x
    
    (print {event: "network-conditions-updated", 
            congestion-level: new-congestion-level, 
            base-fee: new-base-fee, 
            update-id: (var-get total-transactions)})
    
    (ok true)))

;; Read-only functions for getting current state
(define-read-only (get-current-fee-params)
  (ok {base-fee: (var-get base-fee),
       congestion-level: (var-get network-congestion-level),
       multiplier: (var-get congestion-multiplier),
       total-transactions: (var-get total-transactions)}))

(define-read-only (get-fee-history (transaction-id uint))
  (ok (map-get? fee-history transaction-id)))

(define-read-only (estimate-fee (transaction-size uint))
  (let (
    (current-base-fee (var-get base-fee))
    (current-congestion (var-get network-congestion-level))
    (size-factor (if (> transaction-size u1000) 
                    (/ transaction-size u1000) 
                    u1))
    (congestion-factor (if (is-eq current-congestion u1) 
                         u100 
                         (if (is-eq current-congestion u2) 
                           u125 
                           u200)))
    (estimated-fee (* (* current-base-fee size-factor) 
                     (/ congestion-factor u100)))
  )
    (ok estimated-fee)))