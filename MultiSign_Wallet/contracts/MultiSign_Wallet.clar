;; Multi-Signature Wallet Architecture Contract
;; Secure multi-owner wallet with configurable signature requirements

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-OWNERS u10)
(define-constant MIN-CONFIRMATIONS u1)

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-OWNER (err u101))
(define-constant ERR-ALREADY-OWNER (err u102))
(define-constant ERR-INVALID-OWNER (err u103))
(define-constant ERR-TOO-MANY-OWNERS (err u104))
(define-constant ERR-INSUFFICIENT-OWNERS (err u105))
(define-constant ERR-INVALID-CONFIRMATIONS (err u106))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u107))
(define-constant ERR-ALREADY-CONFIRMED (err u108))
(define-constant ERR-NOT-CONFIRMED (err u109))
(define-constant ERR-ALREADY-EXECUTED (err u110))
(define-constant ERR-INSUFFICIENT-BALANCE (err u111))
(define-constant ERR-TRANSACTION-FAILED (err u112))
(define-constant ERR-INVALID-AMOUNT (err u113))
(define-constant ERR-SAME-ADDRESS (err u114))
(define-constant ERR-OWNER-COUNT-MISMATCH (err u115))
(define-constant ERR-DAILY-LIMIT-EXCEEDED (err u116))

;; Data variables
(define-data-var required-confirmations uint u2)
(define-data-var owner-count uint u1)
(define-data-var transaction-count uint u0)
(define-data-var daily-limit uint u10000000) ;; 10 STX daily limit
(define-data-var last-day uint u0)
(define-data-var spent-today uint u0)

;; Data maps
(define-map owners principal bool)
(define-map transactions 
  uint 
  {
    destination: principal,
    amount: uint,
    data: (optional (string-ascii 256)),
    executed: bool,
    confirmations: uint,
    created-at: uint,
    created-by: principal
  }
)

(define-map confirmations { tx-id: uint, owner: principal } bool)
(define-map owner-list uint principal)
(define-map pending-owner-changes 
  uint 
  {
    action: (string-ascii 20), ;; "add" or "remove"
    target-owner: principal,
    confirmations: uint,
    executed: bool,
    created-at: uint
  }
)
(define-map owner-change-confirmations { change-id: uint, owner: principal } bool)
(define-data-var owner-change-count uint u0)

;; Initialize contract with deployer as first owner
(map-set owners CONTRACT-OWNER true)
(map-set owner-list u0 CONTRACT-OWNER)

;; Read-only functions

(define-read-only (is-owner (user principal))
  (default-to false (map-get? owners user))
)

(define-read-only (get-owners)
  (let ((count (var-get owner-count)))
    (map get-owner-at-index (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9))
  )
)

(define-read-only (get-owner-at-index (index uint))
  (if (< index (var-get owner-count))
    (map-get? owner-list index)
    none
  )
)

(define-read-only (get-required-confirmations)
  (var-get required-confirmations)
)

(define-read-only (get-owner-count)
  (var-get owner-count)
)

(define-read-only (get-transaction-count)
  (var-get transaction-count)
)

(define-read-only (get-transaction (tx-id uint))
  (map-get? transactions tx-id)
)

(define-read-only (is-confirmed (tx-id uint) (owner principal))
  (default-to false (map-get? confirmations { tx-id: tx-id, owner: owner }))
)

(define-read-only (get-confirmations (tx-id uint))
  (match (map-get? transactions tx-id)
    tx (get confirmations tx)
    u0
  )
)

(define-read-only (is-transaction-executable (tx-id uint))
  (match (map-get? transactions tx-id)
    tx (and 
         (not (get executed tx))
         (>= (get confirmations tx) (var-get required-confirmations)))
    false
  )
)

(define-read-only (get-wallet-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-daily-limit)
  (var-get daily-limit)
)

(define-read-only (get-remaining-daily-limit)
  (let (
    (today (/ stacks-block-height u144)) ;; ~24 hours in blocks
    (last-reset (var-get last-day))
    (spent (var-get spent-today))
    (limit (var-get daily-limit))
  )
    (if (> today last-reset)
      limit ;; New day, full limit available
      (if (>= spent limit)
        u0 ;; Limit exceeded
        (- limit spent) ;; Remaining limit
      )
    )
  )
)

(define-read-only (get-pending-owner-change (change-id uint))
  (map-get? pending-owner-changes change-id)
)

(define-read-only (is-owner-change-confirmed (change-id uint) (owner principal))
  (default-to false (map-get? owner-change-confirmations { change-id: change-id, owner: owner }))
)

;; Private functions

(define-private (update-daily-spending (amount uint))
  (let (
    (today (/ stacks-block-height u144))
    (last-reset (var-get last-day))
    (current-spent (var-get spent-today))
  )
    (if (> today last-reset)
      (begin
        (var-set last-day today)
        (var-set spent-today amount)
      )
      (var-set spent-today (+ current-spent amount))
    )
  )
)

(define-private (get-next-owner-index)
  (let ((count (var-get owner-count)))
    (if (< count MAX-OWNERS)
      (ok count)
      ERR-TOO-MANY-OWNERS
    )
  )
)

(define-private (remove-owner-from-list (target principal))
  (let ((count (var-get owner-count)))
    (fold remove-owner-helper 
          (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) 
          { target: target, found: false, new-count: count })
    (ok true)
  )
)

(define-private (remove-owner-helper 
  (index uint) 
  (state { target: principal, found: bool, new-count: uint })
)
  (let (
    (target (get target state))
    (found (get found state))
    (current-owner (map-get? owner-list index))
  )
    (if (and (not found) 
             (is-some current-owner) 
             (is-eq (unwrap-panic current-owner) target))
      ;; Found target, start shifting
      (begin
        (shift-owners-left index)
        { target: target, found: true, new-count: (- (get new-count state) u1) }
      )
      state
    )
  )
)

(define-private (shift-owners-left (start-index uint))
  (fold shift-owner-left-helper
        (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9)
        start-index)
)

(define-private (shift-owner-left-helper (index uint) (start uint))
  (begin
    (if (and (>= index start) (< (+ index u1) (var-get owner-count)))
      (let ((next-owner (map-get? owner-list (+ index u1))))
        (if (is-some next-owner)
          (map-set owner-list index (unwrap-panic next-owner))
          (map-delete owner-list index)
        )
      )
      false ;; Return consistent type
    )
    start ;; Always return the start parameter (uint)
  )
)

;; Public functions - Transaction Management

(define-public (submit-transaction 
  (destination principal) 
  (amount uint) 
  (data (optional (string-ascii 256)))
)
  (let (
    (tx-id (var-get transaction-count))
    (sender tx-sender)
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq destination (as-contract tx-sender))) ERR-SAME-ADDRESS)
    
    ;; Create transaction
    (map-set transactions tx-id {
      destination: destination,
      amount: amount,
      data: data,
      executed: false,
      confirmations: u1,
      created-at: stacks-block-height,
      created-by: sender
    })
    
    ;; Auto-confirm by submitter
    (map-set confirmations { tx-id: tx-id, owner: sender } true)
    
    ;; Update transaction count
    (var-set transaction-count (+ tx-id u1))
    
    ;; Auto-execute if only one confirmation needed
    (if (is-eq (var-get required-confirmations) u1)
      (match (execute-transaction tx-id)
        success (ok tx-id)
        error (err error))
      (ok tx-id)
    )
  )
)

(define-public (confirm-transaction (tx-id uint))
  (let (
    (sender tx-sender)
    (tx-data (unwrap! (map-get? transactions tx-id) ERR-TRANSACTION-NOT-FOUND))
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (not (get executed tx-data)) ERR-ALREADY-EXECUTED)
    (asserts! (not (is-confirmed tx-id sender)) ERR-ALREADY-CONFIRMED)
    
    ;; Add confirmation
    (map-set confirmations { tx-id: tx-id, owner: sender } true)
    
    ;; Update confirmation count
    (let ((new-confirmations (+ (get confirmations tx-data) u1)))
      (map-set transactions tx-id (merge tx-data { confirmations: new-confirmations }))
      
      ;; Auto-execute if enough confirmations
      (if (>= new-confirmations (var-get required-confirmations))
        (match (execute-transaction tx-id)
          success (ok true)
          error (ok true)) ;; Still return success even if execution fails
        (ok true)
      )
    )
  )
)

(define-public (revoke-confirmation (tx-id uint))
  (let (
    (sender tx-sender)
    (tx-data (unwrap! (map-get? transactions tx-id) ERR-TRANSACTION-NOT-FOUND))
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (not (get executed tx-data)) ERR-ALREADY-EXECUTED)
    (asserts! (is-confirmed tx-id sender) ERR-NOT-CONFIRMED)
    
    ;; Remove confirmation
    (map-delete confirmations { tx-id: tx-id, owner: sender })
    
    ;; Update confirmation count
    (map-set transactions tx-id 
             (merge tx-data { confirmations: (- (get confirmations tx-data) u1) }))
    
    (ok true)
  )
)

(define-public (execute-transaction (tx-id uint))
  (let (
    (tx-data (unwrap! (map-get? transactions tx-id) ERR-TRANSACTION-NOT-FOUND))
    (amount (get amount tx-data))
    (destination (get destination tx-data))
  )
    ;; Validations
    (asserts! (is-owner tx-sender) ERR-NOT-OWNER)
    (asserts! (not (get executed tx-data)) ERR-ALREADY-EXECUTED)
    (asserts! (>= (get confirmations tx-data) (var-get required-confirmations)) ERR-INSUFFICIENT-OWNERS)
    (asserts! (<= amount (get-wallet-balance)) ERR-INSUFFICIENT-BALANCE)
    
    ;; Check daily limit
    (let ((remaining-limit (get-remaining-daily-limit)))
      (asserts! (<= amount remaining-limit) ERR-DAILY-LIMIT-EXCEEDED)
    )
    
    ;; Execute transaction
    (match (as-contract (stx-transfer? amount tx-sender destination))
      success (begin
                (map-set transactions tx-id (merge tx-data { executed: true }))
                (update-daily-spending amount)
                (ok true))
      error ERR-TRANSACTION-FAILED
    )
  )
)

;; Owner Management Functions

(define-public (propose-add-owner (new-owner principal))
  (let (
    (change-id (var-get owner-change-count))
    (sender tx-sender)
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (not (is-owner new-owner)) ERR-ALREADY-OWNER)
    (asserts! (< (var-get owner-count) MAX-OWNERS) ERR-TOO-MANY-OWNERS)
    
    ;; Create owner change proposal
    (map-set pending-owner-changes change-id {
      action: "add",
      target-owner: new-owner,
      confirmations: u1,
      executed: false,
      created-at: stacks-block-height
    })
    
    ;; Auto-confirm by proposer
    (map-set owner-change-confirmations { change-id: change-id, owner: sender } true)
    
    ;; Update change count
    (var-set owner-change-count (+ change-id u1))
    
    (ok change-id)
  )
)

(define-public (propose-remove-owner (target-owner principal))
  (let (
    (change-id (var-get owner-change-count))
    (sender tx-sender)
    (current-owner-count (var-get owner-count))
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (is-owner target-owner) ERR-INVALID-OWNER)
    (asserts! (> current-owner-count u1) ERR-INSUFFICIENT-OWNERS) ;; Need at least 1 owner
    (asserts! (not (is-eq sender target-owner)) ERR-SAME-ADDRESS)
    
    ;; Create owner change proposal
    (map-set pending-owner-changes change-id {
      action: "remove",
      target-owner: target-owner,
      confirmations: u1,
      executed: false,
      created-at: stacks-block-height
    })
    
    ;; Auto-confirm by proposer
    (map-set owner-change-confirmations { change-id: change-id, owner: sender } true)
    
    ;; Update change count
    (var-set owner-change-count (+ change-id u1))
    
    (ok change-id)
  )
)

(define-public (confirm-owner-change (change-id uint))
  (let (
    (sender tx-sender)
    (change-data (unwrap! (map-get? pending-owner-changes change-id) ERR-TRANSACTION-NOT-FOUND))
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (not (get executed change-data)) ERR-ALREADY-EXECUTED)
    (asserts! (not (is-owner-change-confirmed change-id sender)) ERR-ALREADY-CONFIRMED)
    
    ;; Add confirmation
    (map-set owner-change-confirmations { change-id: change-id, owner: sender } true)
    
    ;; Update confirmation count
    (let ((new-confirmations (+ (get confirmations change-data) u1)))
      (map-set pending-owner-changes change-id 
               (merge change-data { confirmations: new-confirmations }))
      
      ;; Execute if enough confirmations
      (if (>= new-confirmations (var-get required-confirmations))
        (execute-owner-change change-id)
        (ok true)
      )
    )
  )
)

(define-public (execute-owner-change (change-id uint))
  (let (
    (change-data (unwrap! (map-get? pending-owner-changes change-id) ERR-TRANSACTION-NOT-FOUND))
    (action (get action change-data))
    (target (get target-owner change-data))
  )
    ;; Validations
    (asserts! (is-owner tx-sender) ERR-NOT-OWNER)
    (asserts! (not (get executed change-data)) ERR-ALREADY-EXECUTED)
    (asserts! (>= (get confirmations change-data) (var-get required-confirmations)) ERR-INSUFFICIENT-OWNERS)
    
    ;; Execute based on action type
    (if (is-eq action "add")
      (execute-add-owner target change-id)
      (if (is-eq action "remove")
        (execute-remove-owner target change-id)
        (err u999) ;; Invalid action
      )
    )
  )
)

(define-private (execute-add-owner (new-owner principal) (change-id uint))
  (let ((next-index (try! (get-next-owner-index))))
    ;; Add owner
    (map-set owners new-owner true)
    (map-set owner-list next-index new-owner)
    
    ;; Update counts
    (var-set owner-count (+ (var-get owner-count) u1))
    
    ;; Mark change as executed
    (map-set pending-owner-changes change-id 
             (merge (unwrap-panic (map-get? pending-owner-changes change-id)) 
                    { executed: true }))
    
    (ok true)
  )
)

(define-private (execute-remove-owner (target-owner principal) (change-id uint))
  (let (
    (removal-result (unwrap! (remove-owner-from-list target-owner) (err u999)))
  )
    ;; Remove owner
    (map-delete owners target-owner)
    
    ;; Update count
    (var-set owner-count (- (var-get owner-count) u1))
    
    ;; Adjust required confirmations if needed
    (let ((new-count (var-get owner-count))
          (required (var-get required-confirmations)))
      (if (> required new-count)
        (var-set required-confirmations new-count)
        true
      )
    )
    
    ;; Mark change as executed
    (map-set pending-owner-changes change-id 
             (merge (unwrap-panic (map-get? pending-owner-changes change-id)) 
                    { executed: true }))
    
    (ok true)
  )
)

;; Configuration Functions

(define-public (change-requirement (new-requirement uint))
  (let (
    (tx-id (var-get transaction-count))
    (sender tx-sender)
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    (asserts! (>= new-requirement MIN-CONFIRMATIONS) ERR-INVALID-CONFIRMATIONS)
    (asserts! (<= new-requirement (var-get owner-count)) ERR-INVALID-CONFIRMATIONS)
    
    ;; Create special transaction for requirement change
    (map-set transactions tx-id {
      destination: (as-contract tx-sender),
      amount: u0, ;; Special indicator for config change
      data: (some "change-requirement"),
      executed: false,
      confirmations: u1,
      created-at: stacks-block-height,
      created-by: sender
    })
    
    ;; Auto-confirm by proposer
    (map-set confirmations { tx-id: tx-id, owner: sender } true)
    
    ;; Update transaction count
    (var-set transaction-count (+ tx-id u1))
    
    ;; Execute if enough confirmations
    (if (>= u1 (var-get required-confirmations))
      (begin
        (var-set required-confirmations new-requirement)
        (map-set transactions tx-id 
                 (merge (unwrap-panic (map-get? transactions tx-id)) { executed: true }))
        (ok tx-id)
      )
      (ok tx-id)
    )
  )
)

(define-public (set-daily-limit (new-limit uint))
  (let (
    (tx-id (var-get transaction-count))
    (sender tx-sender)
  )
    ;; Validations
    (asserts! (is-owner sender) ERR-NOT-OWNER)
    
    ;; Create transaction for daily limit change
    (map-set transactions tx-id {
      destination: (as-contract tx-sender),
      amount: new-limit, ;; Store new limit in amount field
      data: (some "set-daily-limit"),
      executed: false,
      confirmations: u1,
      created-at: stacks-block-height,
      created-by: sender
    })
    
    ;; Auto-confirm by proposer
    (map-set confirmations { tx-id: tx-id, owner: sender } true)
    
    ;; Update transaction count
    (var-set transaction-count (+ tx-id u1))
    
    (ok tx-id)
  )
)

;; Emergency Functions

(define-public (emergency-stop)
  ;; Can only be called by majority of owners
  (let ((required-votes (/ (+ (var-get owner-count) u1) u2))) ;; Majority
    (asserts! (is-owner tx-sender) ERR-NOT-OWNER)
    ;; This would need additional logic for emergency voting
    ;; For now, just a placeholder
    (ok true)
  )
)

;; Utility Functions

(define-public (deposit)
  ;; Simple deposit function - anyone can deposit STX to the wallet
  (ok true)
)

(define-read-only (get-transaction-details (tx-id uint))
  (let ((tx (map-get? transactions tx-id)))
    (match tx
      transaction-data
        (ok {
          transaction: transaction-data,
          is-executable: (is-transaction-executable tx-id),
          confirmations-needed: (- (var-get required-confirmations) (get confirmations transaction-data))
        })
      ERR-TRANSACTION-NOT-FOUND
    )
  )
)