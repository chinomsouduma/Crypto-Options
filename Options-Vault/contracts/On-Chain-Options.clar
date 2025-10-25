;; DECENTRALIZED OPTIONS TRADING PLATFORM
;; A smart contract for creating, trading, and exercising call and put options

;; CONSTANTS - ERROR CODES
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-OPTION-EXPIRED (err u104))
(define-constant ERR-OPTION-NOT-EXPIRED (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))
(define-constant ERR-OPTION-ALREADY-EXERCISED (err u107))
(define-constant ERR-INVALID-STRIKE-PRICE (err u108))
(define-constant ERR-INVALID-EXPIRY (err u109))
(define-constant ERR-OPTION-NOT-EXERCISABLE (err u110))
(define-constant ERR-LIST-TOO-LONG (err u111))
(define-constant ERR-INVALID-OPTION-TYPE (err u112))
(define-constant ERR-INVALID-ASSET-CONTRACT (err u113))

;; CONSTANTS - CONTRACT CONFIGURATION
(define-constant CONTRACT-OWNER tx-sender)
(define-constant OPTION-TYPE-CALL u1)
(define-constant OPTION-TYPE-PUT u2)
(define-constant MAX-OPTIONS-PER-USER u1000)
(define-constant BASIS-POINTS-DIVISOR u10000)
(define-constant MAX-PLATFORM-FEE u1000) ;; 10% maximum fee
(define-constant MAX-PREMIUM u1000000000000) ;; Maximum premium to prevent overflow
(define-constant MAX-OPTION-ID u1000000) ;; Maximum option ID

;; DATA VARIABLES
(define-data-var next-option-id uint u0)
(define-data-var platform-fee-basis-points uint u100) ;; 1% fee (100 basis points)

;; DATA MAPS
;; Store option contract details
(define-map options-registry
  { option-id: uint }
  {
    option-creator: principal,
    current-holder: principal,
    underlying-asset-contract: principal,
    option-type: uint,
    strike-price-amount: uint,
    premium-amount: uint,
    expiry-block-height: uint,
    contract-amount: uint,
    is-exercised: bool,
    creation-block-height: uint
  }
)

;; Track user balances for each asset
(define-map user-asset-balances
  { user-address: principal, asset-contract: principal }
  { balance-amount: uint }
)

;; Track all options owned by each user
(define-map user-owned-options
  { user-address: principal }
  { option-id-list: (list 1000 uint) }
)

;; PRIVATE HELPER FUNCTIONS - BALANCE MANAGEMENT
(define-private (get-user-asset-balance (user-address principal) (asset-contract principal))
  (default-to 
    u0 
    (get balance-amount (map-get? user-asset-balances { user-address: user-address, asset-contract: asset-contract }))
  )
)

(define-private (set-user-asset-balance (user-address principal) (asset-contract principal) (new-balance uint))
  (map-set user-asset-balances 
    { user-address: user-address, asset-contract: asset-contract } 
    { balance-amount: new-balance }
  )
)

(define-private (increase-user-balance (user-address principal) (asset-contract principal) (amount-to-add uint))
  (let ((current-balance (get-user-asset-balance user-address asset-contract)))
    (set-user-asset-balance user-address asset-contract (+ current-balance amount-to-add))
  )
)

(define-private (decrease-user-balance (user-address principal) (asset-contract principal) (amount-to-subtract uint))
  (let ((current-balance (get-user-asset-balance user-address asset-contract)))
    (if (>= current-balance amount-to-subtract)
      (begin
        (set-user-asset-balance user-address asset-contract (- current-balance amount-to-subtract))
        (ok true)
      )
      ERR-INSUFFICIENT-BALANCE
    )
  )
)

;; PRIVATE HELPER FUNCTIONS - CALCULATIONS AND VALIDATIONS
(define-private (calculate-platform-fee (transaction-amount uint))
  (/ (* transaction-amount (var-get platform-fee-basis-points)) BASIS-POINTS-DIVISOR)
)

(define-private (check-if-option-expired (expiry-block-height uint))
  (> stacks-block-height expiry-block-height)
)

(define-private (calculate-collateral-amount (option-type uint) (contract-amount uint) (strike-price-amount uint))
  (if (is-eq option-type OPTION-TYPE-CALL) 
    contract-amount 
    (* strike-price-amount contract-amount)
  )
)

(define-private (add-option-to-user-list (user-address principal) (new-option-id uint))
  (let (
    (current-option-list (default-to (list) (get option-id-list (map-get? user-owned-options { user-address: user-address }))))
  )
    (match (as-max-len? (append current-option-list new-option-id) u1000)
      updated-option-list (begin
        (map-set user-owned-options 
          { user-address: user-address }
          { option-id-list: updated-option-list }
        )
        (ok true)
      )
      ERR-LIST-TOO-LONG
    )
  )
)

(define-private (validate-option-type (option-type uint))
  (or (is-eq option-type OPTION-TYPE-CALL) (is-eq option-type OPTION-TYPE-PUT))
)

(define-private (validate-asset-contract (asset-contract principal))
  ;; Ensure asset contract is not the current contract and not the zero address
  (and 
    (not (is-eq asset-contract (as-contract tx-sender)))
    (not (is-eq asset-contract CONTRACT-OWNER))
  )
)

(define-private (validate-option-id (option-id uint))
  (and (> option-id u0) (<= option-id MAX-OPTION-ID))
)

;; PUBLIC FUNCTIONS - OPTION CREATION
(define-public (create-option-contract
  (underlying-asset-contract principal)
  (option-type uint)
  (strike-price-amount uint)
  (premium-amount uint)
  (expiry-block-height uint)
  (contract-amount uint)
)
  (let 
    (
      (new-option-id (+ (var-get next-option-id) u1))
    )
    ;; Validate option type first (addresses warning #1)
    (asserts! (validate-option-type option-type) ERR-INVALID-OPTION-TYPE)
    
    ;; Validate other inputs
    (asserts! (> contract-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> strike-price-amount u0) ERR-INVALID-STRIKE-PRICE)
    (asserts! (<= premium-amount MAX-PREMIUM) ERR-INVALID-AMOUNT) ;; Addresses warning #2
    (asserts! (> premium-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> expiry-block-height stacks-block-height) ERR-INVALID-EXPIRY)
    (asserts! (validate-asset-contract underlying-asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    ;; Calculate collateral after validation (safe now)
    (let ((required-collateral (calculate-collateral-amount option-type contract-amount strike-price-amount)))
      ;; Verify creator has sufficient collateral
      (asserts! (>= (get-user-asset-balance tx-sender underlying-asset-contract) required-collateral) ERR-INSUFFICIENT-BALANCE)
      
      ;; Lock collateral from creator
      (try! (decrease-user-balance tx-sender underlying-asset-contract required-collateral))
      
      ;; Register new option in the system
      (map-set options-registry
        { option-id: new-option-id }
        {
          option-creator: tx-sender,
          current-holder: tx-sender,
          underlying-asset-contract: underlying-asset-contract,
          option-type: option-type,
          strike-price-amount: strike-price-amount,
          premium-amount: premium-amount,
          expiry-block-height: expiry-block-height,
          contract-amount: contract-amount,
          is-exercised: false,
          creation-block-height: stacks-block-height
        }
      )
      
      ;; Increment option ID counter
      (var-set next-option-id new-option-id)
      
      ;; Add option to creator's portfolio
      (try! (add-option-to-user-list tx-sender new-option-id))
      
      (ok new-option-id)
    )
  )
)

;; PUBLIC FUNCTIONS - OPTION TRADING
(define-public (purchase-option (option-id uint))
  (begin
    ;; Validate option-id first (addresses warnings #3 and #4)
    (asserts! (validate-option-id option-id) ERR-NOT-FOUND)
    
    (let 
      (
        (option-details (unwrap! (map-get? options-registry { option-id: option-id }) ERR-NOT-FOUND))
        (premium-payment (get premium-amount option-details))
        (option-creator (get option-creator option-details))
        (platform-fee (calculate-platform-fee premium-payment))
        (creator-proceeds (- premium-payment platform-fee))
      )
      ;; Validate option is available for purchase
      (asserts! (not (check-if-option-expired (get expiry-block-height option-details))) ERR-OPTION-EXPIRED)
      (asserts! (is-eq (get current-holder option-details) option-creator) ERR-UNAUTHORIZED)
      (asserts! (not (is-eq tx-sender option-creator)) ERR-UNAUTHORIZED)
      (asserts! (>= (get-user-asset-balance tx-sender (get underlying-asset-contract option-details)) premium-payment) ERR-INSUFFICIENT-BALANCE)
      
      ;; Process premium payment
      (try! (decrease-user-balance tx-sender (get underlying-asset-contract option-details) premium-payment))
      (increase-user-balance option-creator (get underlying-asset-contract option-details) creator-proceeds)
      (increase-user-balance CONTRACT-OWNER (get underlying-asset-contract option-details) platform-fee)
      
      ;; Transfer option ownership to buyer
      (map-set options-registry
        { option-id: option-id }
        (merge option-details { current-holder: tx-sender })
      )
      
      ;; Add option to buyer's portfolio
      (try! (add-option-to-user-list tx-sender option-id))
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - OPTION EXERCISE
(define-public (exercise-option-contract (option-id uint))
  (begin
    ;; Validate option-id first (addresses warning #5)
    (asserts! (validate-option-id option-id) ERR-NOT-FOUND)
    
    (let 
      (
        (option-details (unwrap! (map-get? options-registry { option-id: option-id }) ERR-NOT-FOUND))
        (strike-price (get strike-price-amount option-details))
        (contract-size (get contract-amount option-details))
        (option-type (get option-type option-details))
        (underlying-asset (get underlying-asset-contract option-details))
        (option-creator (get option-creator option-details))
        (exercise-payment (* strike-price contract-size))
      )
      ;; Validate exercise conditions
      (asserts! (is-eq tx-sender (get current-holder option-details)) ERR-UNAUTHORIZED)
      (asserts! (not (get is-exercised option-details)) ERR-OPTION-ALREADY-EXERCISED)
      (asserts! (not (check-if-option-expired (get expiry-block-height option-details))) ERR-OPTION-EXPIRED)
      
      ;; Execute option based on type
      (if (is-eq option-type OPTION-TYPE-CALL)
        ;; CALL OPTION: Holder pays strike price and receives underlying asset
        (begin
          (asserts! (>= (get-user-asset-balance tx-sender underlying-asset) exercise-payment) ERR-INSUFFICIENT-BALANCE)
          (try! (decrease-user-balance tx-sender underlying-asset exercise-payment))
          (increase-user-balance option-creator underlying-asset exercise-payment)
          (increase-user-balance tx-sender underlying-asset contract-size)
        )
        ;; PUT OPTION: Holder delivers asset and receives strike price payment
        (begin
          (asserts! (>= (get-user-asset-balance tx-sender underlying-asset) contract-size) ERR-INSUFFICIENT-BALANCE)
          (try! (decrease-user-balance tx-sender underlying-asset contract-size))
          (increase-user-balance option-creator underlying-asset contract-size)
          (increase-user-balance tx-sender underlying-asset exercise-payment)
        )
      )
      
      ;; Mark option as exercised
      (map-set options-registry
        { option-id: option-id }
        (merge option-details { is-exercised: true })
      )
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - COLLATERAL RECLAIM
(define-public (reclaim-expired-option-collateral (option-id uint))
  (begin
    ;; Validate option-id first (addresses warning #6)
    (asserts! (validate-option-id option-id) ERR-NOT-FOUND)
    
    (let 
      (
        (option-details (unwrap! (map-get? options-registry { option-id: option-id }) ERR-NOT-FOUND))
        (contract-size (get contract-amount option-details))
        (strike-price (get strike-price-amount option-details))
        (option-type (get option-type option-details))
        (underlying-asset (get underlying-asset-contract option-details))
        (locked-collateral (calculate-collateral-amount option-type contract-size strike-price))
      )
      ;; Validate reclaim conditions
      (asserts! (is-eq tx-sender (get option-creator option-details)) ERR-UNAUTHORIZED)
      (asserts! (not (get is-exercised option-details)) ERR-OPTION-ALREADY-EXERCISED)
      (asserts! (check-if-option-expired (get expiry-block-height option-details)) ERR-OPTION-NOT-EXPIRED)
      
      ;; Release collateral back to creator
      (increase-user-balance tx-sender underlying-asset locked-collateral)
      
      ;; Mark option as exercised to prevent double-claiming
      (map-set options-registry
        { option-id: option-id }
        (merge option-details { is-exercised: true })
      )
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - ASSET MANAGEMENT
(define-public (deposit-asset (asset-contract principal) (deposit-amount uint))
  (begin
    ;; Validate inputs (addresses warning #7)
    (asserts! (> deposit-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (validate-asset-contract asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    ;; Note: In production, this would transfer actual tokens from user to contract
    ;; This demo implementation updates internal balance tracking
    (increase-user-balance tx-sender asset-contract deposit-amount)
    (ok true)
  )
)

(define-public (withdraw-asset (asset-contract principal) (withdrawal-amount uint))
  (begin
    ;; Validate inputs (addresses warning #8)
    (asserts! (> withdrawal-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (validate-asset-contract asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    (try! (decrease-user-balance tx-sender asset-contract withdrawal-amount))
    ;; Note: In production, this would transfer actual tokens from contract to user
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - ADMIN
(define-public (update-platform-fee (new-fee-basis-points uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= new-fee-basis-points MAX-PLATFORM-FEE) ERR-INVALID-AMOUNT)
    (var-set platform-fee-basis-points new-fee-basis-points)
    (ok true)
  )
)

;; READ-ONLY FUNCTIONS - OPTION QUERIES
(define-read-only (get-option-details (option-id uint))
  (map-get? options-registry { option-id: option-id })
)

(define-read-only (get-next-option-id)
  (var-get next-option-id)
)

(define-read-only (check-option-expired-status (option-id uint))
  (match (map-get? options-registry { option-id: option-id })
    option-details (check-if-option-expired (get expiry-block-height option-details))
    false
  )
)

(define-read-only (check-option-exercisable (option-id uint))
  (match (map-get? options-registry { option-id: option-id })
    option-details 
      (and 
        (not (get is-exercised option-details))
        (not (check-if-option-expired (get expiry-block-height option-details)))
      )
    false
  )
)

;; READ-ONLY FUNCTIONS - USER QUERIES
(define-read-only (get-user-balance (user-address principal) (asset-contract principal))
  (get-user-asset-balance user-address asset-contract)
)

(define-read-only (get-user-option-portfolio (user-address principal))
  (map-get? user-owned-options { user-address: user-address })
)

;; READ-ONLY FUNCTIONS - PLATFORM QUERIES
(define-read-only (get-current-platform-fee)
  (var-get platform-fee-basis-points)
)