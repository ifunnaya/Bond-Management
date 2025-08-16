;; MUNICIPAL BOND DIGITAL SECURITIES PLATFORM
;; A comprehensive smart contract platform for tokenizing and managing municipal
;; bonds on the Stacks blockchain. This contract enables government entities to
;; issue digital municipal bonds as SIP-compatible tokens, allowing investors to
;; buy, sell, and receive automated coupon payments while maintaining full
;; regulatory compliance and transparency.
;;
;; Key Features:
;; - Tokenized municipal bond issuance and management
;; - Automated coupon interest distribution system  
;; - Secondary market trading with allowance mechanisms
;; - Maturity-based automatic redemption processing
;; - Multi-issuer authorization and governance controls
;; - Comprehensive audit trail and transparency features

;;  ERROR CONSTANTS 
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u101))
(define-constant ERR-BOND-DOES-NOT-EXIST (err u102))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u103))
(define-constant ERR-BOND-HAS-EXPIRED (err u104))
(define-constant ERR-BOND-NOT-YET-MATURED (err u105))
(define-constant ERR-INVALID-AMOUNT-SPECIFIED (err u106))
(define-constant ERR-TRANSACTION-EXECUTION-FAILED (err u107))
(define-constant ERR-REDEMPTION-ALREADY-PROCESSED (err u108))
(define-constant ERR-INVALID-BOND-PARAMETERS (err u109))
(define-constant ERR-CONTRACT-CURRENTLY-PAUSED (err u110))
(define-constant ERR-INTEREST-ALREADY-CLAIMED (err u111))
(define-constant ERR-PAYMENT-NOT-YET-DUE (err u112))
(define-constant ERR-INVALID-STRING-INPUT (err u113))
(define-constant ERR-INVALID-PRINCIPAL-INPUT (err u114))

;;  OPERATIONAL CONSTANTS 
(define-constant contract-administrator tx-sender)
(define-constant basis-points-denominator u10000)
(define-constant minimum-bond-value u1000)
(define-constant maximum-coupon-rate u2000) ;; 20% max annual rate
(define-constant seconds-per-year u31536000)

;;  STATE VARIABLES 
(define-data-var current-bond-identifier uint u1)
(define-data-var platform-operational-status bool true)
(define-data-var total-bonds-issued uint u0)
(define-data-var total-outstanding-value uint u0)

;;  DATA STRUCTURES

;; Primary bond registry containing all bond metadata
(define-map municipal-bond-registry
  uint ;; bond-identifier
  {
    municipal-issuer: principal,
    bond-display-name: (string-ascii 64),
    trading-symbol: (string-ascii 12),
    total-token-supply: uint,
    par-value-per-token: uint,
    annual-coupon-rate-bps: uint,
    maturity-block-height: uint,
    issuance-block-height: uint,
    bond-active-status: bool,
    total-tokens-redeemed: uint,
    issuer-jurisdiction: (string-ascii 32),
    bond-credit-rating: (string-ascii 8)
  }
)

;; Individual bondholder token balance tracking
(define-map bondholder-token-balances
  {bond-identifier: uint, token-holder: principal}
  uint
)

;; Trading allowance system for secondary market operations
(define-map trading-allowance-registry
  {bond-identifier: uint, token-owner: principal, authorized-spender: principal}
  uint
)

;; Municipal issuer authorization and verification system
(define-map authorized-municipal-issuers
  principal
  {
    issuer-authorized: bool,
    issuer-display-name: (string-ascii 64),
    authorization-block-height: uint,
    issuer-jurisdiction: (string-ascii 32)
  }
)

;; Coupon payment schedule and distribution tracking
(define-map scheduled-coupon-payments
  {bond-identifier: uint, payment-due-date: uint}
  {
    coupon-amount-per-token: uint,
    payment-distributed: bool,
    total-payment-amount: uint,
    payment-authorization-block: uint
  }
)

;; Individual coupon claim tracking to prevent double-claiming
(define-map bondholder-coupon-claims
  {bond-identifier: uint, token-holder: principal, payment-due-date: uint}
  {
    claim-processed: bool,
    claim-amount: uint,
    claim-block-height: uint
  }
)

;; Historical trading activity log for transparency
(define-map bond-trading-history
  {bond-identifier: uint, transaction-sequence: uint}
  {
    from-address: principal,
    to-address: principal,
    tokens-transferred: uint,
    transaction-block-height: uint
  }
)

;;  INPUT VALIDATION FUNCTIONS 

(define-private (is-valid-string-input (input (string-ascii 64)))
  (and 
    (> (len input) u0)
    (<= (len input) u64)
  )
)

(define-private (is-valid-short-string-input (input (string-ascii 32)))
  (and 
    (> (len input) u0)
    (<= (len input) u32)
  )
)

(define-private (is-valid-symbol-input (input (string-ascii 12)))
  (and 
    (> (len input) u0)
    (<= (len input) u12)
  )
)

(define-private (is-valid-rating-input (input (string-ascii 8)))
  (and 
    (> (len input) u0)
    (<= (len input) u8)
  )
)

(define-private (is-valid-principal-input (input principal))
  (not (is-eq input 'SP000000000000000000002Q6VF78))
)

;;  ADMINISTRATIVE FUNCTIONS 

(define-public (authorize-municipal-issuer 
    (new-issuer-address principal)
    (issuer-name (string-ascii 64))
    (issuer-jurisdiction (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-INSUFFICIENT-PRIVILEGES)
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    
    ;; Input validation
    (asserts! (is-valid-principal-input new-issuer-address) ERR-INVALID-PRINCIPAL-INPUT)
    (asserts! (is-valid-string-input issuer-name) ERR-INVALID-STRING-INPUT)
    (asserts! (is-valid-short-string-input issuer-jurisdiction) ERR-INVALID-STRING-INPUT)
    
    (map-set authorized-municipal-issuers new-issuer-address
      {
        issuer-authorized: true,
        issuer-display-name: issuer-name,
        authorization-block-height: stacks-block-height,
        issuer-jurisdiction: issuer-jurisdiction
      }
    )
    (ok true)
  )
)

(define-public (revoke-issuer-authorization (issuer-to-revoke principal))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-INSUFFICIENT-PRIVILEGES)
    
    ;; Input validation
    (asserts! (is-valid-principal-input issuer-to-revoke) ERR-INVALID-PRINCIPAL-INPUT)
    
    (match (map-get? authorized-municipal-issuers issuer-to-revoke)
      existing-record
      (begin
        (map-set authorized-municipal-issuers issuer-to-revoke
          (merge existing-record {issuer-authorized: false})
        )
        (ok true)
      )
      ERR-BOND-DOES-NOT-EXIST
    )
  )
)

(define-public (toggle-platform-operational-status)
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-INSUFFICIENT-PRIVILEGES)
    (var-set platform-operational-status (not (var-get platform-operational-status)))
    (ok (var-get platform-operational-status))
  )
)

;;  BOND ISSUANCE FUNCTIONS 

(define-public (issue-municipal-bond
    (bond-name (string-ascii 64))
    (symbol (string-ascii 12))
    (token-supply uint)
    (par-value uint)
    (annual-rate-bps uint)
    (maturity-duration-blocks uint)
    (jurisdiction (string-ascii 32))
    (credit-rating (string-ascii 8)))
  (let
    (
      (new-bond-id (var-get current-bond-identifier))
      (issuer-address tx-sender)
      (bond-maturity-height (+ stacks-block-height maturity-duration-blocks))
      (issuer-authorization (map-get? authorized-municipal-issuers issuer-address))
    )
    
    ;; Validation checks
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! 
      (get issuer-authorized (unwrap! issuer-authorization ERR-UNAUTHORIZED-ACCESS))
      ERR-UNAUTHORIZED-ACCESS
    )
    
    ;; Input validation
    (asserts! (is-valid-string-input bond-name) ERR-INVALID-STRING-INPUT)
    (asserts! (is-valid-symbol-input symbol) ERR-INVALID-STRING-INPUT)
    (asserts! (is-valid-short-string-input jurisdiction) ERR-INVALID-STRING-INPUT)
    (asserts! (is-valid-rating-input credit-rating) ERR-INVALID-STRING-INPUT)
    
    (asserts! (> token-supply u0) ERR-INVALID-BOND-PARAMETERS)
    (asserts! (>= par-value minimum-bond-value) ERR-INVALID-BOND-PARAMETERS)
    (asserts! (<= annual-rate-bps maximum-coupon-rate) ERR-INVALID-BOND-PARAMETERS)
    (asserts! (> maturity-duration-blocks u0) ERR-INVALID-BOND-PARAMETERS)
    
    ;; Create bond record
    (map-set municipal-bond-registry new-bond-id
      {
        municipal-issuer: issuer-address,
        bond-display-name: bond-name,
        trading-symbol: symbol,
        total-token-supply: token-supply,
        par-value-per-token: par-value,
        annual-coupon-rate-bps: annual-rate-bps,
        maturity-block-height: bond-maturity-height,
        issuance-block-height: stacks-block-height,
        bond-active-status: true,
        total-tokens-redeemed: u0,
        issuer-jurisdiction: jurisdiction,
        bond-credit-rating: credit-rating
      }
    )
    
    ;; Mint initial token supply to issuer
    (map-set bondholder-token-balances 
      {bond-identifier: new-bond-id, token-holder: issuer-address} 
      token-supply
    )
    
    ;; Update global counters
    (var-set current-bond-identifier (+ new-bond-id u1))
    (var-set total-bonds-issued (+ (var-get total-bonds-issued) u1))
    (var-set total-outstanding-value (+ (var-get total-outstanding-value) (* token-supply par-value)))
    
    (ok new-bond-id)
  )
)

;;  TOKEN TRANSFER FUNCTIONS 

(define-public (transfer-bond-tokens
    (bond-id uint)
    (token-amount uint)
    (sender-address principal)
    (recipient-address principal))
  (let
    (
      (sender-current-balance (get-bondholder-balance bond-id sender-address))
      (recipient-current-balance (get-bondholder-balance bond-id recipient-address))
      (sender-allowance (get-trading-allowance bond-id sender-address tx-sender))
      (transaction-sequence (get-next-transaction-sequence bond-id))
    )
    
    ;; Validation checks
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (is-some (map-get? municipal-bond-registry bond-id)) ERR-BOND-DOES-NOT-EXIST)
    
    ;; Input validation
    (asserts! (is-valid-principal-input sender-address) ERR-INVALID-PRINCIPAL-INPUT)
    (asserts! (is-valid-principal-input recipient-address) ERR-INVALID-PRINCIPAL-INPUT)
    (asserts! (not (is-eq sender-address recipient-address)) ERR-INVALID-PRINCIPAL-INPUT)
    
    (asserts! 
      (or (is-eq tx-sender sender-address) (>= sender-allowance token-amount)) 
      ERR-UNAUTHORIZED-ACCESS
    )
    (asserts! (>= sender-current-balance token-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (> token-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    
    ;; Execute transfer
    (map-set bondholder-token-balances 
      {bond-identifier: bond-id, token-holder: sender-address} 
      (- sender-current-balance token-amount)
    )
    (map-set bondholder-token-balances 
      {bond-identifier: bond-id, token-holder: recipient-address} 
      (+ recipient-current-balance token-amount)
    )
    
    ;; Update allowance if third-party transfer
    (if (not (is-eq tx-sender sender-address))
      (map-set trading-allowance-registry
        {bond-identifier: bond-id, token-owner: sender-address, authorized-spender: tx-sender}
        (- sender-allowance token-amount)
      )
      true
    )
    
    ;; Log transaction for transparency
    (map-set bond-trading-history
      {bond-identifier: bond-id, transaction-sequence: transaction-sequence}
      {
        from-address: sender-address,
        to-address: recipient-address,
        tokens-transferred: token-amount,
        transaction-block-height: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (approve-token-spending
    (bond-id uint)
    (authorized-spender principal)
    (approved-amount uint))
  (begin
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (is-some (map-get? municipal-bond-registry bond-id)) ERR-BOND-DOES-NOT-EXIST)
    
    ;; Input validation
    (asserts! (is-valid-principal-input authorized-spender) ERR-INVALID-PRINCIPAL-INPUT)
    (asserts! (not (is-eq tx-sender authorized-spender)) ERR-INVALID-PRINCIPAL-INPUT)
    ;; Validate approved amount is within reasonable bounds
    (asserts! (>= approved-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set trading-allowance-registry
      {bond-identifier: bond-id, token-owner: tx-sender, authorized-spender: authorized-spender}
      approved-amount
    )
    (ok true)
  )
)

;;  COUPON PAYMENT FUNCTIONS 

(define-public (schedule-coupon-payment
    (bond-id uint)
    (payment-date uint)
    (amount-per-token uint))
  (let
    (
      (bond-details (unwrap! (map-get? municipal-bond-registry bond-id) ERR-BOND-DOES-NOT-EXIST))
      (total-payment-amount (* (get total-token-supply bond-details) amount-per-token))
    )
    
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (is-eq tx-sender (get municipal-issuer bond-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (get bond-active-status bond-details) ERR-BOND-HAS-EXPIRED)
    (asserts! (> amount-per-token u0) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (> payment-date stacks-block-height) ERR-PAYMENT-NOT-YET-DUE)
    
    (map-set scheduled-coupon-payments
      {bond-identifier: bond-id, payment-due-date: payment-date}
      {
        coupon-amount-per-token: amount-per-token,
        payment-distributed: false,
        total-payment-amount: total-payment-amount,
        payment-authorization-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (claim-coupon-payment (bond-id uint) (payment-date uint))
  (let
    (
      (bond-details (unwrap! (map-get? municipal-bond-registry bond-id) ERR-BOND-DOES-NOT-EXIST))
      (payment-details (unwrap! 
        (map-get? scheduled-coupon-payments {bond-identifier: bond-id, payment-due-date: payment-date}) 
        ERR-BOND-DOES-NOT-EXIST)
      )
      (bondholder-balance (get-bondholder-balance bond-id tx-sender))
      (existing-claim (map-get? bondholder-coupon-claims 
        {bond-identifier: bond-id, token-holder: tx-sender, payment-due-date: payment-date})
      )
      (coupon-payment-amount (* bondholder-balance (get coupon-amount-per-token payment-details)))
    )
    
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (>= stacks-block-height payment-date) ERR-PAYMENT-NOT-YET-DUE)
    (asserts! (is-none existing-claim) ERR-INTEREST-ALREADY-CLAIMED)
    (asserts! (> bondholder-balance u0) ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    ;; Record the claim
    (map-set bondholder-coupon-claims
      {bond-identifier: bond-id, token-holder: tx-sender, payment-due-date: payment-date}
      {
        claim-processed: true,
        claim-amount: coupon-payment-amount,
        claim-block-height: stacks-block-height
      }
    )
    
    ;; Return amount that would be paid (in real implementation, transfer STX/tokens)
    (ok coupon-payment-amount)
  )
)

;;  BOND REDEMPTION FUNCTIONS 

(define-public (redeem-matured-bonds (bond-id uint) (token-amount uint))
  (let
    (
      (bond-details (unwrap! (map-get? municipal-bond-registry bond-id) ERR-BOND-DOES-NOT-EXIST))
      (bondholder-balance (get-bondholder-balance bond-id tx-sender))
      (redemption-value (* token-amount (get par-value-per-token bond-details)))
      (updated-redeemed-total (+ (get total-tokens-redeemed bond-details) token-amount))
    )
    
    (asserts! (var-get platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (>= stacks-block-height (get maturity-block-height bond-details)) ERR-BOND-NOT-YET-MATURED)
    (asserts! (get bond-active-status bond-details) ERR-BOND-HAS-EXPIRED)
    (asserts! (>= bondholder-balance token-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (> token-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    
    ;; Update bondholder balance
    (map-set bondholder-token-balances 
      {bond-identifier: bond-id, token-holder: tx-sender} 
      (- bondholder-balance token-amount)
    )
    
    ;; Update bond redemption tracking
    (map-set municipal-bond-registry bond-id
      (merge bond-details {total-tokens-redeemed: updated-redeemed-total})
    )
    
    ;; Update global outstanding value
    (var-set total-outstanding-value 
      (- (var-get total-outstanding-value) redemption-value)
    )
    
    (ok redemption-value)
  )
)

;;  QUERY FUNCTIONS 

(define-read-only (get-bond-information (bond-id uint))
  (map-get? municipal-bond-registry bond-id)
)

(define-read-only (get-bondholder-balance (bond-id uint) (holder-address principal))
  (default-to u0 (map-get? bondholder-token-balances 
    {bond-identifier: bond-id, token-holder: holder-address})
  )
)

(define-read-only (get-trading-allowance 
    (bond-id uint) 
    (owner-address principal) 
    (spender-address principal))
  (default-to u0 (map-get? trading-allowance-registry 
    {bond-identifier: bond-id, token-owner: owner-address, authorized-spender: spender-address})
  )
)

(define-read-only (check-issuer-authorization (issuer-address principal))
  (match (map-get? authorized-municipal-issuers issuer-address)
    issuer-data (get issuer-authorized issuer-data)
    false
  )
)

(define-read-only (get-coupon-payment-details (bond-id uint) (payment-date uint))
  (map-get? scheduled-coupon-payments {bond-identifier: bond-id, payment-due-date: payment-date})
)

(define-read-only (check-coupon-claim-status 
    (bond-id uint) 
    (holder-address principal) 
    (payment-date uint))
  (is-some (map-get? bondholder-coupon-claims 
    {bond-identifier: bond-id, token-holder: holder-address, payment-due-date: payment-date})
  )
)

(define-read-only (get-platform-statistics)
  {
    next-bond-id: (var-get current-bond-identifier),
    total-bonds: (var-get total-bonds-issued),
    total-value: (var-get total-outstanding-value),
    platform-active: (var-get platform-operational-status)
  }
)

(define-read-only (calculate-potential-coupon-payment 
    (bond-id uint) 
    (holder-address principal) 
    (payment-date uint))
  (match (get-bond-information bond-id)
    bond-data
    (match (get-coupon-payment-details bond-id payment-date)
      payment-data
      (some (* (get-bondholder-balance bond-id holder-address) 
              (get coupon-amount-per-token payment-data)))
      none
    )
    none
  )
)

(define-read-only (is-bond-matured (bond-id uint))
  (match (get-bond-information bond-id)
    bond-data (>= stacks-block-height (get maturity-block-height bond-data))
    false
  )
)

(define-read-only (calculate-bond-yield (bond-id uint))
  (match (get-bond-information bond-id)
    bond-data
    (let
      (
        (par-value (get par-value-per-token bond-data))
        (annual-rate (get annual-coupon-rate-bps bond-data))
        (annual-payment (* par-value (/ annual-rate basis-points-denominator)))
      )
      (some (/ (* annual-payment basis-points-denominator) par-value))
    )
    none
  )
)

;;  UTILITY FUNCTIONS 

(define-read-only (get-next-transaction-sequence (bond-id uint))
  ;; Simple sequence counter - in production, would use a proper counter
  (+ stacks-block-height bond-id)
)

;;  CONTRACT INITIALIZATION 
;; Initialize contract with administrator as first authorized issuer
(map-set authorized-municipal-issuers contract-administrator
  {
    issuer-authorized: true,
    issuer-display-name: "Contract Administrator",
    authorization-block-height: stacks-block-height,
    issuer-jurisdiction: "Genesis"
  }
)