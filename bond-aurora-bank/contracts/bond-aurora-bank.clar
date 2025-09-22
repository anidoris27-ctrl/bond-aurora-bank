;; Bond Aurora Bank - Tri-Token DeFi Protocol
;; AURORA (Stablecoin), BOND (Backing Token), PRISM (Governance Token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-not-authorized (err u103))
(define-constant err-price-deviation (err u104))

;; Token definitions
(define-fungible-token aurora)
(define-fungible-token bond)
(define-fungible-token prism)

;; Data variables
(define-data-var contract-owner-var principal contract-owner)
(define-data-var total-collateral uint u0)
(define-data-var aurora-price uint u1000000) ;; Price in micro-units (1.000000)
(define-data-var bond-price uint u1000000)
(define-data-var emergency-mode bool false)
(define-data-var collateral-ratio uint u150) ;; 150% collateralization ratio

;; Data maps
(define-map user-collateral principal uint)
(define-map user-debt principal uint)
(define-map governance-votes principal uint)
(define-map yield-balances principal uint)

;; Private functions
(define-private (is-owner)
  (is-eq tx-sender (var-get contract-owner-var)))

(define-private (calculate-max-mint (collateral-amount uint))
  (/ (* collateral-amount u100) (var-get collateral-ratio)))

(define-private (is-valid-amount (amount uint))
  (> amount u0))

;; Public functions

;; Mint AURORA stablecoin by depositing STX as collateral
(define-public (mint-aurora (collateral-amount uint) (mint-amount uint))
  (let (
    (current-collateral (default-to u0 (map-get? user-collateral tx-sender)))
    (current-debt (default-to u0 (map-get? user-debt tx-sender)))
    (max-mintable (calculate-max-mint (+ current-collateral collateral-amount)))
  )
    (asserts! (is-valid-amount collateral-amount) err-invalid-amount)
    (asserts! (is-valid-amount mint-amount) err-invalid-amount)
    (asserts! (<= (+ current-debt mint-amount) max-mintable) err-insufficient-balance)
    
    ;; Transfer STX collateral to contract
    (try! (stx-transfer? collateral-amount tx-sender (as-contract tx-sender)))
    
    ;; Update user collateral and debt
    (map-set user-collateral tx-sender (+ current-collateral collateral-amount))
    (map-set user-debt tx-sender (+ current-debt mint-amount))
    
    ;; Update total collateral
    (var-set total-collateral (+ (var-get total-collateral) collateral-amount))
    
    ;; Mint AURORA tokens
    (try! (ft-mint? aurora mint-amount tx-sender))
    
    (ok mint-amount)))

;; Burn AURORA to reduce debt and potentially withdraw collateral
(define-public (burn-aurora (burn-amount uint) (withdraw-collateral uint))
  (let (
    (current-debt (default-to u0 (map-get? user-debt tx-sender)))
    (current-collateral (default-to u0 (map-get? user-collateral tx-sender)))
    (new-debt (- current-debt burn-amount))
    (new-collateral (- current-collateral withdraw-collateral))
    (required-collateral (/ (* new-debt (var-get collateral-ratio)) u100))
  )
    (asserts! (is-valid-amount burn-amount) err-invalid-amount)
    (asserts! (>= current-debt burn-amount) err-insufficient-balance)
    (asserts! (>= current-collateral withdraw-collateral) err-insufficient-balance)
    (asserts! (>= new-collateral required-collateral) err-insufficient-balance)
    
    ;; Burn AURORA tokens
    (try! (ft-burn? aurora burn-amount tx-sender))
    
    ;; Update user debt and collateral
    (map-set user-debt tx-sender new-debt)
    (map-set user-collateral tx-sender new-collateral)
    
    ;; Update total collateral
    (var-set total-collateral (- (var-get total-collateral) withdraw-collateral))
    
    ;; Transfer collateral back to user if requested
    (if (> withdraw-collateral u0)
      (try! (as-contract (stx-transfer? withdraw-collateral tx-sender tx-sender)))
      true)
    
    (ok burn-amount)))

;; Mint BOND tokens (deflationary backing token)
(define-public (mint-bond (amount uint))
  (begin
    (asserts! (is-owner) err-owner-only)
    (asserts! (is-valid-amount amount) err-invalid-amount)
    (try! (ft-mint? bond amount tx-sender))
    (ok amount)))

;; Mint PRISM governance tokens
(define-public (mint-prism (recipient principal) (amount uint))
  (begin
    (asserts! (is-owner) err-owner-only)
    (asserts! (is-valid-amount amount) err-invalid-amount)
    (try! (ft-mint? prism amount recipient))
    (ok amount)))

;; Stake BOND tokens for yield
(define-public (stake-bond (amount uint))
  (let (
    (current-yield (default-to u0 (map-get? yield-balances tx-sender)))
  )
    (asserts! (is-valid-amount amount) err-invalid-amount)
    (try! (ft-burn? bond amount tx-sender))
    (map-set yield-balances tx-sender (+ current-yield amount))
    (ok amount)))

;; Emergency functions
(define-public (toggle-emergency-mode)
  (begin
    (asserts! (is-owner) err-owner-only)
    (var-set emergency-mode (not (var-get emergency-mode)))
    (ok (var-get emergency-mode))))

;; Price oracle functions (simplified)
(define-public (update-aurora-price (new-price uint))
  (begin
    (asserts! (is-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-amount)
    (var-set aurora-price new-price)
    (ok new-price)))

(define-public (update-bond-price (new-price uint))
  (begin
    (asserts! (is-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-amount)
    (var-set bond-price new-price)
    (ok new-price)))

;; Governance voting
(define-public (cast-vote (proposal-id uint) (vote-weight uint))
  (let (
    (prism-balance (ft-get-balance prism tx-sender))
  )
    (asserts! (>= prism-balance vote-weight) err-insufficient-balance)
    (map-set governance-votes tx-sender vote-weight)
    (ok vote-weight)))

;; Read-only functions
(define-read-only (get-aurora-balance (user principal))
  (ft-get-balance aurora user))

(define-read-only (get-bond-balance (user principal))
  (ft-get-balance bond user))

(define-read-only (get-prism-balance (user principal))
  (ft-get-balance prism user))

(define-read-only (get-user-collateral (user principal))
  (default-to u0 (map-get? user-collateral user)))

(define-read-only (get-user-debt (user principal))
  (default-to u0 (map-get? user-debt user)))

(define-read-only (get-yield-balance (user principal))
  (default-to u0 (map-get? yield-balances user)))

(define-read-only (get-aurora-price)
  (var-get aurora-price))

(define-read-only (get-bond-price)
  (var-get bond-price))

(define-read-only (get-collateral-ratio)
  (var-get collateral-ratio))

(define-read-only (get-total-collateral)
  (var-get total-collateral))

(define-read-only (get-emergency-mode)
  (var-get emergency-mode))

(define-read-only (get-contract-owner)
  (var-get contract-owner-var))

;; Transfer ownership
(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-owner) err-owner-only)
    (var-set contract-owner-var new-owner)
    (ok new-owner)))

;; Initialize contract (called once after deployment)
(define-public (initialize)
  (begin
    (asserts! (is-owner) err-owner-only)
    ;; Initial token minting for liquidity
    (try! (ft-mint? prism u1000000 contract-owner))
    (try! (ft-mint? bond u500000 contract-owner))
    (ok true)))