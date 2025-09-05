;; Gaming Asset IP Marketplace Smart Contract
;; A marketplace for trading gaming asset intellectual property as NFTs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-listing-not-found (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-insufficient-payment (err u104))
(define-constant err-token-not-for-sale (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-invalid-price (err u107))
(define-constant err-self-transfer (err u108))
(define-constant err-payment-failed (err u109))
(define-constant err-royalty-payment-failed (err u110))
(define-constant err-fee-payment-failed (err u111))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var marketplace-fee uint u250) ;; 2.5% fee (250 basis points)
(define-data-var mint-counter uint u0) ;; Counter for tracking mint order

;; Data Maps
(define-map tokens 
  { token-id: uint }
  {
    owner: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    asset-type: (string-ascii 32), ;; "character", "weapon", "environment", etc.
    metadata-uri: (string-ascii 256),
    royalty-percentage: uint, ;; basis points (e.g., 500 = 5%)
    creator: principal,
    minted-at: uint
  })

(define-map token-approvals
  { token-id: uint }
  { approved: principal })

(define-map operator-approvals
  { owner: principal, operator: principal }
  { approved: bool })

(define-map listings
  { token-id: uint }
  {
    seller: principal,
    price: uint,
    listed-at: uint,
    active: bool
  })

(define-map user-balances
  { owner: principal }
  { balance: uint })

;; Private Functions
(define-private (is-owner (token-id uint) (user principal))
  (match (map-get? tokens { token-id: token-id })
    token-data (is-eq (get owner token-data) user)
    false))

(define-private (is-approved-or-owner (token-id uint) (user principal))
  (or 
    (is-owner token-id user)
    (match (map-get? token-approvals { token-id: token-id })
      approval (is-eq (get approved approval) user)
      false)
    (default-to false 
      (get approved (map-get? operator-approvals { owner: (get-token-owner token-id), operator: user })))))

(define-private (get-token-owner (token-id uint))
  (default-to contract-owner 
    (get owner (map-get? tokens { token-id: token-id }))))

(define-private (transfer-token (token-id uint) (sender principal) (recipient principal))
  (let ((token-data (unwrap! (map-get? tokens { token-id: token-id }) err-token-not-found)))
    (asserts! (is-eq sender (get owner token-data)) err-not-token-owner)
    (asserts! (not (is-eq sender recipient)) err-self-transfer)
    
    ;; Update token owner
    (map-set tokens { token-id: token-id }
      (merge token-data { owner: recipient }))
    
    ;; Clear approvals
    (map-delete token-approvals { token-id: token-id })
    
    ;; Update balances
    (map-set user-balances { owner: sender }
      { balance: (- (get-balance sender) u1) })
    (map-set user-balances { owner: recipient }
      { balance: (+ (get-balance recipient) u1) })
    
    (ok true)))

(define-private (get-balance (user principal))
  (default-to u0 
    (get balance (map-get? user-balances { owner: user }))))

;; Read-only Functions
(define-read-only (get-token-info (token-id uint))
  (map-get? tokens { token-id: token-id }))

(define-read-only (get-token-uri (token-id uint))
  (match (map-get? tokens { token-id: token-id })
    token-data (ok (get metadata-uri token-data))
    err-token-not-found))

(define-read-only (get-owner (token-id uint))
  (match (map-get? tokens { token-id: token-id })
    token-data (ok (get owner token-data))
    err-token-not-found))

(define-read-only (get-approved (token-id uint))
  (match (map-get? token-approvals { token-id: token-id })
    approval (ok (some (get approved approval)))
    (ok none)))

(define-read-only (is-approved-for-all (owner principal) (operator principal))
  (default-to false
    (get approved (map-get? operator-approvals { owner: owner, operator: operator }))))

(define-read-only (get-balance-of (owner principal))
  (ok (get-balance owner)))

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id)))

(define-read-only (get-listing (token-id uint))
  (map-get? listings { token-id: token-id }))

(define-read-only (get-marketplace-fee)
  (ok (var-get marketplace-fee)))

;; Public Functions

;; Mint a new gaming asset IP token
(define-public (mint (recipient principal) (title (string-ascii 64)) 
                    (description (string-ascii 256)) (asset-type (string-ascii 32))
                    (metadata-uri (string-ascii 256)) (royalty-percentage uint))
  (let ((token-id (+ (var-get last-token-id) u1))
        (current-counter (+ (var-get mint-counter) u1)))
    (asserts! (<= royalty-percentage u1000) err-invalid-price) ;; Max 10% royalty
    
    ;; Create token
    (map-set tokens { token-id: token-id }
      {
        owner: recipient,
        title: title,
        description: description,
        asset-type: asset-type,
        metadata-uri: metadata-uri,
        royalty-percentage: royalty-percentage,
        creator: tx-sender,
        minted-at: current-counter
      })
    
    ;; Update balance
    (map-set user-balances { owner: recipient }
      { balance: (+ (get-balance recipient) u1) })
    
    ;; Update counters
    (var-set last-token-id token-id)
    (var-set mint-counter current-counter)
    
    (print { event: "mint", token-id: token-id, recipient: recipient, creator: tx-sender })
    (ok token-id)))

;; Transfer token
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-approved-or-owner token-id tx-sender) err-unauthorized)
    (try! (transfer-token token-id sender recipient))
    (print { event: "transfer", token-id: token-id, sender: sender, recipient: recipient })
    (ok true)))

;; Approve another user to transfer a specific token
(define-public (approve (spender principal) (token-id uint))
  (let ((owner (unwrap! (get-owner token-id) err-token-not-found)))
    (asserts! (or (is-eq tx-sender owner) 
                  (is-approved-for-all owner tx-sender)) err-unauthorized)
    (map-set token-approvals { token-id: token-id }
      { approved: spender })
    (print { event: "approval", owner: owner, approved: spender, token-id: token-id })
    (ok true)))

;; Set approval for all tokens
(define-public (set-approval-for-all (operator principal) (approved bool))
  (begin
    (map-set operator-approvals { owner: tx-sender, operator: operator }
      { approved: approved })
    (print { event: "approval-for-all", owner: tx-sender, operator: operator, approved: approved })
    (ok true)))

;; List token for sale
(define-public (list-for-sale (token-id uint) (price uint))
  (let ((token-data (unwrap! (map-get? tokens { token-id: token-id }) err-token-not-found))
        (current-counter (var-get mint-counter)))
    (asserts! (is-owner token-id tx-sender) err-not-token-owner)
    (asserts! (> price u0) err-invalid-price)
    
    (map-set listings { token-id: token-id }
      {
        seller: tx-sender,
        price: price,
        listed-at: current-counter,
        active: true
      })
    
    (print { event: "listed", token-id: token-id, seller: tx-sender, price: price })
    (ok true)))

;; Remove listing
(define-public (unlist (token-id uint))
  (let ((listing (unwrap! (map-get? listings { token-id: token-id }) err-listing-not-found)))
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    
    (map-set listings { token-id: token-id }
      (merge listing { active: false }))
    
    (print { event: "unlisted", token-id: token-id, seller: tx-sender })
    (ok true)))

;; Helper function for STX transfers
(define-private (execute-stx-transfer (amount uint) (sender principal) (recipient principal))
  (stx-transfer? amount sender recipient))

;; Buy listed token
(define-public (buy (token-id uint) (payment uint))
  (let ((listing (unwrap! (map-get? listings { token-id: token-id }) err-listing-not-found))
        (token-data (unwrap! (map-get? tokens { token-id: token-id }) err-token-not-found))
        (seller (get seller listing))
        (price (get price listing))
        (marketplace-fee-amount (/ (* price (var-get marketplace-fee)) u10000))
        (royalty-amount (/ (* price (get royalty-percentage token-data)) u10000))
        (seller-amount (- (- price marketplace-fee-amount) royalty-amount)))
    
    (asserts! (get active listing) err-token-not-for-sale)
    (asserts! (>= payment price) err-insufficient-payment)
    (asserts! (not (is-eq tx-sender seller)) err-self-transfer)
    
    ;; Execute all transfers step by step
    (match (execute-stx-transfer seller-amount tx-sender seller)
      success-seller-transfer
        (match (if (and (> royalty-amount u0) (not (is-eq seller (get creator token-data))))
                 (execute-stx-transfer royalty-amount tx-sender (get creator token-data))
                 (ok true))
          success-royalty-transfer
            (match (if (> marketplace-fee-amount u0)
                     (execute-stx-transfer marketplace-fee-amount tx-sender contract-owner)
                     (ok true))
              success-fee-transfer
                (match (transfer-token token-id seller tx-sender)
                  success-token-transfer
                    (begin
                      (map-set listings { token-id: token-id }
                        (merge listing { active: false }))
                      (print { 
                        event: "purchase", 
                        token-id: token-id, 
                        buyer: tx-sender, 
                        seller: seller, 
                        price: price,
                        royalty-amount: royalty-amount,
                        marketplace-fee: marketplace-fee-amount
                      })
                      (ok true))
                  error-token-transfer (err error-token-transfer))
              error-fee-transfer err-fee-payment-failed)
          error-royalty-transfer err-royalty-payment-failed)
      error-seller-transfer err-payment-failed)))

;; Admin Functions

;; Update marketplace fee (only contract owner)
(define-public (set-marketplace-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-price) ;; Max 10% fee
    (var-set marketplace-fee new-fee)
    (print { event: "fee-updated", new-fee: new-fee })
    (ok true)))

;; Emergency functions for contract owner
(define-public (emergency-delist (token-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((listing (unwrap! (map-get? listings { token-id: token-id }) err-listing-not-found)))
      (map-set listings { token-id: token-id }
        (merge listing { active: false }))
      (print { event: "emergency-delist", token-id: token-id })
      (ok true))))

;; Get contract stats
(define-read-only (get-contract-stats)
  (ok {
    total-tokens: (var-get last-token-id),
    marketplace-fee: (var-get marketplace-fee),
    contract-owner: contract-owner,
    mint-counter: (var-get mint-counter)
  }))