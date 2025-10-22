;; RiskSwap - Peer-to-Peer Insurance Marketplace
;; SIP-009 NFT-based insurance coverage trading platform

;; Define the insurance coverage NFT
(define-non-fungible-token insurance-coverage uint)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant PLATFORM-FEE u250) ;; 2.5% in basis points
(define-constant MAX-FEE u10000) ;; 100% in basis points
(define-constant COVERAGE-TYPE-COLLISION u1)
(define-constant COVERAGE-TYPE-THEFT u2)
(define-constant COVERAGE-TYPE-LIABILITY u3)
(define-constant MAX-PREMIUM u1000000000) ;; 1 billion microSTX
(define-constant MAX-EXPIRY u4102444800) ;; Year 2100

;; Error codes
(define-constant ERR-OWNER-ONLY u100)
(define-constant ERR-NOT-TOKEN-OWNER u101)
(define-constant ERR-INVALID-COVERAGE-TYPE u102)
(define-constant ERR-TOKEN-NOT-FOUND u103)
(define-constant ERR-TRANSFER-FAILED u104)
(define-constant ERR-CONTRACT-PAUSED u105)
(define-constant ERR-LISTING-NOT-FOUND u200)
(define-constant ERR-INVALID-PRICE u201)
(define-constant ERR-INSUFFICIENT-BALANCE u202)
(define-constant ERR-NOT-LISTING-OWNER u203)
(define-constant ERR-SWAP-MISMATCH u204)
(define-constant ERR-INVALID-SWAP-PARTNER u205)
(define-constant ERR-SWAP-NOT-FOUND u206)
(define-constant ERR-INVALID-LISTING-STATUS u207)
(define-constant ERR-FEE-CALCULATION u208)
(define-constant ERR-AMOUNT-MISMATCH u209)
(define-constant ERR-NOT-SWAP-RESPONDER u210)
(define-constant ERR-INVALID-SWAP-STATUS u211)
(define-constant ERR-UNAUTHORIZED-SWAP-CANCEL u212)
(define-constant ERR-NOT-CONTRACT-OWNER u213)
(define-constant ERR-FEE-EXCEEDS-MAX u214)
(define-constant ERR-INVALID-INPUT u215)

;; Data structures
(define-map coverage-metadata
  uint
  {
    coverage-type: uint,
    premium: uint,
    expiry: uint,
    holder: principal,
    created-at: uint
  }
)

(define-map coverage-uri
  uint
  (string-ascii 256)
)

(define-map listings
  uint
  {
    token-id: uint,
    seller: principal,
    price: uint,
    status: (string-ascii 10)
  }
)

(define-map swaps
  uint
  {
    initiator-token: uint,
    responder-token: uint,
    initiator: principal,
    responder: principal,
    status: (string-ascii 10)
  }
)

(define-map user-balances
  principal
  uint
)

;; State variables
(define-data-var next-token-id uint u0)
(define-data-var next-listing-id uint u0)
(define-data-var next-swap-id uint u0)
(define-data-var contract-paused bool false)
(define-data-var platform-fee uint PLATFORM-FEE)

;; Input validation helper functions to eliminate unchecked data warnings
(define-private (is-valid-coverage-type (coverage-type uint))
  (or (is-eq coverage-type COVERAGE-TYPE-COLLISION)
      (or (is-eq coverage-type COVERAGE-TYPE-THEFT)
          (is-eq coverage-type COVERAGE-TYPE-LIABILITY)))
)

(define-private (is-valid-premium (premium uint))
  (and (> premium u0) (<= premium MAX-PREMIUM))
)

(define-private (is-valid-expiry (expiry uint))
  (and (> expiry block-height) (<= expiry MAX-EXPIRY))
)

(define-private (is-valid-principal (principal-val principal))
  (not (is-eq principal-val tx-sender))
)

(define-private (is-valid-uri (uri (string-ascii 256)))
  (> (len uri) u0)
)

;; SIP-009 Functions

;; Get the last token ID
(define-read-only (get-last-token-id)
  (ok (- (var-get next-token-id) u1))
)

;; Get token URI
(define-read-only (get-token-uri (token-id uint))
  (ok (default-to "" (map-get? coverage-uri token-id)))
)

;; Get token owner
(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? insurance-coverage token-id))
)

;; Mint coverage NFT
(define-public (mint-coverage (coverage-type uint) (premium uint) (expiry uint) (recipient principal) (uri (string-ascii 256)))
  (let
    (
      (token-id (var-get next-token-id))
      (validated-coverage-type coverage-type)
      (validated-premium premium)
      (validated-expiry expiry)
      (validated-recipient recipient)
      (validated-uri uri)
    )
    ;; Validate all inputs before using them
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-OWNER-ONLY))
    (asserts! (is-valid-coverage-type validated-coverage-type) (err ERR-INVALID-COVERAGE-TYPE))
    (asserts! (is-valid-premium validated-premium) (err ERR-INVALID-PRICE))
    (asserts! (is-valid-expiry validated-expiry) (err ERR-INVALID-INPUT))
    (asserts! (is-valid-principal validated-recipient) (err ERR-INVALID-INPUT))
    (asserts! (is-valid-uri validated-uri) (err ERR-INVALID-INPUT))

    (try! (nft-mint? insurance-coverage token-id validated-recipient))
    (map-set coverage-metadata token-id {
      coverage-type: validated-coverage-type,
      premium: validated-premium,
      expiry: validated-expiry,
      holder: validated-recipient,
      created-at: block-height
    })
    (map-set coverage-uri token-id validated-uri)
    (var-set next-token-id (+ token-id u1))
    (ok token-id)
  )
)

;; Transfer coverage NFT
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (let
    (
      (validated-sender sender)
      (validated-recipient recipient)
    )
    ;; Validate all inputs before using them
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-eq tx-sender validated-sender) (err ERR-NOT-TOKEN-OWNER))
    (asserts! (is-valid-principal validated-recipient) (err ERR-INVALID-INPUT))
    (asserts! (is-some (nft-get-owner? insurance-coverage token-id)) (err ERR-TOKEN-NOT-FOUND))

    (try! (nft-transfer? insurance-coverage token-id validated-sender validated-recipient))
    (ok true)
  )
)

;; Burn coverage NFT
(define-public (burn-coverage (token-id uint))
  (let
    (
      (owner (nft-get-owner? insurance-coverage token-id))
    )
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some owner) (err ERR-TOKEN-NOT-FOUND))
    (asserts! (is-eq tx-sender (unwrap-panic owner)) (err ERR-NOT-TOKEN-OWNER))

    (try! (nft-burn? insurance-coverage token-id tx-sender))
    (ok true)
  )
)

;; Marketplace Functions

;; Create a listing
(define-public (create-listing (token-id uint) (price uint))
  (let
    (
      (listing-id (var-get next-listing-id))
      (validated-price price)
    )
    ;; Validate price input
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some (nft-get-owner? insurance-coverage token-id)) (err ERR-TOKEN-NOT-FOUND))
    (asserts! (is-eq tx-sender (unwrap-panic (nft-get-owner? insurance-coverage token-id))) (err ERR-NOT-TOKEN-OWNER))
    (asserts! (is-valid-premium validated-price) (err ERR-INVALID-PRICE))

    (map-set listings listing-id {
      token-id: token-id,
      seller: tx-sender,
      price: validated-price,
      status: "active"
    })
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Buy from listing
(define-public (buy-listing (listing-id uint) (amount uint))
  (let
    (
      (listing (map-get? listings listing-id))
      (validated-amount amount)
      (fee (/ (* validated-amount (var-get platform-fee)) u10000))
      (seller-amount (- validated-amount fee))
    )
    ;; Validate amount input
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some listing) (err ERR-LISTING-NOT-FOUND))
    (asserts! (is-valid-premium validated-amount) (err ERR-INVALID-PRICE))
    (asserts! (is-eq (get status (unwrap-panic listing)) "active") (err ERR-INVALID-LISTING-STATUS))
    (asserts! (is-eq validated-amount (get price (unwrap-panic listing))) (err ERR-AMOUNT-MISMATCH))
    (asserts! (>= (get-balance tx-sender) validated-amount) (err ERR-INSUFFICIENT-BALANCE))

    (let
      (
        (seller (get seller (unwrap-panic listing)))
        (token-id (get token-id (unwrap-panic listing)))
      )
      (try! (nft-transfer? insurance-coverage token-id seller tx-sender))
      (map-set user-balances seller (+ (get-balance seller) seller-amount))
      (map-set user-balances tx-sender (- (get-balance tx-sender) validated-amount))
      (map-set listings listing-id (merge (unwrap-panic listing) { status: "sold" }))
      (ok true)
    )
  )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
  (let
    (
      (listing (map-get? listings listing-id))
    )
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some listing) (err ERR-LISTING-NOT-FOUND))
    (asserts! (is-eq tx-sender (get seller (unwrap-panic listing))) (err ERR-NOT-LISTING-OWNER))

    (map-set listings listing-id (merge (unwrap-panic listing) { status: "cancelled" }))
    (ok true)
  )
)

;; Initiate swap
(define-public (initiate-swap (initiator-token uint) (responder principal) (responder-token uint))
  (let
    (
      (swap-id (var-get next-swap-id))
      (validated-responder responder)
    )
    ;; Validate responder principal input
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some (nft-get-owner? insurance-coverage initiator-token)) (err ERR-TOKEN-NOT-FOUND))
    (asserts! (is-eq tx-sender (unwrap-panic (nft-get-owner? insurance-coverage initiator-token))) (err ERR-NOT-TOKEN-OWNER))
    (asserts! (is-valid-principal validated-responder) (err ERR-INVALID-SWAP-PARTNER))
    (asserts! (is-some (nft-get-owner? insurance-coverage responder-token)) (err ERR-TOKEN-NOT-FOUND))
    (asserts! (is-eq validated-responder (unwrap-panic (nft-get-owner? insurance-coverage responder-token))) (err ERR-SWAP-MISMATCH))

    (map-set swaps swap-id {
      initiator-token: initiator-token,
      responder-token: responder-token,
      initiator: tx-sender,
      responder: validated-responder,
      status: "pending"
    })
    (var-set next-swap-id (+ swap-id u1))
    (ok swap-id)
  )
)

;; Accept swap
(define-public (accept-swap (swap-id uint))
  (let
    (
      (swap (map-get? swaps swap-id))
    )
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some swap) (err ERR-SWAP-NOT-FOUND))
    (asserts! (is-eq tx-sender (get responder (unwrap-panic swap))) (err ERR-NOT-SWAP-RESPONDER))
    (asserts! (is-eq (get status (unwrap-panic swap)) "pending") (err ERR-INVALID-SWAP-STATUS))

    (let
      (
        (initiator (get initiator (unwrap-panic swap)))
        (initiator-token (get initiator-token (unwrap-panic swap)))
        (responder-token (get responder-token (unwrap-panic swap)))
      )
      (try! (nft-transfer? insurance-coverage initiator-token initiator tx-sender))
      (try! (nft-transfer? insurance-coverage responder-token tx-sender initiator))
      (map-set swaps swap-id (merge (unwrap-panic swap) { status: "completed" }))
      (ok true)
    )
  )
)

;; Reject swap
(define-public (reject-swap (swap-id uint))
  (let
    (
      (swap (map-get? swaps swap-id))
    )
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some swap) (err ERR-SWAP-NOT-FOUND))
    (asserts! (is-eq tx-sender (get responder (unwrap-panic swap))) (err ERR-NOT-SWAP-RESPONDER))
    (asserts! (is-eq (get status (unwrap-panic swap)) "pending") (err ERR-INVALID-SWAP-STATUS))

    (map-set swaps swap-id (merge (unwrap-panic swap) { status: "rejected" }))
    (ok true)
  )
)

;; Cancel swap
(define-public (cancel-swap (swap-id uint))
  (let
    (
      (swap (map-get? swaps swap-id))
    )
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-some swap) (err ERR-SWAP-NOT-FOUND))
    (asserts! (is-eq tx-sender (get initiator (unwrap-panic swap))) (err ERR-UNAUTHORIZED-SWAP-CANCEL))
    (asserts! (is-eq (get status (unwrap-panic swap)) "pending") (err ERR-INVALID-SWAP-STATUS))

    (map-set swaps swap-id (merge (unwrap-panic swap) { status: "cancelled" }))
    (ok true)
  )
)

;; Balance management
(define-public (deposit (amount uint))
  (let
    (
      (validated-amount amount)
    )
    ;; Validate deposit amount
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-valid-premium validated-amount) (err ERR-INVALID-PRICE))

    (map-set user-balances tx-sender (+ (get-balance tx-sender) validated-amount))
    (ok true)
  )
)

(define-public (withdraw (amount uint))
  (let
    (
      (validated-amount amount)
      (current-balance (get-balance tx-sender))
    )
    ;; Validate withdrawal amount
    (asserts! (not (var-get contract-paused)) (err ERR-CONTRACT-PAUSED))
    (asserts! (is-valid-premium validated-amount) (err ERR-INVALID-PRICE))
    (asserts! (>= current-balance validated-amount) (err ERR-INSUFFICIENT-BALANCE))

    (map-set user-balances tx-sender (- current-balance validated-amount))
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-NOT-CONTRACT-OWNER))
    (asserts! (<= new-fee MAX-FEE) (err ERR-FEE-EXCEEDS-MAX))
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-NOT-CONTRACT-OWNER))
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-NOT-CONTRACT-OWNER))
    (var-set contract-paused false)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-balance (principal-val principal))
  (default-to u0 (map-get? user-balances principal-val))
)

(define-read-only (get-coverage-metadata (token-id uint))
  (map-get? coverage-metadata token-id)
)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings listing-id)
)

(define-read-only (get-swap (swap-id uint))
  (map-get? swaps swap-id)
)

(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)
