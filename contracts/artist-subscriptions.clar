;; Artist Revenue Platform - Direct-to-fan subscription and content delivery system
;; Enables artists to manage subscriptions, deliver exclusive content, and share revenue transparently

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ARTIST_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u102))
(define-constant ERR_SUBSCRIPTION_NOT_ACTIVE (err u103))
(define-constant ERR_CONTENT_NOT_FOUND (err u104))
(define-constant ERR_ALREADY_SUBSCRIBED (err u105))
(define-constant REVENUE_SHARE_PERCENTAGE u85) ;; Artist gets 85%, platform gets 15%

;; Data structures
(define-map artists principal 
  {
    name: (string-ascii 50),
    description: (string-ascii 500),
    subscription-price: uint,
    total-subscribers: uint,
    total-revenue: uint,
    is-active: bool
  }
)

(define-map subscriptions {subscriber: principal, artist: principal}
  {
    start-block: uint,
    end-block: uint,
    amount-paid: uint,
    is-active: bool
  }
)

(define-map exclusive-content uint
  {
    artist: principal,
    title: (string-ascii 100),
    content-hash: (string-ascii 64),
    tier-required: uint,
    created-at: uint
  }
)

(define-data-var next-content-id uint u1)
(define-data-var platform-revenue uint u0)

;; Private functions
(define-private (is-artist-registered (artist principal))
  (is-some (map-get? artists artist))
)

(define-private (calculate-artist-revenue (total-amount uint))
  (/ (* total-amount REVENUE_SHARE_PERCENTAGE) u100)
)

(define-private (calculate-platform-revenue (total-amount uint))
  (- total-amount (calculate-artist-revenue total-amount))
)

;; Public functions

;; Register as an artist
(define-public (register-artist (name (string-ascii 50)) (description (string-ascii 500)) (subscription-price uint))
  (begin
    (asserts! (is-none (map-get? artists tx-sender)) ERR_ALREADY_SUBSCRIBED)
    (map-set artists tx-sender
      {
        name: name,
        description: description,
        subscription-price: subscription-price,
        total-subscribers: u0,
        total-revenue: u0,
        is-active: true
      }
    )
    (ok true)
  )
)

;; Subscribe to an artist
(define-public (subscribe-to-artist (artist principal) (duration-blocks uint))
  (let (
    (artist-data (unwrap! (map-get? artists artist) ERR_ARTIST_NOT_FOUND))
    (subscription-cost (* (get subscription-price artist-data) duration-blocks))
    (artist-revenue (calculate-artist-revenue subscription-cost))
    (platform-fee (calculate-platform-revenue subscription-cost))
  )
    (asserts! (get is-active artist-data) ERR_ARTIST_NOT_FOUND)
    (asserts! (>= (stx-get-balance tx-sender) subscription-cost) ERR_INSUFFICIENT_PAYMENT)
    
    ;; Transfer payment
    (try! (stx-transfer? artist-revenue tx-sender artist))
    (try! (stx-transfer? platform-fee tx-sender CONTRACT_OWNER))
    
    ;; Update platform revenue tracking
    (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
    
    ;; Create/update subscription
    (map-set subscriptions {subscriber: tx-sender, artist: artist}
      {
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        amount-paid: subscription-cost,
        is-active: true
      }
    )
    
    ;; Update artist stats
    (map-set artists artist
      (merge artist-data {
        total-subscribers: (+ (get total-subscribers artist-data) u1),
        total-revenue: (+ (get total-revenue artist-data) artist-revenue)
      })
    )
    
    (ok subscription-cost)
  )
)

;; Add exclusive content
(define-public (add-exclusive-content (title (string-ascii 100)) (content-hash (string-ascii 64)) (tier-required uint))
  (let (
    (content-id (var-get next-content-id))
  )
    (asserts! (is-artist-registered tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set exclusive-content content-id
      {
        artist: tx-sender,
        title: title,
        content-hash: content-hash,
        tier-required: tier-required,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

;; Access exclusive content (requires active subscription)
(define-public (access-content (content-id uint))
  (let (
    (content-data (unwrap! (map-get? exclusive-content content-id) ERR_CONTENT_NOT_FOUND))
    (artist (get artist content-data))
    (subscription-data (unwrap! (map-get? subscriptions {subscriber: tx-sender, artist: artist}) ERR_SUBSCRIPTION_NOT_ACTIVE))
  )
    (asserts! (get is-active subscription-data) ERR_SUBSCRIPTION_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get end-block subscription-data)) ERR_SUBSCRIPTION_NOT_ACTIVE)
    
    (ok content-data)
  )
)

;; Update artist profile
(define-public (update-artist-profile (name (string-ascii 50)) (description (string-ascii 500)) (new-price uint))
  (let (
    (current-data (unwrap! (map-get? artists tx-sender) ERR_NOT_AUTHORIZED))
  )
    (map-set artists tx-sender
      (merge current-data {
        name: name,
        description: description,
        subscription-price: new-price
      })
    )
    (ok true)
  )
)

;; Toggle artist active status
(define-public (toggle-artist-status)
  (let (
    (current-data (unwrap! (map-get? artists tx-sender) ERR_NOT_AUTHORIZED))
  )
    (map-set artists tx-sender
      (merge current-data {
        is-active: (not (get is-active current-data))
      })
    )
    (ok (not (get is-active current-data)))
  )
)

;; Read-only functions

(define-read-only (get-artist-info (artist principal))
  (map-get? artists artist)
)

(define-read-only (get-subscription-info (subscriber principal) (artist principal))
  (map-get? subscriptions {subscriber: subscriber, artist: artist})
)

(define-read-only (get-content-info (content-id uint))
  (map-get? exclusive-content content-id)
)

(define-read-only (is-subscription-active (subscriber principal) (artist principal))
  (match (map-get? subscriptions {subscriber: subscriber, artist: artist})
    subscription-data 
      (and 
        (get is-active subscription-data)
        (< stacks-block-height (get end-block subscription-data))
      )
    false
  )
)

(define-read-only (get-platform-revenue)
  (var-get platform-revenue)
)
