;; Local News Distribution Platform
;; A community journalism system with story submission, fact verification,
;; advertising coordination, and subscription management for local media outlets

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))

;; Data Variables
(define-data-var story-counter uint u0)
(define-data-var advertiser-counter uint u0)
(define-data-var subscription-price uint u1000000) ;; 1 STX in microstacks

;; Data Maps
(define-map stories
  uint
  {
    author: principal,
    title: (string-ascii 100),
    content-hash: (string-ascii 64),
    category: (string-ascii 50),
    status: (string-ascii 20), ;; "pending", "verified", "rejected"
    verifier: (optional principal),
    created-at: uint,
    verified-at: (optional uint)
  }
)

(define-map story-votes
  uint
  { upvotes: uint, downvotes: uint }
)

(define-map user-story-votes
  { user: principal, story-id: uint }
  { vote-type: (string-ascii 10) } ;; "up" or "down"
)

(define-map subscribers
  principal
  {
    active: bool,
    subscribed-at: uint,
    expires-at: uint
  }
)

(define-map advertisements
  uint
  {
    advertiser: principal,
    content: (string-ascii 200),
    target-category: (string-ascii 50),
    budget: uint,
    spent: uint,
    active: bool,
    created-at: uint
  }
)

(define-map verifiers
  principal
  { active: bool, reputation-score: uint }
)

;; Story Management Functions
(define-public (submit-story (title (string-ascii 100)) (content-hash (string-ascii 64)) (category (string-ascii 50)))
  (let
    ((story-id (+ (var-get story-counter) u1)))
    (map-set stories story-id {
      author: tx-sender,
      title: title,
      content-hash: content-hash,
      category: category,
      status: "pending",
      verifier: none,
      created-at: stacks-block-height,
      verified-at: none
    })
    (map-set story-votes story-id { upvotes: u0, downvotes: u0 })
    (var-set story-counter story-id)
    (ok story-id)
  )
)

(define-public (verify-story (story-id uint) (approved bool))
  (let
    ((story (unwrap! (map-get? stories story-id) err-not-found))
     (verifier-info (unwrap! (map-get? verifiers tx-sender) err-unauthorized)))
    (asserts! (get active verifier-info) err-unauthorized)
    (asserts! (is-eq (get status story) "pending") (err u106))
    (map-set stories story-id (merge story {
      status: (if approved "verified" "rejected"),
      verifier: (some tx-sender),
      verified-at: (some stacks-block-height)
    }))
    ;; Update verifier reputation
    (map-set verifiers tx-sender (merge verifier-info {
      reputation-score: (+ (get reputation-score verifier-info) u1)
    }))
    (ok approved)
  )
)

(define-public (vote-story (story-id uint) (vote-up bool))
  (let
    ((story (unwrap! (map-get? stories story-id) err-not-found))
     (current-votes (unwrap! (map-get? story-votes story-id) err-not-found))
     (user-vote-key { user: tx-sender, story-id: story-id }))
    (asserts! (is-eq (get status story) "verified") (err u107))
    (asserts! (is-none (map-get? user-story-votes user-vote-key)) (err u108))
    (map-set user-story-votes user-vote-key {
      vote-type: (if vote-up "up" "down")
    })
    (map-set story-votes story-id {
      upvotes: (if vote-up (+ (get upvotes current-votes) u1) (get upvotes current-votes)),
      downvotes: (if vote-up (get downvotes current-votes) (+ (get downvotes current-votes) u1))
    })
    (ok true)
  )
)

;; Subscription Management
(define-public (subscribe)
  (let
    ((subscription-cost (var-get subscription-price)))
    (asserts! (> subscription-cost u0) err-invalid-amount)
    (try! (stx-transfer? subscription-cost tx-sender contract-owner))
    (map-set subscribers tx-sender {
      active: true,
      subscribed-at: stacks-block-height,
      expires-at: (+ stacks-block-height u52560) ;; ~1 year in blocks
    })
    (ok true)
  )
)

(define-public (cancel-subscription)
  (let
    ((subscriber-info (unwrap! (map-get? subscribers tx-sender) err-not-found)))
    (asserts! (get active subscriber-info) (err u109))
    (map-set subscribers tx-sender (merge subscriber-info {
      active: false
    }))
    (ok true)
  )
)

;; Advertisement Management
(define-public (create-advertisement (content (string-ascii 200)) (target-category (string-ascii 50)) (budget uint))
  (let
    ((ad-id (+ (var-get advertiser-counter) u1)))
    (asserts! (> budget u0) err-invalid-amount)
    (try! (stx-transfer? budget tx-sender (as-contract tx-sender)))
    (map-set advertisements ad-id {
      advertiser: tx-sender,
      content: content,
      target-category: target-category,
      budget: budget,
      spent: u0,
      active: true,
      created-at: stacks-block-height
    })
    (var-set advertiser-counter ad-id)
    (ok ad-id)
  )
)

;; Verifier Management
(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set verifiers verifier { active: true, reputation-score: u0 })
    (ok true)
  )
)

(define-public (remove-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set verifiers verifier { active: false, reputation-score: u0 })
    (ok true)
  )
)

;; Administrative Functions
(define-public (update-subscription-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set subscription-price new-price)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-story (story-id uint))
  (map-get? stories story-id)
)

(define-read-only (get-story-votes (story-id uint))
  (map-get? story-votes story-id)
)

(define-read-only (get-subscriber-info (subscriber principal))
  (map-get? subscribers subscriber)
)

(define-read-only (is-subscriber-active (subscriber principal))
  (match (map-get? subscribers subscriber)
    subscriber-info (and (get active subscriber-info) (> (get expires-at subscriber-info) stacks-block-height))
    false
  )
)

(define-read-only (get-advertisement (ad-id uint))
  (map-get? advertisements ad-id)
)

(define-read-only (get-verifier-info (verifier principal))
  (map-get? verifiers verifier)
)

(define-read-only (get-story-counter)
  (var-get story-counter)
)

(define-read-only (get-subscription-price)
  (var-get subscription-price)
)
