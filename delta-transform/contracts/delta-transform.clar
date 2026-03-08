;; FilmDelta Hub - Creative Economy Smart Contract

;; This contract manages:
;;   - Creative work registration with immutable timestamps (Creative DNA)
;;   - Fractional ownership (Delta Tokens) for creative works
;;   - Automated royalty splitting and distribution
;;   - Derivative work tracking
;;   - IP licensing marketplace listings

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-UNAUTHORIZED (err u103))
(define-constant ERR-INVALID-SHARE (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-INVALID-PARAMS (err u106))
(define-constant ERR-DISPUTE-OPEN (err u107))
(define-constant ERR-NO-DISPUTE (err u108))

;; Share basis points: 10000 = 100%
(define-constant BASIS-POINTS u10000)

;; ============================================================
;; Data Maps and Vars
;; ============================================================

;; Tracks the next available work ID
(define-data-var next-work-id uint u1)

;; Primary registry for creative works
;; work-id => work metadata
(define-map creative-works
  { work-id: uint }
  {
    creator: principal,
    title: (string-ascii 256),
    ;; IPFS content hash (CIDv1 as string)
    content-hash: (string-ascii 128),
    ;; Block height at registration = immutable creation timestamp
    registered-at: uint,
    ;; Optional parent work for derivative tracking (0 = original)
    parent-work-id: uint,
    ;; Total supply of fractional shares (basis points)
    total-shares: uint,
    ;; Accumulated STX royalties pending distribution
    royalty-pool: uint,
    ;; Is the work actively listed / published?
    is-active: bool
  }
)

;; Tracks fractional ownership shares per work per holder
;; (work-id, holder) => shares in basis points out of total-shares
(define-map ownership-shares
  { work-id: uint, holder: principal }
  { shares: uint }
)

;; Contributors list for a work, stored as a list of up to 10 entries
;; work-id => list of { contributor, share-bp }
(define-map contributor-splits
  { work-id: uint }
  {
    contributors: (list 10 { contributor: principal, share-bp: uint })
  }
)

;; Licensing marketplace: work-id => license listing
(define-map license-listings
  { work-id: uint }
  {
    price-ustx: uint,
    license-type: (string-ascii 64),
    is-available: bool
  }
)

;; Dispute registry: work-id => dispute record
(define-map disputes
  { work-id: uint }
  {
    raised-by: principal,
    reason: (string-ascii 512),
    raised-at: uint,
    resolved: bool
  }
)

;; Tracks how much STX each principal has already claimed from royalty pools
;; Prevents double-claiming between top-ups
(define-map claimed-royalties
  { work-id: uint, claimant: principal }
  { total-claimed: uint }
)

;; ============================================================
;; Private Helpers
;; ============================================================

;; Validate that sender is the work creator
(define-private (is-work-creator (work-id uint))
  (match (map-get? creative-works { work-id: work-id })
    work (is-eq tx-sender (get creator work))
    false
  )
)

;; Compute a claimant's entitled royalties based on their share
(define-private (compute-entitlement (pool uint) (shares uint) (total-shares uint))
  (if (is-eq total-shares u0)
    u0
    (/ (* pool shares) total-shares)
  )
)

;; ============================================================
;; Public Functions
;; ============================================================

;; --- Work Registration ---

;; Register a new original creative work
;; content-hash: IPFS CID of the work
;; parent-work-id: pass u0 for originals, or a valid ID for derivatives
(define-public (register-work
    (title (string-ascii 256))
    (content-hash (string-ascii 128))
    (parent-work-id uint))
  (let
    (
      (work-id (var-get next-work-id))
    )
    ;; If derivative, parent must exist
    (if (> parent-work-id u0)
      (asserts! (is-some (map-get? creative-works { work-id: parent-work-id })) ERR-NOT-FOUND)
      true
    )
    (map-set creative-works
      { work-id: work-id }
      {
        creator: tx-sender,
        title: title,
        content-hash: content-hash,
        registered-at: block-height,
        parent-work-id: parent-work-id,
        ;; Creator starts with 100% of shares (basis points)
        total-shares: BASIS-POINTS,
        royalty-pool: u0,
        is-active: true
      }
    )
    ;; Creator holds all shares initially
    (map-set ownership-shares
      { work-id: work-id, holder: tx-sender }
      { shares: BASIS-POINTS }
    )
    ;; Default single-contributor split
    (map-set contributor-splits
      { work-id: work-id }
      {
        contributors: (list { contributor: tx-sender, share-bp: BASIS-POINTS })
      }
    )
    (var-set next-work-id (+ work-id u1))
    (ok work-id)
  )
)

;; --- Contributor Splits ---

;; Set contributor revenue splits for a work (creator only)
;; All share-bp values in the list must sum to BASIS-POINTS (10000)
(define-public (set-contributor-splits
    (work-id uint)
    (contributors (list 10 { contributor: principal, share-bp: uint })))
  (begin
    (asserts! (is-work-creator work-id) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? disputes { work-id: work-id })) ERR-DISPUTE-OPEN)
    (map-set contributor-splits
      { work-id: work-id }
      { contributors: contributors }
    )
    (ok true)
  )
)

;; --- Fractional Ownership ---

;; Transfer fractional shares from sender to recipient
(define-public (transfer-shares
    (work-id uint)
    (recipient principal)
    (amount uint))
  (let
    (
      (sender-record (unwrap! (map-get? ownership-shares { work-id: work-id, holder: tx-sender }) ERR-NOT-FOUND))
      (sender-shares (get shares sender-record))
      (recipient-record (default-to { shares: u0 } (map-get? ownership-shares { work-id: work-id, holder: recipient })))
      (recipient-shares (get shares recipient-record))
    )
    (asserts! (>= sender-shares amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-PARAMS)
    (map-set ownership-shares
      { work-id: work-id, holder: tx-sender }
      { shares: (- sender-shares amount) }
    )
    (map-set ownership-shares
      { work-id: work-id, holder: recipient }
      { shares: (+ recipient-shares amount) }
    )
    (ok true)
  )
)

;; --- Royalty Pool ---

;; Deposit STX royalties into the work's pool
;; Anyone (e.g. a streaming platform oracle) can call this
(define-public (deposit-royalties (work-id uint) (amount uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-NOT-FOUND))
      (current-pool (get royalty-pool work))
    )
    (asserts! (> amount u0) ERR-INVALID-PARAMS)
    ;; Transfer STX from caller to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set creative-works
      { work-id: work-id }
      (merge work { royalty-pool: (+ current-pool amount) })
    )
    (ok true)
  )
)

;; Claim royalties proportional to the caller's ownership share
(define-public (claim-royalties (work-id uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-NOT-FOUND))
      (pool (get royalty-pool work))
      (total-shares (get total-shares work))
      (holder-record (unwrap! (map-get? ownership-shares { work-id: work-id, holder: tx-sender }) ERR-NOT-FOUND))
      (holder-shares (get shares holder-record))
      (previously-claimed
        (get total-claimed
          (default-to { total-claimed: u0 }
            (map-get? claimed-royalties { work-id: work-id, claimant: tx-sender }))))
      (entitlement (compute-entitlement pool holder-shares total-shares))
      (claimable (if (> entitlement previously-claimed)
                    (- entitlement previously-claimed)
                    u0))
    )
    (asserts! (> claimable u0) ERR-INSUFFICIENT-BALANCE)
    ;; Send claimable STX from contract to caller
    (try! (as-contract (stx-transfer? claimable tx-sender tx-sender)))
    (map-set claimed-royalties
      { work-id: work-id, claimant: tx-sender }
      { total-claimed: (+ previously-claimed claimable) }
    )
    (ok claimable)
  )
)

;; --- Licensing Marketplace ---

;; List a work for licensing (creator only)
(define-public (list-for-license
    (work-id uint)
    (price-ustx uint)
    (license-type (string-ascii 64)))
  (begin
    (asserts! (is-work-creator work-id) ERR-UNAUTHORIZED)
    (asserts! (> price-ustx u0) ERR-INVALID-PARAMS)
    (map-set license-listings
      { work-id: work-id }
      {
        price-ustx: price-ustx,
        license-type: license-type,
        is-available: true
      }
    )
    (ok true)
  )
)

;; Purchase a license for a work
;; Payment goes directly into the work's royalty pool
(define-public (purchase-license (work-id uint))
  (let
    (
      (listing (unwrap! (map-get? license-listings { work-id: work-id }) ERR-NOT-FOUND))
      (price (get price-ustx listing))
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-NOT-FOUND))
      (current-pool (get royalty-pool work))
    )
    (asserts! (get is-available listing) ERR-UNAUTHORIZED)
    (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
    ;; Add license payment into royalty pool for distribution
    (map-set creative-works
      { work-id: work-id }
      (merge work { royalty-pool: (+ current-pool price) })
    )
    (ok true)
  )
)

;; Delist a license (creator only)
(define-public (delist-license (work-id uint))
  (let
    (
      (listing (unwrap! (map-get? license-listings { work-id: work-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-work-creator work-id) ERR-UNAUTHORIZED)
    (map-set license-listings
      { work-id: work-id }
      (merge listing { is-available: false })
    )
    (ok true)
  )
)

;; --- Dispute Resolution ---

;; Raise a dispute on a work (any principal may raise)
(define-public (raise-dispute
    (work-id uint)
    (reason (string-ascii 512)))
  (begin
    (asserts! (is-some (map-get? creative-works { work-id: work-id })) ERR-NOT-FOUND)
    (asserts! (is-none (map-get? disputes { work-id: work-id })) ERR-ALREADY-EXISTS)
    (map-set disputes
      { work-id: work-id }
      {
        raised-by: tx-sender,
        reason: reason,
        raised-at: block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Resolve a dispute (contract owner / arbiter only)
(define-public (resolve-dispute (work-id uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { work-id: work-id }) ERR-NO-DISPUTE))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (map-set disputes
      { work-id: work-id }
      (merge dispute { resolved: true })
    )
    (ok true)
  )
)

;; --- Work Management ---

;; Deactivate a work (creator only)
(define-public (deactivate-work (work-id uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-work-creator work-id) ERR-UNAUTHORIZED)
    (map-set creative-works
      { work-id: work-id }
      (merge work { is-active: false })
    )
    (ok true)
  )
)

;; ============================================================
;; Read-Only Functions
;; ============================================================

;; Get full work metadata
(define-read-only (get-work (work-id uint))
  (map-get? creative-works { work-id: work-id })
)

;; Get ownership shares for a specific holder
(define-read-only (get-shares (work-id uint) (holder principal))
  (default-to { shares: u0 }
    (map-get? ownership-shares { work-id: work-id, holder: holder }))
)

;; Get contributor splits for a work
(define-read-only (get-contributor-splits (work-id uint))
  (map-get? contributor-splits { work-id: work-id })
)

;; Get license listing for a work
(define-read-only (get-license-listing (work-id uint))
  (map-get? license-listings { work-id: work-id })
)

;; Get dispute record for a work
(define-read-only (get-dispute (work-id uint))
  (map-get? disputes { work-id: work-id })
)

;; Compute claimable royalties for a holder (preview before tx)
(define-read-only (get-claimable-royalties (work-id uint) (holder principal))
  (match (map-get? creative-works { work-id: work-id })
    work
      (let
        (
          (pool (get royalty-pool work))
          (total-shares (get total-shares work))
          (holder-shares (get shares (get-shares work-id holder)))
          (previously-claimed
            (get total-claimed
              (default-to { total-claimed: u0 }
                (map-get? claimed-royalties { work-id: work-id, claimant: holder }))))
          (entitlement (compute-entitlement pool holder-shares total-shares))
        )
        (if (> entitlement previously-claimed)
          (- entitlement previously-claimed)
          u0)
      )
    u0
  )
)

;; Get the next work ID (useful for frontends)
(define-read-only (get-next-work-id)
  (var-get next-work-id)
)
