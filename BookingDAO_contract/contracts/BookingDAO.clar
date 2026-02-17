;; title: BookingDAO
;; version: 1.0.0
;; summary: Artist booking governance with community-driven curation and reputation-scored partnership approvals
;; description:
;;   BookingDAO is a decentralised autonomous organisation for artist booking management.
;;   Community members stake reputation to curate artists, vote on partnership proposals,
;;   and approve bookings. Reputation scores gate participation and improve over time
;;   through positive contributions.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED          (err u100))
(define-constant ERR-ALREADY-MEMBER          (err u101))
(define-constant ERR-NOT-MEMBER              (err u102))
(define-constant ERR-ARTIST-EXISTS           (err u103))
(define-constant ERR-ARTIST-NOT-FOUND        (err u104))
(define-constant ERR-PROPOSAL-NOT-FOUND      (err u105))
(define-constant ERR-PROPOSAL-CLOSED         (err u106))
(define-constant ERR-ALREADY-VOTED           (err u107))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u108))
(define-constant ERR-BOOKING-NOT-FOUND       (err u109))
(define-constant ERR-BOOKING-NOT-PENDING     (err u110))
(define-constant ERR-INVALID-PARAMETER       (err u111))
(define-constant ERR-ARTIST-NOT-CURATED      (err u112))
(define-constant ERR-VOTING-OPEN             (err u113))

;; Governance thresholds
(define-constant MIN-REPUTATION-TO-JOIN         u10)
(define-constant MIN-REPUTATION-TO-PROPOSE      u50)
(define-constant MIN-REPUTATION-TO-CURATE       u30)
(define-constant MIN-REPUTATION-TO-VOTE         u10)
(define-constant PROPOSAL-VOTING-PERIOD         u1440)   ;; ~10 days in blocks
(define-constant APPROVAL-QUORUM-PERCENT        u51)     ;; majority required
(define-constant MAX-REPUTATION                 u1000)
(define-constant REPUTATION-VOTE-REWARD         u2)
(define-constant REPUTATION-PROPOSAL-REWARD     u5)
(define-constant REPUTATION-CURATE-REWARD       u3)
(define-constant REPUTATION-SLASH-AMOUNT        u10)

;; Booking statuses
(define-constant STATUS-PENDING    u0)
(define-constant STATUS-APPROVED   u1)
(define-constant STATUS-REJECTED   u2)
(define-constant STATUS-CANCELLED  u3)

;; Proposal types
(define-constant PROPOSAL-PARTNERSHIP  u0)
(define-constant PROPOSAL-PARAMETER   u1)
(define-constant PROPOSAL-EXPULSION   u2)

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var member-count     uint u0)
(define-data-var artist-count     uint u0)
(define-data-var proposal-count   uint u0)
(define-data-var booking-count    uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Members: any principal that has joined the DAO
(define-map members
  principal
  {
    reputation:   uint,
    joined-at:    uint,
    votes-cast:   uint,
    proposals:    uint,
    bookings:     uint,
    is-active:    bool
  }
)

;; Curated artist registry
(define-map artists
  uint  ;; artist-id
  {
    name:          (string-ascii 64),
    genre:         (string-ascii 32),
    wallet:        principal,
    curated-by:    principal,
    curated-at:    uint,
    is-active:     bool,
    total-bookings: uint,
    rating-sum:    uint,
    rating-count:  uint
  }
)

;; Index: artist wallet -> artist-id (prevents duplicate artists)
(define-map artist-by-wallet
  principal
  uint
)

;; Governance proposals
(define-map proposals
  uint  ;; proposal-id
  {
    proposer:       principal,
    proposal-type:  uint,
    title:          (string-ascii 64),
    description:    (string-ascii 256),
    target:         (optional principal),   ;; for EXPULSION / PARTNERSHIP target
    votes-for:      uint,
    votes-against:  uint,
    created-at:     uint,
    ends-at:        uint,
    is-executed:    bool,
    is-open:        bool
  }
)

;; Track which members have voted on which proposals
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { support: bool }
)

;; Booking requests
(define-map bookings
  uint  ;; booking-id
  {
    requester:   principal,
    artist-id:   uint,
    event-date:  uint,   ;; block height representing the event date
    venue:       (string-ascii 64),
    fee-ustx:    uint,
    status:      uint,
    created-at:  uint,
    resolved-at: uint,
    notes:       (string-ascii 128)
  }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-member (who principal))
  (match (map-get? members who)
    member (get is-active member)
    false
  )
)

(define-private (get-reputation (who principal))
  (match (map-get? members who)
    member (get reputation member)
    u0
  )
)

(define-private (add-reputation (who principal) (amount uint))
  (match (map-get? members who)
    member
      (let ((raw-rep (+ (get reputation member) amount))
            (new-rep (if (> raw-rep MAX-REPUTATION) MAX-REPUTATION raw-rep)))
        (map-set members who (merge member { reputation: new-rep }))
        true
      )
    false
  )
)

(define-private (slash-reputation (who principal) (amount uint))
  (match (map-get? members who)
    member
      (let ((current (get reputation member))
            (new-rep (if (> amount current) u0 (- current amount))))
        (map-set members who (merge member { reputation: new-rep }))
        true
      )
    false
  )
)

(define-private (compute-approval (votes-for uint) (votes-against uint))
  (let ((total (+ votes-for votes-against)))
    (if (is-eq total u0)
      false
      (>= (* votes-for u100) (* total APPROVAL-QUORUM-PERCENT))
    )
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - MEMBERSHIP
;; ============================================================

;; Join the DAO. Caller must provide an initial reputation score (capped).
;; In a production system this would be bootstrapped via a token stake;
;; here we accept a self-declared score for demonstration purposes.
(define-public (join-dao (initial-reputation uint))
  (let ((caller tx-sender))
    (asserts! (not (is-member caller)) ERR-ALREADY-MEMBER)
    (asserts! (>= initial-reputation MIN-REPUTATION-TO-JOIN) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (<= initial-reputation u100) ERR-INVALID-PARAMETER)  ;; cap bootstrap rep
    (map-set members caller
      {
        reputation:   initial-reputation,
        joined-at:    stacks-block-height,
        votes-cast:   u0,
        proposals:    u0,
        bookings:     u0,
        is-active:    true
      }
    )
    (var-set member-count (+ (var-get member-count) u1))
    (ok true)
  )
)

;; Voluntarily leave the DAO
(define-public (leave-dao)
  (let ((caller tx-sender))
    (asserts! (is-member caller) ERR-NOT-MEMBER)
    (map-set members caller
      (merge (unwrap-panic (map-get? members caller)) { is-active: false })
    )
    (var-set member-count (- (var-get member-count) u1))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - ARTIST CURATION
;; ============================================================

;; Community members with sufficient reputation can curate (register) artists
(define-public (curate-artist
    (name        (string-ascii 64))
    (genre       (string-ascii 32))
    (artist-wallet principal))
  (let (
    (caller   tx-sender)
    (new-id   (+ (var-get artist-count) u1))
  )
    (asserts! (is-member caller)                                ERR-NOT-MEMBER)
    (asserts! (>= (get-reputation caller) MIN-REPUTATION-TO-CURATE) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (is-none (map-get? artist-by-wallet artist-wallet))   ERR-ARTIST-EXISTS)
    (asserts! (> (len name) u0)                                 ERR-INVALID-PARAMETER)
    (asserts! (> (len genre) u0)                                ERR-INVALID-PARAMETER)

    (map-set artists new-id
      {
        name:           name,
        genre:          genre,
        wallet:         artist-wallet,
        curated-by:     caller,
        curated-at:     stacks-block-height,
        is-active:      true,
        total-bookings: u0,
        rating-sum:     u0,
        rating-count:   u0
      }
    )
    (map-set artist-by-wallet artist-wallet new-id)
    (var-set artist-count new-id)
    ;; reward the curator
    (add-reputation caller REPUTATION-CURATE-REWARD)
    (map-set members caller
      (merge (unwrap-panic (map-get? members caller))
             { bookings: (+ (get bookings (unwrap-panic (map-get? members caller))) u0) })
    )
    (ok new-id)
  )
)

;; Deactivate an artist (owner or original curator only)
(define-public (deactivate-artist (artist-id uint))
  (let (
    (caller  tx-sender)
    (artist  (unwrap! (map-get? artists artist-id) ERR-ARTIST-NOT-FOUND))
  )
    (asserts! (or (is-eq caller CONTRACT-OWNER)
                  (is-eq caller (get curated-by artist))) ERR-NOT-AUTHORIZED)
    (map-set artists artist-id (merge artist { is-active: false }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - GOVERNANCE PROPOSALS
;; ============================================================

;; Create a new proposal (partnership, parameter change, or member expulsion)
(define-public (create-proposal
    (proposal-type  uint)
    (title          (string-ascii 64))
    (description    (string-ascii 256))
    (target         (optional principal)))
  (let (
    (caller    tx-sender)
    (new-id    (+ (var-get proposal-count) u1))
    (ends-at   (+ stacks-block-height PROPOSAL-VOTING-PERIOD))
  )
    (asserts! (is-member caller)                                    ERR-NOT-MEMBER)
    (asserts! (>= (get-reputation caller) MIN-REPUTATION-TO-PROPOSE) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (<= proposal-type u2)                                 ERR-INVALID-PARAMETER)
    (asserts! (> (len title) u0)                                    ERR-INVALID-PARAMETER)

    (map-set proposals new-id
      {
        proposer:       caller,
        proposal-type:  proposal-type,
        title:          title,
        description:    description,
        target:         target,
        votes-for:      u0,
        votes-against:  u0,
        created-at:     stacks-block-height,
        ends-at:        ends-at,
        is-executed:    false,
        is-open:        true
      }
    )
    (var-set proposal-count new-id)
    ;; reward the proposer
    (add-reputation caller REPUTATION-PROPOSAL-REWARD)
    (map-set members caller
      (merge (unwrap-panic (map-get? members caller))
             { proposals: (+ (get proposals (unwrap-panic (map-get? members caller))) u1) })
    )
    (ok new-id)
  )
)

;; Cast a vote on an open proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (let (
    (caller   tx-sender)
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (vote-key { proposal-id: proposal-id, voter: caller })
  )
    (asserts! (is-member caller)                                  ERR-NOT-MEMBER)
    (asserts! (>= (get-reputation caller) MIN-REPUTATION-TO-VOTE) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (get is-open proposal)                              ERR-PROPOSAL-CLOSED)
    (asserts! (<= stacks-block-height (get ends-at proposal))            ERR-PROPOSAL-CLOSED)
    (asserts! (is-none (map-get? proposal-votes vote-key))        ERR-ALREADY-VOTED)

    (map-set proposal-votes vote-key { support: support })

    ;; Weight votes by reputation score (integer, no floats in Clarity)
    (let ((weight (get-reputation caller)))
      (if support
        (map-set proposals proposal-id
          (merge proposal { votes-for: (+ (get votes-for proposal) weight) }))
        (map-set proposals proposal-id
          (merge proposal { votes-against: (+ (get votes-against proposal) weight) }))
      )
    )
    ;; reward voter
    (add-reputation caller REPUTATION-VOTE-REWARD)
    (map-set members caller
      (merge (unwrap-panic (map-get? members caller))
             { votes-cast: (+ (get votes-cast (unwrap-panic (map-get? members caller))) u1) })
    )
    (ok true)
  )
)

;; Execute / finalise a proposal once its voting window has closed
(define-public (execute-proposal (proposal-id uint))
  (let (
    (caller   tx-sender)
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-member caller)        ERR-NOT-MEMBER)
    (asserts! (get is-open proposal)    ERR-PROPOSAL-CLOSED)
    (asserts! (> stacks-block-height (get ends-at proposal)) ERR-VOTING-OPEN)
    (asserts! (not (get is-executed proposal))        ERR-PROPOSAL-CLOSED)

    (let ((approved (compute-approval (get votes-for proposal) (get votes-against proposal))))
      ;; Apply on-chain effects for expulsion proposals
      (if (and approved (is-eq (get proposal-type proposal) PROPOSAL-EXPULSION))
        (match (get target proposal)
          target-principal
            (match (map-get? members target-principal)
              target-member
                (begin
                  (map-set members target-principal
                    (merge target-member { is-active: false }))
                  (var-set member-count (- (var-get member-count) u1))
                )
              true  ;; target not a member, no-op
            )
          true  ;; no target, no-op
        )
        true  ;; not expulsion or not approved - no additional on-chain effect
      )
      ;; Mark proposal as resolved
      (map-set proposals proposal-id
        (merge proposal { is-open: false, is-executed: true }))
      (ok approved)
    )
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - BOOKING MANAGEMENT
;; ============================================================

;; Request a booking for a curated artist
(define-public (request-booking
    (artist-id  uint)
    (event-date uint)
    (venue      (string-ascii 64))
    (fee-ustx   uint)
    (notes      (string-ascii 128)))
  (let (
    (caller    tx-sender)
    (new-id    (+ (var-get booking-count) u1))
    (artist    (unwrap! (map-get? artists artist-id) ERR-ARTIST-NOT-FOUND))
  )
    (asserts! (is-member caller)         ERR-NOT-MEMBER)
    (asserts! (get is-active artist)     ERR-ARTIST-NOT-CURATED)
    (asserts! (> event-date stacks-block-height) ERR-INVALID-PARAMETER)
    (asserts! (> (len venue) u0)          ERR-INVALID-PARAMETER)
    (asserts! (> fee-ustx u0)             ERR-INVALID-PARAMETER)

    (map-set bookings new-id
      {
        requester:   caller,
        artist-id:   artist-id,
        event-date:  event-date,
        venue:       venue,
        fee-ustx:    fee-ustx,
        status:      STATUS-PENDING,
        created-at:  stacks-block-height,
        resolved-at: u0,
        notes:       notes
      }
    )
    (var-set booking-count new-id)
    (map-set members caller
      (merge (unwrap-panic (map-get? members caller))
             { bookings: (+ (get bookings (unwrap-panic (map-get? members caller))) u1) })
    )
    (ok new-id)
  )
)

;; Approve a pending booking (contract owner or original artist curator)
(define-public (approve-booking (booking-id uint) (rating uint))
  (let (
    (caller  tx-sender)
    (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
    (artist  (unwrap! (map-get? artists (get artist-id booking)) ERR-ARTIST-NOT-FOUND))
  )
    (asserts! (or (is-eq caller CONTRACT-OWNER)
                  (is-eq caller (get curated-by artist))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-BOOKING-NOT-PENDING)
    (asserts! (<= rating u5)                              ERR-INVALID-PARAMETER)

    ;; Update booking status
    (map-set bookings booking-id
      (merge booking { status: STATUS-APPROVED, resolved-at: stacks-block-height }))

    ;; Update artist stats
    (map-set artists (get artist-id booking)
      (merge artist
        {
          total-bookings: (+ (get total-bookings artist) u1),
          rating-sum:     (+ (get rating-sum artist) rating),
          rating-count:   (+ (get rating-count artist) u1)
        }
      )
    )

    ;; Reward the requester for a successful booking
    (add-reputation (get requester booking) REPUTATION-CURATE-REWARD)
    (ok true)
  )
)

;; Reject a pending booking
(define-public (reject-booking (booking-id uint))
  (let (
    (caller  tx-sender)
    (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
    (artist  (unwrap! (map-get? artists (get artist-id booking)) ERR-ARTIST-NOT-FOUND))
  )
    (asserts! (or (is-eq caller CONTRACT-OWNER)
                  (is-eq caller (get curated-by artist))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-BOOKING-NOT-PENDING)

    (map-set bookings booking-id
      (merge booking { status: STATUS-REJECTED, resolved-at: stacks-block-height }))
    (ok true)
  )
)

;; Cancel own pending booking
(define-public (cancel-booking (booking-id uint))
  (let (
    (caller  tx-sender)
    (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
  )
    (asserts! (is-eq caller (get requester booking)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-BOOKING-NOT-PENDING)

    (map-set bookings booking-id
      (merge booking { status: STATUS-CANCELLED, resolved-at: stacks-block-height }))
    (ok true)
  )
)

;; ============================================================
;; ADMIN FUNCTIONS
;; ============================================================

;; Owner can manually adjust a member's reputation (for off-chain event rewards)
(define-public (admin-adjust-reputation (target principal) (amount uint) (increase bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-member target)               ERR-NOT-MEMBER)
    (asserts! (<= amount u100)                 ERR-INVALID-PARAMETER)
    (if increase
      (add-reputation target amount)
      (slash-reputation target amount)
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-member-info (who principal))
  (map-get? members who)
)

(define-read-only (get-artist (artist-id uint))
  (map-get? artists artist-id)
)

(define-read-only (get-artist-id-by-wallet (wallet principal))
  (map-get? artist-by-wallet wallet)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings booking-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-dao-stats)
  {
    members:   (var-get member-count),
    artists:   (var-get artist-count),
    proposals: (var-get proposal-count),
    bookings:  (var-get booking-count)
  }
)

;; Compute the average rating for an artist (returns u0 if no ratings yet)
(define-read-only (get-artist-avg-rating (artist-id uint))
  (match (map-get? artists artist-id)
    artist
      (if (is-eq (get rating-count artist) u0)
        u0
        (/ (get rating-sum artist) (get rating-count artist))
      )
    u0
  )
)

;; Check whether a proposal has passed (usable after voting ends)
(define-read-only (is-proposal-approved (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
      (compute-approval (get votes-for proposal) (get votes-against proposal))
    false
  )
)

;; Check whether a member meets the curate threshold
(define-read-only (can-curate (who principal))
  (and (is-member who) (>= (get-reputation who) MIN-REPUTATION-TO-CURATE))
)

;; Check whether a member meets the propose threshold
(define-read-only (can-propose (who principal))
  (and (is-member who) (>= (get-reputation who) MIN-REPUTATION-TO-PROPOSE))
)
