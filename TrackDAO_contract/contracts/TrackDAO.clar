;; title: TrackDAO
;; version: 1.0.0
;; summary: Fan-governed music protocol with token-weighted song ranking and automated royalty distribution primitives
;; description:
;;   TrackDAO is a decentralized autonomous organization for music fans.
;;   Governance token holders can submit songs, vote (token-weighted) to rank them,
;;   and royalty pools are distributed proportionally to top-ranked artists.
;;   The contract owner bootstraps the system; all other actions are permissionless.

;; ============================================================
;;  CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-OWNER          (err u100))
(define-constant ERR-ALREADY-MEMBER     (err u101))
(define-constant ERR-NOT-MEMBER         (err u102))
(define-constant ERR-SONG-NOT-FOUND     (err u103))
(define-constant ERR-ALREADY-VOTED      (err u104))
(define-constant ERR-ZERO-AMOUNT        (err u105))
(define-constant ERR-INSUFFICIENT-BAL   (err u106))
(define-constant ERR-INVALID-SONG-ID    (err u107))
(define-constant ERR-NO-ROYALTY-POOL    (err u108))
(define-constant ERR-NOT-ARTIST         (err u109))
(define-constant ERR-ALREADY-CLAIMED    (err u110))
(define-constant ERR-INVALID-SHARE      (err u111))
(define-constant ERR-TITLE-TOO-LONG     (err u112))
(define-constant ERR-ARTIST-TOO-LONG    (err u113))

;; Governance parameters
(define-constant MAX-TITLE-LEN   u64)
(define-constant MAX-ARTIST-LEN  u64)
(define-constant ROYALTY-DENOM   u1000000) ;; 6 decimal places for basis points

;; ============================================================
;;  TOKEN DEFINITIONS  (fungible governance token: TRACK)
;; ============================================================

(define-fungible-token TRACK)

;; ============================================================
;;  DATA VARS
;; ============================================================

(define-data-var next-song-id     uint u1)
(define-data-var royalty-pool     uint u0)   ;; accumulated STX (in micro-STX)
(define-data-var total-songs      uint u0)

;; ============================================================
;;  DATA MAPS
;; ============================================================

;; Member registry: tracks whether an address has joined the DAO
(define-map members
  principal
  { joined-at: uint, total-votes-cast: uint })

;; Song registry
(define-map songs
  uint   ;; song-id
  { title:        (string-ascii 64),
    artist:       (string-ascii 64),
    artist-addr:  principal,
    submitter:    principal,
    submitted-at: uint,
    vote-weight:  uint,   ;; cumulative token-weighted votes
    royalty-share: uint   ;; calculated share (parts per ROYALTY-DENOM)
  })

;; Tracks which members have voted on which songs (prevents double voting)
(define-map votes
  { voter: principal, song-id: uint }
  { weight: uint, voted-at: uint })

;; Royalty claims: tracks whether artist for a song has claimed their distribution
(define-map royalty-claims
  uint   ;; song-id
  bool)

;; ============================================================
;;  PRIVATE HELPERS
;; ============================================================

(define-private (is-member (addr principal))
  (is-some (map-get? members addr)))

(define-private (song-exists (song-id uint))
  (is-some (map-get? songs song-id)))

(define-private (get-token-balance (addr principal))
  (ft-get-balance TRACK addr))

;; Compute total vote weight across all songs 1..next-song-id-1
;; (used for royalty share calculation)
(define-private (sum-vote-weights-iter (song-id uint) (acc uint))
  (match (map-get? songs song-id)
    song (+ acc (get vote-weight song))
    acc))

(define-private (total-vote-weight)
  (let ((last-id (- (var-get next-song-id) u1)))
    (if (is-eq last-id u0)
      u0
      (fold sum-vote-weights-iter
            (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10
                  u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
                  u21 u22 u23 u24 u25 u26 u27 u28 u29 u30
                  u31 u32 u33 u34 u35 u36 u37 u38 u39 u40
                  u41 u42 u43 u44 u45 u46 u47 u48 u49 u50)
            u0))))

;; Recalculate royalty share for a single song given the total vote weight
(define-private (recalc-share (song-id uint) (tvw uint))
  (match (map-get? songs song-id)
    song
      (let ((share (if (> tvw u0)
                     (/ (* (get vote-weight song) ROYALTY-DENOM) tvw)
                     u0)))
        (map-set songs song-id (merge song { royalty-share: share })))
    false))

;; Recalculate all royalty shares (called after every vote)
(define-private (recalc-all-shares)
  (let ((tvw   (total-vote-weight))
        (last  (- (var-get next-song-id) u1)))
    (if (is-eq last u0)
      true
      (begin
        (recalc-share u1  tvw) (recalc-share u2  tvw) (recalc-share u3  tvw)
        (recalc-share u4  tvw) (recalc-share u5  tvw) (recalc-share u6  tvw)
        (recalc-share u7  tvw) (recalc-share u8  tvw) (recalc-share u9  tvw)
        (recalc-share u10 tvw) (recalc-share u11 tvw) (recalc-share u12 tvw)
        (recalc-share u13 tvw) (recalc-share u14 tvw) (recalc-share u15 tvw)
        (recalc-share u16 tvw) (recalc-share u17 tvw) (recalc-share u18 tvw)
        (recalc-share u19 tvw) (recalc-share u20 tvw) (recalc-share u21 tvw)
        (recalc-share u22 tvw) (recalc-share u23 tvw) (recalc-share u24 tvw)
        (recalc-share u25 tvw) (recalc-share u26 tvw) (recalc-share u27 tvw)
        (recalc-share u28 tvw) (recalc-share u29 tvw) (recalc-share u30 tvw)
        (recalc-share u31 tvw) (recalc-share u32 tvw) (recalc-share u33 tvw)
        (recalc-share u34 tvw) (recalc-share u35 tvw) (recalc-share u36 tvw)
        (recalc-share u37 tvw) (recalc-share u38 tvw) (recalc-share u39 tvw)
        (recalc-share u40 tvw) (recalc-share u41 tvw) (recalc-share u42 tvw)
        (recalc-share u43 tvw) (recalc-share u44 tvw) (recalc-share u45 tvw)
        (recalc-share u46 tvw) (recalc-share u47 tvw) (recalc-share u48 tvw)
        (recalc-share u49 tvw) (recalc-share u50 tvw)
        true))))

;; ============================================================
;;  PUBLIC FUNCTIONS - MEMBERSHIP
;; ============================================================

;; Join the DAO as a member (permissionless)
(define-public (join-dao)
  (begin
    (asserts! (not (is-member tx-sender)) ERR-ALREADY-MEMBER)
    (map-set members tx-sender
      { joined-at: stacks-block-height, total-votes-cast: u0 })
    (ok true)))

;; ============================================================
;;  PUBLIC FUNCTIONS - GOVERNANCE TOKENS
;; ============================================================

;; Owner mints TRACK tokens to a recipient (bootstraps governance)
(define-public (mint-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (ft-mint? TRACK amount recipient)))

;; Members may transfer TRACK tokens freely
(define-public (transfer-tokens (amount uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-MEMBER)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (ft-transfer? TRACK amount sender recipient)))

;; ============================================================
;;  PUBLIC FUNCTIONS - SONG MANAGEMENT
;; ============================================================

;; Submit a new song to the protocol (member only)
(define-public (submit-song
    (title       (string-ascii 64))
    (artist-name (string-ascii 64))
    (artist-addr principal))
  (let ((song-id (var-get next-song-id)))
    (asserts! (is-member tx-sender)                        ERR-NOT-MEMBER)
    (asserts! (<= (len title) MAX-TITLE-LEN)               ERR-TITLE-TOO-LONG)
    (asserts! (<= (len artist-name) MAX-ARTIST-LEN)        ERR-ARTIST-TOO-LONG)
    (map-set songs song-id
      { title:         title,
        artist:        artist-name,
        artist-addr:   artist-addr,
        submitter:     tx-sender,
        submitted-at:  stacks-block-height,
        vote-weight:   u0,
        royalty-share: u0 })
    (var-set next-song-id (+ song-id u1))
    (var-set total-songs  (+ (var-get total-songs) u1))
    (ok song-id)))

;; ============================================================
;;  PUBLIC FUNCTIONS - VOTING
;; ============================================================

;; Cast a token-weighted vote for a song.
;; The voter's current TRACK balance is used as the vote weight.
;; Each (voter, song) pair may only vote once.
(define-public (vote-for-song (song-id uint))
  (let ((weight (get-token-balance tx-sender))
        (vote-key { voter: tx-sender, song-id: song-id }))
    (asserts! (is-member tx-sender)           ERR-NOT-MEMBER)
    (asserts! (song-exists song-id)           ERR-SONG-NOT-FOUND)
    (asserts! (> weight u0)                   ERR-INSUFFICIENT-BAL)
    (asserts! (is-none (map-get? votes vote-key)) ERR-ALREADY-VOTED)
    ;; Record the vote
    (map-set votes vote-key { weight: weight, voted-at: stacks-block-height })
    ;; Add weight to song
    (match (map-get? songs song-id)
      song
        (begin
          (map-set songs song-id
            (merge song { vote-weight: (+ (get vote-weight song) weight) }))
          ;; Update member stats
          (match (map-get? members tx-sender)
            member
              (map-set members tx-sender
                (merge member { total-votes-cast: (+ (get total-votes-cast member) u1) }))
            true)
          ;; Recalculate all royalty shares
          (recalc-all-shares)
          (ok true))
      ERR-SONG-NOT-FOUND)))

;; ============================================================
;;  PUBLIC FUNCTIONS - ROYALTY POOL
;; ============================================================

;; Anyone can deposit STX into the royalty pool
(define-public (deposit-royalties (amount uint))
  (begin
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set royalty-pool (+ (var-get royalty-pool) amount))
    (ok (var-get royalty-pool))))

;; Artist claims their royalty share for a specific song.
;; Payout = royalty-pool * royalty-share / ROYALTY-DENOM
(define-public (claim-royalty (song-id uint))
  (let ((pool (var-get royalty-pool)))
    (asserts! (song-exists song-id)  ERR-SONG-NOT-FOUND)
    (asserts! (> pool u0)            ERR-NO-ROYALTY-POOL)
    (asserts! (is-none (map-get? royalty-claims song-id)) ERR-ALREADY-CLAIMED)
    (match (map-get? songs song-id)
      song
        (begin
          (asserts! (is-eq tx-sender (get artist-addr song)) ERR-NOT-ARTIST)
          (let ((payout (/ (* pool (get royalty-share song)) ROYALTY-DENOM)))
            (asserts! (> payout u0) ERR-ZERO-AMOUNT)
            ;; Mark as claimed before transfer (re-entrancy guard)
            (map-set royalty-claims song-id true)
            (var-set royalty-pool (- pool payout))
            (try! (as-contract (stx-transfer? payout tx-sender (get artist-addr song))))
            (ok payout)))
      ERR-SONG-NOT-FOUND)))

;; ============================================================
;;  READ-ONLY FUNCTIONS
;; ============================================================

;; Get information about a specific song
(define-read-only (get-song (song-id uint))
  (map-get? songs song-id))

;; Get the vote record for a (voter, song) pair
(define-read-only (get-vote (voter principal) (song-id uint))
  (map-get? votes { voter: voter, song-id: song-id }))

;; Get member info
(define-read-only (get-member (addr principal))
  (map-get? members addr))

;; Get the current royalty pool balance (micro-STX)
(define-read-only (get-royalty-pool)
  (var-get royalty-pool))

;; Get total number of songs submitted
(define-read-only (get-total-songs)
  (var-get total-songs))

;; Get the next song ID (also tells you how many exist)
(define-read-only (get-next-song-id)
  (var-get next-song-id))

;; Get TRACK token balance for an address
(define-read-only (get-track-balance (addr principal))
  (ft-get-balance TRACK addr))

;; Get total TRACK supply
(define-read-only (get-track-supply)
  (ft-get-supply TRACK))

;; Check if a royalty has been claimed for a song
(define-read-only (is-royalty-claimed (song-id uint))
  (default-to false (map-get? royalty-claims song-id)))

;; Check if an address is a DAO member
(define-read-only (is-dao-member (addr principal))
  (is-member addr))

;; Get the royalty share (parts per 1,000,000) for a song
(define-read-only (get-royalty-share (song-id uint))
  (match (map-get? songs song-id)
    song (ok (get royalty-share song))
    ERR-SONG-NOT-FOUND))

;; Compute the current claimable payout (in micro-STX) for a song
(define-read-only (get-claimable-payout (song-id uint))
  (let ((pool (var-get royalty-pool)))
    (match (map-get? songs song-id)
      song (ok (/ (* pool (get royalty-share song)) ROYALTY-DENOM))
      ERR-SONG-NOT-FOUND)))
