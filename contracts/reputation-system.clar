;; Local Skill Exchange - Reputation System Contract
;; Community-driven reputation scoring for service quality

;; Constants
(define-constant ERR_UNAUTHORIZED (err u600))
(define-constant ERR_RATING_NOT_FOUND (err u601))
(define-constant ERR_INVALID_RATING (err u602))
(define-constant ERR_ALREADY_RATED (err u603))
(define-constant ERR_INVALID_DISPUTE (err u604))
(define-constant ERR_SELF_RATING (err u605))
(define-constant ERR_INSUFFICIENT_HISTORY (err u606))
(define-constant MIN_RATING u1)
(define-constant MAX_RATING u10)
(define-constant TRUST_THRESHOLD u70)
(define-constant DISPUTE_RESOLUTION_PERIOD u1440) ;; Approximately 1 day

;; Data Variables
(define-data-var rating-counter uint u0)
(define-data-var dispute-counter uint u0)
(define-data-var admin principal tx-sender)
(define-data-var total-ratings-given uint u0)

;; Data Maps
(define-map user-reputation
  { user: principal }
  {
    overall-score: uint,
    total-ratings: uint,
    positive-ratings: uint,
    negative-ratings: uint,
    average-rating: uint,
    trust-score: uint,
    reliability-score: uint,
    communication-score: uint,
    skill-quality-score: uint,
    last-updated: uint,
    verified-services: uint,
    disputed-services: uint
  }
)

(define-map service-ratings
  { rating-id: uint }
  {
    rater: principal,
    rated-user: principal,
    service-match-id: uint,
    overall-rating: uint,
    punctuality-rating: uint,
    communication-rating: uint,
    skill-quality-rating: uint,
    professionalism-rating: uint,
    written-review: (string-ascii 500),
    rating-date: uint,
    verified: bool,
    helpful-votes: uint,
    total-votes: uint,
    disputed: bool
  }
)

(define-map rating-responses
  { rating-id: uint }
  {
    responder: principal,
    response-text: (string-ascii 400),
    response-date: uint,
    acknowledgment: bool,
    improvement-plan: (string-ascii 300)
  }
)

(define-map trust-network
  { truster: principal, trusted: principal }
  {
    trust-level: uint,
    trust-date: uint,
    services-completed: uint,
    mutual-trust: bool,
    last-interaction: uint,
    trust-notes: (string-ascii 200)
  }
)

(define-map rating-disputes
  { dispute-id: uint }
  {
    rating-id: uint,
    disputer: principal,
    dispute-reason: (string-ascii 500),
    evidence: (string-ascii 700),
    dispute-date: uint,
    resolution-deadline: uint,
    resolved: bool,
    resolution-outcome: (string-ascii 300),
    moderator: (optional principal),
    community-votes-favor: uint,
    community-votes-against: uint
  }
)

(define-map achievement-badges
  { user: principal, badge-type: (string-ascii 50) }
  {
    badge-name: (string-ascii 100),
    description: (string-ascii 200),
    earned-date: uint,
    criteria-met: (string-ascii 300),
    verification-level: uint,
    badge-level: uint
  }
)

(define-map rating-helpfulness
  { rating-id: uint, voter: principal }
  {
    helpful: bool,
    vote-date: uint,
    voter-reputation: uint
  }
)

(define-map skill-specific-reputation
  { user: principal, skill-category: uint }
  {
    category-rating: uint,
    services-in-category: uint,
    category-expertise-level: uint,
    specialization-scores: (list 5 uint),
    recent-performance: uint,
    improvement-trend: int
  }
)

;; Private Functions
(define-private (is-admin (user principal))
  (is-eq user (var-get admin))
)

(define-private (calculate-overall-reputation (user principal))
  (let (
    (reputation (default-to
      { overall-score: u0, total-ratings: u0, positive-ratings: u0, negative-ratings: u0, average-rating: u0, trust-score: u0, reliability-score: u0, communication-score: u0, skill-quality-score: u0, last-updated: u0, verified-services: u0, disputed-services: u0 }
      (map-get? user-reputation { user: user })
    ))
    (base-score (get average-rating reputation))
    (volume-bonus (if (<= (/ (get total-ratings reputation) u2) u20) (/ (get total-ratings reputation) u2) u20))
    (trust-bonus (/ (get trust-score reputation) u5))
    (reliability-bonus (/ (get reliability-score reputation) u5))
    (dispute-penalty (if (> (get disputed-services reputation) u0) u10 u0))
  )
  (let (
    (calculated-score (+ base-score volume-bonus trust-bonus reliability-bonus))
  )
  (if (> calculated-score dispute-penalty)
    (- calculated-score dispute-penalty)
    u0
  )
  )
  )
)

(define-private (update-reputation-scores (user principal) (overall uint) (punctuality uint) (communication uint) (quality uint) (professionalism uint))
  (let (
    (current-reputation (default-to
      { overall-score: u0, total-ratings: u0, positive-ratings: u0, negative-ratings: u0, average-rating: u0, trust-score: u0, reliability-score: u0, communication-score: u0, skill-quality-score: u0, last-updated: u0, verified-services: u0, disputed-services: u0 }
      (map-get? user-reputation { user: user })
    ))
    (new-total (+ (get total-ratings current-reputation) u1))
    (new-positive (if (>= overall u6) (+ (get positive-ratings current-reputation) u1) (get positive-ratings current-reputation)))
    (new-negative (if (< overall u6) (+ (get negative-ratings current-reputation) u1) (get negative-ratings current-reputation)))
    (current-total-score (* (get average-rating current-reputation) (get total-ratings current-reputation)))
    (new-average (/ (+ current-total-score overall) new-total))
    (current-comm-total (* (get communication-score current-reputation) (get total-ratings current-reputation)))
    (new-comm-avg (/ (+ current-comm-total communication) new-total))
    (current-quality-total (* (get skill-quality-score current-reputation) (get total-ratings current-reputation)))
    (new-quality-avg (/ (+ current-quality-total quality) new-total))
    (current-reliability-total (* (get reliability-score current-reputation) (get total-ratings current-reputation)))
    (new-reliability-avg (/ (+ current-reliability-total punctuality) new-total))
  )
  (map-set user-reputation
    { user: user }
    (merge current-reputation {
      total-ratings: new-total,
      positive-ratings: new-positive,
      negative-ratings: new-negative,
      average-rating: new-average,
      communication-score: new-comm-avg,
      skill-quality-score: new-quality-avg,
      reliability-score: new-reliability-avg,
      overall-score: (calculate-overall-reputation user),
      last-updated: burn-block-height
    })
  )
  )
)

(define-private (check-achievement-criteria (user principal) (service-count uint) (avg-rating uint))
  (begin
    ;; Check for "Reliable Provider" badge
    (if (and (>= service-count u10) (>= avg-rating u8))
      (map-set achievement-badges
        { user: user, badge-type: "reliable-provider" }
        {
          badge-name: "Reliable Provider",
          description: "Completed 10+ services with 8+ average rating",
          earned-date: burn-block-height,
          criteria-met: "10 services, 8+ rating average",
          verification-level: u3,
          badge-level: u2
        }
      )
      true
    )
    
    ;; Check for "Community Favorite" badge
    (if (and (>= service-count u25) (>= avg-rating u9))
      (map-set achievement-badges
        { user: user, badge-type: "community-favorite" }
        {
          badge-name: "Community Favorite",
          description: "Exceptional service with 25+ completions and 9+ rating",
          earned-date: burn-block-height,
          criteria-met: "25 services, 9+ rating average",
          verification-level: u5,
          badge-level: u4
        }
      )
      true
    )
  )
)

;; Public Functions - Rating Management
(define-public (submit-service-rating (rated-user principal) (service-match-id uint) (overall-rating uint) (punctuality-rating uint) (communication-rating uint) (skill-quality-rating uint) (professionalism-rating uint) (written-review (string-ascii 500)))
  (begin
    (asserts! (not (is-eq tx-sender rated-user)) ERR_SELF_RATING)
    (asserts! (and (>= overall-rating MIN_RATING) (<= overall-rating MAX_RATING)) ERR_INVALID_RATING)
    (asserts! (and (>= punctuality-rating MIN_RATING) (<= punctuality-rating MAX_RATING)) ERR_INVALID_RATING)
    (asserts! (and (>= communication-rating MIN_RATING) (<= communication-rating MAX_RATING)) ERR_INVALID_RATING)
    (asserts! (and (>= skill-quality-rating MIN_RATING) (<= skill-quality-rating MAX_RATING)) ERR_INVALID_RATING)
    (asserts! (and (>= professionalism-rating MIN_RATING) (<= professionalism-rating MAX_RATING)) ERR_INVALID_RATING)
    
    (let (
      (rating-id (+ (var-get rating-counter) u1))
    )
      ;; Create the rating record
      (map-set service-ratings
        { rating-id: rating-id }
        {
          rater: tx-sender,
          rated-user: rated-user,
          service-match-id: service-match-id,
          overall-rating: overall-rating,
          punctuality-rating: punctuality-rating,
          communication-rating: communication-rating,
          skill-quality-rating: skill-quality-rating,
          professionalism-rating: professionalism-rating,
          written-review: written-review,
          rating-date: burn-block-height,
          verified: false,
          helpful-votes: u0,
          total-votes: u0,
          disputed: false
        }
      )
      
      ;; Update user reputation
      (update-reputation-scores rated-user overall-rating punctuality-rating communication-rating skill-quality-rating professionalism-rating)
      
      ;; Check for achievement badges
      (let (
        (reputation (unwrap-panic (map-get? user-reputation { user: rated-user })))
      )
        (check-achievement-criteria rated-user (get total-ratings reputation) (get average-rating reputation))
      )
      
      (var-set rating-counter rating-id)
      (var-set total-ratings-given (+ (var-get total-ratings-given) u1))
      (ok rating-id)
    )
  )
)

(define-public (respond-to-rating (rating-id uint) (response-text (string-ascii 400)) (acknowledgment bool) (improvement-plan (string-ascii 300)))
  (begin
    (let (
      (rating (unwrap! (map-get? service-ratings { rating-id: rating-id }) ERR_RATING_NOT_FOUND))
    )
      (asserts! (is-eq (get rated-user rating) tx-sender) ERR_UNAUTHORIZED)
      
      (map-set rating-responses
        { rating-id: rating-id }
        {
          responder: tx-sender,
          response-text: response-text,
          response-date: burn-block-height,
          acknowledgment: acknowledgment,
          improvement-plan: improvement-plan
        }
      )
      (ok true)
    )
  )
)

(define-public (vote-rating-helpfulness (rating-id uint) (helpful bool))
  (begin
    (let (
      (rating (unwrap! (map-get? service-ratings { rating-id: rating-id }) ERR_RATING_NOT_FOUND))
      (voter-reputation (map-get? user-reputation { user: tx-sender }))
    )
      ;; Check if user has already voted
      (asserts! (is-none (map-get? rating-helpfulness { rating-id: rating-id, voter: tx-sender })) ERR_ALREADY_RATED)
      
      ;; Record the vote
      (map-set rating-helpfulness
        { rating-id: rating-id, voter: tx-sender }
        {
          helpful: helpful,
          vote-date: burn-block-height,
          voter-reputation: (match voter-reputation rep (get overall-score rep) u0)
        }
      )
      
      ;; Update rating helpfulness counters
      (let (
        (current-helpful (get helpful-votes rating))
        (current-total (get total-votes rating))
        (new-helpful (if helpful (+ current-helpful u1) current-helpful))
        (new-total (+ current-total u1))
      )
        (map-set service-ratings
          { rating-id: rating-id }
          (merge rating {
            helpful-votes: new-helpful,
            total-votes: new-total
          })
        )
      )
      
      (ok true)
    )
  )
)

(define-public (establish-trust-relationship (trusted-user principal) (trust-level uint) (trust-notes (string-ascii 200)))
  (begin
    (asserts! (not (is-eq tx-sender trusted-user)) ERR_SELF_RATING)
    (asserts! (and (>= trust-level u1) (<= trust-level u10)) ERR_INVALID_RATING)
    
    ;; Check if there's mutual trust
    (let (
      (mutual-exists (is-some (map-get? trust-network { truster: trusted-user, trusted: tx-sender })))
    )
      (map-set trust-network
        { truster: tx-sender, trusted: trusted-user }
        {
          trust-level: trust-level,
          trust-date: burn-block-height,
          services-completed: u0,
          mutual-trust: mutual-exists,
          last-interaction: burn-block-height,
          trust-notes: trust-notes
        }
      )
      
      ;; Update mutual trust if it exists
      (if mutual-exists
        (let (
          (existing-trust (unwrap-panic (map-get? trust-network { truster: trusted-user, trusted: tx-sender })))
        )
          (map-set trust-network
            { truster: trusted-user, trusted: tx-sender }
            (merge existing-trust { mutual-trust: true })
          )
        )
        true
      )
      
      (ok true)
    )
  )
)

(define-public (dispute-rating (rating-id uint) (dispute-reason (string-ascii 500)) (evidence (string-ascii 700)))
  (begin
    (let (
      (rating (unwrap! (map-get? service-ratings { rating-id: rating-id }) ERR_RATING_NOT_FOUND))
    )
      (asserts! (is-eq (get rated-user rating) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (not (get disputed rating)) ERR_ALREADY_RATED)
      
      (let (
        (dispute-id (+ (var-get dispute-counter) u1))
      )
        ;; Create dispute record
        (map-set rating-disputes
          { dispute-id: dispute-id }
          {
            rating-id: rating-id,
            disputer: tx-sender,
            dispute-reason: dispute-reason,
            evidence: evidence,
            dispute-date: burn-block-height,
            resolution-deadline: (+ burn-block-height DISPUTE_RESOLUTION_PERIOD),
            resolved: false,
            resolution-outcome: "",
            moderator: none,
            community-votes-favor: u0,
            community-votes-against: u0
          }
        )
        
        ;; Mark rating as disputed
        (map-set service-ratings
          { rating-id: rating-id }
          (merge rating { disputed: true })
        )
        
        (var-set dispute-counter dispute-id)
        (ok dispute-id)
      )
    )
  )
)

(define-public (vote-on-dispute (dispute-id uint) (support-disputer bool))
  (begin
    (let (
      (dispute (unwrap! (map-get? rating-disputes { dispute-id: dispute-id }) ERR_INVALID_DISPUTE))
      (voter-reputation (map-get? user-reputation { user: tx-sender }))
    )
      (asserts! (not (get resolved dispute)) ERR_INVALID_DISPUTE)
      (asserts! (< burn-block-height (get resolution-deadline dispute)) ERR_INVALID_DISPUTE)
      (asserts! (is-some voter-reputation) ERR_INSUFFICIENT_HISTORY)
      
      ;; Update community votes
      (let (
        (new-favor (if support-disputer (+ (get community-votes-favor dispute) u1) (get community-votes-favor dispute)))
        (new-against (if (not support-disputer) (+ (get community-votes-against dispute) u1) (get community-votes-against dispute)))
      )
        (map-set rating-disputes
          { dispute-id: dispute-id }
          (merge dispute {
            community-votes-favor: new-favor,
            community-votes-against: new-against
          })
        )
      )
      
      (ok true)
    )
  )
)

(define-public (resolve-dispute (dispute-id uint) (outcome (string-ascii 300)))
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    
    (let (
      (dispute (unwrap! (map-get? rating-disputes { dispute-id: dispute-id }) ERR_INVALID_DISPUTE))
    )
      (asserts! (not (get resolved dispute)) ERR_INVALID_DISPUTE)
      
      (map-set rating-disputes
        { dispute-id: dispute-id }
        (merge dispute {
          resolved: true,
          resolution-outcome: outcome,
          moderator: (some tx-sender)
        })
      )
      
      (ok true)
    )
  )
)

;; Read-Only Functions
(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation { user: user })
)

(define-read-only (get-service-rating (rating-id uint))
  (map-get? service-ratings { rating-id: rating-id })
)

(define-read-only (get-rating-response (rating-id uint))
  (map-get? rating-responses { rating-id: rating-id })
)

(define-read-only (get-trust-relationship (truster principal) (trusted principal))
  (map-get? trust-network { truster: truster, trusted: trusted })
)

(define-read-only (get-rating-dispute (dispute-id uint))
  (map-get? rating-disputes { dispute-id: dispute-id })
)

(define-read-only (get-achievement-badge (user principal) (badge-type (string-ascii 50)))
  (map-get? achievement-badges { user: user, badge-type: badge-type })
)

(define-read-only (get-skill-reputation (user principal) (skill-category uint))
  (map-get? skill-specific-reputation { user: user, skill-category: skill-category })
)

(define-read-only (calculate-user-reputation (user principal))
  (calculate-overall-reputation user)
)

(define-read-only (get-rating-helpfulness-vote (rating-id uint) (voter principal))
  (map-get? rating-helpfulness { rating-id: rating-id, voter: voter })
)

(define-read-only (get-total-ratings)
  (var-get total-ratings-given)
)

(define-read-only (get-rating-counter)
  (var-get rating-counter)
)

(define-read-only (get-dispute-counter)
  (var-get dispute-counter)
)

(define-read-only (get-admin)
  (var-get admin)
)
