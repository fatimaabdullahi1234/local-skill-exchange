;; Local Skill Exchange - Service Matching Contract
;; Match skill providers with those seeking services

;; Constants
(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_REQUEST_NOT_FOUND (err u501))
(define-constant ERR_INVALID_REQUEST (err u502))
(define-constant ERR_ALREADY_MATCHED (err u503))
(define-constant ERR_INVALID_STATUS (err u504))
(define-constant ERR_INVALID_MATCH (err u505))
(define-constant ERR_EXPIRED_REQUEST (err u506))
(define-constant MAX_MATCHES_PER_REQUEST u10)
(define-constant MAX_PROPOSALS_PER_PROVIDER u20)
(define-constant REQUEST_EXPIRY_BLOCKS u2160) ;; Approximately 1.5 days

;; Data Variables
(define-data-var request-counter uint u0)
(define-data-var match-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var admin principal tx-sender)
(define-data-var total-active-requests uint u0)

;; Data Maps
(define-map service-requests
  { request-id: uint }
  {
    requester: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    skill-category: uint,
    required-experience-level: uint,
    location: (string-ascii 100),
    preferred-timeframe: (string-ascii 200),
    budget-range: (string-ascii 100),
    urgency-level: uint,
    created-date: uint,
    expires-at: uint,
    status: (string-ascii 20),
    matched-provider: (optional principal),
    completed: bool,
    rating-given: bool
  }
)

(define-map service-proposals
  { proposal-id: uint }
  {
    request-id: uint,
    provider: principal,
    skill-id: uint,
    proposed-timeframe: (string-ascii 200),
    proposed-approach: (string-ascii 500),
    estimated-duration: uint,
    experience-highlight: (string-ascii 300),
    proposal-date: uint,
    status: (string-ascii 20),
    provider-rating: uint,
    accepted: bool
  }
)

(define-map service-matches
  { match-id: uint }
  {
    request-id: uint,
    provider: principal,
    requester: principal,
    skill-id: uint,
    match-score: uint,
    match-date: uint,
    agreed-terms: (string-ascii 500),
    start-date: uint,
    expected-completion: uint,
    actual-completion: uint,
    status: (string-ascii 20),
    mutual-agreement: bool
  }
)

(define-map service-agreements
  { match-id: uint }
  {
    terms-and-conditions: (string-ascii 1000),
    deliverables: (string-ascii 500),
    timeline: (string-ascii 300),
    payment-terms: (string-ascii 200),
    cancellation-policy: (string-ascii 300),
    both-parties-agreed: bool,
    requester-signed: bool,
    provider-signed: bool,
    agreement-date: uint
  }
)

(define-map match-communications
  { match-id: uint, message-id: uint }
  {
    sender: principal,
    message: (string-ascii 500),
    timestamp: uint,
    message-type: (string-ascii 20),
    read-by-other-party: bool
  }
)

(define-map service-history
  { provider: principal, requester: principal }
  {
    total-services: uint,
    successful-completions: uint,
    average-rating: uint,
    last-service-date: uint,
    preferred-collaboration: bool
  }
)

(define-map matching-preferences
  { user: principal }
  {
    max-distance: uint,
    preferred-communication: (string-ascii 50),
    availability-notice: uint,
    automatic-matching: bool,
    collaboration-history-weight: uint,
    rating-threshold: uint
  }
)

;; Private Functions
(define-private (is-admin (user principal))
  (is-eq user (var-get admin))
)

(define-private (calculate-match-score (request-id uint) (provider principal) (skill-id uint))
  (let (
    (request (unwrap-panic (map-get? service-requests { request-id: request-id })))
    (history (default-to
      { total-services: u0, successful-completions: u0, average-rating: u0, last-service-date: u0, preferred-collaboration: false }
      (map-get? service-history { provider: provider, requester: (get requester request) })
    ))
    (base-score u50)
    (experience-bonus (* (get required-experience-level request) u5))
    (history-bonus (if (> (get total-services history) u0) u20 u0))
    (rating-bonus (* (get average-rating history) u2))
    (collaboration-bonus (if (get preferred-collaboration history) u10 u0))
  )
  (+ base-score experience-bonus history-bonus rating-bonus collaboration-bonus)
  )
)

(define-private (update-service-history (provider principal) (requester principal) (rating uint) (completed bool))
  (let (
    (current-history (default-to
      { total-services: u0, successful-completions: u0, average-rating: u0, last-service-date: u0, preferred-collaboration: false }
      (map-get? service-history { provider: provider, requester: requester })
    ))
    (new-total (+ (get total-services current-history) u1))
    (new-completions (if completed (+ (get successful-completions current-history) u1) (get successful-completions current-history)))
    (current-total-rating (* (get average-rating current-history) (get total-services current-history)))
    (new-average (if (> new-total u0) (/ (+ current-total-rating rating) new-total) u0))
  )
  (map-set service-history
    { provider: provider, requester: requester }
    (merge current-history {
      total-services: new-total,
      successful-completions: new-completions,
      average-rating: new-average,
      last-service-date: burn-block-height
    })
  )
  )
)

(define-private (is-request-expired (request-id uint))
  (let (
    (request (map-get? service-requests { request-id: request-id }))
  )
  (match request
    req-data (> burn-block-height (get expires-at req-data))
    true
  )
  )
)

;; Public Functions - Service Request Management
(define-public (create-service-request (title (string-ascii 100)) (description (string-ascii 500)) (skill-category uint) (required-experience-level uint) (location (string-ascii 100)) (preferred-timeframe (string-ascii 200)) (budget-range (string-ascii 100)) (urgency-level uint))
  (begin
    (asserts! (and (>= required-experience-level u1) (<= required-experience-level u10)) ERR_INVALID_REQUEST)
    (asserts! (and (>= urgency-level u1) (<= urgency-level u5)) ERR_INVALID_REQUEST)
    
    (let (
      (request-id (+ (var-get request-counter) u1))
      (expiry-blocks (if (<= urgency-level u2) REQUEST_EXPIRY_BLOCKS (/ REQUEST_EXPIRY_BLOCKS u2)))
    )
      (map-set service-requests
        { request-id: request-id }
        {
          requester: tx-sender,
          title: title,
          description: description,
          skill-category: skill-category,
          required-experience-level: required-experience-level,
          location: location,
          preferred-timeframe: preferred-timeframe,
          budget-range: budget-range,
          urgency-level: urgency-level,
          created-date: burn-block-height,
          expires-at: (+ burn-block-height expiry-blocks),
          status: "open",
          matched-provider: none,
          completed: false,
          rating-given: false
        }
      )
      
      (var-set request-counter request-id)
      (var-set total-active-requests (+ (var-get total-active-requests) u1))
      (ok request-id)
    )
  )
)

(define-public (submit-service-proposal (request-id uint) (skill-id uint) (proposed-timeframe (string-ascii 200)) (proposed-approach (string-ascii 500)) (estimated-duration uint) (experience-highlight (string-ascii 300)))
  (begin
    (let (
      (request (unwrap! (map-get? service-requests { request-id: request-id }) ERR_REQUEST_NOT_FOUND))
    )
      (asserts! (not (is-request-expired request-id)) ERR_EXPIRED_REQUEST)
      (asserts! (is-eq (get status request) "open") ERR_INVALID_STATUS)
      (asserts! (not (is-eq (get requester request) tx-sender)) ERR_UNAUTHORIZED)
      
      (let (
        (proposal-id (+ (var-get proposal-counter) u1))
      )
        (map-set service-proposals
          { proposal-id: proposal-id }
          {
            request-id: request-id,
            provider: tx-sender,
            skill-id: skill-id,
            proposed-timeframe: proposed-timeframe,
            proposed-approach: proposed-approach,
            estimated-duration: estimated-duration,
            experience-highlight: experience-highlight,
            proposal-date: burn-block-height,
            status: "submitted",
            provider-rating: u0,
            accepted: false
          }
        )
        
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
      )
    )
  )
)

(define-public (accept-proposal (proposal-id uint))
  (begin
    (let (
      (proposal (unwrap! (map-get? service-proposals { proposal-id: proposal-id }) ERR_REQUEST_NOT_FOUND))
      (request (unwrap! (map-get? service-requests { request-id: (get request-id proposal) }) ERR_REQUEST_NOT_FOUND))
    )
      (asserts! (is-eq (get requester request) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status proposal) "submitted") ERR_INVALID_STATUS)
      (asserts! (is-eq (get status request) "open") ERR_INVALID_STATUS)
      
      ;; Accept the proposal
      (map-set service-proposals
        { proposal-id: proposal-id }
        (merge proposal { status: "accepted", accepted: true })
      )
      
      ;; Update request status and matched provider
      (map-set service-requests
        { request-id: (get request-id proposal) }
        (merge request {
          status: "matched",
          matched-provider: (some (get provider proposal))
        })
      )
      
      ;; Create service match
      (let (
        (match-id (+ (var-get match-counter) u1))
        (match-score (calculate-match-score (get request-id proposal) (get provider proposal) (get skill-id proposal)))
      )
        (map-set service-matches
          { match-id: match-id }
          {
            request-id: (get request-id proposal),
            provider: (get provider proposal),
            requester: (get requester request),
            skill-id: (get skill-id proposal),
            match-score: match-score,
            match-date: burn-block-height,
            agreed-terms: (get proposed-approach proposal),
            start-date: u0,
            expected-completion: (+ burn-block-height (get estimated-duration proposal)),
            actual-completion: u0,
            status: "agreed",
            mutual-agreement: false
          }
        )
        
        (var-set match-counter match-id)
        (ok match-id)
      )
    )
  )
)

(define-public (start-service (match-id uint))
  (begin
    (let (
      (match-info (unwrap! (map-get? service-matches { match-id: match-id }) ERR_INVALID_MATCH))
    )
      (asserts! (is-eq (get provider match-info) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status match-info) "agreed") ERR_INVALID_STATUS)
      
      (map-set service-matches
        { match-id: match-id }
        (merge match-info {
          status: "in-progress",
          start-date: burn-block-height
        })
      )
      
      ;; Update request status
      (let (
        (request (unwrap-panic (map-get? service-requests { request-id: (get request-id match-info) })))
      )
        (map-set service-requests
          { request-id: (get request-id match-info) }
          (merge request { status: "in-progress" })
        )
      )
      
      (ok true)
    )
  )
)

(define-public (complete-service (match-id uint))
  (begin
    (let (
      (match-info (unwrap! (map-get? service-matches { match-id: match-id }) ERR_INVALID_MATCH))
    )
      (asserts! (is-eq (get provider match-info) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status match-info) "in-progress") ERR_INVALID_STATUS)
      
      (map-set service-matches
        { match-id: match-id }
        (merge match-info {
          status: "completed",
          actual-completion: burn-block-height
        })
      )
      
      ;; Update request status
      (let (
        (request (unwrap-panic (map-get? service-requests { request-id: (get request-id match-info) })))
      )
        (map-set service-requests
          { request-id: (get request-id match-info) }
          (merge request {
            status: "completed",
            completed: true
          })
        )
      )
      
      (var-set total-active-requests (- (var-get total-active-requests) u1))
      (ok true)
    )
  )
)

(define-public (rate-service (match-id uint) (rating uint) (completed-successfully bool))
  (begin
    (let (
      (match-info (unwrap! (map-get? service-matches { match-id: match-id }) ERR_INVALID_MATCH))
      (request (unwrap! (map-get? service-requests { request-id: (get request-id match-info) }) ERR_REQUEST_NOT_FOUND))
    )
      (asserts! (is-eq (get requester request) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status match-info) "completed") ERR_INVALID_STATUS)
      (asserts! (and (>= rating u1) (<= rating u10)) ERR_INVALID_REQUEST)
      (asserts! (not (get rating-given request)) ERR_ALREADY_MATCHED)
      
      ;; Mark rating as given
      (map-set service-requests
        { request-id: (get request-id match-info) }
        (merge request { rating-given: true })
      )
      
      ;; Update service history
      (update-service-history (get provider match-info) (get requester match-info) rating completed-successfully)
      
      (ok true)
    )
  )
)

(define-public (create-service-agreement (match-id uint) (terms (string-ascii 1000)) (deliverables (string-ascii 500)) (timeline (string-ascii 300)) (payment-terms (string-ascii 200)) (cancellation-policy (string-ascii 300)))
  (begin
    (let (
      (match-info (unwrap! (map-get? service-matches { match-id: match-id }) ERR_INVALID_MATCH))
    )
      (asserts! (or (is-eq (get provider match-info) tx-sender) (is-eq (get requester match-info) tx-sender)) ERR_UNAUTHORIZED)
      
      (map-set service-agreements
        { match-id: match-id }
        {
          terms-and-conditions: terms,
          deliverables: deliverables,
          timeline: timeline,
          payment-terms: payment-terms,
          cancellation-policy: cancellation-policy,
          both-parties-agreed: false,
          requester-signed: (is-eq (get requester match-info) tx-sender),
          provider-signed: (is-eq (get provider match-info) tx-sender),
          agreement-date: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-public (sign-agreement (match-id uint))
  (begin
    (let (
      (match-info (unwrap! (map-get? service-matches { match-id: match-id }) ERR_INVALID_MATCH))
      (agreement (unwrap! (map-get? service-agreements { match-id: match-id }) ERR_REQUEST_NOT_FOUND))
    )
      (asserts! (or (is-eq (get provider match-info) tx-sender) (is-eq (get requester match-info) tx-sender)) ERR_UNAUTHORIZED)
      
      (let (
        (is-requester (is-eq (get requester match-info) tx-sender))
        (is-provider (is-eq (get provider match-info) tx-sender))
        (new-requester-signed (if is-requester true (get requester-signed agreement)))
        (new-provider-signed (if is-provider true (get provider-signed agreement)))
        (both-signed (and new-requester-signed new-provider-signed))
      )
        (map-set service-agreements
          { match-id: match-id }
          (merge agreement {
            requester-signed: new-requester-signed,
            provider-signed: new-provider-signed,
            both-parties-agreed: both-signed
          })
        )
        
        ;; Update match status if both parties signed
        (if both-signed
          (map-set service-matches
            { match-id: match-id }
            (merge match-info { mutual-agreement: true })
          )
          true
        )
        
        (ok both-signed)
      )
    )
  )
)

(define-public (set-matching-preferences (max-distance uint) (preferred-communication (string-ascii 50)) (availability-notice uint) (automatic-matching bool) (rating-threshold uint))
  (begin
    (asserts! (and (>= rating-threshold u1) (<= rating-threshold u10)) ERR_INVALID_REQUEST)
    
    (map-set matching-preferences
      { user: tx-sender }
      {
        max-distance: max-distance,
        preferred-communication: preferred-communication,
        availability-notice: availability-notice,
        automatic-matching: automatic-matching,
        collaboration-history-weight: u50,
        rating-threshold: rating-threshold
      }
    )
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-service-request (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

(define-read-only (get-service-proposal (proposal-id uint))
  (map-get? service-proposals { proposal-id: proposal-id })
)

(define-read-only (get-service-match (match-id uint))
  (map-get? service-matches { match-id: match-id })
)

(define-read-only (get-service-agreement (match-id uint))
  (map-get? service-agreements { match-id: match-id })
)

(define-read-only (get-service-history (provider principal) (requester principal))
  (map-get? service-history { provider: provider, requester: requester })
)

(define-read-only (get-matching-preferences (user principal))
  (map-get? matching-preferences { user: user })
)

(define-read-only (calculate-match-compatibility (request-id uint) (provider principal) (skill-id uint))
  (calculate-match-score request-id provider skill-id)
)

(define-read-only (is-request-active (request-id uint))
  (not (is-request-expired request-id))
)

(define-read-only (get-total-active-requests)
  (var-get total-active-requests)
)

(define-read-only (get-request-counter)
  (var-get request-counter)
)

(define-read-only (get-match-counter)
  (var-get match-counter)
)

(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

(define-read-only (get-admin)
  (var-get admin)
)
