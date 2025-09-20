;; Local Skill Exchange - Skill Registration Contract
;; Register available skills and service offerings in the community

;; Constants
(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_SKILL_NOT_FOUND (err u401))
(define-constant ERR_INVALID_SKILL (err u402))
(define-constant ERR_ALREADY_EXISTS (err u403))
(define-constant ERR_INVALID_RATING (err u404))
(define-constant ERR_INVALID_AVAILABILITY (err u405))
(define-constant MAX_SKILLS_PER_USER u20)
(define-constant MAX_SPECIALIZATIONS u10)
(define-constant MIN_EXPERIENCE_LEVEL u1)
(define-constant MAX_EXPERIENCE_LEVEL u10)

;; Data Variables
(define-data-var skill-counter uint u0)
(define-data-var category-counter uint u0)
(define-data-var admin principal tx-sender)
(define-data-var total-registered-skills uint u0)

;; Data Maps
(define-map user-profiles
  { user: principal }
  {
    display-name: (string-ascii 100),
    bio: (string-ascii 500),
    location: (string-ascii 100),
    contact-info: (string-ascii 200),
    registration-date: uint,
    last-active: uint,
    total-skills: uint,
    verified: bool,
    reputation-score: uint
  }
)

(define-map skill-categories
  { category-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    parent-category: (optional uint),
    subcategories: (list 20 uint),
    total-skills: uint,
    created-by: principal,
    active: bool
  }
)

(define-map registered-skills
  { skill-id: uint }
  {
    provider: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    category-id: uint,
    experience-level: uint,
    specializations: (list 10 (string-ascii 50)),
    hourly-capacity: uint,
    availability-schedule: (string-ascii 200),
    location-preference: (string-ascii 100),
    tools-required: (list 10 (string-ascii 50)),
    certification-verified: bool,
    created-date: uint,
    last-updated: uint,
    active: bool,
    rating-average: uint,
    total-ratings: uint
  }
)

(define-map user-skill-mappings
  { user: principal, skill-id: uint }
  {
    proficiency-level: uint,
    teaching-available: bool,
    mentoring-available: bool,
    collaboration-interested: bool,
    last-offered: uint,
    completion-count: uint
  }
)

(define-map skill-availability
  { skill-id: uint, day-of-week: uint }
  {
    available: bool,
    start-time: uint,
    end-time: uint,
    max-bookings: uint,
    current-bookings: uint
  }
)

(define-map skill-ratings
  { skill-id: uint, rater: principal }
  {
    rating: uint,
    review: (string-ascii 300),
    service-date: uint,
    verified-service: bool,
    helpful-votes: uint
  }
)

(define-map portfolio-items
  { user: principal, item-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    skill-category: uint,
    completion-date: uint,
    evidence-link: (string-ascii 200),
    verified: bool
  }
)

(define-map skill-endorsements
  { endorser: principal, endorsed: principal, skill-id: uint }
  {
    endorsement-text: (string-ascii 200),
    endorsement-date: uint,
    relationship: (string-ascii 50),
    verified: bool
  }
)

;; Private Functions
(define-private (is-admin (user principal))
  (is-eq user (var-get admin))
)

(define-private (calculate-reputation-score (user principal))
  (let (
    (profile (map-get? user-profiles { user: user }))
  )
  (match profile
    user-data
    (let (
      (total-skills (get total-skills user-data))
      (base-reputation (get reputation-score user-data))
      (experience-bonus (* total-skills u2))
      (verification-bonus (if (get verified user-data) u20 u0))
    )
    (+ base-reputation experience-bonus verification-bonus)
    )
    u0
  )
  )
)

(define-private (update-category-skill-count (category-id uint) (increment bool))
  (let (
    (category (map-get? skill-categories { category-id: category-id }))
  )
  (match category
    cat-data
    (let (
      (current-count (get total-skills cat-data))
      (new-count (if increment (+ current-count u1) (- current-count u1)))
    )
      (map-set skill-categories
        { category-id: category-id }
        (merge cat-data { total-skills: new-count })
      )
      (ok true)
    )
    (err u404)
  )
  )
)

(define-private (validate-experience-level (level uint))
  (and (>= level MIN_EXPERIENCE_LEVEL) (<= level MAX_EXPERIENCE_LEVEL))
)

;; Public Functions - Admin Only
(define-public (create-skill-category (name (string-ascii 50)) (description (string-ascii 200)) (parent-category (optional uint)))
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    
    (let (
      (category-id (+ (var-get category-counter) u1))
    )
      (map-set skill-categories
        { category-id: category-id }
        {
          name: name,
          description: description,
          parent-category: parent-category,
          subcategories: (list),
          total-skills: u0,
          created-by: tx-sender,
          active: true
        }
      )
      
      ;; If there's a parent category, add this as subcategory
      (match parent-category
        parent-id
        (let (
          (parent-cat (unwrap-panic (map-get? skill-categories { category-id: parent-id })))
          (current-subcats (get subcategories parent-cat))
        )
          (map-set skill-categories
            { category-id: parent-id }
            (merge parent-cat { subcategories: (unwrap-panic (as-max-len? (append current-subcats category-id) u20)) })
          )
        )
        true
      )
      
      (var-set category-counter category-id)
      (ok category-id)
    )
  )
)

(define-public (verify-user-profile (user principal))
  (begin
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    
    (let (
      (profile (unwrap! (map-get? user-profiles { user: user }) ERR_SKILL_NOT_FOUND))
    )
      (map-set user-profiles
        { user: user }
        (merge profile { verified: true, reputation-score: (+ (get reputation-score profile) u20) })
      )
      (ok true)
    )
  )
)

;; Public Functions - User Functions
(define-public (create-user-profile (display-name (string-ascii 100)) (bio (string-ascii 500)) (location (string-ascii 100)) (contact-info (string-ascii 200)))
  (begin
    (asserts! (is-none (map-get? user-profiles { user: tx-sender })) ERR_ALREADY_EXISTS)
    
    (map-set user-profiles
      { user: tx-sender }
      {
        display-name: display-name,
        bio: bio,
        location: location,
        contact-info: contact-info,
        registration-date: burn-block-height,
        last-active: burn-block-height,
        total-skills: u0,
        verified: false,
        reputation-score: u10
      }
    )
    (ok true)
  )
)

(define-public (register-skill (title (string-ascii 100)) (description (string-ascii 500)) (category-id uint) (experience-level uint) (specializations (list 10 (string-ascii 50))) (hourly-capacity uint) (availability-schedule (string-ascii 200)) (location-preference (string-ascii 100)) (tools-required (list 10 (string-ascii 50))))
  (begin
    (asserts! (validate-experience-level experience-level) ERR_INVALID_RATING)
    (asserts! (is-some (map-get? skill-categories { category-id: category-id })) ERR_SKILL_NOT_FOUND)
    
    (let (
      (user-profile (unwrap! (map-get? user-profiles { user: tx-sender }) ERR_UNAUTHORIZED))
      (current-skills (get total-skills user-profile))
    )
      (asserts! (< current-skills MAX_SKILLS_PER_USER) ERR_INVALID_SKILL)
      
      (let (
        (skill-id (+ (var-get skill-counter) u1))
      )
        ;; Register the skill
        (map-set registered-skills
          { skill-id: skill-id }
          {
            provider: tx-sender,
            title: title,
            description: description,
            category-id: category-id,
            experience-level: experience-level,
            specializations: specializations,
            hourly-capacity: hourly-capacity,
            availability-schedule: availability-schedule,
            location-preference: location-preference,
            tools-required: tools-required,
            certification-verified: false,
            created-date: burn-block-height,
            last-updated: burn-block-height,
            active: true,
            rating-average: u0,
            total-ratings: u0
          }
        )
        
        ;; Create user-skill mapping
        (map-set user-skill-mappings
          { user: tx-sender, skill-id: skill-id }
          {
            proficiency-level: experience-level,
            teaching-available: true,
            mentoring-available: true,
            collaboration-interested: true,
            last-offered: burn-block-height,
            completion-count: u0
          }
        )
        
        ;; Update user profile
        (map-set user-profiles
          { user: tx-sender }
          (merge user-profile {
            total-skills: (+ current-skills u1),
            last-active: burn-block-height,
            reputation-score: (+ (get reputation-score user-profile) u5)
          })
        )
        
        ;; Update category skill count
        (unwrap-panic (update-category-skill-count category-id true))
        
        (var-set skill-counter skill-id)
        (var-set total-registered-skills (+ (var-get total-registered-skills) u1))
        (ok skill-id)
      )
    )
  )
)

(define-public (update-skill (skill-id uint) (title (string-ascii 100)) (description (string-ascii 500)) (experience-level uint) (availability-schedule (string-ascii 200)) (tools-required (list 10 (string-ascii 50))))
  (begin
    (let (
      (skill (unwrap! (map-get? registered-skills { skill-id: skill-id }) ERR_SKILL_NOT_FOUND))
    )
      (asserts! (is-eq (get provider skill) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (validate-experience-level experience-level) ERR_INVALID_RATING)
      
      (map-set registered-skills
        { skill-id: skill-id }
        (merge skill {
          title: title,
          description: description,
          experience-level: experience-level,
          availability-schedule: availability-schedule,
          tools-required: tools-required,
          last-updated: burn-block-height
        })
      )
      
      ;; Update user-skill mapping proficiency
      (let (
        (user-skill (unwrap-panic (map-get? user-skill-mappings { user: tx-sender, skill-id: skill-id })))
      )
        (map-set user-skill-mappings
          { user: tx-sender, skill-id: skill-id }
          (merge user-skill { proficiency-level: experience-level })
        )
      )
      
      (ok true)
    )
  )
)

(define-public (set-skill-availability (skill-id uint) (day-of-week uint) (available bool) (start-time uint) (end-time uint) (max-bookings uint))
  (begin
    (let (
      (skill (unwrap! (map-get? registered-skills { skill-id: skill-id }) ERR_SKILL_NOT_FOUND))
    )
      (asserts! (is-eq (get provider skill) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (and (<= day-of-week u7) (>= day-of-week u1)) ERR_INVALID_AVAILABILITY)
      (asserts! (< start-time end-time) ERR_INVALID_AVAILABILITY)
      
      (map-set skill-availability
        { skill-id: skill-id, day-of-week: day-of-week }
        {
          available: available,
          start-time: start-time,
          end-time: end-time,
          max-bookings: max-bookings,
          current-bookings: u0
        }
      )
      (ok true)
    )
  )
)

(define-public (rate-skill (skill-id uint) (rating uint) (review (string-ascii 300)))
  (begin
    (let (
      (skill (unwrap! (map-get? registered-skills { skill-id: skill-id }) ERR_SKILL_NOT_FOUND))
    )
      (asserts! (and (>= rating u1) (<= rating u10)) ERR_INVALID_RATING)
      (asserts! (not (is-eq (get provider skill) tx-sender)) ERR_UNAUTHORIZED)
      
      ;; Check if user has already rated this skill
      (asserts! (is-none (map-get? skill-ratings { skill-id: skill-id, rater: tx-sender })) ERR_ALREADY_EXISTS)
      
      ;; Add rating
      (map-set skill-ratings
        { skill-id: skill-id, rater: tx-sender }
        {
          rating: rating,
          review: review,
          service-date: burn-block-height,
          verified-service: false,
          helpful-votes: u0
        }
      )
      
      ;; Update skill average rating
      (let (
        (current-total (get total-ratings skill))
        (current-average (get rating-average skill))
        (new-total (+ current-total u1))
        (new-average (/ (+ (* current-average current-total) rating) new-total))
      )
        (map-set registered-skills
          { skill-id: skill-id }
          (merge skill {
            rating-average: new-average,
            total-ratings: new-total
          })
        )
      )
      
      (ok true)
    )
  )
)

(define-public (add-portfolio-item (item-id uint) (title (string-ascii 100)) (description (string-ascii 300)) (skill-category uint) (evidence-link (string-ascii 200)))
  (begin
    (asserts! (is-some (map-get? user-profiles { user: tx-sender })) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? skill-categories { category-id: skill-category })) ERR_SKILL_NOT_FOUND)
    
    (map-set portfolio-items
      { user: tx-sender, item-id: item-id }
      {
        title: title,
        description: description,
        skill-category: skill-category,
        completion-date: burn-block-height,
        evidence-link: evidence-link,
        verified: false
      }
    )
    (ok true)
  )
)

(define-public (endorse-skill (endorsed-user principal) (skill-id uint) (endorsement-text (string-ascii 200)) (relationship (string-ascii 50)))
  (begin
    (let (
      (skill (unwrap! (map-get? registered-skills { skill-id: skill-id }) ERR_SKILL_NOT_FOUND))
    )
      (asserts! (is-eq (get provider skill) endorsed-user) ERR_INVALID_SKILL)
      (asserts! (not (is-eq tx-sender endorsed-user)) ERR_UNAUTHORIZED)
      
      (map-set skill-endorsements
        { endorser: tx-sender, endorsed: endorsed-user, skill-id: skill-id }
        {
          endorsement-text: endorsement-text,
          endorsement-date: burn-block-height,
          relationship: relationship,
          verified: false
        }
      )
      (ok true)
    )
  )
)

(define-public (deactivate-skill (skill-id uint))
  (begin
    (let (
      (skill (unwrap! (map-get? registered-skills { skill-id: skill-id }) ERR_SKILL_NOT_FOUND))
    )
      (asserts! (is-eq (get provider skill) tx-sender) ERR_UNAUTHORIZED)
      
      (map-set registered-skills
        { skill-id: skill-id }
        (merge skill { active: false })
      )
      
      ;; Update category skill count
      (unwrap-panic (update-category-skill-count (get category-id skill) false))
      
      (ok true)
    )
  )
)

;; Read-Only Functions
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-skill-info (skill-id uint))
  (map-get? registered-skills { skill-id: skill-id })
)

(define-read-only (get-skill-category (category-id uint))
  (map-get? skill-categories { category-id: category-id })
)

(define-read-only (get-user-skill-mapping (user principal) (skill-id uint))
  (map-get? user-skill-mappings { user: user, skill-id: skill-id })
)

(define-read-only (get-skill-availability (skill-id uint) (day-of-week uint))
  (map-get? skill-availability { skill-id: skill-id, day-of-week: day-of-week })
)

(define-read-only (get-skill-rating (skill-id uint) (rater principal))
  (map-get? skill-ratings { skill-id: skill-id, rater: rater })
)

(define-read-only (get-portfolio-item (user principal) (item-id uint))
  (map-get? portfolio-items { user: user, item-id: item-id })
)

(define-read-only (get-skill-endorsement (endorser principal) (endorsed principal) (skill-id uint))
  (map-get? skill-endorsements { endorser: endorser, endorsed: endorsed, skill-id: skill-id })
)

(define-read-only (get-reputation-score (user principal))
  (calculate-reputation-score user)
)

(define-read-only (get-total-registered-skills)
  (var-get total-registered-skills)
)

(define-read-only (get-skill-counter)
  (var-get skill-counter)
)

(define-read-only (get-category-counter)
  (var-get category-counter)
)

(define-read-only (get-admin)
  (var-get admin)
)
