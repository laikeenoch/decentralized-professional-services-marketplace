;; Service Provider Matcher
;; Match businesses with qualified professional service providers with expertise validation

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-STATUS (err u403))
(define-constant ERR-ACCESS-DENIED (err u405))

;; Data Variables
(define-data-var provider-counter uint u0)
(define-data-var project-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var platform-fee uint u2000000) ;; 2 STX in microSTX
(define-data-var service-enabled bool true)

;; Data Maps
(define-map service-providers
  uint
  {
    wallet: principal,
    name: (string-ascii 100),
    expertise: (string-ascii 200),
    hourly-rate: uint,
    availability-status: (string-ascii 20),
    total-projects: uint,
    successful-projects: uint,
    verification-level: uint,
    skills: (list 10 (string-ascii 50)),
    location: (string-ascii 100),
    joined-at: uint,
    last-active: uint
  }
)

(define-map projects
  uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    duration: uint,
    required-skills: (list 5 (string-ascii 50)),
    client: principal,
    status: (string-ascii 20),
    category: (string-ascii 50),
    complexity-level: uint,
    posted-at: uint,
    deadline: uint,
    selected-provider: (optional uint)
  }
)

(define-map proposals
  uint
  {
    project-id: uint,
    provider-id: uint,
    proposed-rate: uint,
    estimated-duration: uint,
    proposal-text: (string-ascii 500),
    status: (string-ascii 20),
    submitted-at: uint,
    client-response: (optional (string-ascii 200))
  }
)

(define-map service-agreements
  { project-id: uint, provider-id: uint }
  {
    hourly-rate: uint,
    total-budget: uint,
    milestones: (list 5 (string-ascii 100)),
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20),
    escrow-amount: uint,
    completed-milestones: uint
  }
)

(define-map provider-credentials
  uint
  {
    education: (string-ascii 200),
    certifications: (list 5 (string-ascii 100)),
    experience-years: uint,
    portfolio-links: (list 3 (string-ascii 200)),
    verified-by: (optional principal),
    verification-date: uint,
    credential-score: uint
  }
)

(define-map client-reviews
  { project-id: uint, provider-id: uint }
  {
    rating: uint,
    review-text: (string-ascii 300),
    communication-score: uint,
    quality-score: uint,
    timeliness-score: uint,
    would-recommend: bool,
    reviewed-at: uint
  }
)

(define-map matching-preferences
  principal
  {
    preferred-skills: (list 10 (string-ascii 50)),
    max-budget: uint,
    preferred-duration: uint,
    quality-preference: uint,
    location-preference: (string-ascii 100),
    communication-preference: (string-ascii 50)
  }
)

;; Private Functions
(define-private (calculate-match-score (provider-id uint) (project-id uint))
  (let ((provider-data (unwrap! (map-get? service-providers provider-id) u0))
        (project-data (unwrap! (map-get? projects project-id) u0)))
    (let ((skill-match (calculate-skill-overlap (get skills provider-data) (get required-skills project-data)))
          (budget-fit (calculate-budget-compatibility (get hourly-rate provider-data) (get budget project-data)))
          (experience-factor (if (<= (get successful-projects provider-data) u10) (get successful-projects provider-data) u10))
          (verification-bonus (* (get verification-level provider-data) u5)))
      (+ skill-match budget-fit experience-factor verification-bonus)
    )
  )
)

(define-private (calculate-skill-overlap (provider-skills (list 10 (string-ascii 50))) (required-skills (list 5 (string-ascii 50))))
  (let ((matches (filter is-skill-match (map check-skill-presence required-skills))))
    (* (len matches) u20) ;; 20 points per matching skill
  )
)

(define-private (check-skill-presence (skill (string-ascii 50)))
  skill ;; Simplified implementation
)

(define-private (is-skill-match (skill (string-ascii 50)))
  (> (len skill) u0) ;; Simplified matching logic
)

(define-private (calculate-budget-compatibility (hourly-rate uint) (project-budget uint))
  (let ((estimated-hours (/ project-budget hourly-rate)))
    (if (and (>= estimated-hours u10) (<= estimated-hours u200))
      u30 ;; Good budget fit
      u10 ;; Less ideal budget fit
    )
  )
)

(define-private (update-provider-stats (provider-id uint) (success bool))
  (match (map-get? service-providers provider-id)
    provider-data
    (map-set service-providers provider-id (merge provider-data {
      total-projects: (+ (get total-projects provider-data) u1),
      successful-projects: (if success 
                             (+ (get successful-projects provider-data) u1)
                             (get successful-projects provider-data)),
      last-active: burn-block-height
    }))
    false
  )
)

;; Public Functions
(define-public (register-service-provider (name (string-ascii 100)) (expertise (string-ascii 200))
                                         (hourly-rate uint) (skills (list 10 (string-ascii 50)))
                                         (location (string-ascii 100)))
  (let ((provider-id (var-get provider-counter)))
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len expertise) u0) ERR-INVALID-INPUT)
    (asserts! (> hourly-rate u0) ERR-INVALID-INPUT)
    (asserts! (> (len skills) u0) ERR-INVALID-INPUT)
    
    ;; Pay registration fee
    (try! (stx-transfer? (var-get platform-fee) tx-sender CONTRACT-OWNER))
    
    (map-set service-providers provider-id {
      wallet: tx-sender,
      name: name,
      expertise: expertise,
      hourly-rate: hourly-rate,
      availability-status: "available",
      total-projects: u0,
      successful-projects: u0,
      verification-level: u1,
      skills: skills,
      location: location,
      joined-at: burn-block-height,
      last-active: burn-block-height
    })
    
    (var-set provider-counter (+ provider-id u1))
    (ok provider-id)
  )
)

(define-public (post-project (title (string-ascii 100)) (description (string-ascii 500))
                            (budget uint) (duration uint) (required-skills (list 5 (string-ascii 50)))
                            (category (string-ascii 50)) (complexity-level uint) (deadline uint))
  (let ((project-id (var-get project-counter)))
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> (len description) u0) ERR-INVALID-INPUT)
    (asserts! (> budget u0) ERR-INVALID-INPUT)
    (asserts! (> duration u0) ERR-INVALID-INPUT)
    (asserts! (<= complexity-level u5) ERR-INVALID-INPUT)
    (asserts! (> deadline burn-block-height) ERR-INVALID-INPUT)
    
    ;; Pay project posting fee
    (try! (stx-transfer? (var-get platform-fee) tx-sender CONTRACT-OWNER))
    
    (map-set projects project-id {
      title: title,
      description: description,
      budget: budget,
      duration: duration,
      required-skills: required-skills,
      client: tx-sender,
      status: "open",
      category: category,
      complexity-level: complexity-level,
      posted-at: burn-block-height,
      deadline: deadline,
      selected-provider: none
    })
    
    (var-set project-counter (+ project-id u1))
    (ok project-id)
  )
)

(define-public (submit-proposal (project-id uint) (provider-id uint) (proposed-rate uint)
                               (estimated-duration uint) (proposal-text (string-ascii 500)))
  (let ((proposal-id (var-get proposal-counter))
        (project-data (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (provider-data (unwrap! (map-get? service-providers provider-id) ERR-NOT-FOUND)))
    
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get wallet provider-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project-data) "open") ERR-INVALID-STATUS)
    (asserts! (> proposed-rate u0) ERR-INVALID-INPUT)
    (asserts! (> estimated-duration u0) ERR-INVALID-INPUT)
    (asserts! (> (len proposal-text) u0) ERR-INVALID-INPUT)
    (asserts! (< burn-block-height (get deadline project-data)) ERR-INVALID-INPUT)
    
    ;; Pay proposal submission fee
    (try! (stx-transfer? (/ (var-get platform-fee) u4) tx-sender CONTRACT-OWNER)) ;; 25% of platform fee
    
    (map-set proposals proposal-id {
      project-id: project-id,
      provider-id: provider-id,
      proposed-rate: proposed-rate,
      estimated-duration: estimated-duration,
      proposal-text: proposal-text,
      status: "submitted",
      submitted-at: burn-block-height,
      client-response: none
    })
    
    (var-set proposal-counter (+ proposal-id u1))
    (ok proposal-id)
  )
)

(define-public (accept-proposal (proposal-id uint) (escrow-amount uint))
  (let ((proposal-data (unwrap! (map-get? proposals proposal-id) ERR-NOT-FOUND))
        (project-data (unwrap! (map-get? projects (get project-id proposal-data)) ERR-NOT-FOUND))
        (provider-data (unwrap! (map-get? service-providers (get provider-id proposal-data)) ERR-NOT-FOUND)))
    
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get client project-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status proposal-data) "submitted") ERR-INVALID-STATUS)
    (asserts! (is-eq (get status project-data) "open") ERR-INVALID-STATUS)
    (asserts! (>= escrow-amount (get proposed-rate proposal-data)) ERR-INVALID-INPUT)
    
    ;; Transfer escrow to contract
    (try! (stx-transfer? escrow-amount tx-sender (as-contract tx-sender)))
    
    ;; Update proposal status
    (map-set proposals proposal-id (merge proposal-data {
      status: "accepted",
      client-response: (some "Proposal accepted")
    }))
    
    ;; Update project status
    (map-set projects (get project-id proposal-data) (merge project-data {
      status: "in-progress",
      selected-provider: (some (get provider-id proposal-data))
    }))
    
    ;; Create service agreement
    (map-set service-agreements 
      { project-id: (get project-id proposal-data), provider-id: (get provider-id proposal-data) }
      {
        hourly-rate: (get proposed-rate proposal-data),
        total-budget: (get budget project-data),
        milestones: (list "Project Started" "50% Complete" "Final Delivery"),
        start-date: burn-block-height,
        end-date: (+ burn-block-height (get estimated-duration proposal-data)),
        status: "active",
        escrow-amount: escrow-amount,
        completed-milestones: u0
      }
    )
    
    ;; Update provider availability
    (map-set service-providers (get provider-id proposal-data) (merge provider-data {
      availability-status: "busy",
      last-active: burn-block-height
    }))
    
    (ok {
      project-id: (get project-id proposal-data),
      provider-id: (get provider-id proposal-data),
      escrow-amount: escrow-amount
    })
  )
)

(define-public (complete-milestone (project-id uint) (provider-id uint) (milestone-number uint))
  (let ((agreement-key { project-id: project-id, provider-id: provider-id })
        (agreement-data (unwrap! (map-get? service-agreements agreement-key) ERR-NOT-FOUND))
        (provider-data (unwrap! (map-get? service-providers provider-id) ERR-NOT-FOUND)))
    
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get wallet provider-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status agreement-data) "active") ERR-INVALID-STATUS)
    (asserts! (> milestone-number u0) ERR-INVALID-INPUT)
    (asserts! (<= milestone-number u3) ERR-INVALID-INPUT)
    (asserts! (is-eq milestone-number (+ (get completed-milestones agreement-data) u1)) ERR-INVALID-INPUT)
    
    ;; Calculate payment amount (33% per milestone)
    (let ((milestone-payment (/ (get escrow-amount agreement-data) u3))
          (new-completed-milestones (+ (get completed-milestones agreement-data) u1)))
      
      ;; Release payment to provider
      (try! (as-contract (stx-transfer? milestone-payment tx-sender (get wallet provider-data))))
      
      ;; Update agreement
      (map-set service-agreements agreement-key (merge agreement-data {
        completed-milestones: new-completed-milestones,
        status: (if (is-eq new-completed-milestones u3) "completed" "active")
      }))
      
      ;; If final milestone, update project and provider status
      (if (is-eq new-completed-milestones u3)
        (begin
          (match (map-get? projects project-id)
            project-data (map-set projects project-id (merge project-data { status: "completed" }))
            false
          )
          (map-set service-providers provider-id (merge provider-data {
            availability-status: "available",
            last-active: burn-block-height
          }))
          (update-provider-stats provider-id true)
        )
        true
      )
    )
    
    (ok {
      milestone-number: milestone-number,
      payment-released: (/ (get escrow-amount agreement-data) u3),
      remaining-milestones: (- u3 (+ (get completed-milestones agreement-data) u1))
    })
  )
)

(define-public (add-credentials (provider-id uint) (education (string-ascii 200))
                               (certifications (list 5 (string-ascii 100))) (experience-years uint)
                               (portfolio-links (list 3 (string-ascii 200))))
  (let ((provider-data (unwrap! (map-get? service-providers provider-id) ERR-NOT-FOUND)))
    (asserts! (var-get service-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get wallet provider-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> (len education) u0) ERR-INVALID-INPUT)
    
    (map-set provider-credentials provider-id {
      education: education,
      certifications: certifications,
      experience-years: experience-years,
      portfolio-links: portfolio-links,
      verified-by: none,
      verification-date: u0,
      credential-score: (+ (* experience-years u10) (* (len certifications) u20))
    })
    
    (ok true)
  )
)

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set platform-fee new-fee)
    (ok new-fee)
  )
)

(define-public (toggle-service (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set service-enabled enabled)
    (ok enabled)
  )
)

;; Read-only functions
(define-read-only (get-service-provider (provider-id uint))
  (map-get? service-providers provider-id)
)

(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-service-agreement (project-id uint) (provider-id uint))
  (map-get? service-agreements { project-id: project-id, provider-id: provider-id })
)

(define-read-only (get-provider-credentials (provider-id uint))
  (map-get? provider-credentials provider-id)
)

(define-read-only (get-match-score (provider-id uint) (project-id uint))
  (calculate-match-score provider-id project-id)
)

(define-read-only (get-counters)
  {
    providers: (var-get provider-counter),
    projects: (var-get project-counter),
    proposals: (var-get proposal-counter)
  }
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

(define-read-only (is-service-enabled)
  (var-get service-enabled)
)

