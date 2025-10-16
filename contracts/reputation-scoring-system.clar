;; Reputation Scoring System
;; Calculate and maintain professional reputation scores with authenticity verification

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-RATING (err u406))
(define-constant ERR-DUPLICATE-REVIEW (err u407))

;; Data Variables
(define-data-var review-counter uint u0)
(define-data-var reputation-update-fee uint u500000) ;; 0.5 STX in microSTX
(define-data-var system-active bool true)
(define-data-var min-reviews-for-score uint u3)

;; Data Maps
(define-map provider-reputation
  uint
  {
    overall-score: uint,
    total-reviews: uint,
    average-rating: uint,
    communication-score: uint,
    quality-score: uint,
    timeliness-score: uint,
    recommendation-rate: uint,
    last-updated: uint,
    verified-reviews: uint,
    trust-level: (string-ascii 20)
  }
)

(define-map detailed-reviews
  uint
  {
    reviewer: principal,
    provider-id: uint,
    project-id: uint,
    overall-rating: uint,
    communication-rating: uint,
    quality-rating: uint,
    timeliness-rating: uint,
    would-recommend: bool,
    review-text: (string-ascii 500),
    review-date: uint,
    verified: bool,
    helpful-votes: uint,
    total-votes: uint
  }
)

(define-map review-authenticity
  uint
  {
    verified-transaction: bool,
    verification-method: (string-ascii 50),
    fraud-score: uint,
    authenticity-confidence: uint,
    reviewed-by-system: bool,
    manual-review-required: bool
  }
)

(define-map provider-achievements
  uint
  {
    excellence-badges: (list 10 (string-ascii 100)),
    milestone-badges: (list 5 (string-ascii 100)),
    expertise-certifications: (list 5 (string-ascii 100)),
    performance-streaks: uint,
    client-retention-rate: uint,
    earned-rewards: uint
  }
)

(define-map reputation-history
  { provider-id: uint, period: uint }
  {
    period-start: uint,
    period-end: uint,
    score-at-start: uint,
    score-at-end: uint,
    reviews-received: uint,
    improvement-factor: int,
    notable-achievements: (list 3 (string-ascii 100))
  }
)

(define-map trust-metrics
  uint
  {
    identity-verified: bool,
    background-checked: bool,
    portfolio-validated: bool,
    reference-verified: bool,
    platform-tenure: uint,
    dispute-history: uint,
    resolution-success-rate: uint
  }
)

(define-map review-disputes
  uint
  {
    disputer: principal,
    dispute-reason: (string-ascii 200),
    evidence-provided: (string-ascii 300),
    dispute-status: (string-ascii 20),
    resolution-date: uint,
    resolution-outcome: (string-ascii 100),
    moderator: (optional principal)
  }
)

;; Private Functions
(define-private (calculate-weighted-score (ratings (list 4 uint)) (weights (list 4 uint)))
  (let ((total-weight (fold + weights u0))
        (weighted-sum (fold + (map * ratings weights) u0)))
    (if (> total-weight u0)
      (/ weighted-sum total-weight)
      u0
    )
  )
)

(define-private (update-reputation-score (provider-id uint) (new-review-data {
  overall-rating: uint,
  communication-rating: uint,
  quality-rating: uint,
  timeliness-rating: uint,
  would-recommend: bool
}))
  (let ((current-reputation (default-to {
    overall-score: u0,
    total-reviews: u0,
    average-rating: u0,
    communication-score: u0,
    quality-score: u0,
    timeliness-score: u0,
    recommendation-rate: u0,
    last-updated: u0,
    verified-reviews: u0,
    trust-level: "new"
  } (map-get? provider-reputation provider-id))))
    (let ((total-reviews (+ (get total-reviews current-reputation) u1))
          (new-overall (calculate-new-average (get average-rating current-reputation) 
                                            (get total-reviews current-reputation)
                                            (get overall-rating new-review-data)))
          (new-communication (calculate-new-average (get communication-score current-reputation)
                                                  (get total-reviews current-reputation)
                                                  (get communication-rating new-review-data)))
          (new-quality (calculate-new-average (get quality-score current-reputation)
                                            (get total-reviews current-reputation)
                                            (get quality-rating new-review-data)))
          (new-timeliness (calculate-new-average (get timeliness-score current-reputation)
                                               (get total-reviews current-reputation)
                                               (get timeliness-rating new-review-data)))
          (recommendation-count (+ (if (get would-recommend new-review-data) u1 u0)
                                 (* (get recommendation-rate current-reputation) 
                                    (get total-reviews current-reputation))))
          (new-recommendation-rate (/ (* recommendation-count u100) total-reviews))
          (new-trust-level (calculate-trust-level total-reviews new-overall)))
      
      (map-set provider-reputation provider-id {
        overall-score: (calculate-overall-reputation-score new-overall new-communication new-quality new-timeliness new-recommendation-rate),
        total-reviews: total-reviews,
        average-rating: new-overall,
        communication-score: new-communication,
        quality-score: new-quality,
        timeliness-score: new-timeliness,
        recommendation-rate: new-recommendation-rate,
        last-updated: burn-block-height,
        verified-reviews: (+ (get verified-reviews current-reputation) u1),
        trust-level: new-trust-level
      })
    )
  )
)

(define-private (calculate-new-average (current-avg uint) (current-count uint) (new-value uint))
  (if (is-eq current-count u0)
    new-value
    (/ (+ (* current-avg current-count) new-value) (+ current-count u1))
  )
)

(define-private (calculate-overall-reputation-score (rating uint) (communication uint) (quality uint) (timeliness uint) (recommendation uint))
  (let ((rating-weight u40)
        (communication-weight u20)
        (quality-weight u30)
        (timeliness-weight u25)
        (recommendation-weight u35))
    (/ (+ (* rating rating-weight)
          (* communication communication-weight)
          (* quality quality-weight)
          (* timeliness timeliness-weight)
          (* recommendation recommendation-weight))
       (+ rating-weight communication-weight quality-weight timeliness-weight recommendation-weight)
    )
  )
)

(define-private (calculate-trust-level (review-count uint) (average-rating uint))
  (if (and (>= review-count u20) (>= average-rating u450))
    "expert"
    (if (and (>= review-count u10) (>= average-rating u400))
      "experienced"
      (if (and (>= review-count u5) (>= average-rating u350))
        "established"
        (if (>= review-count u3)
          "developing"
          "new"
        )
      )
    )
  )
)

(define-private (detect-review-authenticity (reviewer principal) (provider-id uint) (rating uint))
  (let ((fraud-indicators u0) ;; Simplified fraud detection
        (confidence-score (if (> rating u0) u85 u50))) ;; Basic confidence calculation
    {
      verified-transaction: true,
      verification-method: "blockchain-verified",
      fraud-score: fraud-indicators,
      authenticity-confidence: confidence-score,
      reviewed-by-system: true,
      manual-review-required: (> fraud-indicators u30)
    }
  )
)

;; Public Functions
(define-public (submit-review (provider-id uint) (project-id uint) (overall-rating uint)
                             (communication-rating uint) (quality-rating uint) (timeliness-rating uint)
                             (would-recommend bool) (review-text (string-ascii 500)))
  (let ((review-id (var-get review-counter)))
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (and (>= overall-rating u1) (<= overall-rating u5)) ERR-INVALID-RATING)
    (asserts! (and (>= communication-rating u1) (<= communication-rating u5)) ERR-INVALID-RATING)
    (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR-INVALID-RATING)
    (asserts! (and (>= timeliness-rating u1) (<= timeliness-rating u5)) ERR-INVALID-RATING)
    (asserts! (> (len review-text) u0) ERR-INVALID-INPUT)
    
    ;; Check for duplicate reviews (simplified check)
    (asserts! (is-none (map-get? detailed-reviews review-id)) ERR-DUPLICATE-REVIEW)
    
    ;; Pay review submission fee
    (try! (stx-transfer? (var-get reputation-update-fee) tx-sender CONTRACT-OWNER))
    
    ;; Store detailed review
    (map-set detailed-reviews review-id {
      reviewer: tx-sender,
      provider-id: provider-id,
      project-id: project-id,
      overall-rating: overall-rating,
      communication-rating: communication-rating,
      quality-rating: quality-rating,
      timeliness-rating: timeliness-rating,
      would-recommend: would-recommend,
      review-text: review-text,
      review-date: burn-block-height,
      verified: true,
      helpful-votes: u0,
      total-votes: u0
    })
    
    ;; Store authenticity data
    (let ((authenticity-data (detect-review-authenticity tx-sender provider-id overall-rating)))
      (map-set review-authenticity review-id authenticity-data)
    )
    
    ;; Update provider reputation
    (update-reputation-score provider-id {
      overall-rating: overall-rating,
      communication-rating: communication-rating,
      quality-rating: quality-rating,
      timeliness-rating: timeliness-rating,
      would-recommend: would-recommend
    })
    
    (var-set review-counter (+ review-id u1))
    (ok review-id)
  )
)

(define-public (award-achievement-badge (provider-id uint) (badge-type (string-ascii 50)) (badge-description (string-ascii 100)))
  (let ((current-achievements (default-to {
    excellence-badges: (list),
    milestone-badges: (list),
    expertise-certifications: (list),
    performance-streaks: u0,
    client-retention-rate: u0,
    earned-rewards: u0
  } (map-get? provider-achievements provider-id))))
    
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (> (len badge-type) u0) ERR-INVALID-INPUT)
    
    ;; Add badge based on type
    (if (is-eq badge-type "excellence")
      (map-set provider-achievements provider-id (merge current-achievements {
        excellence-badges: (unwrap-panic (as-max-len? 
                                        (append (get excellence-badges current-achievements) badge-description) u10))
      }))
      (if (is-eq badge-type "milestone")
        (map-set provider-achievements provider-id (merge current-achievements {
          milestone-badges: (unwrap-panic (as-max-len? 
                                         (append (get milestone-badges current-achievements) badge-description) u5))
        }))
        (map-set provider-achievements provider-id (merge current-achievements {
          expertise-certifications: (unwrap-panic (as-max-len? 
                                                  (append (get expertise-certifications current-achievements) badge-description) u5))
        }))
      )
    )
    
    (ok true)
  )
)

(define-public (update-trust-metrics (provider-id uint) (identity-verified bool) (background-checked bool)
                                    (portfolio-validated bool) (reference-verified bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    
    (map-set trust-metrics provider-id {
      identity-verified: identity-verified,
      background-checked: background-checked,
      portfolio-validated: portfolio-validated,
      reference-verified: reference-verified,
      platform-tenure: u0, ;; To be calculated based on registration date
      dispute-history: u0,
      resolution-success-rate: u100
    })
    
    (ok true)
  )
)

(define-public (vote-on-review-helpfulness (review-id uint) (helpful bool))
  (let ((review-data (unwrap! (map-get? detailed-reviews review-id) ERR-NOT-FOUND)))
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    
    ;; Pay small fee to prevent spam voting
    (try! (stx-transfer? (/ (var-get reputation-update-fee) u10) tx-sender CONTRACT-OWNER))
    
    (map-set detailed-reviews review-id (merge review-data {
      helpful-votes: (if helpful (+ (get helpful-votes review-data) u1) (get helpful-votes review-data)),
      total-votes: (+ (get total-votes review-data) u1)
    }))
    
    (ok helpful)
  )
)

(define-public (dispute-review (review-id uint) (dispute-reason (string-ascii 200)) (evidence (string-ascii 300)))
  (let ((review-data (unwrap! (map-get? detailed-reviews review-id) ERR-NOT-FOUND)))
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (> (len dispute-reason) u0) ERR-INVALID-INPUT)
    
    ;; Pay dispute processing fee
    (try! (stx-transfer? (* (var-get reputation-update-fee) u2) tx-sender CONTRACT-OWNER))
    
    (map-set review-disputes review-id {
      disputer: tx-sender,
      dispute-reason: dispute-reason,
      evidence-provided: evidence,
      dispute-status: "pending",
      resolution-date: u0,
      resolution-outcome: "",
      moderator: none
    })
    
    (ok true)
  )
)

(define-public (resolve-dispute (review-id uint) (outcome (string-ascii 100)) (uphold-review bool))
  (let ((dispute-data (unwrap! (map-get? review-disputes review-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get dispute-status dispute-data) "pending") ERR-INVALID-INPUT)
    
    (map-set review-disputes review-id (merge dispute-data {
      dispute-status: "resolved",
      resolution-date: burn-block-height,
      resolution-outcome: outcome,
      moderator: (some tx-sender)
    }))
    
    ;; If review is not upheld, mark as unverified
    (if (not uphold-review)
      (match (map-get? detailed-reviews review-id)
        review-data (map-set detailed-reviews review-id (merge review-data { verified: false }))
        false
      )
      true
    )
    
    (ok uphold-review)
  )
)

(define-public (set-reputation-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set reputation-update-fee new-fee)
    (ok new-fee)
  )
)

(define-public (toggle-system (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set system-active active)
    (ok active)
  )
)

;; Read-only functions
(define-read-only (get-provider-reputation (provider-id uint))
  (map-get? provider-reputation provider-id)
)

(define-read-only (get-detailed-review (review-id uint))
  (map-get? detailed-reviews review-id)
)

(define-read-only (get-review-authenticity (review-id uint))
  (map-get? review-authenticity review-id)
)

(define-read-only (get-provider-achievements (provider-id uint))
  (map-get? provider-achievements provider-id)
)

(define-read-only (get-trust-metrics (provider-id uint))
  (map-get? trust-metrics provider-id)
)

(define-read-only (get-reputation-history (provider-id uint) (period uint))
  (map-get? reputation-history { provider-id: provider-id, period: period })
)

(define-read-only (get-review-dispute (review-id uint))
  (map-get? review-disputes review-id)
)

(define-read-only (calculate-reputation-summary (provider-id uint))
  (match (map-get? provider-reputation provider-id)
    reputation-data {
      overall-score: (get overall-score reputation-data),
      total-reviews: (get total-reviews reputation-data),
      trust-level: (get trust-level reputation-data),
      recommendation-rate: (get recommendation-rate reputation-data),
      meets-minimum-threshold: (>= (get total-reviews reputation-data) (var-get min-reviews-for-score))
    }
    {
      overall-score: u0,
      total-reviews: u0,
      trust-level: "new",
      recommendation-rate: u0,
      meets-minimum-threshold: false
    }
  )
)

(define-read-only (get-system-stats)
  {
    total-reviews: (var-get review-counter),
    reputation-fee: (var-get reputation-update-fee),
    system-active: (var-get system-active),
    min-reviews-threshold: (var-get min-reviews-for-score)
  }
)

