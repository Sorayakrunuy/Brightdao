;; Predictive Maintenance Analytics System - AI-powered streetlight maintenance prediction
;; Uses community data and sensor inputs to predict maintenance needs

(define-constant err-location-not-found (err u400))
(define-constant err-prediction-not-found (err u401))
(define-constant err-insufficient-data (err u402))
(define-constant err-invalid-sensor-data (err u403))
(define-constant err-not-authorized (err u404))
(define-constant err-prediction-expired (err u405))

(define-data-var analytics-id-nonce uint u0)
(define-data-var sensor-data-reward uint u50000) ;; 0.05 STX for sensor data submission
(define-data-var prediction-accuracy-threshold uint u75) ;; 75% accuracy required

;; Streetlight maintenance history and analytics
(define-map streetlight-analytics
  (string-ascii 100) ;; location
  {
    total-reports: uint,
    total-repairs: uint,
    average-repair-time: uint,
    last-maintenance: uint,
    failure-pattern: uint, ;; Encoded pattern data
    risk-score: uint, ;; 1-100 scale
    next-predicted-failure: uint,
    prediction-confidence: uint
  }
)

;; Sensor data submissions from community
(define-map sensor-data-submissions
  uint
  {
    location: (string-ascii 100),
    submitter: principal,
    sensor-type: (string-ascii 20), ;; "brightness", "flicker", "motion", "power"
    sensor-value: uint,
    timestamp: uint,
    verified: bool,
    accuracy-score: uint
  }
)

;; Maintenance predictions
(define-map maintenance-predictions
  uint
  {
    location: (string-ascii 100),
    predicted-failure-date: uint,
    failure-type: (string-ascii 50),
    confidence-level: uint,
    predicted-cost: uint,
    prevention-window: uint,
    created-at: uint,
    validated: bool,
    actual-failure-date: uint
  }
)

;; Community sensor contributors
(define-map sensor-contributors
  principal
  {
    total-submissions: uint,
    accurate-submissions: uint,
    reputation-score: uint,
    total-rewards: uint,
    specialized-sensors: (list 5 (string-ascii 20))
  }
)

;; Predictive maintenance rewards
(define-map prediction-rewards
  uint
  {
    predictor: principal,
    location: (string-ascii 100),
    prediction-date: uint,
    actual-failure-date: uint,
    accuracy-percentage: uint,
    reward-amount: uint,
    claimed: bool
  }
)

;; Environmental factors affecting maintenance
(define-map environmental-factors
  (string-ascii 100)
  {
    weather-exposure: uint, ;; 1-10 scale
    traffic-impact: uint,
    vandalism-risk: uint,
    power-grid-stability: uint,
    last-updated: uint
  }
)

;; Private helper functions

;; Calculate confidence level for predictions
(define-private (calculate-confidence-level 
  (analytics-data { total-reports: uint, total-repairs: uint, average-repair-time: uint, last-maintenance: uint, failure-pattern: uint, risk-score: uint, next-predicted-failure: uint, prediction-confidence: uint }))
  (let
    (
      (data-points (get total-reports analytics-data))
      (repair-history (get total-repairs analytics-data))
    )
    (if (> data-points u20)
      u90 ;; High confidence with lots of data
      (if (> data-points u10)
        u75 ;; Good confidence
        u50 ;; Moderate confidence
      )
    )
  )
)

;; Calculate predicted maintenance cost
(define-private (calculate-predicted-cost 
  (analytics-data { total-reports: uint, total-repairs: uint, average-repair-time: uint, last-maintenance: uint, failure-pattern: uint, risk-score: uint, next-predicted-failure: uint, prediction-confidence: uint }))
  (let
    (
      (base-cost u500000) ;; 0.5 STX base cost
      (risk-multiplier (get risk-score analytics-data))
    )
    (+ base-cost (* risk-multiplier u10000))
  )
)

;; Validate sensor data inputs
(define-private (is-valid-sensor-data (sensor-type (string-ascii 20)) (sensor-value uint))
  (if (is-eq sensor-type "brightness")
    (and (>= sensor-value u0) (<= sensor-value u100))
    (if (is-eq sensor-type "flicker")
      (and (>= sensor-value u0) (<= sensor-value u10))
      (if (is-eq sensor-type "motion")
        (and (>= sensor-value u0) (<= sensor-value u1))
        (if (is-eq sensor-type "power")
          (and (>= sensor-value u0) (<= sensor-value u300))
          false
        )
      )
    )
  )
)

;; Update streetlight analytics with new sensor data
(define-private (update-streetlight-analytics 
  (location (string-ascii 100)) 
  (submission-id uint) 
  (sensor-type (string-ascii 20)) 
  (sensor-value uint))
  (let
    (
      (current-analytics (default-to 
        { total-reports: u0, total-repairs: u0, average-repair-time: u0, last-maintenance: u0, 
          failure-pattern: u0, risk-score: u50, next-predicted-failure: u0, prediction-confidence: u0 }
        (map-get? streetlight-analytics location)))
      (updated-risk (update-risk-score-with-sensor current-analytics sensor-type sensor-value))
    )
    (map-set streetlight-analytics location
      (merge current-analytics { risk-score: updated-risk })
    )
    true
  )
)

;; Calculate failure prediction
(define-private (calculate-failure-prediction 
  (analytics-data { total-reports: uint, total-repairs: uint, average-repair-time: uint, last-maintenance: uint, failure-pattern: uint, risk-score: uint, next-predicted-failure: uint, prediction-confidence: uint })
  (current-block uint))
  {
    predicted-failure-date: (+ current-block (* (get risk-score analytics-data) u10)),
    failure-type: "power-failure", ;; Simplified
    confidence-level: (calculate-confidence-level analytics-data),
    predicted-cost: (calculate-predicted-cost analytics-data),
    prevention-window: u720 ;; ~5 days
  }
)

;; Calculate prediction accuracy
(define-private (calculate-prediction-accuracy 
  (prediction-data { location: (string-ascii 100), predicted-failure-date: uint, failure-type: (string-ascii 50), confidence-level: uint, predicted-cost: uint, prevention-window: uint, created-at: uint, validated: bool, actual-failure-date: uint })
  (actual-failure-date uint))
  (let
    (
      (predicted-date (get predicted-failure-date prediction-data))
      (date-difference (if (> actual-failure-date predicted-date)
                         (- actual-failure-date predicted-date)
                         (- predicted-date actual-failure-date)))
      (max-acceptable-difference u720) ;; 5 days
    )
    (if (<= date-difference max-acceptable-difference)
      u100 ;; Perfect accuracy
      (if (<= date-difference (* max-acceptable-difference u2))
        u75  ;; Good accuracy
        (if (<= date-difference (* max-acceptable-difference u4))
          u50  ;; Fair accuracy
          u25  ;; Poor accuracy
        )
      )
    )
  )
)

;; Calculate risk score based on environmental factors
(define-private (calculate-risk-score 
  (weather-exposure uint)
  (traffic-impact uint)
  (vandalism-risk uint)
  (power-grid-stability uint))
  (let
    (
      (environmental-risk (+ weather-exposure traffic-impact vandalism-risk))
      (stability-factor (- u10 power-grid-stability))
      (total-risk (+ environmental-risk stability-factor))
    )
    (if (> total-risk u30) u100
      (if (> total-risk u20) u75
        (if (> total-risk u10) u50
          u25
        )
      )
    )
  )
)

;; Update risk score with sensor data
(define-private (update-risk-score-with-sensor 
  (analytics-data { total-reports: uint, total-repairs: uint, average-repair-time: uint, last-maintenance: uint, failure-pattern: uint, risk-score: uint, next-predicted-failure: uint, prediction-confidence: uint })
  (sensor-type (string-ascii 20))
  (sensor-value uint))
  (let
    (
      (current-risk (get risk-score analytics-data))
      (risk-adjustment (calculate-sensor-risk-impact sensor-type sensor-value))
    )
    (+ current-risk risk-adjustment)
  )
)

;; Calculate sensor impact on risk
(define-private (calculate-sensor-risk-impact (sensor-type (string-ascii 20)) (sensor-value uint))
  (if (is-eq sensor-type "brightness")
    (if (< sensor-value u20) u10 u0) ;; Low brightness increases risk
    (if (is-eq sensor-type "flicker")
      (if (> sensor-value u5) u15 u0) ;; High flicker increases risk
      u0
    )
  )
)

;; Submit sensor data for analytics
(define-public (submit-sensor-data 
  (location (string-ascii 100))
  (sensor-type (string-ascii 20))
  (sensor-value uint))
  (let
    (
      (submission-id (+ (var-get analytics-id-nonce) u1))
      (current-block stacks-block-height)
      (reward (var-get sensor-data-reward))
    )
    
    ;; Validate sensor data
    (asserts! (is-valid-sensor-data sensor-type sensor-value) err-invalid-sensor-data)
    
    ;; Create sensor data submission
    (map-set sensor-data-submissions submission-id
      {
        location: location,
        submitter: tx-sender,
        sensor-type: sensor-type,
        sensor-value: sensor-value,
        timestamp: current-block,
        verified: false,
        accuracy-score: u0
      }
    )
    
    ;; Update contributor stats
    (let ((contributor-stats (default-to 
        { total-submissions: u0, accurate-submissions: u0, reputation-score: u50, total-rewards: u0, specialized-sensors: (list) }
        (map-get? sensor-contributors tx-sender))))
      (map-set sensor-contributors tx-sender
        (merge contributor-stats { 
          total-submissions: (+ (get total-submissions contributor-stats) u1)
        })
      )
    )
    
    ;; Pay contributor reward
    (try! (as-contract (stx-transfer? reward tx-sender tx-sender)))
    
    ;; Update analytics data
    (update-streetlight-analytics location submission-id sensor-type sensor-value)
    
    ;; Update nonce
    (var-set analytics-id-nonce submission-id)
    
    (ok submission-id)
  )
)

;; Generate maintenance prediction
(define-public (generate-maintenance-prediction (location (string-ascii 100)))
  (let
    (
      (analytics-data (unwrap! (map-get? streetlight-analytics location) err-location-not-found))
      (prediction-id (+ (var-get analytics-id-nonce) u1))
      (current-block stacks-block-height)
      (prediction-result (calculate-failure-prediction analytics-data current-block))
    )
    
    ;; Check if we have sufficient data
    (asserts! (>= (get total-reports analytics-data) u3) err-insufficient-data)
    
    ;; Create prediction
    (map-set maintenance-predictions prediction-id
      {
        location: location,
        predicted-failure-date: (get predicted-failure-date prediction-result),
        failure-type: (get failure-type prediction-result),
        confidence-level: (get confidence-level prediction-result),
        predicted-cost: (get predicted-cost prediction-result),
        prevention-window: (get prevention-window prediction-result),
        created-at: current-block,
        validated: false,
        actual-failure-date: u0
      }
    )
    
    ;; Update streetlight analytics with prediction
    (map-set streetlight-analytics location
      (merge analytics-data {
        next-predicted-failure: (get predicted-failure-date prediction-result),
        prediction-confidence: (get confidence-level prediction-result)
      })
    )
    
    (var-set analytics-id-nonce prediction-id)
    (ok prediction-result)
  )
)

;; Validate prediction accuracy when maintenance occurs
(define-public (validate-prediction 
  (prediction-id uint)
  (actual-failure-date uint)
  (actual-cost uint))
  (let
    (
      (prediction-data (unwrap! (map-get? maintenance-predictions prediction-id) err-prediction-not-found))
      (current-block stacks-block-height)
      (accuracy (calculate-prediction-accuracy prediction-data actual-failure-date))
    )
    
    ;; Update prediction with actual results
    (map-set maintenance-predictions prediction-id
      (merge prediction-data {
        validated: true,
        actual-failure-date: actual-failure-date
      })
    )
    
    ;; Calculate and distribute rewards for accurate predictions
    (if (>= accuracy (var-get prediction-accuracy-threshold))
      (begin
        (let ((reward-amount (/ (* actual-cost u5) u100))) ;; 5% of actual cost as reward
          (map-set prediction-rewards prediction-id
            {
              predictor: tx-sender,
              location: (get location prediction-data),
              prediction-date: (get created-at prediction-data),
              actual-failure-date: actual-failure-date,
              accuracy-percentage: accuracy,
              reward-amount: reward-amount,
              claimed: false
            }
          )
          (ok reward-amount)
        )
      )
      (ok u0)
    )
  )
)

;; Update environmental factors
(define-public (update-environmental-factors 
  (location (string-ascii 100))
  (weather-exposure uint)
  (traffic-impact uint)
  (vandalism-risk uint)
  (power-grid-stability uint))
  (let
    (
      (current-block stacks-block-height)
    )
    
    ;; Validate input ranges (1-10 scale)
    (asserts! (and (<= weather-exposure u10) (>= weather-exposure u1)) err-invalid-sensor-data)
    (asserts! (and (<= traffic-impact u10) (>= traffic-impact u1)) err-invalid-sensor-data)
    (asserts! (and (<= vandalism-risk u10) (>= vandalism-risk u1)) err-invalid-sensor-data)
    (asserts! (and (<= power-grid-stability u10) (>= power-grid-stability u1)) err-invalid-sensor-data)
    
    ;; Update environmental factors
    (map-set environmental-factors location
      {
        weather-exposure: weather-exposure,
        traffic-impact: traffic-impact,
        vandalism-risk: vandalism-risk,
        power-grid-stability: power-grid-stability,
        last-updated: current-block
      }
    )
    
    ;; Recalculate risk score for location
    (let ((analytics-data (default-to 
            { total-reports: u0, total-repairs: u0, average-repair-time: u0, last-maintenance: u0, 
              failure-pattern: u0, risk-score: u0, next-predicted-failure: u0, prediction-confidence: u0 }
            (map-get? streetlight-analytics location))))
      (map-set streetlight-analytics location
        (merge analytics-data {
          risk-score: (calculate-risk-score weather-exposure traffic-impact vandalism-risk power-grid-stability)
        })
      )
    )
    
    (ok true)
  )
)

;; Claim prediction reward
(define-public (claim-prediction-reward (prediction-id uint))
  (let
    (
      (reward-data (unwrap! (map-get? prediction-rewards prediction-id) err-prediction-not-found))
      (reward-amount (get reward-amount reward-data))
    )
    
    ;; Check authorization and status
    (asserts! (is-eq tx-sender (get predictor reward-data)) err-not-authorized)
    (asserts! (not (get claimed reward-data)) err-prediction-expired)
    
    ;; Transfer reward
    (try! (as-contract (stx-transfer? reward-amount tx-sender (get predictor reward-data))))
    
    ;; Mark as claimed
    (map-set prediction-rewards prediction-id
      (merge reward-data { claimed: true })
    )
    
    (ok reward-amount)
  )
)

;; Read-only functions

(define-read-only (get-streetlight-analytics (location (string-ascii 100)))
  (map-get? streetlight-analytics location)
)

(define-read-only (get-sensor-submission (submission-id uint))
  (map-get? sensor-data-submissions submission-id)
)

(define-read-only (get-maintenance-prediction (prediction-id uint))
  (map-get? maintenance-predictions prediction-id)
)

(define-read-only (get-contributor-stats (contributor principal))
  (map-get? sensor-contributors contributor)
)

(define-read-only (get-environmental-factors (location (string-ascii 100)))
  (map-get? environmental-factors location)
)

(define-read-only (get-prediction-reward (prediction-id uint))
  (map-get? prediction-rewards prediction-id)
)

(define-read-only (get-high-risk-locations)
  ;; Simplified - would return list of locations with risk score > 75
  (list)
)

(define-read-only (get-sensor-data-reward-amount)
  (var-get sensor-data-reward)
)

(define-read-only (get-accuracy-threshold)
  (var-get prediction-accuracy-threshold)
)
