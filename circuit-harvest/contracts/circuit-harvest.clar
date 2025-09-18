;; Circuit Harvest - Decentralized Oracle Network
;; A predictive oracle system with intelligent routing and caching

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-stake (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-expired-data (err u104))
(define-constant minimum-stake u1000000) ;; 1 STX in microSTX

;; Data structures
(define-map data-feeds
  { feed-id: (string-ascii 64) }
  {
    value: uint,
    timestamp: uint,
    provider: principal,
    circuit-score: uint,
    accuracy-score: uint,
    cached: bool
  }
)

(define-map data-providers
  { provider: principal }
  {
    stake: uint,
    reputation: uint,
    total-feeds: uint,
    successful-feeds: uint,
    is-active: bool
  }
)

(define-map circuit-routes
  { route-id: (string-ascii 32) }
  {
    latency: uint,
    cost: uint,
    reliability: uint,
    last-used: uint
  }
)

(define-map predictive-cache
  { cache-key: (string-ascii 64) }
  {
    predicted-value: uint,
    confidence: uint,
    expiry: uint,
    hit-count: uint
  }
)

;; Data variables
(define-data-var total-staked uint u0)
(define-data-var oracle-fee uint u1000) ;; Fee in microSTX
(define-data-var cache-duration uint u3600) ;; 1 hour in seconds

;; Public functions

;; Register as a data provider
(define-public (register-provider (initial-stake uint))
  (let ((current-balance (stx-get-balance tx-sender)))
    (asserts! (>= initial-stake minimum-stake) err-insufficient-stake)
    (asserts! (>= current-balance initial-stake) err-insufficient-stake)
    (try! (stx-transfer? initial-stake tx-sender (as-contract tx-sender)))
    (map-set data-providers
      { provider: tx-sender }
      {
        stake: initial-stake,
        reputation: u100, ;; Starting reputation
        total-feeds: u0,
        successful-feeds: u0,
        is-active: true
      }
    )
    (var-set total-staked (+ (var-get total-staked) initial-stake))
    (ok true)
  )
)

;; Submit data feed with circuit score
(define-public (submit-data-feed 
    (feed-id (string-ascii 64)) 
    (value uint) 
    (route-id (string-ascii 32)))
  (let (
    (provider-data (unwrap! (map-get? data-providers { provider: tx-sender }) err-not-found))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (route-data (default-to 
      { latency: u100, cost: u10, reliability: u95, last-used: u0 }
      (map-get? circuit-routes { route-id: route-id })
    ))
  )
    (asserts! (get is-active provider-data) err-invalid-data)
    (asserts! (> value u0) err-invalid-data)
    
    ;; Calculate circuit score based on route performance
    (let ((circuit-score (calculate-circuit-score route-data)))
      ;; Store the data feed
      (map-set data-feeds
        { feed-id: feed-id }
        {
          value: value,
          timestamp: current-time,
          provider: tx-sender,
          circuit-score: circuit-score,
          accuracy-score: (get reputation provider-data),
          cached: false
        }
      )
      
      ;; Update provider stats
      (map-set data-providers
        { provider: tx-sender }
        (merge provider-data { total-feeds: (+ (get total-feeds provider-data) u1) })
      )
      
      ;; Update route usage
      (map-set circuit-routes
        { route-id: route-id }
        (merge route-data { last-used: current-time })
      )
      
      (ok circuit-score)
    )
  )
)

;; Request data with predictive caching
(define-public (request-data (feed-id (string-ascii 64)) (max-age uint))
  (let (
    (cached-data (map-get? predictive-cache { cache-key: feed-id }))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    ;; Try cache first
    (match cached-data
      cache-entry
      (if (> (get expiry cache-entry) current-time)
        ;; Cache hit - update hit count and return cached value
        (begin
          (map-set predictive-cache
            { cache-key: feed-id }
            (merge cache-entry { hit-count: (+ (get hit-count cache-entry) u1) })
          )
          (ok { 
            value: (get predicted-value cache-entry), 
            source: "cache", 
            circuit-score: u0 
          })
        )
        ;; Cache expired - get fresh data
        (get-fresh-data feed-id max-age)
      )
      ;; No cache entry - get fresh data
      (get-fresh-data feed-id max-age)
    )
  )
)

;; Pre-cache data based on prediction
(define-public (pre-cache-data 
    (cache-key (string-ascii 64)) 
    (predicted-value uint) 
    (confidence uint))
  (let ((current-time (unwrap-panic (get-block-info? time (- block-height u1)))))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= confidence u100) err-invalid-data)
    
    (map-set predictive-cache
      { cache-key: cache-key }
      {
        predicted-value: predicted-value,
        confidence: confidence,
        expiry: (+ current-time (var-get cache-duration)),
        hit-count: u0
      }
    )
    (ok true)
  )
)

;; Update provider reputation based on accuracy
(define-public (update-reputation (provider principal) (accuracy-delta int))
  (let ((provider-data (unwrap! (map-get? data-providers { provider: provider }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (let ((new-reputation 
      (if (>= accuracy-delta 0)
        (+ (get reputation provider-data) (to-uint accuracy-delta))
        (if (> (get reputation provider-data) (to-uint (- accuracy-delta)))
          (- (get reputation provider-data) (to-uint (- accuracy-delta)))
          u1 ;; Minimum reputation of 1
        )
      )
    ))
      (map-set data-providers
        { provider: provider }
        (merge provider-data { reputation: new-reputation })
      )
      (ok new-reputation)
    )
  )
)

;; Read-only functions

;; Get data feed information
(define-read-only (get-data-feed (feed-id (string-ascii 64)))
  (map-get? data-feeds { feed-id: feed-id })
)

;; Get provider information
(define-read-only (get-provider-info (provider principal))
  (map-get? data-providers { provider: provider })
)

;; Get cache statistics
(define-read-only (get-cache-stats (cache-key (string-ascii 64)))
  (map-get? predictive-cache { cache-key: cache-key })
)

;; Get circuit route performance
(define-read-only (get-route-performance (route-id (string-ascii 32)))
  (map-get? circuit-routes { route-id: route-id })
)

;; Private functions

;; Calculate circuit score based on route performance
(define-private (calculate-circuit-score (route-data { latency: uint, cost: uint, reliability: uint, last-used: uint }))
  (let (
    (latency-score (if (<= (get latency route-data) u50) u30 u10))
    (cost-score (if (<= (get cost route-data) u20) u30 u10))
    (reliability-score (if (>= (get reliability route-data) u90) u40 u20))
  )
    (+ latency-score cost-score reliability-score)
  )
)

;; Get fresh data from oracle network
(define-private (get-fresh-data (feed-id (string-ascii 64)) (max-age uint))
  (let (
    (feed-data (unwrap! (map-get? data-feeds { feed-id: feed-id }) err-not-found))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    (data-age (- current-time (get timestamp feed-data)))
  )
    (asserts! (<= data-age max-age) err-expired-data)
    (ok { 
      value: (get value feed-data), 
      source: "oracle", 
      circuit-score: (get circuit-score feed-data) 
    })
  )
)

;; Administrative functions (contract owner only)

;; Set oracle fee
(define-public (set-oracle-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set oracle-fee new-fee)
    (ok true)
  )
)

;; Set cache duration
(define-public (set-cache-duration (duration uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set cache-duration duration)
    (ok true)
  )
)