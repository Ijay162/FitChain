;; FitChain: Fitness Training Reward System
;; Version: 1.0.0

;; Constants
(define-constant GYM_CAPACITY u2500000)
(define-constant BASE_FITNESS_REWARD u42)
(define-constant INTENSITY_BONUS u18)
(define-constant MAX_FITNESS_LEVEL u25)
(define-constant ERR_INVALID_WORKOUT_SESSION u1)
(define-constant ERR_NO_FITNESS_TOKENS u2)
(define-constant ERR_GYM_CAPACITY_EXCEEDED u3)
(define-constant BLOCKS_PER_FITNESS_CYCLE u2160)
(define-constant EQUIPMENT_INVESTMENT_MULTIPLIER u10)
(define-constant MIN_INVESTMENT_PERIOD u1080)
(define-constant EARLY_WITHDRAWAL_PENALTY u25)

;; Data Variables
(define-data-var total-fitness-tokens-distributed uint u0)
(define-data-var total-workout-sessions uint u0)
(define-data-var gym-manager principal tx-sender)

;; Data Maps
(define-map member-workouts principal uint)
(define-map member-fitness-tokens principal uint)
(define-map workout-session-start-time principal uint)
(define-map member-fitness-level principal uint)
(define-map member-last-workout principal uint)
(define-map member-equipment-investment principal uint)
(define-map member-investment-start-block principal uint)
(define-map workout-type-focus principal uint)
(define-map member-training-certifications principal uint)
(define-map performance-skill-mastery principal uint)

;; Public Functions
(define-public (start-workout-session (exercise-type uint) (target-duration uint))
  (let
    (
      (member tx-sender)
    )
    (asserts! (and (> exercise-type u0) (> target-duration u0) (<= target-duration u300)) (err ERR_INVALID_WORKOUT_SESSION))
    (map-set workout-session-start-time member burn-block-height)
    (map-set workout-type-focus member exercise-type)
    (ok true)
  ))

(define-public (complete-workout-session (target-duration uint) (intensity-score uint))
  (let
    (
      (member tx-sender)
      (start-block (default-to u0 (map-get? workout-session-start-time member)))
      (blocks-exercising (- burn-block-height start-block))
      (last-workout-block (default-to u0 (map-get? member-last-workout member)))
      (fitness-level (default-to u0 (map-get? member-fitness-level member)))
      (capped-fitness (if (<= fitness-level MAX_FITNESS_LEVEL) fitness-level MAX_FITNESS_LEVEL))
      (performance-bonus (default-to u0 (map-get? performance-skill-mastery member)))
      (intensity-bonus-calc (/ (* intensity-score u15) u100))
      (duration-bonus (/ target-duration u10))
      (workout-reward (+ BASE_FITNESS_REWARD (* capped-fitness INTENSITY_BONUS) performance-bonus intensity-bonus-calc duration-bonus))
    )
    (asserts! (and (> start-block u0) (>= blocks-exercising (/ target-duration u30)) (<= intensity-score u100)) (err ERR_INVALID_WORKOUT_SESSION))
    
    (map-set member-workouts member (+ (default-to u0 (map-get? member-workouts member)) u1))
    (map-set member-fitness-tokens member (+ (default-to u0 (map-get? member-fitness-tokens member)) workout-reward))
    
    (if (< (- burn-block-height last-workout-block) BLOCKS_PER_FITNESS_CYCLE)
      (map-set member-fitness-level member (+ fitness-level u1))
      (map-set member-fitness-level member u1)
    )
    
    (if (>= intensity-score u85)
      (begin
        (map-set member-training-certifications member (+ (default-to u0 (map-get? member-training-certifications member)) u1))
        (map-set performance-skill-mastery member (+ performance-bonus u12))
      )
      true
    )
    
    (map-set member-last-workout member burn-block-height)
    (var-set total-workout-sessions (+ (var-get total-workout-sessions) u1))
    (var-set total-fitness-tokens-distributed (+ (var-get total-fitness-tokens-distributed) workout-reward))
    
    (asserts! (<= (var-get total-fitness-tokens-distributed) GYM_CAPACITY) (err ERR_GYM_CAPACITY_EXCEEDED))
    (ok workout-reward)
  ))

(define-public (claim-fitness-rewards)
  (let
    (
      (member tx-sender)
      (token-balance (default-to u0 (map-get? member-fitness-tokens member)))
    )
    (asserts! (> token-balance u0) (err ERR_NO_FITNESS_TOKENS))
    (map-set member-fitness-tokens member u0)
    (ok token-balance)
  ))

;; Equipment Investment Features
(define-public (invest-in-equipment (amount uint))
  (let
    (
      (member tx-sender)
    )
    (asserts! (> amount u0) (err ERR_INVALID_WORKOUT_SESSION))
    (asserts! (>= (var-get total-fitness-tokens-distributed) amount) (err ERR_GYM_CAPACITY_EXCEEDED))
    
    (map-set member-equipment-investment member amount)
    (map-set member-investment-start-block member burn-block-height)
    (var-set total-fitness-tokens-distributed (- (var-get total-fitness-tokens-distributed) amount))
    (ok amount)
  ))

(define-public (withdraw-equipment-investment)
  (let
    (
      (member tx-sender)
      (invested-amount (default-to u0 (map-get? member-equipment-investment member)))
      (investment-start-block (default-to u0 (map-get? member-investment-start-block member)))
      (blocks-invested (- burn-block-height investment-start-block))
      (penalty (if (< blocks-invested MIN_INVESTMENT_PERIOD) (/ (* invested-amount EARLY_WITHDRAWAL_PENALTY) u100) u0))
      (investment-bonus (if (>= blocks-invested MIN_INVESTMENT_PERIOD) (/ (* invested-amount EQUIPMENT_INVESTMENT_MULTIPLIER) u100) u0))
      (final-amount (+ (- invested-amount penalty) investment-bonus))
    )
    (asserts! (> invested-amount u0) (err ERR_NO_FITNESS_TOKENS))
    
    (map-set member-equipment-investment member u0)
    (map-set member-investment-start-block member u0)
    (var-set total-fitness-tokens-distributed (+ (var-get total-fitness-tokens-distributed) final-amount))
    (ok final-amount)
  ))

(define-public (host-training-program (program-title (string-utf8 128)) (session-count uint))
  (let
    (
      (member tx-sender)
      (fitness-level (default-to u0 (map-get? member-fitness-level member)))
      (certifications (default-to u0 (map-get? member-training-certifications member)))
      (program-bonus (+ (* session-count u60) (* certifications u25) (* fitness-level u20)))
    )
    (asserts! (and (> (len program-title) u0) (>= fitness-level u15) (> session-count u0)) (err ERR_INVALID_WORKOUT_SESSION))
    
    (map-set member-fitness-tokens member (+ (default-to u0 (map-get? member-fitness-tokens member)) program-bonus))
    (var-set total-fitness-tokens-distributed (+ (var-get total-fitness-tokens-distributed) program-bonus))
    
    (ok program-bonus)
  ))

(define-public (organize-fitness-bootcamp (participant-count uint) (bootcamp-hours uint))
  (let
    (
      (member tx-sender)
      (fitness-level (default-to u0 (map-get? member-fitness-level member)))
      (performance-mastery (default-to u0 (map-get? performance-skill-mastery member)))
      (bootcamp-bonus (+ (* participant-count u40) (* bootcamp-hours u15) (* performance-mastery u6)))
    )
    (asserts! (and (> participant-count u0) (> bootcamp-hours u0) (>= fitness-level u18)) (err ERR_INVALID_WORKOUT_SESSION))
    
    (map-set member-fitness-tokens member (+ (default-to u0 (map-get? member-fitness-tokens member)) bootcamp-bonus))
    (var-set total-fitness-tokens-distributed (+ (var-get total-fitness-tokens-distributed) bootcamp-bonus))
    
    (ok bootcamp-bonus)
  ))

(define-public (enter-fitness-competition (competition-level uint) (entry-fee uint))
  (let
    (
      (member tx-sender)
      (fitness-level (default-to u0 (map-get? member-fitness-level member)))
      (certifications (default-to u0 (map-get? member-training-certifications member)))
      (competition-bonus (+ (* competition-level u55) (* certifications u18)))
    )
    (asserts! (and (> competition-level u0) (>= fitness-level u10) (> entry-fee u0)) (err ERR_INVALID_WORKOUT_SESSION))
    (asserts! (>= (var-get total-fitness-tokens-distributed) entry-fee) (err ERR_GYM_CAPACITY_EXCEEDED))
    
    (map-set member-fitness-tokens member (+ (default-to u0 (map-get? member-fitness-tokens member)) competition-bonus))
    (var-set total-fitness-tokens-distributed (+ (- (var-get total-fitness-tokens-distributed) entry-fee) competition-bonus))
    
    (ok competition-bonus)
  ))

;; Read-Only Functions
(define-read-only (get-workout-count (user principal))
  (default-to u0 (map-get? member-workouts user)))

(define-read-only (get-fitness-token-balance (user principal))
  (default-to u0 (map-get? member-fitness-tokens user)))

(define-read-only (get-fitness-level (user principal))
  (default-to u0 (map-get? member-fitness-level user)))

(define-read-only (get-training-certifications (user principal))
  (default-to u0 (map-get? member-training-certifications user)))

(define-read-only (get-equipment-investment (user principal))
  (default-to u0 (map-get? member-equipment-investment user)))

(define-read-only (get-performance-mastery (user principal))
  (default-to u0 (map-get? performance-skill-mastery user)))

(define-read-only (get-gym-stats)
  {
    total-workout-sessions: (var-get total-workout-sessions),
    total-fitness-tokens-distributed: (var-get total-fitness-tokens-distributed),
    gym-capacity: GYM_CAPACITY
  })

(define-read-only (calculate-workout-reward (fitness-level uint) (intensity-score uint) (performance-bonus uint) (duration uint))
  (let
    (
      (capped-fitness (if (<= fitness-level MAX_FITNESS_LEVEL) fitness-level MAX_FITNESS_LEVEL))
      (intensity-bonus-calc (/ (* intensity-score u15) u100))
      (duration-bonus (/ duration u10))
    )
    (+ BASE_FITNESS_REWARD (* capped-fitness INTENSITY_BONUS) performance-bonus intensity-bonus-calc duration-bonus)
  ))

;; Private Functions
(define-private (is-gym-manager)
  (is-eq tx-sender (var-get gym-manager)))

(define-private (validate-workout-parameters (target-duration uint) (intensity-score uint))
  (and (> target-duration u0) (<= intensity-score u100)))