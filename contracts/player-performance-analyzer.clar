
;; title: player-performance-analyzer
;; version: 1.0.0
;; summary: Tracks and analyzes player performance metrics for gameplay optimization
;; description: This contract tracks comprehensive gameplay metrics including success rates, completion times,
;;             death frequencies, and strategy choices. It detects patterns indicating player frustration 
;;             or boredom through behavioral analysis, builds individual player skill profiles that evolve
;;             over time, and identifies optimal challenge levels for sustained engagement.

;; constants
;;
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-PLAYER-NOT-FOUND (err u1002))
(define-constant ERR-INVALID-METRIC (err u1003))
(define-constant ERR-INVALID-VALUE-RANGE (err u1004))

;; Define difficulty levels
(define-constant DIFFICULTY-VERY-EASY u1)
(define-constant DIFFICULTY-EASY u2)
(define-constant DIFFICULTY-MEDIUM u3)
(define-constant DIFFICULTY-HARD u4)
(define-constant DIFFICULTY-VERY-HARD u5)

;; Define frustration levels
(define-constant FRUSTRATION-NONE u1)
(define-constant FRUSTRATION-LOW u2)
(define-constant FRUSTRATION-MEDIUM u3)
(define-constant FRUSTRATION-HIGH u4)
(define-constant FRUSTRATION-EXTREME u5)

;; Define engagement levels
(define-constant ENGAGEMENT-DISINTERESTED u1)
(define-constant ENGAGEMENT-PASSIVE u2)
(define-constant ENGAGEMENT-ATTENTIVE u3)
(define-constant ENGAGEMENT-ENGAGED u4)
(define-constant ENGAGEMENT-FLOW-STATE u5)

;; Define metrics types
(define-constant METRIC-SUCCESS-RATE u1)
(define-constant METRIC-COMPLETION-TIME u2)
(define-constant METRIC-DEATH-FREQUENCY u3)
(define-constant METRIC-ATTEMPT-COUNT u4)
(define-constant METRIC-RESOURCE-USAGE u5)

;; data vars
;;
(define-data-var admin principal tx-sender)
(define-data-var total-players uint u0)
(define-data-var metrics-version uint u1)

;; data maps
;;

;; Player profile map stores basic player information
(define-map player-profiles
  { player-id: principal }
  {
    registration-time: uint,
    total-play-time: uint,
    last-active: uint,
    skill-level: uint,
    frustration-index: uint,
    engagement-level: uint,
    recommended-difficulty: uint
  }
)

;; Player session map tracks current gameplay session
(define-map player-sessions
  { player-id: principal }
  {
    session-start: uint,
    current-level: (string-utf8 50),
    current-difficulty: uint,
    active: bool
  }
)

;; Performance metrics map stores detailed performance data
(define-map performance-metrics
  { player-id: principal, metric-type: uint }
  {
    value: uint,
    samples: uint,
    last-updated: uint,
    average: uint,
    trend: int
  }
)

;; Level metrics map stores per-level performance
(define-map level-metrics
  { player-id: principal, level-id: (string-utf8 50) }
  {
    attempts: uint,
    completions: uint,
    fastest-time: uint,
    deaths: uint,
    resources-used: uint,
    optimal-difficulty: uint
  }
)

;; Frustration indicators map tracks signs of player frustration
(define-map frustration-indicators
  { player-id: principal }
  {
    rapid-restarts: uint,
    rage-quits: uint,
    erratic-inputs: uint,
    last-analyzed: uint,
    frustration-score: uint
  }
)

;; public functions
;;

;; Register a new player in the system
(define-public (register-player)
  (let
    (
      (player-id tx-sender)
      (current-time u1)
    )
    (asserts! (is-none (map-get? player-profiles { player-id: player-id })) (err u1005))
    
    ;; Create player profile with default values
    (map-set player-profiles
      { player-id: player-id }
      {
        registration-time: current-time,
        total-play-time: u0,
        last-active: current-time,
        skill-level: u1,
        frustration-index: FRUSTRATION-NONE,
        engagement-level: ENGAGEMENT-PASSIVE,
        recommended-difficulty: DIFFICULTY-MEDIUM
      }
    )
    
    ;; Initialize performance metrics
    (map-set performance-metrics
      { player-id: player-id, metric-type: METRIC-SUCCESS-RATE }
      { value: u0, samples: u0, last-updated: current-time, average: u0, trend: 0 }
    )
    (map-set performance-metrics
      { player-id: player-id, metric-type: METRIC-COMPLETION-TIME }
      { value: u0, samples: u0, last-updated: current-time, average: u0, trend: 0 }
    )
    (map-set performance-metrics
      { player-id: player-id, metric-type: METRIC-DEATH-FREQUENCY }
      { value: u0, samples: u0, last-updated: current-time, average: u0, trend: 0 }
    )
    (map-set performance-metrics
      { player-id: player-id, metric-type: METRIC-ATTEMPT-COUNT }
      { value: u0, samples: u0, last-updated: current-time, average: u0, trend: 0 }
    )
    (map-set performance-metrics
      { player-id: player-id, metric-type: METRIC-RESOURCE-USAGE }
      { value: u0, samples: u0, last-updated: current-time, average: u0, trend: 0 }
    )
    
    ;; Initialize frustration indicators
    (map-set frustration-indicators
      { player-id: player-id }
      {
        rapid-restarts: u0,
        rage-quits: u0,
        erratic-inputs: u0,
        last-analyzed: current-time,
        frustration-score: u0
      }
    )
    
    ;; Increment total players count
    (var-set total-players (+ (var-get total-players) u1))
    
    (ok true)
  )
)

;; Start a new gameplay session
(define-public (start-session (level-id (string-utf8 50)) (difficulty uint))
  (let
    (
      (player-id tx-sender)
      (current-time u1)
    )
    ;; Verify player exists
    (asserts! (is-some (map-get? player-profiles { player-id: player-id })) ERR-PLAYER-NOT-FOUND)
    ;; Verify difficulty is valid
    (asserts! (and (>= difficulty DIFFICULTY-VERY-EASY) (<= difficulty DIFFICULTY-VERY-HARD)) ERR-INVALID-VALUE-RANGE)
    
    ;; Create or update session
    (map-set player-sessions
      { player-id: player-id }
      {
        session-start: current-time,
        current-level: level-id,
        current-difficulty: difficulty,
        active: true
      }
    )
    
    ;; Update player's last active time
    (map-set player-profiles
      { player-id: player-id }
      (merge 
        (default-to 
          {
            registration-time: current-time,
            total-play-time: u0,
            last-active: current-time,
            skill-level: u1,
            frustration-index: FRUSTRATION-NONE,
            engagement-level: ENGAGEMENT-PASSIVE,
            recommended-difficulty: DIFFICULTY-MEDIUM
          } 
          (map-get? player-profiles { player-id: player-id })
        )
        { last-active: current-time }
      )
    )
    
    ;; Initialize level metrics if not exists
    (if (is-none (map-get? level-metrics { player-id: player-id, level-id: level-id }))
      (map-set level-metrics
        { player-id: player-id, level-id: level-id }
        {
          attempts: u1,
          completions: u0,
          fastest-time: u0,
          deaths: u0,
          resources-used: u0,
          optimal-difficulty: difficulty
        }
      )
      ;; Increment attempts counter if level metrics exists
      (let
        (
          (level-data (default-to
            { attempts: u0, completions: u0, fastest-time: u0, deaths: u0, resources-used: u0, optimal-difficulty: difficulty }
            (map-get? level-metrics { player-id: player-id, level-id: level-id })
          ))
        )
        (map-set level-metrics
          { player-id: player-id, level-id: level-id }
          (merge level-data { attempts: (+ (get attempts level-data) u1) })
        )
      )
    )
    
    (ok true)
  )
)

;; End the current gameplay session
(define-public (end-session (completed bool) (completion-time uint) (deaths uint) (resources-used uint))
  (let
    (
      (player-id tx-sender)
      (current-time u1)
      (session (unwrap-panic (map-get? player-sessions { player-id: player-id })))
      (profile (default-to
        { registration-time: u0, total-play-time: u0, last-active: u0, skill-level: u1, frustration-index: u1, engagement-level: u1, recommended-difficulty: u1 }
        (map-get? player-profiles { player-id: player-id })
      ))
    )
    ;; Verify player exists and has an active session
    (asserts! (is-some (map-get? player-profiles { player-id: player-id })) ERR-PLAYER-NOT-FOUND)
    (asserts! (get active session) (err u1006))
    
    ;; Update session to inactive
    (map-set player-sessions
      { player-id: player-id }
      (merge session { active: false })
    )
    
    ;; Calculate session duration
    (let
      (
        (session-duration (- current-time (get session-start session)))
        (new-total-playtime (+ (get total-play-time profile) session-duration))
        (level-id (get current-level session))
        (level-data (default-to
          { attempts: u1, completions: u0, fastest-time: u0, deaths: u0, resources-used: u0, optimal-difficulty: u1 }
          (map-get? level-metrics { player-id: player-id, level-id: level-id })
        ))
        (success-rate (performance-metric-value player-id METRIC-SUCCESS-RATE))
      )
      
      ;; Update player profile
      (map-set player-profiles
        { player-id: player-id }
        (merge profile
          {
            total-play-time: new-total-playtime,
            last-active: current-time
          }
        )
      )
      
      ;; Update level metrics
      (if completed
        (map-set level-metrics
          { player-id: player-id, level-id: level-id }
          (merge level-data
            {
              completions: (+ (get completions level-data) u1),
              deaths: (+ (get deaths level-data) deaths),
              resources-used: (+ (get resources-used level-data) resources-used),
              fastest-time: (if (or (is-eq (get fastest-time level-data) u0) (< completion-time (get fastest-time level-data)))
                           completion-time
                           (get fastest-time level-data))
            }
          )
        )
        ;; If not completed, just update deaths and resources
        (map-set level-metrics
          { player-id: player-id, level-id: level-id }
          (merge level-data
            {
              deaths: (+ (get deaths level-data) deaths),
              resources-used: (+ (get resources-used level-data) resources-used)
            }
          )
        )
      )
      
      ;; Update performance metrics
      (if completed
        ;; If completed, update success rate and completion time
        (begin
          (update-performance-metric player-id METRIC-SUCCESS-RATE u100)
          (update-performance-metric player-id METRIC-COMPLETION-TIME completion-time)
          (update-performance-metric player-id METRIC-DEATH-FREQUENCY deaths)
          (update-performance-metric player-id METRIC-RESOURCE-USAGE resources-used)
        )
        ;; If not completed, update with 0 success and death frequency
        (begin
          (update-performance-metric player-id METRIC-SUCCESS-RATE u0)
          (update-performance-metric player-id METRIC-DEATH-FREQUENCY deaths)
          (update-performance-metric player-id METRIC-RESOURCE-USAGE resources-used)
        )
      )
      
      ;; Analyze player's performance and update skill level
      (analyze-player-performance player-id)
    )
    
    (ok true)
  )
)

;; Record a frustration indicator event
(define-public (record-frustration-indicator (indicator-type uint) (value uint))
  (let
    (
      (player-id tx-sender)
      (current-time u1)
      (indicators (default-to
        { rapid-restarts: u0, rage-quits: u0, erratic-inputs: u0, last-analyzed: u0, frustration-score: u0 }
        (map-get? frustration-indicators { player-id: player-id })
      ))
    )
    ;; Verify player exists
    (asserts! (is-some (map-get? player-profiles { player-id: player-id })) ERR-PLAYER-NOT-FOUND)
    
    ;; Update the appropriate indicator
    (map-set frustration-indicators
      { player-id: player-id }
      (merge indicators
        ;; Use a more direct approach
        (if (is-eq indicator-type u1)
          { rapid-restarts: (+ (get rapid-restarts indicators) value), rage-quits: (get rage-quits indicators), erratic-inputs: (get erratic-inputs indicators), last-analyzed: (get last-analyzed indicators), frustration-score: (get frustration-score indicators) }
          (if (is-eq indicator-type u2)
            { rage-quits: (+ (get rage-quits indicators) value), rapid-restarts: (get rapid-restarts indicators), erratic-inputs: (get erratic-inputs indicators), last-analyzed: (get last-analyzed indicators), frustration-score: (get frustration-score indicators) }
            { erratic-inputs: (+ (get erratic-inputs indicators) value), rapid-restarts: (get rapid-restarts indicators), rage-quits: (get rage-quits indicators), last-analyzed: current-time, frustration-score: (get frustration-score indicators) }
          )
        )
      )
    )
    
    ;; Update frustration score
    (analyze-frustration player-id)
    
    (ok true)
  )
)

;; read only functions
;;

;; Get player profile information
(define-read-only (get-player-profile (player-id principal))
  (default-to
    { registration-time: u0, total-play-time: u0, last-active: u0, skill-level: u0, frustration-index: u0, engagement-level: u0, recommended-difficulty: u0 }
    (map-get? player-profiles { player-id: player-id })
  )
)

;; Get player session information
(define-read-only (get-player-session (player-id principal))
  (default-to
    { session-start: u0, current-level: u"", current-difficulty: u0, active: false }
    (map-get? player-sessions { player-id: player-id })
  )
)

;; Get player's performance for a specific metric
(define-read-only (get-performance-metric (player-id principal) (metric-type uint))
  (default-to
    { value: u0, samples: u0, last-updated: u0, average: u0, trend: 0 }
    (map-get? performance-metrics { player-id: player-id, metric-type: metric-type })
  )
)

;; Get player's level metrics
(define-read-only (get-level-metrics (player-id principal) (level-id (string-utf8 50)))
  (default-to
    { attempts: u0, completions: u0, fastest-time: u0, deaths: u0, resources-used: u0, optimal-difficulty: u0 }
    (map-get? level-metrics { player-id: player-id, level-id: level-id })
  )
)

;; Get player's frustration indicators
(define-read-only (get-frustration-indicators (player-id principal))
  (default-to
    { rapid-restarts: u0, rage-quits: u0, erratic-inputs: u0, last-analyzed: u0, frustration-score: u0 }
    (map-get? frustration-indicators { player-id: player-id })
  )
)

;; Get the current value of a performance metric
(define-read-only (performance-metric-value (player-id principal) (metric-type uint))
  (get value (get-performance-metric player-id metric-type))
)

;; Get the recommended difficulty level for a player
(define-read-only (get-recommended-difficulty (player-id principal))
  (get recommended-difficulty (get-player-profile player-id))
)

;; Get the player's frustration index
(define-read-only (get-frustration-index (player-id principal))
  (get frustration-index (get-player-profile player-id))
)

;; Get the player's engagement level
(define-read-only (get-engagement-level (player-id principal))
  (get engagement-level (get-player-profile player-id))
)

;; Get the total number of registered players
(define-read-only (get-total-players)
  (var-get total-players)
)

;; private functions
;;

;; Custom max function
(define-private (my-max (a uint) (b uint))
  (if (> a b) a b)
)

;; Custom min function
(define-private (my-min (a uint) (b uint))
  (if (< a b) a b)
)

;; Update a performance metric
(define-private (update-performance-metric (player-id principal) (metric-type uint) (new-value uint))
  (let
    (
      (current-time u1)
      (current-metric (get-performance-metric player-id metric-type))
      (current-samples (get samples current-metric))
      (current-average (get average current-metric))
      (current-value (get value current-metric))
      (new-samples (+ current-samples u1))
      (new-average (/ (+ (* current-average current-samples) new-value) new-samples))
      (new-trend (- (to-int new-value) (to-int current-value)))
    )
    (map-set performance-metrics
      { player-id: player-id, metric-type: metric-type }
      {
        value: new-value,
        samples: new-samples,
        last-updated: current-time,
        average: new-average,
        trend: new-trend
      }
    )
  )
)

;; Analyze player's performance and update skill level
(define-private (analyze-player-performance (player-id principal))
  (let
    (
      (success-rate (performance-metric-value player-id METRIC-SUCCESS-RATE))
      (completion-time (performance-metric-value player-id METRIC-COMPLETION-TIME))
      (death-frequency (performance-metric-value player-id METRIC-DEATH-FREQUENCY))
      (current-profile (get-player-profile player-id))
      
      ;; Calculate a skill score from the metrics
      ;; Higher success rate = higher skill
      ;; Lower completion time = higher skill
      ;; Lower death frequency = higher skill
      (skill-score (/ (+ success-rate (if (> completion-time u0) (/ u10000 completion-time) u0) (if (> death-frequency u0) (/ u100 death-frequency) u100)) u3))
      
      ;; Calculate new skill level on a scale of 1-10
      (new-skill-level (my-max u1 (my-min u10 (/ skill-score u10))))
      
      ;; Calculate recommended difficulty based on skill level
      (new-difficulty (if (< new-skill-level u3)
                      DIFFICULTY-VERY-EASY
                      (if (< new-skill-level u5)
                        DIFFICULTY-EASY
                        (if (< new-skill-level u7)
                          DIFFICULTY-MEDIUM
                          (if (< new-skill-level u9)
                            DIFFICULTY-HARD
                            DIFFICULTY-VERY-HARD)))))
    )
    
    ;; Update player profile with new skill level and recommended difficulty
    (map-set player-profiles
      { player-id: player-id }
      (merge current-profile
        {
          skill-level: new-skill-level,
          recommended-difficulty: new-difficulty
        }
      )
    )
  )
)

;; Analyze player's frustration level
(define-private (analyze-frustration (player-id principal))
  (let
    (
      (indicators (get-frustration-indicators player-id))
      (current-profile (get-player-profile player-id))
      
      ;; Calculate a frustration score
      ;; Weight rage quits more heavily than other indicators
      (frustration-score (+ (* (get rapid-restarts indicators) u1)
                            (* (get rage-quits indicators) u3)
                            (* (get erratic-inputs indicators) u2)))
      
      ;; Map frustration score to a level
      (new-frustration-level (if (< frustration-score u5)
                             FRUSTRATION-NONE
                             (if (< frustration-score u10)
                               FRUSTRATION-LOW
                               (if (< frustration-score u20)
                                 FRUSTRATION-MEDIUM
                                 (if (< frustration-score u40)
                                   FRUSTRATION-HIGH
                                   FRUSTRATION-EXTREME)))))
      
      ;; Calculate engagement level based on frustration and skill
      (skill-level (get skill-level current-profile))
      (new-engagement-level (if (>= new-frustration-level FRUSTRATION-HIGH)
                           ENGAGEMENT-DISINTERESTED
                           (if (and (>= skill-level u7) (<= new-frustration-level FRUSTRATION-LOW))
                             ENGAGEMENT-FLOW-STATE
                             (if (and (>= skill-level u5) (<= new-frustration-level FRUSTRATION-MEDIUM))
                               ENGAGEMENT-ENGAGED
                               (if (and (>= skill-level u3) (<= new-frustration-level FRUSTRATION-MEDIUM))
                                 ENGAGEMENT-ATTENTIVE
                                 ENGAGEMENT-PASSIVE)))))
    )
    
    ;; Update frustration indicators with new score
    (map-set frustration-indicators
      { player-id: player-id }
      (merge indicators
        { frustration-score: frustration-score }
      )
    )
    
    ;; Update player profile with new frustration and engagement levels
    (map-set player-profiles
      { player-id: player-id }
      (merge current-profile
        {
          frustration-index: new-frustration-level,
          engagement-level: new-engagement-level
        }
      )
    )
  )
)

