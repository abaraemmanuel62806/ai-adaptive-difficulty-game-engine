;; title: dynamic-difficulty-adjuster
;; version: 1.0.0
;; summary: Adjusts game difficulty parameters in real-time based on player performance
;; description: This contract modifies game parameters in real-time including enemy strength, puzzle complexity, 
;;             resource availability, and checkpoint frequency. It implements gradual adjustments to prevent 
;;             noticeable difficulty spikes, maintains game balance across different play styles, and
;;             provides analytics on difficulty curve effectiveness.

;; constants
;;
(define-constant ERR-NOT-AUTHORIZED (err u2001))
(define-constant ERR-GAME-NOT-FOUND (err u2002))
(define-constant ERR-LEVEL-NOT-FOUND (err u2003))
(define-constant ERR-INVALID-PARAMETER (err u2004))
(define-constant ERR-INVALID-VALUE-RANGE (err u2005))
(define-constant ERR-PLAYER-NOT-FOUND (err u2006))
(define-constant ERR-DUPLICATE-GAME (err u2007))
(define-constant ERR-INACTIVE-SESSION (err u2008))

;; Define difficulty levels (matching player-performance-analyzer)
(define-constant DIFFICULTY-VERY-EASY u1)
(define-constant DIFFICULTY-EASY u2)
(define-constant DIFFICULTY-MEDIUM u3)
(define-constant DIFFICULTY-HARD u4)
(define-constant DIFFICULTY-VERY-HARD u5)

;; Define game parameter types
(define-constant PARAM-ENEMY-STRENGTH u1)
(define-constant PARAM-PUZZLE-COMPLEXITY u2)
(define-constant PARAM-RESOURCE-AVAILABILITY u3)
(define-constant PARAM-CHECKPOINT-FREQUENCY u4)
(define-constant PARAM-TIME-LIMIT u5)
(define-constant PARAM-ENEMY-COUNT u6)
(define-constant PARAM-OBSTACLE-DENSITY u7)

;; Define adjustment types
(define-constant ADJUSTMENT-TYPE-LINEAR u1) ;; Gradual linear adjustment
(define-constant ADJUSTMENT-TYPE-STEP u2)   ;; Step-wise adjustment
(define-constant ADJUSTMENT-TYPE-CURVE u3)  ;; Curve-based adjustment

;; data vars
;;
(define-data-var admin principal tx-sender)
(define-data-var total-games uint u0)
(define-data-var adjustment-interval uint u100) ;; How frequently adjustments are applied
(define-data-var version uint u1)

;; data maps
;;

;; Game configuration map stores registered games and their settings
(define-map game-configurations
  { game-id: (string-utf8 50) }
  {
    creator: principal,
    creation-time: uint,
    base-difficulty: uint,
    adaptive-enabled: bool,
    adaptation-speed: uint, ;; 1-10, how quickly difficulty changes
    adjustment-type: uint,  ;; How difficulty changes are applied
    min-difficulty: uint,
    max-difficulty: uint
  }
)

;; Level configuration map stores level-specific settings
(define-map level-configurations
  { game-id: (string-utf8 50), level-id: (string-utf8 50) }
  {
    base-difficulty: uint,
    adaptive-enabled: bool,
    player-count: uint,
    completion-rate: uint,  ;; percentage of players completing the level
    avg-completion-time: uint,
    avg-death-count: uint,
    avg-attempt-count: uint
  }
)

;; Parameter configuration map stores base values for game parameters
(define-map parameter-configurations
  { game-id: (string-utf8 50), level-id: (string-utf8 50), param-type: uint }
  {
    base-value: uint,
    min-value: uint,
    max-value: uint,
    weight: uint,  ;; How much this parameter influences difficulty (1-10)
    adaptive: bool
  }
)

;; Player-specific difficulty adjustments
(define-map player-difficulty-adjustments
  { game-id: (string-utf8 50), level-id: (string-utf8 50), player-id: principal }
  {
    difficulty-multiplier: uint,  ;; Percentage multiplier (100 = no change)
    last-updated: uint,
    adjustment-counter: uint,  ;; Counts number of adjustments made
    current-difficulty: uint,
    optimal-difficulty: uint,  ;; Calculated optimal difficulty
    frustration-threshold: uint  ;; Threshold before difficulty is reduced
  }
)

;; Difficulty adjustment history
(define-map difficulty-adjustment-history
  { game-id: (string-utf8 50), level-id: (string-utf8 50), player-id: principal, adjustment-id: uint }
  {
    timestamp: uint,
    previous-difficulty: uint,
    new-difficulty: uint,
    reason: (string-utf8 100)  ;; Reason for adjustment
  }
)

;; Game parameter values - the actual values used during gameplay
(define-map game-parameter-values
  { game-id: (string-utf8 50), level-id: (string-utf8 50), player-id: principal, param-type: uint }
  {
    current-value: uint,
    default-value: uint,
    last-updated: uint
  }
)

;; Analytics for difficulty effectiveness
(define-map difficulty-effectiveness
  { game-id: (string-utf8 50), difficulty-level: uint }
  {
    player-count: uint,
    avg-engagement-score: uint,
    avg-completion-rate: uint,
    avg-session-time: uint,
    retention-score: uint
  }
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

;; Calculate running average
(define-private (calculate-running-average (current-avg uint) (current-count uint) (new-value uint))
  (if (is-eq current-count u0)
    new-value
    (/ (+ (* current-avg current-count) new-value) (+ current-count u1))
  )
)

;; Calculate appropriate difficulty based on performance score
(define-private (calculate-performance-difficulty (performance-score uint))
  (if (< performance-score u20)
    DIFFICULTY-VERY-EASY
    (if (< performance-score u40)
      DIFFICULTY-EASY
      (if (< performance-score u60)
        DIFFICULTY-MEDIUM
        (if (< performance-score u80)
          DIFFICULTY-HARD
          DIFFICULTY-VERY-HARD))))
)

;; Clamp difficulty to valid range
(define-private (clamp-difficulty (value uint) (min-value uint) (max-value uint))
  (my-max min-value (my-min max-value value))
)

;; Apply a linear adjustment to difficulty
(define-private (apply-linear-adjustment (current uint) (target uint) (speed uint))
  (let
    ((step-size (/ speed u10))) ;; speed/10 difficulty units per adjustment
    (if (> target current)
      ;; Moving up
      (my-min target (+ current step-size))
      ;; Moving down
      (my-max target (- current step-size))
    )
  )
)

;; Apply a step adjustment to difficulty
(define-private (apply-step-adjustment (current uint) (target uint) (speed uint))
  (let
    ((step-threshold (- u10 speed))) ;; Lower threshold = higher chance of adjustment
    
    ;; Determine if we should make a step based on block height
    (if (> (mod u1 u10) step-threshold)
      ;; Make a step
      (if (> target current)
        (my-min target (+ current u1)) ;; Step up
        (my-max target (- current u1)) ;; Step down
      )
      ;; No step
      current
    )
  )
)

;; Apply a curve adjustment to difficulty
(define-private (apply-curve-adjustment (current uint) (target uint) (speed uint))
  (let
    (
      ;; Calculate difference
      (difference (if (> target current) 
                    (- target current) 
                    (- current target)))
      
      ;; Speed factor - higher speed means more aggressive adjustment
      (speed-factor (/ speed u5)) ;; 0.2 to 2.0
      
      ;; Calculate step size based on difference and speed
      (step-size (my-max u1 (/ (* difference speed-factor) u5)))
    )
    
    ;; Apply adjustment
    (if (> target current)
      ;; Moving up
      (my-min target (+ current step-size))
      ;; Moving down
      (my-max target (- current step-size))
    )
  )
)

;; Apply difficulty adjustment based on adjustment type
(define-private (apply-difficulty-adjustment (current-difficulty uint) (target-difficulty uint) (adaptation-speed uint) (adjustment-type uint))
  (if (is-eq adjustment-type ADJUSTMENT-TYPE-LINEAR)
    (apply-linear-adjustment current-difficulty target-difficulty adaptation-speed)
    (if (is-eq adjustment-type ADJUSTMENT-TYPE-STEP)
      (apply-step-adjustment current-difficulty target-difficulty adaptation-speed)
      (if (is-eq adjustment-type ADJUSTMENT-TYPE-CURVE)
        (apply-curve-adjustment current-difficulty target-difficulty adaptation-speed)
        current-difficulty))) ;; Default to no change
)

;; public functions
;;

;; Register a new game with the difficulty adjuster system
(define-public (register-game 
               (game-id (string-utf8 50)) 
               (base-difficulty uint) 
               (adaptive-enabled bool) 
               (adaptation-speed uint)
               (adjustment-type uint)
               (min-difficulty uint)
               (max-difficulty uint))
  (let
    (
      (caller tx-sender)
      (current-time u1)
    )
    ;; Verify parameters are valid
    (asserts! (and (>= base-difficulty DIFFICULTY-VERY-EASY) (<= base-difficulty DIFFICULTY-VERY-HARD)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= adaptation-speed u1) (<= adaptation-speed u10)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= adjustment-type ADJUSTMENT-TYPE-LINEAR) (<= adjustment-type ADJUSTMENT-TYPE-CURVE)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= min-difficulty DIFFICULTY-VERY-EASY) (<= min-difficulty DIFFICULTY-VERY-HARD)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= max-difficulty min-difficulty) (<= max-difficulty DIFFICULTY-VERY-HARD)) ERR-INVALID-VALUE-RANGE)
    (asserts! (is-none (map-get? game-configurations { game-id: game-id })) ERR-DUPLICATE-GAME)
    
    ;; Create game configuration
    (map-set game-configurations
      { game-id: game-id }
      {
        creator: caller,
        creation-time: current-time,
        base-difficulty: base-difficulty,
        adaptive-enabled: adaptive-enabled,
        adaptation-speed: adaptation-speed,
        adjustment-type: adjustment-type,
        min-difficulty: min-difficulty,
        max-difficulty: max-difficulty
      }
    )
    
    ;; Increment total games counter
    (var-set total-games (+ (var-get total-games) u1))
    
    (ok true)
  )
)

;; Register a level in a game
(define-public (register-level 
               (game-id (string-utf8 50)) 
               (level-id (string-utf8 50)) 
               (base-difficulty uint) 
               (adaptive-enabled bool))
  (let
    (
      (caller tx-sender)
      (game-config (default-to 
                    { creator: caller, creation-time: u0, base-difficulty: u1, adaptive-enabled: false, adaptation-speed: u1, adjustment-type: u1, min-difficulty: u1, max-difficulty: u5 } 
                    (map-get? game-configurations { game-id: game-id })))
    )
    ;; Verify game exists and caller is the creator
    (asserts! (is-some (map-get? game-configurations { game-id: game-id })) ERR-GAME-NOT-FOUND)
    (asserts! (is-eq caller (get creator game-config)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= base-difficulty DIFFICULTY-VERY-EASY) (<= base-difficulty DIFFICULTY-VERY-HARD)) ERR-INVALID-VALUE-RANGE)
    
    ;; Create level configuration
    (map-set level-configurations
      { game-id: game-id, level-id: level-id }
      {
        base-difficulty: base-difficulty,
        adaptive-enabled: adaptive-enabled,
        player-count: u0,
        completion-rate: u0,
        avg-completion-time: u0,
        avg-death-count: u0,
        avg-attempt-count: u0
      }
    )
    
    (ok true)
  )
)

;; Configure a game parameter
(define-public (configure-parameter 
               (game-id (string-utf8 50)) 
               (level-id (string-utf8 50)) 
               (param-type uint) 
               (base-value uint) 
               (min-value uint) 
               (max-value uint) 
               (weight uint)
               (adaptive bool))
  (let
    (
      (caller tx-sender)
      (game-config (default-to 
                   { creator: caller, creation-time: u0, base-difficulty: u1, adaptive-enabled: false, adaptation-speed: u1, adjustment-type: u1, min-difficulty: u1, max-difficulty: u5 } 
                   (map-get? game-configurations { game-id: game-id })))
    )
    ;; Verify game exists and caller is the creator
    (asserts! (is-some (map-get? game-configurations { game-id: game-id })) ERR-GAME-NOT-FOUND)
    (asserts! (is-some (map-get? level-configurations { game-id: game-id, level-id: level-id })) ERR-LEVEL-NOT-FOUND)
    (asserts! (is-eq caller (get creator game-config)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= param-type PARAM-ENEMY-STRENGTH) (<= param-type PARAM-OBSTACLE-DENSITY)) ERR-INVALID-PARAMETER)
    (asserts! (>= max-value min-value) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= base-value min-value) (<= base-value max-value)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (>= weight u1) (<= weight u10)) ERR-INVALID-VALUE-RANGE)
    
    ;; Set parameter configuration
    (map-set parameter-configurations
      { game-id: game-id, level-id: level-id, param-type: param-type }
      {
        base-value: base-value,
        min-value: min-value,
        max-value: max-value,
        weight: weight,
        adaptive: adaptive
      }
    )
    
    (ok true)
  )
)

;; Initialize difficulty adjustment for a player
(define-public (initialize-player-difficulty 
               (game-id (string-utf8 50)) 
               (level-id (string-utf8 50)) 
               (player-id principal) 
               (initial-difficulty uint)
               (frustration-threshold uint))
  (let
    (
      (caller tx-sender)
      (current-time u1)
      (game-config (default-to 
                   { creator: caller, creation-time: u0, base-difficulty: u1, adaptive-enabled: false, adaptation-speed: u1, adjustment-type: u1, min-difficulty: u1, max-difficulty: u5 } 
                   (map-get? game-configurations { game-id: game-id })))
    )
    ;; Verify game and level exist
    (asserts! (is-some (map-get? game-configurations { game-id: game-id })) ERR-GAME-NOT-FOUND)
    (asserts! (is-some (map-get? level-configurations { game-id: game-id, level-id: level-id })) ERR-LEVEL-NOT-FOUND)
    
    ;; Verify difficulty is within range
    (asserts! (and (>= initial-difficulty (get min-difficulty game-config)) 
                  (<= initial-difficulty (get max-difficulty game-config))) 
              ERR-INVALID-VALUE-RANGE)
    
    ;; Only game creator or the player can initialize
    (asserts! (or (is-eq caller (get creator game-config)) (is-eq caller player-id)) ERR-NOT-AUTHORIZED)
    
    ;; Initialize player difficulty adjustment
    (map-set player-difficulty-adjustments
      { game-id: game-id, level-id: level-id, player-id: player-id }
      {
        difficulty-multiplier: u100, ;; 100% = no adjustment initially
        last-updated: current-time,
        adjustment-counter: u0,
        current-difficulty: initial-difficulty,
        optimal-difficulty: initial-difficulty,
        frustration-threshold: frustration-threshold
      }
    )
    
    (ok true)
  )
)

;; Calculate and apply adaptive difficulty adjustment based on player performance
(define-public (adjust-difficulty 
               (game-id (string-utf8 50)) 
               (level-id (string-utf8 50)) 
               (player-id principal) 
               (performance-score uint) 
               (frustration-index uint)
               (engagement-level uint)
               (session-time uint))
  (let
    (
      (caller tx-sender)
      (current-time u1)
      (game-config (default-to 
                   { creator: caller, creation-time: u0, base-difficulty: u1, adaptive-enabled: false, adaptation-speed: u1, adjustment-type: u1, min-difficulty: u1, max-difficulty: u5 } 
                   (map-get? game-configurations { game-id: game-id })))
      (level-config (default-to 
                   { base-difficulty: u3, adaptive-enabled: false, player-count: u0, completion-rate: u0, avg-completion-time: u0, avg-death-count: u0, avg-attempt-count: u0 } 
                   (map-get? level-configurations { game-id: game-id, level-id: level-id })))
      (player-adjustment (default-to 
                         { difficulty-multiplier: u100, last-updated: u0, adjustment-counter: u0, current-difficulty: u3, optimal-difficulty: u3, frustration-threshold: u70 } 
                         (map-get? player-difficulty-adjustments { game-id: game-id, level-id: level-id, player-id: player-id })))
    )
    ;; Verify game, level, and player adjustment exist
    (asserts! (is-some (map-get? game-configurations { game-id: game-id })) ERR-GAME-NOT-FOUND)
    (asserts! (is-some (map-get? level-configurations { game-id: game-id, level-id: level-id })) ERR-LEVEL-NOT-FOUND)
    (asserts! (is-some (map-get? player-difficulty-adjustments { game-id: game-id, level-id: level-id, player-id: player-id })) ERR-PLAYER-NOT-FOUND)
    
    ;; Only the game creator or the player can adjust difficulty
    (asserts! (or (is-eq caller (get creator game-config)) (is-eq caller player-id)) ERR-NOT-AUTHORIZED)
    
    ;; Check if adaptive difficulty is enabled for this game and level
    (if (and (get adaptive-enabled game-config) (get adaptive-enabled level-config))
      ;; Calculate new difficulty based on performance and frustration
      (let
        (
          (current-difficulty (get current-difficulty player-adjustment))
          (adaptation-speed (get adaptation-speed game-config))
          (adjustment-type (get adjustment-type game-config))
          (min-difficulty (get min-difficulty game-config))
          (max-difficulty (get max-difficulty game-config))
          (adjustment-counter (+ (get adjustment-counter player-adjustment) u1))
          (frustration-threshold (get frustration-threshold player-adjustment))
          
          ;; Calculate target difficulty - higher performance means higher difficulty
          (difficulty-from-performance (calculate-performance-difficulty performance-score))
          
          ;; If frustration is above threshold, reduce difficulty
          (frustration-modifier (if (> frustration-index frustration-threshold) 
                               (- u0 (/ (- frustration-index frustration-threshold) u10))
                               u0))
          
          ;; Calculate new difficulty with all factors
          (target-difficulty (clamp-difficulty (+ difficulty-from-performance frustration-modifier) min-difficulty max-difficulty))
          
          ;; Apply adjustment based on selected adjustment type
          (new-difficulty (apply-difficulty-adjustment 
                          current-difficulty 
                          target-difficulty 
                          adaptation-speed 
                          adjustment-type))
          
          ;; Reason for the adjustment
          (reason (if (> frustration-index frustration-threshold)
                  u"Performance and frustration-based adjustment"
                  u"Performance-based adjustment"))
        )
        
        ;; Store the difficulty adjustment history
        (map-set difficulty-adjustment-history
          { game-id: game-id, level-id: level-id, player-id: player-id, adjustment-id: adjustment-counter }
          {
            timestamp: current-time,
            previous-difficulty: current-difficulty,
            new-difficulty: new-difficulty,
            reason: reason
          }
        )
        
        ;; Update player difficulty adjustment
        (map-set player-difficulty-adjustments
          { game-id: game-id, level-id: level-id, player-id: player-id }
          (merge player-adjustment
            {
              last-updated: current-time,
              adjustment-counter: adjustment-counter,
              current-difficulty: new-difficulty,
              optimal-difficulty: target-difficulty
            }
          )
        )
        
        (ok new-difficulty)
      )
      ;; If adaptive difficulty is disabled, just return the current difficulty
      (ok (get current-difficulty player-adjustment))
    )
  )
)

;; Get current parameter value for player
(define-public (get-parameter-value (game-id (string-utf8 50)) (level-id (string-utf8 50)) (player-id principal) (param-type uint))
  (let
    (
      (parameter-value (default-to { current-value: u0, default-value: u0, last-updated: u0 } 
                      (map-get? game-parameter-values { game-id: game-id, level-id: level-id, player-id: player-id, param-type: param-type })))
    )
    ;; Verify parameter type is valid
    (asserts! (and (>= param-type PARAM-ENEMY-STRENGTH) (<= param-type PARAM-OBSTACLE-DENSITY)) ERR-INVALID-PARAMETER)
    
    (ok (get current-value parameter-value))
  )
)

;; read only functions
;;

;; Get game configuration
(define-read-only (get-game-config (game-id (string-utf8 50)))
  (default-to
    { creator: tx-sender, creation-time: u0, base-difficulty: u0, adaptive-enabled: false, adaptation-speed: u0, adjustment-type: u0, min-difficulty: u0, max-difficulty: u0 }
    (map-get? game-configurations { game-id: game-id })
  )
)

;; Get level configuration
(define-read-only (get-level-config (game-id (string-utf8 50)) (level-id (string-utf8 50)))
  (default-to
    { base-difficulty: u0, adaptive-enabled: false, player-count: u0, completion-rate: u0, avg-completion-time: u0, avg-death-count: u0, avg-attempt-count: u0 }
    (map-get? level-configurations { game-id: game-id, level-id: level-id })
  )
)

;; Get parameter configuration
(define-read-only (get-param-config (game-id (string-utf8 50)) (level-id (string-utf8 50)) (param-type uint))
  (default-to
    { base-value: u0, min-value: u0, max-value: u0, weight: u0, adaptive: false }
    (map-get? parameter-configurations { game-id: game-id, level-id: level-id, param-type: param-type })
  )
)

;; Get player's current difficulty adjustment
(define-read-only (get-player-difficulty (game-id (string-utf8 50)) (level-id (string-utf8 50)) (player-id principal))
  (default-to
    { difficulty-multiplier: u100, last-updated: u0, adjustment-counter: u0, current-difficulty: u3, optimal-difficulty: u3, frustration-threshold: u70 }
    (map-get? player-difficulty-adjustments { game-id: game-id, level-id: level-id, player-id: player-id })
  )
)

;; Get difficulty adjustment history
(define-read-only (get-adjustment-history (game-id (string-utf8 50)) (level-id (string-utf8 50)) (player-id principal) (adjustment-id uint))
  (default-to
    { timestamp: u0, previous-difficulty: u0, new-difficulty: u0, reason: u"" }
    (map-get? difficulty-adjustment-history { game-id: game-id, level-id: level-id, player-id: player-id, adjustment-id: adjustment-id })
  )
)

;; Get game parameter value
(define-read-only (get-parameter (game-id (string-utf8 50)) (level-id (string-utf8 50)) (player-id principal) (param-type uint))
  (default-to
    { current-value: u0, default-value: u0, last-updated: u0 }
    (map-get? game-parameter-values { game-id: game-id, level-id: level-id, player-id: player-id, param-type: param-type })
  )
)

;; Get total number of registered games
(define-read-only (get-total-games)
  (var-get total-games)
)

;; Get the current adjustment interval
(define-read-only (get-adjustment-interval)
  (var-get adjustment-interval)
)