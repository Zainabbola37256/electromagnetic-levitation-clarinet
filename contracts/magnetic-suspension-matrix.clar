;; Magnetic Suspension Matrix Contract
;; Network of precisely calibrated electromagnets that maintain key positioning 
;; and movement without physical contact or mechanical wear.

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-magnet-id (err u102))
(define-constant err-invalid-field-strength (err u103))
(define-constant err-system-not-initialized (err u104))
(define-constant err-safety-violation (err u105))
(define-constant err-power-exceeded (err u106))
(define-constant err-calibration-failed (err u107))

;; System constants
(define-constant max-field-strength u2500) ;; 2.5 Tesla in milliTesla
(define-constant min-field-strength u100)  ;; 0.1 Tesla in milliTesla
(define-constant max-power-consumption u50000) ;; 50W in milliwatts
(define-constant max-magnets u24) ;; Maximum 24 electromagnets
(define-constant precision-threshold u1) ;; 0.001mm in micrometers
(define-constant safety-shutdown-threshold u2000) ;; Emergency shutdown at 2.0 Tesla

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var system-initialized bool false)
(define-data-var total-power-consumption uint u0)
(define-data-var emergency-shutdown bool false)
(define-data-var calibration-timestamp uint u0)
(define-data-var performance-efficiency uint u100) ;; Percentage efficiency

;; Electromagnet configuration map
(define-map electromagnets
  { magnet-id: uint }
  {
    field-strength: uint,     ;; Current field strength in milliTesla
    target-strength: uint,    ;; Target field strength for optimization
    position-x: uint,         ;; X coordinate in micrometers
    position-y: uint,         ;; Y coordinate in micrometers
    position-z: uint,         ;; Z coordinate in micrometers
    power-draw: uint,         ;; Power consumption in milliwatts
    temperature: uint,        ;; Operating temperature in celsius * 10
    status: (string-ascii 16), ;; active, inactive, maintenance, error
    calibrated: bool,         ;; Whether magnet is calibrated
    last-adjustment: uint     ;; Block height of last adjustment
  }
)

;; Performance metrics map
(define-map performance-metrics
  { metric-id: uint }
  {
    response-time: uint,      ;; Response time in microseconds
    positioning-accuracy: uint, ;; Accuracy in micrometers
    power-efficiency: uint,   ;; Efficiency percentage
    uptime: uint,             ;; Uptime in seconds
    maintenance-count: uint,  ;; Number of maintenance cycles
    error-count: uint,        ;; Number of errors encountered
    timestamp: uint           ;; Block height of measurement
  }
)

;; Safety protocol map
(define-map safety-protocols
  { protocol-id: uint }
  {
    max-field-limit: uint,    ;; Maximum allowed field strength
    temperature-limit: uint,  ;; Maximum operating temperature
    power-limit: uint,        ;; Maximum power consumption limit
    emergency-contacts: uint, ;; Number of emergency shutdown triggers
    protocol-active: bool,    ;; Whether protocol is active
    last-triggered: uint      ;; Block height of last trigger
  }
)

;; Maintenance schedule map
(define-map maintenance-schedule
  { magnet-id: uint }
  {
    next-maintenance: uint,   ;; Block height for next maintenance
    maintenance-type: (string-ascii 32), ;; Type of maintenance required
    priority: uint,           ;; Priority level 1-5
    estimated-duration: uint, ;; Estimated maintenance time in blocks
    technician-required: bool ;; Whether technician access is needed
  }
)

;; Private helper functions

;; Calculate power consumption for given field strength
(define-private (calculate-power-draw (field-strength uint))
  (+ (* field-strength u20) u100) ;; Base power + field-dependent consumption
)

;; Validate field strength is within safe operating parameters
(define-private (is-field-strength-valid (strength uint))
  (and 
    (>= strength min-field-strength)
    (<= strength max-field-strength)
    (< strength safety-shutdown-threshold)
  )
)

;; Check if magnet exists and is properly configured
(define-private (is-magnet-configured (magnet-id uint))
  (match (map-get? electromagnets { magnet-id: magnet-id })
    magnet-data (get calibrated magnet-data)
    false
  )
)

;; Calculate total system power consumption
(define-private (calculate-total-power)
  (fold calculate-magnet-power
       (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20 u21 u22 u23 u24)
       u0)
)

(define-private (calculate-magnet-power (magnet-id uint) (acc uint))
  (match (map-get? electromagnets { magnet-id: magnet-id })
    magnet-data (+ acc (get power-draw magnet-data))
    acc
  )
)

;; Public functions

;; Initialize the magnetic suspension system
(define-public (initialize-system)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
    (asserts! (not (var-get system-initialized)) (err u108))
    
    ;; Initialize default safety protocols
    (map-set safety-protocols 
      { protocol-id: u1 }
      {
        max-field-limit: max-field-strength,
        temperature-limit: u500, ;; 50C
        power-limit: max-power-consumption,
        emergency-contacts: u0,
        protocol-active: true,
        last-triggered: u0
      }
    )
    
    (var-set system-initialized true)
    (var-set calibration-timestamp stacks-block-height)
    (ok "System initialized successfully")
  )
)

;; Configure individual electromagnet
(define-public (configure-magnet 
                (magnet-id uint) 
                (field-strength uint) 
                (pos-x uint) 
                (pos-y uint) 
                (pos-z uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
    (asserts! (var-get system-initialized) err-system-not-initialized)
    (asserts! (< magnet-id max-magnets) err-invalid-magnet-id)
    (asserts! (is-field-strength-valid field-strength) err-invalid-field-strength)
    (asserts! (not (var-get emergency-shutdown)) err-safety-violation)
    
    (let ((power-draw (calculate-power-draw field-strength)))
      (asserts! (<= (+ (var-get total-power-consumption) power-draw) max-power-consumption) err-power-exceeded)
      
      (map-set electromagnets
        { magnet-id: magnet-id }
        {
          field-strength: field-strength,
          target-strength: field-strength,
          position-x: pos-x,
          position-y: pos-y,
          position-z: pos-z,
          power-draw: power-draw,
          temperature: u200, ;; 20C initial temperature
          status: "active",
          calibrated: true,
          last-adjustment: stacks-block-height
        }
      )
      
      (var-set total-power-consumption (calculate-total-power))
      (ok magnet-id)
    )
  )
)

;; Adjust magnetic field strength
(define-public (adjust-field-strength (magnet-id uint) (new-strength uint))
  (begin
    (asserts! (var-get system-initialized) err-system-not-initialized)
    (asserts! (< magnet-id max-magnets) err-invalid-magnet-id)
    (asserts! (is-field-strength-valid new-strength) err-invalid-field-strength)
    (asserts! (not (var-get emergency-shutdown)) err-safety-violation)
    
    (match (map-get? electromagnets { magnet-id: magnet-id })
      magnet-data 
      (let ((new-power (calculate-power-draw new-strength))
            (power-diff (- new-power (get power-draw magnet-data))))
        (asserts! (<= (+ (var-get total-power-consumption) power-diff) max-power-consumption) err-power-exceeded)
        
        (map-set electromagnets
          { magnet-id: magnet-id }
          (merge magnet-data {
            field-strength: new-strength,
            power-draw: new-power,
            last-adjustment: stacks-block-height
          })
        )
        
        (var-set total-power-consumption (calculate-total-power))
        (ok new-strength)
      )
      err-not-found
    )
  )
)

;; Helper function for emergency shutdown
(define-private (emergency-shutdown-magnet (magnet-id uint) (acc bool))
  (match (map-get? electromagnets { magnet-id: magnet-id })
    magnet-data
    (begin
      (map-set electromagnets
        { magnet-id: magnet-id }
        (merge magnet-data {
          field-strength: min-field-strength,
          status: "emergency",
          power-draw: (calculate-power-draw min-field-strength)
        })
      )
      acc
    )
    acc
  )
)

;; Emergency shutdown procedure
(define-public (emergency-shutdown-system)
  (begin
    (var-set emergency-shutdown true)
    
    ;; Set all magnets to minimum safe field strength
    (fold emergency-shutdown-magnet 
          (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20 u21 u22 u23)
          true
    )
    
    ;; Update safety protocol trigger count
    (match (map-get? safety-protocols { protocol-id: u1 })
      protocol-data
      (map-set safety-protocols
        { protocol-id: u1 }
        (merge protocol-data {
          emergency-contacts: (+ (get emergency-contacts protocol-data) u1),
          last-triggered: stacks-block-height
        })
      )
      false
    )
    
    (ok "Emergency shutdown activated")
  )
)

;; Get system status
(define-read-only (get-system-status)
  {
    initialized: (var-get system-initialized),
    emergency-shutdown: (var-get emergency-shutdown),
    total-power: (var-get total-power-consumption),
    efficiency: (var-get performance-efficiency),
    calibration-time: (var-get calibration-timestamp)
  }
)

;; Get magnet configuration
(define-read-only (get-magnet-config (magnet-id uint))
  (map-get? electromagnets { magnet-id: magnet-id })
)

;; Get performance metrics
(define-read-only (get-performance-metrics (metric-id uint))
  (map-get? performance-metrics { metric-id: metric-id })
)

;; Record performance data
(define-public (record-performance-metrics 
                (metric-id uint)
                (response-time uint)
                (positioning-accuracy uint)
                (power-efficiency uint)
                (uptime uint))
  (begin
    (asserts! (var-get system-initialized) err-system-not-initialized)
    
    (map-set performance-metrics
      { metric-id: metric-id }
      {
        response-time: response-time,
        positioning-accuracy: positioning-accuracy,
        power-efficiency: power-efficiency,
        uptime: uptime,
        maintenance-count: u0,
        error-count: u0,
        timestamp: stacks-block-height
      }
    )
    
    (ok metric-id)
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance 
                (magnet-id uint)
                (maintenance-type (string-ascii 32))
                (blocks-until-maintenance uint)
                (priority uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-owner-only)
    (asserts! (< magnet-id max-magnets) err-invalid-magnet-id)
    (asserts! (<= priority u5) (err u109))
    
    (map-set maintenance-schedule
      { magnet-id: magnet-id }
      {
        next-maintenance: (+ stacks-block-height blocks-until-maintenance),
        maintenance-type: maintenance-type,
        priority: priority,
        estimated-duration: u10,
        technician-required: (> priority u3)
      }
    )
    
    (ok magnet-id)
  )
)

;; Get maintenance schedule
(define-read-only (get-maintenance-schedule (magnet-id uint))
  (map-get? maintenance-schedule { magnet-id: magnet-id })
)
