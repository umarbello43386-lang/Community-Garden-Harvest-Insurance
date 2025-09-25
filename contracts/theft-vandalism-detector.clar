;; title: theft-vandalism-detector
;; version: 1.0.0
;; summary: Garden theft and vandalism detection using motion sensors and security cameras
;; description: Smart contract for incident detection, reporting, and evidence management

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_INCIDENT (err u201))
(define-constant ERR_INCIDENT_NOT_FOUND (err u202))
(define-constant ERR_DEVICE_NOT_FOUND (err u203))
(define-constant ERR_ALREADY_RESOLVED (err u204))
(define-constant ERR_INSUFFICIENT_EVIDENCE (err u205))

;; Incident severity levels
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

;; Device types
(define-constant DEVICE_MOTION_SENSOR "motion-sensor")
(define-constant DEVICE_SECURITY_CAMERA "security-camera")
(define-constant DEVICE_PERIMETER_ALARM "perimeter-alarm")
(define-constant DEVICE_SMART_LOCK "smart-lock")

;; data vars
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-incidents uint u0)
(define-data-var total-devices uint u0)
(define-data-var detection-threshold uint u3) ;; minimum alerts to trigger incident
(define-data-var evidence-retention-blocks uint u144000) ;; ~1000 days

;; data maps
(define-map security-devices
  {
    garden-id: uint,
    device-id: uint
  }
  {
    device-type: (string-ascii 50),
    location: (string-ascii 200),
    installation-date: uint,
    last-maintenance: uint,
    status: (string-ascii 20),
    sensitivity-level: uint,
    battery-level: uint,
    owner: principal
  }
)

(define-map motion-detections
  {
    garden-id: uint,
    device-id: uint,
    timestamp: uint
  }
  {
    motion-intensity: uint,
    duration-seconds: uint,
    confidence-score: uint,
    location-zone: (string-ascii 50),
    image-hash: (optional (buff 32)),
    processed: bool
  }
)

(define-map incidents
  {
    incident-id: uint
  }
  {
    garden-id: uint,
    incident-type: (string-ascii 50),
    severity: uint,
    description: (string-ascii 1000),
    reported-by: principal,
    detection-timestamp: uint,
    report-timestamp: uint,
    status: (string-ascii 20),
    evidence-count: uint,
    resolution-notes: (optional (string-ascii 500)),
    estimated-damage: uint
  }
)

(define-map evidence
  {
    incident-id: uint,
    evidence-id: uint
  }
  {
    evidence-type: (string-ascii 50),
    data-hash: (buff 32),
    timestamp: uint,
    device-id: uint,
    description: (string-ascii 300),
    verified: bool,
    chain-of-custody: (string-ascii 200)
  }
)

(define-map incident-alerts
  {
    garden-id: uint,
    alert-id: uint
  }
  {
    alert-type: (string-ascii 50),
    priority: uint,
    message: (string-ascii 500),
    timestamp: uint,
    acknowledged: bool,
    response-time: (optional uint)
  }
)

(define-map investigation-notes
  {
    incident-id: uint,
    note-id: uint
  }
  {
    investigator: principal,
    note-content: (string-ascii 1000),
    timestamp: uint,
    note-type: (string-ascii 50)
  }
)

;; public functions

(define-public (register-security-device 
  (garden-id uint) 
  (device-type (string-ascii 50)) 
  (location (string-ascii 200)) 
  (sensitivity-level uint)
)
  (let ((device-id (+ (var-get total-devices) u1)))
    (map-set security-devices
      { garden-id: garden-id, device-id: device-id }
      {
        device-type: device-type,
        location: location,
        installation-date: stacks-block-height,
        last-maintenance: stacks-block-height,
        status: "active",
        sensitivity-level: sensitivity-level,
        battery-level: u100,
        owner: tx-sender
      }
    )
    (var-set total-devices device-id)
    (ok device-id)
  )
)

(define-public (report-motion-detection 
  (garden-id uint) 
  (device-id uint) 
  (motion-intensity uint) 
  (duration-seconds uint) 
  (confidence-score uint)
  (location-zone (string-ascii 50))
  (image-hash (optional (buff 32)))
)
  (let ((device-opt (map-get? security-devices { garden-id: garden-id, device-id: device-id })))
    (asserts! (is-some device-opt) ERR_DEVICE_NOT_FOUND)
    (let ((device (unwrap-panic device-opt)))
      (asserts! (is-eq (get owner device) tx-sender) ERR_UNAUTHORIZED)
      (let ((timestamp stacks-block-height))
        (map-set motion-detections
          { garden-id: garden-id, device-id: device-id, timestamp: timestamp }
          {
            motion-intensity: motion-intensity,
            duration-seconds: duration-seconds,
            confidence-score: confidence-score,
            location-zone: location-zone,
            image-hash: image-hash,
            processed: false
          }
        )
        ;; Check if this triggers an incident
        (try! (evaluate-incident-trigger garden-id device-id motion-intensity confidence-score))
        (ok timestamp)
      )
    )
  )
)

(define-public (create-incident 
  (garden-id uint) 
  (incident-type (string-ascii 50)) 
  (severity uint) 
  (description (string-ascii 1000))
  (estimated-damage uint)
)
  (let ((incident-id (+ (var-get total-incidents) u1)))
    (asserts! (<= severity u4) ERR_INVALID_INCIDENT)
    (asserts! (>= severity u1) ERR_INVALID_INCIDENT)
    (map-set incidents
      { incident-id: incident-id }
      {
        garden-id: garden-id,
        incident-type: incident-type,
        severity: severity,
        description: description,
        reported-by: tx-sender,
        detection-timestamp: stacks-block-height,
        report-timestamp: stacks-block-height,
        status: "open",
        evidence-count: u0,
        resolution-notes: none,
        estimated-damage: estimated-damage
      }
    )
    (var-set total-incidents incident-id)
    ;; Create alert
    (unwrap-panic (create-incident-alert garden-id incident-id incident-type severity))
    (ok incident-id)
  )
)

(define-public (add-evidence 
  (incident-id uint) 
  (evidence-type (string-ascii 50)) 
  (data-hash (buff 32)) 
  (device-id uint)
  (description (string-ascii 300))
)
  (let ((incident-opt (map-get? incidents { incident-id: incident-id })))
    (asserts! (is-some incident-opt) ERR_INCIDENT_NOT_FOUND)
    (let ((incident (unwrap-panic incident-opt)))
      (asserts! (is-eq (get reported-by incident) tx-sender) ERR_UNAUTHORIZED)
      (let ((evidence-id (+ (get evidence-count incident) u1)))
        (map-set evidence
          { incident-id: incident-id, evidence-id: evidence-id }
          {
            evidence-type: evidence-type,
            data-hash: data-hash,
            timestamp: stacks-block-height,
            device-id: device-id,
            description: description,
            verified: false,
            chain-of-custody: "submitted"
          }
        )
        (map-set incidents
          { incident-id: incident-id }
          (merge incident { evidence-count: evidence-id })
        )
        (ok evidence-id)
      )
    )
  )
)

(define-public (resolve-incident 
  (incident-id uint) 
  (resolution-notes (string-ascii 500))
)
  (let ((incident-opt (map-get? incidents { incident-id: incident-id })))
    (asserts! (is-some incident-opt) ERR_INCIDENT_NOT_FOUND)
    (let ((incident (unwrap-panic incident-opt)))
      (asserts! (not (is-eq (get status incident) "resolved")) ERR_ALREADY_RESOLVED)
      (asserts! (>= (get evidence-count incident) u1) ERR_INSUFFICIENT_EVIDENCE)
      (map-set incidents
        { incident-id: incident-id }
        (merge incident {
          status: "resolved",
          resolution-notes: (some resolution-notes)
        })
      )
      (ok true)
    )
  )
)

(define-public (update-device-status 
  (garden-id uint) 
  (device-id uint) 
  (status (string-ascii 20)) 
  (battery-level uint)
)
  (let ((device-opt (map-get? security-devices { garden-id: garden-id, device-id: device-id })))
    (asserts! (is-some device-opt) ERR_DEVICE_NOT_FOUND)
    (let ((device (unwrap-panic device-opt)))
      (asserts! (is-eq (get owner device) tx-sender) ERR_UNAUTHORIZED)
      (map-set security-devices
        { garden-id: garden-id, device-id: device-id }
        (merge device {
          status: status,
          battery-level: battery-level,
          last-maintenance: stacks-block-height
        })
      )
      (ok true)
    )
  )
)

;; read only functions

(define-read-only (get-device-info (garden-id uint) (device-id uint))
  (map-get? security-devices { garden-id: garden-id, device-id: device-id })
)

(define-read-only (get-incident-details (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

(define-read-only (get-motion-detection (garden-id uint) (device-id uint) (timestamp uint))
  (map-get? motion-detections { garden-id: garden-id, device-id: device-id, timestamp: timestamp })
)

(define-read-only (get-evidence-details (incident-id uint) (evidence-id uint))
  (map-get? evidence { incident-id: incident-id, evidence-id: evidence-id })
)

(define-read-only (get-total-incidents)
  (var-get total-incidents)
)

(define-read-only (get-total-devices)
  (var-get total-devices)
)

(define-read-only (get-detection-threshold)
  (var-get detection-threshold)
)

;; private functions

(define-private (evaluate-incident-trigger 
  (garden-id uint) 
  (device-id uint) 
  (motion-intensity uint) 
  (confidence-score uint)
)
  (let ((high-confidence (>= confidence-score u80))
        (high-intensity (>= motion-intensity u70)))
    (if (and high-confidence high-intensity)
      (let ((incident-id (+ (var-get total-incidents) u1)))
        (try! (create-incident 
          garden-id 
          "motion-detected" 
          u2 
          "Suspicious motion detected by security system" 
          u0
        ))
        (ok true)
      )
      (ok true)
    )
  )
)

(define-private (create-incident-alert 
  (garden-id uint) 
  (incident-id uint) 
  (incident-type (string-ascii 50)) 
  (severity uint)
)
  (let ((alert-id (+ stacks-block-height incident-id)))
    (map-set incident-alerts
      { garden-id: garden-id, alert-id: alert-id }
      {
        alert-type: incident-type,
        priority: severity,
        message: "New security incident reported",
        timestamp: stacks-block-height,
        acknowledged: false,
        response-time: none
      }
    )
    (ok alert-id)
  )
)

