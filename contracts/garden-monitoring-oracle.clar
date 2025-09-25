;; title: garden-monitoring-oracle
;; version: 1.0.0
;; summary: Community garden surveillance and crop growth monitoring system
;; description: Smart contract for monitoring garden conditions, sensor data collection, and alert management

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DATA (err u101))
(define-constant ERR_GARDEN_NOT_FOUND (err u102))
(define-constant ERR_SENSOR_NOT_FOUND (err u103))
(define-constant ERR_INVALID_THRESHOLD (err u104))

;; data vars
(define-data-var oracle-admin principal CONTRACT_OWNER)
(define-data-var monitoring-fee uint u1000000) ;; 1 STX
(define-data-var total-gardens uint u0)
(define-data-var total-sensors uint u0)

;; data maps
(define-map gardens
  { garden-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    area-sqm: uint,
    registration-height: uint,
    active: bool,
    sensor-count: uint
  }
)

(define-map sensors
  {
    garden-id: uint,
    sensor-id: uint
  }
  {
    sensor-type: (string-ascii 50),
    location-x: uint,
    location-y: uint,
    last-reading: uint,
    last-update: uint,
    status: (string-ascii 20),
    calibration-date: uint
  }
)

(define-map sensor-data
  {
    garden-id: uint,
    sensor-id: uint,
    timestamp: uint
  }
  {
    temperature: uint,
    humidity: uint,
    soil-moisture: uint,
    light-level: uint,
    ph-level: uint,
    data-hash: (buff 32)
  }
)

(define-map monitoring-thresholds
  { garden-id: uint }
  {
    min-temperature: uint,
    max-temperature: uint,
    min-humidity: uint,
    max-humidity: uint,
    min-soil-moisture: uint,
    min-light-level: uint,
    min-ph: uint,
    max-ph: uint
  }
)

(define-map alerts
  {
    garden-id: uint,
    alert-id: uint
  }
  {
    alert-type: (string-ascii 50),
    severity: uint,
    message: (string-ascii 500),
    timestamp: uint,
    resolved: bool,
    sensor-id: uint
  }
)

;; public functions

(define-public (register-garden (name (string-ascii 100)) (location (string-ascii 200)) (area-sqm uint))
  (let ((garden-id (+ (var-get total-gardens) u1)))
    (try! (stx-transfer? (var-get monitoring-fee) tx-sender (var-get oracle-admin)))
    (map-set gardens
      { garden-id: garden-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        area-sqm: area-sqm,
        registration-height: stacks-block-height,
        active: true,
        sensor-count: u0
      }
    )
    (var-set total-gardens garden-id)
    (ok garden-id)
  )
)

(define-public (add-sensor (garden-id uint) (sensor-type (string-ascii 50)) (location-x uint) (location-y uint))
  (let ((garden-opt (map-get? gardens { garden-id: garden-id })))
    (asserts! (is-some garden-opt) ERR_GARDEN_NOT_FOUND)
    (let ((garden (unwrap-panic garden-opt)))
      (asserts! (is-eq (get owner garden) tx-sender) ERR_UNAUTHORIZED)
      (let ((sensor-id (+ (get sensor-count garden) u1)))
        (map-set sensors
          { garden-id: garden-id, sensor-id: sensor-id }
          {
            sensor-type: sensor-type,
            location-x: location-x,
            location-y: location-y,
            last-reading: u0,
            last-update: stacks-block-height,
            status: "active",
            calibration-date: stacks-block-height
          }
        )
        (map-set gardens
          { garden-id: garden-id }
          (merge garden { sensor-count: sensor-id })
        )
        (var-set total-sensors (+ (var-get total-sensors) u1))
        (ok sensor-id)
      )
    )
  )
)

(define-public (submit-sensor-data 
  (garden-id uint) 
  (sensor-id uint) 
  (temperature uint) 
  (humidity uint) 
  (soil-moisture uint) 
  (light-level uint) 
  (ph-level uint)
  (data-hash (buff 32))
)
  (let ((sensor-opt (map-get? sensors { garden-id: garden-id, sensor-id: sensor-id })))
    (asserts! (is-some sensor-opt) ERR_SENSOR_NOT_FOUND)
    (let ((sensor (unwrap-panic sensor-opt)))
      (let ((timestamp stacks-block-height))
        (map-set sensor-data
          { garden-id: garden-id, sensor-id: sensor-id, timestamp: timestamp }
          {
            temperature: temperature,
            humidity: humidity,
            soil-moisture: soil-moisture,
            light-level: light-level,
            ph-level: ph-level,
            data-hash: data-hash
          }
        )
        (map-set sensors
          { garden-id: garden-id, sensor-id: sensor-id }
          (merge sensor { last-reading: timestamp, last-update: timestamp })
        )
        (unwrap-panic (check-thresholds garden-id sensor-id temperature humidity soil-moisture light-level ph-level))
        (ok timestamp)
      )
    )
  )
)

(define-public (set-monitoring-thresholds
  (garden-id uint)
  (min-temp uint) (max-temp uint)
  (min-humidity uint) (max-humidity uint)
  (min-soil-moisture uint) (min-light-level uint)
  (min-ph uint) (max-ph uint)
)
  (let ((garden-opt (map-get? gardens { garden-id: garden-id })))
    (asserts! (is-some garden-opt) ERR_GARDEN_NOT_FOUND)
    (let ((garden (unwrap-panic garden-opt)))
      (asserts! (is-eq (get owner garden) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (< min-temp max-temp) ERR_INVALID_THRESHOLD)
      (asserts! (< min-humidity max-humidity) ERR_INVALID_THRESHOLD)
      (map-set monitoring-thresholds
        { garden-id: garden-id }
        {
          min-temperature: min-temp,
          max-temperature: max-temp,
          min-humidity: min-humidity,
          max-humidity: max-humidity,
          min-soil-moisture: min-soil-moisture,
          min-light-level: min-light-level,
          min-ph: min-ph,
          max-ph: max-ph
        }
      )
      (ok true)
    )
  )
)

(define-public (update-sensor-status (garden-id uint) (sensor-id uint) (status (string-ascii 20)))
  (let ((garden-opt (map-get? gardens { garden-id: garden-id })))
    (asserts! (is-some garden-opt) ERR_GARDEN_NOT_FOUND)
    (let ((garden (unwrap-panic garden-opt)))
      (asserts! (is-eq (get owner garden) tx-sender) ERR_UNAUTHORIZED)
      (let ((sensor-opt (map-get? sensors { garden-id: garden-id, sensor-id: sensor-id })))
        (asserts! (is-some sensor-opt) ERR_SENSOR_NOT_FOUND)
        (let ((sensor (unwrap-panic sensor-opt)))
          (map-set sensors
            { garden-id: garden-id, sensor-id: sensor-id }
            (merge sensor { status: status, last-update: stacks-block-height })
          )
          (ok true)
        )
      )
    )
  )
)

;; read only functions

(define-read-only (get-garden-info (garden-id uint))
  (map-get? gardens { garden-id: garden-id })
)

(define-read-only (get-sensor-info (garden-id uint) (sensor-id uint))
  (map-get? sensors { garden-id: garden-id, sensor-id: sensor-id })
)

(define-read-only (get-sensor-data (garden-id uint) (sensor-id uint) (timestamp uint))
  (map-get? sensor-data { garden-id: garden-id, sensor-id: sensor-id, timestamp: timestamp })
)

(define-read-only (get-monitoring-thresholds (garden-id uint))
  (map-get? monitoring-thresholds { garden-id: garden-id })
)

(define-read-only (get-total-gardens)
  (var-get total-gardens)
)

(define-read-only (get-total-sensors)
  (var-get total-sensors)
)

(define-read-only (get-monitoring-fee)
  (var-get monitoring-fee)
)

;; private functions

(define-private (check-thresholds 
  (garden-id uint) 
  (sensor-id uint) 
  (temperature uint) 
  (humidity uint) 
  (soil-moisture uint) 
  (light-level uint) 
  (ph-level uint)
)
  (let ((thresholds-opt (map-get? monitoring-thresholds { garden-id: garden-id })))
    (if (is-some thresholds-opt)
      (let ((thresholds (unwrap-panic thresholds-opt)))
        (let ((alert-count u0))
          (if (or (< temperature (get min-temperature thresholds)) (> temperature (get max-temperature thresholds)))
            (begin
              (unwrap-panic (create-alert garden-id sensor-id "temperature" u2 "Temperature out of range"))
              true
            )
            true
          )
          (if (< humidity (get min-humidity thresholds))
            (begin
              (unwrap-panic (create-alert garden-id sensor-id "humidity" u1 "Low humidity detected"))
              true
            )
            true
          )
          (if (< soil-moisture (get min-soil-moisture thresholds))
            (begin
              (unwrap-panic (create-alert garden-id sensor-id "soil-moisture" u2 "Low soil moisture - irrigation needed"))
              true
            )
            true
          )
          (ok true)
        )
      )
      (ok true)
    )
  )
)

(define-private (create-alert 
  (garden-id uint) 
  (sensor-id uint) 
  (alert-type (string-ascii 50)) 
  (severity uint) 
  (message (string-ascii 500))
)
  (let ((alert-id (+ stacks-block-height sensor-id)))
    (map-set alerts
      { garden-id: garden-id, alert-id: alert-id }
      {
        alert-type: alert-type,
        severity: severity,
        message: message,
        timestamp: stacks-block-height,
        resolved: false,
        sensor-id: sensor-id
      }
    )
    (ok alert-id)
  )
)

