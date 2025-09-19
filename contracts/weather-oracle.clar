;; weather-oracle
;; Oracle contract for fetching weather and climate data

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DATA (err u101))

;; data vars
(define-data-var next-reading-id uint u1)
(define-data-var total-readings uint u0)

;; data maps
(define-map weather-data
    { reading-id: uint }
    {
        location: (string-ascii 128),
        temperature: int,
        humidity: uint,
        rainfall: uint,
        timestamp: uint,
        data-source: (string-ascii 64)
    }
)

(define-map location-latest
    { location: (string-ascii 128) }
    { latest-reading-id: uint, last-update: uint }
)

;; public functions

;; Submit weather data
(define-public (submit-weather-data
    (location (string-ascii 128))
    (temperature int)
    (humidity uint)
    (rainfall uint)
    (data-source (string-ascii 64))
)
    (let (
        (reading-id (var-get next-reading-id))
        (current-time u1)
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> (len location) u0) ERR_INVALID_DATA)
        
        (map-set weather-data { reading-id: reading-id }
            {
                location: location,
                temperature: temperature,
                humidity: humidity,
                rainfall: rainfall,
                timestamp: current-time,
                data-source: data-source
            }
        )
        
        (map-set location-latest { location: location }
            { latest-reading-id: reading-id, last-update: current-time }
        )
        
        (var-set next-reading-id (+ reading-id u1))
        (var-set total-readings (+ (var-get total-readings) u1))
        
        (ok reading-id)
    )
)

;; Get weather data
(define-read-only (get-weather-data (reading-id uint))
    (map-get? weather-data { reading-id: reading-id })
)

;; Get latest data for location
(define-read-only (get-latest-data (location (string-ascii 128)))
    (match (map-get? location-latest { location: location })
        latest-info (map-get? weather-data { reading-id: (get latest-reading-id latest-info) })
        none
    )
)

;; Get oracle statistics
(define-read-only (get-oracle-stats)
    {
        total-readings: (var-get total-readings),
        next-reading-id: (var-get next-reading-id)
    }
)
