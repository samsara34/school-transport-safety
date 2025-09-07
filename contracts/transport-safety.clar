;; School Transport Safety Smart Contract
;; Manages driver certification, vehicle maintenance, routes, and parent notifications

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))

;; Data Variables
(define-data-var next-driver-id uint u1)
(define-data-var next-vehicle-id uint u1)
(define-data-var next-route-id uint u1)

;; Data Maps
(define-map drivers
    uint
    {
        wallet: principal,
        name: (string-ascii 50),
        license-number: (string-ascii 20),
        certification-expiry: uint,
        is-active: bool
    }
)

(define-map vehicles
    uint
    {
        bus-number: (string-ascii 20),
        capacity: uint,
        last-maintenance: uint,
        next-maintenance: uint,
        is-operational: bool
    }
)

(define-map routes
    uint
    {
        route-name: (string-ascii 50),
        driver-id: uint,
        vehicle-id: uint,
        start-location: (string-ascii 100),
        end-location: (string-ascii 100),
        scheduled-time: uint,
        is-active: bool
    }
)

(define-map parent-notifications
    { route-id: uint, parent: principal }
    {
        notification-type: (string-ascii 20),
        message: (string-ascii 200),
        timestamp: uint,
        is-read: bool
    }
)

;; Public Functions

;; Register a new driver
(define-public (register-driver (name (string-ascii 50)) (license-number (string-ascii 20)) (certification-expiry uint))
    (let
        (
            (driver-id (var-get next-driver-id))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set drivers driver-id {
            wallet: tx-sender,
            name: name,
            license-number: license-number,
            certification-expiry: certification-expiry,
            is-active: true
        })
        (var-set next-driver-id (+ driver-id u1))
        (ok driver-id)
    )
)

;; Register a new vehicle
(define-public (register-vehicle (bus-number (string-ascii 20)) (capacity uint) (maintenance-interval uint))
    (let
        (
            (vehicle-id (var-get next-vehicle-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set vehicles vehicle-id {
            bus-number: bus-number,
            capacity: capacity,
            last-maintenance: current-time,
            next-maintenance: (+ current-time maintenance-interval),
            is-operational: true
        })
        (var-set next-vehicle-id (+ vehicle-id u1))
        (ok vehicle-id)
    )
)

;; Create a new route
(define-public (create-route (route-name (string-ascii 50)) (driver-id uint) (vehicle-id uint) 
                            (start-location (string-ascii 100)) (end-location (string-ascii 100)) 
                            (scheduled-time uint))
    (let
        (
            (route-id (var-get next-route-id))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? drivers driver-id)) ERR_NOT_FOUND)
        (asserts! (is-some (map-get? vehicles vehicle-id)) ERR_NOT_FOUND)
        (map-set routes route-id {
            route-name: route-name,
            driver-id: driver-id,
            vehicle-id: vehicle-id,
            start-location: start-location,
            end-location: end-location,
            scheduled-time: scheduled-time,
            is-active: true
        })
        (var-set next-route-id (+ route-id u1))
        (ok route-id)
    )
)

;; Update driver certification status
(define-public (update-driver-status (driver-id uint) (is-active bool))
    (let
        (
            (driver (unwrap! (map-get? drivers driver-id) ERR_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set drivers driver-id (merge driver { is-active: is-active }))
        (ok true)
    )
)

;; Update vehicle maintenance record
(define-public (update-vehicle-maintenance (vehicle-id uint) (next-maintenance uint))
    (let
        (
            (vehicle (unwrap! (map-get? vehicles vehicle-id) ERR_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set vehicles vehicle-id (merge vehicle { 
            last-maintenance: current-time,
            next-maintenance: next-maintenance 
        }))
        (ok true)
    )
)

;; Send notification to parent
(define-public (send-parent-notification (route-id uint) (parent principal) 
                                        (notification-type (string-ascii 20)) (message (string-ascii 200)))
    (let
        (
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? routes route-id)) ERR_NOT_FOUND)
        (map-set parent-notifications { route-id: route-id, parent: parent } {
            notification-type: notification-type,
            message: message,
            timestamp: current-time,
            is-read: false
        })
        (ok true)
    )
)

;; Mark notification as read
(define-public (mark-notification-read (route-id uint))
    (let
        (
            (notification-key { route-id: route-id, parent: tx-sender })
            (notification (unwrap! (map-get? parent-notifications notification-key) ERR_NOT_FOUND))
        )
        (map-set parent-notifications notification-key (merge notification { is-read: true }))
        (ok true)
    )
)

;; Read-only Functions

;; Get driver information
(define-read-only (get-driver (driver-id uint))
    (map-get? drivers driver-id)
)

;; Get vehicle information
(define-read-only (get-vehicle (vehicle-id uint))
    (map-get? vehicles vehicle-id)
)

;; Get route information
(define-read-only (get-route (route-id uint))
    (map-get? routes route-id)
)

;; Get parent notification
(define-read-only (get-parent-notification (route-id uint) (parent principal))
    (map-get? parent-notifications { route-id: route-id, parent: parent })
)

;; Check if driver certification is valid
(define-read-only (is-driver-certified (driver-id uint))
    (match (map-get? drivers driver-id)
        driver-data
            (let
                (
                    (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
                )
                (and 
                    (get is-active driver-data)
                    (>= (get certification-expiry driver-data) current-time)
                )
            )
        false
    )
)

;; Check if vehicle needs maintenance
(define-read-only (needs-maintenance (vehicle-id uint))
    (match (map-get? vehicles vehicle-id)
        vehicle-data
            (let
                (
                    (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
                )
                (>= current-time (get next-maintenance vehicle-data))
            )
        false
    )
)
