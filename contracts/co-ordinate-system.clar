;; School Pickup Coordination Contract
;; Manages time slot assignments, emergency contacts, and carpooling

(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_TIME (err u400))

;; Data structures
(define-map pickup-slots
  { parent: principal, date: uint }
  { time-slot: uint, children: (list 5 (string-ascii 50)), emergency-contact: (string-ascii 100) })

(define-map carpool-groups
  { group-id: uint }
  { driver: principal, passengers: (list 4 principal), date: uint, time-slot: uint })

(define-map parent-profiles
  { parent: principal }
  { phone: (string-ascii 20), children: (list 5 (string-ascii 50)), car-capacity: uint })

(define-data-var next-group-id uint u1)

;; Register parent profile
(define-public (register-parent (phone (string-ascii 20)) (children (list 5 (string-ascii 50))) (car-capacity uint))
  (begin
    (map-set parent-profiles
      { parent: tx-sender }
      { phone: phone, children: children, car-capacity: car-capacity })
    (ok true)))

;; Reserve pickup time slot
(define-public (reserve-time-slot (date uint) (time-slot uint) (children (list 5 (string-ascii 50))) (emergency-contact (string-ascii 100)))
  (let ((existing (map-get? pickup-slots { parent: tx-sender, date: date })))
    (if (is-some existing)
        ERR_ALREADY_EXISTS
        (begin
          (asserts! (and (>= time-slot u800) (<= time-slot u1700)) ERR_INVALID_TIME)
          (map-set pickup-slots
            { parent: tx-sender, date: date }
            { time-slot: time-slot, children: children, emergency-contact: emergency-contact })
          (ok true)))))

;; Create carpool group
(define-public (create-carpool (date uint) (time-slot uint) (passengers (list 4 principal)))
  (let ((group-id (var-get next-group-id))
        (profile (unwrap! (map-get? parent-profiles { parent: tx-sender }) ERR_NOT_FOUND)))
    (asserts! (>= (get car-capacity profile) (+ u1 (len passengers))) ERR_INVALID_TIME)
    (map-set carpool-groups
      { group-id: group-id }
      { driver: tx-sender, passengers: passengers, date: date, time-slot: time-slot })
    (var-set next-group-id (+ group-id u1))
    (ok group-id)))

;; Join existing carpool
(define-public (join-carpool (group-id uint))
  (let ((group (unwrap! (map-get? carpool-groups { group-id: group-id }) ERR_NOT_FOUND)))
    (if (< (len (get passengers group)) u4)
        (begin
          (map-set carpool-groups
            { group-id: group-id }
            (merge group { passengers: (unwrap-panic (as-max-len? (append (get passengers group) tx-sender) u4)) }))
          (ok true))
        ERR_ALREADY_EXISTS)))

;; Read-only functions
(define-read-only (get-pickup-slot (parent principal) (date uint))
  (map-get? pickup-slots { parent: parent, date: date }))

(define-read-only (get-parent-profile (parent principal))
  (map-get? parent-profiles { parent: parent }))

(define-read-only (get-carpool-group (group-id uint))
  (map-get? carpool-groups { group-id: group-id }))

(define-read-only (get-time-slots-by-date (date uint))
  (ok "Query function for frontend filtering"))

(define-read-only (get-available-carpools (date uint) (time-slot uint))
  (ok "Query function for available carpools"))
