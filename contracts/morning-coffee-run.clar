;; Coffee Order Coordinator
;; Manages daily coffee orders with payment splitting and pickup rotation

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-invalid-order (err u101))
(define-constant err-insufficient-payment (err u102))
(define-constant err-order-closed (err u103))

(define-data-var current-run-id uint u0)
(define-data-var pickup-rotation-index uint u0)

(define-map coffee-runs uint {
  organizer: principal,
  coffee-shop: (string-ascii 64),
  deadline-block: uint,
  total-cost: uint,
  is-active: bool,
  pickup-person: (optional principal)
})

(define-map orders {run-id: uint, participant: principal} {
  item: (string-ascii 128),
  cost: uint,
  paid: bool
})

(define-map participants uint (list 20 principal))

(define-public (create-run (coffee-shop (string-ascii 64)) (deadline-blocks uint))
  (let ((run-id (+ (var-get current-run-id) u1))
        (deadline (+ stacks-block-height deadline-blocks)))
    (map-set coffee-runs run-id {
      organizer: tx-sender,
      coffee-shop: coffee-shop,
      deadline-block: deadline,
      total-cost: u0,
      is-active: true,
      pickup-person: none
    })
    (map-set participants run-id (list tx-sender))
    (var-set current-run-id run-id)
    (ok run-id)))

(define-public (join-run (run-id uint))
  (match (map-get? coffee-runs run-id)
    run-data (if (get is-active run-data)
               (match (map-get? participants run-id)
                 current-list (if (< (len current-list) u20)
                                (begin
                                  (map-set participants run-id
                                    (unwrap! (as-max-len? (append current-list tx-sender) u20) (err u999)))
                                  (ok true))
                                (err u104))
                 (err u105))
               err-order-closed)
    err-invalid-order))

(define-public (place-order (run-id uint) (item (string-ascii 128)) (cost uint))
  (match (map-get? coffee-runs run-id)
    run-data (if (and (get is-active run-data)
                     (< stacks-block-height (get deadline-block run-data)))
               (begin
                 (map-set orders {run-id: run-id, participant: tx-sender} {
                   item: item,
                   cost: cost,
                   paid: false
                 })
                 (map-set coffee-runs run-id
                   (merge run-data {total-cost: (+ (get total-cost run-data) cost)}))
                 (ok true))
               err-order-closed)
    err-invalid-order))

(define-public (pay-order (run-id uint))
  (match (map-get? orders {run-id: run-id, participant: tx-sender})
    order-data (if (not (get paid order-data))
                 (match (stx-transfer? (get cost order-data) tx-sender (get organizer (unwrap! (map-get? coffee-runs run-id) err-invalid-order)))
                   success (begin
                             (map-set orders {run-id: run-id, participant: tx-sender}
                               (merge order-data {paid: true}))
                             (ok true))
                   error (err u106))
                 (ok true))
    err-invalid-order))

(define-public (assign-pickup (run-id uint))
  (match (map-get? coffee-runs run-id)
    run-data (if (is-eq tx-sender (get organizer run-data))
               (match (map-get? participants run-id)
                 participant-list (let ((pickup-index (mod (var-get pickup-rotation-index) (len participant-list)))
                                       (pickup-person (unwrap! (element-at participant-list pickup-index) (err u107))))
                                   (map-set coffee-runs run-id
                                     (merge run-data {pickup-person: (some pickup-person)}))
                                   (var-set pickup-rotation-index (+ pickup-index u1))
                                   (ok pickup-person))
                 err-invalid-order)
               err-not-authorized)
    err-invalid-order))

(define-public (close-run (run-id uint))
  (match (map-get? coffee-runs run-id)
    run-data (if (is-eq tx-sender (get organizer run-data))
               (begin
                 (map-set coffee-runs run-id (merge run-data {is-active: false}))
                 (ok true))
               err-not-authorized)
    err-invalid-order))

(define-read-only (get-run (run-id uint))
  (map-get? coffee-runs run-id))

(define-read-only (get-order (run-id uint) (participant principal))
  (map-get? orders {run-id: run-id, participant: participant}))

(define-read-only (get-participants (run-id uint))
  (map-get? participants run-id))
