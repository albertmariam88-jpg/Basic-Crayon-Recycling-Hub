;; Basic Crayon Recycling Hub - Core Management Contract

(define-constant err-unauthorized (err u100))
(define-constant err-invalid-amount (err u101))
(define-constant err-insufficient-crayons (err u102))
(define-constant err-workshop-full (err u103))

(define-data-var hub-admin principal tx-sender)
(define-data-var total-collected uint u0)
(define-data-var total-recycled uint u0)

(define-map user-contributions principal uint)
(define-map crayon-inventory {color: (string-ascii 20)} uint)
(define-map workshop-registrations {workshop-id: uint, participant: principal} bool)
(define-map workshop-details uint {max-participants: uint, current-count: uint, block-height: uint, active: bool})

;; Collection Functions
(define-public (contribute-crayons (amount uint) (color (string-ascii 20)))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (var-set total-collected (+ (var-get total-collected) amount))
    (map-set user-contributions tx-sender
      (+ (default-to u0 (map-get? user-contributions tx-sender)) amount))
    (map-set crayon-inventory {color: color}
      (+ (default-to u0 (map-get? crayon-inventory {color: color})) amount))
    (ok amount)))

(define-public (recycle-crayons (colors (list 5 (string-ascii 20))) (amounts (list 5 uint)) (new-color (string-ascii 20)))
  (let ((total-used (fold + amounts u0))
        (color-0 (default-to "" (element-at colors u0)))
        (color-1 (default-to "" (element-at colors u1)))
        (color-2 (default-to "" (element-at colors u2)))
        (color-3 (default-to "" (element-at colors u3)))
        (color-4 (default-to "" (element-at colors u4)))
        (amount-0 (default-to u0 (element-at amounts u0)))
        (amount-1 (default-to u0 (element-at amounts u1)))
        (amount-2 (default-to u0 (element-at amounts u2)))
        (amount-3 (default-to u0 (element-at amounts u3)))
        (amount-4 (default-to u0 (element-at amounts u4))))
    (asserts! (> total-used u0) err-invalid-amount)

    ;; Check availability for each color
    (asserts! (or (is-eq color-0 "") (>= (get-crayon-stock color-0) amount-0)) err-insufficient-crayons)
    (asserts! (or (is-eq color-1 "") (>= (get-crayon-stock color-1) amount-1)) err-insufficient-crayons)
    (asserts! (or (is-eq color-2 "") (>= (get-crayon-stock color-2) amount-2)) err-insufficient-crayons)
    (asserts! (or (is-eq color-3 "") (>= (get-crayon-stock color-3) amount-3)) err-insufficient-crayons)
    (asserts! (or (is-eq color-4 "") (>= (get-crayon-stock color-4) amount-4)) err-insufficient-crayons)

    ;; Deduct materials
    (if (not (is-eq color-0 "")) (map-set crayon-inventory {color: color-0} (- (get-crayon-stock color-0) amount-0)) true)
    (if (not (is-eq color-1 "")) (map-set crayon-inventory {color: color-1} (- (get-crayon-stock color-1) amount-1)) true)
    (if (not (is-eq color-2 "")) (map-set crayon-inventory {color: color-2} (- (get-crayon-stock color-2) amount-2)) true)
    (if (not (is-eq color-3 "")) (map-set crayon-inventory {color: color-3} (- (get-crayon-stock color-3) amount-3)) true)
    (if (not (is-eq color-4 "")) (map-set crayon-inventory {color: color-4} (- (get-crayon-stock color-4) amount-4)) true)

    (var-set total-recycled (+ (var-get total-recycled) total-used))
    (map-set crayon-inventory {color: new-color}
      (+ (default-to u0 (map-get? crayon-inventory {color: new-color})) total-used))
    (ok total-used)))

;; Workshop Functions
(define-public (create-workshop (workshop-id uint) (max-participants uint))
  (begin
    (asserts! (is-eq tx-sender (var-get hub-admin)) err-unauthorized)
    (map-set workshop-details workshop-id
      {max-participants: max-participants, current-count: u0,
       block-height: stacks-block-height, active: true})
    (ok workshop-id)))

(define-public (register-workshop (workshop-id uint))
  (let ((workshop (unwrap! (map-get? workshop-details workshop-id) err-invalid-amount)))
    (asserts! (get active workshop) err-invalid-amount)
    (asserts! (< (get current-count workshop) (get max-participants workshop)) err-workshop-full)
    (asserts! (is-none (map-get? workshop-registrations {workshop-id: workshop-id, participant: tx-sender})) err-invalid-amount)
    (map-set workshop-registrations {workshop-id: workshop-id, participant: tx-sender} true)
    (map-set workshop-details workshop-id
      (merge workshop {current-count: (+ (get current-count workshop) u1)}))
    (ok true)))

;; Read-only Functions
(define-read-only (get-user-contributions (user principal))
  (default-to u0 (map-get? user-contributions user)))

(define-read-only (get-crayon-stock (color (string-ascii 20)))
  (default-to u0 (map-get? crayon-inventory {color: color})))

(define-read-only (get-workshop-info (workshop-id uint))
  (map-get? workshop-details workshop-id))

(define-read-only (get-hub-stats)
  {total-collected: (var-get total-collected),
   total-recycled: (var-get total-recycled)})
