;; pothole-reports.clar
;; Municipal issue reporting system for road maintenance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))

;; Data Variables
(define-data-var report-counter uint u0)

;; Data Maps
(define-map reports
  uint
  {
    location: (string-ascii 256),
    reporter: principal,
    photo-hash: (optional (string-ascii 64)),
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map user-reports principal (list 50 uint))

;; Public Functions
(define-public (submit-report (location (string-ascii 256)) (photo-hash (optional (string-ascii 64))))
  (let
    (
      (report-id (+ (var-get report-counter) u1))
      (current-block stacks-block-height)
    )
    (map-set reports report-id
      {
        location: location,
        reporter: tx-sender,
        photo-hash: photo-hash,
        status: "pending",
        created-at: current-block,
        updated-at: current-block
      }
    )
    (map-set user-reports tx-sender
      (unwrap-panic (as-max-len?
        (append (default-to (list) (map-get? user-reports tx-sender)) report-id)
        u50
      ))
    )
    (var-set report-counter report-id)
    (ok report-id)
  )
)

(define-public (update-status (report-id uint) (new-status (string-ascii 20)))
  (match (map-get? reports report-id)
    report-data
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
      (map-set reports report-id
        (merge report-data {
          status: new-status,
          updated-at: stacks-block-height
        })
      )
      (ok true)
    )
    err-not-found
  )
)

(define-public (add-photo (report-id uint) (photo-hash (string-ascii 64)))
  (match (map-get? reports report-id)
    report-data
    (begin
      (asserts! (is-eq tx-sender (get reporter report-data)) err-unauthorized)
      (map-set reports report-id
        (merge report-data {
          photo-hash: (some photo-hash),
          updated-at: stacks-block-height
        })
      )
      (ok true)
    )
    err-not-found
  )
)

;; Read-only Functions
(define-read-only (get-report (report-id uint))
  (map-get? reports report-id)
)

(define-read-only (get-user-reports (user principal))
  (map-get? user-reports user)
)

(define-read-only (get-total-reports)
  (var-get report-counter)
)
