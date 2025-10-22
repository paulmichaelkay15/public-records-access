;; records-accessor
;; Manages public records access with privacy protection and automated request processing

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-privacy-restricted (err u102))

(define-data-var next-request-id uint u1)
(define-data-var next-record-id uint u1)

(define-map records
  { record-id: uint }
  {
    title: (string-utf8 200),
    record-type: (string-ascii 50),
    created-at: uint,
    public: bool,
    restricted-until: (optional uint)
  }
)

(define-map access-requests
  { request-id: uint }
  {
    requester: principal,
    record-id: uint,
    request-date: uint,
    approved: bool,
    processed: bool
  }
)

(define-read-only (get-record (record-id uint))
  (map-get? records { record-id: record-id })
)

(define-read-only (can-access-record (record-id uint))
  (match (map-get? records { record-id: record-id })
    record
      (or 
        (get public record)
        (match (get restricted-until record)
          until (>= stacks-block-height until)
          true))
    false)
)

(define-public (add-record
    (title (string-utf8 200))
    (record-type (string-ascii 50))
    (public bool)
    (restricted-until (optional uint))
  )
  (let ((record-id (var-get next-record-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set records
      { record-id: record-id }
      {
        title: title,
        record-type: record-type,
        created-at: stacks-block-height,
        public: public,
        restricted-until: restricted-until
      })
    (var-set next-record-id (+ record-id u1))
    (ok record-id))
)

(define-public (request-access (record-id uint))
  (let 
    (
      (request-id (var-get next-request-id))
      (record (unwrap! (map-get? records { record-id: record-id }) err-not-found))
    )
    (map-set access-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        record-id: record-id,
        request-date: stacks-block-height,
        approved: false,
        processed: false
      })
    (var-set next-request-id (+ request-id u1))
    (ok request-id))
)

(define-public (approve-request (request-id uint) (approved bool))
  (let ((request (unwrap! (map-get? access-requests { request-id: request-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set access-requests
      { request-id: request-id }
      (merge request { approved: approved, processed: true }))
    (ok true))
)

(define-public (make-record-public (record-id uint))
  (let ((record (unwrap! (map-get? records { record-id: record-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set records
      { record-id: record-id }
      (merge record { public: true, restricted-until: none }))
    (ok true))
)
