;; Public Sector Legal Services Platform
;; Manages contract review, regulatory compliance, litigation management, and policy development

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-MATTER-NOT-FOUND (err u101))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))

;; Data variables
(define-data-var matter-counter uint u0)

;; Data maps
(define-map legal-matters
    uint
    {
        title: (string-ascii 200),
        agency: principal,
        attorney: principal,
        matter-type: (string-ascii 50),
        status: (string-ascii 20),
        priority: (string-ascii 20),
        opened-date: uint,
        closed-date: (optional uint),
        document-count: uint
    }
)

(define-map documents
    {matter-id: uint, document-id: uint}
    {
        document-type: (string-ascii 50),
        document-hash: (string-ascii 64),
        description: (string-ascii 200),
        filed-date: uint,
        status: (string-ascii 20)
    }
)

(define-map matter-document-counter uint uint)

;; Public functions
(define-public (create-matter (title (string-ascii 200)) (agency principal) (attorney principal) (matter-type (string-ascii 50)) (priority (string-ascii 20)))
    (let
        (
            (matter-id (+ (var-get matter-counter) u1))
        )
        (map-set legal-matters matter-id {
            title: title,
            agency: agency,
            attorney: attorney,
            matter-type: matter-type,
            status: "open",
            priority: priority,
            opened-date: stacks-block-height,
            closed-date: none,
            document-count: u0
        })
        (var-set matter-counter matter-id)
        (map-set matter-document-counter matter-id u0)
        (ok matter-id)
    )
)

(define-public (add-document (matter-id uint) (document-type (string-ascii 50)) (document-hash (string-ascii 64)) (description (string-ascii 200)))
    (let
        (
            (matter (unwrap! (map-get? legal-matters matter-id) ERR-MATTER-NOT-FOUND))
            (document-counter (default-to u0 (map-get? matter-document-counter matter-id)))
            (new-document-id (+ document-counter u1))
        )
        (asserts! (is-eq tx-sender (get attorney matter)) ERR-NOT-AUTHORIZED)
        
        (map-set documents {matter-id: matter-id, document-id: new-document-id} {
            document-type: document-type,
            document-hash: document-hash,
            description: description,
            filed-date: stacks-block-height,
            status: "draft"
        })
        
        (map-set matter-document-counter matter-id new-document-id)
        (map-set legal-matters matter-id (merge matter {document-count: new-document-id}))
        (ok new-document-id)
    )
)

(define-public (finalize-document (matter-id uint) (document-id uint))
    (let
        (
            (matter (unwrap! (map-get? legal-matters matter-id) ERR-MATTER-NOT-FOUND))
            (document (unwrap! (map-get? documents {matter-id: matter-id, document-id: document-id}) ERR-DOCUMENT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get attorney matter)) ERR-NOT-AUTHORIZED)
        
        (map-set documents {matter-id: matter-id, document-id: document-id}
            (merge document {status: "finalized"}))
        (ok true)
    )
)

(define-public (update-matter-status (matter-id uint) (new-status (string-ascii 20)))
    (let
        (
            (matter (unwrap! (map-get? legal-matters matter-id) ERR-MATTER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get attorney matter)) ERR-NOT-AUTHORIZED)
        
        (map-set legal-matters matter-id (merge matter {status: new-status}))
        (ok true)
    )
)

(define-public (close-matter (matter-id uint))
    (let
        (
            (matter (unwrap! (map-get? legal-matters matter-id) ERR-MATTER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get attorney matter)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status matter) "open") ERR-INVALID-STATUS)
        
        (map-set legal-matters matter-id (merge matter {
            status: "closed",
            closed-date: (some stacks-block-height)
        }))
        (ok true)
    )
)

(define-public (escalate-priority (matter-id uint))
    (let
        (
            (matter (unwrap! (map-get? legal-matters matter-id) ERR-MATTER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get attorney matter)) ERR-NOT-AUTHORIZED)
        
        (map-set legal-matters matter-id (merge matter {priority: "urgent"}))
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-matter (matter-id uint))
    (map-get? legal-matters matter-id)
)

(define-read-only (get-document (matter-id uint) (document-id uint))
    (map-get? documents {matter-id: matter-id, document-id: document-id})
)

(define-read-only (get-matter-count)
    (var-get matter-counter)
)

