(define-map supply-chain-items
    { id: uint }
    {
        product-name: (string-ascii 200),
        batch-number: (string-ascii 100),
        origin: (string-ascii 200),
        producer: principal,
        production-date: uint,
        expiry-date: uint,
        status: (string-ascii 20),
        current-holder: principal
    }
)

(define-map tracking-events
    { item-id: uint, event-id: uint }
    {
        event-type: (string-ascii 50),
        location: (string-ascii 200),
        timestamp: uint,
        handler: principal,
        temperature: (optional uint),
        notes: (string-ascii 300)
    }
)

(define-map verification-records
    { item-id: uint, verification-id: uint }
    {
        inspector: principal,
        inspection-date: uint,
        compliance-status: bool,
        certification-type: (string-ascii 100),
        findings: (string-ascii 400),
        valid-until: uint
    }
)

(define-map recall-alerts
    { recall-id: uint }
    {
        affected-items: (string-ascii 500),
        reason: (string-ascii 300),
        severity-level: uint,
        issued-by: principal,
        issue-date: uint,
        status: (string-ascii 20)
    }
)

(define-data-var next-item-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var next-verification-id uint u1)
(define-data-var next-recall-id uint u1)

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ITEM_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_EXPIRED_ITEM (err u103))

(define-public (register-food-item (product-name (string-ascii 200)) (batch-number (string-ascii 100)) (origin (string-ascii 200)) (production-date uint) (expiry-date uint))
    (let ((item-id (var-get next-item-id)))
        (map-set supply-chain-items
            { id: item-id }
            {
                product-name: product-name,
                batch-number: batch-number,
                origin: origin,
                producer: tx-sender,
                production-date: production-date,
                expiry-date: expiry-date,
                status: "produced",
                current-holder: tx-sender
            }
        )
        (var-set next-item-id (+ item-id u1))
        (ok item-id)
    )
)

(define-public (transfer-custody (item-id uint) (new-holder principal) (location (string-ascii 200)) (notes (string-ascii 300)))
    (match (map-get? supply-chain-items { id: item-id })
        item
            (if (is-eq (get current-holder item) tx-sender)
                (let ((event-id (var-get next-event-id)))
                    (map-set supply-chain-items
                        { id: item-id }
                        (merge item { current-holder: new-holder, status: "in-transit" })
                    )
                    (map-set tracking-events
                        { item-id: item-id, event-id: event-id }
                        {
                            event-type: "transfer",
                            location: location,
                            timestamp: u0,
                            handler: tx-sender,
                            temperature: none,
                            notes: notes
                        }
                    )
                    (var-set next-event-id (+ event-id u1))
                    (ok event-id)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ITEM_NOT_FOUND
    )
)

(define-public (record-tracking-event (item-id uint) (event-type (string-ascii 50)) (location (string-ascii 200)) (temperature (optional uint)) (notes (string-ascii 300)))
    (match (map-get? supply-chain-items { id: item-id })
        item
            (if (is-eq (get current-holder item) tx-sender)
                (let ((event-id (var-get next-event-id)))
                    (map-set tracking-events
                        { item-id: item-id, event-id: event-id }
                        {
                            event-type: event-type,
                            location: location,
                            timestamp: u0,
                            handler: tx-sender,
                            temperature: temperature,
                            notes: notes
                        }
                    )
                    (var-set next-event-id (+ event-id u1))
                    (ok event-id)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ITEM_NOT_FOUND
    )
)

(define-public (verify-compliance (item-id uint) (compliance-status bool) (certification-type (string-ascii 100)) (findings (string-ascii 400)) (valid-until uint))
    (match (map-get? supply-chain-items { id: item-id })
        item
            (let ((verification-id (var-get next-verification-id)))
                (map-set verification-records
                    { item-id: item-id, verification-id: verification-id }
                    {
                        inspector: tx-sender,
                        inspection-date: u0,
                        compliance-status: compliance-status,
                        certification-type: certification-type,
                        findings: findings,
                        valid-until: valid-until
                    }
                )
                (var-set next-verification-id (+ verification-id u1))
                (ok verification-id)
            )
        ERR_ITEM_NOT_FOUND
    )
)

(define-public (issue-recall (affected-items (string-ascii 500)) (reason (string-ascii 300)) (severity-level uint))
    (let ((recall-id (var-get next-recall-id)))
        (map-set recall-alerts
            { recall-id: recall-id }
            {
                affected-items: affected-items,
                reason: reason,
                severity-level: severity-level,
                issued-by: tx-sender,
                issue-date: u0,
                status: "active"
            }
        )
        (var-set next-recall-id (+ recall-id u1))
        (ok recall-id)
    )
)

(define-read-only (get-food-item (id uint))
    (map-get? supply-chain-items { id: id })
)

(define-read-only (get-tracking-event (item-id uint) (event-id uint))
    (map-get? tracking-events { item-id: item-id, event-id: event-id })
)

(define-read-only (get-verification-record (item-id uint) (verification-id uint))
    (map-get? verification-records { item-id: item-id, verification-id: verification-id })
)

(define-read-only (get-recall-alert (recall-id uint))
    (map-get? recall-alerts { recall-id: recall-id })
)

