;; ticket-minter
;; Issues unique, non-counterfeitable event tickets
;; Prevents scalping while enabling legitimate transfers with transparent pricing

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-event (err u102))
(define-constant err-event-not-found (err u103))
(define-constant err-ticket-not-found (err u104))
(define-constant err-tickets-sold-out (err u105))
(define-constant err-sale-not-active (err u106))
(define-constant err-invalid-price (err u107))
(define-constant err-transfer-not-allowed (err u108))
(define-constant err-scalping-detected (err u109))
(define-constant err-ticket-used (err u110))
(define-constant max-resale-multiplier u150) ;; max 50% markup
(define-constant platform-fee-bps u250) ;; 2.5% platform fee

;; ticket status codes
(define-constant ticket-valid u1)
(define-constant ticket-transferred u2)
(define-constant ticket-used u3)
(define-constant ticket-cancelled u4)

;; data maps and vars
(define-map events 
    uint 
    {
        name: (string-ascii 64),
        description: (string-ascii 256),
        venue: (string-ascii 128),
        event-date: uint,
        organizer: principal,
        total-capacity: uint,
        tickets-sold: uint,
        base-price: uint,
        sale-start: uint,
        sale-end: uint,
        transfer-enabled: bool,
        verified-event: bool,
        active: bool
    }
)

(define-map tickets 
    uint 
    {
        event-id: uint,
        owner: principal,
        original-price: uint,
        current-price: uint,
        seat-section: (string-ascii 16),
        seat-number: uint,
        purchase-date: uint,
        status: uint,
        transfer-count: uint,
        qr-hash: (buff 32),
        metadata: (string-ascii 128)
    }
)

(define-map event-organizers 
    principal 
    {
        active: bool,
        verified: bool,
        events-created: uint,
        total-revenue: uint,
        reputation-score: uint,
        joined-at: uint
    }
)

(define-map ticket-transfers 
    { ticket-id: uint, transfer-id: uint }
    {
        from-owner: principal,
        to-owner: principal,
        transfer-price: uint,
        transfer-date: uint,
        platform-fee: uint,
        approved: bool,
        completed: bool
    }
)

(define-map verified-buyers 
    principal 
    {
        verified: bool,
        verification-date: uint,
        tickets-purchased: uint,
        total-spent: uint,
        scalping-flags: uint
    }
)

(define-map price-tiers 
    { event-id: uint, tier-id: uint }
    {
        tier-name: (string-ascii 32),
        price: uint,
        capacity: uint,
        sold: uint,
        sale-start: uint,
        benefits: (string-ascii 128)
    }
)

(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var next-transfer-id uint u1)
(define-data-var total-events uint u0)
(define-data-var total-tickets-sold uint u0)
(define-data-var total-platform-revenue uint u0)
(define-data-var anti-scalping-enabled bool true)

;; Initialize contract owner as first verified organizer
(map-set event-organizers contract-owner {
    active: true,
    verified: true,
    events-created: u0,
    total-revenue: u0,
    reputation-score: u100,
    joined-at: stacks-block-height
})

;; private functions
(define-private (is-authorized-organizer (user principal))
    (match (map-get? event-organizers user)
        organizer-data (and (get active organizer-data) (get verified organizer-data))
        false
    )
)

(define-private (increment-event-id)
    (let ((current-id (var-get next-event-id)))
        (var-set next-event-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-ticket-id)
    (let ((current-id (var-get next-ticket-id)))
        (var-set next-ticket-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-transfer-id)
    (let ((current-id (var-get next-transfer-id)))
        (var-set next-transfer-id (+ current-id u1))
        current-id
    )
)

(define-private (generate-qr-hash (ticket-id uint) (event-id uint) (owner principal))
    (sha256 (concat 
        (unwrap-panic (to-consensus-buff? ticket-id))
        (concat 
            (unwrap-panic (to-consensus-buff? event-id))
            (concat
                (unwrap-panic (to-consensus-buff? owner))
                (unwrap-panic (to-consensus-buff? stacks-block-height))
            )
        )
    ))
)

(define-private (calculate-platform-fee (price uint))
    (/ (* price platform-fee-bps) u10000)
)

(define-private (is-sale-active (sale-start uint) (sale-end uint) (current-block uint))
    (and (>= current-block sale-start) (<= current-block sale-end))
)

(define-private (check-scalping-risk (buyer principal) (purchase-price uint) (base-price uint))
    (if (var-get anti-scalping-enabled)
        (let ((buyer-data (default-to 
                           { verified: false, verification-date: u0, tickets-purchased: u0, total-spent: u0, scalping-flags: u0 }
                           (map-get? verified-buyers buyer)))
              (price-multiplier (/ (* purchase-price u100) base-price)))
            (and 
                (<= price-multiplier max-resale-multiplier)
                (< (get scalping-flags buyer-data) u3)
            )
        )
        true
    )
)

;; public functions
(define-public (register-event-organizer (new-organizer principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set event-organizers new-organizer {
            active: true,
            verified: false,
            events-created: u0,
            total-revenue: u0,
            reputation-score: u50,
            joined-at: stacks-block-height
        })
        (ok true)
    )
)

(define-public (verify-organizer (organizer principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? event-organizers organizer)
            organizer-data (begin
                (map-set event-organizers organizer 
                    (merge organizer-data { verified: true, reputation-score: u80 })
                )
                (ok true)
            )
            (err u404)
        )
    )
)

(define-public (create-event 
    (name (string-ascii 64))
    (description (string-ascii 256))
    (venue (string-ascii 128))
    (event-date uint)
    (capacity uint)
    (base-price uint)
    (sale-start uint)
    (sale-end uint)
    (transfer-enabled bool))
    (let ((event-id (increment-event-id)))
        (asserts! (is-authorized-organizer tx-sender) err-not-authorized)
        (asserts! (> capacity u0) err-invalid-event)
        (asserts! (> base-price u0) err-invalid-price)
        (asserts! (> event-date stacks-block-height) err-invalid-event)
        (asserts! (> sale-end sale-start) err-invalid-event)
        
        (map-set events event-id {
            name: name,
            description: description,
            venue: venue,
            event-date: event-date,
            organizer: tx-sender,
            total-capacity: capacity,
            tickets-sold: u0,
            base-price: base-price,
            sale-start: sale-start,
            sale-end: sale-end,
            transfer-enabled: transfer-enabled,
            verified-event: false,
            active: true
        })
        
        (var-set total-events (+ (var-get total-events) u1))
        
        (let ((organizer-data (unwrap-panic (map-get? event-organizers tx-sender))))
            (map-set event-organizers tx-sender 
                (merge organizer-data {
                    events-created: (+ (get events-created organizer-data) u1)
                })
            )
        )
        
        (ok event-id)
    )
)

(define-public (mint-ticket 
    (event-id uint)
    (buyer principal)
    (seat-section (string-ascii 16))
    (seat-number uint)
    (tier-price uint)
    (metadata (string-ascii 128)))
    (let ((ticket-id (increment-ticket-id)))
        (match (map-get? events event-id)
            event-data (begin
                (asserts! (is-eq tx-sender (get organizer event-data)) err-not-authorized)
                (asserts! (get active event-data) err-invalid-event)
                (asserts! (< (get tickets-sold event-data) (get total-capacity event-data)) err-tickets-sold-out)
                (asserts! (is-sale-active (get sale-start event-data) (get sale-end event-data) stacks-block-height) err-sale-not-active)
                (asserts! (>= tier-price (get base-price event-data)) err-invalid-price)
                
                (let ((qr-hash (generate-qr-hash ticket-id event-id buyer))
                      (platform-fee (calculate-platform-fee tier-price)))
                    
                    (map-set tickets ticket-id {
                        event-id: event-id,
                        owner: buyer,
                        original-price: tier-price,
                        current-price: tier-price,
                        seat-section: seat-section,
                        seat-number: seat-number,
                        purchase-date: stacks-block-height,
                        status: ticket-valid,
                        transfer-count: u0,
                        qr-hash: qr-hash,
                        metadata: metadata
                    })
                    
                    (map-set events event-id 
                        (merge event-data {
                            tickets-sold: (+ (get tickets-sold event-data) u1)
                        })
                    )
                    
                    (var-set total-tickets-sold (+ (var-get total-tickets-sold) u1))
                    (var-set total-platform-revenue (+ (var-get total-platform-revenue) platform-fee))
                    
                    (let ((buyer-data (default-to 
                                       { verified: false, verification-date: u0, tickets-purchased: u0, total-spent: u0, scalping-flags: u0 }
                                       (map-get? verified-buyers buyer))))
                        (map-set verified-buyers buyer 
                            (merge buyer-data {
                                tickets-purchased: (+ (get tickets-purchased buyer-data) u1),
                                total-spent: (+ (get total-spent buyer-data) tier-price)
                            })
                        )
                    )
                    
                    (let ((organizer-data (unwrap-panic (map-get? event-organizers tx-sender))))
                        (map-set event-organizers tx-sender 
                            (merge organizer-data {
                                total-revenue: (+ (get total-revenue organizer-data) (- tier-price platform-fee))
                            })
                        )
                    )
                    
                    (ok { ticket-id: ticket-id, qr-hash: qr-hash, platform-fee: platform-fee })
                )
            )
            err-event-not-found
        )
    )
)

(define-public (initiate-ticket-transfer (ticket-id uint) (new-owner principal) (transfer-price uint))
    (let ((transfer-id (increment-transfer-id)))
        (match (map-get? tickets ticket-id)
            ticket-data (begin
                (asserts! (is-eq tx-sender (get owner ticket-data)) err-not-authorized)
                (asserts! (is-eq (get status ticket-data) ticket-valid) err-ticket-used)
                
                (match (map-get? events (get event-id ticket-data))
                    event-data (begin
                        (asserts! (get transfer-enabled event-data) err-transfer-not-allowed)
                        (asserts! (check-scalping-risk new-owner transfer-price (get base-price event-data)) err-scalping-detected)
                        
                        (let ((platform-fee (calculate-platform-fee transfer-price)))
                            (map-set ticket-transfers { ticket-id: ticket-id, transfer-id: transfer-id } {
                                from-owner: tx-sender,
                                to-owner: new-owner,
                                transfer-price: transfer-price,
                                transfer-date: stacks-block-height,
                                platform-fee: platform-fee,
                                approved: false,
                                completed: false
                            })
                            (ok transfer-id)
                        )
                    )
                    err-event-not-found
                )
            )
            err-ticket-not-found
        )
    )
)

(define-public (complete-ticket-transfer (ticket-id uint) (transfer-id uint))
    (begin
        (match (map-get? ticket-transfers { ticket-id: ticket-id, transfer-id: transfer-id })
            transfer-data (begin
                (asserts! (is-eq tx-sender (get to-owner transfer-data)) err-not-authorized)
                (asserts! (not (get completed transfer-data)) err-transfer-not-allowed)
                
                (map-set ticket-transfers { ticket-id: ticket-id, transfer-id: transfer-id }
                    (merge transfer-data { approved: true, completed: true })
                )
                
                (match (map-get? tickets ticket-id)
                    ticket-data (begin
                        (let ((new-qr-hash (generate-qr-hash ticket-id (get event-id ticket-data) tx-sender)))
                            (map-set tickets ticket-id 
                                (merge ticket-data {
                                    owner: tx-sender,
                                    current-price: (get transfer-price transfer-data),
                                    status: ticket-transferred,
                                    transfer-count: (+ (get transfer-count ticket-data) u1),
                                    qr-hash: new-qr-hash
                                })
                            )
                        )
                        (var-set total-platform-revenue (+ (var-get total-platform-revenue) (get platform-fee transfer-data)))
                        (ok true)
                    )
                    err-ticket-not-found
                )
            )
            err-transfer-not-allowed
        )
    )
)

(define-public (use-ticket (ticket-id uint) (entry-verification (buff 32)))
    (begin
        (match (map-get? tickets ticket-id)
            ticket-data (begin
                (asserts! (is-eq tx-sender (get owner ticket-data)) err-not-authorized)
                (asserts! (is-eq (get status ticket-data) ticket-valid) err-ticket-used)
                (asserts! (is-eq (get qr-hash ticket-data) entry-verification) err-not-authorized)
                
                (map-set tickets ticket-id 
                    (merge ticket-data { status: ticket-used })
                )
                (ok true)
            )
            err-ticket-not-found
        )
    )
)

(define-public (verify-buyer (buyer principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (let ((buyer-data (default-to 
                           { verified: false, verification-date: u0, tickets-purchased: u0, total-spent: u0, scalping-flags: u0 }
                           (map-get? verified-buyers buyer))))
            (map-set verified-buyers buyer 
                (merge buyer-data {
                    verified: true,
                    verification-date: stacks-block-height
                })
            )
        )
        (ok true)
    )
)

;; read-only functions
(define-read-only (get-event-info (event-id uint))
    (map-get? events event-id)
)

(define-read-only (get-ticket-info (ticket-id uint))
    (map-get? tickets ticket-id)
)

(define-read-only (get-organizer-info (organizer principal))
    (map-get? event-organizers organizer)
)

(define-read-only (get-transfer-info (ticket-id uint) (transfer-id uint))
    (map-get? ticket-transfers { ticket-id: ticket-id, transfer-id: transfer-id })
)

(define-read-only (get-buyer-info (buyer principal))
    (map-get? verified-buyers buyer)
)

(define-read-only (get-price-tier-info (event-id uint) (tier-id uint))
    (map-get? price-tiers { event-id: event-id, tier-id: tier-id })
)

(define-read-only (verify-ticket-authenticity (ticket-id uint) (claimed-hash (buff 32)))
    (match (map-get? tickets ticket-id)
        ticket-data (is-eq (get qr-hash ticket-data) claimed-hash)
        false
    )
)

(define-read-only (get-platform-statistics)
    {
        total-events: (var-get total-events),
        total-tickets-sold: (var-get total-tickets-sold),
        total-platform-revenue: (var-get total-platform-revenue),
        anti-scalping-enabled: (var-get anti-scalping-enabled),
        max-resale-multiplier: max-resale-multiplier,
        platform-fee-bps: platform-fee-bps
    }
)
