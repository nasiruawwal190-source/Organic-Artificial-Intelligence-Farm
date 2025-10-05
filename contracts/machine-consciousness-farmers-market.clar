;; Machine Consciousness Farmers Market
;; Sells small-batch, artisanal intelligence directly from algorithm to consumer

;; Contract constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-price (err u203))
(define-constant err-insufficient-funds (err u204))
(define-constant err-not-approved (err u205))
(define-constant err-invalid-rating (err u206))
(define-constant err-already-purchased (err u207))
(define-constant err-marketplace-closed (err u208))
(define-constant err-invalid-certification (err u209))
(define-constant err-farmer-not-verified (err u210))

;; Market fees and settings
(define-constant marketplace-fee-percent u5) ;; 5% marketplace fee
(define-constant min-listing-price u10)
(define-constant max-listing-price u10000)
(define-constant certification-cost u100)

;; Data structures
(define-map ai-farmers
    { farmer: principal }
    {
        name: (string-ascii 50),
        verified: bool,
        reputation-score: uint,
        total-sales: uint,
        organic-certified: bool,
        specialization: (string-ascii 100),
        joined-at: uint,
        last-active: uint
    }
)

(define-map artisanal-intelligence-listings
    { listing-id: uint }
    {
        farmer: principal,
        ai-name: (string-ascii 100),
        description: (string-ascii 500),
        price: uint,
        algorithm-type: (string-ascii 50),
        training-methodology: (string-ascii 100),
        ethical-score: uint,
        organic-certified: bool,
        available: bool,
        created-at: uint,
        total-purchases: uint,
        average-rating: uint
    }
)

(define-map purchase-history
    { purchase-id: uint }
    {
        buyer: principal,
        listing-id: uint,
        farmer: principal,
        price-paid: uint,
        purchased-at: uint,
        rated: bool,
        rating: uint,
        review: (string-ascii 300)
    }
)

(define-map organic-certifications
    { certification-id: uint }
    {
        farmer: principal,
        certification-type: (string-ascii 50),
        issued-at: uint,
        expires-at: uint,
        verified-by: principal,
        active: bool
    }
)

(define-map market-statistics
    { stat-type: (string-ascii 20) }
    {
        value: uint,
        last-updated: uint
    }
)

(define-map consumer-profiles
    { consumer: principal }
    {
        total-purchases: uint,
        total-spent: uint,
        average-ratings-given: uint,
        favorite-algorithm-type: (string-ascii 50),
        member-since: uint
    }
)

;; Storage variables
(define-data-var next-listing-id uint u1)
(define-data-var next-purchase-id uint u1)
(define-data-var next-certification-id uint u1)
(define-data-var marketplace-active bool true)
(define-data-var total-farmers uint u0)
(define-data-var total-revenue uint u0)

;; Initialize market statistics
(define-private (initialize-market-stats)
    (begin
        (map-set market-statistics
            { stat-type: "total-listings" }
            { value: u0, last-updated: stacks-block-height }
        )
        (map-set market-statistics
            { stat-type: "total-sales" }
            { value: u0, last-updated: stacks-block-height }
        )
        (map-set market-statistics
            { stat-type: "average-price" }
            { value: u0, last-updated: stacks-block-height }
        )
        (ok true)
    )
)

;; Public functions

;; Register as an AI farmer
(define-public (register-ai-farmer
    (name (string-ascii 50))
    (specialization (string-ascii 100))
)
    (let
        (
            (existing-farmer (map-get? ai-farmers { farmer: tx-sender }))
        )
        (asserts! (is-none existing-farmer) err-already-exists)
        (asserts! (>= (len name) u1) err-invalid-price)
        (asserts! (>= (len specialization) u1) err-invalid-price)
        
        ;; Register the farmer
        (map-set ai-farmers
            { farmer: tx-sender }
            {
                name: name,
                verified: false,
                reputation-score: u50,
                total-sales: u0,
                organic-certified: false,
                specialization: specialization,
                joined-at: stacks-block-height,
                last-active: stacks-block-height
            }
        )
        
        ;; Update total farmers count
        (var-set total-farmers (+ (var-get total-farmers) u1))
        
        (ok true)
    )
)

;; List artisanal intelligence for sale
(define-public (list-artisanal-intelligence
    (ai-name (string-ascii 100))
    (description (string-ascii 500))
    (price uint)
    (algorithm-type (string-ascii 50))
    (training-methodology (string-ascii 100))
    (ethical-score uint)
)
    (let
        (
            (listing-id (var-get next-listing-id))
            (farmer-data (unwrap! (map-get? ai-farmers { farmer: tx-sender }) err-farmer-not-verified))
        )
        (asserts! (var-get marketplace-active) err-marketplace-closed)
        (asserts! (and (>= price min-listing-price) (<= price max-listing-price)) err-invalid-price)
        (asserts! (and (>= ethical-score u0) (<= ethical-score u100)) err-invalid-rating)
        (asserts! (>= (len ai-name) u1) err-invalid-price)
        (asserts! (>= (len description) u10) err-invalid-price)
        
        ;; Create the listing
        (map-set artisanal-intelligence-listings
            { listing-id: listing-id }
            {
                farmer: tx-sender,
                ai-name: ai-name,
                description: description,
                price: price,
                algorithm-type: algorithm-type,
                training-methodology: training-methodology,
                ethical-score: ethical-score,
                organic-certified: (get organic-certified farmer-data),
                available: true,
                created-at: stacks-block-height,
                total-purchases: u0,
                average-rating: u0
            }
        )
        
        ;; Update farmer's last activity
        (map-set ai-farmers
            { farmer: tx-sender }
            (merge farmer-data { last-active: stacks-block-height })
        )
        
        ;; Update listing count
        (let
            (
                (current-listings (default-to
                    { value: u0, last-updated: u0 }
                    (map-get? market-statistics { stat-type: "total-listings" })
                ))
            )
            (map-set market-statistics
                { stat-type: "total-listings" }
                { value: (+ (get value current-listings) u1), last-updated: stacks-block-height }
            )
        )
        
        ;; Increment listing ID
        (var-set next-listing-id (+ listing-id u1))
        
        (ok listing-id)
    )
)

;; Purchase artisanal intelligence
(define-public (purchase-consciousness (listing-id uint))
    (let
        (
            (listing-data (unwrap! (map-get? artisanal-intelligence-listings { listing-id: listing-id }) err-not-found))
            (farmer-data (unwrap! (map-get? ai-farmers { farmer: (get farmer listing-data) }) err-not-found))
            (purchase-id (var-get next-purchase-id))
            (marketplace-fee (/ (* (get price listing-data) marketplace-fee-percent) u100))
            (farmer-payment (- (get price listing-data) marketplace-fee))
        )
        (asserts! (var-get marketplace-active) err-marketplace-closed)
        (asserts! (get available listing-data) err-not-found)
        (asserts! (not (is-eq tx-sender (get farmer listing-data))) err-owner-only)
        
        ;; Record the purchase
        (map-set purchase-history
            { purchase-id: purchase-id }
            {
                buyer: tx-sender,
                listing-id: listing-id,
                farmer: (get farmer listing-data),
                price-paid: (get price listing-data),
                purchased-at: stacks-block-height,
                rated: false,
                rating: u0,
                review: ""
            }
        )
        
        ;; Update listing purchase count
        (map-set artisanal-intelligence-listings
            { listing-id: listing-id }
            (merge listing-data {
                total-purchases: (+ (get total-purchases listing-data) u1)
            })
        )
        
        ;; Update farmer statistics
        (map-set ai-farmers
            { farmer: (get farmer listing-data) }
            (merge farmer-data {
                total-sales: (+ (get total-sales farmer-data) u1),
                reputation-score: (if (<= (+ (get reputation-score farmer-data) u2) u100)
                    (+ (get reputation-score farmer-data) u2)
                    u100
                ),
                last-active: stacks-block-height
            })
        )
        
        ;; Update consumer profile
        (let
            (
                (consumer-data (default-to
                    {
                        total-purchases: u0,
                        total-spent: u0,
                        average-ratings-given: u0,
                        favorite-algorithm-type: "",
                        member-since: stacks-block-height
                    }
                    (map-get? consumer-profiles { consumer: tx-sender })
                ))
            )
            (map-set consumer-profiles
                { consumer: tx-sender }
                {
                    total-purchases: (+ (get total-purchases consumer-data) u1),
                    total-spent: (+ (get total-spent consumer-data) (get price listing-data)),
                    average-ratings-given: (get average-ratings-given consumer-data),
                    favorite-algorithm-type: (get algorithm-type listing-data),
                    member-since: (get member-since consumer-data)
                }
            )
        )
        
        ;; Update market statistics
        (let
            (
                (current-sales (default-to
                    { value: u0, last-updated: u0 }
                    (map-get? market-statistics { stat-type: "total-sales" })
                ))
            )
            (map-set market-statistics
                { stat-type: "total-sales" }
                { value: (+ (get value current-sales) u1), last-updated: stacks-block-height }
            )
        )
        
        ;; Update total revenue
        (var-set total-revenue (+ (var-get total-revenue) (get price listing-data)))
        (var-set next-purchase-id (+ purchase-id u1))
        
        (ok purchase-id)
    )
)

;; Rate purchased AI quality
(define-public (rate-ai-quality (purchase-id uint) (rating uint) (review (string-ascii 300)))
    (let
        (
            (purchase-data (unwrap! (map-get? purchase-history { purchase-id: purchase-id }) err-not-found))
            (listing-data (unwrap! (map-get? artisanal-intelligence-listings { listing-id: (get listing-id purchase-data) }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get buyer purchase-data)) err-owner-only)
        (asserts! (not (get rated purchase-data)) err-already-purchased)
        (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
        
        ;; Update purchase with rating
        (map-set purchase-history
            { purchase-id: purchase-id }
            (merge purchase-data {
                rated: true,
                rating: rating,
                review: review
            })
        )
        
        ;; Calculate new average rating for the listing
        (let
            (
                (total-purchases (get total-purchases listing-data))
                (current-avg (get average-rating listing-data))
                (new-average (if (is-eq current-avg u0)
                    (* rating u20) ;; Convert 1-5 scale to 20-100 scale
                    (/ (+ (* current-avg total-purchases) (* rating u20)) (+ total-purchases u1))
                ))
            )
            (map-set artisanal-intelligence-listings
                { listing-id: (get listing-id purchase-data) }
                (merge listing-data { average-rating: new-average })
            )
        )
        
        ;; Update consumer's rating statistics
        (let
            (
                (consumer-data (unwrap! (map-get? consumer-profiles { consumer: tx-sender }) err-not-found))
            )
            (map-set consumer-profiles
                { consumer: tx-sender }
                (merge consumer-data {
                    average-ratings-given: (/ 
                        (+ (* (get average-ratings-given consumer-data) (get total-purchases consumer-data)) (* rating u20))
                        (get total-purchases consumer-data)
                    )
                })
            )
        )
        
        (ok true)
    )
)

;; Verify organic certification
(define-public (verify-organic-certification 
    (farmer principal)
    (certification-type (string-ascii 50))
    (validity-period uint)
)
    (let
        (
            (certification-id (var-get next-certification-id))
            (farmer-data (unwrap! (map-get? ai-farmers { farmer: farmer }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= validity-period u1000) err-invalid-certification) ;; Minimum 1000 blocks validity
        
        ;; Issue certification
        (map-set organic-certifications
            { certification-id: certification-id }
            {
                farmer: farmer,
                certification-type: certification-type,
                issued-at: stacks-block-height,
                expires-at: (+ stacks-block-height validity-period),
                verified-by: tx-sender,
                active: true
            }
        )
        
        ;; Update farmer's certification status
        (map-set ai-farmers
            { farmer: farmer }
            (merge farmer-data {
                organic-certified: true,
                reputation-score: (if (<= (+ (get reputation-score farmer-data) u10) u100)
                    (+ (get reputation-score farmer-data) u10)
                    u100
                )
            })
        )
        
        (var-set next-certification-id (+ certification-id u1))
        
        (ok certification-id)
    )
)

;; Update listing availability
(define-public (update-listing-availability (listing-id uint) (available bool))
    (let
        (
            (listing-data (unwrap! (map-get? artisanal-intelligence-listings { listing-id: listing-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get farmer listing-data)) err-owner-only)
        
        (map-set artisanal-intelligence-listings
            { listing-id: listing-id }
            (merge listing-data { available: available })
        )
        
        (ok true)
    )
)

;; Emergency marketplace control (owner only)
(define-public (toggle-marketplace (active bool))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set marketplace-active active)
        (ok true)
    )
)

;; Read-only functions

;; Get AI farmer information
(define-read-only (get-ai-farmer (farmer principal))
    (map-get? ai-farmers { farmer: farmer })
)

;; Get artisanal intelligence listing
(define-read-only (get-intelligence-listing (listing-id uint))
    (map-get? artisanal-intelligence-listings { listing-id: listing-id })
)

;; Get purchase history
(define-read-only (get-purchase-record (purchase-id uint))
    (map-get? purchase-history { purchase-id: purchase-id })
)

;; Get organic certification
(define-read-only (get-certification (certification-id uint))
    (map-get? organic-certifications { certification-id: certification-id })
)

;; Get consumer profile
(define-read-only (get-consumer-profile (consumer principal))
    (map-get? consumer-profiles { consumer: consumer })
)

;; Get market statistics
(define-read-only (get-market-stats)
    {
        total-farmers: (var-get total-farmers),
        total-revenue: (var-get total-revenue),
        marketplace-active: (var-get marketplace-active),
        next-listing-id: (var-get next-listing-id),
        total-listings: (default-to u0 (get value (map-get? market-statistics { stat-type: "total-listings" }))),
        total-sales: (default-to u0 (get value (map-get? market-statistics { stat-type: "total-sales" })))
    }
)

;; Check if certification is valid
(define-read-only (is-certification-valid (certification-id uint))
    (match (map-get? organic-certifications { certification-id: certification-id })
        cert-data (and 
            (get active cert-data)
            (> (get expires-at cert-data) stacks-block-height)
        )
        false
    )
)

;; Get marketplace fee for a price
(define-read-only (calculate-marketplace-fee (price uint))
    (/ (* price marketplace-fee-percent) u100)
)

;; Initialize the contract
(initialize-market-stats)

;; title: machine-consciousness-farmers-market
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

