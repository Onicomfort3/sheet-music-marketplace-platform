
;; title: digital-rights-management
;; version: 1.0.0
;; summary: Digital Rights Management for Sheet Music
;; description: Manages licensing and rights for sheet music assets

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-insufficient-funds (err u105))

;; data maps
(define-map scores
    {score-id: uint}
    {
        composer: principal,
        title: (string-ascii 100),
        price-individual: uint,
        price-ensemble: uint,
        price-education: uint,
        created-at: uint
    }
)

(define-map licenses
    {score-id: uint, licensee: principal}
    {
        license-type: (string-ascii 20),
        purchased-at: uint,
        expires-at: uint,
        active: bool
    }
)

(define-map downloads
    {score-id: uint, licensee: principal}
    {
        download-count: uint,
        last-download: uint
    }
)

;; public functions

;; Register a new score
(define-public (register-score (score-id uint) 
                             (title (string-ascii 100))
                             (price-individual uint)
                             (price-ensemble uint)
                             (price-education uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (get-score score-id)) err-already-exists)
        (asserts! (> price-individual u0) err-invalid-price)
        (asserts! (>= price-ensemble price-individual) err-invalid-price)
        (asserts! (> price-education u0) err-invalid-price)
        (ok (map-set scores
            {score-id: score-id}
            {
                composer: tx-sender,
                title: title,
                price-individual: price-individual,
                price-ensemble: price-ensemble,
                price-education: price-education,
                created-at: u0
            }
        ))
    )
)

;; Purchase a license for a score
(define-public (purchase-license (score-id uint) 
                               (license-type (string-ascii 20)))
    (let (
        (score (unwrap! (get-score score-id) err-not-found))
        (price (get-price-by-type score license-type))
    )
        (asserts! (is-some price) err-invalid-price)
        (asserts! (is-none (get-license score-id tx-sender)) err-already-exists)
        (try! (stx-transfer? (unwrap! price err-invalid-price) tx-sender (get composer score)))
        (ok (map-set licenses
            {score-id: score-id, licensee: tx-sender}
            {
                license-type: license-type,
                purchased-at: u0,
                expires-at: (+ u0 u52560),
                active: true
            }
        ))
    )
)

;; Record a download
(define-public (record-download (score-id uint))
    (let (
        (license (unwrap! (get-license score-id tx-sender) err-unauthorized))
        (current-downloads (default-to 
            {download-count: u0, last-download: u0}
            (map-get? downloads {score-id: score-id, licensee: tx-sender})
        ))
    )
        (asserts! (get active license) err-unauthorized)
        (asserts! (>= (get expires-at license) u0) err-unauthorized)
        (ok (map-set downloads
            {score-id: score-id, licensee: tx-sender}
            {
                download-count: (+ (get download-count current-downloads) u1),
                last-download: u0
            }
        ))
    )
)

;; Deactivate a license
(define-public (deactivate-license (score-id uint) (licensee principal))
    (let (
        (license (unwrap! (get-license score-id licensee) err-not-found))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set licenses
            {score-id: score-id, licensee: licensee}
            (merge license {active: false})
        ))
    )
)

;; read only functions

;; Get score details
(define-read-only (get-score (score-id uint))
    (map-get? scores {score-id: score-id})
)

;; Get license details
(define-read-only (get-license (score-id uint) (licensee principal))
    (map-get? licenses {score-id: score-id, licensee: licensee})
)

;; Get download statistics
(define-read-only (get-download-stats (score-id uint) (licensee principal))
    (map-get? downloads {score-id: score-id, licensee: licensee})
)

;; private functions

;; Get price based on license type
(define-private (get-price-by-type (score {composer: principal,
                                         title: (string-ascii 100),
                                         price-individual: uint,
                                         price-ensemble: uint,
                                         price-education: uint,
                                         created-at: uint})
                                  (license-type (string-ascii 20)))
    (if (is-eq license-type "individual")
        (some (get price-individual score))
        (if (is-eq license-type "ensemble")
            (some (get price-ensemble score))
            (if (is-eq license-type "education")
                (some (get price-education score))
                none
            )
        )
    )
)

