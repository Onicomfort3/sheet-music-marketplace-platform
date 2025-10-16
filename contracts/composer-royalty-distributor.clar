
;; title: composer-royalty-distributor
;; version: 1.0.0
;; summary: Composer Royalty Distribution System
;; description: Manages royalty distribution and revenue sharing for composers

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-share (err u103))
(define-constant err-insufficient-balance (err u104))

;; data maps
(define-map composer-balances
    {composer: principal}
    {
        balance: uint,
        total-earned: uint,
        last-payout: uint
    }
)

(define-map composition-shares
    {composition-id: uint}
    {
        primary-composer: principal,
        share-percentage: uint,
        total-revenue: uint,
        created-at: uint
    }
)

(define-map revenue-records
    {composition-id: uint, block: uint}
    {
        amount: uint,
        license-type: (string-ascii 20),
        timestamp: uint
    }
)

;; public functions

;; Register a new composition with revenue sharing
(define-public (register-composition 
    (composition-id uint)
    (share-percentage uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (get-composition composition-id)) err-already-exists)
        (asserts! (<= share-percentage u100) err-invalid-share)
        (ok (map-set composition-shares
            {composition-id: composition-id}
            {
                primary-composer: tx-sender,
                share-percentage: share-percentage,
                total-revenue: u0,
                created-at: u0
            }
        ))
    )
)

;; Record revenue for a composition
(define-public (record-revenue 
    (composition-id uint)
    (amount uint)
    (license-type (string-ascii 20)))
    (let (
        (composition (unwrap! (get-composition composition-id) err-not-found))
        (composer-share (/ (* amount (get share-percentage composition)) u100))
    )
        (begin
            (update-composer-balance (get primary-composer composition) composer-share)
            (map-set revenue-records
                {composition-id: composition-id, block: u0}
                {
                    amount: amount,
                    license-type: license-type,
                    timestamp: u0
                }
            )
            (map-set composition-shares
                {composition-id: composition-id}
                (merge composition 
                    {total-revenue: (+ (get total-revenue composition) amount)}
                )
            )
            (ok true)
        )
    )
)

;; Request payout of earned royalties
(define-public (request-payout (amount uint))
    (let (
        (balance (get-composer-balance tx-sender))
    )
        (asserts! (>= (get balance balance) amount) err-insufficient-balance)
        (try! (stx-transfer? amount contract-owner tx-sender))
        (ok (map-set composer-balances
            {composer: tx-sender}
            (merge balance {
                balance: (- (get balance balance) amount),
                last-payout: u0
            })
        ))
    )
)

;; read only functions

;; Get composition details
(define-read-only (get-composition (composition-id uint))
    (map-get? composition-shares {composition-id: composition-id})
)

;; Get composer balance
(define-read-only (get-composer-balance (composer principal))
    (default-to
        {balance: u0, total-earned: u0, last-payout: u0}
        (map-get? composer-balances {composer: composer})
    )
)

;; Get revenue record
(define-read-only (get-revenue-record (composition-id uint) (block uint))
    (map-get? revenue-records {composition-id: composition-id, block: block})
)

;; private functions

;; Update composer balance
(define-private (update-composer-balance (composer principal) (amount uint))
    (let (
        (current-balance (get-composer-balance composer))
    )
        (map-set composer-balances
            {composer: composer}
            {
                balance: (+ (get balance current-balance) amount),
                total-earned: (+ (get total-earned current-balance) amount),
                last-payout: (get last-payout current-balance)
            }
        )
    )
)

