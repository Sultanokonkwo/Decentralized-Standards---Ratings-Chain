(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-RATING (err u101))
(define-constant ERR-ALREADY-RATED (err u102))
(define-constant ERR-NOT-FOUND (err u103))
(define-constant ERR-INVALID-DAO (err u104))
(define-constant ERR-DISPUTE-EXISTS (err u105))
(define-constant ERR-INSUFFICIENT-STAKE (err u106))
(define-constant ERR-DISPUTE-EXPIRED (err u107))

(define-data-var admin principal tx-sender)
(define-data-var next-rating-id uint u1)
(define-data-var next-dao-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var dispute-stake-amount uint u1000000)

(define-map ratings 
    { rating-id: uint }
    {
        target: principal,
        score: uint,
        category: (string-ascii 64),
        issuer: principal,
        timestamp: uint,
        dao-id: uint
    }
)

(define-map rating-daos
    { dao-id: uint }
    {
        name: (string-ascii 64),
        category: (string-ascii 64),
        admin: principal,
        active: bool
    }
)

(define-map entity-ratings
    { target: principal }
    { total-ratings: uint, avg-score: uint }
)

(define-map disputes
    { dispute-id: uint }
    {
        rating-id: uint,
        challenger: principal,
        status: (string-ascii 16),
        stake: uint,
        created-at: uint,
        resolved-at: (optional uint)
    }
)

(define-map dispute-votes
    { dispute-id: uint, voter: principal }
    { vote: bool, stake: uint }
)

(define-map dao-members
    { dao-id: uint, member: principal }
    { active: bool }
)

(define-read-only (get-rating (rating-id uint))
    (map-get? ratings { rating-id: rating-id })
)

(define-read-only (get-dao (dao-id uint))
    (map-get? rating-daos { dao-id: dao-id })
)

(define-read-only (get-entity-rating (target principal))
    (map-get? entity-ratings { target: target })
)

(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-dispute-vote (dispute-id uint) (voter principal))
    (map-get? dispute-votes { dispute-id: dispute-id, voter: voter })
)

(define-read-only (is-dao-member (dao-id uint) (member principal))
    (is-some (map-get? dao-members { dao-id: dao-id, member: member }))
)

(define-public (create-rating-dao (name (string-ascii 64)) (category (string-ascii 64)))
    (let ((dao-id (var-get next-dao-id)))
        (map-set rating-daos
            { dao-id: dao-id }
            {
                name: name,
                category: category,
                admin: tx-sender,
                active: true
            }
        )
        (var-set next-dao-id (+ dao-id u1))
        (ok dao-id)
    )
)

(define-public (issue-rating (target principal) (score uint) (category (string-ascii 64)) (dao-id uint))
    (let (
        (rating-id (var-get next-rating-id))
        (dao (unwrap! (get-dao dao-id) ERR-INVALID-DAO))
        (current-ratings (default-to { total-ratings: u0, avg-score: u0 } 
            (get-entity-rating target)))
    )
        (asserts! (<= score u100) ERR-INVALID-RATING)
        (asserts! (or (is-eq (get admin dao) tx-sender) (is-dao-member dao-id tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set ratings
            { rating-id: rating-id }
            {
                target: target,
                score: score,
                category: category,
                issuer: tx-sender,
                timestamp: burn-block-height,
                dao-id: dao-id
            }
        )
        
        (map-set entity-ratings
            { target: target }
            {
                total-ratings: (+ (get total-ratings current-ratings) u1),
                avg-score: (/ (+ (* (get avg-score current-ratings) 
                                  (get total-ratings current-ratings))
                               score)
                            (+ (get total-ratings current-ratings) u1))
            }
        )
        
        (var-set next-rating-id (+ rating-id u1))
        (ok rating-id)
    )
)

(define-public (deactivate-dao (dao-id uint))
    (let ((dao (unwrap! (get-dao dao-id) ERR-NOT-FOUND)))
        (asserts! (is-eq (get admin dao) tx-sender) ERR-NOT-AUTHORIZED)
        (map-set rating-daos
            { dao-id: dao-id }
            (merge dao { active: false })
        )
        (ok true)
    )
)

(define-public (challenge-rating (rating-id uint))
    (let (
        (dispute-id (var-get next-dispute-id))
        (stake-amount (var-get dispute-stake-amount))
        (rating (unwrap! (get-rating rating-id) ERR-NOT-FOUND))
    )
        (asserts! (is-none (map-get? disputes { dispute-id: dispute-id })) ERR-DISPUTE-EXISTS)
        (asserts! (>= (stx-get-balance tx-sender) stake-amount) ERR-INSUFFICIENT-STAKE)
        
        (unwrap! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)) ERR-INSUFFICIENT-STAKE)
        
        (map-set disputes
            { dispute-id: dispute-id }
            {
                rating-id: rating-id,
                challenger: tx-sender,
                status: "active",
                stake: stake-amount,
                created-at: burn-block-height,
                resolved-at: none
            }
        )
        
        (var-set next-dispute-id (+ dispute-id u1))
        (ok dispute-id)
    )
)

(define-public (vote-on-dispute (dispute-id uint) (support bool))
    (let (
        (stake-amount (var-get dispute-stake-amount))
        (dispute (unwrap! (get-dispute dispute-id) ERR-NOT-FOUND))
        (existing-vote (map-get? dispute-votes { dispute-id: dispute-id, voter: tx-sender }))
    )
        (asserts! (>= (stx-get-balance tx-sender) stake-amount) ERR-INSUFFICIENT-STAKE)
        (asserts! (is-eq (get status dispute) "active") ERR-DISPUTE-EXPIRED)
        (asserts! (is-none existing-vote) ERR-ALREADY-RATED)
        
        (unwrap! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)) ERR-INSUFFICIENT-STAKE)
        
        (map-set dispute-votes
            { dispute-id: dispute-id, voter: tx-sender }
            { vote: support, stake: stake-amount }
        )
        
        (ok true)
    )
)

(define-public (resolve-dispute (dispute-id uint))
    (let (
        (dispute (unwrap! (get-dispute dispute-id) ERR-NOT-FOUND))
        (support-votes u0)
        (against-votes u0)
        (resolution-blocks u144)
    )
        (asserts! (is-eq (get status dispute) "active") ERR-DISPUTE-EXPIRED)
        (asserts! (>= (- burn-block-height (get created-at dispute)) resolution-blocks) ERR-DISPUTE-EXPIRED)

        (map-set disputes
            { dispute-id: dispute-id }
            (merge dispute {
                status: "resolved",
                resolved-at: (some burn-block-height)
            })
        )

        (ok true)
    )
)

(define-public (add-dao-member (dao-id uint) (member principal))
    (let ((dao (unwrap! (get-dao dao-id) ERR-NOT-FOUND)))
        (asserts! (is-eq (get admin dao) tx-sender) ERR-NOT-AUTHORIZED)
        (map-set dao-members { dao-id: dao-id, member: member } { active: true })
        (ok true)
    )
)

(define-public (remove-dao-member (dao-id uint) (member principal))
    (let ((dao (unwrap! (get-dao dao-id) ERR-NOT-FOUND)))
        (asserts! (is-eq (get admin dao) tx-sender) ERR-NOT-AUTHORIZED)
        (map-delete dao-members { dao-id: dao-id, member: member })
        (ok true)
    )
)

(define-private (do-issue-rating (target principal) (score uint) (category (string-ascii 64)) (dao-id uint) (rating-id uint))
    (let (
        (dao (unwrap! (get-dao dao-id) ERR-INVALID-DAO))
        (current-ratings (default-to { total-ratings: u0, avg-score: u0 }
            (get-entity-rating target)))
    )
        (asserts! (<= score u100) ERR-INVALID-RATING)
        (asserts! (or (is-eq (get admin dao) tx-sender) (is-dao-member dao-id tx-sender)) ERR-NOT-AUTHORIZED)

        (map-set ratings
            { rating-id: rating-id }
            {
                target: target,
                score: score,
                category: category,
                issuer: tx-sender,
                timestamp: burn-block-height,
                dao-id: dao-id
            }
        )

        (map-set entity-ratings
            { target: target }
            {
                total-ratings: (+ (get total-ratings current-ratings) u1),
                avg-score: (/ (+ (* (get avg-score current-ratings)
                                  (get total-ratings current-ratings))
                               score)
                            (+ (get total-ratings current-ratings) u1))
            }
        )

        (ok rating-id)
    )
)

(define-public (batch-issue-ratings (ratings-list (list 10 { target: principal, score: uint, category: (string-ascii 64), dao-id: uint })))
    (let ((ids (list)))
        (asserts! (> (len ratings-list) u0) ERR-INVALID-RATING)
        (let ((result (fold process-rating ratings-list ids)))
            (ok result)
        )
    )
)

(define-private (process-rating (rating { target: principal, score: uint, category: (string-ascii 64), dao-id: uint }) (current-ids (list 10 uint)))
    (let (
        (new-id (unwrap-panic (do-issue-rating (get target rating) (get score rating) (get category rating) (get dao-id rating) (var-get next-rating-id))))
    )
        (var-set next-rating-id (+ (var-get next-rating-id) u1))
        current-ids
    )
)
