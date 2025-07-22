(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-RATING (err u101))
(define-constant ERR-ALREADY-RATED (err u102))
(define-constant ERR-NOT-FOUND (err u103))
(define-constant ERR-INVALID-DAO (err u104))

(define-data-var admin principal tx-sender)
(define-data-var next-rating-id uint u1)
(define-data-var next-dao-id uint u1)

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

(define-read-only (get-rating (rating-id uint))
    (map-get? ratings { rating-id: rating-id })
)

(define-read-only (get-dao (dao-id uint))
    (map-get? rating-daos { dao-id: dao-id })
)

(define-read-only (get-entity-rating (target principal))
    (map-get? entity-ratings { target: target })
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
        (asserts! (is-eq (get admin dao) tx-sender) ERR-NOT-AUTHORIZED)
        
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