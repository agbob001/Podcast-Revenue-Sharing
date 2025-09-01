;; Podcast Revenue Sharing Contract
;; Automatic ad revenue distribution among hosts and contributors

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_PERCENTAGE (err u101))
(define-constant ERR_PARTICIPANT_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_INVALID_AMOUNT (err u104))
(define-constant ERR_PODCAST_NOT_FOUND (err u105))
(define-constant ERR_ALREADY_EXISTS (err u106))
(define-constant ERR_INVALID_PARTICIPANT (err u107))
(define-constant MIN_PERCENTAGE u1)
(define-constant MAX_PERCENTAGE u10000) ;; 100.00% in basis points

;; Data Variables
(define-data-var contract-balance uint u0)
(define-data-var total-podcasts uint u0)

;; Data Maps
(define-map podcasts
    { podcast-id: uint }
    {
        name: (string-ascii 50),
        creator: principal,
        total-participants: uint,
        total-percentage: uint,
        active: bool,
        total-revenue: uint
    }
)

(define-map podcast-participants
    { podcast-id: uint, participant: principal }
    {
        percentage: uint,
        role: (string-ascii 20),
        total-earned: uint,
        active: bool
    }
)

(define-map revenue-distributions
    { podcast-id: uint, distribution-id: uint }
    {
        amount: uint,
        timestamp: uint,
        distributed: bool
    }
)

(define-map user-balances
    { user: principal }
    { balance: uint }
)

;; Read-only functions
(define-read-only (get-podcast (podcast-id uint))
    (map-get? podcasts { podcast-id: podcast-id })
)

(define-read-only (get-participant (podcast-id uint) (participant principal))
    (map-get? podcast-participants { podcast-id: podcast-id, participant: participant })
)

(define-read-only (get-user-balance (user principal))
    (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-contract-balance)
    (var-get contract-balance)
)

(define-read-only (get-total-podcasts)
    (var-get total-podcasts)
)

(define-read-only (calculate-participant-share (amount uint) (percentage uint))
    (/ (* amount percentage) u10000)
)

(define-read-only (is-podcast-creator (podcast-id uint) (user principal))
    (match (get-podcast podcast-id)
        podcast (is-eq (get creator podcast) user)
        false
    )
)

;; Private functions
(define-private (validate-percentage (percentage uint))
    (and (>= percentage MIN_PERCENTAGE) (<= percentage MAX_PERCENTAGE))
)

(define-private (update-user-balance (user principal) (amount uint))
    (let ((current-balance (get-user-balance user)))
        (map-set user-balances
            { user: user }
            { balance: (+ current-balance amount) }
        )
    )
)

(define-private (deduct-user-balance (user principal) (amount uint))
    (let ((current-balance (get-user-balance user)))
        (if (>= current-balance amount)
            (begin
                (map-set user-balances
                    { user: user }
                    { balance: (- current-balance amount) }
                )
                (ok true)
            )
            ERR_INSUFFICIENT_BALANCE
        )
    )
)

;; Public functions
(define-public (create-podcast (name (string-ascii 50)))
    (let ((new-podcast-id (+ (var-get total-podcasts) u1)))
        (map-set podcasts
            { podcast-id: new-podcast-id }
            {
                name: name,
                creator: tx-sender,
                total-participants: u0,
                total-percentage: u0,
                active: true,
                total-revenue: u0
            }
        )
        (var-set total-podcasts new-podcast-id)
        (ok new-podcast-id)
    )
)

(define-public (add-participant 
    (podcast-id uint) 
    (participant principal) 
    (percentage uint) 
    (role (string-ascii 20))
)
    (let (
        (podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND))
        (existing-participant (get-participant podcast-id participant))
    )
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (validate-percentage percentage) ERR_INVALID_PERCENTAGE)
        (asserts! (is-none existing-participant) ERR_ALREADY_EXISTS)
        (asserts! (get active podcast) ERR_PODCAST_NOT_FOUND)
        (asserts! (<= (+ (get total-percentage podcast) percentage) MAX_PERCENTAGE) ERR_INVALID_PERCENTAGE)
        
        (map-set podcast-participants
            { podcast-id: podcast-id, participant: participant }
            {
                percentage: percentage,
                role: role,
                total-earned: u0,
                active: true
            }
        )
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast {
                total-participants: (+ (get total-participants podcast) u1),
                total-percentage: (+ (get total-percentage podcast) percentage)
            })
        )
        (ok true)
    )
)

(define-public (update-participant-percentage 
    (podcast-id uint) 
    (participant principal) 
    (new-percentage uint)
)
    (let (
        (podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND))
        (participant-info (unwrap! (get-participant podcast-id participant) ERR_PARTICIPANT_NOT_FOUND))
        (old-percentage (get percentage participant-info))
        (new-total-percentage (- (+ (get total-percentage podcast) new-percentage) old-percentage))
    )
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (validate-percentage new-percentage) ERR_INVALID_PERCENTAGE)
        (asserts! (<= new-total-percentage MAX_PERCENTAGE) ERR_INVALID_PERCENTAGE)
        (asserts! (get active participant-info) ERR_PARTICIPANT_NOT_FOUND)
        
        (map-set podcast-participants
            { podcast-id: podcast-id, participant: participant }
            (merge participant-info { percentage: new-percentage })
        )
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { total-percentage: new-total-percentage })
        )
        (ok true)
    )
)

(define-public (remove-participant (podcast-id uint) (participant principal))
    (let (
        (podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND))
        (participant-info (unwrap! (get-participant podcast-id participant) ERR_PARTICIPANT_NOT_FOUND))
    )
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (get active participant-info) ERR_PARTICIPANT_NOT_FOUND)
        
        (map-set podcast-participants
            { podcast-id: podcast-id, participant: participant }
            (merge participant-info { active: false })
        )
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast {
                total-participants: (- (get total-participants podcast) u1),
                total-percentage: (- (get total-percentage podcast) (get percentage participant-info))
            })
        )
        (ok true)
    )
)

(define-public (deposit-revenue (podcast-id uint) (amount uint))
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (get active podcast) ERR_PODCAST_NOT_FOUND)
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        (var-set contract-balance (+ (var-get contract-balance) amount))
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { total-revenue: (+ (get total-revenue podcast) amount) })
        )
        
        (ok true)
    )
)

(define-public (distribute-revenue (podcast-id uint) (amount uint))
    (let (
        (podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND))
    )
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (var-get contract-balance) amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (get active podcast) ERR_PODCAST_NOT_FOUND)
        
        (try! (distribute-to-participants podcast-id amount))
        (var-set contract-balance (- (var-get contract-balance) amount))
        
        (ok true)
    )
)

(define-private (distribute-to-participants (podcast-id uint) (total-amount uint))
    (let (
        (podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND))
        (creator (get creator podcast))
    )
        ;; This is a simplified distribution - in practice, you'd iterate through all participants
        ;; For demonstration, we'll distribute to the creator
        (let ((creator-participant (get-participant podcast-id creator)))
            (match creator-participant
                participant-info 
                (if (get active participant-info)
                    (let ((share (calculate-participant-share total-amount (get percentage participant-info))))
                        (update-user-balance creator share)
                        (map-set podcast-participants
                            { podcast-id: podcast-id, participant: creator }
                            (merge participant-info { total-earned: (+ (get total-earned participant-info) share) })
                        )
                        (ok true)
                    )
                    (ok true)
                )
                (ok true)
            )
        )
    )
)

(define-public (withdraw-earnings (amount uint))
    (let ((user-balance (get-user-balance tx-sender)))
        (asserts! (>= user-balance amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        (try! (deduct-user-balance tx-sender amount))
        (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
        
        (ok true)
    )
)

(define-public (emergency-withdraw (amount uint))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (var-get contract-balance) amount) ERR_INSUFFICIENT_BALANCE)
    
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (var-set contract-balance (- (var-get contract-balance) amount))
    
    (ok true)
)

(define-public (pause-podcast (podcast-id uint))
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { active: false })
        )
        (ok true)
    )
)

(define-public (resume-podcast (podcast-id uint))
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { active: true })
        )
        (ok true)
    )
)

;; Batch operations for efficiency
(define-public (batch-distribute-revenue 
    (podcast-id uint) 
    (participants (list 10 principal)) 
    (amounts (list 10 uint))
)
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (get active podcast) ERR_PODCAST_NOT_FOUND)
        
        (try! (process-batch-distribution podcast-id participants amounts))
        (ok true)
    )
)

(define-private (process-batch-distribution 
    (podcast-id uint) 
    (participants (list 10 principal)) 
    (amounts (list 10 uint))
)
    (let ((total-amount (fold + amounts u0)))
        (asserts! (>= (var-get contract-balance) total-amount) ERR_INSUFFICIENT_BALANCE)
        
        (map process-single-distribution 
            (zip participants amounts)
        )
        
        (var-set contract-balance (- (var-get contract-balance) total-amount))
        (ok true)
    )
)

(define-private (process-single-distribution (participant-amount { participant: principal, amount: uint }))
    (let (
        (participant (get participant participant-amount))
        (amount (get amount participant-amount))
    )
        (update-user-balance participant amount)
        amount
    )
)

;; Utility functions
(define-private (zip (participants (list 10 principal)) (amounts (list 10 uint)))
    (map make-participant-amount-pair participants amounts)
)

(define-private (make-participant-amount-pair (participant principal) (amount uint))
    { participant: participant, amount: amount }
)

;; View functions for frontend integration
(define-read-only (get-podcast-revenue (podcast-id uint))
    (match (get-podcast podcast-id)
        podcast (ok (get total-revenue podcast))
        ERR_PODCAST_NOT_FOUND
    )
)

(define-read-only (get-participant-earnings (podcast-id uint) (participant principal))
    (match (get-participant podcast-id participant)
        participant-info (ok (get total-earned participant-info))
        ERR_PARTICIPANT_NOT_FOUND
    )
)

(define-read-only (calculate-revenue-split (podcast-id uint) (total-amount uint))
    (match (get-podcast podcast-id)
        podcast 
        (if (> (get total-percentage podcast) u0)
            (ok {
                total-amount: total-amount,
                total-percentage: (get total-percentage podcast),
                remaining-percentage: (- MAX_PERCENTAGE (get total-percentage podcast))
            })
            ERR_INVALID_PERCENTAGE
        )
        ERR_PODCAST_NOT_FOUND
    )
)

;; Revenue tracking and analytics
(define-read-only (get-podcast-stats (podcast-id uint))
    (match (get-podcast podcast-id)
        podcast (ok {
            name: (get name podcast),
            creator: (get creator podcast),
            total-participants: (get total-participants podcast),
            total-percentage: (get total-percentage podcast),
            total-revenue: (get total-revenue podcast),
            active: (get active podcast)
        })
        ERR_PODCAST_NOT_FOUND
    )
)

;; Administrative functions
(define-public (update-podcast-name (podcast-id uint) (new-name (string-ascii 50)))
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { name: new-name })
        )
        (ok true)
    )
)

;; Transfer podcast ownership
(define-public (transfer-podcast-ownership (podcast-id uint) (new-owner principal))
    (let ((podcast (unwrap! (get-podcast podcast-id) ERR_PODCAST_NOT_FOUND)))
        (asserts! (is-podcast-creator podcast-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq tx-sender new-owner)) ERR_INVALID_PARTICIPANT)
        
        (map-set podcasts
            { podcast-id: podcast-id }
            (merge podcast { creator: new-owner })
        )
        (ok true)
    )
)