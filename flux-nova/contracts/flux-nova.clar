;; Flux-Nova: Decentralized Identity and Reputation System
;; A smart contract for managing dynamic reputation scores and identity attestations

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-self-attestation (err u106))

;; Minimum stake required for validators
(define-constant min-validator-stake u1000000) ;; 1 STX in microSTX

;; Data Variables
(define-data-var total-identities uint u0)
(define-data-var total-attestations uint u0)

;; Data Maps

;; Identity Registry - stores core identity information
(define-map identities
    principal
    {
        reputation-score: uint,
        total-attestations: uint,
        created-at: uint,
        last-updated: uint,
        is-active: bool
    }
)

;; Validator Registry - tracks validators and their stakes
(define-map validators
    principal
    {
        stake-amount: uint,
        total-attestations-given: uint,
        accuracy-score: uint,
        registered-at: uint,
        is-active: bool
    }
)

;; Attestations - records of peer validations
(define-map attestations
    {attester: principal, subject: principal, attestation-id: uint}
    {
        score: uint,
        category: (string-ascii 50),
        timestamp: uint,
        stake-amount: uint,
        is-valid: bool
    }
)

;; Cross-platform links - maps external identities
(define-map platform-links
    {user: principal, platform: (string-ascii 30)}
    {
        platform-id: (string-ascii 100),
        verified: bool,
        linked-at: uint
    }
)

;; Read-only functions

;; Get identity information
(define-read-only (get-identity (user principal))
    (ok (map-get? identities user))
)

;; Get reputation score
(define-read-only (get-reputation-score (user principal))
    (ok (get reputation-score (default-to 
        {reputation-score: u0, total-attestations: u0, created-at: u0, last-updated: u0, is-active: false}
        (map-get? identities user))))
)

;; Get validator information
(define-read-only (get-validator (validator principal))
    (ok (map-get? validators validator))
)

;; Check if user has identity registered
(define-read-only (has-identity (user principal))
    (ok (is-some (map-get? identities user)))
)

;; Check if user is a validator
(define-read-only (is-validator (user principal))
    (match (map-get? validators user)
        validator-data (ok (get is-active validator-data))
        (ok false)
    )
)

;; Get platform link
(define-read-only (get-platform-link (user principal) (platform (string-ascii 30)))
    (ok (map-get? platform-links {user: user, platform: platform}))
)

;; Get total identities
(define-read-only (get-total-identities)
    (ok (var-get total-identities))
)

;; Get total attestations
(define-read-only (get-total-attestations)
    (ok (var-get total-attestations))
)

;; Public functions

;; Register a new identity
(define-public (register-identity)
    (let
        (
            (caller tx-sender)
            (current-block block-height)
        )
        (asserts! (is-none (map-get? identities caller)) err-already-exists)
        (map-set identities caller {
            reputation-score: u100, ;; Starting score
            total-attestations: u0,
            created-at: current-block,
            last-updated: current-block,
            is-active: true
        })
        (var-set total-identities (+ (var-get total-identities) u1))
        (ok true)
    )
)

;; Register as a validator with stake
(define-public (register-validator (stake-amount uint))
    (let
        (
            (caller tx-sender)
            (current-block block-height)
        )
        (asserts! (>= stake-amount min-validator-stake) err-insufficient-stake)
        (asserts! (is-none (map-get? validators caller)) err-already-exists)
        
        ;; In production, this would transfer STX tokens as stake
        ;; (try! (stx-transfer? stake-amount caller (as-contract tx-sender)))
        
        (map-set validators caller {
            stake-amount: stake-amount,
            total-attestations-given: u0,
            accuracy-score: u100,
            registered-at: current-block,
            is-active: true
        })
        (ok true)
    )
)

;; Create an attestation for another user
(define-public (create-attestation 
    (subject principal) 
    (score uint) 
    (category (string-ascii 50))
    (stake-amount uint))
    (let
        (
            (attester tx-sender)
            (current-block block-height)
            (attestation-id (var-get total-attestations))
            (validator-data (unwrap! (map-get? validators attester) err-unauthorized))
            (subject-data (unwrap! (map-get? identities subject) err-not-found))
        )
        ;; Validations
        (asserts! (get is-active validator-data) err-unauthorized)
        (asserts! (not (is-eq attester subject)) err-self-attestation)
        (asserts! (and (>= score u0) (<= score u100)) err-invalid-score)
        (asserts! (<= stake-amount (get stake-amount validator-data)) err-insufficient-stake)
        
        ;; Create attestation
        (map-set attestations 
            {attester: attester, subject: subject, attestation-id: attestation-id}
            {
                score: score,
                category: category,
                timestamp: current-block,
                stake-amount: stake-amount,
                is-valid: true
            }
        )
        
        ;; Update validator stats
        (map-set validators attester
            (merge validator-data {total-attestations-given: (+ (get total-attestations-given validator-data) u1)})
        )
        
        ;; Update subject's reputation (simplified calculation)
        (try! (update-reputation subject score))
        
        ;; Increment attestation counter
        (var-set total-attestations (+ attestation-id u1))
        
        (ok attestation-id)
    )
)

;; Link external platform identity
(define-public (link-platform 
    (platform (string-ascii 30)) 
    (platform-id (string-ascii 100)))
    (let
        (
            (caller tx-sender)
            (current-block block-height)
        )
        (asserts! (is-some (map-get? identities caller)) err-not-found)
        
        (map-set platform-links 
            {user: caller, platform: platform}
            {
                platform-id: platform-id,
                verified: false, ;; Requires verification in production
                linked-at: current-block
            }
        )
        (ok true)
    )
)

;; Update reputation score (simplified temporal weighting)
(define-private (update-reputation (user principal) (new-score uint))
    (let
        (
            (current-data (unwrap! (map-get? identities user) err-not-found))
            (current-score (get reputation-score current-data))
            (total-attests (get total-attestations current-data))
            (current-block block-height)
            
            ;; Weighted average: 70% existing, 30% new (simplified)
            (updated-score (/ (+ (* current-score u70) (* new-score u30)) u100))
        )
        (map-set identities user
            (merge current-data {
                reputation-score: updated-score,
                total-attestations: (+ total-attests u1),
                last-updated: current-block
            })
        )
        (ok updated-score)
    )
)

;; Deactivate identity (user can opt-out)
(define-public (deactivate-identity)
    (let
        (
            (caller tx-sender)
            (identity-data (unwrap! (map-get? identities caller) err-not-found))
        )
        (map-set identities caller
            (merge identity-data {is-active: false})
        )
        (ok true)
    )
)

;; Admin function - deactivate validator (e.g., for malicious behavior)
(define-public (deactivate-validator (validator principal))
    (let
        (
            (validator-data (unwrap! (map-get? validators validator) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set validators validator
            (merge validator-data {is-active: false})
        )
        (ok true)
    )
)

;; Initialize contract
(begin
    (print "Flux-Nova contract deployed")
)
