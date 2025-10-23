;; title: OpportunityLedger
;; version: 1.0.0
;; summary: Decentralized professional opportunity tracking and validation system
;; description: A blockchain-based protocol for registering, validating, and managing 
;;              professional opportunities with transparent verification mechanisms
;; traits: None

;; token definitions
(define-fungible-token reputation-token)

;; constants
(define-constant contract-administrator tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-opportunity-not-found (err u101))
(define-constant err-invalid-parameters (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-reputation (err u104))

(define-constant minimum-reputation-threshold u50)
(define-constant opportunity-registration-cost u10)

;; data vars
(define-data-var opportunity-counter uint u0)
(define-data-var platform-fee-percentage uint u2)
(define-data-var total-opportunities-posted uint u0)
(define-data-var system-paused bool false)

;; data maps
(define-map opportunities
    { opportunity-id: uint }
    {
        creator: principal,
        title: (string-ascii 256),
        compensation: uint,
        status: (string-ascii 20),
        verification-count: uint,
        timestamp: uint,
        category: (string-ascii 50)
    }
)

(define-map participant-profiles
    { participant: principal }
    {
        reputation-score: uint,
        opportunities-created: uint,
        opportunities-completed: uint,
        total-compensation-earned: uint,
        registration-block: uint
    }
)

(define-map opportunity-applicants
    { opportunity-id: uint, applicant: principal }
    {
        application-timestamp: uint,
        status: (string-ascii 20),
        proposal: (string-ascii 500)
    }
)

(define-map verification-records
    { opportunity-id: uint, verifier: principal }
    {
        verification-timestamp: uint,
        verification-status: bool
    }
)

;; public functions
(define-public (register-opportunity 
    (title-text (string-ascii 256))
    (compensation-amount uint)
    (category-type (string-ascii 50)))
    (let
        (
            (current-id (+ (var-get opportunity-counter) u1))
            (creator-profile (default-to 
                { reputation-score: u0, opportunities-created: u0, 
                  opportunities-completed: u0, total-compensation-earned: u0, 
                  registration-block: block-height }
                (map-get? participant-profiles { participant: tx-sender })))
        )
        (asserts! (not (var-get system-paused)) err-unauthorized)
        (asserts! (> compensation-amount u0) err-invalid-parameters)
        (asserts! (> (len title-text) u0) err-invalid-parameters)
        
        (map-set opportunities
            { opportunity-id: current-id }
            {
                creator: tx-sender,
                title: title-text,
                compensation: compensation-amount,
                status: "active",
                verification-count: u0,
                timestamp: block-height,
                category: category-type
            }
        )
        
        (map-set participant-profiles
            { participant: tx-sender }
            (merge creator-profile { opportunities-created: (+ (get opportunities-created creator-profile) u1) })
        )
        
        (var-set opportunity-counter current-id)
        (var-set total-opportunities-posted (+ (var-get total-opportunities-posted) u1))
        (ok current-id)
    )
)

(define-public (submit-application
    (opportunity-id uint)
    (proposal-text (string-ascii 500)))
    (let
        (
            (opportunity-data (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-opportunity-not-found))
        )
        (asserts! (is-eq (get status opportunity-data) "active") err-invalid-parameters)
        (asserts! (> (len proposal-text) u0) err-invalid-parameters)
        (asserts! (is-none (map-get? opportunity-applicants { opportunity-id: opportunity-id, applicant: tx-sender })) 
                  err-already-exists)
        
        (map-set opportunity-applicants
            { opportunity-id: opportunity-id, applicant: tx-sender }
            {
                application-timestamp: block-height,
                status: "pending",
                proposal: proposal-text
            }
        )
        (ok true)
    )
)

(define-public (verify-opportunity-completion
    (opportunity-id uint)
    (verification-status-input bool))
    (let
        (
            (opportunity-data (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-opportunity-not-found))
            (verifier-profile (default-to 
                { reputation-score: u0, opportunities-created: u0, 
                  opportunities-completed: u0, total-compensation-earned: u0, 
                  registration-block: block-height }
                (map-get? participant-profiles { participant: tx-sender })))
        )
        (asserts! (>= (get reputation-score verifier-profile) minimum-reputation-threshold) err-insufficient-reputation)
        (asserts! (is-none (map-get? verification-records { opportunity-id: opportunity-id, verifier: tx-sender })) 
                  err-already-exists)
        
        (map-set verification-records
            { opportunity-id: opportunity-id, verifier: tx-sender }
            {
                verification-timestamp: block-height,
                verification-status: verification-status-input
            }
        )
        
        (map-set opportunities
            { opportunity-id: opportunity-id }
            (merge opportunity-data { verification-count: (+ (get verification-count opportunity-data) u1) })
        )
        (ok true)
    )
)

(define-public (update-opportunity-status
    (opportunity-id uint)
    (new-status (string-ascii 20)))
    (let
        (
            (opportunity-data (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-opportunity-not-found))
        )
        (asserts! (is-eq (get creator opportunity-data) tx-sender) err-unauthorized)
        
        (map-set opportunities
            { opportunity-id: opportunity-id }
            (merge opportunity-data { status: new-status })
        )
        (ok true)
    )
)

(define-public (award-reputation-tokens
    (recipient principal)
    (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-administrator) err-unauthorized)
        (try! (ft-mint? reputation-token amount recipient))
        (ok true)
    )
)

(define-public (initialize-participant-profile)
    (let
        (
            (existing-profile (map-get? participant-profiles { participant: tx-sender }))
        )
        (asserts! (is-none existing-profile) err-already-exists)
        
        (map-set participant-profiles
            { participant: tx-sender }
            {
                reputation-score: u0,
                opportunities-created: u0,
                opportunities-completed: u0,
                total-compensation-earned: u0,
                registration-block: block-height
            }
        )
        (ok true)
    )
)

(define-public (toggle-system-pause)
    (begin
        (asserts! (is-eq tx-sender contract-administrator) err-unauthorized)
        (var-set system-paused (not (var-get system-paused)))
        (ok (var-get system-paused))
    )
)

;; read only functions
(define-read-only (get-opportunity-details (opportunity-id uint))
    (map-get? opportunities { opportunity-id: opportunity-id })
)

(define-read-only (get-participant-profile (participant principal))
    (map-get? participant-profiles { participant: participant })
)

(define-read-only (get-application-details 
    (opportunity-id uint)
    (applicant principal))
    (map-get? opportunity-applicants { opportunity-id: opportunity-id, applicant: applicant })
)

(define-read-only (get-verification-record
    (opportunity-id uint)
    (verifier principal))
    (map-get? verification-records { opportunity-id: opportunity-id, verifier: verifier })
)

(define-read-only (get-total-opportunities)
    (ok (var-get total-opportunities-posted))
)

(define-read-only (get-platform-statistics)
    (ok {
        total-opportunities: (var-get total-opportunities-posted),
        current-opportunity-id: (var-get opportunity-counter),
        platform-fee: (var-get platform-fee-percentage),
        system-status: (if (var-get system-paused) "paused" "active")
    })
)

(define-read-only (check-reputation-eligibility (participant principal))
    (let
        (
            (profile (unwrap! (map-get? participant-profiles { participant: participant }) 
                     (ok { eligible: false, current-reputation: u0 })))
        )
        (ok {
            eligible: (>= (get reputation-score profile) minimum-reputation-threshold),
            current-reputation: (get reputation-score profile)
        })
    )
)

(define-read-only (get-opportunity-verification-count (opportunity-id uint))
    (let
        (
            (opportunity-data (unwrap! (map-get? opportunities { opportunity-id: opportunity-id })
                              (ok u0)))
        )
        (ok (get verification-count opportunity-data))
    )
)

;; private functions
(define-private (calculate-reputation-score 
    (opportunities-completed uint)
    (verification-count uint))
    (+ (* opportunities-completed u10) (* verification-count u5))
)

(define-private (validate-opportunity-category (category (string-ascii 50)))
    (or 
        (is-eq category "technical")
        (is-eq category "creative")
        (is-eq category "consulting")
        (is-eq category "general")
    )
)