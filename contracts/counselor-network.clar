;; title: counselor-network
;; version: 1.0.0
;; summary: MindSafe Counselor Network Contract - Professional network and DAO governance
;; description: This contract manages counselor registration, credentials, ratings, scheduling, and community governance

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_COUNSELOR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_REGISTERED (err u202))
(define-constant ERR_INVALID_CREDENTIALS (err u203))
(define-constant ERR_NOT_VERIFIED (err u204))
(define-constant ERR_INVALID_RATING (err u205))
(define-constant ERR_SESSION_NOT_FOUND (err u206))
(define-constant ERR_INVALID_SPECIALTY (err u207))
(define-constant ERR_ALREADY_VOTED (err u208))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u209))
(define-constant ERR_PROPOSAL_ENDED (err u210))
(define-constant ERR_INSUFFICIENT_STAKE (err u211))

;; Counselor specialties
(define-constant SPECIALTY_GENERAL u1)
(define-constant SPECIALTY_TRAUMA u2)
(define-constant SPECIALTY_ADDICTION u3)
(define-constant SPECIALTY_COUPLES u4)
(define-constant SPECIALTY_YOUTH u5)
(define-constant SPECIALTY_CAREER u6)
(define-constant SPECIALTY_ANXIETY u7)
(define-constant SPECIALTY_DEPRESSION u8)

;; Counselor license types
(define-constant LICENSE_PSYCHOLOGIST u1)
(define-constant LICENSE_LCSW u2)
(define-constant LICENSE_MFT u3)
(define-constant LICENSE_LPC u4)
(define-constant LICENSE_PSYCHIATRIST u5)

;; Verification status
(define-constant STATUS_PENDING u1)
(define-constant STATUS_VERIFIED u2)
(define-constant STATUS_REJECTED u3)
(define-constant STATUS_SUSPENDED u4)

;; Proposal types
(define-constant PROPOSAL_TYPE_POLICY u1)
(define-constant PROPOSAL_TYPE_STANDARDS u2)
(define-constant PROPOSAL_TYPE_PRICING u3)
(define-constant PROPOSAL_TYPE_EMERGENCY u4)

;; Governance parameters
(define-constant VOTING_PERIOD u1008) ;; ~7 days in blocks
(define-constant MIN_STAKE_FOR_PROPOSAL u50000000) ;; 50 MIND tokens
(define-constant QUORUM_PERCENTAGE u2000) ;; 20% in basis points

;; data vars
(define-data-var counselor-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var total-verified-counselors uint u0)
(define-data-var governance-active bool true)

;; data maps

;; Counselor profiles and credentials
(define-map counselor-profiles
    principal ;; counselor address
    {
        name: (string-ascii 50),
        bio: (string-ascii 500),
        license-type: uint,
        license-number: (string-ascii 20),
        specialties: (list 5 uint),
        languages: (string-ascii 100),
        years-experience: uint,
        education: (string-ascii 200),
        verification-status: uint,
        registration-height: uint,
        last-active-height: uint,
        is-accepting-clients: bool
    }
)

;; Counselor ratings and reviews
(define-map counselor-ratings
    principal ;; counselor address
    {
        total-sessions: uint,
        rating-sum: uint,
        rating-count: uint,
        average-rating: uint, ;; Cached average rating (1-500, representing 1-5 stars)
        five-star-count: uint,
        four-star-count: uint,
        three-star-count: uint,
        two-star-count: uint,
        one-star-count: uint
    }
)

;; Individual session ratings
(define-map session-reviews
    { session-id: uint, reviewer: principal }
    {
        counselor: principal,
        rating: uint, ;; 1-5 stars
        review: (optional (string-ascii 300)),
        review-height: uint,
        is-anonymous: bool
    }
)

;; Counselor availability scheduling
(define-map counselor-availability
    principal ;; counselor address
    {
        weekly-hours: uint,
        timezone: (string-ascii 10),
        available-days: (list 7 bool), ;; Mon-Sun availability
        session-duration: uint, ;; Standard session length in minutes
        max-clients-per-day: uint,
        break-between-sessions: uint, ;; Minutes between sessions
        last-updated: uint
    }
)

;; DAO governance proposals
(define-map governance-proposals
    uint ;; proposal-id
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        proposal-type: uint,
        proposer: principal,
        start-height: uint,
        end-height: uint,
        votes-for: uint,
        votes-against: uint,
        total-voters: uint,
        executed: bool,
        passed: bool,
        stake-amount: uint
    }
)

;; Governance votes
(define-map proposal-votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool, ;; true = for, false = against
        voting-power: uint,
        vote-height: uint,
        is-counselor: bool
    }
)

;; Community verification votes for counselors
(define-map verification-votes
    { counselor: principal, voter: principal }
    {
        vote: bool, ;; true = approve, false = reject
        vote-height: uint,
        verification-round: uint
    }
)

;; Counselor verification tracking
(define-map counselor-verification
    principal ;; counselor address
    {
        verification-round: uint,
        votes-for: uint,
        votes-against: uint,
        total-votes: uint,
        verification-deadline: uint,
        documents-submitted: bool,
        background-check-completed: bool
    }
)

;; Professional development tracking
(define-map counselor-development
    principal ;; counselor address
    {
        continuing-education-hours: uint,
        last-training-update: uint,
        certifications: (string-ascii 200),
        supervision-hours: uint,
        peer-review-score: uint
    }
)

;; Crisis intervention capability
(define-map crisis-responders
    principal ;; counselor address
    {
        crisis-certified: bool,
        emergency-availability: bool,
        crisis-sessions-completed: uint,
        crisis-rating: uint,
        last-crisis-response: uint
    }
)

;; public functions

;; Register as a counselor
(define-public (register-counselor
    (name (string-ascii 50))
    (bio (string-ascii 500))
    (license-type uint)
    (license-number (string-ascii 20))
    (specialties (list 5 uint))
    (languages (string-ascii 100))
    (years-experience uint)
    (education (string-ascii 200))
    )
    (let
        (
            (counselor tx-sender)
        )
        (asserts! (is-none (map-get? counselor-profiles counselor)) ERR_ALREADY_REGISTERED)
        (asserts! (and (>= license-type LICENSE_PSYCHOLOGIST) (<= license-type LICENSE_PSYCHIATRIST)) ERR_INVALID_CREDENTIALS)
        (asserts! (> years-experience u0) ERR_INVALID_CREDENTIALS)
        
        ;; Create counselor profile
        (map-set counselor-profiles counselor {
            name: name,
            bio: bio,
            license-type: license-type,
            license-number: license-number,
            specialties: specialties,
            languages: languages,
            years-experience: years-experience,
            education: education,
            verification-status: STATUS_PENDING,
            registration-height: stacks-block-height,
            last-active-height: stacks-block-height,
            is-accepting-clients: false
        })
        
        ;; Initialize rating system
        (map-set counselor-ratings counselor {
            total-sessions: u0,
            rating-sum: u0,
            rating-count: u0,
            average-rating: u0,
            five-star-count: u0,
            four-star-count: u0,
            three-star-count: u0,
            two-star-count: u0,
            one-star-count: u0
        })
        
        ;; Initialize verification tracking
        (map-set counselor-verification counselor {
            verification-round: u1,
            votes-for: u0,
            votes-against: u0,
            total-votes: u0,
            verification-deadline: (+ stacks-block-height u2016), ;; ~14 days
            documents-submitted: false,
            background-check-completed: false
        })
        
        ;; Initialize professional development
        (map-set counselor-development counselor {
            continuing-education-hours: u0,
            last-training-update: stacks-block-height,
            certifications: "",
            supervision-hours: u0,
            peer-review-score: u0
        })
        
        ;; Update counter
        (var-set counselor-counter (+ (var-get counselor-counter) u1))
        
        (ok true)
    )
)

;; Vote on counselor verification
(define-public (vote-on-verification (counselor principal) (approve bool))
    (let
        (
            (voter tx-sender)
            (counselor-data (unwrap! (map-get? counselor-profiles counselor) ERR_COUNSELOR_NOT_FOUND))
            (verification-data (unwrap! (map-get? counselor-verification counselor) ERR_COUNSELOR_NOT_FOUND))
        )
        (asserts! (is-eq (get verification-status counselor-data) STATUS_PENDING) ERR_NOT_VERIFIED)
        (asserts! (< stacks-block-height (get verification-deadline verification-data)) ERR_PROPOSAL_ENDED)
        (asserts! (is-none (map-get? verification-votes { counselor: counselor, voter: voter })) ERR_ALREADY_VOTED)
        
        ;; Record vote
        (map-set verification-votes { counselor: counselor, voter: voter } {
            vote: approve,
            vote-height: stacks-block-height,
            verification-round: (get verification-round verification-data)
        })
        
        ;; Update verification counts
        (if approve
            (map-set counselor-verification counselor
                (merge verification-data {
                    votes-for: (+ (get votes-for verification-data) u1),
                    total-votes: (+ (get total-votes verification-data) u1)
                })
            )
            (map-set counselor-verification counselor
                (merge verification-data {
                    votes-against: (+ (get votes-against verification-data) u1),
                    total-votes: (+ (get total-votes verification-data) u1)
                })
            )
        )
        
        (ok true)
    )
)

;; Finalize counselor verification (admin only)
(define-public (finalize-verification (counselor principal))
    (let
        (
            (admin tx-sender)
            (counselor-data (unwrap! (map-get? counselor-profiles counselor) ERR_COUNSELOR_NOT_FOUND))
            (verification-data (unwrap! (map-get? counselor-verification counselor) ERR_COUNSELOR_NOT_FOUND))
            (votes-for (get votes-for verification-data))
            (votes-against (get votes-against verification-data))
            (total-votes (get total-votes verification-data))
        )
        (asserts! (is-eq admin CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (>= stacks-block-height (get verification-deadline verification-data)) ERR_PROPOSAL_ENDED)
        
        (let
            ((approved (> votes-for votes-against)))
            
            ;; Update counselor status
            (map-set counselor-profiles counselor
                (merge counselor-data {
                    verification-status: (if approved STATUS_VERIFIED STATUS_REJECTED),
                    is-accepting-clients: approved
                })
            )
            
            ;; Update total verified counselors if approved
            (if approved
                (var-set total-verified-counselors (+ (var-get total-verified-counselors) u1))
                true
            )
            
            (ok approved)
        )
    )
)

;; Submit session rating
(define-public (rate-session (session-id uint) (counselor principal) (rating uint) (review (optional (string-ascii 300))) (anonymous bool))
    (let
        (
            (client tx-sender)
            (counselor-ratings-data (unwrap! (map-get? counselor-ratings counselor) ERR_COUNSELOR_NOT_FOUND))
        )
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
        (asserts! (is-none (map-get? session-reviews { session-id: session-id, reviewer: client })) ERR_ALREADY_VOTED)
        
        ;; Record session review
        (map-set session-reviews { session-id: session-id, reviewer: client } {
            counselor: counselor,
            rating: rating,
            review: review,
            review-height: stacks-block-height,
            is-anonymous: anonymous
        })
        
        ;; Update counselor ratings
        (let
            (
                (new-rating-sum (+ (get rating-sum counselor-ratings-data) rating))
                (new-rating-count (+ (get rating-count counselor-ratings-data) u1))
                (new-average (/ new-rating-sum new-rating-count))
            )
            (map-set counselor-ratings counselor
                (merge counselor-ratings-data {
                    rating-sum: new-rating-sum,
                    rating-count: new-rating-count,
                    average-rating: (* new-average u100), ;; Convert to basis points
                    total-sessions: (+ (get total-sessions counselor-ratings-data) u1),
                    five-star-count: (if (is-eq rating u5) 
                        (+ (get five-star-count counselor-ratings-data) u1) 
                        (get five-star-count counselor-ratings-data)),
                    four-star-count: (if (is-eq rating u4) 
                        (+ (get four-star-count counselor-ratings-data) u1) 
                        (get four-star-count counselor-ratings-data)),
                    three-star-count: (if (is-eq rating u3) 
                        (+ (get three-star-count counselor-ratings-data) u1) 
                        (get three-star-count counselor-ratings-data)),
                    two-star-count: (if (is-eq rating u2) 
                        (+ (get two-star-count counselor-ratings-data) u1) 
                        (get two-star-count counselor-ratings-data)),
                    one-star-count: (if (is-eq rating u1) 
                        (+ (get one-star-count counselor-ratings-data) u1) 
                        (get one-star-count counselor-ratings-data))
                })
            )
        )
        
        (ok rating)
    )
)

;; Set counselor availability
(define-public (set-availability
    (weekly-hours uint)
    (timezone (string-ascii 10))
    (available-days (list 7 bool))
    (session-duration uint)
    (max-clients-per-day uint)
    (break-between-sessions uint)
    )
    (let
        (
            (counselor tx-sender)
            (counselor-data (unwrap! (map-get? counselor-profiles counselor) ERR_COUNSELOR_NOT_FOUND))
        )
        (asserts! (is-eq (get verification-status counselor-data) STATUS_VERIFIED) ERR_NOT_VERIFIED)
        (asserts! (and (> weekly-hours u0) (<= weekly-hours u168)) ERR_INVALID_CREDENTIALS) ;; Max 168 hours per week
        (asserts! (and (>= session-duration u30) (<= session-duration u120)) ERR_INVALID_CREDENTIALS) ;; 30-120 min sessions
        
        (map-set counselor-availability counselor {
            weekly-hours: weekly-hours,
            timezone: timezone,
            available-days: available-days,
            session-duration: session-duration,
            max-clients-per-day: max-clients-per-day,
            break-between-sessions: break-between-sessions,
            last-updated: stacks-block-height
        })
        
        ;; Update last active height
        (map-set counselor-profiles counselor
            (merge counselor-data { last-active-height: stacks-block-height })
        )
        
        (ok true)
    )
)

;; Create governance proposal
(define-public (create-proposal
    (title (string-ascii 100))
    (description (string-ascii 500))
    (proposal-type uint)
    (stake-amount uint)
    )
    (let
        (
            (proposer tx-sender)
            (new-proposal-id (+ (var-get proposal-counter) u1))
        )
        (asserts! (var-get governance-active) ERR_UNAUTHORIZED)
        (asserts! (>= stake-amount MIN_STAKE_FOR_PROPOSAL) ERR_INSUFFICIENT_STAKE)
        (asserts! (and (>= proposal-type PROPOSAL_TYPE_POLICY) (<= proposal-type PROPOSAL_TYPE_EMERGENCY)) ERR_INVALID_SPECIALTY)
        
        ;; Create proposal
        (map-set governance-proposals new-proposal-id {
            title: title,
            description: description,
            proposal-type: proposal-type,
            proposer: proposer,
            start-height: stacks-block-height,
            end-height: (+ stacks-block-height VOTING_PERIOD),
            votes-for: u0,
            votes-against: u0,
            total-voters: u0,
            executed: false,
            passed: false,
            stake-amount: stake-amount
        })
        
        (var-set proposal-counter new-proposal-id)
        
        (ok new-proposal-id)
    )
)

;; Vote on governance proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let
        (
            (voter tx-sender)
            (proposal-data (unwrap! (map-get? governance-proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
            (is-counselor (is-some (map-get? counselor-profiles voter)))
            (voting-power (if is-counselor u2 u1)) ;; Counselors get 2x voting power
        )
        (asserts! (< stacks-block-height (get end-height proposal-data)) ERR_PROPOSAL_ENDED)
        (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })) ERR_ALREADY_VOTED)
        
        ;; Record vote
        (map-set proposal-votes { proposal-id: proposal-id, voter: voter } {
            vote: vote,
            voting-power: voting-power,
            vote-height: stacks-block-height,
            is-counselor: is-counselor
        })
        
        ;; Update proposal vote counts
        (if vote
            (map-set governance-proposals proposal-id
                (merge proposal-data {
                    votes-for: (+ (get votes-for proposal-data) voting-power),
                    total-voters: (+ (get total-voters proposal-data) u1)
                })
            )
            (map-set governance-proposals proposal-id
                (merge proposal-data {
                    votes-against: (+ (get votes-against proposal-data) voting-power),
                    total-voters: (+ (get total-voters proposal-data) u1)
                })
            )
        )
        
        (ok voting-power)
    )
)

;; Enable/disable client acceptance
(define-public (toggle-accepting-clients)
    (let
        (
            (counselor tx-sender)
            (counselor-data (unwrap! (map-get? counselor-profiles counselor) ERR_COUNSELOR_NOT_FOUND))
        )
        (asserts! (is-eq (get verification-status counselor-data) STATUS_VERIFIED) ERR_NOT_VERIFIED)
        
        (map-set counselor-profiles counselor
            (merge counselor-data {
                is-accepting-clients: (not (get is-accepting-clients counselor-data)),
                last-active-height: stacks-block-height
            })
        )
        
        (ok (not (get is-accepting-clients counselor-data)))
    )
)

;; read only functions

;; Get counselor profile
(define-read-only (get-counselor-profile (counselor principal))
    (map-get? counselor-profiles counselor)
)

;; Get counselor ratings
(define-read-only (get-counselor-ratings (counselor principal))
    (map-get? counselor-ratings counselor)
)

;; Get counselor availability
(define-read-only (get-counselor-availability (counselor principal))
    (map-get? counselor-availability counselor)
)

;; Get session review
(define-read-only (get-session-review (session-id uint) (reviewer principal))
    (map-get? session-reviews { session-id: session-id, reviewer: reviewer })
)

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
    (map-get? governance-proposals proposal-id)
)

;; Get verification status
(define-read-only (get-verification-status (counselor principal))
    (map-get? counselor-verification counselor)
)

;; Check if counselor is verified and accepting clients
(define-read-only (is-counselor-available (counselor principal))
    (match (map-get? counselor-profiles counselor)
        profile-data
        (and 
            (is-eq (get verification-status profile-data) STATUS_VERIFIED)
            (get is-accepting-clients profile-data)
        )
        false
    )
)

;; Get network statistics
(define-read-only (get-network-stats)
    {
        total-counselors: (var-get counselor-counter),
        verified-counselors: (var-get total-verified-counselors),
        total-proposals: (var-get proposal-counter),
        governance-active: (var-get governance-active)
    }
)

;; Find counselors by specialty
(define-read-only (has-specialty (counselor principal) (specialty uint))
    (match (map-get? counselor-profiles counselor)
        profile-data
        (is-some (index-of (get specialties profile-data) specialty))
        false
    )
)

;; Get counselor's average rating (in stars, 0-500 representing 0-5.00 stars)
(define-read-only (get-average-rating (counselor principal))
    (default-to u0
        (get average-rating
            (map-get? counselor-ratings counselor)
        )
    )
)

;; private functions
;;
