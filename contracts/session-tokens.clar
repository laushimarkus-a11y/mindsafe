;; title: session-tokens
;; version: 1.0.0
;; summary: MindSafe Session Token Contract - MIND tokens for mental health counseling payments
;; description: This contract manages MIND tokens for paying counseling sessions, handling refunds, and community rewards

;; traits
;;

;; token definitions
(define-fungible-token mind-token)

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_SESSION_NOT_FOUND (err u103))
(define-constant ERR_SESSION_COMPLETED (err u104))
(define-constant ERR_SESSION_CANCELLED (err u105))
(define-constant ERR_REFUND_NOT_AVAILABLE (err u106))
(define-constant ERR_INVALID_RECIPIENT (err u107))
(define-constant ERR_PAYMENT_FAILED (err u108))
(define-constant ERR_EMERGENCY_ACCESS_DENIED (err u109))

;; Token metadata
(define-constant TOKEN_NAME "MindSafe Token")
(define-constant TOKEN_SYMBOL "MIND")
(define-constant TOKEN_DECIMALS u6)
(define-constant TOKEN_URI "https://mindsafe.dao/token-metadata.json")

;; Session pricing (in MIND tokens)
(define-constant STANDARD_SESSION_COST u10000000)    ;; 10 MIND tokens
(define-constant SPECIALIZED_SESSION_COST u15000000) ;; 15 MIND tokens
(define-constant GROUP_SESSION_COST u5000000)        ;; 5 MIND tokens
(define-constant CRISIS_SESSION_COST u2000000)       ;; 2 MIND tokens

;; Revenue distribution percentages (in basis points)
(define-constant COUNSELOR_SHARE u7000)    ;; 70%
(define-constant PLATFORM_SHARE u2000)     ;; 20%
(define-constant COMMUNITY_SHARE u1000)    ;; 10%

;; Token exchange rate (MIND per STX, in microunits)
(define-constant TOKEN_EXCHANGE_RATE u100000000) ;; 100 MIND per 1 STX

;; Maximum token supply
(define-constant MAX_TOKEN_SUPPLY u1000000000000000) ;; 1 billion MIND tokens

;; Session statuses
(define-constant SESSION_STATUS_PENDING u1)
(define-constant SESSION_STATUS_CONFIRMED u2)
(define-constant SESSION_STATUS_COMPLETED u3)
(define-constant SESSION_STATUS_CANCELLED u4)
(define-constant SESSION_STATUS_DISPUTED u5)

;; data vars
(define-data-var token-total-supply uint u0)
(define-data-var session-counter uint u0)
(define-data-var emergency-fund-balance uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var total-sessions-completed uint u0)

;; data maps

;; Session payments and records
(define-map session-payments
    uint ;; session-id
    {
        client: principal,
        counselor: principal,
        session-type: uint, ;; 1=standard, 2=specialized, 3=group, 4=crisis
        token-amount: uint,
        session-status: uint,
        created-height: uint,
        completed-height: (optional uint),
        refund-requested: bool,
        refund-approved: bool,
        dispute-reason: (optional (string-ascii 200))
    }
)

;; User token balances and transaction history
(define-map user-balances
    principal
    {
        total-purchased: uint,
        total-spent: uint,
        sessions-attended: uint,
        last-activity-height: uint,
        emergency-access-granted: bool
    }
)

;; Counselor earnings and statistics
(define-map counselor-earnings
    principal
    {
        total-earned: uint,
        sessions-completed: uint,
        total-withdrawn: uint,
        last-session-height: uint,
        rating-sum: uint,
        rating-count: uint
    }
)

;; Token purchase history
(define-map token-purchases
    uint ;; purchase-id
    {
        buyer: principal,
        stx-amount: uint,
        token-amount: uint,
        purchase-height: uint,
        bonus-tokens: uint ;; Promotional or loyalty bonuses
    }
)

;; Emergency fund allocations
(define-map emergency-allocations
    uint ;; allocation-id
    {
        recipient: principal,
        amount: uint,
        reason: (string-ascii 200),
        allocated-height: uint,
        approved-by: principal
    }
)

;; Community rewards and incentives
(define-map community-rewards
    principal
    {
        referral-bonus: uint,
        review-rewards: uint,
        governance-rewards: uint,
        crisis-support-rewards: uint,
        total-rewards: uint
    }
)

;; public functions

;; Transfer tokens (standard SIP-010 function)
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (is-eq tx-sender sender) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq sender recipient)) ERR_INVALID_RECIPIENT)
        
        (try! (ft-transfer? mind-token amount sender recipient))
        
        (print {
            event: "transfer",
            sender: sender,
            recipient: recipient,
            amount: amount,
            memo: memo
        })
        
        (ok true)
    )
)

;; Purchase MIND tokens with STX
(define-public (purchase-tokens (stx-amount uint))
    (let
        (
            (sender tx-sender)
            (token-amount (/ (* stx-amount TOKEN_EXCHANGE_RATE) u1000000))
            (current-supply (var-get token-total-supply))
            (purchase-id (+ u1 (get-purchase-counter)))
        )
        (asserts! (> stx-amount u0) ERR_INVALID_AMOUNT)
        (asserts! (<= (+ current-supply token-amount) MAX_TOKEN_SUPPLY) ERR_INVALID_AMOUNT)
        
        ;; Transfer STX to contract
        (try! (stx-transfer? stx-amount sender (as-contract tx-sender)))
        
        ;; Mint MIND tokens to user
        (try! (ft-mint? mind-token token-amount sender))
        
        ;; Update supply
        (var-set token-total-supply (+ current-supply token-amount))
        
        ;; Record purchase
        (map-set token-purchases purchase-id {
            buyer: sender,
            stx-amount: stx-amount,
            token-amount: token-amount,
            purchase-height: stacks-block-height,
            bonus-tokens: u0
        })
        
        ;; Update user balance tracking
        (let
            ((user-data (default-to
                { total-purchased: u0, total-spent: u0, sessions-attended: u0, 
                  last-activity-height: u0, emergency-access-granted: false }
                (map-get? user-balances sender))))
            (map-set user-balances sender
                (merge user-data {
                    total-purchased: (+ (get total-purchased user-data) token-amount),
                    last-activity-height: stacks-block-height
                })
            )
        )
        
        (ok token-amount)
    )
)

;; Pay for a counseling session
(define-public (pay-for-session (counselor principal) (session-type uint))
    (let
        (
            (client tx-sender)
            (session-cost (get-session-cost session-type))
            (client-balance (ft-get-balance mind-token client))
            (new-session-id (+ (var-get session-counter) u1))
        )
        (asserts! (>= client-balance session-cost) ERR_INSUFFICIENT_BALANCE)
        (asserts! (and (>= session-type u1) (<= session-type u4)) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq client counselor)) ERR_INVALID_RECIPIENT)
        
        ;; Transfer tokens from client to contract (held in escrow)
        (try! (ft-transfer? mind-token session-cost client (as-contract tx-sender)))
        
        ;; Record session payment
        (map-set session-payments new-session-id {
            client: client,
            counselor: counselor,
            session-type: session-type,
            token-amount: session-cost,
            session-status: SESSION_STATUS_PENDING,
            created-height: stacks-block-height,
            completed-height: none,
            refund-requested: false,
            refund-approved: false,
            dispute-reason: none
        })
        
        ;; Update session counter
        (var-set session-counter new-session-id)
        
        ;; Update client balance tracking
        (let
            ((user-data (default-to
                { total-purchased: u0, total-spent: u0, sessions-attended: u0, 
                  last-activity-height: u0, emergency-access-granted: false }
                (map-get? user-balances client))))
            (map-set user-balances client
                (merge user-data {
                    total-spent: (+ (get total-spent user-data) session-cost),
                    last-activity-height: stacks-block-height
                })
            )
        )
        
        (ok new-session-id)
    )
)

;; Complete a session and release payment
(define-public (complete-session (session-id uint))
    (let
        (
            (sender tx-sender)
            (session-data (unwrap! (map-get? session-payments session-id) ERR_SESSION_NOT_FOUND))
            (counselor (get counselor session-data))
            (token-amount (get token-amount session-data))
        )
        (asserts! (or (is-eq sender counselor) (is-eq sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get session-status session-data) SESSION_STATUS_PENDING) ERR_SESSION_COMPLETED)
        
        (let
            (
                (counselor-payment (/ (* token-amount COUNSELOR_SHARE) u10000))
                (platform-fee (/ (* token-amount PLATFORM_SHARE) u10000))
                (community-fund (/ (* token-amount COMMUNITY_SHARE) u10000))
            )
            
            ;; Transfer payment to counselor
            (try! (as-contract (ft-transfer? mind-token counselor-payment tx-sender counselor)))
            
            ;; Update platform revenue
            (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
            
            ;; Update emergency fund
            (var-set emergency-fund-balance (+ (var-get emergency-fund-balance) community-fund))
            
            ;; Update session status
            (map-set session-payments session-id
                (merge session-data {
                    session-status: SESSION_STATUS_COMPLETED,
                    completed-height: (some stacks-block-height)
                })
            )
            
            ;; Update counselor earnings
            (let
                ((counselor-data (default-to
                    { total-earned: u0, sessions-completed: u0, total-withdrawn: u0, 
                      last-session-height: u0, rating-sum: u0, rating-count: u0 }
                    (map-get? counselor-earnings counselor))))
                (map-set counselor-earnings counselor
                    (merge counselor-data {
                        total-earned: (+ (get total-earned counselor-data) counselor-payment),
                        sessions-completed: (+ (get sessions-completed counselor-data) u1),
                        last-session-height: stacks-block-height
                    })
                )
            )
            
            ;; Update client session count
            (let
                ((client-data (default-to
                    { total-purchased: u0, total-spent: u0, sessions-attended: u0, 
                      last-activity-height: u0, emergency-access-granted: false }
                    (map-get? user-balances (get client session-data)))))
                (map-set user-balances (get client session-data)
                    (merge client-data {
                        sessions-attended: (+ (get sessions-attended client-data) u1),
                        last-activity-height: stacks-block-height
                    })
                )
            )
            
            ;; Update platform totals
            (var-set total-sessions-completed (+ (var-get total-sessions-completed) u1))
            
            (ok counselor-payment)
        )
    )
)

;; Request refund for a session
(define-public (request-refund (session-id uint) (reason (string-ascii 200)))
    (let
        (
            (client tx-sender)
            (session-data (unwrap! (map-get? session-payments session-id) ERR_SESSION_NOT_FOUND))
        )
        (asserts! (is-eq client (get client session-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get session-status session-data) SESSION_STATUS_PENDING) ERR_SESSION_COMPLETED)
        (asserts! (not (get refund-requested session-data)) ERR_REFUND_NOT_AVAILABLE)
        
        ;; Update session with refund request
        (map-set session-payments session-id
            (merge session-data {
                refund-requested: true,
                session-status: SESSION_STATUS_DISPUTED,
                dispute-reason: (some reason)
            })
        )
        
        (ok true)
    )
)

;; Process refund (admin only)
(define-public (process-refund (session-id uint) (approve bool))
    (let
        (
            (admin tx-sender)
            (session-data (unwrap! (map-get? session-payments session-id) ERR_SESSION_NOT_FOUND))
            (client (get client session-data))
            (token-amount (get token-amount session-data))
        )
        (asserts! (is-eq admin CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get refund-requested session-data) ERR_REFUND_NOT_AVAILABLE)
        (asserts! (not (get refund-approved session-data)) ERR_REFUND_NOT_AVAILABLE)
        
        (if approve
            (begin
                ;; Return tokens to client
                (try! (as-contract (ft-transfer? mind-token token-amount tx-sender client)))
                ;; Update session status
                (map-set session-payments session-id
                    (merge session-data {
                        refund-approved: true,
                        session-status: SESSION_STATUS_CANCELLED
                    })
                )
            )
            ;; Deny refund - session remains disputed
            (map-set session-payments session-id
                (merge session-data { refund-approved: false })
            )
        )
        
        (ok approve)
    )
)

;; Emergency token access for crisis situations
(define-public (grant-emergency-access (user principal) (amount uint))
    (let
        (
            (admin tx-sender)
            (allocation-id (+ u1 (get-emergency-counter)))
        )
        (asserts! (is-eq admin CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (>= (var-get emergency-fund-balance) amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        ;; Transfer emergency tokens
        (try! (as-contract (ft-transfer? mind-token amount tx-sender user)))
        
        ;; Update emergency fund balance
        (var-set emergency-fund-balance (- (var-get emergency-fund-balance) amount))
        
        ;; Record emergency allocation
        (map-set emergency-allocations allocation-id {
            recipient: user,
            amount: amount,
            reason: "Crisis intervention support",
            allocated-height: stacks-block-height,
            approved-by: admin
        })
        
        ;; Grant emergency access flag
        (let
            ((user-data (default-to
                { total-purchased: u0, total-spent: u0, sessions-attended: u0, 
                  last-activity-height: u0, emergency-access-granted: false }
                (map-get? user-balances user))))
            (map-set user-balances user
                (merge user-data { emergency-access-granted: true })
            )
        )
        
        (ok amount)
    )
)

;; Distribute community rewards
(define-public (distribute-reward (recipient principal) (reward-type uint) (amount uint))
    (let
        (
            (admin tx-sender)
        )
        (asserts! (is-eq admin CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (and (>= reward-type u1) (<= reward-type u4)) ERR_INVALID_AMOUNT)
        
        ;; Mint reward tokens
        (try! (ft-mint? mind-token amount recipient))
        
        ;; Update token supply
        (var-set token-total-supply (+ (var-get token-total-supply) amount))
        
        ;; Update community rewards tracking
        (let
            ((rewards-data (default-to
                { referral-bonus: u0, review-rewards: u0, governance-rewards: u0, 
                  crisis-support-rewards: u0, total-rewards: u0 }
                (map-get? community-rewards recipient))))
            (map-set community-rewards recipient
                (merge rewards-data {
                    total-rewards: (+ (get total-rewards rewards-data) amount),
                    referral-bonus: (if (is-eq reward-type u1) 
                        (+ (get referral-bonus rewards-data) amount) 
                        (get referral-bonus rewards-data)),
                    review-rewards: (if (is-eq reward-type u2) 
                        (+ (get review-rewards rewards-data) amount) 
                        (get review-rewards rewards-data)),
                    governance-rewards: (if (is-eq reward-type u3) 
                        (+ (get governance-rewards rewards-data) amount) 
                        (get governance-rewards rewards-data)),
                    crisis-support-rewards: (if (is-eq reward-type u4) 
                        (+ (get crisis-support-rewards rewards-data) amount) 
                        (get crisis-support-rewards rewards-data))
                })
            )
        )
        
        (ok amount)
    )
)

;; read only functions

;; Standard SIP-010 functions
(define-read-only (get-name)
    (ok TOKEN_NAME)
)

(define-read-only (get-symbol)
    (ok TOKEN_SYMBOL)
)

(define-read-only (get-decimals)
    (ok TOKEN_DECIMALS)
)

(define-read-only (get-balance (account principal))
    (ok (ft-get-balance mind-token account))
)

(define-read-only (get-total-supply)
    (ok (ft-get-supply mind-token))
)

(define-read-only (get-token-uri)
    (ok (some TOKEN_URI))
)

;; Session and payment functions
(define-read-only (get-session-info (session-id uint))
    (map-get? session-payments session-id)
)

(define-read-only (get-user-balance-info (user principal))
    (map-get? user-balances user)
)

(define-read-only (get-counselor-earnings (counselor principal))
    (map-get? counselor-earnings counselor)
)

(define-read-only (get-community-rewards (user principal))
    (map-get? community-rewards user)
)

;; Platform statistics
(define-read-only (get-platform-stats)
    {
        total-supply: (ft-get-supply mind-token),
        total-sessions: (var-get session-counter),
        completed-sessions: (var-get total-sessions-completed),
        emergency-fund: (var-get emergency-fund-balance),
        platform-revenue: (var-get platform-revenue)
    }
)

;; Calculate session costs
(define-read-only (get-session-cost (session-type uint))
    (if (is-eq session-type u1) STANDARD_SESSION_COST
        (if (is-eq session-type u2) SPECIALIZED_SESSION_COST
            (if (is-eq session-type u3) GROUP_SESSION_COST
                (if (is-eq session-type u4) CRISIS_SESSION_COST
                    u0
                )
            )
        )
    )
)

;; Check if user has emergency access
(define-read-only (has-emergency-access (user principal))
    (default-to false 
        (get emergency-access-granted 
            (map-get? user-balances user)
        )
    )
)

;; private functions

;; Get purchase counter (simplified)
(define-private (get-purchase-counter)
    ;; In a full implementation, this would track actual purchase IDs
    (var-get session-counter)
)

;; Get emergency allocation counter (simplified)
(define-private (get-emergency-counter)
    ;; In a full implementation, this would track actual allocation IDs
    u0
)
