;; Enhanced Time-Based Surprise Airdrop Smart Contract - Refactored
;; This contract manages scheduled airdrops with surprise reward elements

;; CONTRACT CONSTANTS
(define-constant SMART-CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-AIRDROP-CAMPAIGN-NOT-FOUND (err u101))
(define-constant ERR-AIRDROP-CAMPAIGN-NOT-ACTIVE (err u102))
(define-constant ERR-TOKENS-ALREADY-CLAIMED (err u103))
(define-constant ERR-PARTICIPANT-NOT-ELIGIBLE (err u104))
(define-constant ERR-INSUFFICIENT-CONTRACT-BALANCE (err u105))
(define-constant ERR-AIRDROP-CAMPAIGN-EXPIRED (err u106))
(define-constant ERR-INVALID-TOKEN-AMOUNT (err u107))
(define-constant ERR-INVALID-TIME-PARAMETER (err u108))
(define-constant ERR-INVALID-PARTICIPANT-ADDRESS (err u109))

;; STATE VARIABLES
(define-data-var next-campaign-identifier uint u1)
(define-data-var total-smart-contract-balance uint u0)

;; DATA STORAGE MAPS
(define-map airdrop-campaign-registry
  { campaign-identifier: uint }
  {
    campaign-creator-address: principal,
    total-reward-token-allocation: uint,
    campaign-launch-block-height: uint,
    campaign-expiration-block-height: uint,
    maximum-eligible-participants: uint,
    current-registered-participants: uint,
    campaign-operational-status: bool,
    dynamic-surprise-reward-multiplier: uint
  }
)

(define-map participant-token-claim-history
  { campaign-identifier: uint, participant-wallet-address: principal }
  { 
    token-claim-completion-status: bool, 
    claim-execution-block-height: uint, 
    distributed-token-quantity: uint 
  }
)

(define-map campaign-eligible-participant-registry
  { campaign-identifier: uint, participant-wallet-address: principal }
  { participant-registration-eligibility: bool }
)

;; PRIVATE VALIDATION FUNCTIONS
(define-private (validate-campaign-identifier-exists (campaign-identifier uint))
  (and 
    (> campaign-identifier u0) 
    (< campaign-identifier (var-get next-campaign-identifier))
  )
)

(define-private (validate-participant-wallet-address (participant-wallet-address principal))
  (not (is-eq participant-wallet-address 'ST000000000000000000002AMW42H))
)

;; PUBLIC CAMPAIGN MANAGEMENT FUNCTIONS

;; Create a new time-based surprise airdrop campaign
(define-public (initialize-new-airdrop-campaign 
  (total-reward-token-allocation uint) 
  (campaign-launch-block-height uint) 
  (campaign-expiration-block-height uint) 
  (maximum-eligible-participants uint)
  (dynamic-surprise-reward-multiplier uint))
  (let 
    (
      (new-campaign-identifier (var-get next-campaign-identifier))
      (current-blockchain-height stacks-block-height)
    )
    ;; Input validation checks
    (asserts! (> total-reward-token-allocation u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (> campaign-launch-block-height current-blockchain-height) ERR-INVALID-TIME-PARAMETER)
    (asserts! (> campaign-expiration-block-height campaign-launch-block-height) ERR-INVALID-TIME-PARAMETER)
    (asserts! (> maximum-eligible-participants u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (and (>= dynamic-surprise-reward-multiplier u1) (<= dynamic-surprise-reward-multiplier u100)) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Store new airdrop campaign data
    (map-set airdrop-campaign-registry
      { campaign-identifier: new-campaign-identifier }
      {
        campaign-creator-address: tx-sender,
        total-reward-token-allocation: total-reward-token-allocation,
        campaign-launch-block-height: campaign-launch-block-height,
        campaign-expiration-block-height: campaign-expiration-block-height,
        maximum-eligible-participants: maximum-eligible-participants,
        current-registered-participants: u0,
        campaign-operational-status: true,
        dynamic-surprise-reward-multiplier: dynamic-surprise-reward-multiplier
      }
    )
    
    ;; Update contract state
    (var-set next-campaign-identifier (+ new-campaign-identifier u1))
    (var-set total-smart-contract-balance (+ (var-get total-smart-contract-balance) total-reward-token-allocation))
    
    (ok new-campaign-identifier)
  )
)

;; Add a single eligible participant to an airdrop campaign
(define-public (register-single-eligible-participant (campaign-identifier uint) (participant-wallet-address principal))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
    )
    ;; Comprehensive validation
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (validate-participant-wallet-address participant-wallet-address) ERR-INVALID-PARTICIPANT-ADDRESS)
    ;; Authorization check - only campaign creator
    (asserts! (is-eq tx-sender (get campaign-creator-address campaign-configuration-data)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Add participant to eligibility list
    (map-set campaign-eligible-participant-registry
      { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address }
      { participant-registration-eligibility: true }
    )
    
    (ok true)
  )
)

;; Add multiple eligible participants in batch (supports up to 5 participants)
(define-public (register-multiple-eligible-participants 
  (campaign-identifier uint) 
  (primary-participant-address principal) 
  (secondary-participant-address (optional principal))
  (tertiary-participant-address (optional principal))
  (quaternary-participant-address (optional principal))
  (quinary-participant-address (optional principal)))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
    )
    ;; Comprehensive validation
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (validate-participant-wallet-address primary-participant-address) ERR-INVALID-PARTICIPANT-ADDRESS)
    ;; Authorization check - only campaign creator
    (asserts! (is-eq tx-sender (get campaign-creator-address campaign-configuration-data)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Add primary participant (required)
    (map-set campaign-eligible-participant-registry
      { campaign-identifier: campaign-identifier, participant-wallet-address: primary-participant-address }
      { participant-registration-eligibility: true }
    )
    
    ;; Process optional participants
    (match secondary-participant-address
      second-participant-wallet (if (validate-participant-wallet-address second-participant-wallet)
           (map-set campaign-eligible-participant-registry
             { campaign-identifier: campaign-identifier, participant-wallet-address: second-participant-wallet }
             { participant-registration-eligibility: true })
           true)
      true)
    
    (match tertiary-participant-address
      third-participant-wallet (if (validate-participant-wallet-address third-participant-wallet)
           (map-set campaign-eligible-participant-registry
             { campaign-identifier: campaign-identifier, participant-wallet-address: third-participant-wallet }
             { participant-registration-eligibility: true })
           true)
      true)
    
    (match quaternary-participant-address
      fourth-participant-wallet (if (validate-participant-wallet-address fourth-participant-wallet)
           (map-set campaign-eligible-participant-registry
             { campaign-identifier: campaign-identifier, participant-wallet-address: fourth-participant-wallet }
             { participant-registration-eligibility: true })
           true)
      true)
    
    (match quinary-participant-address
      fifth-participant-wallet (if (validate-participant-wallet-address fifth-participant-wallet)
           (map-set campaign-eligible-participant-registry
             { campaign-identifier: campaign-identifier, participant-wallet-address: fifth-participant-wallet }
             { participant-registration-eligibility: true })
           true)
      true)
    
    (ok true)
  )
)

;; PUBLIC CLAIM FUNCTIONS
;; Claim airdrop tokens with surprise reward calculation
(define-public (execute-token-claim-process (campaign-identifier uint))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
      (current-blockchain-height stacks-block-height)
      (token-claiming-participant tx-sender)
      (participant-claim-record-key { campaign-identifier: campaign-identifier, participant-wallet-address: token-claiming-participant })
      (existing-claim-transaction-record (map-get? participant-token-claim-history participant-claim-record-key))
      (participant-eligibility-verification (map-get? campaign-eligible-participant-registry { campaign-identifier: campaign-identifier, participant-wallet-address: token-claiming-participant }))
    )
    
    ;; Comprehensive claim validation
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (get campaign-operational-status campaign-configuration-data) ERR-AIRDROP-CAMPAIGN-NOT-ACTIVE)
    (asserts! (>= current-blockchain-height (get campaign-launch-block-height campaign-configuration-data)) ERR-AIRDROP-CAMPAIGN-NOT-ACTIVE)
    (asserts! (<= current-blockchain-height (get campaign-expiration-block-height campaign-configuration-data)) ERR-AIRDROP-CAMPAIGN-EXPIRED)
    (asserts! (is-none existing-claim-transaction-record) ERR-TOKENS-ALREADY-CLAIMED)
    (asserts! (is-some participant-eligibility-verification) ERR-PARTICIPANT-NOT-ELIGIBLE)
    (asserts! (< (get current-registered-participants campaign-configuration-data) (get maximum-eligible-participants campaign-configuration-data)) ERR-AIRDROP-CAMPAIGN-NOT-ACTIVE)
    
    ;; Calculate surprise reward amount
    (let 
      (
        (base-token-reward-amount (/ (get total-reward-token-allocation campaign-configuration-data) (get maximum-eligible-participants campaign-configuration-data)))
        (calculated-surprise-reward-multiplier (compute-dynamic-surprise-reward-multiplier campaign-identifier current-blockchain-height))
        (final-distributed-token-amount (/ (* base-token-reward-amount calculated-surprise-reward-multiplier) u100))
      )
      
      ;; Ensure sufficient contract balance
      (asserts! (<= final-distributed-token-amount (var-get total-smart-contract-balance)) ERR-INSUFFICIENT-CONTRACT-BALANCE)
      
      ;; Record the successful claim
      (map-set participant-token-claim-history
        participant-claim-record-key
        {
          token-claim-completion-status: true,
          claim-execution-block-height: current-blockchain-height,
          distributed-token-quantity: final-distributed-token-amount
        }
      )
      
      ;; Update campaign participant count
      (map-set airdrop-campaign-registry
        { campaign-identifier: campaign-identifier }
        (merge campaign-configuration-data { current-registered-participants: (+ (get current-registered-participants campaign-configuration-data) u1) })
      )
      
      ;; Update contract balance
      (var-set total-smart-contract-balance (- (var-get total-smart-contract-balance) final-distributed-token-amount))
      
      (ok final-distributed-token-amount)
    )
  )
)

;; PRIVATE REWARD CALCULATION FUNCTIONS
;; Calculate dynamic surprise reward multiplier
(define-private (compute-dynamic-surprise-reward-multiplier (campaign-identifier uint) (current-blockchain-height uint))
  (let 
    (
      (campaign-configuration-data (unwrap-panic (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })))
      (time-based-randomization-factor (mod current-blockchain-height u100))
      (configured-dynamic-surprise-factor (get dynamic-surprise-reward-multiplier campaign-configuration-data))
      (participant-count-randomization-factor (mod (get current-registered-participants campaign-configuration-data) u50))
    )
    ;; Generate pseudo-random multiplier between 50-150%
    (+ u50 (mod (+ time-based-randomization-factor configured-dynamic-surprise-factor participant-count-randomization-factor) u100))
  )
)

;; PUBLIC CAMPAIGN MANAGEMENT FUNCTIONS
;; Deactivate an airdrop campaign (creator only)
(define-public (deactivate-airdrop-campaign-operations (campaign-identifier uint))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
    )
    ;; Validation and authorization
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator-address campaign-configuration-data)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Update campaign status
    (map-set airdrop-campaign-registry
      { campaign-identifier: campaign-identifier }
      (merge campaign-configuration-data { campaign-operational-status: false })
    )
    
    (ok true)
  )
)

;; Emergency fund withdrawal (contract owner only)
(define-public (execute-emergency-fund-withdrawal (withdrawal-token-amount uint))
  (begin
    (asserts! (is-eq tx-sender SMART-CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= withdrawal-token-amount (var-get total-smart-contract-balance)) ERR-INSUFFICIENT-CONTRACT-BALANCE)
    
    (var-set total-smart-contract-balance (- (var-get total-smart-contract-balance) withdrawal-token-amount))
    (ok withdrawal-token-amount)
  )
)

;; Update campaign parameters (creator only, before start time)
(define-public (modify-campaign-surprise-reward-multiplier 
  (campaign-identifier uint) 
  (updated-surprise-reward-multiplier uint))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
      (current-blockchain-height stacks-block-height)
    )
    ;; Validation and authorization
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator-address campaign-configuration-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (< current-blockchain-height (get campaign-launch-block-height campaign-configuration-data)) ERR-INVALID-TIME-PARAMETER)
    (asserts! (and (>= updated-surprise-reward-multiplier u1) (<= updated-surprise-reward-multiplier u100)) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Update campaign surprise factor
    (map-set airdrop-campaign-registry
      { campaign-identifier: campaign-identifier }
      (merge campaign-configuration-data { dynamic-surprise-reward-multiplier: updated-surprise-reward-multiplier })
    )
    
    (ok true)
  )
)

;; Extend campaign duration (creator only)
(define-public (extend-campaign-operational-duration (campaign-identifier uint) (updated-campaign-expiration-block-height uint))
  (let 
    (
      (campaign-configuration-data (unwrap! (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier }) ERR-AIRDROP-CAMPAIGN-NOT-FOUND))
    )
    ;; Validation and authorization
    (asserts! (validate-campaign-identifier-exists campaign-identifier) ERR-AIRDROP-CAMPAIGN-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator-address campaign-configuration-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> updated-campaign-expiration-block-height (get campaign-expiration-block-height campaign-configuration-data)) ERR-INVALID-TIME-PARAMETER)
    
    ;; Update campaign end time
    (map-set airdrop-campaign-registry
      { campaign-identifier: campaign-identifier }
      (merge campaign-configuration-data { campaign-expiration-block-height: updated-campaign-expiration-block-height })
    )
    
    (ok true)
  )
)

;; READ-ONLY QUERY FUNCTIONS
;; Get complete airdrop campaign details
(define-read-only (retrieve-airdrop-campaign-configuration (campaign-identifier uint))
  (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
)

;; Check if participant has claimed tokens
(define-read-only (verify-participant-token-claim-status (campaign-identifier uint) (participant-wallet-address principal))
  (is-some (map-get? participant-token-claim-history { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address }))
)

;; Get participant's claim details
(define-read-only (retrieve-participant-claim-transaction-details (campaign-identifier uint) (participant-wallet-address principal))
  (map-get? participant-token-claim-history { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address })
)

;; Check participant eligibility status
(define-read-only (verify-participant-campaign-eligibility (campaign-identifier uint) (participant-wallet-address principal))
  (is-some (map-get? campaign-eligible-participant-registry { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address }))
)

;; Get current contract balance
(define-read-only (retrieve-total-smart-contract-balance)
  (var-get total-smart-contract-balance)
)

;; Get next available airdrop identifier
(define-read-only (retrieve-next-available-campaign-identifier)
  (var-get next-campaign-identifier)
)

;; Check if airdrop campaign is currently active and accepting claims
(define-read-only (verify-airdrop-campaign-operational-status (campaign-identifier uint))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data 
    (let 
      (
        (current-blockchain-height stacks-block-height)
      )
      (and 
        (get campaign-operational-status campaign-configuration-data)
        (>= current-blockchain-height (get campaign-launch-block-height campaign-configuration-data))
        (<= current-blockchain-height (get campaign-expiration-block-height campaign-configuration-data))
        (< (get current-registered-participants campaign-configuration-data) (get maximum-eligible-participants campaign-configuration-data))
      )
    )
    false
  )
)

;; Get remaining participant slots in campaign
(define-read-only (calculate-remaining-participant-allocation-slots (campaign-identifier uint))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data 
    (- (get maximum-eligible-participants campaign-configuration-data) (get current-registered-participants campaign-configuration-data))
    u0
  )
)

;; Calculate estimated reward for current conditions
(define-read-only (estimate-current-token-reward-distribution (campaign-identifier uint))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data 
    (let 
      (
        (base-token-reward-amount (/ (get total-reward-token-allocation campaign-configuration-data) (get maximum-eligible-participants campaign-configuration-data)))
        (current-blockchain-height stacks-block-height)
        (calculated-surprise-reward-multiplier (compute-dynamic-surprise-reward-multiplier campaign-identifier current-blockchain-height))
      )
      (/ (* base-token-reward-amount calculated-surprise-reward-multiplier) u100)
    )
    u0
  )
)

;; Get comprehensive campaign statistics
(define-read-only (retrieve-comprehensive-campaign-analytics (campaign-identifier uint))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data
    (let
      (
        (total-reward-token-allocation (get total-reward-token-allocation campaign-configuration-data))
        (current-registered-participants (get current-registered-participants campaign-configuration-data))
        (maximum-eligible-participants (get maximum-eligible-participants campaign-configuration-data))
        (participation-completion-percentage-rate (if (> maximum-eligible-participants u0) 
                              (/ (* current-registered-participants u100) maximum-eligible-participants) 
                              u0))
        (estimated-distributed-token-quantity (- total-reward-token-allocation 
                             (* (- maximum-eligible-participants current-registered-participants) 
                                (/ total-reward-token-allocation maximum-eligible-participants))))
      )
      (some {
        total-reward-token-allocation: total-reward-token-allocation,
        current-registered-participants: current-registered-participants,
        maximum-eligible-participants: maximum-eligible-participants,
        participation-completion-percentage-rate: participation-completion-percentage-rate,
        estimated-distributed-token-quantity: estimated-distributed-token-quantity,
        campaign-operational-status: (get campaign-operational-status campaign-configuration-data),
        dynamic-surprise-reward-multiplier: (get dynamic-surprise-reward-multiplier campaign-configuration-data)
      })
    )
    none
  )
)

;; Get contract owner address
(define-read-only (retrieve-smart-contract-owner-address)
  SMART-CONTRACT-OWNER
)

;; Get total number of campaigns created
(define-read-only (retrieve-total-campaigns-created-count)
  (- (var-get next-campaign-identifier) u1)
)

;; Check if campaign is claimable by specific participant
(define-read-only (verify-campaign-token-claimability-for-participant (campaign-identifier uint) (participant-wallet-address principal))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data
    (let
      (
        (current-blockchain-height stacks-block-height)
        (participant-eligibility-verification-status (is-some (map-get? campaign-eligible-participant-registry { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address })))
        (participant-token-claim-completion-status (is-some (map-get? participant-token-claim-history { campaign-identifier: campaign-identifier, participant-wallet-address: participant-wallet-address })))
      )
      (and
        (get campaign-operational-status campaign-configuration-data)
        (>= current-blockchain-height (get campaign-launch-block-height campaign-configuration-data))
        (<= current-blockchain-height (get campaign-expiration-block-height campaign-configuration-data))
        (< (get current-registered-participants campaign-configuration-data) (get maximum-eligible-participants campaign-configuration-data))
        participant-eligibility-verification-status
        (not participant-token-claim-completion-status)
      )
    )
    false
  )
)

;; Get campaign time status
(define-read-only (retrieve-campaign-temporal-operational-status (campaign-identifier uint))
  (match (map-get? airdrop-campaign-registry { campaign-identifier: campaign-identifier })
    campaign-configuration-data
    (let
      (
        (current-blockchain-height stacks-block-height)
        (campaign-launch-block-height (get campaign-launch-block-height campaign-configuration-data))
        (campaign-expiration-block-height (get campaign-expiration-block-height campaign-configuration-data))
      )
      (if (< current-blockchain-height campaign-launch-block-height)
        "campaign-not-yet-launched"
        (if (<= current-blockchain-height campaign-expiration-block-height)
          "campaign-currently-active"
          "campaign-has-expired"
        )
      )
    )
    "campaign-not-found"
  )
)