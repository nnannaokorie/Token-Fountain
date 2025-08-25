;; Enhanced Time-Based Surprise Airdrop Smart Contract
;; This contract manages scheduled airdrops with surprise reward elements

;;  CONTRACT CONSTANTS
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERROR-UNAUTHORIZED (err u100))
(define-constant ERROR-AIRDROP-NOT-FOUND (err u101))
(define-constant ERROR-AIRDROP-NOT-ACTIVE (err u102))
(define-constant ERROR-ALREADY-CLAIMED (err u103))
(define-constant ERROR-NOT-ELIGIBLE (err u104))
(define-constant ERROR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERROR-AIRDROP-EXPIRED (err u106))
(define-constant ERROR-INVALID-AMOUNT (err u107))
(define-constant ERROR-INVALID-TIME (err u108))
(define-constant ERROR-INVALID-PARTICIPANT (err u109))

;;  STATE VARIABLES
(define-data-var next-airdrop-identifier uint u1)
(define-data-var total-contract-balance uint u0)

;;  DATA STORAGE MAPS 
(define-map airdrop-campaign-details
  { airdrop-identifier: uint }
  {
    campaign-creator: principal,
    total-token-allocation: uint,
    campaign-start-time: uint,
    campaign-end-time: uint,
    maximum-participant-count: uint,
    current-participant-count: uint,
    campaign-active-status: bool,
    surprise-reward-factor: uint
  }
)

(define-map participant-claim-records
  { airdrop-identifier: uint, participant-address: principal }
  { 
    has-claimed-tokens: bool, 
    claim-timestamp: uint, 
    received-token-amount: uint 
  }
)

(define-map eligible-participant-list
  { airdrop-identifier: uint, participant-address: principal }
  { participant-eligibility-status: bool }
)

;;  PRIVATE VALIDATION FUNCTIONS 
(define-private (validate-airdrop-identifier (airdrop-identifier uint))
  (and 
    (> airdrop-identifier u0) 
    (< airdrop-identifier (var-get next-airdrop-identifier))
  )
)

(define-private (validate-participant-address (participant-address principal))
  (not (is-eq participant-address 'ST000000000000000000002AMW42H))
)

;;  PUBLIC CAMPAIGN MANAGEMENT FUNCTIONS 

;; Create a new time-based surprise airdrop campaign
(define-public (create-airdrop-campaign 
  (total-token-allocation uint) 
  (campaign-start-time uint) 
  (campaign-end-time uint) 
  (maximum-participant-count uint)
  (surprise-reward-factor uint))
  (let 
    (
      (new-airdrop-identifier (var-get next-airdrop-identifier))
      (current-block-height stacks-block-height)
    )
    ;; Input validation checks
    (asserts! (> total-token-allocation u0) ERROR-INVALID-AMOUNT)
    (asserts! (> campaign-start-time current-block-height) ERROR-INVALID-TIME)
    (asserts! (> campaign-end-time campaign-start-time) ERROR-INVALID-TIME)
    (asserts! (> maximum-participant-count u0) ERROR-INVALID-AMOUNT)
    (asserts! (and (>= surprise-reward-factor u1) (<= surprise-reward-factor u100)) ERROR-INVALID-AMOUNT)
    
    ;; Store new airdrop campaign data
    (map-set airdrop-campaign-details
      { airdrop-identifier: new-airdrop-identifier }
      {
        campaign-creator: tx-sender,
        total-token-allocation: total-token-allocation,
        campaign-start-time: campaign-start-time,
        campaign-end-time: campaign-end-time,
        maximum-participant-count: maximum-participant-count,
        current-participant-count: u0,
        campaign-active-status: true,
        surprise-reward-factor: surprise-reward-factor
      }
    )
    
    ;; Update contract state
    (var-set next-airdrop-identifier (+ new-airdrop-identifier u1))
    (var-set total-contract-balance (+ (var-get total-contract-balance) total-token-allocation))
    
    (ok new-airdrop-identifier)
  )
)

;; Add a single eligible participant to an airdrop campaign
(define-public (add-eligible-participant-to-campaign (airdrop-identifier uint) (participant-address principal))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
    )
    ;; Comprehensive validation
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (validate-participant-address participant-address) ERROR-INVALID-PARTICIPANT)
    ;; Authorization check - only campaign creator
    (asserts! (is-eq tx-sender (get campaign-creator campaign-details)) ERROR-UNAUTHORIZED)
    
    ;; Add participant to eligibility list
    (map-set eligible-participant-list
      { airdrop-identifier: airdrop-identifier, participant-address: participant-address }
      { participant-eligibility-status: true }
    )
    
    (ok true)
  )
)

;; Add multiple eligible participants in batch (supports up to 5 participants)
(define-public (add-multiple-eligible-participants 
  (airdrop-identifier uint) 
  (primary-participant principal) 
  (secondary-participant (optional principal))
  (tertiary-participant (optional principal))
  (quaternary-participant (optional principal))
  (quinary-participant (optional principal)))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
    )
    ;; Comprehensive validation
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (validate-participant-address primary-participant) ERROR-INVALID-PARTICIPANT)
    ;; Authorization check - only campaign creator
    (asserts! (is-eq tx-sender (get campaign-creator campaign-details)) ERROR-UNAUTHORIZED)
    
    ;; Add primary participant (required)
    (map-set eligible-participant-list
      { airdrop-identifier: airdrop-identifier, participant-address: primary-participant }
      { participant-eligibility-status: true }
    )
    
    ;; Process optional participants
    (match secondary-participant
      participant-two (if (validate-participant-address participant-two)
           (map-set eligible-participant-list
             { airdrop-identifier: airdrop-identifier, participant-address: participant-two }
             { participant-eligibility-status: true })
           true)
      true)
    
    (match tertiary-participant
      participant-three (if (validate-participant-address participant-three)
           (map-set eligible-participant-list
             { airdrop-identifier: airdrop-identifier, participant-address: participant-three }
             { participant-eligibility-status: true })
           true)
      true)
    
    (match quaternary-participant
      participant-four (if (validate-participant-address participant-four)
           (map-set eligible-participant-list
             { airdrop-identifier: airdrop-identifier, participant-address: participant-four }
             { participant-eligibility-status: true })
           true)
      true)
    
    (match quinary-participant
      participant-five (if (validate-participant-address participant-five)
           (map-set eligible-participant-list
             { airdrop-identifier: airdrop-identifier, participant-address: participant-five }
             { participant-eligibility-status: true })
           true)
      true)
    
    (ok true)
  )
)

;;  PUBLIC CLAIM FUNCTIONS 
;; Claim airdrop tokens with surprise reward calculation
(define-public (claim-airdrop-tokens (airdrop-identifier uint))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
      (current-block-height stacks-block-height)
      (claiming-participant tx-sender)
      (claim-record-key { airdrop-identifier: airdrop-identifier, participant-address: claiming-participant })
      (existing-claim-record (map-get? participant-claim-records claim-record-key))
      (participant-eligibility (map-get? eligible-participant-list { airdrop-identifier: airdrop-identifier, participant-address: claiming-participant }))
    )
    
    ;; Comprehensive claim validation
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (get campaign-active-status campaign-details) ERROR-AIRDROP-NOT-ACTIVE)
    (asserts! (>= current-block-height (get campaign-start-time campaign-details)) ERROR-AIRDROP-NOT-ACTIVE)
    (asserts! (<= current-block-height (get campaign-end-time campaign-details)) ERROR-AIRDROP-EXPIRED)
    (asserts! (is-none existing-claim-record) ERROR-ALREADY-CLAIMED)
    (asserts! (is-some participant-eligibility) ERROR-NOT-ELIGIBLE)
    (asserts! (< (get current-participant-count campaign-details) (get maximum-participant-count campaign-details)) ERROR-AIRDROP-NOT-ACTIVE)
    
    ;; Calculate surprise reward amount
    (let 
      (
        (base-reward-amount (/ (get total-token-allocation campaign-details) (get maximum-participant-count campaign-details)))
        (surprise-reward-multiplier (calculate-surprise-reward-multiplier airdrop-identifier current-block-height))
        (final-reward-amount (/ (* base-reward-amount surprise-reward-multiplier) u100))
      )
      
      ;; Ensure sufficient contract balance
      (asserts! (<= final-reward-amount (var-get total-contract-balance)) ERROR-INSUFFICIENT-BALANCE)
      
      ;; Record the successful claim
      (map-set participant-claim-records
        claim-record-key
        {
          has-claimed-tokens: true,
          claim-timestamp: current-block-height,
          received-token-amount: final-reward-amount
        }
      )
      
      ;; Update campaign participant count
      (map-set airdrop-campaign-details
        { airdrop-identifier: airdrop-identifier }
        (merge campaign-details { current-participant-count: (+ (get current-participant-count campaign-details) u1) })
      )
      
      ;; Update contract balance
      (var-set total-contract-balance (- (var-get total-contract-balance) final-reward-amount))
      
      (ok final-reward-amount)
    )
  )
)

;;  PRIVATE REWARD CALCULATION FUNCTIONS 
;; Calculate dynamic surprise reward multiplier
(define-private (calculate-surprise-reward-multiplier (airdrop-identifier uint) (current-block-height uint))
  (let 
    (
      (campaign-details (unwrap-panic (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })))
      (time-based-factor (mod current-block-height u100))
      (configured-surprise-factor (get surprise-reward-factor campaign-details))
      (participant-based-factor (mod (get current-participant-count campaign-details) u50))
    )
    ;; Generate pseudo-random multiplier between 50-150%
    (+ u50 (mod (+ time-based-factor configured-surprise-factor participant-based-factor) u100))
  )
)

;;  PUBLIC CAMPAIGN MANAGEMENT FUNCTIONS 
;; Deactivate an airdrop campaign (creator only)
(define-public (deactivate-airdrop-campaign (airdrop-identifier uint))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
    )
    ;; Validation and authorization
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator campaign-details)) ERROR-UNAUTHORIZED)
    
    ;; Update campaign status
    (map-set airdrop-campaign-details
      { airdrop-identifier: airdrop-identifier }
      (merge campaign-details { campaign-active-status: false })
    )
    
    (ok true)
  )
)

;; Emergency fund withdrawal (contract owner only)
(define-public (emergency-withdraw-funds (withdrawal-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERROR-UNAUTHORIZED)
    (asserts! (<= withdrawal-amount (var-get total-contract-balance)) ERROR-INSUFFICIENT-BALANCE)
    
    (var-set total-contract-balance (- (var-get total-contract-balance) withdrawal-amount))
    (ok withdrawal-amount)
  )
)

;; Update campaign parameters (creator only, before start time)
(define-public (update-campaign-surprise-factor 
  (airdrop-identifier uint) 
  (new-surprise-reward-factor uint))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
      (current-block-height stacks-block-height)
    )
    ;; Validation and authorization
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator campaign-details)) ERROR-UNAUTHORIZED)
    (asserts! (< current-block-height (get campaign-start-time campaign-details)) ERROR-INVALID-TIME)
    (asserts! (and (>= new-surprise-reward-factor u1) (<= new-surprise-reward-factor u100)) ERROR-INVALID-AMOUNT)
    
    ;; Update campaign surprise factor
    (map-set airdrop-campaign-details
      { airdrop-identifier: airdrop-identifier }
      (merge campaign-details { surprise-reward-factor: new-surprise-reward-factor })
    )
    
    (ok true)
  )
)

;; Extend campaign duration (creator only)
(define-public (extend-campaign-duration (airdrop-identifier uint) (new-campaign-end-time uint))
  (let 
    (
      (campaign-details (unwrap! (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier }) ERROR-AIRDROP-NOT-FOUND))
    )
    ;; Validation and authorization
    (asserts! (validate-airdrop-identifier airdrop-identifier) ERROR-AIRDROP-NOT-FOUND)
    (asserts! (is-eq tx-sender (get campaign-creator campaign-details)) ERROR-UNAUTHORIZED)
    (asserts! (> new-campaign-end-time (get campaign-end-time campaign-details)) ERROR-INVALID-TIME)
    
    ;; Update campaign end time
    (map-set airdrop-campaign-details
      { airdrop-identifier: airdrop-identifier }
      (merge campaign-details { campaign-end-time: new-campaign-end-time })
    )
    
    (ok true)
  )
)

;;  READ-ONLY QUERY FUNCTIONS 
;; Get complete airdrop campaign details
(define-read-only (get-airdrop-campaign-details (airdrop-identifier uint))
  (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
)

;; Check if participant has claimed tokens
(define-read-only (has-participant-claimed-tokens (airdrop-identifier uint) (participant-address principal))
  (is-some (map-get? participant-claim-records { airdrop-identifier: airdrop-identifier, participant-address: participant-address }))
)

;; Get participant's claim details
(define-read-only (get-participant-claim-details (airdrop-identifier uint) (participant-address principal))
  (map-get? participant-claim-records { airdrop-identifier: airdrop-identifier, participant-address: participant-address })
)

;; Check participant eligibility status
(define-read-only (check-participant-eligibility (airdrop-identifier uint) (participant-address principal))
  (is-some (map-get? eligible-participant-list { airdrop-identifier: airdrop-identifier, participant-address: participant-address }))
)

;; Get current contract balance
(define-read-only (get-total-contract-balance)
  (var-get total-contract-balance)
)

;; Get next available airdrop identifier
(define-read-only (get-next-airdrop-identifier)
  (var-get next-airdrop-identifier)
)

;; Check if airdrop campaign is currently active and accepting claims
(define-read-only (is-airdrop-campaign-active (airdrop-identifier uint))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details 
    (let 
      (
        (current-block-height stacks-block-height)
      )
      (and 
        (get campaign-active-status campaign-details)
        (>= current-block-height (get campaign-start-time campaign-details))
        (<= current-block-height (get campaign-end-time campaign-details))
        (< (get current-participant-count campaign-details) (get maximum-participant-count campaign-details))
      )
    )
    false
  )
)

;; Get remaining participant slots in campaign
(define-read-only (get-remaining-participant-slots (airdrop-identifier uint))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details 
    (- (get maximum-participant-count campaign-details) (get current-participant-count campaign-details))
    u0
  )
)

;; Calculate estimated reward for current conditions
(define-read-only (estimate-current-reward (airdrop-identifier uint))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details 
    (let 
      (
        (base-reward-amount (/ (get total-token-allocation campaign-details) (get maximum-participant-count campaign-details)))
        (current-block-height stacks-block-height)
        (surprise-reward-multiplier (calculate-surprise-reward-multiplier airdrop-identifier current-block-height))
      )
      (/ (* base-reward-amount surprise-reward-multiplier) u100)
    )
    u0
  )
)

;; Get comprehensive campaign statistics
(define-read-only (get-comprehensive-campaign-statistics (airdrop-identifier uint))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details
    (let
      (
        (total-token-allocation (get total-token-allocation campaign-details))
        (current-participant-count (get current-participant-count campaign-details))
        (maximum-participant-count (get maximum-participant-count campaign-details))
        (participation-completion-rate (if (> maximum-participant-count u0) 
                              (/ (* current-participant-count u100) maximum-participant-count) 
                              u0))
        (estimated-tokens-distributed (- total-token-allocation 
                             (* (- maximum-participant-count current-participant-count) 
                                (/ total-token-allocation maximum-participant-count))))
      )
      (some {
        total-token-allocation: total-token-allocation,
        current-participant-count: current-participant-count,
        maximum-participant-count: maximum-participant-count,
        participation-completion-rate: participation-completion-rate,
        estimated-tokens-distributed: estimated-tokens-distributed,
        campaign-active-status: (get campaign-active-status campaign-details),
        surprise-reward-factor: (get surprise-reward-factor campaign-details)
      })
    )
    none
  )
)

;; Get contract owner address
(define-read-only (get-contract-owner-address)
  CONTRACT-OWNER
)

;; Get total number of campaigns created
(define-read-only (get-total-campaigns-created)
  (- (var-get next-airdrop-identifier) u1)
)

;; Check if campaign is claimable by specific participant
(define-read-only (is-campaign-claimable-by-participant (airdrop-identifier uint) (participant-address principal))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details
    (let
      (
        (current-block-height stacks-block-height)
        (participant-is-eligible (is-some (map-get? eligible-participant-list { airdrop-identifier: airdrop-identifier, participant-address: participant-address })))
        (participant-has-claimed (is-some (map-get? participant-claim-records { airdrop-identifier: airdrop-identifier, participant-address: participant-address })))
      )
      (and
        (get campaign-active-status campaign-details)
        (>= current-block-height (get campaign-start-time campaign-details))
        (<= current-block-height (get campaign-end-time campaign-details))
        (< (get current-participant-count campaign-details) (get maximum-participant-count campaign-details))
        participant-is-eligible
        (not participant-has-claimed)
      )
    )
    false
  )
)

;; Get campaign time status
(define-read-only (get-campaign-time-status (airdrop-identifier uint))
  (match (map-get? airdrop-campaign-details { airdrop-identifier: airdrop-identifier })
    campaign-details
    (let
      (
        (current-block-height stacks-block-height)
        (campaign-start-time (get campaign-start-time campaign-details))
        (campaign-end-time (get campaign-end-time campaign-details))
      )
      (if (< current-block-height campaign-start-time)
        "not-started"
        (if (<= current-block-height campaign-end-time)
          "active"
          "expired"
        )
      )
    )
    "not-found"
  )
)