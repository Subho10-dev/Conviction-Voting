;; Conviction Voting Contract
;; A continuous voting mechanism where vote strength increases over time through conviction weighting
;; Allows for more democratic decision-making by giving dedicated supporters more influence

;; Define the contract owner
(define-constant contract-owner tx-sender)

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-proposal-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-already-voted (err u103))

;; Data structures
(define-map proposals 
  { proposal-id: uint }
  { 
    title: (string-ascii 50),
    description: (string-ascii 200),
    total-conviction: uint,
    created-at: uint,
    is-active: bool
  })

(define-map user-votes
  { voter: principal, proposal-id: uint }
  {
    initial-vote-weight: uint,
    vote-start-block: uint,
    is-active: bool
  })

;; State variables
(define-data-var next-proposal-id uint u1)

;; Function 1: Cast Vote with Conviction
;; Users can vote on proposals, and their conviction grows over time
(define-public (cast-conviction-vote (proposal-id uint) (vote-weight uint))
  (begin
    ;; Validate inputs
    (asserts! (> vote-weight u0) err-invalid-amount)
    (asserts! (is-some (map-get? proposals {proposal-id: proposal-id})) err-proposal-not-found)
    
    ;; Check if user hasn't already voted on this proposal
    (asserts! (is-none (map-get? user-votes {voter: tx-sender, proposal-id: proposal-id})) err-already-voted)
    
    ;; Record the user's vote with timestamp
    (map-set user-votes 
      {voter: tx-sender, proposal-id: proposal-id}
      {
        initial-vote-weight: vote-weight,
        vote-start-block: block-height,
        is-active: true
      })
    
    ;; Calculate initial conviction (starts with base vote weight)
    (let ((current-conviction (calculate-conviction vote-weight block-height)))
      ;; Update proposal's total conviction
      (match (map-get? proposals {proposal-id: proposal-id})
        proposal-data 
        (map-set proposals 
          {proposal-id: proposal-id}
          (merge proposal-data 
            {total-conviction: (+ (get total-conviction proposal-data) current-conviction)}))
        false))
    
    (ok true)))

;; Function 2: Create Proposal
;; Allows users to create new proposals for conviction voting
(define-public (create-proposal (title (string-ascii 50)) (description (string-ascii 200)))
  (let ((proposal-id (var-get next-proposal-id)))
    ;; Create new proposal
    (map-set proposals
      {proposal-id: proposal-id}
      {
        title: title,
        description: description,
        total-conviction: u0,
        created-at: block-height,
        is-active: true
      })
    
    ;; Increment proposal counter
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)))

;; Helper function to calculate conviction based on time held
;; Conviction grows quadratically with time (blocks held)
(define-private (calculate-conviction (initial-weight uint) (start-block uint))
  (let ((blocks-held (- block-height start-block)))
    ;; Conviction = initial_weight * sqrt(blocks_held + 1)
    ;; Using simplified quadratic growth: weight * (1 + blocks_held/100)
    (/ (* initial-weight (+ u100 blocks-held)) u100)))

;; Read-only functions for querying data

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals {proposal-id: proposal-id}))

;; Get user's vote on a specific proposal with current conviction
(define-read-only (get-user-conviction (voter principal) (proposal-id uint))
  (match (map-get? user-votes {voter: voter, proposal-id: proposal-id})
    vote-data
    (let ((current-conviction 
           (calculate-conviction 
             (get initial-vote-weight vote-data)
             (get vote-start-block vote-data))))
      (some {
        initial-weight: (get initial-vote-weight vote-data),
        start-block: (get vote-start-block vote-data),
        current-conviction: current-conviction,
        blocks-held: (- block-height (get vote-start-block vote-data))
      }))
    none))

;; Get total number of proposals
(define-read-only (get-proposal-count)
  (- (var-get next-proposal-id) u1))