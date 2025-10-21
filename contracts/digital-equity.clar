;; Digital Equity Contract
;; Manages affordability programs, privacy protection, digital inclusion,
;; and community governance for the broadband network

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-data (err u203))
(define-constant err-already-exists (err u204))
(define-constant err-insufficient-funds (err u205))
(define-constant err-voting-ended (err u206))
(define-constant err-already-voted (err u207))
(define-constant err-not-eligible (err u208))

;; Data variables
(define-data-var community-name (string-ascii 50) "Community Broadband Collective")
(define-data-var total-members uint u0)
(define-data-var subsidy-fund uint u0)
(define-data-var device-lending-fund uint u0)
(define-data-var governance-quorum uint u100) ;; Minimum votes needed
(define-data-var proposal-counter uint u0)

;; Community member structure
(define-map community-members
  { member-id: principal }
  {
    name: (string-ascii 50),
    address: (string-ascii 100),
    income-level: (string-ascii 20),
    household-size: uint,
    subsidy-eligible: bool,
    current-subsidy: uint,
    joined-at: uint,
    voting-power: uint
  }
)

;; Affordability program structure
(define-map affordability-programs
  { program-id: uint }
  {
    program-name: (string-ascii 50),
    description: (string-ascii 200),
    subsidy-amount: uint,
    income-threshold: uint,
    max-participants: uint,
    current-participants: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Digital inclusion program structure
(define-map inclusion-programs
  { program-id: uint }
  {
    program-type: (string-ascii 30),
    coordinator: principal,
    description: (string-ascii 200),
    capacity: uint,
    enrolled: uint,
    schedule: (string-ascii 100),
    is-active: bool,
    skills-taught: (string-ascii 150)
  }
)

;; Device lending library
(define-map device-inventory
  { device-id: uint }
  {
    device-type: (string-ascii 30),
    brand-model: (string-ascii 50),
    condition: (string-ascii 20),
    available: bool,
    borrowed-by: (optional principal),
    borrowed-at: (optional uint),
    return-due: (optional uint)
  }
)

;; Privacy policy governance
(define-map privacy-policies
  { policy-id: uint }
  {
    policy-name: (string-ascii 50),
    description: (string-ascii 300),
    policy-text: (string-ascii 500),
    created-by: principal,
    created-at: uint,
    is-active: bool,
    approval-votes: uint,
    rejection-votes: uint
  }
)

;; Community governance proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    proposer: principal,
    created-at: uint,
    voting-ends-at: uint,
    proposal-type: (string-ascii 30),
    yes-votes: uint,
    no-votes: uint,
    is-executed: bool,
    required-votes: uint
  }
)

;; Vote tracking
(define-map member-votes
  { member: principal, proposal-id: uint }
  { vote: bool, voted-at: uint }
)

;; Subsidy applications
(define-map subsidy-applications
  { application-id: uint }
  {
    applicant: principal,
    program-id: uint,
    application-data: (string-ascii 200),
    status: (string-ascii 20),
    approved-amount: (optional uint),
    reviewed-by: (optional principal),
    created-at: uint
  }
)

;; Community member registration
(define-public (register-community-member
  (name (string-ascii 50))
  (address (string-ascii 100))
  (income-level (string-ascii 20))
  (household-size uint)
)
  (let
    (
      (member-data {
        name: name,
        address: address,
        income-level: income-level,
        household-size: household-size,
        subsidy-eligible: (is-eq income-level "low"),
        current-subsidy: u0,
        joined-at: stacks-block-height,
        voting-power: u1
      })
    )
    (asserts! (> household-size u0) err-invalid-data)
    (asserts! (is-none (map-get? community-members { member-id: tx-sender })) err-already-exists)
    (map-set community-members { member-id: tx-sender } member-data)
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; Create affordability program
(define-public (create-affordability-program
  (program-name (string-ascii 50))
  (description (string-ascii 200))
  (subsidy-amount uint)
  (income-threshold uint)
  (max-participants uint)
)
  (let
    (
      (program-id (+ (var-get proposal-counter) u1))
      (program-data {
        program-name: program-name,
        description: description,
        subsidy-amount: subsidy-amount,
        income-threshold: income-threshold,
        max-participants: max-participants,
        current-participants: u0,
        is-active: true,
        created-at: stacks-block-height
      })
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> subsidy-amount u0) err-invalid-data)
    (asserts! (> max-participants u0) err-invalid-data)
    (map-set affordability-programs { program-id: program-id } program-data)
    (ok program-id)
  )
)

;; Apply for subsidy program
(define-public (apply-for-subsidy
  (program-id uint)
  (application-data (string-ascii 200))
)
  (let
    (
      (member (unwrap! (map-get? community-members { member-id: tx-sender }) err-not-found))
      (program (unwrap! (map-get? affordability-programs { program-id: program-id }) err-not-found))
      (app-id (+ (var-get proposal-counter) u1))
      (application {
        applicant: tx-sender,
        program-id: program-id,
        application-data: application-data,
        status: "pending",
        approved-amount: none,
        reviewed-by: none,
        created-at: stacks-block-height
      })
    )
    (asserts! (get subsidy-eligible member) err-not-eligible)
    (asserts! (get is-active program) err-invalid-data)
    (asserts! (< (get current-participants program) (get max-participants program)) err-insufficient-funds)
    (map-set subsidy-applications { application-id: app-id } application)
    (ok app-id)
  )
)

;; Approve subsidy application
(define-public (approve-subsidy-application
  (application-id uint)
  (approved-amount uint)
)
  (let
    (
      (application (unwrap! (map-get? subsidy-applications { application-id: application-id }) err-not-found))
      (program (unwrap! (map-get? affordability-programs { program-id: (get program-id application) }) err-not-found))
      (member (unwrap! (map-get? community-members { member-id: (get applicant application) }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application) "pending") err-invalid-data)
    (asserts! (<= approved-amount (get subsidy-amount program)) err-invalid-data)
    (asserts! (>= (var-get subsidy-fund) approved-amount) err-insufficient-funds)
    
    ;; Update application status
    (map-set subsidy-applications
      { application-id: application-id }
      (merge application {
        status: "approved",
        approved-amount: (some approved-amount),
        reviewed-by: (some tx-sender)
      })
    )
    
    ;; Update member subsidy
    (map-set community-members
      { member-id: (get applicant application) }
      (merge member { current-subsidy: (+ (get current-subsidy member) approved-amount) })
    )
    
    ;; Update program participants
    (map-set affordability-programs
      { program-id: (get program-id application) }
      (merge program { current-participants: (+ (get current-participants program) u1) })
    )
    
    ;; Deduct from subsidy fund
    (var-set subsidy-fund (- (var-get subsidy-fund) approved-amount))
    (ok true)
  )
)

;; Create digital inclusion program
(define-public (create-inclusion-program
  (program-type (string-ascii 30))
  (description (string-ascii 200))
  (capacity uint)
  (schedule (string-ascii 100))
  (skills-taught (string-ascii 150))
)
  (let
    (
      (program-id (+ (var-get proposal-counter) u1))
      (program-data {
        program-type: program-type,
        coordinator: tx-sender,
        description: description,
        capacity: capacity,
        enrolled: u0,
        schedule: schedule,
        is-active: true,
        skills-taught: skills-taught
      })
    )
    (asserts! (> capacity u0) err-invalid-data)
    (map-set inclusion-programs { program-id: program-id } program-data)
    (ok program-id)
  )
)

;; Enroll in digital inclusion program
(define-public (enroll-in-program
  (program-id uint)
)
  (let
    (
      (member (unwrap! (map-get? community-members { member-id: tx-sender }) err-not-found))
      (program (unwrap! (map-get? inclusion-programs { program-id: program-id }) err-not-found))
    )
    (asserts! (get is-active program) err-invalid-data)
    (asserts! (< (get enrolled program) (get capacity program)) err-insufficient-funds)
    (map-set inclusion-programs
      { program-id: program-id }
      (merge program { enrolled: (+ (get enrolled program) u1) })
    )
    (ok true)
  )
)

;; Device lending library management
(define-public (add-device-to-library
  (device-type (string-ascii 30))
  (brand-model (string-ascii 50))
  (condition (string-ascii 20))
)
  (let
    (
      (device-id (+ (var-get proposal-counter) u1))
      (device-data {
        device-type: device-type,
        brand-model: brand-model,
        condition: condition,
        available: true,
        borrowed-by: none,
        borrowed-at: none,
        return-due: none
      })
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set device-inventory { device-id: device-id } device-data)
    (ok device-id)
  )
)

;; Borrow device from library
(define-public (borrow-device
  (device-id uint)
  (loan-duration uint)
)
  (let
    (
      (device (unwrap! (map-get? device-inventory { device-id: device-id }) err-not-found))
      (member (unwrap! (map-get? community-members { member-id: tx-sender }) err-not-found))
    )
    (asserts! (get available device) err-invalid-data)
    (asserts! (> loan-duration u0) err-invalid-data)
    (asserts! (<= loan-duration u30) err-invalid-data) ;; Max 30 day loan
    
    (map-set device-inventory
      { device-id: device-id }
      (merge device {
        available: false,
        borrowed-by: (some tx-sender),
        borrowed-at: (some stacks-block-height),
        return-due: (some (+ stacks-block-height loan-duration))
      })
    )
    (ok true)
  )
)

;; Return borrowed device
(define-public (return-device
  (device-id uint)
)
  (let
    (
      (device (unwrap! (map-get? device-inventory { device-id: device-id }) err-not-found))
    )
    (asserts! (is-eq (unwrap! (get borrowed-by device) err-unauthorized) tx-sender) err-unauthorized)
    (asserts! (not (get available device)) err-invalid-data)
    
    (map-set device-inventory
      { device-id: device-id }
      (merge device {
        available: true,
        borrowed-by: none,
        borrowed-at: none,
        return-due: none
      })
    )
    (ok true)
  )
)

;; Privacy policy governance
(define-public (propose-privacy-policy
  (policy-name (string-ascii 50))
  (description (string-ascii 300))
  (policy-text (string-ascii 500))
)
  (let
    (
      (policy-id (+ (var-get proposal-counter) u1))
      (policy-data {
        policy-name: policy-name,
        description: description,
        policy-text: policy-text,
        created-by: tx-sender,
        created-at: stacks-block-height,
        is-active: false,
        approval-votes: u0,
        rejection-votes: u0
      })
    )
    (asserts! (is-some (map-get? community-members { member-id: tx-sender })) err-unauthorized)
    (map-set privacy-policies { policy-id: policy-id } policy-data)
    (var-set proposal-counter policy-id)
    (ok policy-id)
  )
)

;; Community governance proposal creation
(define-public (create-governance-proposal
  (title (string-ascii 100))
  (description (string-ascii 300))
  (proposal-type (string-ascii 30))
  (voting-duration uint)
)
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (proposal-data {
        title: title,
        description: description,
        proposer: tx-sender,
        created-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height voting-duration),
        proposal-type: proposal-type,
        yes-votes: u0,
        no-votes: u0,
        is-executed: false,
        required-votes: (var-get governance-quorum)
      })
    )
    (asserts! (is-some (map-get? community-members { member-id: tx-sender })) err-unauthorized)
    (asserts! (> voting-duration u0) err-invalid-data)
    (asserts! (<= voting-duration u144) err-invalid-data) ;; Max 144 blocks (about 1 day)
    (map-set governance-proposals { proposal-id: proposal-id } proposal-data)
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Vote on governance proposal
(define-public (vote-on-proposal
  (proposal-id uint)
  (vote-yes bool)
)
  (let
    (
      (proposal (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) err-not-found))
      (member (unwrap! (map-get? community-members { member-id: tx-sender }) err-not-found))
      (voting-power (get voting-power member))
    )
    (asserts! (< stacks-block-height (get voting-ends-at proposal)) err-voting-ended)
    (asserts! (is-none (map-get? member-votes { member: tx-sender, proposal-id: proposal-id })) err-already-voted)
    
    ;; Record the vote
    (map-set member-votes
      { member: tx-sender, proposal-id: proposal-id }
      { vote: vote-yes, voted-at: stacks-block-height }
    )
    
    ;; Update proposal vote counts
    (if vote-yes
      (map-set governance-proposals
        { proposal-id: proposal-id }
        (merge proposal { yes-votes: (+ (get yes-votes proposal) voting-power) })
      )
      (map-set governance-proposals
        { proposal-id: proposal-id }
        (merge proposal { no-votes: (+ (get no-votes proposal) voting-power) })
      )
    )
    (ok true)
  )
)

;; Funding management
(define-public (contribute-to-subsidy-fund
  (amount uint)
)
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set subsidy-fund (+ (var-get subsidy-fund) amount))
    (ok true)
  )
)

(define-public (contribute-to-device-fund
  (amount uint)
)
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set device-lending-fund (+ (var-get device-lending-fund) amount))
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-community-info)
  {
    name: (var-get community-name),
    total-members: (var-get total-members),
    subsidy-fund: (var-get subsidy-fund),
    device-lending-fund: (var-get device-lending-fund),
    governance-quorum: (var-get governance-quorum)
  }
)

(define-read-only (get-member-info (member-id principal))
  (map-get? community-members { member-id: member-id })
)

(define-read-only (get-affordability-program (program-id uint))
  (map-get? affordability-programs { program-id: program-id })
)

(define-read-only (get-inclusion-program (program-id uint))
  (map-get? inclusion-programs { program-id: program-id })
)

(define-read-only (get-device-info (device-id uint))
  (map-get? device-inventory { device-id: device-id })
)

(define-read-only (get-privacy-policy (policy-id uint))
  (map-get? privacy-policies { policy-id: policy-id })
)

(define-read-only (get-governance-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

(define-read-only (get-subsidy-application (application-id uint))
  (map-get? subsidy-applications { application-id: application-id })
)

(define-read-only (get-member-vote (member principal) (proposal-id uint))
  (map-get? member-votes { member: member, proposal-id: proposal-id })
)
