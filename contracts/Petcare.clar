;; title: Petcare
;; version: 1.0.0
;; summary: Pet Medical Emergency Coverage - Savings and Claims Contract
;; description: A decentralized pet insurance system for emergency medical coverage

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_PET_NOT_FOUND (err u102))
(define-constant ERR_CLAIM_NOT_FOUND (err u103))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u104))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_CLAIM_EXPIRED (err u106))
(define-constant ERR_PET_ALREADY_REGISTERED (err u107))
(define-constant ERR_HEALTH_RECORD_NOT_FOUND (err u108))
(define-constant ERR_INVALID_HEALTH_SCORE (err u109))
(define-constant ERR_INVALID_RECORD_TYPE (err u110))
(define-constant ERR_VETERINARIAN_NOT_AUTHORIZED (err u111))
(define-constant ERR_INVALID_DATE (err u112))

(define-data-var next-pet-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-health-record-id uint u1)
(define-data-var total-pool-funds uint u0)
(define-data-var emergency-threshold uint u1000000)
(define-data-var base-health-score uint u100)

(define-map pets
  { pet-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    species: (string-ascii 20),
    age: uint,
    monthly-contribution: uint,
    total-contributed: uint,
    coverage-start: uint,
    active: bool,
    health-score: uint,
    last-checkup: uint,
    premium-adjustment: uint
  }
)

(define-map pet-owners
  { owner: principal, pet-name: (string-ascii 50) }
  { pet-id: uint }
)

(define-map claims
  { claim-id: uint }
  {
    pet-id: uint,
    owner: principal,
    amount: uint,
    description: (string-ascii 200),
    veterinarian: (string-ascii 100),
    claim-date: uint,
    status: (string-ascii 20),
    approved-amount: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-map health-records
  { record-id: uint }
  {
    pet-id: uint,
    record-type: (string-ascii 50),
    description: (string-ascii 300),
    veterinarian: principal,
    date: uint,
    severity: uint,
    treatment: (string-ascii 200),
    outcome: (string-ascii 100)
  }
)

(define-map pet-health-records
  { pet-id: uint }
  { record-ids: (list 50 uint) }
)

(define-map authorized-veterinarians
  { vet: principal }
  { authorized: bool, name: (string-ascii 100) }
)

(define-public (register-pet (name (string-ascii 50)) (species (string-ascii 20)) (age uint) (monthly-contribution uint))
  (let
    (
      (pet-id (var-get next-pet-id))
      (existing-pet (map-get? pet-owners { owner: tx-sender, pet-name: name }))
    )
    (asserts! (is-none existing-pet) ERR_PET_ALREADY_REGISTERED)
    (asserts! (> monthly-contribution u0) ERR_INVALID_AMOUNT)
    (map-set pets
      { pet-id: pet-id }
      {
        owner: tx-sender,
        name: name,
        species: species,
        age: age,
        monthly-contribution: monthly-contribution,
        total-contributed: u0,
        coverage-start: stacks-block-height,
        active: true,
        health-score: (var-get base-health-score),
        last-checkup: u0,
        premium-adjustment: u100
      }
    )
    (map-set pet-owners
      { owner: tx-sender, pet-name: name }
      { pet-id: pet-id }
    )
    (map-set pet-health-records
      { pet-id: pet-id }
      { record-ids: (list) }
    )
    (var-set next-pet-id (+ pet-id u1))
    (ok pet-id)
  )
)

(define-public (make-monthly-contribution (pet-id uint))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (contribution-amount (get monthly-contribution pet-data))
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (asserts! (is-eq (get owner pet-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get active pet-data) ERR_PET_NOT_FOUND)
    (asserts! (>= current-balance contribution-amount) ERR_INSUFFICIENT_FUNDS)
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance contribution-amount) }
    )
    (map-set pets
      { pet-id: pet-id }
      (merge pet-data { total-contributed: (+ (get total-contributed pet-data) contribution-amount) })
    )
    (var-set total-pool-funds (+ (var-get total-pool-funds) contribution-amount))
    (ok true)
  )
)

(define-public (deposit-funds (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

(define-public (submit-claim (pet-id uint) (amount uint) (description (string-ascii 200)) (veterinarian (string-ascii 100)))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (claim-id (var-get next-claim-id))
    )
    (asserts! (is-eq (get owner pet-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get active pet-data) ERR_PET_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= amount (var-get emergency-threshold)) ERR_INVALID_AMOUNT)
    (map-set claims
      { claim-id: claim-id }
      {
        pet-id: pet-id,
        owner: tx-sender,
        amount: amount,
        description: description,
        veterinarian: veterinarian,
        claim-date: stacks-block-height,
        status: "pending",
        approved-amount: u0
      }
    )
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (approve-claim (claim-id uint) (approved-amount uint))
  (let
    (
      (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      (pet-data (unwrap! (map-get? pets { pet-id: (get pet-id claim-data) }) ERR_PET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (<= approved-amount (get amount claim-data)) ERR_INVALID_AMOUNT)
    (asserts! (<= approved-amount (var-get total-pool-funds)) ERR_INSUFFICIENT_FUNDS)
    (map-set claims
      { claim-id: claim-id }
      (merge claim-data { status: "approved", approved-amount: approved-amount })
    )
    (var-set total-pool-funds (- (var-get total-pool-funds) approved-amount))
    (try! (as-contract (stx-transfer? approved-amount tx-sender (get owner claim-data))))
    (ok true)
  )
)

(define-public (reject-claim (claim-id uint))
  (let
    (
      (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (map-set claims
      { claim-id: claim-id }
      (merge claim-data { status: "rejected" })
    )
    (ok true)
  )
)

(define-public (withdraw-funds (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance amount) }
    )
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (ok true)
  )
)

(define-public (deactivate-pet (pet-id uint))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
    )
    (asserts! (is-eq (get owner pet-data) tx-sender) ERR_NOT_AUTHORIZED)
    (map-set pets
      { pet-id: pet-id }
      (merge pet-data { active: false })
    )
    (ok true)
  )
)

(define-public (update-emergency-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set emergency-threshold new-threshold)
    (ok true)
  )
)

(define-public (authorize-veterinarian (vet principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-veterinarians
      { vet: vet }
      { authorized: true, name: name }
    )
    (ok true)
  )
)

(define-public (revoke-veterinarian (vet principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-veterinarians
      { vet: vet }
      { authorized: false, name: "" }
    )
    (ok true)
  )
)

(define-public (add-health-record (pet-id uint) (record-type (string-ascii 50)) (description (string-ascii 300)) (severity uint) (treatment (string-ascii 200)) (outcome (string-ascii 100)))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (vet-data (unwrap! (map-get? authorized-veterinarians { vet: tx-sender }) ERR_VETERINARIAN_NOT_AUTHORIZED))
      (record-id (var-get next-health-record-id))
      (current-records (default-to (list) (get record-ids (map-get? pet-health-records { pet-id: pet-id }))))
    )
    (asserts! (get active pet-data) ERR_PET_NOT_FOUND)
    (asserts! (get authorized vet-data) ERR_VETERINARIAN_NOT_AUTHORIZED)
    (asserts! (and (>= severity u1) (<= severity u10)) ERR_INVALID_HEALTH_SCORE)
    (asserts! (> (len record-type) u0) ERR_INVALID_RECORD_TYPE)
    (map-set health-records
      { record-id: record-id }
      {
        pet-id: pet-id,
        record-type: record-type,
        description: description,
        veterinarian: tx-sender,
        date: stacks-block-height,
        severity: severity,
        treatment: treatment,
        outcome: outcome
      }
    )
    (map-set pet-health-records
      { pet-id: pet-id }
      { record-ids: (unwrap! (as-max-len? (append current-records record-id) u50) ERR_INVALID_AMOUNT) }
    )
    (var-set next-health-record-id (+ record-id u1))
    (try! (update-pet-health-score pet-id))
    (ok record-id)
  )
)

(define-public (record-checkup (pet-id uint) (checkup-notes (string-ascii 300)))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (vet-data (unwrap! (map-get? authorized-veterinarians { vet: tx-sender }) ERR_VETERINARIAN_NOT_AUTHORIZED))
      (record-id (var-get next-health-record-id))
      (current-records (default-to (list) (get record-ids (map-get? pet-health-records { pet-id: pet-id }))))
    )
    (asserts! (get active pet-data) ERR_PET_NOT_FOUND)
    (asserts! (get authorized vet-data) ERR_VETERINARIAN_NOT_AUTHORIZED)
    (map-set health-records
      { record-id: record-id }
      {
        pet-id: pet-id,
        record-type: "routine-checkup",
        description: checkup-notes,
        veterinarian: tx-sender,
        date: stacks-block-height,
        severity: u0,
        treatment: "preventive-care",
        outcome: "healthy"
      }
    )
    (map-set pet-health-records
      { pet-id: pet-id }
      { record-ids: (unwrap! (as-max-len? (append current-records record-id) u50) ERR_INVALID_AMOUNT) }
    )
    (map-set pets
      { pet-id: pet-id }
      (merge pet-data { last-checkup: stacks-block-height })
    )
    (var-set next-health-record-id (+ record-id u1))
    (try! (update-pet-health-score pet-id))
    (ok record-id)
  )
)

(define-private (update-pet-health-score (pet-id uint))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (record-ids (default-to (list) (get record-ids (map-get? pet-health-records { pet-id: pet-id }))))
      (base-score (var-get base-health-score))
      (current-block stacks-block-height)
      (last-checkup (get last-checkup pet-data))
      (checkup-bonus (if (and (> last-checkup u0) (< (- current-block last-checkup) u4380)) u10 u0))
    )
    (let
      (
        (severity-penalty (fold calculate-severity-penalty record-ids u0))
        (age-adjustment (calculate-age-adjustment (get age pet-data) current-block (get coverage-start pet-data)))
        (new-score (+ (+ base-score checkup-bonus) (- age-adjustment severity-penalty)))
        (final-score (if (> new-score u200) u200 (if (< new-score u50) u50 new-score)))
        (premium-multiplier (calculate-premium-multiplier final-score))
      )
      (map-set pets
        { pet-id: pet-id }
        (merge pet-data { health-score: final-score, premium-adjustment: premium-multiplier })
      )
      (ok final-score)
    )
  )
)

(define-private (calculate-severity-penalty (record-id uint) (current-penalty uint))
  (match (map-get? health-records { record-id: record-id })
    record-data
    (let
      (
        (severity (get severity record-data))
        (penalty (if (> severity u7) u20 (if (> severity u4) u10 u5)))
      )
      (+ current-penalty penalty)
    )
    current-penalty
  )
)

(define-private (calculate-age-adjustment (pet-age uint) (current-block uint) (coverage-start uint))
  (let
    (
      (blocks-covered (- current-block coverage-start))
      (years-covered (/ blocks-covered u52560))
      (current-age (+ pet-age years-covered))
    )
    (if (> current-age u10)
      u0
      (if (> current-age u7)
        u5
        (if (> current-age u3)
          u10
          u15
        )
      )
    )
  )
)

(define-private (calculate-premium-multiplier (health-score uint))
  (if (> health-score u150)
    u90
    (if (> health-score u120)
      u95
      (if (> health-score u100)
        u100
        (if (> health-score u80)
          u105
          u110
        )
      )
    )
  )
)

(define-public (get-adjusted-premium (pet-id uint))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) ERR_PET_NOT_FOUND))
      (base-contribution (get monthly-contribution pet-data))
      (adjustment (get premium-adjustment pet-data))
    )
    (ok (/ (* base-contribution adjustment) u100))
  )
)

(define-read-only (get-pet-info (pet-id uint))
  (map-get? pets { pet-id: pet-id })
)

(define-read-only (get-pet-by-owner-and-name (owner principal) (pet-name (string-ascii 50)))
  (match (map-get? pet-owners { owner: owner, pet-name: pet-name })
    pet-ref (map-get? pets { pet-id: (get pet-id pet-ref) })
    none
  )
)

(define-read-only (get-claim-info (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-total-pool-funds)
  (var-get total-pool-funds)
)

(define-read-only (get-emergency-threshold)
  (var-get emergency-threshold)
)

(define-read-only (get-contract-stats)
  {
    total-pets: (- (var-get next-pet-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    total-health-records: (- (var-get next-health-record-id) u1),
    total-pool-funds: (var-get total-pool-funds),
    emergency-threshold: (var-get emergency-threshold)
  }
)

(define-read-only (get-health-record (record-id uint))
  (map-get? health-records { record-id: record-id })
)

(define-read-only (get-pet-health-records (pet-id uint))
  (map-get? pet-health-records { pet-id: pet-id })
)

(define-read-only (is-veterinarian-authorized (vet principal))
  (default-to false (get authorized (map-get? authorized-veterinarians { vet: vet })))
)

(define-read-only (get-veterinarian-info (vet principal))
  (map-get? authorized-veterinarians { vet: vet })
)

(define-read-only (get-pet-health-score (pet-id uint))
  (match (map-get? pets { pet-id: pet-id })
    pet-data (some (get health-score pet-data))
    none
  )
)

(define-read-only (get-pet-premium-adjustment (pet-id uint))
  (match (map-get? pets { pet-id: pet-id })
    pet-data (some (get premium-adjustment pet-data))
    none
  )
)

(define-read-only (calculate-health-score-breakdown (pet-id uint))
  (let
    (
      (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) (err "Pet not found")))
      (record-ids (default-to (list) (get record-ids (map-get? pet-health-records { pet-id: pet-id }))))
      (base-score (var-get base-health-score))
      (current-block stacks-block-height)
      (last-checkup (get last-checkup pet-data))
      (checkup-bonus (if (and (> last-checkup u0) (< (- current-block last-checkup) u4380)) u10 u0))
      (severity-penalty (fold calculate-severity-penalty record-ids u0))
      (age-adjustment (calculate-age-adjustment (get age pet-data) current-block (get coverage-start pet-data)))
    )
    (ok {
      base-score: base-score,
      checkup-bonus: checkup-bonus,
      age-adjustment: age-adjustment,
      severity-penalty: severity-penalty,
      total-records: (len record-ids),
      final-score: (get health-score pet-data)
    })
  )
)