;; title: energy-cooperative-manager
;; version: 1.0.0
;; summary: Manages renewable energy cooperative operations and democratic governance
;; description: Coordinates cooperative membership, energy project development, benefit distribution,
;;              and sustainability education for community-owned clean energy

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))

;; data vars
(define-data-var member-nonce uint u0)
(define-data-var project-nonce uint u0)
(define-data-var production-nonce uint u0)
(define-data-var proposal-nonce uint u0)

;; data maps

;; Cooperative members
(define-map coop-members
  principal
  {
    name: (string-ascii 50),
    joined-at: uint,
    shares: uint,
    benefits-received: uint,
    votes-cast: uint,
    active: bool
  }
)

;; Energy projects
(define-map energy-projects
  uint
  {
    project-name: (string-ascii 100),
    project-type: (string-ascii 50),
    location: (string-ascii 100),
    capacity-kwh: uint,
    cost: uint,
    funded-amount: uint,
    start-date: uint,
    status: (string-ascii 20),
    production-total: uint
  }
)

;; Energy production records
(define-map production-records
  uint
  {
    project-id: uint,
    period: uint,
    energy-produced: uint,
    recorded-by: principal,
    timestamp: uint
  }
)

;; Governance proposals
(define-map governance-proposals
  uint
  {
    proposal-text: (string-utf8 400),
    proposer: principal,
    created-at: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    active: bool
  }
)

;; Member votes
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

;; Benefit distributions
(define-map benefit-distributions
  { member: principal, period: uint }
  { amount: uint, distributed: bool, date: uint }
)

;; public functions

;; Join cooperative as member
(define-public (join-cooperative (name (string-ascii 50)) (initial-shares uint))
  (let ((member tx-sender))
    (asserts! (is-none (map-get? coop-members member)) err-already-exists)
    (asserts! (> initial-shares u0) err-invalid-input)
    (ok (map-set coop-members member {
      name: name,
      joined-at: stacks-block-height,
      shares: initial-shares,
      benefits-received: u0,
      votes-cast: u0,
      active: true
    }))
  )
)

;; Create energy project
(define-public (create-energy-project
    (project-name (string-ascii 100))
    (project-type (string-ascii 50))
    (location (string-ascii 100))
    (capacity-kwh uint)
    (cost uint))
  (let
    (
      (project-id (var-get project-nonce))
    )
    (asserts! (is-some (map-get? coop-members tx-sender)) err-unauthorized)
    (map-set energy-projects project-id {
      project-name: project-name,
      project-type: project-type,
      location: location,
      capacity-kwh: capacity-kwh,
      cost: cost,
      funded-amount: u0,
      start-date: stacks-block-height,
      status: "proposed",
      production-total: u0
    })
    (var-set project-nonce (+ project-id u1))
    (ok project-id)
  )
)

;; Fund energy project
(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? energy-projects project-id) err-not-found))
      (member (unwrap! (map-get? coop-members tx-sender) err-unauthorized))
    )
    (asserts! (get active member) err-unauthorized)
    (ok (map-set energy-projects project-id
      (merge project {
        funded-amount: (+ (get funded-amount project) amount)
      })))
  )
)

;; Record energy production
(define-public (record-energy-production
    (project-id uint)
    (period uint)
    (energy-produced uint))
  (let
    (
      (production-id (var-get production-nonce))
      (project (unwrap! (map-get? energy-projects project-id) err-not-found))
    )
    (asserts! (is-some (map-get? coop-members tx-sender)) err-unauthorized)
    (map-set production-records production-id {
      project-id: project-id,
      period: period,
      energy-produced: energy-produced,
      recorded-by: tx-sender,
      timestamp: stacks-block-height
    })
    (map-set energy-projects project-id
      (merge project {
        production-total: (+ (get production-total project) energy-produced)
      }))
    (var-set production-nonce (+ production-id u1))
    (ok production-id)
  )
)

;; Create governance proposal
(define-public (create-proposal (proposal-text (string-utf8 400)))
  (let
    (
      (proposal-id (var-get proposal-nonce))
      (proposer tx-sender)
      (member (unwrap! (map-get? coop-members proposer) err-unauthorized))
    )
    (asserts! (get active member) err-unauthorized)
    (map-set governance-proposals proposal-id {
      proposal-text: proposal-text,
      proposer: proposer,
      created-at: stacks-block-height,
      votes-for: u0,
      votes-against: u0,
      executed: false,
      active: true
    })
    (var-set proposal-nonce (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (voter tx-sender)
      (member (unwrap! (map-get? coop-members voter) err-unauthorized))
      (proposal (unwrap! (map-get? governance-proposals proposal-id) err-not-found))
    )
    (asserts! (get active member) err-unauthorized)
    (asserts! (get active proposal) err-invalid-input)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })) err-already-exists)
    (map-set proposal-votes { proposal-id: proposal-id, voter: voter }
      { vote: vote-for, voted-at: stacks-block-height })
    (if vote-for
      (map-set governance-proposals proposal-id
        (merge proposal { votes-for: (+ (get votes-for proposal) (get shares member)) }))
      (map-set governance-proposals proposal-id
        (merge proposal { votes-against: (+ (get votes-against proposal) (get shares member)) })))
    (map-set coop-members voter
      (merge member { votes-cast: (+ (get votes-cast member) u1) }))
    (ok true)
  )
)

;; Distribute benefits to member
(define-public (distribute-benefits (member principal) (period uint) (amount uint))
  (let
    (
      (member-data (unwrap! (map-get? coop-members member) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set benefit-distributions { member: member, period: period }
      { amount: amount, distributed: true, date: stacks-block-height })
    (map-set coop-members member
      (merge member-data { benefits-received: (+ (get benefits-received member-data) amount) }))
    (ok true)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let
    (
      (project (unwrap! (map-get? energy-projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (ok (map-set energy-projects project-id
      (merge project { status: new-status })))
  )
)

;; read only functions

(define-read-only (get-member (member principal))
  (map-get? coop-members member)
)

(define-read-only (get-energy-project (project-id uint))
  (map-get? energy-projects project-id)
)

(define-read-only (get-production-record (production-id uint))
  (map-get? production-records production-id)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-benefits (member principal) (period uint))
  (map-get? benefit-distributions { member: member, period: period })
)

(define-read-only (get-project-count)
  (ok (var-get project-nonce))
)

(define-read-only (get-proposal-count)
  (ok (var-get proposal-nonce))
)
