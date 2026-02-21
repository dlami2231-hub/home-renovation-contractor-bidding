;; title: home_renovation_contractor_bidding
;; version: 1.0.0
;; summary: Smart contract for Home Renovation Contractor Bidding

;; Error codes
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-BID (err u102))
(define-constant ERR-PROJECT-CLOSED (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

;; Data structures
(define-map projects
  { project-id: uint }
  {
    owner: principal,
    title: (string-ascii 256),
    description: (string-ascii 1024),
    budget: uint,
    status: (string-ascii 20),
    created-at: uint,
    deadline: uint,
    winning-bid-id: (optional uint)
  }
)

(define-map bids
  { bid-id: uint }
  {
    project-id: uint,
    contractor: principal,
    amount: uint,
    description: (string-ascii 512),
    timeline-days: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map contractor-profiles
  { contractor: principal }
  {
    name: (string-ascii 256),
    experience-years: uint,
    total-projects: uint,
    average-rating: uint,
    verified: bool
  }
)

(define-map bid-feedback
  { bid-id: uint }
  {
    rating: uint,
    feedback: (string-ascii 512),
    created-at: uint
  }
)

;; Data variables
(define-data-var next-project-id uint u0)
(define-data-var next-bid-id uint u0)
(define-data-var contract-owner principal tx-sender)

;; Public functions

(define-public (create-project (title (string-ascii 256)) (description (string-ascii 1024)) (budget uint) (deadline uint))
  (let
    (
      (project-id (var-get next-project-id))
    )
    (if (> deadline burn-block-height)
      (begin
        (map-insert projects
          { project-id: project-id }
          {
            owner: tx-sender,
            title: title,
            description: description,
            budget: budget,
            status: "open",
            created-at: burn-block-height,
            deadline: deadline,
            winning-bid-id: none
          }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
      (err ERR-INVALID-BID)
    )
  )
)

(define-public (submit-bid (project-id uint) (amount uint) (description (string-ascii 512)) (timeline-days uint))
  (let
    (
      (project (map-get? projects { project-id: project-id }))
      (bid-id (var-get next-bid-id))
    )
    (match project
      project-data
      (if (is-eq (get status project-data) "open")
        (if (<= amount (get budget project-data))
          (begin
            (map-insert bids
              { bid-id: bid-id }
              {
                project-id: project-id,
                contractor: tx-sender,
                amount: amount,
                description: description,
                timeline-days: timeline-days,
                created-at: burn-block-height,
                status: "pending"
              }
            )
            (var-set next-bid-id (+ bid-id u1))
            (ok bid-id)
          )
          (err ERR-INVALID-BID)
        )
        (err ERR-PROJECT-CLOSED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (accept-bid (bid-id uint))
  (let
    (
      (bid (map-get? bids { bid-id: bid-id }))
    )
    (match bid
      bid-data
      (let
        (
          (project (map-get? projects { project-id: (get project-id bid-data) }))
        )
        (match project
          project-data
          (if (is-eq tx-sender (get owner project-data))
            (begin
              (map-set projects
                { project-id: (get project-id bid-data) }
                (merge project-data { status: "awarded", winning-bid-id: (some bid-id) })
              )
              (map-set bids
                { bid-id: bid-id }
                (merge bid-data { status: "accepted" })
              )
              (ok bid-id)
            )
            (err ERR-UNAUTHORIZED)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-contractor (name (string-ascii 256)) (experience-years uint))
  (let
    (
      (existing (map-get? contractor-profiles { contractor: tx-sender }))
    )
    (if (is-none existing)
      (begin
        (map-insert contractor-profiles
          { contractor: tx-sender }
          {
            name: name,
            experience-years: experience-years,
            total-projects: u0,
            average-rating: u0,
            verified: false
          }
        )
        (ok true)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (submit-feedback (bid-id uint) (rating uint) (feedback (string-ascii 512)))
  (let
    (
      (bid (map-get? bids { bid-id: bid-id }))
    )
    (if (and (>= rating u1) (<= rating u5))
      (match bid
        bid-data
        (let
          (
            (project (map-get? projects { project-id: (get project-id bid-data) }))
          )
          (match project
            project-data
            (if (is-eq tx-sender (get owner project-data))
              (begin
                (map-insert bid-feedback
                  { bid-id: bid-id }
                  {
                    rating: rating,
                    feedback: feedback,
                    created-at: burn-block-height
                  }
                )
                (ok true)
              )
              (err ERR-UNAUTHORIZED)
            )
            (err ERR-NOT-FOUND)
          )
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-INVALID-BID)
    )
  )
)

(define-public (close-project (project-id uint))
  (let
    (
      (project (map-get? projects { project-id: project-id }))
    )
    (match project
      project-data
      (if (is-eq tx-sender (get owner project-data))
        (begin
          (map-set projects
            { project-id: project-id }
            (merge project-data { status: "closed" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Read-only query functions

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-bid (bid-id uint))
  (map-get? bids { bid-id: bid-id })
)

(define-read-only (get-contractor-profile (contractor principal))
  (map-get? contractor-profiles { contractor: contractor })
)

(define-read-only (get-bid-feedback (bid-id uint))
  (map-get? bid-feedback { bid-id: bid-id })
)
