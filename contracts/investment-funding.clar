
(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 200),
    total-cost: uint,
    current-funding: uint,
    manager: principal,
    status: (string-ascii 20)
  }
)

(define-map investors
  { investor: principal, project-id: uint }
  {
    amount-invested: uint,
    shares: uint,
    investment-date: uint
  }
)

(define-map project-tranches
  { tranche-id: uint }
  {
    project-id: uint,
    amount: uint,
    release-condition: (string-ascii 50),
    released: bool
  }
)

(define-data-var project-counter uint u0)
(define-data-var tranche-counter uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var minimum-investment uint u100)

(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INSUFFICIENT-FUNDING (err u402))
(define-constant ERR-PROJECT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-PROJECT-COMPLETE (err u409))

(define-public (create-project (name (string-ascii 100)) (description (string-ascii 200)) (total-cost uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> total-cost u0) ERR-INVALID-AMOUNT)
    (let ((project-id (var-get project-counter)))
      (map-set projects
        { project-id: project-id }
        {
          name: name,
          description: description,
          total-cost: total-cost,
          current-funding: u0,
          manager: tx-sender,
          status: "active"
        }
      )
      (var-set project-counter (+ project-id u1))
      (ok project-id)
    )
  )
)

(define-public (invest (project-id uint) (amount uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (match project
      project-data
        (begin
          (asserts! (>= amount (var-get minimum-investment)) ERR-INVALID-AMOUNT)
          (asserts! (< (get current-funding project-data) (get total-cost project-data)) ERR-PROJECT-COMPLETE)
          (let ((new-amount (+ (get current-funding project-data) amount)))
            (map-set projects
              { project-id: project-id }
              (merge project-data { current-funding: new-amount })
            )
            (let ((prev (map-get? investors { investor: tx-sender, project-id: project-id })))
              (let (
                (prev-amt (match prev p (get amount-invested p) u0))
                (prev-shares (match prev p (get shares p) u0))
              )
                (map-set investors
                  { investor: tx-sender, project-id: project-id }
                  {
                    amount-invested: (+ prev-amt amount),
                    shares: (+ prev-shares (/ amount (var-get minimum-investment))),
                    investment-date: u0
                  }
                )
              )
            )
            (ok new-amount)
          )
        )
      ERR-PROJECT-NOT-FOUND
    )
  )
)

(define-public (create-tranche (project-id uint) (amount uint) (release-condition (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (let ((tranche-id (var-get tranche-counter)))
      (map-set project-tranches
        { tranche-id: tranche-id }
        {
          project-id: project-id,
          amount: amount,
          release-condition: release-condition,
          released: false
        }
      )
      (var-set tranche-counter (+ tranche-id u1))
      (ok tranche-id)
    )
  )
)

(define-public (release-tranche (tranche-id uint))
  (let ((tranche (map-get? project-tranches { tranche-id: tranche-id })))
    (match tranche
      tranche-data
        (begin
          (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
          (asserts! (not (get released tranche-data)) (err u410))
          (map-set project-tranches
            { tranche-id: tranche-id }
            (merge tranche-data { released: true })
          )
          (ok true)
        )
      ERR-PROJECT-NOT-FOUND
    )
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-investor-stake (investor principal) (project-id uint))
  (map-get? investors { investor: investor, project-id: project-id })
)

(define-read-only (get-tranche (tranche-id uint))
  (map-get? project-tranches { tranche-id: tranche-id })
)

(define-read-only (get-project-count)
  (var-get project-counter)
)

