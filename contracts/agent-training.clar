
(define-map agents
  { agent-id: uint }
  {
    agent-principal: principal,
    status: (string-ascii 30),
    license-type: (string-ascii 20),
    training-progress: uint,
    product-modules-completed: uint,
    sales-certification: bool,
    mentorship-assigned: bool,
    enrolled-at: uint,
    completed-at: (optional uint)
  }
)

(define-map training-modules
  { module-id: uint }
  {
    module-name: (string-ascii 50),
    module-type: (string-ascii 20),
    duration-hours: uint,
    required: bool,
    completion-threshold: uint
  }
)

(define-map agent-module-progress
  { agent-id: uint, module-id: uint }
  {
    started-at: uint,
    completed-at: (optional uint),
    score: uint,
    passed: bool
  }
)

(define-data-var next-agent-id uint u0)
(define-data-var next-module-id uint u0)
(define-data-var default-completion-threshold uint u70)

(define-public (enroll-agent (license-type (string-ascii 20)))
  (let
    (
      (agent-id (var-get next-agent-id))
      (caller tx-sender)
    )
    (begin
      (map-set agents
        { agent-id: agent-id }
        {
          agent-principal: caller,
          status: "enrolled",
          license-type: license-type,
          training-progress: u0,
          product-modules-completed: u0,
          sales-certification: false,
          mentorship-assigned: false,
          enrolled-at: burn-block-height,
          completed-at: none
        }
      )
      (var-set next-agent-id (+ agent-id u1))
      (ok agent-id)
    )
  )
)

(define-public (create-training-module
  (module-name (string-ascii 50))
  (module-type (string-ascii 20))
  (duration-hours uint)
  (required bool)
)
  (let
    (
      (module-id (var-get next-module-id))
    )
    (begin
      (map-set training-modules
        { module-id: module-id }
        {
          module-name: module-name,
          module-type: module-type,
          duration-hours: duration-hours,
          required: required,
          completion-threshold: (var-get default-completion-threshold)
        }
      )
      (var-set next-module-id (+ module-id u1))
      (ok module-id)
    )
  )
)

(define-public (start-module (agent-id uint) (module-id uint))
  (match (map-get? agents { agent-id: agent-id })
    agent-data
      (if (is-eq (get status agent-data) "enrolled")
        (begin
          (map-set agent-module-progress
            { agent-id: agent-id, module-id: module-id }
            {
              started-at: burn-block-height,
              completed-at: none,
              score: u0,
              passed: false
            }
          )
          (ok true)
        )
        (err u1)
      )
    (err u2)
  )
)

(define-public (complete-module (agent-id uint) (module-id uint) (score uint))
  (if (and (>= score u0) (<= score u100))
    (match (map-get? training-modules { module-id: module-id })
      module-data
        (match (map-get? agent-module-progress { agent-id: agent-id, module-id: module-id })
          progress-data
            (let
              (
                (passed (>= score (get completion-threshold module-data)))
              )
              (match (map-get? agents { agent-id: agent-id })
                agent-data
                  (begin
                    (map-set agent-module-progress
                      { agent-id: agent-id, module-id: module-id }
                      {
                        started-at: (get started-at progress-data),
                        completed-at: (some burn-block-height),
                        score: score,
                        passed: passed
                      }
                    )
                    (if passed
                      (map-set agents
                        { agent-id: agent-id }
                        (merge agent-data {
                          training-progress: (+ (get training-progress agent-data) u1),
                          product-modules-completed: (+ (get product-modules-completed agent-data) u1)
                        })
                      )
                      true
                    )
                    (ok passed)
                  )
                (err u2)
              )
            )
          (err u6)
        )
      (err u3)
    )
    (err u4)
  )
)

(define-public (assign-mentor (agent-id uint))
  (match (map-get? agents { agent-id: agent-id })
    agent-data
      (begin
        (map-set agents
          { agent-id: agent-id }
          (merge agent-data {
            mentorship-assigned: true
          })
        )
        (ok true)
      )
    (err u2)
  )
)

(define-public (grant-sales-certification (agent-id uint))
  (match (map-get? agents { agent-id: agent-id })
    agent-data
      (if (>= (get product-modules-completed agent-data) u3)
        (begin
          (map-set agents
            { agent-id: agent-id }
            (merge agent-data {
              sales-certification: true,
              status: "certified",
              completed-at: (some burn-block-height)
            })
          )
          (ok true)
        )
        (err u5)
      )
    (err u2)
  )
)

(define-read-only (get-agent (agent-id uint))
  (map-get? agents { agent-id: agent-id })
)

(define-read-only (get-module (module-id uint))
  (map-get? training-modules { module-id: module-id })
)

(define-read-only (get-agent-module-progress (agent-id uint) (module-id uint))
  (map-get? agent-module-progress { agent-id: agent-id, module-id: module-id })
)

(define-read-only (get-next-agent-id)
  (var-get next-agent-id)
)

