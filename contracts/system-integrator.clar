;; Logistics Technology System Integrator
;; Smart contract for managing technology implementation and vendor coordination

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROJECT_NOT_FOUND (err u101))
(define-constant ERR_VENDOR_NOT_FOUND (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_REQUIREMENT_NOT_FOUND (err u104))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var project-id-counter uint u0)
(define-data-var vendor-id-counter uint u0)
(define-data-var requirement-id-counter uint u0)

;; Project status constants
(define-constant STATUS_PLANNING u1)
(define-constant STATUS_VENDOR_SELECTION u2)
(define-constant STATUS_IMPLEMENTATION u3)
(define-constant STATUS_TRAINING u4)
(define-constant STATUS_COMPLETED u5)
(define-constant STATUS_SUSPENDED u6)

;; Data maps
(define-map projects
  uint
  {
    project-name: (string-ascii 50),
    client-company: (string-ascii 30),
    project-type: (string-ascii 20),
    budget: uint,
    start-date: uint,
    target-completion: uint,
    status: uint,
    project-manager: principal,
    created-at: uint
  }
)

(define-map vendors
  uint
  {
    vendor-name: (string-ascii 30),
    specialization: (string-ascii 40),
    rating: uint,
    certifications: (string-ascii 100),
    pricing-tier: uint,
    availability-status: bool,
    contact-info: (string-ascii 50),
    registered-by: principal,
    registered-at: uint
  }
)

(define-map requirements
  uint
  {
    project-id: uint,
    requirement-type: (string-ascii 20),
    description: (string-ascii 200),
    priority: uint,
    completion-status: bool,
    assigned-vendor: (optional uint),
    due-date: uint,
    created-by: principal,
    created-at: uint
  }
)

(define-map vendor-selections
  { project-id: uint, vendor-id: uint }
  {
    selection-score: uint,
    selection-criteria: (string-ascii 150),
    contract-value: uint,
    selection-date: uint,
    selected-by: principal
  }
)

(define-map implementation-progress
  { project-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 30),
    completion-percentage: uint,
    milestone-status: uint,
    actual-completion-date: (optional uint),
    notes: (string-ascii 200)
  }
)

(define-map training-coordination
  uint
  {
    project-id: uint,
    training-type: (string-ascii 20),
    participant-count: uint,
    training-provider: uint,
    scheduled-date: uint,
    completion-status: bool,
    effectiveness-score: (optional uint)
  }
)

(define-data-var training-id-counter uint u0)

;; Authorization check
(define-private (is-authorized (caller principal))
  (or (is-eq caller (var-get contract-owner))
      (is-some (map-get? projects u1))))

;; Create new project
(define-public (create-project (project-name (string-ascii 50)) (client-company (string-ascii 30)) (project-type (string-ascii 20)) (budget uint) (target-completion uint))
  (let ((project-id (+ (var-get project-id-counter) u1)))
    (map-set projects project-id {
      project-name: project-name,
      client-company: client-company,
      project-type: project-type,
      budget: budget,
      start-date: stacks-block-height,
      target-completion: target-completion,
      status: STATUS_PLANNING,
      project-manager: tx-sender,
      created-at: stacks-block-height
    })
    (var-set project-id-counter project-id)
    (ok project-id)))

;; Register vendor
(define-public (register-vendor (vendor-name (string-ascii 30)) (specialization (string-ascii 40)) (rating uint) (certifications (string-ascii 100)) (pricing-tier uint) (contact-info (string-ascii 50)))
  (let ((vendor-id (+ (var-get vendor-id-counter) u1)))
    (if (is-authorized tx-sender)
      (begin
        (map-set vendors vendor-id {
          vendor-name: vendor-name,
          specialization: specialization,
          rating: rating,
          certifications: certifications,
          pricing-tier: pricing-tier,
          availability-status: true,
          contact-info: contact-info,
          registered-by: tx-sender,
          registered-at: stacks-block-height
        })
        (var-set vendor-id-counter vendor-id)
        (ok vendor-id))
      ERR_NOT_AUTHORIZED)))

;; Add project requirement
(define-public (add-requirement (project-id uint) (requirement-type (string-ascii 20)) (description (string-ascii 200)) (priority uint) (due-date uint))
  (match (map-get? projects project-id)
    project-data
    (if (is-eq tx-sender (get project-manager project-data))
      (let ((requirement-id (+ (var-get requirement-id-counter) u1)))
        (map-set requirements requirement-id {
          project-id: project-id,
          requirement-type: requirement-type,
          description: description,
          priority: priority,
          completion-status: false,
          assigned-vendor: none,
          due-date: due-date,
          created-by: tx-sender,
          created-at: stacks-block-height
        })
        (var-set requirement-id-counter requirement-id)
        (ok requirement-id))
      ERR_NOT_AUTHORIZED)
    ERR_PROJECT_NOT_FOUND))

;; Select vendor for project
(define-public (select-vendor (project-id uint) (vendor-id uint) (selection-score uint) (selection-criteria (string-ascii 150)) (contract-value uint))
  (match (map-get? projects project-id)
    project-data
    (match (map-get? vendors vendor-id)
      vendor-data
      (if (is-eq tx-sender (get project-manager project-data))
        (begin
          (map-set vendor-selections { project-id: project-id, vendor-id: vendor-id } {
            selection-score: selection-score,
            selection-criteria: selection-criteria,
            contract-value: contract-value,
            selection-date: stacks-block-height,
            selected-by: tx-sender
          })
          (map-set projects project-id (merge project-data { status: STATUS_VENDOR_SELECTION }))
          (ok true))
        ERR_NOT_AUTHORIZED)
      ERR_VENDOR_NOT_FOUND)
    ERR_PROJECT_NOT_FOUND))

;; Update implementation progress
(define-public (update-progress (project-id uint) (milestone-id uint) (milestone-name (string-ascii 30)) (completion-percentage uint) (milestone-status uint) (notes (string-ascii 200)))
  (match (map-get? projects project-id)
    project-data
    (if (is-authorized tx-sender)
      (begin
        (map-set implementation-progress { project-id: project-id, milestone-id: milestone-id } {
          milestone-name: milestone-name,
          completion-percentage: completion-percentage,
          milestone-status: milestone-status,
          actual-completion-date: (if (is-eq milestone-status STATUS_COMPLETED) (some stacks-block-height) none),
          notes: notes
        })
        (begin
          (if (is-eq completion-percentage u100)
            (map-set projects project-id (merge project-data { status: STATUS_IMPLEMENTATION }))
            true)
          (ok true)))
      ERR_NOT_AUTHORIZED)
    ERR_PROJECT_NOT_FOUND))

;; Schedule training
(define-public (schedule-training (project-id uint) (training-type (string-ascii 20)) (participant-count uint) (training-provider uint) (scheduled-date uint))
  (match (map-get? projects project-id)
    project-data
    (if (is-eq tx-sender (get project-manager project-data))
      (let ((training-id (+ (var-get training-id-counter) u1)))
        (map-set training-coordination training-id {
          project-id: project-id,
          training-type: training-type,
          participant-count: participant-count,
          training-provider: training-provider,
          scheduled-date: scheduled-date,
          completion-status: false,
          effectiveness-score: none
        })
        (var-set training-id-counter training-id)
        (ok training-id))
      ERR_NOT_AUTHORIZED)
    ERR_PROJECT_NOT_FOUND))

;; Complete training session
(define-public (complete-training (training-id uint) (effectiveness-score uint))
  (match (map-get? training-coordination training-id)
    training-data
    (if (is-authorized tx-sender)
      (begin
        (map-set training-coordination training-id (merge training-data {
          completion-status: true,
          effectiveness-score: (some effectiveness-score)
        }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_REQUIREMENT_NOT_FOUND))

;; Update project status
(define-public (update-project-status (project-id uint) (new-status uint))
  (match (map-get? projects project-id)
    project-data
    (if (is-eq tx-sender (get project-manager project-data))
      (begin
        (map-set projects project-id (merge project-data { status: new-status }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_PROJECT_NOT_FOUND))

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id))

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors vendor-id))

(define-read-only (get-requirement (requirement-id uint))
  (map-get? requirements requirement-id))

(define-read-only (get-vendor-selection (project-id uint) (vendor-id uint))
  (map-get? vendor-selections { project-id: project-id, vendor-id: vendor-id }))

(define-read-only (get-progress (project-id uint) (milestone-id uint))
  (map-get? implementation-progress { project-id: project-id, milestone-id: milestone-id }))

(define-read-only (get-training (training-id uint))
  (map-get? training-coordination training-id))

(define-read-only (get-project-count)
  (var-get project-id-counter))

(define-read-only (get-vendor-count)
  (var-get vendor-id-counter))

