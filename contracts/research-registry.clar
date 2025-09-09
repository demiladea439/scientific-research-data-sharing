
;; research-registry
;; Scientific research project registry and data management system
;; Manages research projects, datasets, and researcher profiles

;; constants
(define-constant ERR_UNAUTHORIZED (err u9001))
(define-constant ERR_PROJECT_NOT_FOUND (err u9002))
(define-constant ERR_ALREADY_EXISTS (err u9003))
(define-constant ERR_INVALID_DATA (err u9004))
(define-constant ERR_ACCESS_DENIED (err u9005))
(define-constant ERR_INVALID_STATUS (err u9006))

(define-constant PROJECT_STATUS_DRAFT u0)
(define-constant PROJECT_STATUS_ACTIVE u1)
(define-constant PROJECT_STATUS_COMPLETED u2)
(define-constant PROJECT_STATUS_ARCHIVED u3)

(define-constant ACCESS_PUBLIC u0)
(define-constant ACCESS_PRIVATE u1)
(define-constant ACCESS_RESTRICTED u2)

;; data vars
(define-data-var next-project-id uint u1)
(define-data-var total-projects uint u0)
(define-data-var total-researchers uint u0)

;; research projects
(define-map research-projects
  { project-id: uint }
  {
    title: (string-ascii 128),
    description: (string-ascii 256),
    lead-researcher: principal,
    institution: (string-ascii 64),
    field: (string-ascii 32),
    status: uint,
    access-level: uint,
    created-block: uint,
    last-updated: uint,
    collaborators-count: uint,
    datasets-count: uint,
    funding-amount: uint,
    peer-reviewed: bool
  }
)

;; researcher profiles
(define-map researchers
  { researcher: principal }
  {
    name: (string-ascii 64),
    institution: (string-ascii 64),
    field-of-study: (string-ascii 32),
    projects-count: uint,
    collaborations-count: uint,
    reputation-score: uint,
    joined-block: uint,
    verified: bool
  }
)

;; project collaborators
(define-map project-collaborators
  { project-id: uint, collaborator: principal }
  {
    role: (string-ascii 32),
    joined-block: uint,
    contribution-score: uint,
    active: bool
  }
)

;; research datasets
(define-map datasets
  { project-id: uint, dataset-id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 128),
    data-hash: (buff 32),
    size-bytes: uint,
    upload-block: uint,
    uploader: principal,
    access-count: uint,
    verified: bool
  }
)

;; project access permissions
(define-map access-permissions
  { project-id: uint, accessor: principal }
  {
    permission-level: uint,
    granted-by: principal,
    granted-block: uint,
    expires-block: (optional uint)
  }
)

;; private functions
(define-private (is-project-member (project-id uint) (user principal))
  (let (
    (project (map-get? research-projects { project-id: project-id }))
  )
  (match project
    p (or 
        (is-eq (get lead-researcher p) user)
        (is-some (map-get? project-collaborators { project-id: project-id, collaborator: user }))
      )
    false
  )
  )
)

(define-private (update-researcher-stats (researcher principal) (increment-projects bool))
  (let (
    (profile (default-to
      { name: "", institution: "", field-of-study: "", projects-count: u0, collaborations-count: u0, reputation-score: u100, joined-block: block-height, verified: false }
      (map-get? researchers { researcher: researcher })
    ))
  )
  (map-set researchers
    { researcher: researcher }
    (merge profile {
      projects-count: (if increment-projects (+ (get projects-count profile) u1) (get projects-count profile)),
      reputation-score: (+ (get reputation-score profile) u10)
    })
  )
  true
  )
)

;; public functions
(define-public (register-researcher (name (string-ascii 64)) (institution (string-ascii 64)) (field (string-ascii 32)))
  (let (
    (researcher tx-sender)
    (existing (map-get? researchers { researcher: researcher }))
  )
  (asserts! (is-none existing) ERR_ALREADY_EXISTS)
  (asserts! (> (len name) u0) ERR_INVALID_DATA)
  
  (map-set researchers
    { researcher: researcher }
    {
      name: name,
      institution: institution,
      field-of-study: field,
      projects-count: u0,
      collaborations-count: u0,
      reputation-score: u100,
      joined-block: block-height,
      verified: false
    }
  )
  
  (var-set total-researchers (+ (var-get total-researchers) u1))
  (ok true)
  )
)

(define-public (create-research-project (title (string-ascii 128)) (description (string-ascii 256)) (field (string-ascii 32)) (access-level uint))
  (let (
    (project-id (var-get next-project-id))
    (lead tx-sender)
    (researcher-profile (map-get? researchers { researcher: lead }))
  )
  (asserts! (is-some researcher-profile) ERR_UNAUTHORIZED)
  (asserts! (> (len title) u0) ERR_INVALID_DATA)
  (asserts! (<= access-level ACCESS_RESTRICTED) ERR_INVALID_DATA)
  
  (map-set research-projects
    { project-id: project-id }
    {
      title: title,
      description: description,
      lead-researcher: lead,
      institution: (get institution (unwrap-panic researcher-profile)),
      field: field,
      status: PROJECT_STATUS_DRAFT,
      access-level: access-level,
      created-block: block-height,
      last-updated: block-height,
      collaborators-count: u0,
      datasets-count: u0,
      funding-amount: u0,
      peer-reviewed: false
    }
  )
  
  (update-researcher-stats lead true)
  (var-set next-project-id (+ project-id u1))
  (var-set total-projects (+ (var-get total-projects) u1))
  (ok project-id)
  )
)

(define-public (add-collaborator (project-id uint) (collaborator principal) (role (string-ascii 32)))
  (let (
    (project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
    (requester tx-sender)
  )
  (asserts! (is-eq (get lead-researcher project) requester) ERR_UNAUTHORIZED)
  (asserts! (is-some (map-get? researchers { researcher: collaborator })) ERR_INVALID_DATA)
  
  (map-set project-collaborators
    { project-id: project-id, collaborator: collaborator }
    {
      role: role,
      joined-block: block-height,
      contribution-score: u0,
      active: true
    }
  )
  
  (map-set research-projects
    { project-id: project-id }
    (merge project { collaborators-count: (+ (get collaborators-count project) u1) })
  )
  
  (update-researcher-stats collaborator false)
  (ok true)
  )
)

(define-public (upload-dataset (project-id uint) (name (string-ascii 64)) (description (string-ascii 128)) (data-hash (buff 32)) (size-bytes uint))
  (let (
    (project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
    (uploader tx-sender)
    (dataset-id (+ (get datasets-count project) u1))
  )
  (asserts! (is-project-member project-id uploader) ERR_UNAUTHORIZED)
  (asserts! (> (len name) u0) ERR_INVALID_DATA)
  (asserts! (> size-bytes u0) ERR_INVALID_DATA)
  
  (map-set datasets
    { project-id: project-id, dataset-id: dataset-id }
    {
      name: name,
      description: description,
      data-hash: data-hash,
      size-bytes: size-bytes,
      upload-block: block-height,
      uploader: uploader,
      access-count: u0,
      verified: false
    }
  )
  
  (map-set research-projects
    { project-id: project-id }
    (merge project { 
      datasets-count: dataset-id,
      last-updated: block-height
    })
  )
  
  (ok dataset-id)
  )
)

(define-public (update-project-status (project-id uint) (new-status uint))
  (let (
    (project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
  )
  (asserts! (is-eq (get lead-researcher project) tx-sender) ERR_UNAUTHORIZED)
  (asserts! (<= new-status PROJECT_STATUS_ARCHIVED) ERR_INVALID_STATUS)
  
  (map-set research-projects
    { project-id: project-id }
    (merge project { status: new-status, last-updated: block-height })
  )
  
  (ok true)
  )
)

(define-public (grant-access (project-id uint) (accessor principal) (permission-level uint) (expires-block (optional uint)))
  (let (
    (project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
  )
  (asserts! (is-eq (get lead-researcher project) tx-sender) ERR_UNAUTHORIZED)
  (asserts! (<= permission-level ACCESS_RESTRICTED) ERR_INVALID_DATA)
  
  (map-set access-permissions
    { project-id: project-id, accessor: accessor }
    {
      permission-level: permission-level,
      granted-by: tx-sender,
      granted-block: block-height,
      expires-block: expires-block
    }
  )
  
  (ok true)
  )
)

;; read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? research-projects { project-id: project-id })
)

(define-read-only (get-researcher (researcher principal))
  (map-get? researchers { researcher: researcher })
)

(define-read-only (get-collaborator (project-id uint) (collaborator principal))
  (map-get? project-collaborators { project-id: project-id, collaborator: collaborator })
)

(define-read-only (get-dataset (project-id uint) (dataset-id uint))
  (map-get? datasets { project-id: project-id, dataset-id: dataset-id })
)

(define-read-only (get-access-permission (project-id uint) (accessor principal))
  (map-get? access-permissions { project-id: project-id, accessor: accessor })
)

(define-read-only (get-registry-stats)
  {
    total-projects: (var-get total-projects),
    total-researchers: (var-get total-researchers),
    next-project-id: (var-get next-project-id)
  }
)

(define-read-only (can-access-project (project-id uint) (accessor principal))
  (let (
    (project (map-get? research-projects { project-id: project-id }))
  )
  (match project
    p (or
        (is-eq (get access-level p) ACCESS_PUBLIC)
        (is-project-member project-id accessor)
        (is-some (map-get? access-permissions { project-id: project-id, accessor: accessor }))
      )
    false
  )
  )
)

