(define-map infrastructure-projects
    { id: uint }
    {
        name: (string-ascii 200),
        description: (string-ascii 500),
        municipality: principal,
        budget: uint,
        project-type: (string-ascii 50),
        status: (string-ascii 20),
        assigned-firm: (optional principal)
    }
)

(define-map permits
    { project-id: uint, permit-type: (string-ascii 50) }
    {
        status: (string-ascii 20),
        issued-by: (optional principal),
        requirements: (string-ascii 300),
        notes: (string-ascii 200)
    }
)

(define-map inspections
    { project-id: uint, inspection-id: uint }
    {
        inspection-type: (string-ascii 100),
        scheduled-date: uint,
        inspector: principal,
        status: (string-ascii 20),
        findings: (string-ascii 400),
        approved: bool
    }
)

(define-data-var next-project-id uint u1)
(define-data-var next-inspection-id uint u1)

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROJECT_NOT_FOUND (err u101))
(define-constant ERR_PERMIT_EXISTS (err u102))
(define-constant ERR_INSPECTION_NOT_FOUND (err u103))

(define-public (create-project (name (string-ascii 200)) (description (string-ascii 500)) (budget uint) (project-type (string-ascii 50)))
    (let ((project-id (var-get next-project-id)))
        (map-set infrastructure-projects
            { id: project-id }
            {
                name: name,
                description: description,
                municipality: tx-sender,
                budget: budget,
                project-type: project-type,
                status: "planning",
                assigned-firm: none
            }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
    )
)

(define-public (assign-engineering-firm (project-id uint) (firm principal))
    (match (map-get? infrastructure-projects { id: project-id })
        project
            (if (is-eq (get municipality project) tx-sender)
                (begin
                    (map-set infrastructure-projects
                        { id: project-id }
                        (merge project { assigned-firm: (some firm), status: "assigned" })
                    )
                    (ok true)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_PROJECT_NOT_FOUND
    )
)

(define-public (request-permit (project-id uint) (permit-type (string-ascii 50)) (requirements (string-ascii 300)))
    (match (map-get? infrastructure-projects { id: project-id })
        project
            (if (or (is-eq (get municipality project) tx-sender) (is-eq (get assigned-firm project) (some tx-sender)))
                (if (is-none (map-get? permits { project-id: project-id, permit-type: permit-type }))
                    (begin
                        (map-set permits
                            { project-id: project-id, permit-type: permit-type }
                            {
                                status: "pending",
                                issued-by: none,
                                requirements: requirements,
                                notes: ""
                            }
                        )
                        (ok true)
                    )
                    ERR_PERMIT_EXISTS
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_PROJECT_NOT_FOUND
    )
)

(define-public (issue-permit (project-id uint) (permit-type (string-ascii 50)) (notes (string-ascii 200)))
    (match (map-get? permits { project-id: project-id, permit-type: permit-type })
        permit
            (begin
                (map-set permits
                    { project-id: project-id, permit-type: permit-type }
                    (merge permit { status: "approved", issued-by: (some tx-sender), notes: notes })
                )
                (ok true)
            )
        ERR_PROJECT_NOT_FOUND
    )
)

(define-public (schedule-inspection (project-id uint) (inspection-type (string-ascii 100)) (scheduled-date uint))
    (match (map-get? infrastructure-projects { id: project-id })
        project
            (if (or (is-eq (get municipality project) tx-sender) (is-eq (get assigned-firm project) (some tx-sender)))
                (let ((inspection-id (var-get next-inspection-id)))
                    (map-set inspections
                        { project-id: project-id, inspection-id: inspection-id }
                        {
                            inspection-type: inspection-type,
                            scheduled-date: scheduled-date,
                            inspector: tx-sender,
                            status: "scheduled",
                            findings: "",
                            approved: false
                        }
                    )
                    (var-set next-inspection-id (+ inspection-id u1))
                    (ok inspection-id)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_PROJECT_NOT_FOUND
    )
)

(define-public (complete-inspection (project-id uint) (inspection-id uint) (findings (string-ascii 400)) (approved bool))
    (match (map-get? inspections { project-id: project-id, inspection-id: inspection-id })
        inspection
            (if (is-eq (get inspector inspection) tx-sender)
                (begin
                    (map-set inspections
                        { project-id: project-id, inspection-id: inspection-id }
                        (merge inspection { status: "completed", findings: findings, approved: approved })
                    )
                    (ok true)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_INSPECTION_NOT_FOUND
    )
)

(define-read-only (get-project (id uint))
    (map-get? infrastructure-projects { id: id })
)

(define-read-only (get-permit (project-id uint) (permit-type (string-ascii 50)))
    (map-get? permits { project-id: project-id, permit-type: permit-type })
)

(define-read-only (get-inspection (project-id uint) (inspection-id uint))
    (map-get? inspections { project-id: project-id, inspection-id: inspection-id })
)

