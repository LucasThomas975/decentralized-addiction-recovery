;; Recovery Support Coordinator
;; Manages addiction recovery counseling, support groups, and progress tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-capacity-full (err u104))

;; Data Variables
(define-data-var counselor-counter uint u0)
(define-data-var group-counter uint u0)
(define-data-var session-counter uint u0)
(define-data-var resource-counter uint u0)

;; Recovery Counselors
(define-map recovery-counselors
    uint
    {
        counselor: principal,
        specialization: (string-ascii 100),
        credentials: (string-ascii 200),
        availability: (string-ascii 20),
        sessions-completed: uint,
        verified: bool,
        joined-at: uint
    }
)

;; Support Groups
(define-map support-groups
    uint
    {
        name: (string-ascii 200),
        facilitator: principal,
        group-type: (string-ascii 100),
        capacity: uint,
        member-count: uint,
        privacy-level: (string-ascii 20),
        meeting-schedule: (string-ascii 100),
        status: (string-ascii 20),
        created-at: uint
    }
)

;; Group Memberships
(define-map group-memberships
    { group-id: uint, member: principal }
    {
        joined-at: uint,
        anonymous: bool,
        meetings-attended: uint,
        active: bool
    }
)

;; Recovery Sessions
(define-map recovery-sessions
    uint
    {
        client: principal,
        counselor-id: uint,
        session-date: uint,
        session-type: (string-ascii 50),
        completed: bool,
        notes-hash: (string-ascii 64),
        created-at: uint
    }
)

;; Recovery Progress
(define-map recovery-progress
    principal
    {
        sobriety-start: uint,
        milestones-achieved: uint,
        sessions-attended: uint,
        groups-joined: uint,
        last-check-in: uint,
        status: (string-ascii 20)
    }
)

;; Recovery Resources
(define-map recovery-resources
    uint
    {
        title: (string-ascii 200),
        resource-type: (string-ascii 50),
        content-url: (string-ascii 200),
        description: (string-utf8 500),
        helpful-count: uint,
        verified: bool,
        created-at: uint
    }
)

;; Family Support
(define-map family-support
    { supporter: principal, supported: principal }
    {
        relationship: (string-ascii 50),
        connected-at: uint,
        active: bool
    }
)

;; Verifiers
(define-map verifiers principal bool)

;; Counselor by Principal
(define-map principal-to-counselor principal uint)

;; Public Functions

;; Counselor Management
(define-public (register-counselor
    (specialization (string-ascii 100))
    (credentials (string-ascii 200)))
    (let
        ((counselor-id (+ (var-get counselor-counter) u1)))
        (asserts! (is-none (map-get? principal-to-counselor tx-sender)) err-already-exists)
        (map-set recovery-counselors counselor-id {
            counselor: tx-sender,
            specialization: specialization,
            credentials: credentials,
            availability: "pending",
            sessions-completed: u0,
            verified: false,
            joined-at: stacks-block-height
        })
        (map-set principal-to-counselor tx-sender counselor-id)
        (var-set counselor-counter counselor-id)
        (ok counselor-id)
    )
)

(define-public (verify-counselor (counselor-id uint))
    (let
        ((counselor (unwrap! (map-get? recovery-counselors counselor-id) err-not-found)))
        (asserts! (is-verifier tx-sender) err-unauthorized)
        (map-set recovery-counselors counselor-id 
            (merge counselor { verified: true, availability: "available" }))
        (ok true)
    )
)

;; Session Management
(define-public (book-session
    (counselor-id uint)
    (session-date uint)
    (session-type (string-ascii 50)))
    (let
        ((session-id (+ (var-get session-counter) u1))
         (counselor (unwrap! (map-get? recovery-counselors counselor-id) err-not-found)))
        (asserts! (get verified counselor) err-unauthorized)
        (map-set recovery-sessions session-id {
            client: tx-sender,
            counselor-id: counselor-id,
            session-date: session-date,
            session-type: session-type,
            completed: false,
            notes-hash: "",
            created-at: stacks-block-height
        })
        (var-set session-counter session-id)
        (update-progress-sessions tx-sender)
        (ok session-id)
    )
)

(define-public (complete-session 
    (session-id uint)
    (notes-hash (string-ascii 64)))
    (let
        ((session (unwrap! (map-get? recovery-sessions session-id) err-not-found))
         (counselor-id (get counselor-id session))
         (counselor (unwrap! (map-get? recovery-counselors counselor-id) err-not-found)))
        (asserts! (is-eq (get counselor counselor) tx-sender) err-unauthorized)
        (map-set recovery-sessions session-id 
            (merge session { completed: true, notes-hash: notes-hash }))
        (map-set recovery-counselors counselor-id 
            (merge counselor { sessions-completed: (+ (get sessions-completed counselor) u1) }))
        (ok true)
    )
)

;; Support Group Management
(define-public (create-support-group
    (name (string-ascii 200))
    (group-type (string-ascii 100))
    (capacity uint)
    (privacy-level (string-ascii 20))
    (meeting-schedule (string-ascii 100)))
    (let
        ((group-id (+ (var-get group-counter) u1)))
        (map-set support-groups group-id {
            name: name,
            facilitator: tx-sender,
            group-type: group-type,
            capacity: capacity,
            member-count: u0,
            privacy-level: privacy-level,
            meeting-schedule: meeting-schedule,
            status: "active",
            created-at: stacks-block-height
        })
        (var-set group-counter group-id)
        (ok group-id)
    )
)

(define-public (join-group (group-id uint) (anonymous bool))
    (let
        ((group (unwrap! (map-get? support-groups group-id) err-not-found)))
        (asserts! (is-none (map-get? group-memberships { group-id: group-id, member: tx-sender })) err-already-exists)
        (asserts! (< (get member-count group) (get capacity group)) err-capacity-full)
        (map-set group-memberships { group-id: group-id, member: tx-sender }
            {
                joined-at: stacks-block-height,
                anonymous: anonymous,
                meetings-attended: u0,
                active: true
            })
        (map-set support-groups group-id 
            (merge group { member-count: (+ (get member-count group) u1) }))
        (update-progress-groups tx-sender)
        (ok true)
    )
)

(define-public (record-attendance (group-id uint) (member principal))
    (let
        ((group (unwrap! (map-get? support-groups group-id) err-not-found))
         (membership (unwrap! (map-get? group-memberships { group-id: group-id, member: member }) err-not-found)))
        (asserts! (is-eq (get facilitator group) tx-sender) err-unauthorized)
        (map-set group-memberships { group-id: group-id, member: member }
            (merge membership { meetings-attended: (+ (get meetings-attended membership) u1) }))
        (ok true)
    )
)

;; Progress Tracking
(define-public (start-recovery-journey)
    (begin
        (asserts! (is-none (map-get? recovery-progress tx-sender)) err-already-exists)
        (map-set recovery-progress tx-sender {
            sobriety-start: stacks-block-height,
            milestones-achieved: u0,
            sessions-attended: u0,
            groups-joined: u0,
            last-check-in: stacks-block-height,
            status: "active"
        })
        (ok true)
    )
)

(define-public (record-milestone)
    (let
        ((progress (unwrap! (map-get? recovery-progress tx-sender) err-not-found)))
        (map-set recovery-progress tx-sender 
            (merge progress { 
                milestones-achieved: (+ (get milestones-achieved progress) u1),
                last-check-in: stacks-block-height
            }))
        (ok true)
    )
)

;; Resource Management
(define-public (contribute-resource
    (title (string-ascii 200))
    (resource-type (string-ascii 50))
    (content-url (string-ascii 200))
    (description (string-utf8 500)))
    (let
        ((resource-id (+ (var-get resource-counter) u1)))
        (map-set recovery-resources resource-id {
            title: title,
            resource-type: resource-type,
            content-url: content-url,
            description: description,
            helpful-count: u0,
            verified: false,
            created-at: stacks-block-height
        })
        (var-set resource-counter resource-id)
        (ok resource-id)
    )
)

(define-public (verify-resource (resource-id uint))
    (let
        ((resource (unwrap! (map-get? recovery-resources resource-id) err-not-found)))
        (asserts! (is-verifier tx-sender) err-unauthorized)
        (map-set recovery-resources resource-id 
            (merge resource { verified: true }))
        (ok true)
    )
)

;; Family Support
(define-public (connect-family-support 
    (supported principal)
    (relationship (string-ascii 50)))
    (begin
        (map-set family-support { supporter: tx-sender, supported: supported }
            {
                relationship: relationship,
                connected-at: stacks-block-height,
                active: true
            })
        (ok true)
    )
)

;; Admin Functions
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set verifiers verifier true)
        (ok true)
    )
)

;; Read-Only Functions
(define-read-only (get-counselor (counselor-id uint))
    (map-get? recovery-counselors counselor-id)
)

(define-read-only (get-group (group-id uint))
    (map-get? support-groups group-id)
)

(define-read-only (get-progress (user principal))
    (map-get? recovery-progress user)
)

(define-read-only (get-resource (resource-id uint))
    (map-get? recovery-resources resource-id)
)

(define-read-only (is-verifier (user principal))
    (default-to false (map-get? verifiers user))
)

(define-read-only (get-counselor-count)
    (var-get counselor-counter)
)

(define-read-only (get-group-count)
    (var-get group-counter)
)

;; Private Functions
(define-private (update-progress-sessions (user principal))
    (let
        ((progress (default-to 
            { sobriety-start: stacks-block-height, milestones-achieved: u0, sessions-attended: u0, groups-joined: u0, last-check-in: stacks-block-height, status: "active" }
            (map-get? recovery-progress user))))
        (map-set recovery-progress user 
            (merge progress { 
                sessions-attended: (+ (get sessions-attended progress) u1),
                last-check-in: stacks-block-height
            }))
    )
)

(define-private (update-progress-groups (user principal))
    (let
        ((progress (default-to 
            { sobriety-start: stacks-block-height, milestones-achieved: u0, sessions-attended: u0, groups-joined: u0, last-check-in: stacks-block-height, status: "active" }
            (map-get? recovery-progress user))))
        (map-set recovery-progress user 
            (merge progress { 
                groups-joined: (+ (get groups-joined progress) u1),
                last-check-in: stacks-block-height
            }))
    )
)

;; Initialize
(map-set verifiers contract-owner true)
