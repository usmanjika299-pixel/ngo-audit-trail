;; NGO Audit Trail Smart Contract
;; Immutable ledger for NGO audits, expenditures, and project outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-ngo-not-found (err u101))
(define-constant err-ngo-already-exists (err u102))
(define-constant err-audit-not-found (err u103))
(define-constant err-expenditure-not-found (err u104))
(define-constant err-project-not-found (err u105))
(define-constant err-outcome-not-found (err u106))
(define-constant err-invalid-amount (err u107))
(define-constant err-invalid-input (err u108))
(define-constant err-admin-not-found (err u109))
(define-constant err-already-admin (err u110))

;; Data Variables
(define-data-var ngo-counter uint u0)
(define-data-var audit-counter uint u0)
(define-data-var expenditure-counter uint u0)
(define-data-var project-counter uint u0)
(define-data-var outcome-counter uint u0)

;; Data Maps

;; NGO Registry
(define-map ngo-registry
  { ngo-id: uint }
  {
    name: (string-ascii 100),
    registration-number: (string-ascii 50),
    founder: principal,
    registration-block: uint,
    is-active: bool,
    total-audits: uint,
    total-expenditures: uint,
    total-projects: uint
  }
)

;; NGO Administrators
(define-map ngo-admins
  { ngo-id: uint, admin: principal }
  {
    role: (string-ascii 50),
    added-at-block: uint,
    added-by: principal,
    is-active: bool
  }
)

;; Audit Records
(define-map audit-records
  { audit-id: uint }
  {
    ngo-id: uint,
    auditor-name: (string-ascii 100),
    auditor-firm: (string-ascii 100),
    audit-period-start: (string-ascii 20),
    audit-period-end: (string-ascii 20),
    audit-type: (string-ascii 50),
    findings: (string-ascii 500),
    recommendations: (string-ascii 500),
    compliance-status: (string-ascii 50),
    recorded-by: principal,
    recorded-at-block: uint,
    audit-date: (string-ascii 20)
  }
)

;; Expenditure Ledger
(define-map expenditure-ledger
  { expenditure-id: uint }
  {
    ngo-id: uint,
    project-id: uint,
    amount: uint,
    category: (string-ascii 50),
    description: (string-ascii 200),
    vendor: (string-ascii 100),
    payment-method: (string-ascii 50),
    approved-by: principal,
    recorded-by: principal,
    recorded-at-block: uint,
    expenditure-date: (string-ascii 20)
  }
)

;; Project Registry
(define-map project-registry
  { project-id: uint }
  {
    ngo-id: uint,
    project-name: (string-ascii 100),
    description: (string-ascii 300),
    start-date: (string-ascii 20),
    end-date: (string-ascii 20),
    budget: uint,
    spent: uint,
    status: (string-ascii 20),
    location: (string-ascii 100),
    beneficiaries: uint,
    created-by: principal,
    created-at-block: uint
  }
)

;; Outcome Reports
(define-map outcome-reports
  { outcome-id: uint }
  {
    project-id: uint,
    ngo-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    impact-metrics: (string-ascii 300),
    beneficiaries-reached: uint,
    success-indicators: (string-ascii 300),
    challenges: (string-ascii 300),
    recorded-by: principal,
    recorded-at-block: uint,
    report-date: (string-ascii 20)
  }
)

;; Principal to NGO mapping
(define-map principal-to-ngo
  { principal: principal }
  { ngo-id: uint }
)

;; Private Functions

(define-private (is-ngo-admin (ngo-id uint) (caller principal))
  (match (map-get? ngo-admins { ngo-id: ngo-id, admin: caller })
    admin-data (get is-active admin-data)
    false
  )
)

(define-private (is-ngo-founder (ngo-id uint) (caller principal))
  (match (map-get? ngo-registry { ngo-id: ngo-id })
    ngo-data (is-eq (get founder ngo-data) caller)
    false
  )
)

;; Read-Only Functions

(define-read-only (get-ngo-details (ngo-id uint))
  (map-get? ngo-registry { ngo-id: ngo-id })
)

(define-read-only (get-audit-record (audit-id uint))
  (map-get? audit-records { audit-id: audit-id })
)

(define-read-only (get-expenditure-record (expenditure-id uint))
  (map-get? expenditure-ledger { expenditure-id: expenditure-id })
)

(define-read-only (get-project-details (project-id uint))
  (map-get? project-registry { project-id: project-id })
)

(define-read-only (get-outcome-report (outcome-id uint))
  (map-get? outcome-reports { outcome-id: outcome-id })
)

(define-read-only (get-admin-status (ngo-id uint) (admin principal))
  (map-get? ngo-admins { ngo-id: ngo-id, admin: admin })
)

(define-read-only (get-ngo-by-principal (principal-addr principal))
  (map-get? principal-to-ngo { principal: principal-addr })
)

(define-read-only (get-current-counters)
  {
    total-ngos: (var-get ngo-counter),
    total-audits: (var-get audit-counter),
    total-expenditures: (var-get expenditure-counter),
    total-projects: (var-get project-counter),
    total-outcomes: (var-get outcome-counter)
  }
)

;; Public Functions

;; Register new NGO
(define-public (register-ngo (name (string-ascii 100)) (registration-number (string-ascii 50)))
  (let
    (
      (new-ngo-id (+ (var-get ngo-counter) u1))
    )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len registration-number) u0) err-invalid-input)
    (asserts! (is-none (map-get? principal-to-ngo { principal: tx-sender })) err-ngo-already-exists)
    
    (map-set ngo-registry
      { ngo-id: new-ngo-id }
      {
        name: name,
        registration-number: registration-number,
        founder: tx-sender,
        registration-block: stacks-block-height,
        is-active: true,
        total-audits: u0,
        total-expenditures: u0,
        total-projects: u0
      }
    )
    
    (map-set ngo-admins
      { ngo-id: new-ngo-id, admin: tx-sender }
      {
        role: "Founder",
        added-at-block: stacks-block-height,
        added-by: tx-sender,
        is-active: true
      }
    )
    
    (map-set principal-to-ngo
      { principal: tx-sender }
      { ngo-id: new-ngo-id }
    )
    
    (var-set ngo-counter new-ngo-id)
    (ok new-ngo-id)
  )
)

;; Add administrator to NGO
(define-public (add-admin (ngo-id uint) (new-admin principal) (role (string-ascii 50)))
  (let
    (
      (ngo-data (unwrap! (map-get? ngo-registry { ngo-id: ngo-id }) err-ngo-not-found))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (is-none (map-get? ngo-admins { ngo-id: ngo-id, admin: new-admin })) err-already-admin)
    (asserts! (> (len role) u0) err-invalid-input)
    
    (map-set ngo-admins
      { ngo-id: ngo-id, admin: new-admin }
      {
        role: role,
        added-at-block: stacks-block-height,
        added-by: tx-sender,
        is-active: true
      }
    )
    
    (ok true)
  )
)

;; Record audit
(define-public (record-audit
  (ngo-id uint)
  (auditor-name (string-ascii 100))
  (auditor-firm (string-ascii 100))
  (period-start (string-ascii 20))
  (period-end (string-ascii 20))
  (audit-type (string-ascii 50))
  (findings (string-ascii 500))
  (recommendations (string-ascii 500))
  (compliance-status (string-ascii 50))
  (audit-date (string-ascii 20)))
  (let
    (
      (ngo-data (unwrap! (map-get? ngo-registry { ngo-id: ngo-id }) err-ngo-not-found))
      (new-audit-id (+ (var-get audit-counter) u1))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (> (len auditor-name) u0) err-invalid-input)
    (asserts! (> (len auditor-firm) u0) err-invalid-input)
    
    (map-set audit-records
      { audit-id: new-audit-id }
      {
        ngo-id: ngo-id,
        auditor-name: auditor-name,
        auditor-firm: auditor-firm,
        audit-period-start: period-start,
        audit-period-end: period-end,
        audit-type: audit-type,
        findings: findings,
        recommendations: recommendations,
        compliance-status: compliance-status,
        recorded-by: tx-sender,
        recorded-at-block: stacks-block-height,
        audit-date: audit-date
      }
    )
    
    (map-set ngo-registry
      { ngo-id: ngo-id }
      (merge ngo-data { total-audits: (+ (get total-audits ngo-data) u1) })
    )
    
    (var-set audit-counter new-audit-id)
    (ok new-audit-id)
  )
)

;; Create project
(define-public (create-project
  (ngo-id uint)
  (project-name (string-ascii 100))
  (description (string-ascii 300))
  (start-date (string-ascii 20))
  (end-date (string-ascii 20))
  (budget uint)
  (location (string-ascii 100))
  (beneficiaries uint))
  (let
    (
      (ngo-data (unwrap! (map-get? ngo-registry { ngo-id: ngo-id }) err-ngo-not-found))
      (new-project-id (+ (var-get project-counter) u1))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (> (len project-name) u0) err-invalid-input)
    (asserts! (> budget u0) err-invalid-amount)
    
    (map-set project-registry
      { project-id: new-project-id }
      {
        ngo-id: ngo-id,
        project-name: project-name,
        description: description,
        start-date: start-date,
        end-date: end-date,
        budget: budget,
        spent: u0,
        status: "Active",
        location: location,
        beneficiaries: beneficiaries,
        created-by: tx-sender,
        created-at-block: stacks-block-height
      }
    )
    
    (map-set ngo-registry
      { ngo-id: ngo-id }
      (merge ngo-data { total-projects: (+ (get total-projects ngo-data) u1) })
    )
    
    (var-set project-counter new-project-id)
    (ok new-project-id)
  )
)

;; Record expenditure
(define-public (record-expenditure
  (ngo-id uint)
  (project-id uint)
  (amount uint)
  (category (string-ascii 50))
  (description (string-ascii 200))
  (vendor (string-ascii 100))
  (payment-method (string-ascii 50))
  (approved-by principal)
  (expenditure-date (string-ascii 20)))
  (let
    (
      (ngo-data (unwrap! (map-get? ngo-registry { ngo-id: ngo-id }) err-ngo-not-found))
      (project-data (unwrap! (map-get? project-registry { project-id: project-id }) err-project-not-found))
      (new-expenditure-id (+ (var-get expenditure-counter) u1))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (is-eq (get ngo-id project-data) ngo-id) err-invalid-input)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> (len category) u0) err-invalid-input)
    
    (map-set expenditure-ledger
      { expenditure-id: new-expenditure-id }
      {
        ngo-id: ngo-id,
        project-id: project-id,
        amount: amount,
        category: category,
        description: description,
        vendor: vendor,
        payment-method: payment-method,
        approved-by: approved-by,
        recorded-by: tx-sender,
        recorded-at-block: stacks-block-height,
        expenditure-date: expenditure-date
      }
    )
    
    (map-set project-registry
      { project-id: project-id }
      (merge project-data { spent: (+ (get spent project-data) amount) })
    )
    
    (map-set ngo-registry
      { ngo-id: ngo-id }
      (merge ngo-data { total-expenditures: (+ (get total-expenditures ngo-data) u1) })
    )
    
    (var-set expenditure-counter new-expenditure-id)
    (ok new-expenditure-id)
  )
)

;; Record project outcome
(define-public (record-outcome
  (project-id uint)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (impact-metrics (string-ascii 300))
  (beneficiaries-reached uint)
  (success-indicators (string-ascii 300))
  (challenges (string-ascii 300))
  (report-date (string-ascii 20)))
  (let
    (
      (project-data (unwrap! (map-get? project-registry { project-id: project-id }) err-project-not-found))
      (ngo-id (get ngo-id project-data))
      (new-outcome-id (+ (var-get outcome-counter) u1))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (> (len title) u0) err-invalid-input)
    
    (map-set outcome-reports
      { outcome-id: new-outcome-id }
      {
        project-id: project-id,
        ngo-id: ngo-id,
        title: title,
        description: description,
        impact-metrics: impact-metrics,
        beneficiaries-reached: beneficiaries-reached,
        success-indicators: success-indicators,
        challenges: challenges,
        recorded-by: tx-sender,
        recorded-at-block: stacks-block-height,
        report-date: report-date
      }
    )
    
    (var-set outcome-counter new-outcome-id)
    (ok new-outcome-id)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let
    (
      (project-data (unwrap! (map-get? project-registry { project-id: project-id }) err-project-not-found))
      (ngo-id (get ngo-id project-data))
    )
    (asserts! (or (is-ngo-founder ngo-id tx-sender) (is-ngo-admin ngo-id tx-sender)) err-not-authorized)
    (asserts! (> (len new-status) u0) err-invalid-input)
    
    (map-set project-registry
      { project-id: project-id }
      (merge project-data { status: new-status })
    )
    
    (ok true)
  )
)

;; Deactivate admin
(define-public (deactivate-admin (ngo-id uint) (admin principal))
  (let
    (
      (admin-data (unwrap! (map-get? ngo-admins { ngo-id: ngo-id, admin: admin }) err-admin-not-found))
    )
    (asserts! (is-ngo-founder ngo-id tx-sender) err-not-authorized)
    
    (map-set ngo-admins
      { ngo-id: ngo-id, admin: admin }
      (merge admin-data { is-active: false })
    )
    
    (ok true)
  )
)

;; Update NGO status
(define-public (update-ngo-status (ngo-id uint) (is-active bool))
  (let
    (
      (ngo-data (unwrap! (map-get? ngo-registry { ngo-id: ngo-id }) err-ngo-not-found))
    )
    (asserts! (is-ngo-founder ngo-id tx-sender) err-not-authorized)
    
    (map-set ngo-registry
      { ngo-id: ngo-id }
      (merge ngo-data { is-active: is-active })
    )
    
    (ok true)
  )
)

;; title: ngo-audit-ledger
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

