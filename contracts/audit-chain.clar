;; AuditChain - Blockchain Audit Firm Smart Contract
;; A comprehensive system for on-chain financial reporting and audit management
;; Enables auditors to register, submit reports, and maintain transparent audit trails

;; Constants for error handling
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-AUDIT-NOT-REQUESTED (err u104))
(define-constant ERR-AUDIT-ALREADY-SUBMITTED (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))
(define-constant ERR-INVALID-STATUS (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Audit status constants
(define-constant STATUS-REQUESTED u0)
(define-constant STATUS-IN-PROGRESS u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-APPROVED u3)
(define-constant STATUS-DISPUTED u4)

;; Audit fee (in microSTX)
(define-constant AUDIT-FEE u1000000) ;; 1 STX

;; Data structures

;; Auditor registration data
(define-map auditors
  { auditor: principal }
  {
    name: (string-ascii 100),
    license-id: (string-ascii 50),
    specialization: (string-ascii 100),
    experience-years: uint,
    total-audits: uint,
    rating: uint, ;; out of 100
    is-active: bool,
    registration-block: uint
  }
)

;; Company registration data
(define-map companies
  { company: principal }
  {
    name: (string-ascii 100),
    industry: (string-ascii 50),
    registration-number: (string-ascii 50),
    total-audits-requested: uint,
    compliance-score: uint, ;; out of 100
    is-verified: bool,
    registration-block: uint
  }
)

;; Audit request and report data
(define-map audits
  { audit-id: uint }
  {
    company: principal,
    auditor: principal,
    audit-type: (string-ascii 50),
    status: uint,
    requested-block: uint,
    completion-block: (optional uint),
    fee-paid: uint,
    report-hash: (optional (buff 32)),
    financial-period: (string-ascii 20),
    findings-summary: (optional (string-ascii 500))
  }
)

;; Financial data storage
(define-map financial-data
  { company: principal, period: (string-ascii 20) }
  {
    revenue: uint,
    expenses: uint,
    assets: uint,
    liabilities: uint,
    equity: uint,
    cash-flow: int,
    data-hash: (buff 32),
    submitted-block: uint,
    is-verified: bool,
    verifying-auditor: (optional principal)
  }
)

;; Audit counters and tracking
(define-data-var next-audit-id uint u1)
(define-data-var total-auditors uint u0)
(define-data-var total-companies uint u0)
(define-data-var contract-balance uint u0)

;; Read-only functions

;; Get auditor information
(define-read-only (get-auditor-info (auditor principal))
  (map-get? auditors { auditor: auditor })
)

;; Get company information
(define-read-only (get-company-info (company principal))
  (map-get? companies { company: company })
)

;; Get audit details
(define-read-only (get-audit-details (audit-id uint))
  (map-get? audits { audit-id: audit-id })
)

;; Get financial data for a specific period
(define-read-only (get-financial-data (company principal) (period (string-ascii 20)))
  (map-get? financial-data { company: company, period: period })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-auditors: (var-get total-auditors),
    total-companies: (var-get total-companies),
    next-audit-id: (var-get next-audit-id),
    contract-balance: (var-get contract-balance)
  }
)

;; Check if principal is registered auditor
(define-read-only (is-registered-auditor (auditor principal))
  (match (map-get? auditors { auditor: auditor })
    auditor-data (get is-active auditor-data)
    false
  )
)

;; Check if principal is registered company
(define-read-only (is-registered-company (company principal))
  (is-some (map-get? companies { company: company }))
)

;; Calculate audit fee based on company size and audit type
(define-read-only (calculate-audit-fee (audit-type (string-ascii 50)))
  (if (or (is-eq audit-type "comprehensive")
          (is-eq audit-type "statutory"))
      (* AUDIT-FEE u2) ;; 2 STX for comprehensive audits
      AUDIT-FEE ;; 1 STX for basic audits
  )
)

;; Public functions

;; Register as an auditor
(define-public (register-auditor 
    (name (string-ascii 100))
    (license-id (string-ascii 50))
    (specialization (string-ascii 100))
    (experience-years uint)
  )
  (let (
    (auditor-exists (is-some (map-get? auditors { auditor: tx-sender })))
  )
    (asserts! (not auditor-exists) ERR-ALREADY-REGISTERED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len license-id) u0) ERR-INVALID-INPUT)
    
    (map-set auditors
      { auditor: tx-sender }
      {
        name: name,
        license-id: license-id,
        specialization: specialization,
        experience-years: experience-years,
        total-audits: u0,
        rating: u85, ;; Default starting rating
        is-active: true,
        registration-block: burn-block-height
      }
    )
    
    (var-set total-auditors (+ (var-get total-auditors) u1))
    (ok "Auditor registered successfully")
  )
)

;; Register as a company
(define-public (register-company
    (name (string-ascii 100))
    (industry (string-ascii 50))
    (registration-number (string-ascii 50))
  )
  (let (
    (company-exists (is-some (map-get? companies { company: tx-sender })))
  )
    (asserts! (not company-exists) ERR-ALREADY-REGISTERED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len registration-number) u0) ERR-INVALID-INPUT)
    
    (map-set companies
      { company: tx-sender }
      {
        name: name,
        industry: industry,
        registration-number: registration-number,
        total-audits-requested: u0,
        compliance-score: u50, ;; Default starting score
        is-verified: false,
        registration-block: burn-block-height
      }
    )
    
    (var-set total-companies (+ (var-get total-companies) u1))
    (ok "Company registered successfully")
  )
)

;; Submit financial data for audit
(define-public (submit-financial-data
    (period (string-ascii 20))
    (revenue uint)
    (expenses uint)
    (assets uint)
    (liabilities uint)
    (equity uint)
    (cash-flow int)
    (data-hash (buff 32))
  )
  (let (
    (company-registered (is-registered-company tx-sender))
    (existing-data (map-get? financial-data { company: tx-sender, period: period }))
  )
    (asserts! company-registered ERR-NOT-AUTHORIZED)
    (asserts! (> (len period) u0) ERR-INVALID-INPUT)
    (asserts! (> revenue u0) ERR-INVALID-INPUT)
    
    (map-set financial-data
      { company: tx-sender, period: period }
      {
        revenue: revenue,
        expenses: expenses,
        assets: assets,
        liabilities: liabilities,
        equity: equity,
        cash-flow: cash-flow,
        data-hash: data-hash,
        submitted-block: burn-block-height,
        is-verified: false,
        verifying-auditor: none
      }
    )
    
    (ok "Financial data submitted successfully")
  )
)

;; Request an audit
(define-public (request-audit
    (auditor principal)
    (audit-type (string-ascii 50))
    (financial-period (string-ascii 20))
  )
  (let (
    (audit-id (var-get next-audit-id))
    (audit-fee (calculate-audit-fee audit-type))
    (company-registered (is-registered-company tx-sender))
    (auditor-active (is-registered-auditor auditor))
  )
    (asserts! company-registered ERR-NOT-AUTHORIZED)
    (asserts! auditor-active ERR-NOT-FOUND)
    (asserts! (>= (stx-get-balance tx-sender) audit-fee) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer audit fee to contract
    (try! (stx-transfer? audit-fee tx-sender (as-contract tx-sender)))
    
    ;; Create audit record
    (map-set audits
      { audit-id: audit-id }
      {
        company: tx-sender,
        auditor: auditor,
        audit-type: audit-type,
        status: STATUS-REQUESTED,
        requested-block: burn-block-height,
        completion-block: none,
        fee-paid: audit-fee,
        report-hash: none,
        financial-period: financial-period,
        findings-summary: none
      }
    )
    
    ;; Update company audit count
    (match (map-get? companies { company: tx-sender })
      company-data
        (map-set companies
          { company: tx-sender }
          (merge company-data { total-audits-requested: (+ (get total-audits-requested company-data) u1) })
        )
      false
    )
    
    ;; Update counters
    (var-set next-audit-id (+ audit-id u1))
    (var-set contract-balance (+ (var-get contract-balance) audit-fee))
    
    (ok audit-id)
  )
)

;; Accept audit request (auditor only)
(define-public (accept-audit-request (audit-id uint))
  (let (
    (audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-NOT-FOUND))
    (auditor-registered (is-registered-auditor tx-sender))
  )
    (asserts! auditor-registered ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get auditor audit-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status audit-data) STATUS-REQUESTED) ERR-INVALID-STATUS)
    
    ;; Update audit status
    (map-set audits
      { audit-id: audit-id }
      (merge audit-data { status: STATUS-IN-PROGRESS })
    )
    
    (ok "Audit request accepted")
  )
)

;; Submit audit report (auditor only)
(define-public (submit-audit-report
    (audit-id uint)
    (report-hash (buff 32))
    (findings-summary (string-ascii 500))
    (verify-financial-data bool)
  )
  (let (
    (audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-NOT-FOUND))
    (auditor-registered (is-registered-auditor tx-sender))
  )
    (asserts! auditor-registered ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get auditor audit-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status audit-data) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    (asserts! (> (len findings-summary) u0) ERR-INVALID-INPUT)
    
    ;; Update audit with report
    (map-set audits
      { audit-id: audit-id }
      (merge audit-data {
        status: STATUS-COMPLETED,
        completion-block: (some burn-block-height),
        report-hash: (some report-hash),
        findings-summary: (some findings-summary)
      })
    )
    
    ;; If verifying financial data, update the financial data record
    (if verify-financial-data
      (match (map-get? financial-data { company: (get company audit-data), period: (get financial-period audit-data) })
        fin-data
          (map-set financial-data
            { company: (get company audit-data), period: (get financial-period audit-data) }
            (merge fin-data { is-verified: true, verifying-auditor: (some tx-sender) })
          )
        false
      )
      true
    )
    
    ;; Update auditor statistics
    (match (map-get? auditors { auditor: tx-sender })
      auditor-data
        (map-set auditors
          { auditor: tx-sender }
          (merge auditor-data { total-audits: (+ (get total-audits auditor-data) u1) })
        )
      false
    )
    
    (ok "Audit report submitted successfully")
  )
)

;; Approve audit report (company only)
(define-public (approve-audit-report (audit-id uint))
  (let (
    (audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-NOT-FOUND))
    (company-registered (is-registered-company tx-sender))
    (audit-fee (get fee-paid audit-data))
  )
    (asserts! company-registered ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get company audit-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status audit-data) STATUS-COMPLETED) ERR-INVALID-STATUS)
    
    ;; Update audit status
    (map-set audits
      { audit-id: audit-id }
      (merge audit-data { status: STATUS-APPROVED })
    )
    
    ;; Transfer fee to auditor
    (try! (as-contract (stx-transfer? audit-fee tx-sender (get auditor audit-data))))
    
    ;; Update contract balance
    (var-set contract-balance (- (var-get contract-balance) audit-fee))
    
    ;; Update company compliance score
    (match (map-get? companies { company: tx-sender })
      company-data
        (let ((new-score (+ (get compliance-score company-data) u5)))
          (map-set companies
            { company: tx-sender }
            (merge company-data { compliance-score: (if (> new-score u100) u100 new-score) })
          )
        )
      false
    )
    
    (ok "Audit report approved and payment released")
  )
)

;; Update auditor information
(define-public (update-auditor-info
    (name (string-ascii 100))
    (specialization (string-ascii 100))
    (experience-years uint)
  )
  (let (
    (auditor-data (unwrap! (map-get? auditors { auditor: tx-sender }) ERR-NOT-AUTHORIZED))
  )
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    (map-set auditors
      { auditor: tx-sender }
      (merge auditor-data {
        name: name,
        specialization: specialization,
        experience-years: experience-years
      })
    )
    
    (ok "Auditor information updated successfully")
  )
)

;; Deactivate auditor (self or contract owner)
(define-public (deactivate-auditor (auditor principal))
  (let (
    (auditor-data (unwrap! (map-get? auditors { auditor: auditor }) ERR-NOT-FOUND))
    (is-authorized (or (is-eq tx-sender auditor) (is-eq tx-sender CONTRACT-OWNER)))
  )
    (asserts! is-authorized ERR-NOT-AUTHORIZED)
    
    (map-set auditors
      { auditor: auditor }
      (merge auditor-data { is-active: false })
    )
    
    (ok "Auditor deactivated successfully")
  )
)

;; Emergency functions (contract owner only)
(define-public (emergency-withdraw (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get contract-balance)) ERR-INSUFFICIENT-BALANCE)
    
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    (var-set contract-balance (- (var-get contract-balance) amount))
    
    (ok "Emergency withdrawal completed")
  )
)
