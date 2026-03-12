;; RailMerge - Blockchain-Powered Customs and Trade Compliance Platform

;; =========================================================
;; CONSTANTS
;; =========================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u101))
(define-constant ERR-SHIPMENT-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-COMPLIANCE-FAILED (err u104))
(define-constant ERR-DOCUMENT-NOT-VERIFIED (err u105))
(define-constant ERR-MILESTONE-NOT-MET (err u106))
(define-constant ERR-INSUFFICIENT-ESCROW (err u107))
(define-constant ERR-INVALID-PARTICIPANT (err u108))

;; Shipment status codes
(define-constant STATUS-REGISTERED u1)
(define-constant STATUS-IN-TRANSIT u2)
(define-constant STATUS-AT-BORDER u3)
(define-constant STATUS-CLEARED u4)
(define-constant STATUS-DELIVERED u5)
(define-constant STATUS-FLAGGED u6)

;; Participant roles
(define-constant ROLE-MANUFACTURER u1)
(define-constant ROLE-LOGISTICS u2)
(define-constant ROLE-CUSTOMS u3)      ;; proof-of-authority regulatory node
(define-constant ROLE-REGULATOR u4)   ;; proof-of-authority regulatory node

;; =========================================================
;; DATA MAPS AND VARS
;; =========================================================

;; Global shipment counter
(define-data-var shipment-nonce uint u0)

;; Registered participants and their roles
(define-map participants
  { address: principal }
  {
    role: uint,
    jurisdiction: (string-ascii 10),
    active: bool
  }
)

;; Core shipment digital twin
(define-map shipments
  { shipment-id: uint }
  {
    owner: principal,
    origin-jurisdiction: (string-ascii 10),
    dest-jurisdiction: (string-ascii 10),
    cargo-description: (string-ascii 64),
    declared-value: uint,           ;; in microSTX
    status: uint,
    compliance-score: uint,         ;; 0-100
    risk-flag: bool,
    escrow-amount: uint,            ;; microSTX held in escrow
    created-at: uint,               ;; block height
    updated-at: uint
  }
)

;; Document registry for each shipment
;; document-type: "INVOICE", "CERT_ORIGIN", "PACKING_LIST", "CUSTOMS_DECL"
(define-map shipment-documents
  { shipment-id: uint, document-type: (string-ascii 20) }
  {
    doc-hash: (buff 32),            ;; SHA-256 hash of document
    verified-by: (optional principal),
    verified-at: (optional uint),
    is-valid: bool
  }
)

;; Compliance rules per jurisdiction pair
(define-map jurisdiction-rules
  { origin: (string-ascii 10), destination: (string-ascii 10) }
  {
    duty-rate-bps: uint,            ;; basis points (e.g. 500 = 5%)
    required-docs: uint,            ;; bitmask of required document types
    min-compliance-score: uint,     ;; minimum score to clear
    active: bool
  }
)

;; Delivery milestones for trade finance
(define-map delivery-milestones
  { shipment-id: uint, milestone-id: uint }
  {
    description: (string-ascii 64),
    release-amount: uint,           ;; microSTX to release on completion
    completed: bool,
    completed-at: (optional uint),
    completed-by: (optional principal)
  }
)

;; Audit trail - last 1 entry per shipment per action (simplified immutable log)
(define-map audit-log
  { shipment-id: uint, entry-id: uint }
  {
    actor: principal,
    action: (string-ascii 32),
    block-height: uint,
    metadata: (string-ascii 64)
  }
)

(define-map shipment-audit-nonce
  { shipment-id: uint }
  { nonce: uint }
)

;; =========================================================
;; PRIVATE HELPERS
;; =========================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (get-participant-role (addr principal))
  (match (map-get? participants { address: addr })
    entry (get role entry)
    u0
  )
)

(define-private (is-customs-or-regulator (addr principal))
  (let ((role (get-participant-role addr)))
    (or (is-eq role ROLE-CUSTOMS) (is-eq role ROLE-REGULATOR))
  )
)

(define-private (calculate-duty (declared-value uint) (duty-rate-bps uint))
  ;; duty = declared-value * duty-rate-bps / 10000
  (/ (* declared-value duty-rate-bps) u10000)
)

(define-private (write-audit
    (shipment-id uint)
    (action (string-ascii 32))
    (metadata (string-ascii 64)))
  (let (
    (current-nonce (default-to u0
      (get nonce (map-get? shipment-audit-nonce { shipment-id: shipment-id }))))
    (next-nonce (+ current-nonce u1))
  )
    (map-set audit-log
      { shipment-id: shipment-id, entry-id: next-nonce }
      {
        actor: tx-sender,
        action: action,
        block-height: block-height,
        metadata: metadata
      }
    )
    (map-set shipment-audit-nonce
      { shipment-id: shipment-id }
      { nonce: next-nonce }
    )
    true
  )
)

;; =========================================================
;; ADMIN FUNCTIONS
;; =========================================================

;; Register a participant with a role and jurisdiction
(define-public (register-participant
    (addr principal)
    (role uint)
    (jurisdiction (string-ascii 10)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts!
      (or (is-eq role ROLE-MANUFACTURER)
          (is-eq role ROLE-LOGISTICS)
          (is-eq role ROLE-CUSTOMS)
          (is-eq role ROLE-REGULATOR))
      ERR-INVALID-PARTICIPANT)
    (map-set participants
      { address: addr }
      { role: role, jurisdiction: jurisdiction, active: true }
    )
    (ok true)
  )
)

;; Set compliance rules for a jurisdiction pair
(define-public (set-jurisdiction-rules
    (origin (string-ascii 10))
    (destination (string-ascii 10))
    (duty-rate-bps uint)
    (required-docs uint)
    (min-compliance-score uint))
  (begin
    (asserts! (is-customs-or-regulator tx-sender) ERR-NOT-AUTHORIZED)
    (map-set jurisdiction-rules
      { origin: origin, destination: destination }
      {
        duty-rate-bps: duty-rate-bps,
        required-docs: required-docs,
        min-compliance-score: min-compliance-score,
        active: true
      }
    )
    (ok true)
  )
)

;; =========================================================
;; SHIPMENT LIFECYCLE
;; =========================================================

;; Register a new shipment digital twin with optional escrow
(define-public (register-shipment
    (origin-jurisdiction (string-ascii 10))
    (dest-jurisdiction (string-ascii 10))
    (cargo-description (string-ascii 64))
    (declared-value uint)
    (escrow-amount uint))
  (let (
    (new-id (+ (var-get shipment-nonce) u1))
  )
    ;; Transfer escrow funds into contract if provided
    (if (> escrow-amount u0)
      (try! (stx-transfer? escrow-amount tx-sender (as-contract tx-sender)))
      true
    )
    (var-set shipment-nonce new-id)
    (map-set shipments
      { shipment-id: new-id }
      {
        owner: tx-sender,
        origin-jurisdiction: origin-jurisdiction,
        dest-jurisdiction: dest-jurisdiction,
        cargo-description: cargo-description,
        declared-value: declared-value,
        status: STATUS-REGISTERED,
        compliance-score: u50,       ;; baseline score
        risk-flag: false,
        escrow-amount: escrow-amount,
        created-at: block-height,
        updated-at: block-height
      }
    )
    (write-audit new-id "SHIPMENT_REGISTERED" cargo-description)
    (ok new-id)
  )
)

;; Update shipment status (logistics providers and customs only)
(define-public (update-shipment-status (shipment-id uint) (new-status uint))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
    (role (get-participant-role tx-sender))
  )
    ;; Only owner, logistics, or customs can update status
    (asserts!
      (or (is-eq tx-sender (get owner shipment))
          (is-eq role ROLE-LOGISTICS)
          (is-eq role ROLE-CUSTOMS))
      ERR-NOT-AUTHORIZED)
    (asserts!
      (and (>= new-status STATUS-REGISTERED) (<= new-status STATUS-FLAGGED))
      ERR-INVALID-STATUS)
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: new-status, updated-at: block-height })
    )
    (write-audit shipment-id "STATUS_UPDATED" "status change")
    (ok true)
  )
)

;; =========================================================
;; DOCUMENT VERIFICATION
;; =========================================================

;; Submit a document hash for a shipment
(define-public (submit-document
    (shipment-id uint)
    (document-type (string-ascii 20))
    (doc-hash (buff 32)))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner shipment)) ERR-NOT-AUTHORIZED)
    (map-set shipment-documents
      { shipment-id: shipment-id, document-type: document-type }
      {
        doc-hash: doc-hash,
        verified-by: none,
        verified-at: none,
        is-valid: false
      }
    )
    (write-audit shipment-id "DOCUMENT_SUBMITTED" document-type)
    (ok true)
  )
)

;; Customs/regulator verifies a submitted document
(define-public (verify-document
    (shipment-id uint)
    (document-type (string-ascii 20))
    (is-valid bool))
  (let (
    (doc (unwrap!
      (map-get? shipment-documents
        { shipment-id: shipment-id, document-type: document-type })
      ERR-DOCUMENT-NOT-VERIFIED))
  )
    (asserts! (is-customs-or-regulator tx-sender) ERR-NOT-AUTHORIZED)
    (map-set shipment-documents
      { shipment-id: shipment-id, document-type: document-type }
      (merge doc {
        verified-by: (some tx-sender),
        verified-at: (some block-height),
        is-valid: is-valid
      })
    )
    (write-audit shipment-id "DOCUMENT_VERIFIED" document-type)
    (ok true)
  )
)

;; =========================================================
;; COMPLIANCE CHECK AND CLEARANCE
;; =========================================================

;; Run automated compliance check against jurisdiction rules.
;; Updates the compliance score and risk flag on the shipment.
;; Returns calculated duty amount.
(define-public (run-compliance-check (shipment-id uint))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
    (rules (map-get? jurisdiction-rules
      { origin: (get origin-jurisdiction shipment),
        destination: (get dest-jurisdiction shipment) }))
  )
    (asserts! (is-customs-or-regulator tx-sender) ERR-NOT-AUTHORIZED)
    (match rules
      rule-data
      (let (
        (duty (calculate-duty (get declared-value shipment)
                              (get duty-rate-bps rule-data)))
        ;; Simple risk flag: high declared value or low compliance score
        (risk (or (> (get declared-value shipment) u1000000000)
                  (< (get compliance-score shipment) u40)))
        (new-score (if risk u30 u85))
      )
        (map-set shipments
          { shipment-id: shipment-id }
          (merge shipment {
            compliance-score: new-score,
            risk-flag: risk,
            updated-at: block-height
          })
        )
        (write-audit shipment-id "COMPLIANCE_CHECK_RUN" "automated check")
        (ok { duty-amount: duty, risk-flag: risk, compliance-score: new-score })
      )
      ;; No rules found for this jurisdiction pair
      (ok { duty-amount: u0, risk-flag: false, compliance-score: u50 })
    )
  )
)

;; Clear a shipment after compliance checks pass
(define-public (clear-shipment (shipment-id uint))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
    (rules (map-get? jurisdiction-rules
      { origin: (get origin-jurisdiction shipment),
        destination: (get dest-jurisdiction shipment) }))
  )
    (asserts! (is-customs-or-regulator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get risk-flag shipment)) ERR-COMPLIANCE-FAILED)
    (match rules
      rule-data
      (begin
        (asserts!
          (>= (get compliance-score shipment)
              (get min-compliance-score rule-data))
          ERR-COMPLIANCE-FAILED)
        (map-set shipments
          { shipment-id: shipment-id }
          (merge shipment {
            status: STATUS-CLEARED,
            updated-at: block-height
          })
        )
        (write-audit shipment-id "SHIPMENT_CLEARED" "customs clearance granted")
        (ok true)
      )
      (begin
        ;; No rules means no restrictions - allow clearance
        (map-set shipments
          { shipment-id: shipment-id }
          (merge shipment {
            status: STATUS-CLEARED,
            updated-at: block-height
          })
        )
        (write-audit shipment-id "SHIPMENT_CLEARED" "no rules, auto-cleared")
        (ok true)
      )
    )
  )
)

;; =========================================================
;; TRADE FINANCE - MILESTONE ESCROW
;; =========================================================

;; Add a delivery milestone tied to escrow release
(define-public (add-milestone
    (shipment-id uint)
    (milestone-id uint)
    (description (string-ascii 64))
    (release-amount uint))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner shipment)) ERR-NOT-AUTHORIZED)
    (asserts! (<= release-amount (get escrow-amount shipment)) ERR-INSUFFICIENT-ESCROW)
    (map-set delivery-milestones
      { shipment-id: shipment-id, milestone-id: milestone-id }
      {
        description: description,
        release-amount: release-amount,
        completed: false,
        completed-at: none,
        completed-by: none
      }
    )
    (ok true)
  )
)

;; Complete a milestone and release escrow funds to shipment owner
(define-public (complete-milestone
    (shipment-id uint)
    (milestone-id uint)
    (recipient principal))
  (let (
    (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id })
                       ERR-SHIPMENT-NOT-FOUND))
    (milestone (unwrap!
      (map-get? delivery-milestones
        { shipment-id: shipment-id, milestone-id: milestone-id })
      ERR-MILESTONE-NOT-MET))
  )
    (asserts! (is-customs-or-regulator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status shipment) STATUS-CLEARED) ERR-COMPLIANCE-FAILED)
    (let (
      (milestone-desc (get description milestone))
      (release-amount (get release-amount milestone))
      (new-escrow (- (get escrow-amount shipment) release-amount))
    )
      ;; Release funds from contract escrow to recipient
      (try! (as-contract (stx-transfer? release-amount tx-sender recipient)))
      ;; Mark milestone complete
      (map-set delivery-milestones
        { shipment-id: shipment-id, milestone-id: milestone-id }
        (merge milestone {
          completed: true,
          completed-at: (some block-height),
          completed-by: (some tx-sender)
        })
      )
      ;; Update remaining escrow on shipment
      (map-set shipments
        { shipment-id: shipment-id }
        (merge shipment { escrow-amount: new-escrow, updated-at: block-height })
      )
      (write-audit shipment-id "MILESTONE_COMPLETED" milestone-desc)
      (ok release-amount)
    )
  )
)

;; =========================================================
;; READ-ONLY FUNCTIONS
;; =========================================================

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-document
    (shipment-id uint)
    (document-type (string-ascii 20)))
  (map-get? shipment-documents
    { shipment-id: shipment-id, document-type: document-type })
)

(define-read-only (get-milestone (shipment-id uint) (milestone-id uint))
  (map-get? delivery-milestones
    { shipment-id: shipment-id, milestone-id: milestone-id })
)

(define-read-only (get-jurisdiction-rules
    (origin (string-ascii 10))
    (destination (string-ascii 10)))
  (map-get? jurisdiction-rules { origin: origin, destination: destination })
)

(define-read-only (get-participant (addr principal))
  (map-get? participants { address: addr })
)

(define-read-only (get-audit-entry (shipment-id uint) (entry-id uint))
  (map-get? audit-log { shipment-id: shipment-id, entry-id: entry-id })
)

(define-read-only (get-total-shipments)
  (var-get shipment-nonce)
)

(define-read-only (calculate-duty-preview
    (declared-value uint)
    (origin (string-ascii 10))
    (destination (string-ascii 10)))
  (match (map-get? jurisdiction-rules { origin: origin, destination: destination })
    rule-data (ok (calculate-duty declared-value (get duty-rate-bps rule-data)))
    (ok u0)
  )
)
