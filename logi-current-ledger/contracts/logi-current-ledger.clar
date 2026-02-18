;; LogiCurrent Ledger - Supply Chain Transparency Contract

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u101))
(define-constant ERR-SHIPMENT-EXISTS (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-INVALID-SCORE (err u104))
(define-constant ERR-NOT-REGISTERED (err u105))

;; Shipment status codes
;; 0 = created, 1 = in-transit, 2 = delivered, 3 = flagged, 4 = cancelled
(define-constant STATUS-CREATED u0)
(define-constant STATUS-IN-TRANSIT u1)
(define-constant STATUS-DELIVERED u2)
(define-constant STATUS-FLAGGED u3)
(define-constant STATUS-CANCELLED u4)

;; Max compliance score (100 points)
(define-constant MAX-COMPLIANCE-SCORE u100)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Global shipment counter
(define-data-var shipment-counter uint u0)

;; Registered stakeholders (principals allowed to interact)
(define-map registered-stakeholders
  principal
  { role: (string-ascii 32), active: bool }
)

;; Core shipment records
(define-map shipments
  uint  ;; shipment-id
  {
    owner: principal,
    origin: (string-ascii 64),
    destination: (string-ascii 64),
    product-id: (string-ascii 64),
    status: uint,
    compliance-score: uint,       ;; 0-100
    carbon-units: uint,           ;; kg CO2 equivalent, scaled x100
    anomaly-flag: bool,
    created-at: uint,             ;; block height
    updated-at: uint
  }
)

;; Audit trail: one entry per status change
(define-map shipment-audit-log
  { shipment-id: uint, entry-index: uint }
  {
    actor: principal,
    old-status: uint,
    new-status: uint,
    note: (string-ascii 128),
    block-height: uint
  }
)

;; Per-shipment audit log counter
(define-map audit-log-counter
  uint  ;; shipment-id
  uint  ;; next entry index
)

;; Compliance adjustment history
(define-map compliance-history
  { shipment-id: uint, entry-index: uint }
  {
    old-score: uint,
    new-score: uint,
    reason: (string-ascii 128),
    block-height: uint
  }
)

(define-map compliance-history-counter
  uint
  uint
)

;; Permissioned transparency: which principals can view a shipment
(define-map shipment-viewers
  { shipment-id: uint, viewer: principal }
  bool
)

;; Carbon offset recommendations log
(define-map carbon-offset-log
  { shipment-id: uint, entry-index: uint }
  {
    carbon-units: uint,
    recommendation: (string-ascii 128),
    block-height: uint
  }
)

(define-map carbon-offset-counter
  uint
  uint
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-registered (who principal))
  (match (map-get? registered-stakeholders who)
    entry (get active entry)
    false
  )
)

(define-private (is-shipment-owner (shipment-id uint))
  (match (map-get? shipments shipment-id)
    shipment (is-eq tx-sender (get owner shipment))
    false
  )
)

(define-private (can-view-shipment (shipment-id uint) (viewer principal))
  (or
    (is-contract-owner)
    (is-shipment-owner shipment-id)
    (default-to false (map-get? shipment-viewers { shipment-id: shipment-id, viewer: viewer }))
  )
)

(define-private (valid-status-transition (old-status uint) (new-status uint))
  (or
    ;; created -> in-transit or cancelled
    (and (is-eq old-status STATUS-CREATED)
         (or (is-eq new-status STATUS-IN-TRANSIT) (is-eq new-status STATUS-CANCELLED)))
    ;; in-transit -> delivered, flagged, or cancelled
    (and (is-eq old-status STATUS-IN-TRANSIT)
         (or (is-eq new-status STATUS-DELIVERED)
             (is-eq new-status STATUS-FLAGGED)
             (is-eq new-status STATUS-CANCELLED)))
    ;; flagged -> in-transit (resolved) or cancelled
    (and (is-eq old-status STATUS-FLAGGED)
         (or (is-eq new-status STATUS-IN-TRANSIT) (is-eq new-status STATUS-CANCELLED)))
  )
)

;; ============================================================
;; STAKEHOLDER MANAGEMENT
;; ============================================================

;; Register a stakeholder (owner only)
(define-public (register-stakeholder (who principal) (role (string-ascii 32)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set registered-stakeholders who { role: role, active: true }))
  )
)

;; Deactivate a stakeholder (owner only)
(define-public (deactivate-stakeholder (who principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-registered who) ERR-NOT-REGISTERED)
    (ok (map-set registered-stakeholders who
          (merge (unwrap-panic (map-get? registered-stakeholders who)) { active: false })))
  )
)

;; ============================================================
;; SHIPMENT LIFECYCLE
;; ============================================================

;; Create a new shipment
(define-public (create-shipment
    (origin (string-ascii 64))
    (destination (string-ascii 64))
    (product-id (string-ascii 64))
    (initial-carbon-units uint))
  (let (
    (shipment-id (+ (var-get shipment-counter) u1))
  )
    (asserts! (is-registered tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? shipments shipment-id)) ERR-SHIPMENT-EXISTS)
    (map-set shipments shipment-id {
      owner: tx-sender,
      origin: origin,
      destination: destination,
      product-id: product-id,
      status: STATUS-CREATED,
      compliance-score: MAX-COMPLIANCE-SCORE,
      carbon-units: initial-carbon-units,
      anomaly-flag: false,
      created-at: block-height,
      updated-at: block-height
    })
    (map-set audit-log-counter shipment-id u0)
    (map-set compliance-history-counter shipment-id u0)
    (map-set carbon-offset-counter shipment-id u0)
    (var-set shipment-counter shipment-id)
    (ok shipment-id)
  )
)

;; Update shipment status with audit log entry
(define-public (update-shipment-status
    (shipment-id uint)
    (new-status uint)
    (note (string-ascii 128)))
  (let (
    (shipment (unwrap! (map-get? shipments shipment-id) ERR-SHIPMENT-NOT-FOUND))
    (old-status (get status shipment))
    (log-index (default-to u0 (map-get? audit-log-counter shipment-id)))
  )
    (asserts! (is-registered tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-shipment-owner shipment-id) ERR-NOT-AUTHORIZED)
    (asserts! (valid-status-transition old-status new-status) ERR-INVALID-STATUS)
    ;; Write audit log entry
    (map-set shipment-audit-log
      { shipment-id: shipment-id, entry-index: log-index }
      { actor: tx-sender,
        old-status: old-status,
        new-status: new-status,
        note: note,
        block-height: block-height })
    (map-set audit-log-counter shipment-id (+ log-index u1))
    ;; Update shipment record
    (ok (map-set shipments shipment-id
          (merge shipment { status: new-status, updated-at: block-height })))
  )
)

;; ============================================================
;; COMPLIANCE SCORING (Dynamic Compliance Scoring)
;; ============================================================

;; Adjust compliance score - called by owner or contract owner (e.g. oracle relay)
(define-public (adjust-compliance-score
    (shipment-id uint)
    (new-score uint)
    (reason (string-ascii 128)))
  (let (
    (shipment (unwrap! (map-get? shipments shipment-id) ERR-SHIPMENT-NOT-FOUND))
    (old-score (get compliance-score shipment))
    (hist-index (default-to u0 (map-get? compliance-history-counter shipment-id)))
  )
    (asserts! (or (is-contract-owner) (is-shipment-owner shipment-id)) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-score MAX-COMPLIANCE-SCORE) ERR-INVALID-SCORE)
    (map-set compliance-history
      { shipment-id: shipment-id, entry-index: hist-index }
      { old-score: old-score,
        new-score: new-score,
        reason: reason,
        block-height: block-height })
    (map-set compliance-history-counter shipment-id (+ hist-index u1))
    (ok (map-set shipments shipment-id
          (merge shipment { compliance-score: new-score, updated-at: block-height })))
  )
)

;; ============================================================
;; ANOMALY DETECTION FLAG (Current State Oracle)
;; ============================================================

;; Flag or clear an anomaly on a shipment (owner or contract owner)
(define-public (set-anomaly-flag
    (shipment-id uint)
    (flagged bool)
    (note (string-ascii 128)))
  (let (
    (shipment (unwrap! (map-get? shipments shipment-id) ERR-SHIPMENT-NOT-FOUND))
    (log-index (default-to u0 (map-get? audit-log-counter shipment-id)))
  )
    (asserts! (or (is-contract-owner) (is-shipment-owner shipment-id)) ERR-NOT-AUTHORIZED)
    ;; Record in audit log
    (map-set shipment-audit-log
      { shipment-id: shipment-id, entry-index: log-index }
      { actor: tx-sender,
        old-status: (get status shipment),
        new-status: (get status shipment),
        note: note,
        block-height: block-height })
    (map-set audit-log-counter shipment-id (+ log-index u1))
    (ok (map-set shipments shipment-id
          (merge shipment { anomaly-flag: flagged, updated-at: block-height })))
  )
)

;; ============================================================
;; CARBON TRACKING (Carbon Current)
;; ============================================================

;; Update carbon units and record offset recommendation
(define-public (update-carbon-tracking
    (shipment-id uint)
    (carbon-units uint)
    (recommendation (string-ascii 128)))
  (let (
    (shipment (unwrap! (map-get? shipments shipment-id) ERR-SHIPMENT-NOT-FOUND))
    (offset-index (default-to u0 (map-get? carbon-offset-counter shipment-id)))
  )
    (asserts! (or (is-contract-owner) (is-shipment-owner shipment-id)) ERR-NOT-AUTHORIZED)
    (map-set carbon-offset-log
      { shipment-id: shipment-id, entry-index: offset-index }
      { carbon-units: carbon-units,
        recommendation: recommendation,
        block-height: block-height })
    (map-set carbon-offset-counter shipment-id (+ offset-index u1))
    (ok (map-set shipments shipment-id
          (merge shipment { carbon-units: carbon-units, updated-at: block-height })))
  )
)

;; ============================================================
;; PERMISSIONED TRANSPARENCY LAYER
;; ============================================================

;; Grant a principal view access to a specific shipment
(define-public (grant-view-access (shipment-id uint) (viewer principal))
  (begin
    (asserts! (is-shipment-owner shipment-id) ERR-NOT-AUTHORIZED)
    (ok (map-set shipment-viewers { shipment-id: shipment-id, viewer: viewer } true))
  )
)

;; Revoke view access
(define-public (revoke-view-access (shipment-id uint) (viewer principal))
  (begin
    (asserts! (is-shipment-owner shipment-id) ERR-NOT-AUTHORIZED)
    (ok (map-delete shipment-viewers { shipment-id: shipment-id, viewer: viewer }))
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get full shipment details (caller must have view access)
(define-read-only (get-shipment (shipment-id uint))
  (if (can-view-shipment shipment-id tx-sender)
    (map-get? shipments shipment-id)
    none
  )
)

;; Get audit log entry
(define-read-only (get-audit-entry (shipment-id uint) (entry-index uint))
  (if (can-view-shipment shipment-id tx-sender)
    (map-get? shipment-audit-log { shipment-id: shipment-id, entry-index: entry-index })
    none
  )
)

;; Get compliance history entry
(define-read-only (get-compliance-entry (shipment-id uint) (entry-index uint))
  (if (can-view-shipment shipment-id tx-sender)
    (map-get? compliance-history { shipment-id: shipment-id, entry-index: entry-index })
    none
  )
)

;; Get carbon offset log entry
(define-read-only (get-carbon-entry (shipment-id uint) (entry-index uint))
  (if (can-view-shipment shipment-id tx-sender)
    (map-get? carbon-offset-log { shipment-id: shipment-id, entry-index: entry-index })
    none
  )
)

;; Get total shipments created
(define-read-only (get-shipment-count)
  (var-get shipment-counter)
)

;; Get stakeholder info
(define-read-only (get-stakeholder (who principal))
  (map-get? registered-stakeholders who)
)

;; Check if caller can view a shipment
(define-read-only (check-view-access (shipment-id uint))
  (can-view-shipment shipment-id tx-sender)
)
