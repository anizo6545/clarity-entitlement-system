;; Entitlement-System


(define-constant ERR_NOT_LOCATED (err u301))
(define-constant ERR_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_STRING (err u303))
(define-constant ERR_NUMERIC_BOUNDARY (err u304))
(define-constant ERR_ACCESS_DENIED (err u305))
(define-constant ERR_POSITION_INVALID (err u306))
(define-constant ERR_OPERATION_FAILED (err u307))
(define-constant ERR_NO_RIGHTS (err u308))
(define-constant ERR_CHECK_FAILED (err u309))
(define-constant ERR_INVALID_ADDRESS (err u310))
(define-constant ERR_WATCH_EXISTS (err u311))
(define-constant ERR_WATCH_MISSING (err u312))

(define-constant CONTRACT_DEPLOYER tx-sender)

(define-data-var entry-counter uint u0)

;; Storage for entry metadata and ownership details
(define-map vault-entries
  { entry-identifier: uint }
  {
    entry-title: (string-ascii 64),
    owner-address: principal,
    value-amount: uint,
    created-at-block: uint,
    location-data: (string-ascii 32),
    entry-notes: (string-ascii 128),
    label-collection: (list 10 (string-ascii 32))
  }
)

;; Tracks which addresses have access to specific entries
(define-map access-permissions
  { entry-identifier: uint, granted-to: principal }
  { 
    has-access: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; Monitors subscribed to entry updates
(define-map observer-subscriptions
  { observer-address: principal, watched-entry: uint }
  {
    subscribed-at-block: uint,
    last-checked-block: uint
  }
)

(define-private (is-label-valid (label-text (string-ascii 32)))
  (and 
    (> (len label-text) u0)
    (< (len label-text) u33)
  )
)

(define-private (are-labels-valid (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)
    (<= (len label-list) u10)
    (is-eq (len (filter is-label-valid label-list)) (len label-list))
  )
)

(define-private (does-entry-exist (entry-id uint))
  (is-some (map-get? vault-entries { entry-identifier: entry-id }))
)

(define-private (is-entry-owner (entry-id uint) (address principal))
  (match (map-get? vault-entries { entry-identifier: entry-id })
    entry-data (is-eq (get owner-address entry-data) address)
    false
  )
)

(define-private (is-address-valid (address principal))
  (not (is-eq address 'ST000000000000000000002AMW42H))
)

(define-private (has-entry-access (entry-id uint) (address principal))
  (match (map-get? access-permissions { entry-identifier: entry-id, granted-to: address })
    permission-data (get has-access permission-data)
    false
  )
)

(define-private (is-observing-entry (entry-id uint) (address principal))
  (is-some (map-get? observer-subscriptions { observer-address: address, watched-entry: entry-id }))
)

(define-read-only (check-access-status (entry-id uint) (address principal))
  (ok (has-entry-access entry-id address))
)

(define-public (create-new-entry (title (string-ascii 64)) (amount uint) (location (string-ascii 32)) 
                                  (notes (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_STRING)
    (asserts! (< (len title) u65) ERR_INVALID_STRING)
    (asserts! (> amount u0) ERR_NUMERIC_BOUNDARY)
    (asserts! (< amount u1000000000) ERR_NUMERIC_BOUNDARY)
    (asserts! (> (len location) u0) ERR_POSITION_INVALID)
    (asserts! (< (len location) u33) ERR_POSITION_INVALID)
    (asserts! (> (len notes) u0) ERR_INVALID_STRING)
    (asserts! (< (len notes) u129) ERR_INVALID_STRING)
    (asserts! (are-labels-valid labels) ERR_INVALID_STRING)

    (map-insert vault-entries
      { entry-identifier: new-id }
      {
        entry-title: title,
        owner-address: tx-sender,
        value-amount: amount,
        created-at-block: block-height,
        location-data: location,
        entry-notes: notes,
        label-collection: labels
      }
    )
    (map-insert access-permissions
      { entry-identifier: new-id, granted-to: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set entry-counter new-id)
    (ok new-id)
  )
)

(define-public (modify-entry-data (entry-id uint) (new-title (string-ascii 64)) (new-amount uint) 
                                 (new-location (string-ascii 32)) (new-notes (string-ascii 128)) 
                                 (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-eq (get owner-address entry-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len new-title) u0) ERR_INVALID_STRING)
    (asserts! (< (len new-title) u65) ERR_INVALID_STRING)
    (asserts! (> new-amount u0) ERR_NUMERIC_BOUNDARY)
    (asserts! (< new-amount u1000000000) ERR_NUMERIC_BOUNDARY)
    (asserts! (> (len new-location) u0) ERR_POSITION_INVALID)
    (asserts! (< (len new-location) u33) ERR_POSITION_INVALID)
    (asserts! (> (len new-notes) u0) ERR_INVALID_STRING)
    (asserts! (< (len new-notes) u129) ERR_INVALID_STRING)
    (asserts! (are-labels-valid new-labels) ERR_INVALID_STRING)

    (map-set vault-entries
      { entry-identifier: entry-id }
      (merge entry-data { 
        entry-title: new-title, 
        value-amount: new-amount, 
        location-data: new-location, 
        entry-notes: new-notes, 
        label-collection: new-labels 
      })
    )
    (ok true)
  )
)

(define-public (change-entry-owner (entry-id uint) (new-owner principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-entry-owner entry-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_CHECK_FAILED)
    (asserts! (is-address-valid new-owner) ERR_INVALID_ADDRESS)

    (map-set vault-entries
      { entry-identifier: entry-id }
      (merge entry-data { owner-address: new-owner })
    )
    (map-set access-permissions
      { entry-identifier: entry-id, granted-to: new-owner }
      {
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (add-access-permission (entry-id uint) (new-accessor principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-entry-owner entry-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq new-accessor tx-sender)) ERR_CHECK_FAILED)

    (map-set access-permissions
      { entry-identifier: entry-id, granted-to: new-accessor }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-access-permission (entry-id uint) (accessor principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
      (permission-data (unwrap! (map-get? access-permissions { entry-identifier: entry-id, granted-to: accessor }) ERR_ACCESS_DENIED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-entry-owner entry-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_CHECK_FAILED)

    (map-delete access-permissions { entry-identifier: entry-id, granted-to: accessor })
    (if (is-observing-entry entry-id accessor)
      (map-delete observer-subscriptions { observer-address: accessor, watched-entry: entry-id })
      true
    )
    (ok true)
  )
)

(define-public (subscribe-to-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (has-entry-access entry-id tx-sender) ERR_NO_RIGHTS)
    (asserts! (not (is-observing-entry entry-id tx-sender)) ERR_WATCH_EXISTS)

    (map-insert observer-subscriptions
      { observer-address: tx-sender, watched-entry: entry-id }
      {
        subscribed-at-block: block-height,
        last-checked-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (verify-entry-integrity (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
      (owner-permission (map-get? access-permissions { entry-identifier: entry-id, granted-to: (get owner-address entry-data) }))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-entry-owner entry-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (is-some owner-permission) ERR_NO_RIGHTS)
    (asserts! (and (> (len (get entry-title entry-data)) u0) (< (len (get entry-title entry-data)) u65)) ERR_INVALID_STRING)
    (asserts! (and (> (get value-amount entry-data) u0) (< (get value-amount entry-data) u1000000000)) ERR_NUMERIC_BOUNDARY)
    (asserts! (and (> (len (get location-data entry-data)) u0) (< (len (get location-data entry-data)) u33)) ERR_POSITION_INVALID)
    (asserts! (and (> (len (get entry-notes entry-data)) u0) (< (len (get entry-notes entry-data)) u129)) ERR_INVALID_STRING)
    (asserts! (are-labels-valid (get label-collection entry-data)) ERR_INVALID_STRING)
    (ok true)
  )
)

(define-public (run-verification-challenge (entry-id uint) (challenge-input uint) (challenge-label (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
      (permission-data (unwrap! (map-get? access-permissions { entry-identifier: entry-id, granted-to: tx-sender }) ERR_NO_RIGHTS))
      (result-value (+ entry-id block-height (get value-amount entry-data)))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (has-entry-access entry-id tx-sender) ERR_NO_RIGHTS)
    (asserts! (> (len challenge-label) u0) ERR_INVALID_STRING)
    (asserts! (< (len challenge-label) u33) ERR_INVALID_STRING)
    (asserts! (> challenge-input u0) ERR_CHECK_FAILED)
    (asserts! (is-eq (mod result-value u1000) (mod challenge-input u1000)) ERR_CHECK_FAILED)

    (map-set access-permissions
      { entry-identifier: entry-id, granted-to: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )
    (ok result-value)
  )
)

(define-public (record-activity-log (entry-id uint) (activity-type (string-ascii 32)) (activity-data (string-ascii 96)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (has-entry-access entry-id tx-sender) ERR_NO_RIGHTS)
    (asserts! (> (len activity-type) u0) ERR_INVALID_STRING)
    (asserts! (< (len activity-type) u33) ERR_INVALID_STRING)
    (asserts! (> (len activity-data) u0) ERR_INVALID_STRING)
    (asserts! (< (len activity-data) u97) ERR_INVALID_STRING)

    (map-set access-permissions
      { entry-identifier: entry-id, granted-to: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok block-height)
  )
)

(define-public (perform-admin-takeover (entry-id uint) (takeover-target principal) (takeover-reason (string-ascii 64)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-identifier: entry-id }) ERR_NOT_LOCATED))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_ACCESS_DENIED)
    (asserts! (does-entry-exist entry-id) ERR_NOT_LOCATED)
    (asserts! (is-address-valid takeover-target) ERR_INVALID_ADDRESS)
    (asserts! (> (len takeover-reason) u0) ERR_INVALID_STRING)
    (asserts! (< (len takeover-reason) u65) ERR_INVALID_STRING)
    (asserts! (not (is-eq takeover-target (get owner-address entry-data))) ERR_CHECK_FAILED)

    (map-set vault-entries
      { entry-identifier: entry-id }
      (merge entry-data { owner-address: takeover-target })
    )
    (map-set access-permissions
      { entry-identifier: entry-id, granted-to: takeover-target }
      {
        has-access: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)


