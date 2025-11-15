;; sovereign-index-framework

;; Counter for item identifiers
(define-data-var item-counter uint u0)

;; Contract deployer constant
(define-constant CONTRACT_DEPLOYER tx-sender)

;; Error definitions
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_TEXT_INVALID (err u403))
(define-constant ERR_NUMBER_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_PARAM_INVALID (err u406))
(define-constant ERR_FEATURE_LOCKED (err u407))
(define-constant ERR_FORBIDDEN (err u408))
(define-constant ERR_AUTH_FAILURE (err u409))
(define-constant ERR_ADDRESS_INVALID (err u410))
(define-constant ERR_ALREADY_EXISTS (err u411))
(define-constant ERR_EMPTY_SET (err u412))

;; Core storage map for items
(define-map vault-items
  { item-key: uint }
  {
    item-label: (string-ascii 64),
    owner-address: principal,
    value-amount: uint,
    created-height: uint,
    location-tag: (string-ascii 32),
    description-text: (string-ascii 128),
    category-list: (list 10 (string-ascii 32))
  }
)

;; Permission tracking map
(define-map permission-grants
  { item-key: uint, granted-address: principal }
  { 
    is-permitted: bool,
    granter-address: principal,
    grant-height: uint
  }
)

;; Saved items tracking map
(define-map saved-items
  { user-address: principal, item-key: uint }
  {
    saved-height: uint,
    updated-height: uint
  }
)

;; Public function to reset permissions
(define-public (clear-all-permissions (item-key uint))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-key tx-sender) ERR_UNAUTHORIZED)

    (map-set permission-grants
      { item-key: item-key, granted-address: tx-sender }
      { 
        is-permitted: true,
        granter-address: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)


;; Helper function to check if item exists
(define-private (does-item-exist (item-key uint))
  (is-some (map-get? vault-items { item-key: item-key }))
)

;; Helper function to verify ownership
(define-private (is-item-owner (item-key uint) (caller principal))
  (match (map-get? vault-items { item-key: item-key })
    item-data (is-eq (get owner-address item-data) caller)
    false
  )
)

;; Helper function to get value amount
(define-private (get-item-value (item-key uint))
  (default-to u0 
    (get value-amount 
      (map-get? vault-items { item-key: item-key })
    )
  )
)

;; Helper function to check permissions
(define-private (has-permission (item-key uint) (caller principal))
  (match (map-get? permission-grants { item-key: item-key, granted-address: caller })
    grant-data (get is-permitted grant-data)
    false
  )
)

;; Helper function to check if item is saved
(define-private (is-item-saved (item-key uint) (caller principal))
  (is-some (map-get? saved-items { user-address: caller, item-key: item-key }))
)

;; Helper function to validate single category
(define-private (is-valid-category (category (string-ascii 32)))
  (and 
    (> (len category) u0)
    (< (len category) u33)
  )
)

;; Helper function to validate category list
(define-private (are-categories-valid (categories (list 10 (string-ascii 32))))
  (and
    (> (len categories) u0)
    (<= (len categories) u10)
    (is-eq (len (filter is-valid-category categories)) (len categories))
  )
)

;; Helper function to validate principal address
(define-private (is-valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Public function to create new vault item
(define-public (register-new-item (label (string-ascii 64)) (value uint) (location (string-ascii 32)) 
                                  (description (string-ascii 128)) (categories (list 10 (string-ascii 32))))
  (let
    (
      (new-item-key (+ (var-get item-counter) u1))
    )
    (asserts! (> (len label) u0) ERR_TEXT_INVALID)
    (asserts! (< (len label) u65) ERR_TEXT_INVALID)
    (asserts! (> value u0) ERR_NUMBER_INVALID)
    (asserts! (< value u1000000000) ERR_NUMBER_INVALID)
    (asserts! (> (len location) u0) ERR_PARAM_INVALID)
    (asserts! (< (len location) u33) ERR_PARAM_INVALID)
    (asserts! (> (len description) u0) ERR_TEXT_INVALID)
    (asserts! (< (len description) u129) ERR_TEXT_INVALID)
    (asserts! (are-categories-valid categories) ERR_TEXT_INVALID)

    (map-insert vault-items
      { item-key: new-item-key }
      {
        item-label: label,
        owner-address: tx-sender,
        value-amount: value,
        created-height: block-height,
        location-tag: location,
        description-text: description,
        category-list: categories
      }
    )

    (map-insert permission-grants
      { item-key: new-item-key, granted-address: tx-sender }
      { 
        is-permitted: true,
        granter-address: tx-sender,
        grant-height: block-height
      }
    )
    (var-set item-counter new-item-key)
    (ok new-item-key)
  )
)

;; Public function to update existing item
(define-public (update-item-details (item-key uint) (new-label (string-ascii 64)) (new-value uint) 
                                  (new-location (string-ascii 32)) (new-description (string-ascii 128)) 
                                  (new-categories (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-address item-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-label) u0) ERR_TEXT_INVALID)
    (asserts! (< (len new-label) u65) ERR_TEXT_INVALID)
    (asserts! (> new-value u0) ERR_NUMBER_INVALID)
    (asserts! (< new-value u1000000000) ERR_NUMBER_INVALID)
    (asserts! (> (len new-location) u0) ERR_PARAM_INVALID)
    (asserts! (< (len new-location) u33) ERR_PARAM_INVALID)
    (asserts! (> (len new-description) u0) ERR_TEXT_INVALID)
    (asserts! (< (len new-description) u129) ERR_TEXT_INVALID)
    (asserts! (are-categories-valid new-categories) ERR_TEXT_INVALID)

    (map-set vault-items
      { item-key: item-key }
      (merge item-data { 
        item-label: new-label, 
        value-amount: new-value, 
        location-tag: new-location, 
        description-text: new-description, 
        category-list: new-categories 
      })
    )
    (ok true)
  )
)

;; Public function to delete item
(define-public (delete-vault-item (item-key uint))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-address item-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete vault-items { item-key: item-key })
    (ok true)
  )
)

;; Public function to grant permission
(define-public (grant-access (item-key uint) (recipient principal))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-key tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_AUTH_FAILURE)

    (map-set permission-grants
      { item-key: item-key, granted-address: recipient }
      { 
        is-permitted: true,
        granter-address: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke permission
(define-public (revoke-access (item-key uint) (recipient principal))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
      (grant-data (unwrap! (map-get? permission-grants { item-key: item-key, granted-address: recipient }) ERR_UNAUTHORIZED))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-key tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_AUTH_FAILURE)

    (map-delete permission-grants { item-key: item-key, granted-address: recipient })
    (if (is-item-saved item-key recipient)
      (map-delete saved-items { user-address: recipient, item-key: item-key })
      true
    )
    (ok true)
  )
)

;; Read-only function to check permission
(define-read-only (check-access-rights (item-key uint) (caller principal))
  (ok (has-permission item-key caller))
)

;; Public function to transfer ownership
(define-public (change-owner (item-key uint) (new-owner principal))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-key tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_AUTH_FAILURE)
    (asserts! (is-valid-principal new-owner) ERR_ADDRESS_INVALID)

    (map-set vault-items
      { item-key: item-key }
      (merge item-data { owner-address: new-owner })
    )

    (map-set permission-grants
      { item-key: item-key, granted-address: new-owner }
      {
        is-permitted: true,
        granter-address: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to save item
(define-public (save-item (item-key uint))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (has-permission item-key tx-sender) ERR_FORBIDDEN)
    (asserts! (not (is-item-saved item-key tx-sender)) ERR_ALREADY_EXISTS)

    (map-insert saved-items
      { user-address: tx-sender, item-key: item-key }
      {
        saved-height: block-height,
        updated-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to unsave item
(define-public (unsave-item (item-key uint))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-saved item-key tx-sender) ERR_EMPTY_SET)

    (map-delete saved-items { user-address: tx-sender, item-key: item-key })
    (ok true)
  )
)

;; Read-only function to check saved status
(define-read-only (check-saved-status (item-key uint))
  (ok (is-item-saved item-key tx-sender))
)

;; Public function to execute verified operation
(define-public (run-verified-action (item-key uint) (verification-code uint) (action-type (string-ascii 32)))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
      (grant-data (unwrap! (map-get? permission-grants { item-key: item-key, granted-address: tx-sender }) ERR_FORBIDDEN))
      (hash-result (+ item-key block-height (get value-amount item-data)))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (has-permission item-key tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len action-type) u0) ERR_TEXT_INVALID)
    (asserts! (< (len action-type) u33) ERR_TEXT_INVALID)
    (asserts! (> verification-code u0) ERR_AUTH_FAILURE)

    (asserts! (is-eq (mod hash-result u1000) (mod verification-code u1000)) ERR_AUTH_FAILURE)

    (map-set permission-grants
      { item-key: item-key, granted-address: tx-sender }
      (merge grant-data { grant-height: block-height })
    )

    (ok hash-result)
  )
)

;; Public function to log activity
(define-public (log-activity (item-key uint) (activity-type (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (has-permission item-key tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len activity-type) u0) ERR_TEXT_INVALID)
    (asserts! (< (len activity-type) u33) ERR_TEXT_INVALID)
    (asserts! (> (len activity-details) u0) ERR_TEXT_INVALID)
    (asserts! (< (len activity-details) u97) ERR_TEXT_INVALID)

    (map-set permission-grants
      { item-key: item-key, granted-address: tx-sender }
      { 
        is-permitted: true,
        granter-address: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Public function to validate item integrity
(define-public (check-item-integrity (item-key uint))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
      (owner-grant (map-get? permission-grants { item-key: item-key, granted-address: (get owner-address item-data) }))
    )
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-key tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-grant) ERR_FORBIDDEN)
    (asserts! (and (> (len (get item-label item-data)) u0) (< (len (get item-label item-data)) u65)) ERR_TEXT_INVALID)
    (asserts! (and (> (get value-amount item-data) u0) (< (get value-amount item-data) u1000000000)) ERR_NUMBER_INVALID)
    (asserts! (and (> (len (get location-tag item-data)) u0) (< (len (get location-tag item-data)) u33)) ERR_PARAM_INVALID)
    (asserts! (and (> (len (get description-text item-data)) u0) (< (len (get description-text item-data)) u129)) ERR_TEXT_INVALID)
    (asserts! (are-categories-valid (get category-list item-data)) ERR_TEXT_INVALID)

    (ok true)
  )
)

;; Admin function to override ownership
(define-public (admin-force-transfer (item-key uint) (new-owner principal) (reason (string-ascii 64)))
  (let
    (
      (item-data (unwrap! (map-get? vault-items { item-key: item-key }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED)
    (asserts! (does-item-exist item-key) ERR_ITEM_MISSING)
    (asserts! (is-valid-principal new-owner) ERR_ADDRESS_INVALID)
    (asserts! (> (len reason) u0) ERR_TEXT_INVALID)
    (asserts! (< (len reason) u65) ERR_TEXT_INVALID)
    (asserts! (not (is-eq new-owner (get owner-address item-data))) ERR_AUTH_FAILURE)

    (map-set vault-items
      { item-key: item-key }
      (merge item-data { owner-address: new-owner })
    )

    (map-set permission-grants
      { item-key: item-key, granted-address: new-owner }
      {
        is-permitted: true,
        granter-address: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)


