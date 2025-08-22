;; oscillation-tracking-contract

;; Protocol administrator designation
(define-constant VAULT-ADMINISTRATOR tx-sender)

;; System operation status codes for comprehensive error handling
(define-constant STATUS-ASSET-MISSING (err u401))
(define-constant STATUS-ASSET-CONFLICT (err u402))
(define-constant STATUS-INVALID-IDENTIFIER (err u403))
(define-constant STATUS-INVALID-DURATION (err u404))
(define-constant STATUS-ACCESS-DENIED (err u405))
(define-constant STATUS-AUTHORIZATION-FAILED (err u406))
(define-constant STATUS-RESTRICTED-OPERATION (err u407))
(define-constant STATUS-FORBIDDEN-ACTION (err u408))

;; System-wide counters for tracking protocol state
(define-data-var vault-asset-sequence uint u0)
(define-data-var anthology-sequence-tracker uint u0)

;; Primary sound asset storage with comprehensive metadata
(define-map sonic-vault-assets
    {asset-sequence: uint}
    {
        asset-title: (string-ascii 64),
        originator: (string-ascii 32),
        current-steward: principal,
        duration-value: uint,
        genesis-block: uint,
        classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for sound asset permissions
(define-map stewardship-permissions
    {asset-sequence: uint, accessor: principal}
    {permission-granted: bool}
)

;; User-specific sound asset collections with metadata
(define-map curator-collections
    {collection-owner: principal, collection-sequence: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        genesis-timestamp: uint,
        last-modified: uint,
        contained-assets: uint,
        open-access: bool
    }
)

;; Mapping of assets within user collections
(define-map collection-asset-registry
    {collection-owner: principal, collection-sequence: uint, asset-sequence: uint}
    {
        inclusion-timestamp: uint,
        ordering-index: uint
    }
)

;; Historical record of permission grants and revocations
(define-map permission-audit-trail
    {asset-sequence: uint, permission-grantor: principal, permission-recipient: principal}
    {
        grant-block: uint,
        revocation-block: uint,
        status-active: bool
    }
)

;; Community feedback and rating system for assets
(define-map community-asset-ratings
    {asset-sequence: uint, evaluator: principal}
    {
        rating-value: uint,
        written-feedback: (optional (string-ascii 256)),
        last-update: uint,
        original-timestamp: uint
    }
)

;; Aggregated feedback statistics per asset
(define-map asset-rating-summaries
    {asset-sequence: uint}
    {
        total-ratings: uint,
        most-recent-rating: uint
    }
)

;; Thematic compilation storage for curated sound collections
(define-map thematic-anthologies
    {anthology-id: uint}
    {
        anthology-title: (string-ascii 64),
        anthology-description: (string-ascii 256),
        anthology-curator: principal,
        thematic-focus: (string-ascii 32),
        creation-block: uint,
        modification-block: uint,
        asset-total: uint,
        collaborative-mode: bool
    }
)

;; Anthology contributor management
(define-map anthology-collaborators
    {anthology-id: uint, collaborator: principal}
    {
        active-contributor: bool,
        joined-timestamp: uint,
        curator-privileges: bool
    }
)

;; Asset inclusion within thematic anthologies
(define-map anthology-asset-inclusions
    {anthology-id: uint, asset-sequence: uint}
    {
        contributor: principal,
        inclusion-timestamp: uint
    }
)

;; User collection tracking mechanism
(define-map user-collection-state
    {user-principal: principal}
    {most-recent-collection: uint}
)

;; Internal utility function for asset existence verification
(define-private (verify-asset-presence (asset-sequence uint))
    (is-some (map-get? sonic-vault-assets {asset-sequence: asset-sequence}))
)

;; Internal utility function for stewardship verification
(define-private (confirm-asset-stewardship (asset-sequence uint) (potential-steward principal))
    (match (map-get? sonic-vault-assets {asset-sequence: asset-sequence})
        asset-record (is-eq (get current-steward asset-record) potential-steward)
        false
    )
)

;; Internal utility for retrieving asset duration
(define-private (extract-asset-duration (asset-sequence uint))
    (default-to u0 
        (get duration-value 
            (map-get? sonic-vault-assets {asset-sequence: asset-sequence})
        )
    )
)

;; Internal validation for metadata tag format
(define-private (validate-metadata-tag (tag-value (string-ascii 24)))
    (and 
        (> (len tag-value) u0)
        (< (len tag-value) u25)
    )
)

;; Internal validation for metadata tag collections
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Internal utility for retrieving user's latest collection identifier
(define-private (fetch-latest-collection-id (user-principal principal))
    (get most-recent-collection (default-to {most-recent-collection: u0} 
        (map-get? user-collection-state {user-principal: user-principal})))
)

;; Internal utility for asset sequence wrapping in map operations
(define-private (encapsulate-asset-sequence (asset-sequence uint))
    {asset-sequence: asset-sequence}
)

;; Internal function for adding assets to anthologies during batch operations
(define-private (incorporate-into-anthology (asset-data {asset-sequence: uint}))
    (let
        ((target-asset (get asset-sequence asset-data)))
        (and 
            (verify-asset-presence target-asset)
            (map-insert anthology-asset-inclusions
                {anthology-id: (var-get anthology-sequence-tracker), asset-sequence: target-asset}
                {
                    contributor: tx-sender,
                    inclusion-timestamp: block-height
                }
            )
        )
    )
)

;; Public function for registering new sound assets in the vault
(define-public (register-sonic-asset 
        (asset-title (string-ascii 64))
        (originator (string-ascii 32))
        (duration-value uint)
        (classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((new-asset-sequence (+ (var-get vault-asset-sequence) u1)))

        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) STATUS-INVALID-IDENTIFIER)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) STATUS-INVALID-IDENTIFIER)
        (asserts! (and (> duration-value u0) (< duration-value u10000)) STATUS-INVALID-DURATION)
        (asserts! (and (> (len classification) u0) (< (len classification) u33)) STATUS-INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection metadata-tags) STATUS-INVALID-IDENTIFIER)

        (map-insert sonic-vault-assets
            {asset-sequence: new-asset-sequence}
            {
                asset-title: asset-title,
                originator: originator,
                current-steward: tx-sender,
                duration-value: duration-value,
                genesis-block: block-height,
                classification: classification,
                metadata-tags: metadata-tags
            }
        )

        (map-insert stewardship-permissions
            {asset-sequence: new-asset-sequence, accessor: tx-sender}
            {permission-granted: true}
        )

        (var-set vault-asset-sequence new-asset-sequence)
        (ok new-asset-sequence)
    )
)

;; Public function for transferring asset stewardship to another principal
(define-public (transfer-asset-stewardship (asset-sequence uint) (new-steward principal))
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING)))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (is-eq (get current-steward asset-record) tx-sender) STATUS-ACCESS-DENIED)

        (map-set sonic-vault-assets
            {asset-sequence: asset-sequence}
            (merge asset-record {current-steward: new-steward})
        )
        (ok true)
    )
)

;; Public function for removing assets from the vault system
(define-public (remove-sonic-asset (asset-sequence uint))
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING)))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (is-eq (get current-steward asset-record) tx-sender) STATUS-ACCESS-DENIED)

        (map-delete sonic-vault-assets {asset-sequence: asset-sequence})
        (map-delete stewardship-permissions {asset-sequence: asset-sequence, accessor: tx-sender})
        (ok true)
    )
)

;; Public function for updating asset metadata by current steward
(define-public (modify-asset-metadata 
        (asset-sequence uint) 
        (revised-title (string-ascii 64)) 
        (revised-duration uint) 
        (revised-classification (string-ascii 32)) 
        (revised-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING)))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (is-eq (get current-steward asset-record) tx-sender) STATUS-ACCESS-DENIED)
        (asserts! (and (> (len revised-title) u0) (< (len revised-title) u65)) STATUS-INVALID-IDENTIFIER)
        (asserts! (and (> revised-duration u0) (< revised-duration u10000)) STATUS-INVALID-DURATION)
        (asserts! (and (> (len revised-classification) u0) (< (len revised-classification) u33)) STATUS-INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection revised-tags) STATUS-INVALID-IDENTIFIER)

        (map-set sonic-vault-assets
            {asset-sequence: asset-sequence}
            (merge asset-record {
                asset-title: revised-title,
                duration-value: revised-duration,
                classification: revised-classification,
                metadata-tags: revised-tags
            })
        )
        (ok true)
    )
)

;; Public function for granting access permissions to other users
(define-public (grant-asset-access 
        (asset-sequence uint)
        (access-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING)))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (is-eq (get current-steward asset-record) tx-sender) STATUS-ACCESS-DENIED)
        (asserts! (not (is-eq tx-sender access-recipient)) STATUS-INVALID-IDENTIFIER)

        (asserts! (is-none (map-get? stewardship-permissions {asset-sequence: asset-sequence, accessor: access-recipient})) 
                 STATUS-ASSET-CONFLICT)

        (map-insert stewardship-permissions
            {asset-sequence: asset-sequence, accessor: access-recipient}
            {permission-granted: true}
        )

        (map-insert permission-audit-trail
            {asset-sequence: asset-sequence, permission-grantor: tx-sender, permission-recipient: access-recipient}
            {
                grant-block: block-height,
                revocation-block: u0,
                status-active: true
            }
        )

        (ok true)
    )
)

;; Public function for revoking previously granted access permissions
(define-public (revoke-asset-access 
        (asset-sequence uint)
        (access-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING))
         (permission-record (unwrap! (map-get? permission-audit-trail {asset-sequence: asset-sequence, permission-grantor: tx-sender, permission-recipient: access-recipient}) STATUS-ASSET-MISSING)))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (is-eq (get current-steward asset-record) tx-sender) STATUS-ACCESS-DENIED)
        (asserts! (get status-active permission-record) STATUS-AUTHORIZATION-FAILED)

        (ok true)
    )
)

;; Public function for adding assets to user collections
(define-public (incorporate-asset-into-collection 
        (collection-sequence uint)
        (asset-sequence uint)
    )
    (let
        ((collection-record (unwrap! (map-get? curator-collections {collection-owner: tx-sender, collection-sequence: collection-sequence}) STATUS-ASSET-MISSING))
         (asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING))
         (access-status (default-to {permission-granted: false} (map-get? stewardship-permissions {asset-sequence: asset-sequence, accessor: tx-sender}))))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-steward asset-record) tx-sender)
                    (get permission-granted access-status)
                  ) 
                STATUS-AUTHORIZATION-FAILED)

        (asserts! (is-none (map-get? collection-asset-registry {collection-owner: tx-sender, collection-sequence: collection-sequence, asset-sequence: asset-sequence})) 
                 STATUS-ASSET-CONFLICT)

        (ok true)
    )
)

;; Public function for submitting community feedback on assets
(define-public (submit-asset-evaluation 
        (asset-sequence uint)
        (rating-value uint)
        (written-feedback (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-assets {asset-sequence: asset-sequence}) STATUS-ASSET-MISSING))
         (access-status (default-to {permission-granted: false} (map-get? stewardship-permissions {asset-sequence: asset-sequence, accessor: tx-sender})))
         (previous-rating (map-get? community-asset-ratings {asset-sequence: asset-sequence, evaluator: tx-sender})))

        (asserts! (verify-asset-presence asset-sequence) STATUS-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-steward asset-record) tx-sender)
                    (get permission-granted access-status)
                  ) 
                STATUS-AUTHORIZATION-FAILED)
        (asserts! (and (>= rating-value u1) (<= rating-value u5)) STATUS-INVALID-IDENTIFIER)

        (if (is-some written-feedback)
            (asserts! (and 
                        (> (len (default-to "" written-feedback)) u0) 
                        (< (len (default-to "" written-feedback)) u257)
                      ) 
                    STATUS-INVALID-IDENTIFIER)
            true
        )

        (if (is-some previous-rating)
            (map-set community-asset-ratings
                {asset-sequence: asset-sequence, evaluator: tx-sender}
                {
                    rating-value: rating-value,
                    written-feedback: written-feedback,
                    last-update: block-height,
                    original-timestamp: (get original-timestamp (unwrap! previous-rating STATUS-ASSET-MISSING))
                }
            )
            (map-insert community-asset-ratings
                {asset-sequence: asset-sequence, evaluator: tx-sender}
                {
                    rating-value: rating-value,
                    written-feedback: written-feedback,
                    last-update: block-height,
                    original-timestamp: block-height
                }
            )
        )

        (match (map-get? asset-rating-summaries {asset-sequence: asset-sequence})
            existing-summary (map-set asset-rating-summaries
                {asset-sequence: asset-sequence}
                (merge existing-summary {
                    total-ratings: (if (is-some previous-rating) 
                                      (get total-ratings existing-summary) 
                                      (+ (get total-ratings existing-summary) u1)),
                    most-recent-rating: block-height
                })
            )
            (map-insert asset-rating-summaries
                {asset-sequence: asset-sequence}
                {
                    total-ratings: u1,
                    most-recent-rating: block-height
                }
            )
        )

        (ok true)
    )
)

;; Public function for creating thematic sound anthologies
(define-public (establish-thematic-anthology
        (anthology-title (string-ascii 64))
        (anthology-description (string-ascii 256))
        (thematic-focus (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaborative-mode bool)
    )
    (let
        ((new-anthology-id (+ (var-get anthology-sequence-tracker) u1))
         (validated-assets (filter verify-asset-presence founding-assets)))

        (asserts! (and (> (len anthology-title) u0) (< (len anthology-title) u65)) STATUS-INVALID-IDENTIFIER)
        (asserts! (and (> (len anthology-description) u0) (< (len anthology-description) u257)) STATUS-INVALID-IDENTIFIER)
        (asserts! (and (> (len thematic-focus) u0) (< (len thematic-focus) u33)) STATUS-INVALID-IDENTIFIER)

        (map-insert anthology-collaborators
            {anthology-id: new-anthology-id, collaborator: tx-sender}
            {
                active-contributor: true,
                joined-timestamp: block-height,
                curator-privileges: true
            }
        )

        (map incorporate-into-anthology (map encapsulate-asset-sequence validated-assets))

        (var-set anthology-sequence-tracker new-anthology-id)

        (ok new-anthology-id)
    )
)

