;; Pinnacle-Asset-Registry
;; Enables secure asset transfers, collaborative collections, and decentralized curation
;; Built on Clarity blockchain infrastructure for immutable record keeping

;; ------------------------------------------------------------
;; Core System Constants and Global State Management
;; ------------------------------------------------------------
(define-constant PROTOCOL_MASTER tx-sender)
(define-constant ERROR_UNAUTHORIZED_ACCESS (err u306))
(define-constant ERROR_ADMINISTRATIVE_PRIVILEGES_REQUIRED (err u307))
(define-constant ERROR_OPERATION_PROHIBITED (err u308))
(define-constant ERROR_RESOURCE_NOT_LOCATED (err u301))
(define-constant ERROR_PARAMETER_OUT_OF_BOUNDS (err u304))
(define-constant ERROR_AUTHENTICATION_FAILURE (err u305))
(define-constant ERROR_DUPLICATE_RESOURCE_EXISTS (err u302))
(define-constant ERROR_INVALID_IDENTIFIER_FORMAT (err u303))

(define-data-var global-asset-sequence-number uint u0)
(define-data-var global-collection-sequence-number uint u0)

;; ------------------------------------------------------------
;; Data Architecture and Storage Maps
;; ------------------------------------------------------------

;; Primary digital asset registry with comprehensive metadata
(define-map digital-asset-registry
    {asset-identifier: uint}
    {
        asset-name: (string-ascii 64),
        content-author: (string-ascii 32),
        ownership-principal: principal,
        content-duration-units: uint,
        blockchain-registration-height: uint,
        content-category: (string-ascii 32),
        descriptive-metadata: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for digital assets
(define-map asset-access-control-matrix
    {asset-identifier: uint, authorized-viewer: principal}
    {access-permission-status: bool}
)

;; Collection management system for grouped assets
(define-map thematic-collection-registry
    {collection-identifier: uint}
    {
        collection-title: (string-ascii 64),
        collection-description: (string-ascii 256),
        collection-creator: principal,
        thematic-category: (string-ascii 32),
        creation-blockchain-height: uint,
        last-modification-height: uint,
        contained-asset-count: uint,
        collaborative-access-enabled: bool
    }
)

;; Collection membership tracking system
(define-map collection-membership-registry
    {collection-identifier: uint, member-principal: principal}
    {
        membership-active: bool,
        join-blockchain-height: uint,
        founder-designation: bool
    }
)

;; Asset inclusion within collections tracking
(define-map collection-asset-associations
    {collection-identifier: uint, asset-identifier: uint}
    {
        contributing-principal: principal,
        association-blockchain-height: uint
    }
)

;; Historical permission management ledger
(define-map access-permission-historical-log
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        grant-blockchain-height: uint,
        revocation-blockchain-height: uint,
        current-active-status: bool
    }
)

;; Community feedback and rating system
(define-map community-asset-evaluations
    {asset-identifier: uint, evaluating-principal: principal}
    {
        numerical-rating: uint,
        textual-commentary: (optional (string-ascii 256)),
        most-recent-update-height: uint,
        initial-evaluation-height: uint
    }
)

;; Aggregated evaluation metrics tracking
(define-map asset-evaluation-aggregates
    {asset-identifier: uint}
    {
        total-evaluation-count: uint,
        most_recent_evaluation_height: uint
    }
)

;; Personal curation library management
(define-map personal-curation-library-tracker
    {library-owner: principal}
    {most-recent-library-sequence: uint}
)

;; Individual curation library definitions
(define-map personal-curation-libraries
    {library-owner: principal, library-sequence: uint}
    {
        library-name: (string-ascii 64),
        library-summary: (string-ascii 128),
        library-creation_height: uint,
        library-last-update-height: uint,
        library-asset-total: uint,
        library-public-visibility: bool
    }
)

;; Library content associations
(define-map personal-library-content-associations
    {library-owner: principal, library-sequence: uint, asset-identifier: uint}
    {
        content-addition-height: uint,
        content-ordering-position: uint
    }
)

;; ------------------------------------------------------------
;; Private Utility Functions for Internal Operations
;; ------------------------------------------------------------

;; Validates existence of digital asset in registry
(define-private (validate-asset-existence (asset-identifier uint))
    (is-some (map-get? digital-asset-registry {asset-identifier: asset-identifier}))
)

;; Confirms ownership rights for specified asset
(define-private (confirm-asset-ownership (asset-identifier uint) (claiming-principal principal))
    (match (map-get? digital-asset-registry {asset-identifier: asset-identifier})
        asset-record (is-eq (get ownership-principal asset-record) claiming-principal)
        false
    )
)

;; Retrieves asset duration value with safe default
(define-private (retrieve-asset-duration (asset-identifier uint))
    (default-to u0 
        (get content-duration-units 
            (map-get? digital-asset-registry {asset-identifier: asset-identifier})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-metadata-collection (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-metadata-tag tag-collection)) (len tag-collection))
    )
)

;; Retrieves most recent library sequence for user
(define-private (get-latest-library-sequence (library-owner principal))
    (get most-recent-library-sequence (default-to {most-recent-library-sequence: u0} 
        (map-get? personal-curation-library-tracker {library-owner: library-owner})))
)

;; Transforms asset identifier for bulk processing
(define-private (transform-asset-identifier (asset-identifier uint))
    {asset-identifier: asset-identifier}
)

;; Processes asset addition to collection during bulk operations
(define-private (process-collection-asset-addition (asset-record {asset-identifier: uint}))
    (let
        ((target-asset-id (get asset-identifier asset-record)))
        (and 
            (validate-asset-existence target-asset-id)
            (map-insert collection-asset-associations
                {collection-identifier: (var-get global-collection-sequence-number), asset-identifier: target-asset-id}
                {
                    contributing-principal: tx-sender,
                    association-blockchain-height: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Core Public Interface Functions
;; ------------------------------------------------------------

;; Creates new digital asset entry in registry
(define-public (create-digital-asset-entry
        (asset-name (string-ascii 64))
        (content-author (string-ascii 32))
        (content-duration-units uint)
        (content-category (string-ascii 32))
        (descriptive-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-identifier (+ (var-get global-asset-sequence-number) u1)))

        ;; Comprehensive input validation checks
        (asserts! (and (> (len asset-name) u0) (< (len asset-name) u65)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (and (> (len content-author) u0) (< (len content-author) u33)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (and (> content-duration-units u0) (< content-duration-units u10000)) ERROR_PARAMETER_OUT_OF_BOUNDS)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (validate-metadata-collection descriptive-metadata) ERROR_INVALID_IDENTIFIER_FORMAT)

        ;; Register new asset in primary registry
        (map-insert digital-asset-registry
            {asset-identifier: next-asset-identifier}
            {
                asset-name: asset-name,
                content-author: content-author,
                ownership-principal: tx-sender,
                content-duration-units: content-duration-units,
                blockchain-registration-height: block-height,
                content-category: content-category,
                descriptive-metadata: descriptive-metadata
            }
        )

        ;; Initialize access permissions for creator
        (map-insert asset-access-control-matrix
            {asset-identifier: next-asset-identifier, authorized-viewer: tx-sender}
            {access-permission-status: true}
        )

        ;; Update global sequence counter
        (var-set global-asset-sequence-number next-asset-identifier)
        (ok next-asset-identifier)
    )
)

;; Permanently removes asset from registry
(define-public (permanently-remove-asset (asset-identifier uint))
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED)))

        ;; Authorization and existence validation
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERROR_AUTHENTICATION_FAILURE)

        ;; Complete asset data removal
        (map-delete digital-asset-registry {asset-identifier: asset-identifier})
        (map-delete asset-access-control-matrix {asset-identifier: asset-identifier, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Executes ownership transfer to new principal
(define-public (execute-ownership-transfer (asset-identifier uint) (receiving-principal principal))
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED)))

        ;; Authorization and existence validation
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERROR_AUTHENTICATION_FAILURE)

        ;; Execute ownership modification
        (map-set digital-asset-registry
            {asset-identifier: asset-identifier}
            (merge asset-record {ownership-principal: receiving-principal})
        )
        (ok true)
    )
)

;; Modifies existing asset metadata and properties
(define-public (modify-asset-properties
        (asset-identifier uint) 
        (updated-asset-name (string-ascii 64)) 
        (updated-duration-units uint) 
        (updated-content-category (string-ascii 32)) 
        (updated-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED)))

        ;; Authorization and validation checks
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERROR_AUTHENTICATION_FAILURE)
        (asserts! (and (> (len updated-asset-name) u0) (< (len updated-asset-name) u65)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (and (> updated-duration-units u0) (< updated-duration-units u10000)) ERROR_PARAMETER_OUT_OF_BOUNDS)
        (asserts! (and (> (len updated-content-category) u0) (< (len updated-content-category) u33)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (validate-metadata-collection updated-metadata) ERROR_INVALID_IDENTIFIER_FORMAT)

        ;; Apply property modifications
        (map-set digital-asset-registry
            {asset-identifier: asset-identifier}
            (merge asset-record {
                asset-name: updated-asset-name,
                content-duration-units: updated-duration-units,
                content-category: updated-content-category,
                descriptive-metadata: updated-metadata
            })
        )
        (ok true)
    )
)

;; Establishes thematic collection with initial assets
(define-public (establish-thematic-collection
        (collection-title (string-ascii 64))
        (collection-description (string-ascii 256))
        (thematic-category (string-ascii 32))
        (founding-assets (list 20 uint))
        (enable-collaborative-access bool)
    )
    (let
        ((next-collection-identifier (+ (var-get global-collection-sequence-number) u1))
         (verified-assets (filter validate-asset-existence founding-assets)))

        ;; Input validation and format checking
        (asserts! (and (> (len collection-title) u0) (< (len collection-title) u65)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (and (> (len collection-description) u0) (< (len collection-description) u257)) ERROR_INVALID_IDENTIFIER_FORMAT)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) ERROR_INVALID_IDENTIFIER_FORMAT)

        ;; Register collection founder membership
        (map-insert collection-membership-registry
            {collection-identifier: next-collection-identifier, member-principal: tx-sender}
            {
                membership-active: true,
                join-blockchain-height: block-height,
                founder-designation: true
            }
        )

        ;; Process founding assets inclusion
        (map process-collection-asset-addition (map transform-asset-identifier verified-assets))

        ;; Update global collection sequence
        (var-set global-collection-sequence-number next-collection-identifier)

        (ok next-collection-identifier)
    )
)

;; Grants viewing access to specified asset
(define-public (authorize-asset-access
        (asset-identifier uint)
        (receiving-principal principal)
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED)))

        ;; Authorization and validation checks
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERROR_AUTHENTICATION_FAILURE)
        (asserts! (not (is-eq tx-sender receiving-principal)) ERROR_INVALID_IDENTIFIER_FORMAT)

        ;; Prevent duplicate access grants
        (asserts! (is-none (map-get? asset-access-control-matrix {asset-identifier: asset-identifier, authorized-viewer: receiving-principal})) 
                 ERROR_DUPLICATE_RESOURCE_EXISTS)

        ;; Execute access authorization
        (map-insert asset-access-control-matrix
            {asset-identifier: asset-identifier, authorized-viewer: receiving-principal}
            {access-permission-status: true}
        )

        ;; Document permission grant in historical log
        (map-insert access-permission-historical-log
            {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: receiving-principal}
            {
                grant-blockchain-height: block-height,
                revocation-blockchain-height: u0,
                current-active-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted access permissions
(define-public (revoke-asset-access-authorization
        (asset-identifier uint)
        (target-principal principal)
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED))
         (permission-record (unwrap! (map-get? access-permission-historical-log {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: target-principal}) ERROR_RESOURCE_NOT_LOCATED)))

        ;; Authorization and status validation
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERROR_AUTHENTICATION_FAILURE)
        (asserts! (get current-active-status permission-record) ERROR_UNAUTHORIZED_ACCESS)
        (ok true)
    )
)

;; Records community evaluation and feedback
(define-public (record-community-asset-evaluation
        (asset-identifier uint)
        (numerical-rating uint)
        (textual-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED))
         (access-permission (default-to {access-permission-status: false} (map-get? asset-access-control-matrix {asset-identifier: asset-identifier, authorized-viewer: tx-sender})))
         (previous-evaluation (map-get? community-asset-evaluations {asset-identifier: asset-identifier, evaluating-principal: tx-sender})))

        ;; Access and format validation
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-permission-status access-permission)
                  ) 
                ERROR_UNAUTHORIZED_ACCESS)
        (asserts! (and (>= numerical-rating u1) (<= numerical-rating u5)) ERROR_INVALID_IDENTIFIER_FORMAT)

        ;; Validate commentary length when provided
        (if (is-some textual-commentary)
            (asserts! (and 
                        (> (len (default-to "" textual-commentary)) u0) 
                        (< (len (default-to "" textual-commentary)) u257)
                      ) 
                    ERROR_INVALID_IDENTIFIER_FORMAT)
            true
        )

        ;; Process evaluation storage
        (if (is-some previous-evaluation)
            ;; Update existing evaluation
            (map-set community-asset-evaluations
                {asset-identifier: asset-identifier, evaluating-principal: tx-sender}
                {
                    numerical-rating: numerical-rating,
                    textual-commentary: textual-commentary,
                    most-recent-update-height: block-height,
                    initial-evaluation-height: (get initial-evaluation-height (unwrap! previous-evaluation ERROR_RESOURCE_NOT_LOCATED))
                }
            )
            ;; Create new evaluation
            (map-insert community-asset-evaluations
                {asset-identifier: asset-identifier, evaluating-principal: tx-sender}
                {
                    numerical-rating: numerical-rating,
                    textual-commentary: textual-commentary,
                    most-recent-update-height: block-height,
                    initial-evaluation-height: block-height
                }
            )
        )

        ;; Update aggregated evaluation metrics
        (match (map-get? asset-evaluation-aggregates {asset-identifier: asset-identifier})
            existing-aggregates (map-set asset-evaluation-aggregates
                {asset-identifier: asset-identifier}
                (merge existing-aggregates {
                    total-evaluation-count: (if (is-some previous-evaluation) 
                                              (get total-evaluation-count existing-aggregates) 
                                              (+ (get total-evaluation-count existing-aggregates) u1)),
                    most_recent_evaluation_height: block-height
                })
            )
            (map-insert asset-evaluation-aggregates
                {asset-identifier: asset-identifier}
                {
                    total-evaluation-count: u1,
                    most_recent_evaluation_height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Adds asset to personal curation library
(define-public (include-asset-in-personal-library
        (library-sequence uint)
        (asset-identifier uint)
    )
    (let
        ((library-record (unwrap! (map-get? personal-curation-libraries {library-owner: tx-sender, library-sequence: library-sequence}) ERROR_RESOURCE_NOT_LOCATED))
         (asset-record (unwrap! (map-get? digital-asset-registry {asset-identifier: asset-identifier}) ERROR_RESOURCE_NOT_LOCATED))
         (access-permission (default-to {access-permission-status: false} (map-get? asset-access-control-matrix {asset-identifier: asset-identifier, authorized-viewer: tx-sender}))))

        ;; Comprehensive validation checks
        (asserts! (validate-asset-existence asset-identifier) ERROR_RESOURCE_NOT_LOCATED)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-permission-status access-permission)
                  ) 
                ERROR_UNAUTHORIZED_ACCESS)

        ;; Prevent duplicate library inclusions
        (asserts! (is-none (map-get? personal-library-content-associations {library-owner: tx-sender, library-sequence: library-sequence, asset-identifier: asset-identifier})) 
                 ERROR_DUPLICATE_RESOURCE_EXISTS)



        (ok true)
    )
)

