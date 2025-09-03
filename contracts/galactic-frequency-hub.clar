;; galactic-frequency-hub
;; 
;; Core infrastructure for decentralized audio asset coordination and management
;; Enables creators to catalog sonic works, delegate ownership rights, and organize libraries
;; Implemented using Clarity for immutable and verifiable audio ecosystem operations

;; State tracking counters for system-wide metrics
(define-data-var total-tracked-assets uint u0)
(define-data-var total-curated-groups uint u0)

;; System response codes for operation outcomes
(define-constant ERR-LENGTH-BOUNDARY-VIOLATION (err u304))
(define-constant ERR-UNAUTHORIZED-OPERATION (err u305))
(define-constant ERR-ACCESS-DENIED (err u306))
(define-constant ERR-ADMIN-PRIVILEGES-REQUIRED (err u307))
(define-constant ERR-SYSTEM-VIOLATION (err u308))
(define-constant ERR-RESOURCE-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ENTRY (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))

;; System authority designation
(define-constant NEXUS-AUTHORITY tx-sender)

;; Primary asset catalog for sonic work registration
(define-map sonic-asset-catalog
    {asset-index: uint}
    {
        work-title: (string-ascii 64),
        creator-name: (string-ascii 32),
        ownership-principal: principal,
        duration-units: uint,
        catalog-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for asset permissions
(define-map permission-matrix
    {target-asset: uint, accessing-principal: principal}
    {permission-status: bool}
)

;; Curator library organization system
(define-map curator-libraries
    {library-owner: principal, library-index: uint}
    {
        library-name: (string-ascii 64),
        library-summary: (string-ascii 128),
        creation-block: uint,
        last-modified-block: uint,
        contained-assets: uint,
        public-visibility: bool
    }
)

;; Library asset associations
(define-map library-asset-links
    {library-owner: principal, library-index: uint, asset-index: uint}
    {
        inclusion-block: uint,
        ordering-position: uint
    }
)

;; Curator state tracking
(define-map curator-state-counters
    {curator-principal: principal}
    {current-library-index: uint}
)

;; Collaborative group registry
(define-map collaborative-groups
    {group-index: uint}
    {
        group-name: (string-ascii 64),
        group-description: (string-ascii 256),
        group-creator: principal,
        group-theme: (string-ascii 32),
        genesis-block: uint,
        last-update-block: uint,
        asset-count: uint,
        collaboration-enabled: bool
    }
)

;; Group participation tracking
(define-map group-participants
    {group-index: uint, participant-principal: principal}
    {
        participation-active: bool,
        entry-block: uint,
        creator-privilege: bool
    }
)

;; Group asset composition
(define-map group-asset-registry
    {group-index: uint, asset-index: uint}
    {
        contributing-principal: principal,
        integration-block: uint
    }
)

;; Permission delegation history
(define-map delegation-records
    {asset-index: uint, delegator-principal: principal, delegate-principal: principal}
    {
        delegation-block: uint,
        revocation-block: uint,
        delegation-active: bool
    }
)

;; User evaluation system
(define-map user-evaluations
    {evaluated-asset: uint, evaluating-principal: principal}
    {
        rating-value: uint,
        evaluation-text: (optional (string-ascii 256)),
        latest-update-block: uint,
        first-evaluation-block: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-metrics
    {asset-index: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation-block: uint
    }
)

;; Asset existence validation utility
(define-private (validate-asset-exists (asset-index uint))
    (is-some (map-get? sonic-asset-catalog {asset-index: asset-index}))
)

;; Ownership verification utility
(define-private (verify-ownership-rights (asset-index uint) (checking-principal principal))
    (match (map-get? sonic-asset-catalog {asset-index: asset-index})
        asset-record (is-eq (get ownership-principal asset-record) checking-principal)
        false
    )
)

;; Duration extraction utility
(define-private (extract-asset-duration (asset-index uint))
    (default-to u0 
        (get duration-units 
            (map-get? sonic-asset-catalog {asset-index: asset-index})
        )
    )
)

;; Metadata tag validation utility
(define-private (validate-single-tag (tag-content (string-ascii 24)))
    (and 
        (> (len tag-content) u0)
        (< (len tag-content) u25)
    )
)

;; Tag collection validation utility
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
    )
)

;; Library index retrieval utility
(define-private (fetch-current-library-index (curator-principal principal))
    (get current-library-index (default-to {current-library-index: u0} 
        (map-get? curator-state-counters {curator-principal: curator-principal})))
)

;; Asset preparation for bulk operations
(define-private (prepare-asset-reference (asset-index uint))
    {asset-index: asset-index}
)

;; Group asset integration utility
(define-private (execute-group-asset-integration (asset-data {asset-index: uint}))
    (let
        ((target-asset (get asset-index asset-data)))
        (and 
            (validate-asset-exists target-asset)
            (map-insert group-asset-registry
                {group-index: (var-get total-curated-groups), asset-index: target-asset}
                {
                    contributing-principal: tx-sender,
                    integration-block: block-height
                }
            )
        )
    )
)

;; Primary asset registration operation
(define-public (catalog-sonic-work 
        (work-title (string-ascii 64))
        (creator-name (string-ascii 32))
        (duration-units uint)
        (genre-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((new-asset-index (+ (var-get total-tracked-assets) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> duration-units u0) (< duration-units u10000)) ERR-LENGTH-BOUNDARY-VIOLATION)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection metadata-tags) ERR-INVALID-IDENTIFIER)

        ;; Register new sonic work in catalog
        (map-insert sonic-asset-catalog
            {asset-index: new-asset-index}
            {
                work-title: work-title,
                creator-name: creator-name,
                ownership-principal: tx-sender,
                duration-units: duration-units,
                catalog-block: block-height,
                genre-classification: genre-classification,
                metadata-tags: metadata-tags
            }
        )

        ;; Initialize creator access permissions
        (map-insert permission-matrix
            {target-asset: new-asset-index, accessing-principal: tx-sender}
            {permission-status: true}
        )

        ;; Update global asset counter
        (var-set total-tracked-assets new-asset-index)
        (ok new-asset-index)
    )
)

;; Asset removal from catalog
(define-public (remove-cataloged-work (asset-index uint))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Operation validation
        (asserts! (validate-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)

        ;; Execute removal operations
        (map-delete sonic-asset-catalog {asset-index: asset-index})
        (map-delete permission-matrix {target-asset: asset-index, accessing-principal: tx-sender})
        (ok true)
    )
)

;; Ownership delegation operation
(define-public (delegate-asset-ownership (asset-index uint) (new-ownership-principal principal))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Operation authorization validation
        (asserts! (validate-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)

        ;; Execute ownership transfer
        (map-set sonic-asset-catalog
            {asset-index: asset-index}
            (merge asset-record {ownership-principal: new-ownership-principal})
        )
        (ok true)
    )
)

;; Asset metadata modification operation
(define-public (modify-asset-metadata 
        (asset-index uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization and validation checks
        (asserts! (validate-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-LENGTH-BOUNDARY-VIOLATION)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-tag-collection updated-tags) ERR-INVALID-IDENTIFIER)

        ;; Apply metadata updates
        (map-set sonic-asset-catalog
            {asset-index: asset-index}
            (merge asset-record {
                work-title: updated-title,
                duration-units: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Library asset inclusion operation
(define-public (include-in-curator-library 
        (library-index uint)
        (target-asset uint)
    )
    (let
        ((library-record (unwrap! (map-get? curator-libraries {library-owner: tx-sender, library-index: library-index}) ERR-RESOURCE-NOT-FOUND))
         (asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: target-asset}) ERR-RESOURCE-NOT-FOUND))
         (access-status (default-to {permission-status: false} (map-get? permission-matrix {target-asset: target-asset, accessing-principal: tx-sender}))))

        ;; Access and duplication validation
        (asserts! (validate-asset-exists target-asset) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get permission-status access-status)
                  ) 
                ERR-ACCESS-DENIED)

        ;; Prevent duplicate inclusions
        (asserts! (is-none (map-get? library-asset-links {library-owner: tx-sender, library-index: library-index, asset-index: target-asset})) 
                 ERR-DUPLICATE-ENTRY)

        (ok true)
    )
)

;; Permission delegation operation
(define-public (delegate-asset-permission 
        (target-asset uint)
        (delegate-principal principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: target-asset}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization validation
        (asserts! (validate-asset-exists target-asset) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (not (is-eq tx-sender delegate-principal)) ERR-INVALID-IDENTIFIER)

        ;; Prevent duplicate delegations
        (asserts! (is-none (map-get? permission-matrix {target-asset: target-asset, accessing-principal: delegate-principal})) 
                 ERR-DUPLICATE-ENTRY)

        ;; Execute permission delegation
        (map-insert permission-matrix
            {target-asset: target-asset, accessing-principal: delegate-principal}
            {permission-status: true}
        )

        ;; Log delegation history
        (map-insert delegation-records
            {asset-index: target-asset, delegator-principal: tx-sender, delegate-principal: delegate-principal}
            {
                delegation-block: block-height,
                revocation-block: u0,
                delegation-active: true
            }
        )

        (ok true)
    )
)

;; Permission revocation operation
(define-public (revoke-delegated-permission 
        (target-asset uint)
        (delegate-principal principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: target-asset}) ERR-RESOURCE-NOT-FOUND))
         (delegation-record (unwrap! (map-get? delegation-records {asset-index: target-asset, delegator-principal: tx-sender, delegate-principal: delegate-principal}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization and status validation
        (asserts! (validate-asset-exists target-asset) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (get delegation-active delegation-record) ERR-ACCESS-DENIED)

        (ok true)
    )
)

;; User evaluation submission operation
(define-public (submit-asset-evaluation 
        (target-asset uint)
        (rating-value uint)
        (evaluation-text (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-catalog {asset-index: target-asset}) ERR-RESOURCE-NOT-FOUND))
         (access-status (default-to {permission-status: false} (map-get? permission-matrix {target-asset: target-asset, accessing-principal: tx-sender})))
         (prior-evaluation (map-get? user-evaluations {evaluated-asset: target-asset, evaluating-principal: tx-sender})))

        ;; Access and rating validation
        (asserts! (validate-asset-exists target-asset) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get permission-status access-status)
                  ) 
                ERR-ACCESS-DENIED)
        (asserts! (and (>= rating-value u1) (<= rating-value u5)) ERR-INVALID-IDENTIFIER)

        ;; Text length validation when provided
        (if (is-some evaluation-text)
            (asserts! (and 
                        (> (len (default-to "" evaluation-text)) u0) 
                        (< (len (default-to "" evaluation-text)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER)
            true
        )

        ;; Process evaluation submission
        (if (is-some prior-evaluation)
            ;; Modify existing evaluation
            (map-set user-evaluations
                {evaluated-asset: target-asset, evaluating-principal: tx-sender}
                {
                    rating-value: rating-value,
                    evaluation-text: evaluation-text,
                    latest-update-block: block-height,
                    first-evaluation-block: (get first-evaluation-block (unwrap! prior-evaluation ERR-RESOURCE-NOT-FOUND))
                }
            )
            ;; Register new evaluation
            (map-insert user-evaluations
                {evaluated-asset: target-asset, evaluating-principal: tx-sender}
                {
                    rating-value: rating-value,
                    evaluation-text: evaluation-text,
                    latest-update-block: block-height,
                    first-evaluation-block: block-height
                }
            )
        )

        ;; Update evaluation metrics
        (match (map-get? evaluation-metrics {asset-index: target-asset})
            current-metrics (map-set evaluation-metrics
                {asset-index: target-asset}
                (merge current-metrics {
                    total-evaluations: (if (is-some prior-evaluation) 
                                      (get total-evaluations current-metrics) 
                                      (+ (get total-evaluations current-metrics) u1)),
                    most-recent-evaluation-block: block-height
                })
            )
            (map-insert evaluation-metrics
                {asset-index: target-asset}
                {
                    total-evaluations: u1,
                    most-recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Collaborative group establishment operation
(define-public (establish-collaborative-group
        (group-name (string-ascii 64))
        (group-description (string-ascii 256))
        (group-theme (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-group-index (+ (var-get total-curated-groups) u1))
         (verified-assets (filter validate-asset-exists founding-assets)))

        ;; Input parameter validation
        (asserts! (and (> (len group-name) u0) (< (len group-name) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len group-description) u0) (< (len group-description) u257)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len group-theme) u0) (< (len group-theme) u33)) ERR-INVALID-IDENTIFIER)

        ;; Register group creator as participant
        (map-insert group-participants
            {group-index: new-group-index, participant-principal: tx-sender}
            {
                participation-active: true,
                entry-block: block-height,
                creator-privilege: true
            }
        )

        ;; Process founding asset integrations
        (map execute-group-asset-integration (map prepare-asset-reference verified-assets))

        ;; Update global group counter
        (var-set total-curated-groups new-group-index)

        (ok new-group-index)
    )
)

