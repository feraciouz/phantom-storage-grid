;; phantom-storage-grid

;; Global system counters for maintaining state consistency
(define-data-var nexus-item-registry-counter uint u0)
(define-data-var collective-exhibition-registry-counter uint u0)

;; System response constants for comprehensive error handling
(define-constant OPERATION-FORBIDDEN (err u308))
(define-constant PROTOCOL-MASTER tx-sender)
(define-constant ENTRY-NOT-LOCATED (err u301))
(define-constant DUPLICATE-ENTRY-ERROR (err u302))
(define-constant TEXT-FORMAT-VIOLATION (err u303))
(define-constant SIZE-BOUNDARY-ERROR (err u304))
(define-constant AUTHENTICATION-FAILURE (err u305))
(define-constant PERMISSION-DENIED (err u306))
(define-constant ELEVATED-ACCESS-REQUIRED (err u307))

;; Primary registry for digital artifacts and their comprehensive metadata
(define-map nexus-item-registry
    {item-identifier: uint}
    {
        item-name: (string-ascii 64),
        originator-name: (string-ascii 32),
        current-controller: principal,
        time-duration: uint,
        genesis-block: uint,
        classification: (string-ascii 32),
        descriptor-array: (list 8 (string-ascii 24))
    }
)

;; User authorization system for granular access control
(define-map permission-matrix
    {item-identifier: uint, account-holder: principal}
    {permitted: bool}
)

;; Collection management system for personal curation
(define-map collection-registry
    {collection-owner: principal, collection-identifier: uint}
    {
        collection-title: (string-ascii 64),
        collection-summary: (string-ascii 128),
        birth-block: uint,
        modification-block: uint,
        item-quantity: uint,
        visibility-flag: bool
    }
)

;; Item placement within collections tracking system
(define-map collection-item-mapping
    {collection-owner: principal, collection-identifier: uint, item-identifier: uint}
    {
        insertion-block: uint,
        sequence-position: uint
    }
)

;; User collection counter management
(define-map owner-collection-tracker
    {collection-owner: principal}
    {latest-collection-identifier: uint}
)

;; Permission lifecycle tracking for audit purposes
(define-map permission-chronicle
    {item-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        authorization-block: uint,
        termination-block: uint,
        status-active: bool
    }
)

;; User evaluation system for community feedback
(define-map community-evaluation-system
    {item-identifier: uint, evaluator: principal}
    {
        evaluation-score: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        last-modification-block: uint,
        initial-evaluation-block: uint
    }
)

;; Aggregated evaluation metrics for performance tracking
(define-map evaluation-aggregate-data
    {item-identifier: uint}
    {
        evaluation-count: uint,
        recent-evaluation-block: uint
    }
)

;; Thematic exhibition registry for collaborative showcases
(define-map collective-exhibition-registry
    {exhibition-identifier: uint}
    {
        exhibition-title: (string-ascii 64),
        exhibition-description: (string-ascii 256),
        exhibition-creator: principal,
        thematic-category: (string-ascii 32),
        creation-block: uint,
        modification-block: uint,
        included-items-count: uint,
        community-participation: bool
    }
)

;; Exhibition participant tracking system
(define-map exhibition-member-registry
    {exhibition-identifier: uint, member-account: principal}
    {
        participation-status: bool,
        membership-block: uint,
        creator-status: bool
    }
)

;; Item inclusion in exhibitions mapping
(define-map exhibition-item-registry
    {exhibition-identifier: uint, item-identifier: uint}
    {
        contributing-member: principal,
        addition-block: uint
    }
)

;; Internal validation functions for system integrity

;; Validates existence of registered items
(define-private (validate-item-presence (item-identifier uint))
    (is-some (map-get? nexus-item-registry {item-identifier: item-identifier}))
)

;; Confirms ownership privileges for specified item
(define-private (confirm-item-ownership (item-identifier uint) (account-holder principal))
    (match (map-get? nexus-item-registry {item-identifier: item-identifier})
        item-record (is-eq (get current-controller item-record) account-holder)
        false
    )
)

;; Extracts time duration from item record
(define-private (extract-item-duration (item-identifier uint))
    (default-to u0 
        (get time-duration 
            (map-get? nexus-item-registry {item-identifier: item-identifier})
        )
    )
)

;; Validates individual descriptor format
(define-private (validate-single-descriptor (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates complete descriptor array format
(define-private (validate-descriptor-array (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter validate-single-descriptor descriptors)) (len descriptors))
    )
)

;; Retrieves latest collection identifier for owner
(define-private (fetch-latest-collection-id (collection-owner principal))
    (get latest-collection-identifier (default-to {latest-collection-identifier: u0} 
        (map-get? owner-collection-tracker {collection-owner: collection-owner})))
)

;; Formats item identifier for batch processing
(define-private (format-item-identifier (item-identifier uint))
    {item-identifier: item-identifier}
)

;; Processes item addition to exhibition during batch operations
(define-private (process-exhibition-item-addition (item-data {item-identifier: uint}))
    (let
        ((item-identifier (get item-identifier item-data)))
        (and 
            (validate-item-presence item-identifier)
            (map-insert exhibition-item-registry
                {exhibition-identifier: (var-get collective-exhibition-registry-counter), item-identifier: item-identifier}
                {
                    contributing-member: tx-sender,
                    addition-block: block-height
                }
            )
        )
    )
)

;; Core public interface functions for system interaction

;; Creates new digital item registration in the nexus
(define-public (create-nexus-digital-item 
        (item-name (string-ascii 64))
        (originator-name (string-ascii 32))
        (time-duration uint)
        (classification (string-ascii 32))
        (descriptor-array (list 8 (string-ascii 24)))
    )
    (let
        ((new-item-identifier (+ (var-get nexus-item-registry-counter) u1)))

        ;; Input validation for all parameters
        (asserts! (and (> (len item-name) u0) (< (len item-name) u65)) TEXT-FORMAT-VIOLATION)
        (asserts! (and (> (len originator-name) u0) (< (len originator-name) u33)) TEXT-FORMAT-VIOLATION)
        (asserts! (and (> time-duration u0) (< time-duration u10000)) SIZE-BOUNDARY-ERROR)
        (asserts! (and (> (len classification) u0) (< (len classification) u33)) TEXT-FORMAT-VIOLATION)
        (asserts! (validate-descriptor-array descriptor-array) TEXT-FORMAT-VIOLATION)

        ;; Register new digital item with complete metadata
        (map-insert nexus-item-registry
            {item-identifier: new-item-identifier}
            {
                item-name: item-name,
                originator-name: originator-name,
                current-controller: tx-sender,
                time-duration: time-duration,
                genesis-block: block-height,
                classification: classification,
                descriptor-array: descriptor-array
            }
        )

        ;; Establish initial owner permissions
        (map-insert permission-matrix
            {item-identifier: new-item-identifier, account-holder: tx-sender}
            {permitted: true}
        )

        ;; Update system counter and return new identifier
        (var-set nexus-item-registry-counter new-item-identifier)
        (ok new-item-identifier)
    )
)

;; Executes ownership transfer between principals
(define-public (execute-ownership-transfer (item-identifier uint) (new-controller principal))
    (let
        ((item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED)))

        ;; Validate item existence and ownership
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (is-eq (get current-controller item-record) tx-sender) AUTHENTICATION-FAILURE)

        ;; Update ownership record
        (map-set nexus-item-registry
            {item-identifier: item-identifier}
            (merge item-record {current-controller: new-controller})
        )
        (ok true)
    )
)

;; Updates comprehensive item metadata
(define-public (modify-item-metadata 
        (item-identifier uint) 
        (updated-name (string-ascii 64)) 
        (updated-duration uint) 
        (updated-classification (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED)))

        ;; Validate ownership and input parameters
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (is-eq (get current-controller item-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-name) u0) (< (len updated-name) u65)) TEXT-FORMAT-VIOLATION)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) SIZE-BOUNDARY-ERROR)
        (asserts! (and (> (len updated-classification) u0) (< (len updated-classification) u33)) TEXT-FORMAT-VIOLATION)
        (asserts! (validate-descriptor-array updated-descriptors) TEXT-FORMAT-VIOLATION)

        ;; Apply metadata updates
        (map-set nexus-item-registry
            {item-identifier: item-identifier}
            (merge item-record {
                item-name: updated-name,
                time-duration: updated-duration,
                classification: updated-classification,
                descriptor-array: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Establishes permission grants for item access
(define-public (establish-item-permission 
        (item-identifier uint)
        (permission-recipient principal)
    )
    (let
        ((item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED)))

        ;; Validate prerequisites for permission grant
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (is-eq (get current-controller item-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender permission-recipient)) TEXT-FORMAT-VIOLATION)

        ;; Verify no existing permission exists
        (asserts! (is-none (map-get? permission-matrix {item-identifier: item-identifier, account-holder: permission-recipient})) 
                 DUPLICATE-ENTRY-ERROR)

        ;; Create permission entry
        (map-insert permission-matrix
            {item-identifier: item-identifier, account-holder: permission-recipient}
            {permitted: true}
        )

        ;; Document permission history
        (map-insert permission-chronicle
            {item-identifier: item-identifier, permission-grantor: tx-sender, permission-recipient: permission-recipient}
            {
                authorization-block: block-height,
                termination-block: u0,
                status-active: true
            }
        )

        (ok true)
    )
)

;; Terminates previously granted permissions
(define-public (terminate-item-permission 
        (item-identifier uint)
        (permission-recipient principal)
    )
    (let
        ((item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED))
         (permission-record (unwrap! (map-get? permission-chronicle {item-identifier: item-identifier, permission-grantor: tx-sender, permission-recipient: permission-recipient}) ENTRY-NOT-LOCATED)))

        ;; Validate prerequisites for permission termination
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (is-eq (get current-controller item-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (get status-active permission-record) PERMISSION-DENIED)

        (ok true)
    )
)

;; Processes community evaluation submissions
(define-public (process-community-evaluation 
        (item-identifier uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED))
         (account-permission (default-to {permitted: false} (map-get? permission-matrix {item-identifier: item-identifier, account-holder: tx-sender})))
         (current-evaluation (map-get? community-evaluation-system {item-identifier: item-identifier, evaluator: tx-sender})))

        ;; Validate access rights and input parameters
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-controller item-record) tx-sender)
                    (get permitted account-permission)
                  ) 
                PERMISSION-DENIED)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) TEXT-FORMAT-VIOLATION)

        ;; Validate commentary length if provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    TEXT-FORMAT-VIOLATION)
            true
        )

        ;; Process evaluation update or creation
        (if (is-some current-evaluation)
            ;; Update existing evaluation
            (map-set community-evaluation-system
                {item-identifier: item-identifier, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    last-modification-block: block-height,
                    initial-evaluation-block: (get initial-evaluation-block (unwrap! current-evaluation ENTRY-NOT-LOCATED))
                }
            )
            ;; Create new evaluation entry
            (map-insert community-evaluation-system
                {item-identifier: item-identifier, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    last-modification-block: block-height,
                    initial-evaluation-block: block-height
                }
            )
        )

        ;; Update aggregate evaluation metrics
        (match (map-get? evaluation-aggregate-data {item-identifier: item-identifier})
            current-metrics (map-set evaluation-aggregate-data
                {item-identifier: item-identifier}
                (merge current-metrics {
                    evaluation-count: (if (is-some current-evaluation) 
                                      (get evaluation-count current-metrics) 
                                      (+ (get evaluation-count current-metrics) u1)),
                    recent-evaluation-block: block-height
                })
            )
            (map-insert evaluation-aggregate-data
                {item-identifier: item-identifier}
                {
                    evaluation-count: u1,
                    recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Integrates items into personal collections
(define-public (integrate-collection-item 
        (collection-identifier uint)
        (item-identifier uint)
    )
    (let
        ((collection-record (unwrap! (map-get? collection-registry {collection-owner: tx-sender, collection-identifier: collection-identifier}) ENTRY-NOT-LOCATED))
         (item-record (unwrap! (map-get? nexus-item-registry {item-identifier: item-identifier}) ENTRY-NOT-LOCATED))
         (account-permission (default-to {permitted: false} (map-get? permission-matrix {item-identifier: item-identifier, account-holder: tx-sender}))))

        ;; Validate prerequisites for collection integration
        (asserts! (validate-item-presence item-identifier) ENTRY-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-controller item-record) tx-sender)
                    (get permitted account-permission)
                  ) 
                PERMISSION-DENIED)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? collection-item-mapping {collection-owner: tx-sender, collection-identifier: collection-identifier, item-identifier: item-identifier})) 
                 DUPLICATE-ENTRY-ERROR)

        (ok true)
    )
)

;; Establishes thematic exhibitions for collaborative showcasing
(define-public (establish-thematic-exhibition
        (exhibition-title (string-ascii 64))
        (exhibition-description (string-ascii 256))
        (thematic-category (string-ascii 32))
        (foundation-items (list 20 uint))
        (community-participation bool)
    )
    (let
        ((new-exhibition-identifier (+ (var-get collective-exhibition-registry-counter) u1))
         (validated-items (filter validate-item-presence foundation-items)))

        ;; Validate exhibition parameters
        (asserts! (and (> (len exhibition-title) u0) (< (len exhibition-title) u65)) TEXT-FORMAT-VIOLATION)
        (asserts! (and (> (len exhibition-description) u0) (< (len exhibition-description) u257)) TEXT-FORMAT-VIOLATION)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) TEXT-FORMAT-VIOLATION)

        ;; Register exhibition creator as primary member
        (map-insert exhibition-member-registry
            {exhibition-identifier: new-exhibition-identifier, member-account: tx-sender}
            {
                participation-status: true,
                membership-block: block-height,
                creator-status: true
            }
        )

        ;; Process validated items for exhibition inclusion
        (map process-exhibition-item-addition (map format-item-identifier validated-items))

        ;; Update exhibition counter
        (var-set collective-exhibition-registry-counter new-exhibition-identifier)

        (ok new-exhibition-identifier)
    )
)

