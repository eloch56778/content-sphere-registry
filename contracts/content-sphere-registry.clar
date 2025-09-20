;; ContentSphere Registry

;; Core administrative and operational constants
(define-constant PROTOCOL-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED-ACCESS (err u306))
(define-constant ERR-OWNER-PRIVILEGES-REQUIRED (err u307))
(define-constant ERR-OPERATION-FORBIDDEN (err u308))
(define-constant ERR-RESOURCE-NOT-LOCATED (err u301))
(define-constant ERR-INVALID-SIZE-PARAMETER (err u304))
(define-constant ERR-AUTHENTICATION-FAILED (err u305))
(define-constant ERR-ENTRY-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))

;; Global state tracking variables for system operations
(define-data-var total-resource-count uint u0)
(define-data-var active-collection-count uint u0)

;; Primary storage structure for digital resources
(define-map quantum-vault-registry
    {resource-index: uint}
    {
        display-name: (string-ascii 64),
        author-signature: (string-ascii 32),
        current-custodian: principal,
        content-length: uint,
        creation-height: uint,
        resource-category: (string-ascii 32),
        metadata-labels: (list 8 (string-ascii 24))
    }
)

;; Access control mapping for resource viewing permissions
(define-map resource-access-matrix
    {resource-index: uint, authorized-viewer: principal}
    {access-enabled: bool}
)

;; Historical record of permission grants and revocations
(define-map access-audit-trail
    {resource-index: uint, permission-grantor: principal, access-recipient: principal}
    {
        authorization-height: uint,
        revocation-height: uint,
        currently-active: bool
    }
)

;; User evaluation and rating system for resources
(define-map community-assessments
    {resource-index: uint, evaluator: principal}
    {
        quality-score: uint,
        written-commentary: (optional (string-ascii 256)),
        most-recent-update: uint,
        initial-evaluation-height: uint
    }
)

;; Aggregated metrics for community feedback tracking
(define-map assessment-statistics
    {resource-index: uint}
    {
        total-evaluations: uint,
        last-assessment-height: uint
    }
)

;; Personal collection counter tracking for users
(define-map user-collection-trackers
    {collection-owner: principal}
    {latest-collection-index: uint}
)

;; Individual user collection storage system
(define-map personal-collections
    {collection-owner: principal, collection-index: uint}
    {
        collection-title: (string-ascii 64),
        collection-synopsis: (string-ascii 128),
        creation-timestamp: uint,
        last-update-timestamp: uint,
        contained-resources: uint,
        public-visibility: bool
    }
)

;; Mapping of resources within personal collections
(define-map collection-resource-mappings
    {collection-curator: principal, collection-index: uint, resource-index: uint}
    {
        addition-timestamp: uint,
        sequence-position: uint
    }
)

;; Collaborative workspace registry for group projects
(define-map collaborative-workspace-registry
    {workspace-index: uint}
    {
        workspace-label: (string-ascii 64),
        project-description: (string-ascii 256),
        workspace-founder: principal,
        thematic-category: (string-ascii 32),
        establishment-height: uint,
        modification-height: uint,
        resource-population: uint,
        collaboration-enabled: bool
    }
)

;; Workspace membership and participation tracking
(define-map workspace-member-registry
    {workspace-index: uint, member-address: principal}
    {
        membership-active: bool,
        joining-height: uint,
        founder-status: bool
    }
)

;; Resource assignments within collaborative workspaces
(define-map workspace-resource-assignments
    {workspace-index: uint, resource-index: uint}
    {
        contributing-member: principal,
        assignment-height: uint
    }
)

;; Internal validation function for resource existence verification
(define-private (validate-resource-existence (resource-index uint))
    (is-some (map-get? quantum-vault-registry {resource-index: resource-index}))
)

;; Internal ownership verification for resource operations
(define-private (validate-custodian-rights (resource-index uint) (claiming-user principal))
    (match (map-get? quantum-vault-registry {resource-index: resource-index})
        resource-record (is-eq (get current-custodian resource-record) claiming-user)
        false
    )
)

;; Internal function to extract content length from resource record
(define-private (extract-content-duration (resource-index uint))
    (default-to u0 
        (get content-length 
            (map-get? quantum-vault-registry {resource-index: resource-index})
        )
    )
)

;; Metadata label validation for length and format compliance
(define-private (validate-metadata-label (label (string-ascii 24)))
    (and 
        (> (len label) u0)
        (< (len label) u25)
    )
)

;; Comprehensive metadata labels validation for batch processing
(define-private (validate-metadata-batch (labels (list 8 (string-ascii 24))))
    (and
        (> (len labels) u0)
        (<= (len labels) u8)
        (is-eq (len (filter validate-metadata-label labels)) (len labels))
    )
)

;; Helper function to retrieve user's most recent collection identifier
(define-private (fetch-latest-collection-index (user-address principal))
    (get latest-collection-index (default-to {latest-collection-index: u0} 
        (map-get? user-collection-trackers {collection-owner: user-address})))
)

;; Data preparation utility for bulk workspace operations
(define-private (prepare-resource-reference (resource-index uint))
    {resource-index: resource-index}
)

;; Bulk resource addition handler for workspace operations
(define-private (process-workspace-resource-addition (resource-data {resource-index: uint}))
    (let
        ((target-resource (get resource-index resource-data)))
        (and 
            (validate-resource-existence target-resource)
            (map-insert workspace-resource-assignments
                {workspace-index: (var-get active-collection-count), resource-index: target-resource}
                {
                    contributing-member: tx-sender,
                    assignment-height: block-height
                }
            )
        )
    )
)

;; Primary function for registering new digital resources in the quantum vault
(define-public (register-quantum-resource 
        (display-name (string-ascii 64))
        (author-signature (string-ascii 32))
        (content-length uint)
        (resource-category (string-ascii 32))
        (metadata-labels (list 8 (string-ascii 24)))
    )
    (let
        ((next-resource-index (+ (var-get total-resource-count) u1)))

        ;; Comprehensive input parameter validation
        (asserts! (and (> (len display-name) u0) (< (len display-name) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len author-signature) u0) (< (len author-signature) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> content-length u0) (< content-length u10000)) ERR-INVALID-SIZE-PARAMETER)
        (asserts! (and (> (len resource-category) u0) (< (len resource-category) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-batch metadata-labels) ERR-INVALID-IDENTIFIER)

        ;; Register new resource in quantum vault registry
        (map-insert quantum-vault-registry
            {resource-index: next-resource-index}
            {
                display-name: display-name,
                author-signature: author-signature,
                current-custodian: tx-sender,
                content-length: content-length,
                creation-height: block-height,
                resource-category: resource-category,
                metadata-labels: metadata-labels
            }
        )

        ;; Initialize access permissions for resource creator
        (map-insert resource-access-matrix
            {resource-index: next-resource-index, authorized-viewer: tx-sender}
            {access-enabled: true}
        )

        ;; Update global resource counter and return new identifier
        (var-set total-resource-count next-resource-index)
        (ok next-resource-index)
    )
)

;; Function for permanent removal of resources from quantum vault
(define-public (purge-quantum-resource (resource-index uint))
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Validate resource existence and ownership
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Execute complete resource removal
        (map-delete quantum-vault-registry {resource-index: resource-index})
        (map-delete resource-access-matrix {resource-index: resource-index, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Custodian transfer function for resource ownership changes
(define-public (transfer-custodian-rights (resource-index uint) (designated-successor principal))
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Validate transfer prerequisites
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Execute custodian transfer
        (map-set quantum-vault-registry
            {resource-index: resource-index}
            (merge resource-record {current-custodian: designated-successor})
        )
        (ok true)
    )
)

;; Resource metadata and properties modification function
(define-public (modify-resource-properties 
        (resource-index uint) 
        (updated-display-name (string-ascii 64)) 
        (updated-content-length uint) 
        (updated-category (string-ascii 32)) 
        (updated-labels (list 8 (string-ascii 24)))
    )
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Validate modification authority and input parameters
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (and (> (len updated-display-name) u0) (< (len updated-display-name) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> updated-content-length u0) (< updated-content-length u10000)) ERR-INVALID-SIZE-PARAMETER)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-batch updated-labels) ERR-INVALID-IDENTIFIER)

        ;; Apply modifications to resource record
        (map-set quantum-vault-registry
            {resource-index: resource-index}
            (merge resource-record {
                display-name: updated-display-name,
                content-length: updated-content-length,
                resource-category: updated-category,
                metadata-labels: updated-labels
            })
        )
        (ok true)
    )
)

;; Function for adding resources to personal collections
(define-public (integrate-into-personal-collection 
        (collection-index uint)
        (target-resource uint)
    )
    (let
        ((collection-record (unwrap! (map-get? personal-collections {collection-owner: tx-sender, collection-index: collection-index}) ERR-RESOURCE-NOT-LOCATED))
         (resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: target-resource}) ERR-RESOURCE-NOT-LOCATED))
         (access-status (default-to {access-enabled: false} (map-get? resource-access-matrix {resource-index: target-resource, authorized-viewer: tx-sender}))))

        ;; Validate collection and resource access requirements
        (asserts! (validate-resource-existence target-resource) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-custodian resource-record) tx-sender)
                    (get access-enabled access-status)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)

        ;; Prevent duplicate entries in collection
        (asserts! (is-none (map-get? collection-resource-mappings {collection-curator: tx-sender, collection-index: collection-index, resource-index: target-resource})) 
                 ERR-ENTRY-ALREADY-EXISTS)

        (ok true)
    )
)

;; Access authorization function for resource sharing
(define-public (authorize-resource-access 
        (resource-index uint)
        (access-recipient principal)
    )
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Validate authorization prerequisites
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (not (is-eq tx-sender access-recipient)) ERR-INVALID-IDENTIFIER)

        ;; Prevent duplicate authorization entries
        (asserts! (is-none (map-get? resource-access-matrix {resource-index: resource-index, authorized-viewer: access-recipient})) 
                 ERR-ENTRY-ALREADY-EXISTS)

        ;; Grant access permissions
        (map-insert resource-access-matrix
            {resource-index: resource-index, authorized-viewer: access-recipient}
            {access-enabled: true}
        )

        ;; Document authorization in audit trail
        (map-insert access-audit-trail
            {resource-index: resource-index, permission-grantor: tx-sender, access-recipient: access-recipient}
            {
                authorization-height: block-height,
                revocation-height: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Access revocation function for removing previously granted permissions
(define-public (revoke-resource-access 
        (resource-index uint)
        (target-recipient principal)
    )
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED))
         (audit-record (unwrap! (map-get? access-audit-trail {resource-index: resource-index, permission-grantor: tx-sender, access-recipient: target-recipient}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Validate revocation authority and active access status
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (get currently-active audit-record) ERR-UNAUTHORIZED-ACCESS)

        (ok true)
    )
)

;; Community assessment submission function for resource evaluation
(define-public (submit-community-assessment 
        (resource-index uint)
        (quality-rating uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((resource-record (unwrap! (map-get? quantum-vault-registry {resource-index: resource-index}) ERR-RESOURCE-NOT-LOCATED))
         (access-status (default-to {access-enabled: false} (map-get? resource-access-matrix {resource-index: resource-index, authorized-viewer: tx-sender})))
         (previous-assessment (map-get? community-assessments {resource-index: resource-index, evaluator: tx-sender})))

        ;; Validate assessment prerequisites and parameters
        (asserts! (validate-resource-existence resource-index) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-custodian resource-record) tx-sender)
                    (get access-enabled access-status)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)
        (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR-INVALID-IDENTIFIER)

        ;; Validate commentary length constraints if provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER)
            true
        )

        ;; Process assessment submission or update
        (if (is-some previous-assessment)
            ;; Update existing assessment
            (map-set community-assessments
                {resource-index: resource-index, evaluator: tx-sender}
                {
                    quality-score: quality-rating,
                    written-commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-height: (get initial-evaluation-height (unwrap! previous-assessment ERR-RESOURCE-NOT-LOCATED))
                }
            )
            ;; Create new assessment entry
            (map-insert community-assessments
                {resource-index: resource-index, evaluator: tx-sender}
                {
                    quality-score: quality-rating,
                    written-commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-height: block-height
                }
            )
        )

        ;; Update aggregated assessment statistics
        (match (map-get? assessment-statistics {resource-index: resource-index})
            existing-stats (map-set assessment-statistics
                {resource-index: resource-index}
                (merge existing-stats {
                    total-evaluations: (if (is-some previous-assessment) 
                                          (get total-evaluations existing-stats) 
                                          (+ (get total-evaluations existing-stats) u1)),
                    last-assessment-height: block-height
                })
            )
            (map-insert assessment-statistics
                {resource-index: resource-index}
                {
                    total-evaluations: u1,
                    last-assessment-height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Collaborative workspace creation function with batch resource integration
(define-public (establish-collaborative-workspace
        (workspace-identifier (string-ascii 64))
        (project-overview (string-ascii 256))
        (thematic-classification (string-ascii 32))
        (founding-resources (list 20 uint))
        (enable-external-collaboration bool)
    )
    (let
        ((next-workspace-index (+ (var-get active-collection-count) u1))
         (verified-resources (filter validate-resource-existence founding-resources)))

        ;; Validate workspace parameters
        (asserts! (and (> (len workspace-identifier) u0) (< (len workspace-identifier) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len project-overview) u0) (< (len project-overview) u257)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len thematic-classification) u0) (< (len thematic-classification) u33)) ERR-INVALID-IDENTIFIER)

        ;; Register workspace founder as primary member
        (map-insert workspace-member-registry
            {workspace-index: next-workspace-index, member-address: tx-sender}
            {
                membership-active: true,
                joining-height: block-height,
                founder-status: true
            }
        )

        ;; Process batch resource integration into workspace
        (map process-workspace-resource-addition (map prepare-resource-reference verified-resources))

        ;; Update global workspace counter
        (var-set active-collection-count next-workspace-index)

        (ok next-workspace-index)
    )
)

