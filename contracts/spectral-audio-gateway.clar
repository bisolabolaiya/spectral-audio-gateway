

;; Spectral-Audio-Gateway: An Advanced Distributed Audio Content Management Protocol
;; 
;; This protocol enables decentralized audio content curation and rights management
;; Participants can archive sonic artifacts, delegate ownership privileges, and organize thematic collections
;; Implemented using Clarity for maximum security and transparency in digital audio ecosystems

;; ------------------------------------------------------------
;; System Error Response Definitions
;; ------------------------------------------------------------
(define-constant RESPONSE-CONTENT-ABSENT (err u301))
(define-constant RESPONSE-CONTENT-DUPLICATE (err u302))
(define-constant RESPONSE-IDENTIFIER-MALFORMED (err u303))
(define-constant RESPONSE-DURATION-INVALID (err u304))
(define-constant RESPONSE-AUTHORIZATION-DENIED (err u305))
(define-constant RESPONSE-ACCESS-BLOCKED (err u306))
(define-constant RESPONSE-SUPERVISOR-ONLY (err u307))
(define-constant RESPONSE-ACTION-PROHIBITED (err u308))
(define-constant SYSTEM-SUPERVISOR tx-sender)

;; ------------------------------------------------------------
;; Global State Tracking Variables  
;; ------------------------------------------------------------
(define-data-var total-archived-artifacts uint u0)
(define-data-var total-curator-groups uint u0)

;; ------------------------------------------------------------
;; Primary Data Architecture Mappings
;; ------------------------------------------------------------

;; Central artifact storage with comprehensive metadata
(define-map sonic-artifact-vault
    {artifact-key: uint}
    {
        title-designation: (string-ascii 64),
        creator-attribution: (string-ascii 32),
        ownership-principal: principal,
        duration-in-seconds: uint,
        archive-block-height: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Personal curation workspace organization
(define-map curator-workspace-registry
    {workspace-owner: principal, workspace-index: uint}
    {
        workspace-label: (string-ascii 64),
        workspace-overview: (string-ascii 128),
        establishment-block: uint,
        last-modified-block: uint,
        contained-artifacts: uint,
        public-visibility: bool
    }
)

;; Individual workspace artifact inclusion tracking
(define-map workspace-artifact-entries
    {workspace-owner: principal, workspace-index: uint, artifact-key: uint}
    {
        inclusion-block-height: uint,
        ordering-sequence: uint
    }
)

;; User workspace counter management
(define-map workspace-counter-ledger
    {workspace-owner: principal}
    {most-recent-workspace: uint}
)

;; Artifact access authorization registry
(define-map listening-authorization-matrix
    {target-artifact: uint, authorized-listener: principal}
    {authorization-status: bool}
)

;; Authorization transaction history tracking
(define-map authorization-audit-trail
    {target-artifact: uint, granting-authority: principal, authorized-party: principal}
    {
        authorization-block: uint,
        revocation-block: uint,
        current-status: bool
    }
)

;; Community feedback and rating system
(define-map community-evaluation-records
    {target-artifact: uint, evaluating-participant: principal}
    {
        numeric-rating: uint,
        textual-review: (optional (string-ascii 256)),
        evaluation-block: uint,
        initial-review-block: uint
    }
)

;; Aggregated community metrics
(define-map artifact-rating-summary
    {target-artifact: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation: uint
    }
)

;; Collaborative curator group management
(define-map collaborative-curator-groups
    {group-identifier: uint}
    {
        group-designation: (string-ascii 64),
        group-mission: (string-ascii 256),
        founding-principal: principal,
        thematic-focus: (string-ascii 32),
        founding-block: uint,
        modification-block: uint,
        included-artifacts: uint,
        collaboration-enabled: bool
    }
)

;; Group membership and participation tracking
(define-map group-participation-ledger
    {group-identifier: uint, participant-principal: principal}
    {
        participation-active: bool,
        membership-block: uint,
        founding-member: bool
    }
)

;; Group artifact contribution tracking
(define-map group-artifact-contributions
    {group-identifier: uint, artifact-key: uint}
    {
        contributing-participant: principal,
        contribution-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Utility Functions
;; ------------------------------------------------------------

;; Confirms artifact presence in vault registry
(define-private (verify-artifact-presence (artifact-identifier uint))
    (is-some (map-get? sonic-artifact-vault {artifact-key: artifact-identifier}))
)

;; Validates ownership authority for artifact modifications
(define-private (confirm-ownership-authority (artifact-identifier uint) (requesting-principal principal))
    (match (map-get? sonic-artifact-vault {artifact-key: artifact-identifier})
        artifact-record (is-eq (get ownership-principal artifact-record) requesting-principal)
        false
    )
)

;; Extracts artifact duration from registry
(define-private (extract-artifact-duration (artifact-identifier uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? sonic-artifact-vault {artifact-key: artifact-identifier})
        )
    )
)

;; Validates individual metadata tag specifications
(define-private (validate-metadata-tag (tag-element (string-ascii 24)))
    (and 
        (> (len tag-element) u0)
        (< (len tag-element) u25)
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

;; Retrieves current workspace counter for participant
(define-private (fetch-current-workspace-counter (participant principal))
    (get most-recent-workspace (default-to {most-recent-workspace: u0} 
        (map-get? workspace-counter-ledger {workspace-owner: participant})))
)

;; Prepares artifact data for batch processing operations
(define-private (format-artifact-for-processing (artifact-identifier uint))
    {artifact-key: artifact-identifier}
)

;; Integrates artifact into collaborative group during batch operations
(define-private (execute-group-artifact-integration (artifact-data {artifact-key: uint}))
    (let
        ((target-artifact (get artifact-key artifact-data)))
        (and 
            (verify-artifact-presence target-artifact)
            (map-insert group-artifact-contributions
                {group-identifier: (var-get total-curator-groups), artifact-key: target-artifact}
                {
                    contributing-participant: tx-sender,
                    contribution-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Core Public Interface Functions
;; ------------------------------------------------------------

;; Archives new sonic artifact in the quantum resonance vault
(define-public (archive-sonic-artifact 
        (artifact-title (string-ascii 64))
        (creator-name (string-ascii 32))
        (playback-duration uint)
        (genre-category (string-ascii 32))
        (descriptive-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((next-artifact-id (+ (var-get total-archived-artifacts) u1)))

        ;; Comprehensive input validation
        (asserts! (and (> (len artifact-title) u0) (< (len artifact-title) u65)) RESPONSE-IDENTIFIER-MALFORMED)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) RESPONSE-IDENTIFIER-MALFORMED)
        (asserts! (and (> playback-duration u0) (< playback-duration u10000)) RESPONSE-DURATION-INVALID)
        (asserts! (and (> (len genre-category) u0) (< (len genre-category) u33)) RESPONSE-IDENTIFIER-MALFORMED)
        (asserts! (validate-metadata-collection descriptive-metadata) RESPONSE-IDENTIFIER-MALFORMED)

        ;; Register artifact in primary vault
        (map-insert sonic-artifact-vault
            {artifact-key: next-artifact-id}
            {
                title-designation: artifact-title,
                creator-attribution: creator-name,
                ownership-principal: tx-sender,
                duration-in-seconds: playback-duration,
                archive-block-height: block-height,
                genre-classification: genre-category,
                metadata-tags: descriptive-metadata
            }
        )

        ;; Establish default listening authorization for creator
        (map-insert listening-authorization-matrix
            {target-artifact: next-artifact-id, authorized-listener: tx-sender}
            {authorization-status: true}
        )

        ;; Increment global artifact counter
        (var-set total-archived-artifacts next-artifact-id)
        (ok next-artifact-id)
    )
)

;; Removes artifact from quantum resonance vault permanently
(define-public (remove-archived-artifact (artifact-identifier uint))
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: artifact-identifier}) RESPONSE-CONTENT-ABSENT)))

        ;; Authorization verification
        (asserts! (verify-artifact-presence artifact-identifier) RESPONSE-CONTENT-ABSENT)
        (asserts! (is-eq (get ownership-principal artifact-record) tx-sender) RESPONSE-AUTHORIZATION-DENIED)

        ;; Execute removal operations
        (map-delete sonic-artifact-vault {artifact-key: artifact-identifier})
        (map-delete listening-authorization-matrix {target-artifact: artifact-identifier, authorized-listener: tx-sender})
        (ok true)
    )
)

;; Delegates artifact ownership to designated successor
(define-public (delegate-artifact-ownership (artifact-identifier uint) (successor-principal principal))
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: artifact-identifier}) RESPONSE-CONTENT-ABSENT)))

        ;; Authorization and existence verification
        (asserts! (verify-artifact-presence artifact-identifier) RESPONSE-CONTENT-ABSENT)
        (asserts! (is-eq (get ownership-principal artifact-record) tx-sender) RESPONSE-AUTHORIZATION-DENIED)

        ;; Execute ownership transfer
        (map-set sonic-artifact-vault
            {artifact-key: artifact-identifier}
            (merge artifact-record {ownership-principal: successor-principal})
        )
        (ok true)
    )
)

;; Modifies existing artifact specifications and metadata
(define-public (modify-artifact-specifications 
        (artifact-identifier uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: artifact-identifier}) RESPONSE-CONTENT-ABSENT)))

        ;; Authorization and validation checks
        (asserts! (verify-artifact-presence artifact-identifier) RESPONSE-CONTENT-ABSENT)
        (asserts! (is-eq (get ownership-principal artifact-record) tx-sender) RESPONSE-AUTHORIZATION-DENIED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) RESPONSE-IDENTIFIER-MALFORMED)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) RESPONSE-DURATION-INVALID)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) RESPONSE-IDENTIFIER-MALFORMED)
        (asserts! (validate-metadata-collection updated-metadata) RESPONSE-IDENTIFIER-MALFORMED)

        ;; Apply modifications to artifact record
        (map-set sonic-artifact-vault
            {artifact-key: artifact-identifier}
            (merge artifact-record {
                title-designation: updated-title,
                duration-in-seconds: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-metadata
            })
        )
        (ok true)
    )
)

;; Incorporates artifact into designated workspace collection
(define-public (incorporate-workspace-artifact 
        (workspace-index uint)
        (target-artifact uint)
    )
    (let
        ((workspace-record (unwrap! (map-get? curator-workspace-registry {workspace-owner: tx-sender, workspace-index: workspace-index}) RESPONSE-CONTENT-ABSENT))
         (artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: target-artifact}) RESPONSE-CONTENT-ABSENT))
         (access-authorization (default-to {authorization-status: false} (map-get? listening-authorization-matrix {target-artifact: target-artifact, authorized-listener: tx-sender}))))

        ;; Comprehensive validation sequence
        (asserts! (verify-artifact-presence target-artifact) RESPONSE-CONTENT-ABSENT)
        (asserts! (or 
                    (is-eq (get ownership-principal artifact-record) tx-sender)
                    (get authorization-status access-authorization)
                  ) 
                RESPONSE-ACCESS-BLOCKED)

        ;; Prevent duplicate workspace entries
        (asserts! (is-none (map-get? workspace-artifact-entries {workspace-owner: tx-sender, workspace-index: workspace-index, artifact-key: target-artifact})) 
                 RESPONSE-CONTENT-DUPLICATE)
        (ok true)
    )
)

;; Authorizes listening privileges for designated participants
(define-public (authorize-artifact-access 
        (target-artifact uint)
        (designated-listener principal)
    )
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: target-artifact}) RESPONSE-CONTENT-ABSENT)))

        ;; Authorization and validation protocols
        (asserts! (verify-artifact-presence target-artifact) RESPONSE-CONTENT-ABSENT)
        (asserts! (is-eq (get ownership-principal artifact-record) tx-sender) RESPONSE-AUTHORIZATION-DENIED)
        (asserts! (not (is-eq tx-sender designated-listener)) RESPONSE-IDENTIFIER-MALFORMED)

        ;; Prevent duplicate authorization entries
        (asserts! (is-none (map-get? listening-authorization-matrix {target-artifact: target-artifact, authorized-listener: designated-listener})) 
                 RESPONSE-CONTENT-DUPLICATE)

        ;; Execute authorization grant
        (map-insert listening-authorization-matrix
            {target-artifact: target-artifact, authorized-listener: designated-listener}
            {authorization-status: true}
        )

        ;; Document authorization in audit trail
        (map-insert authorization-audit-trail
            {target-artifact: target-artifact, granting-authority: tx-sender, authorized-party: designated-listener}
            {
                authorization-block: block-height,
                revocation-block: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted listening authorization
(define-public (revoke-artifact-authorization 
        (target-artifact uint)
        (target-listener principal)
    )
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: target-artifact}) RESPONSE-CONTENT-ABSENT))
         (authorization-record (unwrap! (map-get? authorization-audit-trail {target-artifact: target-artifact, granting-authority: tx-sender, authorized-party: target-listener}) RESPONSE-CONTENT-ABSENT)))

        ;; Authorization and status verification
        (asserts! (verify-artifact-presence target-artifact) RESPONSE-CONTENT-ABSENT)
        (asserts! (is-eq (get ownership-principal artifact-record) tx-sender) RESPONSE-AUTHORIZATION-DENIED)
        (asserts! (get current-status authorization-record) RESPONSE-ACCESS-BLOCKED)

        (ok true)
    )
)

;; Registers community evaluation and feedback for artifacts
(define-public (register-community-evaluation 
        (target-artifact uint)
        (numerical-score uint)
        (optional-commentary (optional (string-ascii 256)))
    )
    (let
        ((artifact-record (unwrap! (map-get? sonic-artifact-vault {artifact-key: target-artifact}) RESPONSE-CONTENT-ABSENT))
         (access-authorization (default-to {authorization-status: false} (map-get? listening-authorization-matrix {target-artifact: target-artifact, authorized-listener: tx-sender})))
         (previous-evaluation (map-get? community-evaluation-records {target-artifact: target-artifact, evaluating-participant: tx-sender})))

        ;; Validation and authorization sequence
        (asserts! (verify-artifact-presence target-artifact) RESPONSE-CONTENT-ABSENT)
        (asserts! (or 
                    (is-eq (get ownership-principal artifact-record) tx-sender)
                    (get authorization-status access-authorization)
                  ) 
                RESPONSE-ACCESS-BLOCKED)
        (asserts! (and (>= numerical-score u1) (<= numerical-score u5)) RESPONSE-IDENTIFIER-MALFORMED)

        ;; Commentary length validation when provided
        (if (is-some optional-commentary)
            (asserts! (and 
                        (> (len (default-to "" optional-commentary)) u0) 
                        (< (len (default-to "" optional-commentary)) u257)
                      ) 
                    RESPONSE-IDENTIFIER-MALFORMED)
            true
        )

        ;; Process evaluation registration or update
        (if (is-some previous-evaluation)
            ;; Update existing evaluation record
            (map-set community-evaluation-records
                {target-artifact: target-artifact, evaluating-participant: tx-sender}
                {
                    numeric-rating: numerical-score,
                    textual-review: optional-commentary,
                    evaluation-block: block-height,
                    initial-review-block: (get initial-review-block (unwrap! previous-evaluation RESPONSE-CONTENT-ABSENT))
                }
            )
            ;; Create new evaluation record
            (map-insert community-evaluation-records
                {target-artifact: target-artifact, evaluating-participant: tx-sender}
                {
                    numeric-rating: numerical-score,
                    textual-review: optional-commentary,
                    evaluation-block: block-height,
                    initial-review-block: block-height
                }
            )
        )

        ;; Update aggregated statistics tracking
        (match (map-get? artifact-rating-summary {target-artifact: target-artifact})
            existing-summary (map-set artifact-rating-summary
                {target-artifact: target-artifact}
                (merge existing-summary {
                    total-evaluations: (if (is-some previous-evaluation) 
                                      (get total-evaluations existing-summary) 
                                      (+ (get total-evaluations existing-summary) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert artifact-rating-summary
                {target-artifact: target-artifact}
                {
                    total-evaluations: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Public Query Interface Functions  
;; ------------------------------------------------------------

;; Retrieves comprehensive artifact details from vault
(define-read-only (fetch-artifact-details (artifact-identifier uint))
    (map-get? sonic-artifact-vault {artifact-key: artifact-identifier})
)

;; Queries current authorization status for specific artifact
(define-read-only (query-authorization-status (target-artifact uint) (querying-principal principal))
    (default-to {authorization-status: false} 
        (map-get? listening-authorization-matrix {target-artifact: target-artifact, authorized-listener: querying-principal}))
)

;; Retrieves workspace configuration and metadata
(define-read-only (fetch-workspace-configuration (workspace-owner principal) (workspace-index uint))
    (map-get? curator-workspace-registry {workspace-owner: workspace-owner, workspace-index: workspace-index})
)

;; Queries community evaluation data for artifacts
(define-read-only (fetch-community-evaluation (target-artifact uint) (evaluating-participant principal))
    (map-get? community-evaluation-records {target-artifact: target-artifact, evaluating-participant: evaluating-participant})
)

;; Retrieves aggregated rating statistics
(define-read-only (fetch-rating-statistics (target-artifact uint))
    (map-get? artifact-rating-summary {target-artifact: target-artifact})
)

;; Queries collaborative group information
(define-read-only (fetch-group-information (group-identifier uint))
    (map-get? collaborative-curator-groups {group-identifier: group-identifier})
)

;; Retrieves participant membership status in groups
(define-read-only (query-group-membership (group-identifier uint) (participant-principal principal))
    (map-get? group-participation-ledger {group-identifier: group-identifier, participant-principal: participant-principal})
)

;; Fetches current system-wide statistics
(define-read-only (fetch-system-statistics)
    {
        total-artifacts: (var-get total-archived-artifacts),
        total-groups: (var-get total-curator-groups),
        system-supervisor: SYSTEM-SUPERVISOR
    }
)

