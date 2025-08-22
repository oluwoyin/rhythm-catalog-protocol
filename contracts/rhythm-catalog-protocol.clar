;; rhythm-catalog-protocol
;;
;; Distributed sonic artifact preservation and management infrastructure
;; Facilitates immutable cataloging of digital sound specimens with
;; granular ownership controls and collaborative curation mechanisms

;; Protocol administrator identity established at deployment
(define-constant VAULT-OVERSEER tx-sender)

;; Error response definitions for operational feedback
(define-constant ERR-SPECIMEN-MISSING (err u301))
(define-constant ERR-SPECIMEN-DUPLICATE (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))  
(define-constant ERR-INVALID-DURATION (err u304))
(define-constant ERR-UNAUTHORIZED-ACTION (err u305))
(define-constant ERR-ACCESS-FORBIDDEN (err u306))
(define-constant ERR-OVERSEER-RESTRICTED (err u307))
(define-constant ERR-PROHIBITED-OPERATION (err u308))

;; Global specimen counter for unique identification
(define-data-var total-specimens-registered uint u0)

;; Global anthology counter for compilation tracking  
(define-data-var total-anthologies-created uint u0)

;; Core specimen metadata repository
(define-map sonic-specimens
    {specimen-key: uint}
    {
        specimen-label: (string-ascii 64),
        originator-name: (string-ascii 32),
        current-guardian: principal,
        duration-ticks: uint,
        inception-height: uint,
        classification-tag: (string-ascii 32),
        attribute-markers: (list 8 (string-ascii 24))
    }
)

;; Permission matrix for specimen access control
(define-map specimen-permissions
    {specimen-key: uint, accessor: principal}
    {permitted: bool}
)

;; Individual curator portfolio tracking
(define-map curator-portfolios
    {curator: principal}
    {most-recent-portfolio: uint}
)

;; Portfolio metadata storage
(define-map portfolio-definitions
    {owner: principal, portfolio-index: uint}
    {
        portfolio-name: (string-ascii 64),
        portfolio-summary: (string-ascii 128),
        birth-timestamp: uint,
        last-modified: uint,
        contained-specimens: uint,
        open-visibility: bool
    }
)

;; Portfolio contents mapping
(define-map portfolio-specimens
    {portfolio-owner: principal, portfolio-index: uint, specimen-key: uint}
    {
        inclusion-timestamp: uint,
        ordering-position: uint
    }
)

;; Historical permission grants ledger
(define-map permission-chronicle
    {specimen-key: uint, grantor: principal, grantee: principal}
    {
        grant-height: uint,
        revoke-height: uint,
        status-active: bool
    }
)

;; Community assessment storage
(define-map specimen-assessments
    {specimen-key: uint, assessor: principal}
    {
        rating-value: uint,
        written-review: (optional (string-ascii 256)),
        last-updated: uint,
        first-submitted: uint
    }
)

;; Assessment statistics aggregation
(define-map assessment-summaries
    {specimen-key: uint}
    {
        total-assessments: uint,
        newest-assessment-height: uint
    }
)

;; Thematic anthology definitions
(define-map sonic-anthologies
    {anthology-identifier: uint}
    {
        anthology-title: (string-ascii 64),
        anthology-description: (string-ascii 256),
        primary-curator: principal,
        thematic-focus: (string-ascii 32),
        birth-height: uint,
        modification-height: uint,
        specimen-count: uint,
        contributor-friendly: bool
    }
)

;; Anthology collaboration mapping
(define-map anthology-collaborators
    {anthology-identifier: uint, collaborator: principal}
    {
        collaboration-status: bool,
        join-timestamp: uint,
        curator-privileges: bool
    }
)

;; Anthology specimen inventory
(define-map anthology-inventory
    {anthology-identifier: uint, specimen-key: uint}
    {
        contributor: principal,
        inclusion-height: uint
    }
)

;; Validate specimen existence in vault
(define-private (specimen-exists-check (specimen-key uint))
    (is-some (map-get? sonic-specimens {specimen-key: specimen-key}))
)

;; Verify guardian status for specimen
(define-private (guardian-verification (specimen-key uint) (candidate principal))
    (match (map-get? sonic-specimens {specimen-key: specimen-key})
        specimen-data (is-eq (get current-guardian specimen-data) candidate)
        false
    )
)

;; Extract specimen duration information
(define-private (extract-duration (specimen-key uint))
    (default-to u0 
        (get duration-ticks 
            (map-get? sonic-specimens {specimen-key: specimen-key})
        )
    )
)

;; Validate individual attribute marker
(define-private (marker-validation (marker (string-ascii 24)))
    (and 
        (> (len marker) u0)
        (< (len marker) u25)
    )
)

;; Validate complete marker collection
(define-private (marker-collection-validation (markers (list 8 (string-ascii 24))))
    (and
        (> (len markers) u0)
        (<= (len markers) u8)
        (is-eq (len (filter marker-validation markers)) (len markers))
    )
)

;; Retrieve curator's latest portfolio identifier
(define-private (fetch-latest-portfolio (curator principal))
    (get most-recent-portfolio (default-to {most-recent-portfolio: u0} 
        (map-get? curator-portfolios {curator: curator})))
)

;; Specimen identifier wrapping utility
(define-private (specimen-wrapper (specimen-key uint))
    {specimen-key: specimen-key}
)

;; Anthology inclusion processor
(define-private (anthology-inclusion-processor (specimen-data {specimen-key: uint}))
    (let
        ((specimen-key (get specimen-key specimen-data)))
        (and 
            (specimen-exists-check specimen-key)
            (map-insert anthology-inventory
                {anthology-identifier: (var-get total-anthologies-created), specimen-key: specimen-key}
                {
                    contributor: tx-sender,
                    inclusion-height: block-height
                }
            )
        )
    )
)

;; Primary specimen registration interface
(define-public (register-sonic-specimen 
        (specimen-label (string-ascii 64))
        (originator-name (string-ascii 32))
        (duration-ticks uint)
        (classification-tag (string-ascii 32))
        (attribute-markers (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-specimen-id (+ (var-get total-specimens-registered) u1)))

        (asserts! (and (> (len specimen-label) u0) (< (len specimen-label) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len originator-name) u0) (< (len originator-name) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> duration-ticks u0) (< duration-ticks u10000)) ERR-INVALID-DURATION)
        (asserts! (and (> (len classification-tag) u0) (< (len classification-tag) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (marker-collection-validation attribute-markers) ERR-INVALID-IDENTIFIER)

        (map-insert sonic-specimens
            {specimen-key: fresh-specimen-id}
            {
                specimen-label: specimen-label,
                originator-name: originator-name,
                current-guardian: tx-sender,
                duration-ticks: duration-ticks,
                inception-height: block-height,
                classification-tag: classification-tag,
                attribute-markers: attribute-markers
            }
        )

        (map-insert specimen-permissions
            {specimen-key: fresh-specimen-id, accessor: tx-sender}
            {permitted: true}
        )

        (var-set total-specimens-registered fresh-specimen-id)
        (ok fresh-specimen-id)
    )
)

;; Specimen removal from vault
(define-public (remove-sonic-specimen (specimen-key uint))
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING)))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (is-eq (get current-guardian specimen-data) tx-sender) ERR-UNAUTHORIZED-ACTION)

        (map-delete sonic-specimens {specimen-key: specimen-key})
        (map-delete specimen-permissions {specimen-key: specimen-key, accessor: tx-sender})
        (ok true)
    )
)

;; Guardian transfer mechanism
(define-public (transfer-specimen-guardianship (specimen-key uint) (successor-guardian principal))
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING)))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (is-eq (get current-guardian specimen-data) tx-sender) ERR-UNAUTHORIZED-ACTION)

        (map-set sonic-specimens
            {specimen-key: specimen-key}
            (merge specimen-data {current-guardian: successor-guardian})
        )
        (ok true)
    )
)

;; Specimen metadata modification system
(define-public (modify-specimen-attributes 
        (specimen-key uint) 
        (revised-label (string-ascii 64)) 
        (revised-duration uint) 
        (revised-classification (string-ascii 32)) 
        (revised-markers (list 8 (string-ascii 24)))
    )
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING)))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (is-eq (get current-guardian specimen-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
        (asserts! (and (> (len revised-label) u0) (< (len revised-label) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> revised-duration u0) (< revised-duration u10000)) ERR-INVALID-DURATION)
        (asserts! (and (> (len revised-classification) u0) (< (len revised-classification) u33)) ERR-INVALID-IDENTIFIER)
        (asserts! (marker-collection-validation revised-markers) ERR-INVALID-IDENTIFIER)

        (map-set sonic-specimens
            {specimen-key: specimen-key}
            (merge specimen-data {
                specimen-label: revised-label,
                duration-ticks: revised-duration,
                classification-tag: revised-classification,
                attribute-markers: revised-markers
            })
        )
        (ok true)
    )
)

;; Portfolio specimen integration
(define-public (integrate-specimen-to-portfolio 
        (portfolio-index uint)
        (specimen-key uint)
    )
    (let
        ((portfolio-data (unwrap! (map-get? portfolio-definitions {owner: tx-sender, portfolio-index: portfolio-index}) ERR-SPECIMEN-MISSING))
         (specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING))
         (accessor-permissions (default-to {permitted: false} (map-get? specimen-permissions {specimen-key: specimen-key, accessor: tx-sender}))))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian specimen-data) tx-sender)
                    (get permitted accessor-permissions)
                  ) 
                ERR-ACCESS-FORBIDDEN)

        (asserts! (is-none (map-get? portfolio-specimens {portfolio-owner: tx-sender, portfolio-index: portfolio-index, specimen-key: specimen-key})) 
                 ERR-SPECIMEN-DUPLICATE)

        (ok true)
    )
)

;; Access permission granting mechanism
(define-public (bestow-specimen-access 
        (specimen-key uint)
        (beneficiary principal)
    )
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING)))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (is-eq (get current-guardian specimen-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
        (asserts! (not (is-eq tx-sender beneficiary)) ERR-INVALID-IDENTIFIER)

        (asserts! (is-none (map-get? specimen-permissions {specimen-key: specimen-key, accessor: beneficiary})) 
                 ERR-SPECIMEN-DUPLICATE)

        (map-insert specimen-permissions
            {specimen-key: specimen-key, accessor: beneficiary}
            {permitted: true}
        )

        (map-insert permission-chronicle
            {specimen-key: specimen-key, grantor: tx-sender, grantee: beneficiary}
            {
                grant-height: block-height,
                revoke-height: u0,
                status-active: true
            }
        )

        (ok true)
    )
)

;; Access permission revocation system
(define-public (revoke-specimen-access 
        (specimen-key uint)
        (beneficiary principal)
    )
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING))
         (permission-record (unwrap! (map-get? permission-chronicle {specimen-key: specimen-key, grantor: tx-sender, grantee: beneficiary}) ERR-SPECIMEN-MISSING)))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (is-eq (get current-guardian specimen-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
        (asserts! (get status-active permission-record) ERR-ACCESS-FORBIDDEN)

        (ok true)
    )
)

;; Community assessment submission portal
(define-public (submit-specimen-assessment 
        (specimen-key uint)
        (rating-value uint)
        (written-review (optional (string-ascii 256)))
    )
    (let
        ((specimen-data (unwrap! (map-get? sonic-specimens {specimen-key: specimen-key}) ERR-SPECIMEN-MISSING))
         (accessor-permissions (default-to {permitted: false} (map-get? specimen-permissions {specimen-key: specimen-key, accessor: tx-sender})))
         (prior-assessment (map-get? specimen-assessments {specimen-key: specimen-key, assessor: tx-sender})))

        (asserts! (specimen-exists-check specimen-key) ERR-SPECIMEN-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian specimen-data) tx-sender)
                    (get permitted accessor-permissions)
                  ) 
                ERR-ACCESS-FORBIDDEN)
        (asserts! (and (>= rating-value u1) (<= rating-value u5)) ERR-INVALID-IDENTIFIER)

        (if (is-some written-review)
            (asserts! (and 
                        (> (len (default-to "" written-review)) u0) 
                        (< (len (default-to "" written-review)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER)
            true
        )

        (if (is-some prior-assessment)
            (map-set specimen-assessments
                {specimen-key: specimen-key, assessor: tx-sender}
                {
                    rating-value: rating-value,
                    written-review: written-review,
                    last-updated: block-height,
                    first-submitted: (get first-submitted (unwrap! prior-assessment ERR-SPECIMEN-MISSING))
                }
            )
            (map-insert specimen-assessments
                {specimen-key: specimen-key, assessor: tx-sender}
                {
                    rating-value: rating-value,
                    written-review: written-review,
                    last-updated: block-height,
                    first-submitted: block-height
                }
            )
        )

        (match (map-get? assessment-summaries {specimen-key: specimen-key})
            current-summary (map-set assessment-summaries
                {specimen-key: specimen-key}
                (merge current-summary {
                    total-assessments: (if (is-some prior-assessment) 
                                      (get total-assessments current-summary) 
                                      (+ (get total-assessments current-summary) u1)),
                    newest-assessment-height: block-height
                })
            )
            (map-insert assessment-summaries
                {specimen-key: specimen-key}
                {
                    total-assessments: u1,
                    newest-assessment-height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Thematic anthology creation framework
(define-public (construct-sonic-anthology
        (anthology-title (string-ascii 64))
        (anthology-description (string-ascii 256))
        (thematic-focus (string-ascii 32))
        (founding-specimens (list 20 uint))
        (contributor-friendly bool)
    )
    (let
        ((fresh-anthology-id (+ (var-get total-anthologies-created) u1))
         (validated-specimens (filter specimen-exists-check founding-specimens)))

        (asserts! (and (> (len anthology-title) u0) (< (len anthology-title) u65)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len anthology-description) u0) (< (len anthology-description) u257)) ERR-INVALID-IDENTIFIER)
        (asserts! (and (> (len thematic-focus) u0) (< (len thematic-focus) u33)) ERR-INVALID-IDENTIFIER)

        (map-insert anthology-collaborators
            {anthology-identifier: fresh-anthology-id, collaborator: tx-sender}
            {
                collaboration-status: true,
                join-timestamp: block-height,
                curator-privileges: true
            }
        )

        (map anthology-inclusion-processor (map specimen-wrapper validated-specimens))

        (var-set total-anthologies-created fresh-anthology-id)

        (ok fresh-anthology-id)
    )
)

