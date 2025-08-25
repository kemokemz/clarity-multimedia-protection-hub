;; multimedia-protection-hub
;; Contract Administrator Configuration
(define-constant SYSTEM-MASTER-ADMIN tx-sender)

;; System Error Response Definitions
(define-constant ERROR-ITEM-NOT-EXISTS (err u301))
(define-constant ERROR-DUPLICATE-ENTRY (err u302))
(define-constant ERROR-TEXT-LENGTH-INVALID (err u303))
(define-constant ERROR-NUMERIC-BOUNDS-EXCEEDED (err u304))
(define-constant ERROR-UNAUTHORIZED-USER (err u305))
(define-constant ERROR-PERMISSION-DENIED (err u306))
(define-constant ERROR-ADMIN-ONLY-FUNCTION (err u307))
(define-constant ERROR-OPERATION-FORBIDDEN (err u308))

;; Global System Counters for Unique Identification
(define-data-var global-creative-item-counter uint u0)
(define-data-var global-exhibition-space-counter uint u0)

;; Core Creative Asset Information Storage
(define-map creative-item-registry
    {item-identifier: uint}
    {
        work-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        rights-holder: principal,
        playback-duration: uint,
        creation-block-height: uint,
        content-category: (string-ascii 32),
        descriptive-keywords: (list 8 (string-ascii 24))
    }
)

;; User Permission Management System
(define-map user-access-rights
    {content-id: uint, authorized-user: principal}
    {has-permission: bool}
)

;; Historical Permission Tracking
(define-map permission-audit-trail
    {content-id: uint, permission-granter: principal, permission-receiver: principal}
    {
        authorization-block: uint,
        termination-block: uint,
        currently-valid: bool
    }
)

;; User Review and Rating System
(define-map content-user-reviews
    {content-id: uint, reviewing-user: principal}
    {
        user-score: uint,
        review-commentary: (optional (string-ascii 256)),
        last-update-block: uint,
        initial-review-block: uint
    }
)

;; Review Statistics Aggregation
(define-map review-summary-data
    {content-id: uint}
    {
        review-count-total: uint,
        most-recent-review-block: uint
    }
)

;; Personal Collection Management
(define-map personal-collection-registry
    {collection-owner: principal, collection-number: uint}
    {
        collection-title: (string-ascii 64),
        collection-summary: (string-ascii 128),
        establishment-block: uint,
        last-modification-block: uint,
        item-quantity: uint,
        publicly-visible: bool
    }
)

;; Collection Item Associations
(define-map collection-content-links
    {collection-owner: principal, collection-number: uint, content-id: uint}
    {
        addition-timestamp: uint,
        display-sequence: uint
    }
)

;; User Collection Counter Tracking
(define-map user-collection-counters
    {collection-owner: principal}
    {latest-collection-id: uint}
)

;; Exhibition Space Definition
(define-map exhibition-space-registry
    {exhibition-id: uint}
    {
        exhibition-name: (string-ascii 64),
        exhibition-description: (string-ascii 256),
        space-creator: principal,
        thematic-focus: (string-ascii 32),
        launch-block: uint,
        last-update-block: uint,
        featured-item-count: uint,
        community-contributions-allowed: bool
    }
)

;; Exhibition Participant Management
(define-map exhibition-member-registry
    {exhibition-id: uint, member-user: principal}
    {
        active-member-status: bool,
        joining-block: uint,
        is-exhibition-creator: bool
    }
)

;; Exhibition Content Associations
(define-map exhibition-featured-content
    {exhibition-id: uint, featured-item-id: uint}
    {
        contributing-member: principal,
        feature-timestamp: uint
    }
)

;; Private utility function to validate content existence
(define-private (validate-content-exists (content-id uint))
    (is-some (map-get? creative-item-registry {item-identifier: content-id}))
)

;; Private utility function to confirm ownership rights
(define-private (confirm-content-ownership (content-id uint) (checking-user principal))
    (match (map-get? creative-item-registry {item-identifier: content-id})
        content-record (is-eq (get rights-holder content-record) checking-user)
        false
    )
)

;; Private utility function to extract content duration
(define-private (extract-content-duration (content-id uint))
    (default-to u0 
        (get playback-duration 
            (map-get? creative-item-registry {item-identifier: content-id})
        )
    )
)

;; Private utility function for keyword validation
(define-private (validate-single-keyword (keyword (string-ascii 24)))
    (and 
        (> (len keyword) u0)
        (< (len keyword) u25)
    )
)

;; Private utility function for comprehensive keyword list validation
(define-private (validate-keyword-collection (keywords (list 8 (string-ascii 24))))
    (and
        (> (len keywords) u0)
        (<= (len keywords) u8)
        (is-eq (len (filter validate-single-keyword keywords)) (len keywords))
    )
)

;; Private utility function to retrieve latest collection identifier
(define-private (fetch-latest-collection-id (owner principal))
    (get latest-collection-id (default-to {latest-collection-id: u0} 
        (map-get? user-collection-counters {collection-owner: owner})))
)

;; Private utility function for batch content preparation
(define-private (prepare-content-identifier (content-id uint))
    {item-identifier: content-id}
)

;; Private utility function for exhibition content addition
(define-private (include-content-in-exhibition (content-data {item-identifier: uint}))
    (let
        ((content-id (get item-identifier content-data)))
        (and 
            (validate-content-exists content-id)
            (map-insert exhibition-featured-content
                {exhibition-id: (var-get global-exhibition-space-counter), featured-item-id: content-id}
                {
                    contributing-member: tx-sender,
                    feature-timestamp: block-height
                }
            )
        )
    )
)

;; Public function for registering new creative content
(define-public (register-creative-content 
        (work-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (playback-duration uint)
        (content-category (string-ascii 32))
        (descriptive-keywords (list 8 (string-ascii 24)))
    )
    (let
        ((next-content-id (+ (var-get global-creative-item-counter) u1)))

        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (and (> playback-duration u0) (< playback-duration u10000)) ERROR-NUMERIC-BOUNDS-EXCEEDED)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (validate-keyword-collection descriptive-keywords) ERROR-TEXT-LENGTH-INVALID)

        (map-insert creative-item-registry
            {item-identifier: next-content-id}
            {
                work-title: work-title,
                artist-name: artist-name,
                rights-holder: tx-sender,
                playback-duration: playback-duration,
                creation-block-height: block-height,
                content-category: content-category,
                descriptive-keywords: descriptive-keywords
            }
        )

        (map-insert user-access-rights
            {content-id: next-content-id, authorized-user: tx-sender}
            {has-permission: true}
        )

        (var-set global-creative-item-counter next-content-id)
        (ok next-content-id)
    )
)

;; Public function for granting user access permissions
(define-public (authorize-user-access 
        (content-id uint)
        (target-user principal)
    )
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS)))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) ERROR-UNAUTHORIZED-USER)
        (asserts! (not (is-eq tx-sender target-user)) ERROR-TEXT-LENGTH-INVALID)

        (asserts! (is-none (map-get? user-access-rights {content-id: content-id, authorized-user: target-user})) 
                 ERROR-DUPLICATE-ENTRY)

        (map-insert user-access-rights
            {content-id: content-id, authorized-user: target-user}
            {has-permission: true}
        )

        (map-insert permission-audit-trail
            {content-id: content-id, permission-granter: tx-sender, permission-receiver: target-user}
            {
                authorization-block: block-height,
                termination-block: u0,
                currently-valid: true
            }
        )

        (ok true)
    )
)

;; Public function for revoking user access permissions
(define-public (revoke-user-access 
        (content-id uint)
        (target-user principal)
    )
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS))
         (permission-record (unwrap! (map-get? permission-audit-trail {content-id: content-id, permission-granter: tx-sender, permission-receiver: target-user}) ERROR-ITEM-NOT-EXISTS)))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) ERROR-UNAUTHORIZED-USER)
        (asserts! (get currently-valid permission-record) ERROR-PERMISSION-DENIED)

        (ok true)
    )
)

;; Public function for submitting content reviews and ratings
(define-public (submit-content-evaluation 
        (content-id uint)
        (user-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS))
         (access-record (default-to {has-permission: false} (map-get? user-access-rights {content-id: content-id, authorized-user: tx-sender})))
         (existing-evaluation (map-get? content-user-reviews {content-id: content-id, reviewing-user: tx-sender})))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (or 
                    (is-eq (get rights-holder content-record) tx-sender)
                    (get has-permission access-record)
                  ) 
                ERROR-PERMISSION-DENIED)
        (asserts! (and (>= user-score u1) (<= user-score u5)) ERROR-TEXT-LENGTH-INVALID)

        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    ERROR-TEXT-LENGTH-INVALID)
            true
        )

        (if (is-some existing-evaluation)
            (map-set content-user-reviews
                {content-id: content-id, reviewing-user: tx-sender}
                {
                    user-score: user-score,
                    review-commentary: review-commentary,
                    last-update-block: block-height,
                    initial-review-block: (get initial-review-block (unwrap! existing-evaluation ERROR-ITEM-NOT-EXISTS))
                }
            )
            (map-insert content-user-reviews
                {content-id: content-id, reviewing-user: tx-sender}
                {
                    user-score: user-score,
                    review-commentary: review-commentary,
                    last-update-block: block-height,
                    initial-review-block: block-height
                }
            )
        )

        (match (map-get? review-summary-data {content-id: content-id})
            current-summary (map-set review-summary-data
                {content-id: content-id}
                (merge current-summary {
                    review-count-total: (if (is-some existing-evaluation) 
                                      (get review-count-total current-summary) 
                                      (+ (get review-count-total current-summary) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert review-summary-data
                {content-id: content-id}
                {
                    review-count-total: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Public function for removing creative content from system
(define-public (delete-creative-content (content-id uint))
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS)))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) ERROR-UNAUTHORIZED-USER)

        (map-delete creative-item-registry {item-identifier: content-id})
        (map-delete user-access-rights {content-id: content-id, authorized-user: tx-sender})
        (ok true)
    )
)

;; Public function for transferring content ownership
(define-public (transfer-content-rights (content-id uint) (new-rights-holder principal))
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS)))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) ERROR-UNAUTHORIZED-USER)

        (map-set creative-item-registry
            {item-identifier: content-id}
            (merge content-record {rights-holder: new-rights-holder})
        )
        (ok true)
    )
)

;; Public function for updating content metadata
(define-public (modify-content-metadata 
        (content-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-keywords (list 8 (string-ascii 24)))
    )
    (let
        ((content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS)))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) ERROR-UNAUTHORIZED-USER)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERROR-NUMERIC-BOUNDS-EXCEEDED)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (validate-keyword-collection updated-keywords) ERROR-TEXT-LENGTH-INVALID)

        (map-set creative-item-registry
            {item-identifier: content-id}
            (merge content-record {
                work-title: updated-title,
                playback-duration: updated-duration,
                content-category: updated-category,
                descriptive-keywords: updated-keywords
            })
        )
        (ok true)
    )
)

;; Public function for adding content to personal collections
(define-public (include-in-personal-collection 
        (collection-number uint)
        (content-id uint)
    )
    (let
        ((collection-record (unwrap! (map-get? personal-collection-registry {collection-owner: tx-sender, collection-number: collection-number}) ERROR-ITEM-NOT-EXISTS))
         (content-record (unwrap! (map-get? creative-item-registry {item-identifier: content-id}) ERROR-ITEM-NOT-EXISTS))
         (access-record (default-to {has-permission: false} (map-get? user-access-rights {content-id: content-id, authorized-user: tx-sender}))))

        (asserts! (validate-content-exists content-id) ERROR-ITEM-NOT-EXISTS)
        (asserts! (or 
                    (is-eq (get rights-holder content-record) tx-sender)
                    (get has-permission access-record)
                  ) 
                ERROR-PERMISSION-DENIED)

        (asserts! (is-none (map-get? collection-content-links {collection-owner: tx-sender, collection-number: collection-number, content-id: content-id})) 
                 ERROR-DUPLICATE-ENTRY)

        (ok true)
    )
)

;; Public function for creating themed exhibitions
(define-public (establish-themed-exhibition
        (exhibition-name (string-ascii 64))
        (exhibition-description (string-ascii 256))
        (thematic-focus (string-ascii 32))
        (initial-content-list (list 20 uint))
        (community-contributions-allowed bool)
    )
    (let
        ((new-exhibition-id (+ (var-get global-exhibition-space-counter) u1))
         (validated-content (filter validate-content-exists initial-content-list)))

        (asserts! (and (> (len exhibition-name) u0) (< (len exhibition-name) u65)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (and (> (len exhibition-description) u0) (< (len exhibition-description) u257)) ERROR-TEXT-LENGTH-INVALID)
        (asserts! (and (> (len thematic-focus) u0) (< (len thematic-focus) u33)) ERROR-TEXT-LENGTH-INVALID)

        (map-insert exhibition-member-registry
            {exhibition-id: new-exhibition-id, member-user: tx-sender}
            {
                active-member-status: true,
                joining-block: block-height,
                is-exhibition-creator: true
            }
        )

        (map include-content-in-exhibition (map prepare-content-identifier validated-content))

        (var-set global-exhibition-space-counter new-exhibition-id)

        (ok new-exhibition-id)
    )
)

