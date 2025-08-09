;; Decentralized Reputation System
;; Allows users to build, earn, and manage reputation across different domains
;; and applications while maintaining privacy and control over their reputation data

(define-map rep-domains
  { domain-ref: uint }
  {
    title: (string-utf8 64),
    info: (string-utf8 256),
    owner: principal,
    established-at: uint,
    enabled: bool,
    support-weight: uint,       ;; Weight of endorsements (out of 100)
    engagement-weight: uint,    ;; Weight of activity (out of 100)
    validation-weight: uint,    ;; Weight of verifications (out of 100)
    min-supports-required: uint ;; Minimum endorsements needed for reputation score
  })

(define-map user-rep
  { domain-ref: uint, account: principal }
  {
    rep-score: uint,            ;; 0-1000 score
    support-count: uint,        ;; Number of endorsements received
    engagement-count: uint,     ;; Number of recorded activities
    validation-level: uint,     ;; 0-5 verification level
    total-weighted-points: uint, ;; Sum of weighted component scores
    updated-at: uint,           ;; Block height of last update
    decline-rate: uint          ;; Rate at which reputation decays if inactive (per 1000 blocks)
  })

(define-map user-endorsements
  { domain-ref: uint, supporter: principal, recipient: principal }
  {
    strength: uint,             ;; 1-10 weight of endorsement
    created-at: uint,           ;; When endorsement was given
    note: (optional (string-utf8 140)),  ;; Optional message
    tags: (list 5 (string-ascii 20)), ;; Categories being endorsed
    enabled: bool               ;; Whether endorsement is active
  })

(define-map user-verifications
  { domain-ref: uint, account: principal, validation-type: (string-ascii 32) }
  {
    validated-by: principal,    ;; Who performed verification
    validated-at: uint,         ;; When verification was done
    expires-at: (optional uint), ;; When verification expires
    proof-hash: (buff 32),      ;; Hash of verification evidence
    tier: uint,                 ;; 1-5 verification level
    enabled: bool               ;; Whether verification is active
  })

(define-map rep-activities
  { domain-ref: uint, engagement-id: uint }
  {
    account: principal,         ;; User who performed activity
    engagement-type: (string-ascii 32), ;; Type of activity
    created-at: uint,           ;; When activity was recorded
    points: uint,               ;; Value of activity (domain-specific)
    content-hash: (buff 32),    ;; Hash of activity data
    confirmed: bool,            ;; Whether activity is verified
    confirmed-by: (optional principal) ;; Who verified the activity
  })

(define-map verification-delegates
  { domain-ref: uint, delegate: principal }
  {
    title: (string-utf8 64),
    approved-by: principal,
    approved-at: uint,
    validation-types: (list 10 (string-ascii 32)),
    enabled: bool
  })

(define-map rep-delegations
  { domain-ref: uint, delegator: principal }
  {
    agent: principal,
    assigned-at: uint,
    expiry: (optional uint),
    enabled: bool
  })

(define-map user-privacy
  { domain-ref: uint, account: principal }
  {
    public-score: bool,         ;; Whether score is publicly viewable
    public-supports: bool,      ;; Whether endorsements are publicly viewable
    public-engagements: bool,   ;; Whether activities are publicly viewable
    public-validations: bool,   ;; Whether verifications are publicly viewable
    approved-viewers: (list 10 principal) ;; Principals authorized to view private data
  })

;; Next available IDs
(define-data-var next-domain-ref uint u0)
(define-map activity-counter { domain-ref: uint } { id: uint })

;; Define our own min function since it's not built-in
(define-private (get-min (a uint) (b uint))
  (if (<= a b) a b))

;; Define our own max function since we'll need it
(define-private (get-max (a uint) (b uint))
  (if (>= a b) a b))

;; Validate domain ID
(define-private (validate-domain-ref (domain-ref uint))
  (if (< domain-ref (var-get next-domain-ref))
      (ok domain-ref)
      (err u"Invalid domain ID")))

;; Validate string-utf8-64
(define-private (validate-string-utf8-64 (val (string-utf8 64)))
  (if (> (len val) u0)
      (ok val)
      (err u"String cannot be empty")))

;; Validate string-utf8-256
(define-private (validate-string-utf8-256 (val (string-utf8 256)))
  (if (> (len val) u0)
      (ok val)
      (err u"String cannot be empty")))

;; Validate string-ascii-32
(define-private (validate-string-ascii-32 (val (string-ascii 32)))
  (if (> (len val) u0)
      (ok val)
      (err u"String cannot be empty")))

;; Validate weight (1-10)
(define-private (validate-strength (strength uint))
  (if (and (>= strength u1) (<= strength u10))
      (ok strength)
      (err u"Weight must be between 1 and 10")))

;; Validate verification level (1-5)
(define-private (validate-validation-tier (tier uint))
  (if (and (>= tier u1) (<= tier u5))
      (ok tier)
      (err u"Level must be between 1 and 5")))

;; Check if user can view another user's private data
(define-private (can-view-private-data (domain-ref uint) (owner principal) (viewer principal))
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (asserts! (is-ok validated-domain-ref-resp) false)
    
    (if (is-eq owner viewer)
        ;; Owner can always view own data
        true
        ;; Check privacy settings
        (match (map-get? user-privacy { domain-ref: domain-ref, account: owner })
          settings (is-some (index-of? (get approved-viewers settings) viewer))
          false
        )
    )
  ))

;; Create a new reputation domain
(define-public (create-reputation-domain
                (title (string-utf8 64))
                (info (string-utf8 256))
                (support-weight uint)
                (engagement-weight uint)
                (validation-weight uint)
                (min-supports-required uint))
  (let
    ((domain-ref (var-get next-domain-ref))
     (validated-title-resp (validate-string-utf8-64 title))
     (validated-info-resp (validate-string-utf8-256 info)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-title-resp)
              (err (unwrap-err! validated-title-resp (err u"Invalid name"))))
    (asserts! (is-ok validated-info-resp)
              (err (unwrap-err! validated-info-resp (err u"Invalid description"))))
    (asserts! (< (+ (+ support-weight engagement-weight) validation-weight) u101)
              (err u"Weights must sum to 100 or less"))
    (asserts! (> min-supports-required u0) (err u"Minimum endorsements must be greater than 0"))
    
    ;; Create the domain
    (map-set rep-domains
      { domain-ref: domain-ref }
      {
        title: (unwrap-panic validated-title-resp),
        info: (unwrap-panic validated-info-resp),
        owner: tx-sender,
        established-at: block-height,
        enabled: true,
        support-weight: support-weight,
        engagement-weight: engagement-weight,
        validation-weight: validation-weight,
        min-supports-required: min-supports-required
      }
    )
    
    ;; Initialize activity counter
    (map-set activity-counter
      { domain-ref: domain-ref }
      { id: u0 }
    )
    
    ;; Increment domain ID counter
    (var-set next-domain-ref (+ domain-ref u1))
    
    (ok domain-ref)
  ))

;; Endorse a user
(define-public (endorse-user
                (domain-ref uint)
                (recipient principal)
                (strength uint)
                (note (optional (string-utf8 140)))
                (tags (list 5 (string-ascii 20))))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref))
     (validated-strength-resp (validate-strength strength)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    (asserts! (is-ok validated-strength-resp)
              (err (unwrap-err! validated-strength-resp (err u"Invalid weight"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (validated-strength (unwrap-panic validated-strength-resp))
          (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                          (err u"Domain not found")))
          (existing-endorsement (map-get? user-endorsements
                                 { domain-ref: validated-domain-ref, supporter: tx-sender, recipient: recipient })))
      
      ;; Validate
      (asserts! (not (is-eq tx-sender recipient)) (err u"Cannot endorse yourself"))
      (asserts! (get enabled domain) (err u"Domain not active"))
      
      ;; Create or update the endorsement
      (map-set user-endorsements
        { domain-ref: validated-domain-ref, supporter: tx-sender, recipient: recipient }
        {
          strength: validated-strength,
          created-at: block-height,
          note: note,
          tags: tags,
          enabled: true
        }
      )
      
      ;; Update endorsee's reputation if no previous endorsement
      (if (is-none existing-endorsement)
          (update-support-count validated-domain-ref recipient u1)
          true)
      
      ;; Recalculate reputation score and return success
      (let ((score (calculate-reputation-score validated-domain-ref recipient)))
        (ok score))
    )
  ))

;; Private helper to update endorsement count
(define-private (update-support-count (domain-ref uint) (account principal) (delta uint))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    (asserts! (is-ok validated-domain-ref-resp) false)
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (reputation (default-to
                        {
                        rep-score: u0,
                        support-count: u0,
                        engagement-count: u0,
                        validation-level: u0,
                        total-weighted-points: u0,
                        updated-at: block-height,
                        decline-rate: u10  ;; Default 1% decay per 1000 blocks
                      }
                      (map-get? user-rep { domain-ref: validated-domain-ref, account: account }))))
      
      (map-set user-rep
        { domain-ref: validated-domain-ref, account: account }
        (merge reputation { support-count: (+ (get support-count reputation) delta) })
      )
      
      ;; Changed from (ok true) to just true since this is a private function
      true
    )
  ))

;; Remove an endorsement
(define-public (remove-endorsement (domain-ref uint) (recipient principal))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (endorsement (unwrap! (map-get? user-endorsements
                                { domain-ref: validated-domain-ref, supporter: tx-sender, recipient: recipient })
                              (err u"Endorsement not found"))))
      
      ;; Update the endorsement
      (map-set user-endorsements
        { domain-ref: validated-domain-ref, supporter: tx-sender, recipient: recipient }
        (merge endorsement { enabled: false })
      )
      
      ;; Update endorsee's reputation (using directly)
      (update-support-count validated-domain-ref recipient (- u0 u1))
      
      ;; Recalculate reputation score and return success
      (let ((score (calculate-reputation-score validated-domain-ref recipient)))
        (ok score))
    )
  ))

;; Record an activity for reputation
(define-public (record-activity
                (domain-ref uint)
                (engagement-type (string-ascii 32))
                (points uint)
                (content-hash (buff 32)))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref))
     (validated-engagement-type-resp (validate-string-ascii-32 engagement-type)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    (asserts! (is-ok validated-engagement-type-resp)
              (err (unwrap-err! validated-engagement-type-resp (err u"Invalid activity type"))))
    (asserts! (> (len content-hash) u0) (err u"Data hash cannot be empty"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (validated-engagement-type (unwrap-panic validated-engagement-type-resp))
          (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                          (err u"Domain not found")))
          (engagement-counter (unwrap! (map-get? activity-counter { domain-ref: validated-domain-ref })
                                   (err u"Counter not found")))
          (engagement-id (get id engagement-counter))
          (reputation (default-to
                        {
                        rep-score: u0,
                        support-count: u0,
                        engagement-count: u0,
                        validation-level: u0,
                        total-weighted-points: u0,
                        updated-at: block-height,
                        decline-rate: u10  ;; Default 1% decay per 1000 blocks
                      }
                      (map-get? user-rep { domain-ref: validated-domain-ref, account: tx-sender }))))
      
      ;; Validate
      (asserts! (get enabled domain) (err u"Domain not active"))
      
      ;; Record the activity
      (map-set rep-activities
        { domain-ref: validated-domain-ref, engagement-id: engagement-id }
        {
          account: tx-sender,
          engagement-type: validated-engagement-type,
          created-at: block-height,
          points: points,
          content-hash: content-hash,
          confirmed: false,
          confirmed-by: none
        }
      )
      
      ;; Update activity counter
      (map-set activity-counter
        { domain-ref: validated-domain-ref }
        { id: (+ engagement-id u1) }
      )
      
      ;; Update user's activity count
      (map-set user-rep
        { domain-ref: validated-domain-ref, account: tx-sender }
        (merge reputation { 
          engagement-count: (+ (get engagement-count reputation) u1),
          updated-at: block-height
        })
      )
      
      ;; Recalculate reputation score and return the activity ID
      (calculate-reputation-score validated-domain-ref tx-sender)
      (ok engagement-id)
    )
  ))

;; Verify an activity (by domain admin or delegated verifier)
(define-public (verify-activity
                (domain-ref uint)
                (engagement-id uint))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                          (err u"Domain not found")))
          (activity (unwrap! (map-get? rep-activities
                             { domain-ref: validated-domain-ref, engagement-id: engagement-id })
                           (err u"Activity not found"))))
      
      ;; Validate
      (asserts! (or (is-eq tx-sender (get owner domain))
                   (is-delegated-verifier validated-domain-ref tx-sender))
                (err u"Not authorized to verify"))
      (asserts! (not (get confirmed activity)) (err u"Activity already verified"))
      
      ;; Update activity
      (map-set rep-activities
        { domain-ref: validated-domain-ref, engagement-id: engagement-id }
        (merge activity { 
          confirmed: true,
          confirmed-by: (some tx-sender)
        })
      )
      
      ;; Recalculate reputation score for the activity owner and return success
      (let ((score (calculate-reputation-score validated-domain-ref (get account activity))))
        (ok score))
    )
  ))

;; Check if principal is a delegated verifier
(define-private (is-delegated-verifier (domain-ref uint) (delegate principal))
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (if (is-ok validated-domain-ref-resp)
        (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
          (default-to
            false
            (get enabled (map-get? verification-delegates
                        { domain-ref: validated-domain-ref, delegate: delegate }))
          )
        )
        false
    )
  ))

;; Add verification for a user
(define-public (add-verification
    (domain-ref uint)
    (account principal)
    (validation-type (string-ascii 32))
    (proof-hash (buff 32))
    (tier uint)
    (expires-at (optional uint)))
    (let ((validated-domain-ref-resp (validate-domain-ref domain-ref))
          (validated-validation-type-resp (validate-string-ascii-32 validation-type))
          (validated-tier-resp (validate-validation-tier tier)))
        
        ;; Validate parameters
        (asserts! (is-ok validated-domain-ref-resp)
                   (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
        (asserts! (is-ok validated-validation-type-resp)
                   (err (unwrap-err! validated-validation-type-resp (err u"Invalid verification type"))))
        (asserts! (is-ok validated-tier-resp)
                   (err (unwrap-err! validated-tier-resp (err u"Invalid level"))))
        (asserts! (> (len proof-hash) u0) (err u"Evidence hash cannot be empty"))
        
        (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
              (validated-validation-type (unwrap-panic validated-validation-type-resp))
              (validated-tier (unwrap-panic validated-tier-resp))
              (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                              (err u"Domain not found")))
              (reputation (default-to {
                  rep-score: u0,
                  support-count: u0,
                  engagement-count: u0,
                  validation-level: u0,
                  total-weighted-points: u0,
                  updated-at: block-height,
                  decline-rate: u10
              } (map-get? user-rep { domain-ref: validated-domain-ref, account: account })))
              (current-validation-level (get validation-level reputation)))
            
            ;; Validate
            (asserts! (or (is-eq tx-sender (get owner domain))
                         (is-delegated-verifier validated-domain-ref tx-sender))
                      (err u"Not authorized to verify"))
            
            ;; Add verification
            (map-set user-verifications
                { domain-ref: validated-domain-ref, account: account, validation-type: validated-validation-type }
                {
                    validated-by: tx-sender,
                    validated-at: block-height,
                    expires-at: expires-at,
                    proof-hash: proof-hash,
                    tier: validated-tier,
                    enabled: true
                }
            )
            
            ;; Update user's verification level (take highest verification level)
            (map-set user-rep
                { domain-ref: validated-domain-ref, account: account }
                (merge reputation { 
                    validation-level: (get-max current-validation-level validated-tier),
                    updated-at: block-height
                })
            )
            
            ;; Recalculate reputation score and return success
            (let ((score (calculate-reputation-score validated-domain-ref account)))
                (ok score))
        )
    ))

(define-public (revoke-verification
    (domain-ref uint)
    (account principal)
    (validation-type (string-ascii 32)))
    (let ((validated-domain-ref-resp (validate-domain-ref domain-ref))
          (validated-validation-type-resp (validate-string-ascii-32 validation-type)))
        
        ;; Validate parameters
        (asserts! (is-ok validated-domain-ref-resp)
                   (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
        (asserts! (is-ok validated-validation-type-resp)
                   (err (unwrap-err! validated-validation-type-resp (err u"Invalid verification type"))))
        
        (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
              (validated-validation-type (unwrap-panic validated-validation-type-resp))
              (verification (unwrap! (map-get? user-verifications
                                     { domain-ref: validated-domain-ref, account: account, validation-type: validated-validation-type })
                                    (err u"Verification not found"))))
            
            ;; Validate
            (asserts! (is-eq tx-sender (get validated-by verification))
                       (err u"Only verifier can revoke"))
            
            ;; Update verification
            (map-set user-verifications
                { domain-ref: validated-domain-ref, account: account, validation-type: validated-validation-type }
                (merge verification { enabled: false })
            )
            
            ;; Recalculate highest verification level
            (recalculate-validation-level validated-domain-ref account)
            
            ;; Recalculate reputation score and return success
            (let ((score (calculate-reputation-score validated-domain-ref account)))
                (ok score))
        )
    ))

(define-private (recalculate-validation-level 
    (domain-ref uint) 
    (account principal))
    (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
        (asserts! (is-ok validated-domain-ref-resp) false)
        
        (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
              (reputation (default-to {
                  rep-score: u0,
                  support-count: u0,
                  engagement-count: u0,
                  validation-level: u0,
                  total-weighted-points: u0,
                  updated-at: block-height,
                  decline-rate: u10
              } (map-get? user-rep { domain-ref: validated-domain-ref, account: account }))))
            
            ;; For this example, we'll just reset to level 0
            (map-set user-rep
                { domain-ref: validated-domain-ref, account: account }
                (merge reputation { validation-level: u0 })
            )
            
            true
        )
    ))

;; Calculate reputation score
(define-private (calculate-reputation-score (domain-ref uint) (account principal))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    (asserts! (is-ok validated-domain-ref-resp) u0)
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (domain (unwrap-panic (map-get? rep-domains { domain-ref: validated-domain-ref })))
          (reputation (unwrap-panic (map-get? user-rep { domain-ref: validated-domain-ref, account: account })))
          
          ;; Calculate component scores
          (support-score (calculate-support-score validated-domain-ref account
                                                       (get support-count reputation)))
          (engagement-score (calculate-engagement-score validated-domain-ref account
                                                 (get engagement-count reputation)))
          (validation-score (calculate-validation-score validated-domain-ref account
                                                         (get validation-level reputation)))
          
          ;; Calculate weighted scores
          (weighted-support (/ (* support-score (get support-weight domain)) u100))
          (weighted-engagement (/ (* engagement-score (get engagement-weight domain)) u100))
          (weighted-validation (/ (* validation-score (get validation-weight domain)) u100))
          
          ;; Calculate total score
          (total-weighted (+ (+ weighted-support weighted-engagement) weighted-validation))
          (decayed-score (apply-decay total-weighted reputation)))
        
        ;; Update reputation score
        (map-set user-rep
          { domain-ref: validated-domain-ref, account: account }
          (merge reputation { 
            rep-score: decayed-score,
            total-weighted-points: total-weighted,
            updated-at: block-height
          })
        )
        
        ;; Return the score directly, not a response
        decayed-score
    )
  ))

;; Calculate endorsement score component (0-1000)
(define-private (calculate-support-score (domain-ref uint) (account principal) (support-count uint))
  ;; In a real implementation, this would be a more complex calculation
  ;; For this example, we'll use a simple scaling function
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    (asserts! (is-ok validated-domain-ref-resp) u0)
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (domain (unwrap-panic (map-get? rep-domains { domain-ref: validated-domain-ref })))
          (min-required (get min-supports-required domain)))
        
        (if (< support-count min-required)
            ;; Below minimum: score = (count / min-required) * 500
            (/ (* support-count u500) min-required)
            ;; Above minimum: score = 500 + (count - min-required) * 50, max 1000
            (get-min u1000 (+ u500 (* (- support-count min-required) u50)))
        )
    )
  ))

;; Calculate activity score component (0-1000)
(define-private (calculate-engagement-score (domain-ref uint) (account principal) (engagement-count uint))
  ;; Simplified calculation
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (if (is-ok validated-domain-ref-resp)
        (get-min u1000 (* engagement-count u100))
        u0
    )
  ))

;; Calculate verification score component (0-1000)
(define-private (calculate-validation-score (domain-ref uint) (account principal) (validation-level uint))
  ;; Level 0-5 scaled to 0-1000
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (if (is-ok validated-domain-ref-resp)
        (* validation-level u200)
        u0
    )
  ))

;; Apply decay to reputation score based on last update time
(define-private (apply-decay (score uint) (reputation (tuple
                                           (rep-score uint)
                                           (support-count uint)
                                           (engagement-count uint)
                                           (validation-level uint)
                                           (total-weighted-points uint)
                                           (updated-at uint)
                                           (decline-rate uint))))
  (let
    ((blocks-since-update (- block-height (get updated-at reputation)))
     (decay-periods (/ blocks-since-update u1000))
     (decline-rate (get decline-rate reputation)))
    
    (if (or (is-eq decay-periods u0) (is-eq decline-rate u0))
        ;; No decay
        score
        ;; Apply decay: score * (1 - decay-rate/100)^decay-periods
        ;; Simplified calculation
        (- score (/ (* score (* decay-periods decline-rate)) u1000))
    )
  ))

;; Add a delegated verification provider
(define-public (add-verification-provider
                (domain-ref uint)
                (delegate principal)
                (title (string-utf8 64))
                (validation-types (list 10 (string-ascii 32))))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref))
     (validated-title-resp (validate-string-utf8-64 title)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    (asserts! (is-ok validated-title-resp)
              (err (unwrap-err! validated-title-resp (err u"Invalid name"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (validated-title (unwrap-panic validated-title-resp))
          (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                          (err u"Domain not found"))))
      
      ;; Validate
      (asserts! (is-eq tx-sender (get owner domain)) (err u"Only domain admin can add providers"))
      
      ;; Add provider
      (map-set verification-delegates
        { domain-ref: validated-domain-ref, delegate: delegate }
        {
          title: validated-title,
          approved-by: tx-sender,
          approved-at: block-height,
          validation-types: validation-types,
          enabled: true
        }
      )
      
      (ok true)
    )
  ))

;; Revoke a verification provider
(define-public (revoke-verification-provider (domain-ref uint) (delegate principal))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (domain (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref })
                          (err u"Domain not found")))
          (provider-data (unwrap! (map-get? verification-delegates
                                  { domain-ref: validated-domain-ref, delegate: delegate })
                                (err u"Provider not found"))))
      
      ;; Validate
      (asserts! (is-eq tx-sender (get owner domain)) (err u"Only domain admin can revoke providers"))
      
      ;; Update provider
      (map-set verification-delegates
        { domain-ref: validated-domain-ref, delegate: delegate }
        (merge provider-data { enabled: false })
      )
      
      (ok true)
    )
  ))

;; Delegate reputation management to another principal
(define-public (delegate-reputation (domain-ref uint) (agent principal) (expiry (optional uint)))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
      (map-set rep-delegations
        { domain-ref: validated-domain-ref, delegator: tx-sender }
        {
          agent: agent,
          assigned-at: block-height,
          expiry: expiry,
          enabled: true
        }
      )
      
      (ok true)
    )
  ))

;; Remove reputation delegation
(define-public (remove-delegation (domain-ref uint))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (delegation (unwrap! (map-get? rep-delegations
                              { domain-ref: validated-domain-ref, delegator: tx-sender })
                             (err u"Delegation not found"))))
      
      (map-set rep-delegations
        { domain-ref: validated-domain-ref, delegator: tx-sender }
        (merge delegation { enabled: false })
      )
      
      (ok true)
    )
  ))

;; Update privacy settings
(define-public (update-privacy-settings
                (domain-ref uint)
                (public-score bool)
                (public-supports bool)
                (public-engagements bool)
                (public-validations bool)
                (approved-viewers (list 10 principal)))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    ;; Validate parameters
    (asserts! (is-ok validated-domain-ref-resp)
              (err (unwrap-err! validated-domain-ref-resp (err u"Invalid domain ID"))))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
      (map-set user-privacy
        { domain-ref: validated-domain-ref, account: tx-sender }
        {
          public-score: public-score,
          public-supports: public-supports,
          public-engagements: public-engagements,
          public-validations: public-validations,
          approved-viewers: approved-viewers
        }
      )
      
      (ok true)
    )
  ))

;; Read-only functions

;; Get domain details
(define-read-only (get-domain-details (domain-ref uint))
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
      (ok (unwrap! (map-get? rep-domains { domain-ref: validated-domain-ref }) (err u"Domain not found")))
    )
  ))

;; Get user reputation score
(define-read-only (get-reputation-score (domain-ref uint) (account principal))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (reputation (map-get? user-rep { domain-ref: validated-domain-ref, account: account }))
          (privacy (map-get? user-privacy { domain-ref: validated-domain-ref, account: account })))
      
      (if (is-none reputation)
          (err u"Reputation not found")
          (if (or (is-none privacy)
                  (get public-score (unwrap-panic privacy))
                  (can-view-private-data validated-domain-ref account tx-sender))
              (ok (get rep-score (unwrap-panic reputation)))
              (err u"Not authorized to view score")
          )
      )
    )
  ))

;; Get user endorsements
(define-read-only (get-user-endorsements (domain-ref uint) (account principal))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (privacy (map-get? user-privacy { domain-ref: validated-domain-ref, account: account })))
      
      (if (or (is-none privacy)
              (get public-supports (unwrap-panic privacy))
              (can-view-private-data validated-domain-ref account tx-sender))
          (ok u"Endorsements would be returned here")
          (err u"Not authorized to view endorsements")
      )
    )
  ))

;; Get verification details
(define-read-only (get-verification (domain-ref uint) (account principal) (validation-type (string-ascii 32)))
  (let
    ((validated-domain-ref-resp (validate-domain-ref domain-ref))
     (validated-validation-type-resp (validate-string-ascii-32 validation-type)))
    
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    (asserts! (is-ok validated-validation-type-resp) (err u"Invalid verification type"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp))
          (validated-validation-type (unwrap-panic validated-validation-type-resp))
          (verification (map-get? user-verifications { domain-ref: validated-domain-ref, account: account, validation-type: validated-validation-type }))
          (privacy (map-get? user-privacy { domain-ref: validated-domain-ref, account: account })))
      
      (if (is-none verification)
          (err u"Verification not found")
          (if (or (is-none privacy)
                  (get public-validations (unwrap-panic privacy))
                  (can-view-private-data validated-domain-ref account tx-sender))
              (ok (unwrap-panic verification))
              (err u"Not authorized to view verification")
          )
      )
    )
  ))

;; Check if a provider is authorized for verification
(define-read-only (is-provider-authorized (domain-ref uint) (delegate principal))
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
      (ok (is-delegated-verifier validated-domain-ref delegate))
    )
  ))

;; Get privacy settings
(define-read-only (get-privacy-settings (domain-ref uint) (account principal))
  (let ((validated-domain-ref-resp (validate-domain-ref domain-ref)))
    (asserts! (is-ok validated-domain-ref-resp) (err u"Invalid domain ID"))
    
    (let ((validated-domain-ref (unwrap-panic validated-domain-ref-resp)))
      (ok (default-to
            {
              public-score: true,
              public-supports: true,
              public-engagements: false,
              public-validations: false,
              approved-viewers: (list)
            }
            (map-get? user-privacy { domain-ref: validated-domain-ref, account: account })
          )
      )
    )
  ))