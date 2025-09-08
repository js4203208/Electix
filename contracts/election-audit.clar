;; Election Auditing and Verification System
;; Provides third-party verification and audit capabilities for elections

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-ELECTION-NOT-FOUND (err u201))
(define-constant ERR-AUDITOR-NOT-REGISTERED (err u202))
(define-constant ERR-AUDIT-ALREADY-EXISTS (err u203))
(define-constant ERR-INVALID-AUDIT-STATUS (err u204))
(define-constant ERR-AUDIT-NOT-FOUND (err u205))
(define-constant ERR-VERIFICATION-FAILED (err u206))
(define-constant ERR-ELECTION-STILL-ACTIVE (err u207))

;; Data variables
(define-data-var audit-counter uint u0)
(define-data-var contract-owner principal tx-sender)

;; Registered auditors with credentials
(define-map auditors principal 
    {
        name: (string-utf8 100),
        certification-level: uint,
        is-active: bool,
        audits-completed: uint,
        registration-block: uint,
        reputation-score: uint
    }
)

;; Audit requests and assignments
(define-map audit-requests 
    { audit-id: uint }
    {
        election-id: uint,
        requesting-party: principal,
        assigned-auditor: principal,
        audit-type: (string-utf8 50),
        status: (string-utf8 20),
        requested-block: uint,
        completed-block: uint,
        audit-fee: uint
    }
)

;; Audit reports and findings
(define-map audit-reports
    { audit-id: uint }
    {
        verification-hash: (buff 32),
        integrity-score: uint,
        findings-summary: (string-utf8 300),
        recommendations: (string-utf8 200),
        is-certified: bool,
        vote-count-verified: bool,
        process-compliance: bool,
        anomalies-detected: uint
    }
)

;; Election verification checksums
(define-map election-checksums
    { election-id: uint }
    {
        total-votes-hash: (buff 32),
        candidate-votes-hash: (buff 32),
        voter-list-hash: (buff 32),
        timestamp-hash: (buff 32),
        verification-count: uint
    }
)

;; Audit trail for transparency
(define-map audit-trail
    { audit-id: uint, step: uint }
    {
        action: (string-utf8 100),
        timestamp: uint,
        auditor: principal,
        details: (string-utf8 200)
    }
)

;; Register as an election auditor
(define-public (register-auditor 
    (name (string-utf8 100))
    (certification-level uint))
    (begin
        (asserts! (> certification-level u0) ERR-NOT-AUTHORIZED)
        (asserts! (<= certification-level u5) ERR-NOT-AUTHORIZED)
        (map-set auditors tx-sender
            {
                name: name,
                certification-level: certification-level,
                is-active: true,
                audits-completed: u0,
                registration-block: stacks-block-height,
                reputation-score: u100
            }
        )
        (ok true)
    )
)

;; Request audit for an election
(define-public (request-audit
    (election-id uint)
    (audit-type (string-utf8 50))
    (preferred-auditor principal))
    (let
        ((audit-id (+ (var-get audit-counter) u1))
         (auditor-info (map-get? auditors preferred-auditor)))
        
        (asserts! (is-some auditor-info) ERR-AUDITOR-NOT-REGISTERED)
        (asserts! (get is-active (unwrap-panic auditor-info)) ERR-AUDITOR-NOT-REGISTERED)
        
        ;; Create audit request
        (map-set audit-requests { audit-id: audit-id }
            {
                election-id: election-id,
                requesting-party: tx-sender,
                assigned-auditor: preferred-auditor,
                audit-type: audit-type,
                status: u"pending",
                requested-block: stacks-block-height,
                completed-block: u0,
                audit-fee: u1000000
            }
        )
        
        ;; Initialize audit trail
        (map-set audit-trail { audit-id: audit-id, step: u1 }
            {
                action: u"Audit requested",
                timestamp: stacks-block-height,
                auditor: preferred-auditor,
                details: audit-type
            }
        )
        
        (var-set audit-counter audit-id)
        (ok audit-id)
    )
)

;; Accept audit assignment (auditor function)
(define-public (accept-audit (audit-id uint))
    (let
        ((audit-req (unwrap! (map-get? audit-requests { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
        
        (asserts! (is-eq tx-sender (get assigned-auditor audit-req)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status audit-req) u"pending") ERR-INVALID-AUDIT-STATUS)
        
        ;; Update audit status
        (map-set audit-requests { audit-id: audit-id }
            (merge audit-req { status: u"active" })
        )
        
        ;; Add to audit trail
        (map-set audit-trail { audit-id: audit-id, step: u2 }
            {
                action: u"Audit accepted",
                timestamp: stacks-block-height,
                auditor: tx-sender,
                details: u"Auditor accepted assignment"
            }
        )
        (ok true)
    )
)

;; Generate election checksum for verification
(define-public (generate-election-checksum (election-id uint))
    (let
        ((election-info (unwrap! (contract-call? .Electix get-election election-id) ERR-ELECTION-NOT-FOUND)))
        
        ;; Verify election is complete
        (asserts! (not (get is-active election-info)) ERR-ELECTION-STILL-ACTIVE)
        
        ;; Generate verification hashes
        (let
            ((total-votes (get total-votes election-info))
             (votes-hash (sha256 (unwrap-panic (to-consensus-buff? total-votes))))
             (candidate-hash (sha256 (concat votes-hash (unwrap-panic (to-consensus-buff? election-id)))))
             (voter-hash (sha256 (concat candidate-hash (unwrap-panic (to-consensus-buff? stacks-block-height)))))
             (timestamp-hash (sha256 (concat voter-hash (unwrap-panic (to-consensus-buff? (get start-block election-info)))))))
            
            (map-set election-checksums { election-id: election-id }
                {
                    total-votes-hash: votes-hash,
                    candidate-votes-hash: candidate-hash,
                    voter-list-hash: voter-hash,
                    timestamp-hash: timestamp-hash,
                    verification-count: u1
                }
            )
            (ok timestamp-hash)
        )
    )
)

;; Submit audit report
(define-public (submit-audit-report
    (audit-id uint)
    (integrity-score uint)
    (findings-summary (string-utf8 300))
    (recommendations (string-utf8 200))
    (vote-count-verified bool)
    (process-compliance bool))
    (let
        ((audit-req (unwrap! (map-get? audit-requests { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
         (verification-hash (sha256 (concat 
                                      (unwrap-panic (to-consensus-buff? audit-id))
                                      (unwrap-panic (to-consensus-buff? integrity-score))))))
        
        (asserts! (is-eq tx-sender (get assigned-auditor audit-req)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status audit-req) u"active") ERR-INVALID-AUDIT-STATUS)
        (asserts! (<= integrity-score u100) ERR-VERIFICATION-FAILED)
        
        ;; Create audit report
        (map-set audit-reports { audit-id: audit-id }
            {
                verification-hash: verification-hash,
                integrity-score: integrity-score,
                findings-summary: findings-summary,
                recommendations: recommendations,
                is-certified: (>= integrity-score u80),
                vote-count-verified: vote-count-verified,
                process-compliance: process-compliance,
                anomalies-detected: (if (< integrity-score u90) u1 u0)
            }
        )
        
        ;; Update audit request status
        (map-set audit-requests { audit-id: audit-id }
            (merge audit-req { 
                status: u"completed",
                completed-block: stacks-block-height
            })
        )
        
        ;; Update auditor stats
        (update-auditor-stats (get assigned-auditor audit-req))
        
        ;; Add to audit trail
        (map-set audit-trail { audit-id: audit-id, step: u3 }
            {
                action: u"Report submitted",
                timestamp: stacks-block-height,
                auditor: tx-sender,
                details: u"Audit completed with report"
            }
        )
        
        (ok verification-hash)
    )
)

;; Update auditor statistics
(define-private (update-auditor-stats (auditor principal))
    (let
        ((auditor-info (unwrap! (map-get? auditors auditor) false)))
        (map-set auditors auditor
            (merge auditor-info {
                audits-completed: (+ (get audits-completed auditor-info) u1),
                reputation-score: (min u100 (+ (get reputation-score auditor-info) u5))
            })
        )
        true
    )
)

;; Helper function to get minimum of two values
(define-private (min (a uint) (b uint))
    (if (<= a b) a b)
)

;; Verify election integrity using checksum
(define-public (verify-election-integrity (election-id uint) (expected-hash (buff 32)))
    (let
        ((stored-checksum (unwrap! (map-get? election-checksums { election-id: election-id }) ERR-VERIFICATION-FAILED)))
        
        (if (is-eq (get timestamp-hash stored-checksum) expected-hash)
            (ok u100)
            (ok u0)
        )
    )
)

;; Read-only functions

;; Get auditor information
(define-read-only (get-auditor-info (auditor principal))
    (map-get? auditors auditor)
)

;; Get audit request details
(define-read-only (get-audit-request (audit-id uint))
    (map-get? audit-requests { audit-id: audit-id })
)

;; Get audit report
(define-read-only (get-audit-report (audit-id uint))
    (map-get? audit-reports { audit-id: audit-id })
)

;; Get election checksum
(define-read-only (get-election-checksum (election-id uint))
    (map-get? election-checksums { election-id: election-id })
)

;; Get audit trail step
(define-read-only (get-audit-trail-step (audit-id uint) (step uint))
    (map-get? audit-trail { audit-id: audit-id, step: step })
)

;; Get total audit count
(define-read-only (get-audit-count)
    (var-get audit-counter)
)

;; Get audit summary for election
(define-read-only (get-election-audit-summary (election-id uint))
    (let
        ((checksum (map-get? election-checksums { election-id: election-id })))
        (ok {
            has-checksum: (is-some checksum),
            verification-count: (if (is-some checksum) 
                                   (get verification-count (unwrap-panic checksum)) 
                                   u0),
            current-block: stacks-block-height
        })
    )
)
