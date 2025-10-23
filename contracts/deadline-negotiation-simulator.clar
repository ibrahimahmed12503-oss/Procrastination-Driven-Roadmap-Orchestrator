;; title: deadline-negotiation-simulator
;; version: 1.0.0
;; summary: Auto-drafts emails that reschedule milestones into the sweet hereafter
;; description: An advanced contract that diplomatically manages deadline negotiations

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NEGOTIATION_NOT_FOUND (err u201))
(define-constant ERR_INVALID_EXTENSION_PERIOD (err u202))
(define-constant ERR_TEMPLATE_NOT_FOUND (err u203))
(define-constant ERR_NEGOTIATION_ALREADY_EXISTS (err u204))
(define-constant ERR_INVALID_DIPLOMACY_LEVEL (err u205))

(define-constant MAX_NEGOTIATIONS u500)
(define-constant MAX_EXTENSION_PERIOD u365)
(define-constant MAX_DIPLOMACY_LEVEL u10)
(define-constant MAX_URGENCY_LEVEL u5)
(define-constant BASELINE_EXTENSION_DAYS u7)

;; Email template types
(define-constant TEMPLATE_APOLOGETIC u1)
(define-constant TEMPLATE_TECHNICAL_DIFFICULTIES u2)
(define-constant TEMPLATE_SCOPE_EXPANSION u3)

;; data vars
(define-data-var total-negotiations uint u0)
(define-data-var successful-negotiations uint u0)
(define-data-var negotiation-counter uint u0)
(define-data-var global-diplomacy-score uint u100)

;; data maps
(define-map deadline-negotiations
    { negotiation-id: uint }
    {
        project-owner: principal,
        project-title: (string-ascii 100),
        original-deadline: uint,
        proposed-deadline: uint,
        extension-days: uint,
        diplomacy-level: uint,
        urgency-level: uint,
        template-used: uint,
        success-probability: uint,
        negotiation-status: uint,
        created-at: uint,
        last-updated: uint
    }
)

(define-map email-templates
    { template-id: uint }
    {
        template-name: (string-ascii 50),
        subject-line: (string-ascii 100),
        opening-phrase: (string-ascii 200),
        diplomacy-bonus: uint,
        success-modifier: uint
    }
)

(define-map negotiation-history
    { owner: principal }
    {
        total-negotiations: uint,
        successful-count: uint,
        total-days-gained: uint,
        average-success-rate: uint
    }
)

;; public functions

;; Create a new deadline negotiation
(define-public (create-negotiation 
    (negotiation-id uint) 
    (project-title (string-ascii 100)) 
    (original-deadline uint) 
    (extension-days uint)
    (diplomacy-level uint)
    (urgency-level uint)
    )
    (let
        (
            (proposed-deadline (+ original-deadline extension-days))
            (current-block stacks-block-height)
        )
        (asserts! (<= extension-days MAX_EXTENSION_PERIOD) ERR_INVALID_EXTENSION_PERIOD)
        (asserts! (<= diplomacy-level MAX_DIPLOMACY_LEVEL) ERR_INVALID_DIPLOMACY_LEVEL)
        (asserts! (<= urgency-level MAX_URGENCY_LEVEL) ERR_INVALID_EXTENSION_PERIOD)
        (asserts! (is-none (map-get? deadline-negotiations { negotiation-id: negotiation-id })) ERR_NEGOTIATION_ALREADY_EXISTS)
        
        (let
            (
                (base-probability (calculate-success-probability extension-days diplomacy-level urgency-level))
            )
            
            ;; Create the negotiation record
            (map-set deadline-negotiations
                { negotiation-id: negotiation-id }
                {
                    project-owner: tx-sender,
                    project-title: project-title,
                    original-deadline: original-deadline,
                    proposed-deadline: proposed-deadline,
                    extension-days: extension-days,
                    diplomacy-level: diplomacy-level,
                    urgency-level: urgency-level,
                    template-used: u0,
                    success-probability: base-probability,
                    negotiation-status: u1,
                    created-at: current-block,
                    last-updated: current-block
                }
            )
            
            ;; Update global counters
            (var-set negotiation-counter negotiation-id)
            (var-set total-negotiations (+ (var-get total-negotiations) u1))
            
            ;; Initialize email templates
            (unwrap! (initialize-email-templates) ERR_TEMPLATE_NOT_FOUND)
            
            (ok negotiation-id)
        )
    )
)

;; Generate diplomatic email for milestone rescheduling
(define-public (generate-email (negotiation-id uint) (template-id uint))
    (let
        (
            (negotiation (unwrap! (map-get? deadline-negotiations { negotiation-id: negotiation-id }) ERR_NEGOTIATION_NOT_FOUND))
            (template (unwrap! (map-get? email-templates { template-id: template-id }) ERR_TEMPLATE_NOT_FOUND))
        )
        (asserts! (is-eq (get project-owner negotiation) tx-sender) ERR_UNAUTHORIZED)
        
        (let
            (
                (base-probability (get success-probability negotiation))
                (template-bonus (get success-modifier template))
                (enhanced-probability (if (> (+ base-probability template-bonus) u100) u100 (+ base-probability template-bonus)))
            )
            
            ;; Update negotiation with template information
            (map-set deadline-negotiations
                { negotiation-id: negotiation-id }
                (merge negotiation
                    {
                        template-used: template-id,
                        success-probability: enhanced-probability,
                        last-updated: stacks-block-height
                    }
                )
            )
            
            (ok {
                template-info: template,
                success-probability: enhanced-probability,
                negotiation-id: negotiation-id
            })
        )
    )
)

;; Track negotiation outcome and update success metrics
(define-public (track-success (negotiation-id uint) (was-successful bool))
    (let
        (
            (negotiation (unwrap! (map-get? deadline-negotiations { negotiation-id: negotiation-id }) ERR_NEGOTIATION_NOT_FOUND))
        )
        (asserts! (is-eq (get project-owner negotiation) tx-sender) ERR_UNAUTHORIZED)
        
        ;; Update negotiation status
        (map-set deadline-negotiations
            { negotiation-id: negotiation-id }
            (merge negotiation
                {
                    negotiation-status: (if was-successful u2 u3),
                    last-updated: stacks-block-height
                }
            )
        )
        
        ;; Update success statistics
        (if was-successful
            (var-set successful-negotiations (+ (var-get successful-negotiations) u1))
            true
        )
        
        (ok was-successful)
    )
)

;; read only functions

;; Get negotiation details
(define-read-only (get-negotiation (negotiation-id uint))
    (map-get? deadline-negotiations { negotiation-id: negotiation-id })
)

;; Get email template
(define-read-only (get-email-template (template-id uint))
    (map-get? email-templates { template-id: template-id })
)

;; Get global success rate
(define-read-only (get-global-success-rate))
    (let
        (
            (total (var-get total-negotiations))
            (successful (var-get successful-negotiations))
        )
        (if (> total u0)
            (/ (* successful u100) total)
            u0
        )
    )
)

;; private functions

;; Calculate success probability based on multiple factors
(define-private (calculate-success-probability (extension-days uint) (diplomacy-level uint) (urgency-level uint))
    (let
        (
            (base-prob u50)
            (diplomacy-bonus (* diplomacy-level u3))
            (extension-penalty (/ extension-days u5))
            (urgency-penalty (* urgency-level u8))
            (raw-probability (+ base-prob diplomacy-bonus))
            (penalized-probability (- raw-probability (+ extension-penalty urgency-penalty)))
        )
        (if (> penalized-probability u95) u95 (if (< penalized-probability u10) u10 penalized-probability))
    )
)

;; Initialize email templates with diplomatic language
(define-private (initialize-email-templates)
    (begin
        ;; Apologetic template
        (map-set email-templates
            { template-id: TEMPLATE_APOLOGETIC }
            {
                template-name: "Sincere Apology",
                subject-line: "Sincere Apologies - Timeline Adjustment Request",
                opening-phrase: "I hope this message finds you well. I want to sincerely apologize for any inconvenience...",
                diplomacy-bonus: u15,
                success-modifier: u10
            }
        )
        
        ;; Technical difficulties template
        (map-set email-templates
            { template-id: TEMPLATE_TECHNICAL_DIFFICULTIES }
            {
                template-name: "Technical Challenges",
                subject-line: "Project Update - Technical Considerations",
                opening-phrase: "I wanted to provide you with an important update regarding our project timeline...",
                diplomacy-bonus: u10,
                success-modifier: u8
            }
        )
        
        (ok true)
    )
)