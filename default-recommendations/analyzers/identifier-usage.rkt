#lang racket/base


(require racket/contract/base)


(provide
 (contract-out
  [identifier-usage-analyzer expansion-analyzer?]))


(require racket/list
         racket/stream
         rebellion/collection/entry
         rebellion/streaming/transducer
         resyntax/default-recommendations/analyzers/private/expanded-id-table
         resyntax/private/analyzer
         resyntax/grimoire/syntax-path
         resyntax/grimoire/syntax-property-bundle
         resyntax/private/syntax-traversal
         syntax/id-table
         syntax/parse)


(module+ test
  (require (submod "..")
           rackunit
           rebellion/collection/sorted-map
           rebellion/collection/sorted-set))


;@----------------------------------------------------------------------------------------------------


;; Extract identifiers from the 'origin syntax property
;; The 'origin property can be either:
;; - A single syntax object
;; - A list of syntax objects and/or pairs
;; - Pairs can contain syntax objects or lists of syntax objects
;; We extract all identifiers from it recursively and label them with the given phase
;; and add them to the front of `ids`.
(define (add-origin-property-identifiers stx phase ids)
  (let loop ([obj (syntax-property stx 'origin)] [ids ids])
    (cond
      ;; Add the phase property to the identifier so it matches correctly
      [(identifier? obj) (cons (syntax-property obj 'phase phase) ids)]
      [(pair? obj) (loop (cdr obj) (loop (car obj) ids))]
      [else ids])))


;; Find all identifier usage sites (not binding sites)
(define (usage-site-identifiers expanded-stx)
  (let loop ([expanded-stx expanded-stx] [phase 0])
    (define (recur stx)
      (loop stx phase))
    
    ;; Collect identifiers from origin properties of all syntax objects
    (define origin-ids
      (for/fold ([ids '()])
                ([stx-node (in-list (syntax-search-everything expanded-stx))])
        (add-origin-property-identifiers stx-node phase ids)))
    
    ;; Collect identifiers from the expanded syntax tree
    (define expanded-ids
      (syntax-search expanded-stx
        #:literal-sets ([kernel-literals #:phase phase])
        
        ;; Phase mismatch - recurse with correct phase
        [(id:id _ ...)
         #:do [(define id-phase (syntax-property (attribute id) 'phase))]
         #:when (not (equal? id-phase phase))
         (loop this-syntax id-phase)]

        ;; Skip quote-syntax - no identifier usages inside
        [(quote-syntax _ ...) (stream)]
        
        ;; define-values: recurse into RHS only (LHS is bindings)
        [(define-values (_ ...) rhs)
         (recur (attribute rhs))]
        
        ;; define-syntaxes: recurse into RHS at phase+1 (LHS is bindings)
        [(define-syntaxes (_ ...) rhs)
         (loop (attribute rhs) (add1 phase))]
        
        ;; let-values/letrec-values: recurse into RHS and body (binding ids excluded by pattern)
        [((~or let-values letrec-values) ([(_ ...) rhs] ...) body ...)
         (apply stream-append (append (map recur (attribute rhs))
                                      (map recur (attribute body))))]
        
        ;; lambda: formals are bindings, recurse into body only
        [(#%plain-lambda _ body ...)
         (apply stream-append (map recur (attribute body)))]
        
        ;; case-lambda: formals are bindings, recurse into bodies only
        [(case-lambda [_ body ...] ...)
         (apply stream-append (map recur (append* (attribute body))))]
        
        ;; set!: the identifier is used, and recurse into RHS
        [(set! id:id rhs)
         (stream-cons (attribute id) (recur (attribute rhs)))]
        
        ;; #%top: the identifier is used
        [(#%top . id:id)
         (stream (attribute id))]
        
        ;; #%variable-reference with identifier
        [(#%variable-reference id:id)
         (stream (attribute id))]
        
        ;; #%variable-reference with #%top
        [(#%variable-reference (#%top . id:id))
         (stream (attribute id))]
        
        ;; Standalone identifier - this is a usage!
        [id:id
         #:when (identifier? this-syntax)
         (stream (attribute id))]))
    
    (stream-append origin-ids expanded-ids)))


(define (fully-expanded-syntax-binding-table stx)
  (define labeled-stx (syntax-label-id-phases (syntax-label-paths stx 'expanded-path)))
  
  ;; Create expanded-id-table with all bound identifiers initialized to empty usage lists
  (define table (fully-expanded-syntax-id-table labeled-stx))
  
  ;; For each usage, find its binding within the same phase and add it to the usage list
  (for ([used-id (in-stream (usage-site-identifiers labeled-stx))])
    (define used-phase (syntax-property used-id 'phase))
    (define used-expanded-id (expanded-identifier used-id used-phase))
    (define current-usages (expanded-id-table-ref table used-expanded-id #false))
    (when current-usages
      (expanded-id-table-set! table used-expanded-id (cons used-id current-usages))))
  
  table)


(define identifier-usage-analyzer
  (make-expansion-analyzer
   #:name 'identifier-usage-analyzer
   (λ (expanded-stx)
     (define table (fully-expanded-syntax-binding-table expanded-stx))
     (transduce (in-expanded-id-table table)
                (mapping
                 (λ (entry)
                   (define expanded-id (entry-key entry))
                   (define usages (entry-value entry))
                   (define bound-id (expanded-identifier-syntax expanded-id))
                   (define exp-path (syntax-property bound-id 'expanded-path))
                   (syntax-property-entry exp-path 'usage-count (length usages))))
                #:into into-syntax-property-bundle))))
