#lang racket/base


(require racket/contract/base)


(provide
 (contract-out
  [variable-mutability-analyzer expansion-analyzer?]))


(require racket/list
         racket/match
         racket/stream
         rebellion/collection/entry
         resyntax/default-recommendations/analyzers/private/expanded-id-table
         resyntax/private/analyzer
         resyntax/grimoire/syntax-path
         resyntax/grimoire/syntax-property-bundle
         resyntax/private/syntax-traversal
         syntax/id-table
         syntax/parse)


(module+ test
  (require (submod "..")
           rackunit))


;@----------------------------------------------------------------------------------------------------


(define (mutated-variables expanded-stx)
  (let loop ([expanded-stx expanded-stx] [phase 0])
    (syntax-search expanded-stx
      #:literal-sets ([kernel-literals #:phase phase])
      [(id:id _ ...)
       #:do [(define id-phase (syntax-property (attribute id) 'phase))]
       #:when (not (equal? id-phase phase))
       (loop this-syntax id-phase)]
      [(quote-syntax _ ...) (stream)]
      [(set! id:id expr)
       (stream-cons (attribute id) (mutated-variables (attribute expr)))])))


(define (variable-mutability stx)
  (define labeled-stx (syntax-label-id-phases (syntax-label-paths stx 'expanded-path)))
  
  ;; Create table and initialize all bound identifiers with 'immutable
  (define variable-table (make-expanded-id-table))
  (for ([id (in-stream (binding-site-identifiers labeled-stx))])
    (define phase (syntax-property id 'phase))
    (expanded-id-table-set! variable-table (expanded-identifier id phase) 'immutable))
  
  ;; Mark mutated variables as 'mutable
  (for ([id (in-stream (mutated-variables labeled-stx))])
    (define phase (syntax-property id 'phase))
    (expanded-id-table-set! variable-table (expanded-identifier id phase) 'mutable))
  
  (sequence->syntax-property-bundle
   (for/list ([e (in-stream (in-expanded-id-table variable-table))])
     (define id (expanded-identifier-syntax (entry-key e)))
     (define path (syntax-property id 'expanded-path))
     (syntax-property-entry path 'variable-mutability (entry-value e)))))


(define variable-mutability-analyzer
  (make-expansion-analyzer variable-mutability #:name 'variable-mutability-analyzer))


(module+ test
  (test-case "variable-mutability-analyzer"

    (test-case "empty module"
      (define stx #'(module foo racket/base))
      (define props (expansion-analyze variable-mutability-analyzer (expand stx)))
      (check-equal? props (syntax-property-bundle)))))
