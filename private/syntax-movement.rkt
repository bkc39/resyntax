#lang racket/base


(require racket/contract/base)


(provide
 (contract-out
  ; Returns a map of sorted sets of syntax paths. Unfortunately I haven't implemented sorted map and
  ; set contracts.
  [syntax-movement-table (-> syntax? immutable-sorted-map?)]))


(require rebellion/collection/sorted-map
         rebellion/collection/sorted-set
         resyntax/private/syntax-neighbors
         resyntax/grimoire/syntax-path
         resyntax/private/syntax-traversal)


(module+ test
  (require (submod "..")
           rackunit))


;@----------------------------------------------------------------------------------------------------


; Traverses a syntax object `result-stx`, searching for all syntax objects that have a
; syntax-original-path, then returns a table mapping each original path to the set of paths in
; `result-stx` that corresponded to that original path. If `result-stx` is fully expanded syntax, this
; amounts to returning a table mapping each (path-based) position in the original unexpanded syntax to
; the set of positions in the fully expanded syntax which that original syntax expanded into. Note
; that each input path maps to a set of output paths instead of a single path because macros can
; duplicate forms. The returned table is in the form of an immutable sorted map of syntax paths to
; sorted sets of syntax paths.
(define (syntax-movement-table result-stx)
  
  (define final-paths-by-original-path (make-hash))
  (syntax-for-each-subform
   (syntax-label-paths result-stx 'final-syntax-path)
   (λ (stx)
     (define original-path (syntax-original-path stx))
     (when original-path
       (hash-update! final-paths-by-original-path
                     original-path
                     (λ (final-paths) (cons (syntax-property stx 'final-syntax-path) final-paths))
                     '()))))
  (define no-paths (sorted-set #:comparator syntax-path<=>))
  (apply sorted-map
         #:key-comparator syntax-path<=>
         (for*/list ([(original-path final-paths) (in-hash final-paths-by-original-path)]
                     [final-path-set (in-value (for/fold ([path-set no-paths])
                                                         ([final-path (in-list final-paths)])
                                                 (sorted-set-add path-set final-path)))]
                     [key-or-value (in-list (list original-path final-path-set))])
           key-or-value)))


(module+ test
  (test-case "syntax-movement-table smoke test"
    (define orig-stx
      (syntax-label-original-paths
       #'(module foo racket/base
           (void))))
    (define expanded-stx (expand orig-stx))

    (define table (syntax-movement-table expanded-stx))

    (define expected-table
      (sorted-map
       #:key-comparator syntax-path<=>
       
       ; (module ...)
       root-syntax-path
       (sorted-set root-syntax-path (syntax-path (list 3)) #:comparator syntax-path<=>)

       ; module
       (syntax-path (list 0))
       (sorted-set (syntax-path (list 0)) #:comparator syntax-path<=>)

       ; foo
       (syntax-path (list 1))
       (sorted-set (syntax-path (list 1)) #:comparator syntax-path<=>)

       ; racket/base
       (syntax-path (list 2))
       (sorted-set (syntax-path (list 2)) #:comparator syntax-path<=>)

       ; (void)
       (syntax-path (list 3))
       (sorted-set (syntax-path (list 3 2)) #:comparator syntax-path<=>)

       ; void
       (syntax-path (list 3 0))
       (sorted-set (syntax-path (list 3 2 1)) #:comparator syntax-path<=>)))

    (check-equal? table expected-table)))
