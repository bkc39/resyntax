#lang racket/base


(require racket/contract/base)


(provide
 (contract-out
  [oneline-syntax? (-> any/c boolean?)]
  [multiline-syntax? (-> any/c boolean?)]))


(require resyntax/private/syntax-traversal)


(module+ test
  (require rackunit
           rebellion/private/static-name
           (submod "..")))


;@----------------------------------------------------------------------------------------------------


(define (oneline-syntax? v)
  (and (syntax? v) (eq? (syntax-line-spread v) 'one)))


(define (multiline-syntax? v)
  (and (syntax? v) (eq? (syntax-line-spread v) 'many)))


(define no-line (string->uninterned-symbol "no-line"))


;; Whether the atoms in `stx` are on one line, on many lines, or nonexistent ('none). Stops at the
;; first atom that's on a different line from the atoms before it.
(define (syntax-line-spread stx)
  (let/ec return
    (define seen-line no-line)
    (syntax-for-each-subform
     stx
     (λ (subform)
       (when (syntax-atom? subform)
         (define line (syntax-line subform))
         (cond
           [(eq? seen-line no-line) (set! seen-line line)]
           [(not (equal? seen-line line)) (return 'many)]))))
    (if (eq? seen-line no-line) 'none 'one)))


(define (syntax-atom? stx)
  (define datum (syntax-e stx))
  (or (symbol? datum)
      (number? datum)
      (string? datum)
      (boolean? datum)
      (regexp? datum)
      (keyword? datum)))


(module+ test
  (test-case (name-string oneline-syntax?)
    (check-true (oneline-syntax? #'a))
    (check-true (oneline-syntax? #'(a b c)))
    (check-false (oneline-syntax? #'(a
                                     b
                                     c)))
    (check-false (oneline-syntax? #'(1
                                     2
                                     3))))

  (test-case (name-string multiline-syntax?)
    (check-false (multiline-syntax? #'a))
    (check-false (multiline-syntax? #'(a b c)))
    (check-true (multiline-syntax? #'(a
                                      b
                                      c)))
    (check-true (multiline-syntax? #'(1
                                      2
                                      3)))
    (check-true (multiline-syntax? #'(a
                                      #rx"b")))
    (check-false (multiline-syntax? #'(a
                                       #rx#"b")))))
