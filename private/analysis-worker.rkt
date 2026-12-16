#lang racket/base


;; The process that `resyntax analyze --jobs` starts copies of. It reads tasks from standard input until
;; there are no more, and writes one reply to standard output for each. The other end is in
;; resyntax/private/parallel-analysis.


(require racket/contract/base)


(provide
 (contract-out
  [reply-marker string?]
  [line-ranges->datum (-> range-set? list?)]
  [datum->line-ranges (-> list? range-set?)]))


(require racket/logging
         racket/match
         racket/port
         rebellion/base/comparator
         rebellion/base/range
         rebellion/collection/range-set
         resyntax
         resyntax/base
         resyntax/grimoire/source
         resyntax/private/refactoring-result
         resyntax/private/result-display)


(module+ test
  (require rackunit
           (submod "..")))


;@----------------------------------------------------------------------------------------------------


;; Replies are found by this marker because native code loaded by a refactoring suite or an analyzed
;; module may print to the same standard output.
(define reply-marker "@resyntax-reply ")


(define (line-ranges->datum ranges)
  (for/list ([r (in-range-set ranges)])
    (list (bound->datum (range-lower-bound r)) (bound->datum (range-upper-bound r)))))


(define (datum->line-ranges datum)
  (for/fold ([ranges (range-set #:comparator natural<=>)])
            ([bounds (in-list datum)])
    (match-define (list lower upper) bounds)
    (range-set-add ranges
                   (range (datum->bound lower) (datum->bound upper) #:comparator natural<=>))))


(define (bound->datum bound)
  (cond
    [(unbounded? bound) #false]
    [(equal? (range-bound-type bound) inclusive) (list 'inclusive (range-bound-endpoint bound))]
    [else (list 'exclusive (range-bound-endpoint bound))]))


(define (datum->bound datum)
  (match datum
    [#false unbounded]
    [(list 'inclusive endpoint) (inclusive-bound endpoint)]
    [(list 'exclusive endpoint) (exclusive-bound endpoint)]))


(module+ test
  (test-case "line ranges survive a round trip"
    (define (check-round-trip . ranges)
      (define lines (range-set-add-all (range-set #:comparator natural<=>) ranges))
      (check-equal? (datum->line-ranges (line-ranges->datum lines)) lines))
    (check-round-trip)
    (check-round-trip (unbounded-range #:comparator natural<=>))
    (check-round-trip (closed-open-range 1 4 #:comparator natural<=>)
                      (closed-range 8 9 #:comparator natural<=>))))


(define (load-suite module-path suite-name rule-name)
  (define suite
    (dynamic-require (read (open-input-string module-path)) (string->symbol suite-name)))
  (if (equal? rule-name "")
      suite
      (refactoring-suite #:name (object-name suite)
                         #:rules (for/list ([rule (in-list (refactoring-suite-rules suite))]
                                            #:when (equal? (object-name rule)
                                                           (string->symbol rule-name)))
                                   rule))))


(define (analyze-file path lines #:suite suite #:timeout-ms timeout-ms)
  (define result-set
    (resyntax-analyze (file-source path) #:suite suite #:lines lines #:timeout-ms timeout-ms))
  (with-output-to-string
    (λ () (for-each display-refactoring-result (refactoring-result-set-results result-set)))))


(module+ main
  (match-define (vector module-path suite-name rule-name timeout) (current-command-line-arguments))
  (define replies (current-output-port))
  (parameterize ([current-output-port (current-error-port)])
    (define suite (load-suite module-path suite-name rule-name))
    (for ([task (in-port read)])
      (match-define (list path lines) task)
      (define log (open-output-string))
      (define output
        (with-logging-to-port log
          (λ ()
            (analyze-file (string->path path)
                          (datum->line-ranges lines)
                          #:suite suite
                          #:timeout-ms (string->number timeout)))
          #:logger (current-logger)
          'info 'resyntax
          'error))
      (fprintf replies "~a~s\n" reply-marker (list output (get-output-string log)))
      (flush-output replies))))
