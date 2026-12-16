#lang racket/base


(require racket/contract/base)


(provide
 (contract-out
  [display-refactoring-result (-> refactoring-result? void?)]))


(require racket/format
         resyntax/grimoire/source
         resyntax/private/refactoring-result
         resyntax/private/string-indent
         resyntax/private/syntax-replacement)


;@----------------------------------------------------------------------------------------------------


(define (display-refactoring-result result)
  (define path
    (source-path (syntax-replacement-source (refactoring-result-syntax-replacement result))))
  (define line (refactoring-result-original-line result))
  (define column (refactoring-result-original-column result))
  (printf "resyntax: ~a:~a:~a [~a]\n" path line column (refactoring-result-rule-name result))
  (printf "\n\n~a\n" (string-indent (refactoring-result-message result) #:amount 2))
  (define old-code (refactoring-result-original-code result))
  (define new-code (refactoring-result-new-code result))
  (printf "\n\n~a\n\n\n~a\n\n\n"
          (string-indent (~a old-code) #:amount 2)
          (string-indent (~a new-code) #:amount 2)))
