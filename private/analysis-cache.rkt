#lang racket/base


;; Remembers what was printed about a file, so that `resyntax analyze --cache` can skip files that
;; haven't changed. An entry's key covers the file's text, the lines analyzed, and the code of
;; Resyntax and of the refactoring suite, including the modules that the suite requires by relative path
;; or from its own directory. It doesn't cover the modules that the file requires, so an entry stays
;; valid when a macro that the file uses changes.


(require racket/contract/base)


(provide
 (contract-out
  [analysis-cache? (-> any/c boolean?)]
  [open-analysis-cache
   (-> path-string? #:suite-module module-path? #:configuration any/c analysis-cache?)]
  [analysis-cache-key (-> analysis-cache? complete-path? any/c string?)]
  [analysis-cache-ref (-> analysis-cache? string? (or/c (listof string?) #false))]
  [analysis-cache-set! (-> analysis-cache? string? (listof string?) void?)]
  [module-path-file (-> module-path? (or/c path? #false))]))


(require file/sha1
         racket/file
         racket/list
         racket/match
         racket/path
         racket/string
         syntax/modresolve)


(module+ test
  (require rackunit
           (submod "..")))


;@----------------------------------------------------------------------------------------------------


(define max-entry-age-seconds (* 30 24 60 60))


(struct analysis-cache (directory configuration-digest))


;; The suite's module must already be declared.
(define (open-analysis-cache directory #:suite-module suite-module #:configuration configuration)
  (make-directory* directory)
  (delete-old-entries directory)
  (define suite-file (module-path-file suite-module))
  (analysis-cache directory
                  (digest (list (version)
                                (system-type 'vm)
                                (map file-digest (resyntax-source-files))
                                (map file-digest (if suite-file (suite-source-files suite-file) '()))
                                (portable (format "~s" configuration))))))


(define (analysis-cache-key cache path lines)
  (digest (list (analysis-cache-configuration-digest cache)
                (portable (path->string path))
                lines
                (file-digest path))))


(define (analysis-cache-ref cache key)
  (define path (entry-path cache key))
  (with-handlers ([exn:fail:filesystem? (λ (_) #false)])
    (define strings (map unportable (file->value path)))
    (file-or-directory-modify-seconds path (current-seconds))
    strings))


(define (analysis-cache-set! cache key strings)
  (define path (entry-path cache key))
  (make-directory* (path-only path))
  (call-with-atomic-output-file path (λ (out _) (write (map portable strings) out) (void))))


(define (entry-path cache key)
  (build-path (analysis-cache-directory cache) (substring key 0 2) (substring key 2)))


(define (delete-old-entries directory)
  (define oldest (- (current-seconds) max-entry-age-seconds))
  (with-handlers ([exn:fail:filesystem? void])
    (for ([path (in-directory directory)]
          #:when (file-exists? path)
          #:when (< (file-or-directory-modify-seconds path) oldest))
      (delete-file path))))


;; Checkouts of the same code share entries, so entries can't mention where a checkout is.
(define checkout-placeholder "@resyntax-checkout@/")


(define (checkout-prefix)
  (path->string (path->directory-path (current-directory))))


(define (portable str)
  (string-replace str (checkout-prefix) checkout-placeholder))


(define (unportable str)
  (string-replace str checkout-placeholder (checkout-prefix)))


(define (digest v)
  (bytes->hex-string (sha256-bytes (string->bytes/utf-8 (format "~s" v)))))


(define (file-digest path)
  (bytes->hex-string (call-with-input-file path sha256-bytes)))


(define (resyntax-source-files)
  (for/list ([path (in-directory (collection-path "resyntax"))]
             #:when (path-has-extension? path #".rkt"))
    path))


;; The suite's file, and every file it reaches through requires of relative paths or of files in its own
;; directory or below.
(define (suite-source-files suite-file)
  (define directory (path->string (path-only (simplify-path suite-file))))
  (define files
    (let loop ([path (simplify-path suite-file)] [seen (hash)])
      (for*/fold ([seen (hash-set seen path #true)])
                 ([phase-imports (in-list (module->imports path))]
                  [import (in-list (rest phase-imports))])
        (define import-file (resolved-module-file (resolve-module-path-index import path)))
        (define suite-import
          (and import-file
               (let ([file (simplify-path import-file)])
                 (and (or (relative-import? import) (string-prefix? (path->string file) directory))
                      file))))
        (if (and suite-import (not (hash-has-key? seen suite-import)))
            (loop suite-import seen)
            seen))))
  (sort (hash-keys files) path<?))


(define (relative-import? import)
  (define-values (module-path _) (module-path-index-split import))
  (match module-path
    [(? string?) #true]
    [(list 'submod (and (? string?) (not "." "..")) _ ...) #true]
    [_ #false]))


;; The file that a module is in, if it's in one.
(define (module-path-file module-path)
  (resolved-module-file (resolve-module-path module-path #false)))


(define (resolved-module-file resolved)
  (match resolved
    [(? path? path) path]
    [(list 'submod (? path? path) _ ...) path]
    [_ #false]))


(module+ test

  (define suite-module 'resyntax/default-recommendations)

  (define (call-in-checkout code proc)
    (define directory (make-temporary-directory "resyntax-cache-test-~a"))
    (define path (build-path directory "code.rkt"))
    (display-to-file code path)
    (parameterize ([current-directory directory])
      (proc path))
    (delete-directory/files directory))

  (define (report path)
    (list (format "resyntax: ~a:1:0 [rule]" path) "a \"warning\"\n"))

  (define (open-test-cache directory [configuration 'configuration])
    (dynamic-require suite-module #false)
    (open-analysis-cache directory #:suite-module suite-module #:configuration configuration))

  (test-case "analysis cache"
    (define directory (make-temporary-directory "resyntax-cache-test-~a"))
    (define code "#lang racket/base\n")
    (define cache (open-test-cache directory))
    (call-in-checkout
     code
     (λ (path)
       (define key (analysis-cache-key cache path 'lines))
       (check-false (analysis-cache-ref cache key))
       (analysis-cache-set! cache key (report path))
       (check-equal? (analysis-cache-ref cache key) (report path))
       (check-not-equal? (analysis-cache-key cache path 'other-lines) key)
       (check-not-equal? (analysis-cache-key (open-test-cache directory 'other) path 'lines) key)))

    (test-case "entries are shared between checkouts"
      (call-in-checkout
       code
       (λ (path)
         (define key (analysis-cache-key cache path 'lines))
         (check-equal? (analysis-cache-ref cache key) (report path)))))

    (test-case "changed files have different keys"
      (call-in-checkout
       "#lang racket/base\n(void)\n"
       (λ (path)
         (check-false (analysis-cache-ref cache (analysis-cache-key cache path 'lines))))))

    (test-case "old entries are deleted"
      (for ([path (in-directory directory)]
            #:when (file-exists? path))
        (file-or-directory-modify-seconds path 0))
      (open-test-cache directory)
      (check-false (for/or ([path (in-directory directory)])
                     (file-exists? path))))

    (delete-directory/files directory))

  (test-case "suite source files"
    (define directory (simplify-path (make-temporary-directory "resyntax-cache-test-~a")))
    (make-directory* (build-path directory "lint"))
    (define suite-file (build-path directory "lint" "suite.rkt"))
    (define rules-file (build-path directory "lint" "rules.rkt"))
    (define more-rules-file (build-path directory "lint" "more-rules.rkt"))
    (define other-rules-file (build-path directory "other-rules.rkt"))
    (display-to-file
     (format "#lang racket/base\n~s\n"
             `(require "rules.rkt"
                       (file ,(path->string more-rules-file))
                       (submod "../other-rules.rkt" m)
                       racket/list))
     suite-file)
    (display-to-file "#lang racket/base\n(module+ test (require (submod \"..\")))\n" rules-file)
    (display-to-file "#lang racket/base\n" more-rules-file)
    (display-to-file "#lang racket/base\n(module m racket/base)\n" other-rules-file)
    (dynamic-require suite-file #false)
    (check-equal? (suite-source-files suite-file)
                  (sort (list rules-file more-rules-file suite-file other-rules-file) path<?))
    (delete-directory/files directory)))
