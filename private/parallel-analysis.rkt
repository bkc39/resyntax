#lang racket/base


;; Analyzes files in several processes. Processes are used instead of places because refactoring suites
;; may load native libraries that can only be loaded once per process.


(require racket/contract/base)


(provide
 (contract-out
  [analyze-in-processes
   (->* ((hash/c file-source? range-set?)
         #:suite-module module-path?
         #:suite-name symbol?
         #:timeout-ms exact-nonnegative-integer?
         #:job-count exact-positive-integer?)
        (#:rule-name (or/c symbol? #false)
         #:cache-directory (or/c path-string? #false)
         #:compile-first? boolean?)
        (listof string?))]))


(require compiler/find-exe
         racket/async-channel
         racket/match
         racket/port
         racket/string
         racket/system
         rebellion/collection/range-set
         resyntax/grimoire/source
         resyntax/private/analysis-cache
         resyntax/private/analysis-worker
         resyntax/private/logger)


(module+ test
  (require racket/file
           rackunit
           rebellion/base/comparator
           rebellion/base/range
           (submod "..")))


;@----------------------------------------------------------------------------------------------------


(struct task (path lines))


;; Returns what to print for each file, in order by path.
(define (analyze-in-processes sources
                              #:suite-module suite-module
                              #:suite-name suite-name
                              #:timeout-ms timeout-ms
                              #:job-count job-count
                              #:rule-name [rule-name #false]
                              #:cache-directory [cache-directory #false]
                              #:compile-first? [compile-first? #false])
  (define cache
    (and cache-directory
         (open-analysis-cache cache-directory
                              #:suite-module suite-module
                              #:configuration (list suite-module suite-name rule-name timeout-ms))))

  ;; False if there's no cache or the file has been deleted.
  (define (cache-key t)
    (with-handlers ([exn:fail:filesystem? (λ (_) #false)])
      (and cache (analysis-cache-key cache (task-path t) (task-lines t)))))

  (define tasks
    (for/list ([(source ranges) (in-hash sources)])
      (task (source-path source) (line-ranges->datum ranges))))

  (define cached-outputs
    (for*/hash ([t (in-list tasks)]
                [key (in-value (cache-key t))]
                [entry (in-value (and key (analysis-cache-ref cache key)))]
                #:when entry)
      (match-define (list output log) entry)
      (write-string log (current-error-port))
      (values (task-path t) output)))

  ;; Large files go first, so that the last file to finish isn't a large one that started late.
  (define remaining-tasks
    (sort (for/list ([t (in-list tasks)]
                     #:unless (hash-has-key? cached-outputs (task-path t)))
            t)
          >
          #:key (λ (t) (file-size (task-path t)))
          #:cache-keys? #true))

  (unless (hash-empty? cached-outputs)
    (log-resyntax-info "~a of ~a files haven't changed since they were last analyzed"
                       (hash-count cached-outputs)
                       (length tasks)))
  (when (and compile-first? (pair? remaining-tasks))
    (log-resyntax-info "--- compiling code ---")
    (compile-files (map task-path remaining-tasks) #:job-count job-count))
  (log-resyntax-info "--- analyzing code ---")

  (define worker-arguments
    (list (format "~s" suite-module)
          (symbol->string suite-name)
          (if rule-name (symbol->string rule-name) "")
          (number->string timeout-ms)))
  (define outputs (hash-copy cached-outputs))
  (run-tasks remaining-tasks
             worker-arguments
             #:job-count job-count
             #:cache-key cache-key
             #:handle-reply (λ (t key output log)
                              (write-string log (current-error-port))
                              (when (and key (not (had-problem? log)))
                                (analysis-cache-set! cache key (list output (without-progress log))))
                              (hash-set! outputs (task-path t) output)))

  (for/list ([path (in-list (sort (hash-keys outputs) path<?))])
    (hash-ref outputs path)))


;; Problems that may not happen again even if the file doesn't change, such as a timeout on a busy
;; machine or a required module that doesn't compile. Files that had one are analyzed again. A language
;; without a refactoring suite isn't such a problem.
(define problem-patterns
  (list #rx"timed out after"
        #rx"failed with error"
        #rx"refactoring attempt failed"
        #rx"does not compile"
        #rx"encountered an error"
        #px"could not load [^\n]*\n  language: [^\n]*\n  error:\n(?> *)(?!dynamic-require: unknown module)"))


(define (had-problem? log)
  (for/or ([pattern (in-list problem-patterns)])
    (regexp-match? pattern log)))


;; Warnings about a file are printed again when its results come from the cache.
(define (without-progress log)
  (regexp-replace* #px"(?m:^resyntax: analyzing [^\n]*\n)" log ""))


;; Compilation errors aren't raised because analyzing the file reports them.
(define (compile-files paths #:job-count job-count)
  (parameterize ([current-output-port (current-error-port)]
                 [current-input-port (open-input-string "")]
                 [current-subprocess-custodian-mode 'kill])
    (apply system*
           (find-exe)
           "-l-"
           "raco"
           "make"
           "-j"
           (number->string job-count)
           (map path->string paths)))
  (void))


;; Calls `handle-reply` with each task, its cache key, its output, and its log. The cache key is false if
;; the file changed while it was being analyzed.
(define (run-tasks tasks
                   worker-arguments
                   #:job-count job-count
                   #:cache-key cache-key
                   #:handle-reply handle-reply)
  (define queue (make-async-channel))
  (define replies (make-async-channel))
  (for ([t (in-list tasks)])
    (async-channel-put queue t))
  (define custodian (make-custodian))
  (dynamic-wind
   void
   (λ ()
     (parameterize ([current-custodian custodian]
                    [current-subprocess-custodian-mode 'kill])
       (for ([_ (in-range (min job-count (length tasks)))])
         (thread (λ () (run-worker queue replies worker-arguments #:cache-key cache-key)))))
     (for ([_ (in-list tasks)])
       (match (async-channel-get replies)
         [(? exn? e) (raise e)]
         [reply (apply handle-reply reply)])))
   (λ () (custodian-shutdown-all custodian))))


(define (run-worker queue replies worker-arguments #:cache-key cache-key)
  (with-handlers ([exn:fail? (λ (e) (async-channel-put replies e))])
    (define-values (process from-worker to-worker worker-errors)
      (apply subprocess
             #false
             #false
             #false
             (find-exe)
             "-W"
             "none"
             "-l-"
             "resyntax/private/analysis-worker"
             worker-arguments))
    (thread (λ () (copy-port worker-errors (current-error-port))))
    (let loop ()
      (define t (async-channel-try-get queue))
      (when t
        (match-define (task path lines) t)
        (define key (cache-key t))
        (writeln (list (path->string path) lines) to-worker)
        (flush-output to-worker)
        (define reply (read-reply from-worker))
        (when (eof-object? reply)
          (subprocess-wait process)
          (raise-user-error 'resyntax
                            "the process analyzing ~a exited with status ~a"
                            path
                            (subprocess-status process)))
        (async-channel-put replies (list* t (and (equal? (cache-key t) key) key) reply))
        (loop)))
    (close-output-port to-worker)))


(define (read-reply in)
  (if (regexp-match? (regexp-quote reply-marker) in 0 #false (current-error-port))
      (begin0 (read in)
        (read-line in))
      eof))


(module+ test

  (define all-lines (range-set (unbounded-range #:comparator natural<=>)))

  (define (call-with-files codes-by-name proc)
    (define directory (make-temporary-directory "resyntax-parallel-test-~a"))
    (for ([(name code) (in-hash codes-by-name)])
      (display-to-file code (build-path directory name)))
    (parameterize ([current-directory directory])
      (proc directory))
    (delete-directory/files directory))

  ;; Returns the outputs and what was printed to the error port.
  (define (analyze directory
                   names
                   #:cache-directory [cache-directory #false]
                   #:compile? [compile? #false]
                   #:job-count [job-count 2])
    (define errors (open-output-string))
    (define outputs
      (parameterize ([current-error-port errors])
        (analyze-in-processes (for/hash ([name (in-list names)])
                                (values (file-source (build-path directory name)) all-lines))
                              #:suite-module 'resyntax/default-recommendations
                              #:suite-name 'default-recommendations
                              #:rule-name 'nested-and-to-flat-and
                              #:timeout-ms 10000
                              #:job-count job-count
                              #:cache-directory cache-directory
                              #:compile-first? compile?)))
    (values outputs (get-output-string errors)))

  (define nested-and "#lang racket/base\n(define (f a b c)\n  (and a (and b c)))\n")
  (define flat-and "#lang racket/base\n(define (f a b c)\n  (and a b c))\n")

  (test-case "files are analyzed in separate processes"
    (call-with-files
     (hash "a.rkt" nested-and "b.rkt" flat-and "c.rkt" nested-and)
     (λ (directory)
       (define-values (outputs log) (analyze directory '("c.rkt" "b.rkt" "a.rkt")))
       (check-match outputs
                    (list (pregexp #px"a\\.rkt:3:2 \\[nested-and-to-flat-and\\]")
                          ""
                          (pregexp #px"c\\.rkt:3:2 \\[nested-and-to-flat-and\\]")))
       (for ([name (in-list '("a.rkt" "b.rkt" "c.rkt"))])
         (check-true (string-contains? log (format "analyzing ~a" (build-path directory name))))))))

  (test-case "no files"
    (define-values (outputs log) (analyze (current-directory) '()))
    (check-equal? outputs '()))

  (test-case "a process that exits early is an error"
    (call-with-files
     (hash "a.rkt" nested-and)
     (λ (directory)
       (check-exn
        #rx"the process analyzing .*a\\.rkt exited with status 1"
        (λ ()
          (parameterize ([current-error-port (open-output-nowhere)])
            (analyze-in-processes (hash (file-source (build-path directory "a.rkt")) all-lines)
                                  #:suite-module 'resyntax/no-such-module
                                  #:suite-name 'suite
                                  #:timeout-ms 10000
                                  #:job-count 1)))))))

  (test-case "unchanged files aren't analyzed again"
    (call-with-files
     (hash "a.rkt" nested-and "b.rkt" flat-and)
     (λ (directory)
       (define cache-directory (build-path directory "cache"))
       (define (analyze-again)
         (analyze directory '("a.rkt" "b.rkt") #:cache-directory cache-directory))
       (define-values (first-outputs first-log) (analyze-again))
       (define-values (second-outputs second-log) (analyze-again))
       (check-equal? second-outputs first-outputs)
       (check-equal? second-log "")
       (display-to-file flat-and (build-path directory "a.rkt") #:exists 'truncate)
       (define-values (third-outputs third-log) (analyze-again))
       (check-equal? third-outputs '("" ""))
       (check-true (string-contains? third-log "a.rkt"))
       (check-false (string-contains? third-log "b.rkt")))))

  (test-case "files that can't be analyzed are analyzed again"
    (call-with-files
     (hash "a.rkt" "#lang racket/base\n(require \"missing.rkt\")\n")
     (λ (directory)
       (define cache-directory (build-path directory "cache"))
       (for ([_ (in-range 2)])
         (define-values (outputs log)
           (analyze directory '("a.rkt") #:cache-directory cache-directory #:compile? #true))
         (check-equal? outputs '(""))
         (check-true (string-contains? log "encountered an error during initial analysis"))))))

  ;; A module that replaces the code in another file, or in its own, when it's expanded.
  (define (code-that-writes path code)
    (format "#lang racket/base\n~s\n~s\n; ~a\n"
            '(require (for-syntax racket/base))
            `(begin-for-syntax
               (with-output-to-file ,(path->string path) #:exists 'truncate (λ () (display ,code))))
            (make-string 100 #\x)))

  (test-case "a file that changes before it's analyzed is cached with its new code"
    (call-with-files
     (hash "a.rkt" nested-and)
     (λ (directory)
       (define target (build-path directory "a.rkt"))
       (define cache-directory (build-path directory "cache"))
       (display-to-file (code-that-writes target flat-and) (build-path directory "first.rkt"))
       (analyze directory '("first.rkt" "a.rkt") #:cache-directory cache-directory #:job-count 1)
       (check-equal? (file->string target) flat-and)
       (display-to-file nested-and target #:exists 'truncate)
       (define-values (outputs log) (analyze directory '("a.rkt") #:cache-directory cache-directory))
       (check-match outputs (list (pregexp "nested-and-to-flat-and"))))))

  (test-case "a file that changes while it's analyzed isn't cached"
    (call-with-files
     (hash)
     (λ (directory)
       (define target (build-path directory "a.rkt"))
       (define cache-directory (build-path directory "cache"))
       (display-to-file (code-that-writes target flat-and) target)
       (analyze directory '("a.rkt") #:cache-directory cache-directory)
       (check-equal? (file->string target) flat-and)
       (check-false (for/or ([path (in-directory cache-directory)])
                      (file-exists? path))))))

  (test-case "warnings about unchanged files are printed again"
    (call-with-files
     (hash "a.rkt" "#lang info\n(define name \"a\")\n")
     (λ (directory)
       (define cache-directory (build-path directory "cache"))
       (define-values (first-outputs first-log)
         (analyze directory '("a.rkt") #:cache-directory cache-directory))
       (define-values (second-outputs second-log)
         (analyze directory '("a.rkt") #:cache-directory cache-directory))
       (check-true (string-contains? first-log "because it's written in #lang info"))
       (check-equal? second-log first-log)
       (check-equal? second-outputs first-outputs)
       (check-true (for/or ([path (in-directory cache-directory)])
                     (file-exists? path))))))

  (test-case "files are compiled first"
    (call-with-files
     (hash "a.rkt" "#lang racket/base\n(require \"b.rkt\")\n" "b.rkt" flat-and)
     (λ (directory)
       (analyze directory '("a.rkt") #:compile? #true)
       (check-true (file-exists? (build-path directory "compiled" "b_rkt.zo")))))))
