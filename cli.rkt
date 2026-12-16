#lang racket/base


(require compiler/cm
         fancy-app
         json
         racket/cmdline
         racket/logging
         racket/match
         racket/path
         racket/port
         rebellion/base/comparator
         rebellion/base/range
         rebellion/collection/entry
         rebellion/collection/hash
         rebellion/collection/list
         rebellion/collection/multiset
         rebellion/collection/range-set
         rebellion/collection/vector/builder
         rebellion/streaming/reducer
         rebellion/streaming/transducer
         rebellion/type/enum
         rebellion/type/record
         resyntax
         resyntax/base
         resyntax/default-recommendations
         resyntax/grimoire/source-group
         resyntax/private/analysis-cache
         resyntax/private/github
         resyntax/private/parallel-analysis
         resyntax/private/refactoring-result
         resyntax/private/result-display)


(module+ test
  (require racket/file
           rackunit))


;@----------------------------------------------------------------------------------------------------


(define-enum-type resyntax-output-format (plain-text github-pull-request-review git-commit-message json))
(define-enum-type resyntax-fix-method (modify-files create-multiple-git-commits))
(define-record-type resyntax-analyze-options
  (targets
   suite
   suite-module
   suite-name
   selected-rule
   output-format
   output-destination
   analyzer-timeout-ms
   job-count
   cache-directory
   compile-first?))


(define-record-type resyntax-fix-options
  (targets
   suite
   fix-method
   output-format
   max-fixes
   max-modified-files
   max-modified-lines
   max-pass-count
   analyzer-timeout-ms))


(define all-lines (range-set (unbounded-range #:comparator natural<=>)))


(define (resyntax-analyze-parse-command-line)
  (define targets (make-vector-builder))
  (define suite-module 'resyntax/default-recommendations)
  (define suite-name 'default-recommendations)
  (define selected-rule #false)
  (define output-format plain-text)
  (define output-destination 'console)
  (define analyzer-timeout-ms 10000)
  (define job-count 1)
  (define cache-directory #false)
  (define compile-first? #false)

  (command-line
   #:program "resyntax analyze"

   #:multi

   ("--file"
    filepath
    "A file to analyze."
    (vector-builder-add targets (single-source-group filepath all-lines)))

   ("--directory"
    dirpath
    "A directory to analyze, including subdirectories."
    (vector-builder-add targets (directory-source-group dirpath)))

   ("--package"
    pkgname
    "An installed package to analyze."
    (vector-builder-add targets (package-source-group pkgname)))

   ("--local-git-repository"
    repopath baseref
    "A Git repository to search for modified files to analyze. The repopath argument is a directory
path to the root of a Git repository, and the baseref argument is a Git reference (in the form \
\"remotename/branchname\") to use as the base state of the repository. Any files that have been \
changed relative to baseref are analyzed."
    (vector-builder-add targets (git-repository-source-group repopath baseref)))

   #:once-each

   ("--refactoring-suite"
    modpath
    suite-name-string
    "The refactoring suite to analyze code with."
    (set! suite-module (read (open-input-string modpath)))
    (set! suite-name (read (open-input-string suite-name-string))))

   ("--refactoring-rule"
    rule-name
    "Only use this refactoring rule from the refactoring suite, instead of all of the suite's rules."
    (define rule-sym (string->symbol rule-name))
    (set! selected-rule rule-sym))

   ("--analyzer-timeout"
    timeout-ms
    "The timeout in milliseconds for expansion analyzers. Defaults to 10000 (10 seconds)."
    (set! analyzer-timeout-ms (string->number timeout-ms)))

   ("--jobs"
    jobs
    "The number of files to analyze at the same time, each in its own process. Defaults to 1."
    (define parsed-jobs (string->number jobs))
    (unless (exact-positive-integer? parsed-jobs)
      (raise-user-error 'resyntax "--jobs must be a positive integer, given: ~a" jobs))
    (set! job-count parsed-jobs))

   ("--cache"
    dirpath
    "A directory to remember results in. Files that haven't changed since they were last analyzed are \
skipped, and their earlier results are printed again."
    (set! cache-directory (simple-form-path dirpath)))

   ("--make"
    "Compile the refactoring suite and the files with raco make before analyzing them. Analysis is much \
slower when the modules that a file requires aren't compiled."
    (set! compile-first? #true))

   ("--output-to-file"
    outputpath
    "Store results in a file instead of printing them to the console."
    (set! output-destination (simple-form-path outputpath)))

   ("--output-as-github-review"
    "Report results by leaving a GitHub review on the pull request currently being analyzed, as \
determined by the GITHUB_REPOSITORY and GITHUB_REF environment variables."
    (set! output-format github-pull-request-review)))

  (when compile-first?
    (compile-suite suite-module))
  (define suite (dynamic-require suite-module suite-name))
  (define filtered-suite
    (if selected-rule
        (refactoring-suite
         #:name (object-name suite)
         #:rules (for/list ([rule (in-list (refactoring-suite-rules suite))]
                            #:when (equal? (object-name rule) selected-rule))
                   rule))
        suite))

  (define options
    (resyntax-analyze-options
     #:targets (build-vector targets)
     #:suite filtered-suite
     #:suite-module suite-module
     #:suite-name suite-name
     #:selected-rule selected-rule
     #:output-format output-format
     #:output-destination output-destination
     #:analyzer-timeout-ms analyzer-timeout-ms
     #:job-count job-count
     #:cache-directory cache-directory
     #:compile-first? compile-first?))
  (when (and (resyntax-analyze-options-use-processes? options)
             (equal? output-format github-pull-request-review))
    (raise-user-error
     'resyntax
     "--output-as-github-review can't be combined with --jobs, --cache, or --make"))
  options)


;; A suite's old bytecode is loaded even if Resyntax has changed since it was compiled, in which case the
;; suite's rules and analyzers may fail in confusing ways.
(define (compile-suite suite-module)
  (define file (module-path-file suite-module))
  (when file
    (managed-compile-zo file)))


(define (resyntax-analyze-options-use-processes? options)
  (or (> (resyntax-analyze-options-job-count options) 1)
      (resyntax-analyze-options-compile-first? options)
      (path? (resyntax-analyze-options-cache-directory options))))


(define (resyntax-fix-parse-command-line)
  (define targets (make-vector-builder))
  (define suite default-recommendations)
  (define selected-rule #false)
  (define (add-target! target)
    (vector-builder-add targets target))
  (define fix-method modify-files)
  (define output-format plain-text)
  (define max-fixes +inf.0)
  (define max-pass-count 10)
  (define max-modified-files +inf.0)
  (define max-modified-lines +inf.0)
  (define analyzer-timeout-ms 10000)

  (command-line
   #:program "resyntax fix"

   #:multi

   ("--file" filepath "A file to fix." (add-target! (single-source-group filepath all-lines)))

   ("--directory"
    dirpath
    "A directory to fix, including subdirectories."
    (add-target! (directory-source-group dirpath)))
   
   ("--package"
    pkgname
    "An installed package to fix."
    (add-target! (package-source-group pkgname)))
   
   ("--local-git-repository"
    repopath baseref
    "A Git repository to search for modified files to fix. The repopath argument is a directory
path to the root of a Git repository, and the baseref argument is a Git reference (in the form \
\"remotename/branchname\") to use as the base state of the repository. Any files that have been \
changed relative to baseref are analyzed and fixed."
    (add-target! (git-repository-source-group repopath baseref)))

   #:once-each

   ("--create-multiple-commits"
    "Modify files by creating a series of individual Git commits."
    (set! fix-method create-multiple-git-commits))

   ("--output-as-commit-message"
    "Report results in the form of a Git commit message printed to stdout."
    (set! output-format git-commit-message))

   ("--output-as-json"
    "Report results in the form of a JSON object printed to stdout."
    (set! output-format json))

   ("--refactoring-suite"
    modpath
    suite-name
    "The refactoring suite to analyze code with."
    (define parsed-modpath (read (open-input-string modpath)))
    (define parsed-suite-name (read (open-input-string suite-name)))
    (set! suite (dynamic-require parsed-modpath parsed-suite-name)))

   ("--refactoring-rule"
    rule-name
    "Only use this refactoring rule from the refactoring suite, instead of all of the suite's rules."
    (define rule-sym (string->symbol rule-name))
    (set! selected-rule rule-sym))

   ("--analyzer-timeout"
    timeout-ms
    "The timeout in milliseconds for expansion analyzers. Defaults to 10000 (10 seconds)."
    (set! analyzer-timeout-ms (string->number timeout-ms)))

   ("--max-pass-count"
    passcount
    "The maximum number of times Resyntax will fix each file. By default, Resyntax runs at most 10 \
passes over each file (or fewer, if no fixes would be made by additional passes). Multiple passes \
are needed when applying a fix unlocks further fixes."
    (set! max-pass-count (string->number passcount)))

   ("--max-fixes"
    fixlimit
    "The maximum number of fixes to apply. If not specified, all fixes found will be applied."
    (set! max-fixes (string->number fixlimit)))

   ("--max-modified-files"
    modifiedlimit
    "The maximum number of files to modify. If not specified, fixes will be applied to all files."
    (set! max-modified-files (string->number modifiedlimit)))

   ("--max-modified-lines"
    modifiedlines
    "The maximum number of lines to modify. If not specified, no line limit is applied."
    (set! max-modified-lines (string->number modifiedlines))))

  (when selected-rule
    (define filtered-suite
      (refactoring-suite
       #:name (object-name suite)
       #:rules (for/list ([rule (in-list (refactoring-suite-rules suite))]
                          #:when (equal? (object-name rule) selected-rule))
                 rule)))
    (set! suite filtered-suite))

  (resyntax-fix-options #:targets (build-vector targets)
                        #:suite suite
                        #:fix-method fix-method
                        #:output-format output-format
                        #:max-fixes max-fixes
                        #:max-modified-files max-modified-files
                        #:max-modified-lines max-modified-lines
                        #:max-pass-count max-pass-count
                        #:analyzer-timeout-ms analyzer-timeout-ms))


(define (resyntax-run)
  (command-line
   #:program "resyntax"

   #:usage-help
   "\n<command> is one of

\tanalyze
\tfix

For help on these, use 'analyze --help' or 'fix --help'."

   #:ps "\nSee https://docs.racket-lang.org/resyntax/index.html for details."
   #:args (command . leftover-args)
   (define leftover-arg-vector (vector->immutable-vector (list->vector leftover-args)))

   (define (call-command command-thunk)
     (parameterize ([current-command-line-arguments leftover-arg-vector])
       (with-logging-to-port (current-error-port)
         command-thunk
         #:logger (current-logger)
         'info 'resyntax
         'error)))

   (match command
     ["analyze" (call-command resyntax-analyze-run)]
     ["fix" (call-command resyntax-fix-run)])))


(define (resyntax-analyze-run)
  (define options (resyntax-analyze-parse-command-line))
  (define target-group (source-group-union-all (resyntax-analyze-options-targets options)))
  (define sources (source-group-resolve target-group))
  (define display-results
    (if (resyntax-analyze-options-use-processes? options)
        (analyze-for-display/processes sources options)
        (analyze-for-display sources options)))

  (match (resyntax-analyze-options-output-destination options)
    ['console
     (displayln "resyntax: --- displaying results ---")
     (display-results)]
    [(? path? output-path)
     (displayln "resyntax: --- writing results to file ---")
     (with-output-to-file output-path display-results #:mode 'text)]))


;; Analyzes the sources, and returns a procedure that displays the results.
(define (analyze-for-display sources options)
  (define analysis
    (resyntax-analyze-all sources
                          #:suite (resyntax-analyze-options-suite options)
                          #:max-passes 1
                          #:timeout-ms (resyntax-analyze-options-analyzer-timeout-ms options)))
  (define results
    (transduce (resyntax-analysis-all-results analysis)
               (append-mapping in-hash-values)
               (append-mapping refactoring-result-set-results)
               #:into into-list))
  (λ ()
    (match (resyntax-analyze-options-output-format options)
      [(== plain-text) (for-each display-refactoring-result results)]
      [(== github-pull-request-review)
       (define req (refactoring-results->github-review results #:file-count (hash-count sources)))
       (write-json (github-review-request-jsexpr req))])))


(define (analyze-for-display/processes sources options)
  (define outputs
    (analyze-in-processes sources
                          #:suite-module (resyntax-analyze-options-suite-module options)
                          #:suite-name (resyntax-analyze-options-suite-name options)
                          #:rule-name (resyntax-analyze-options-selected-rule options)
                          #:timeout-ms (resyntax-analyze-options-analyzer-timeout-ms options)
                          #:job-count (resyntax-analyze-options-job-count options)
                          #:cache-directory (resyntax-analyze-options-cache-directory options)
                          #:compile-first? (resyntax-analyze-options-compile-first? options)))
  (λ () (for-each write-string outputs)))


(define (resyntax-fix-run)
  (define options (resyntax-fix-parse-command-line))
  (define fix-method (resyntax-fix-options-fix-method options))
  (define output-format (resyntax-fix-options-output-format options))
  (define target-group (source-group-union-all (resyntax-fix-options-targets options)))
  (define sources (source-group-resolve target-group))
  (define max-modified-files (resyntax-fix-options-max-modified-files options))
  (define max-modified-lines (resyntax-fix-options-max-modified-lines options))
  (define analysis
    (resyntax-analyze-all sources
                          #:suite (resyntax-fix-options-suite options)
                          #:max-fixes (resyntax-fix-options-max-fixes options)
                          #:max-passes (resyntax-fix-options-max-pass-count options)
                          #:max-modified-sources max-modified-files
                          #:max-modified-lines max-modified-lines
                          #:timeout-ms (resyntax-fix-options-analyzer-timeout-ms options)))
  (match fix-method
    [(== modify-files)
     (resyntax-analysis-write-file-changes! analysis)]
    [(== create-multiple-git-commits)
     (resyntax-analysis-commit-fixes! analysis)])
  (match output-format
    [(== git-commit-message)
     (resyntax-fix-print-git-commit-message analysis)]
    [(== json)
     (resyntax-fix-print-json analysis)]
    [(== plain-text)
     (resyntax-fix-print-plain-text-summary analysis)]))


(define (resyntax-fix-print-git-commit-message analysis)
  (define total-fixes (resyntax-analysis-total-fixes analysis))
  (define total-files (resyntax-analysis-total-sources-modified analysis))
  (define fix-counts-by-rule
    (transduce (in-hash-entries (multiset-frequencies (resyntax-analysis-rules-applied analysis)))
               (sorting #:key entry-value #:descending? #true)
               #:into into-list))
  (define issue-string (if (> total-fixes 1) "issues" "issue"))
  (define file-string (if (> total-files 1) "files" "file"))
  (if (zero? total-fixes)
      (displayln "Resyntax found no issues.")
      (printf "Resyntax fixed ~a ~a in ~a ~a.\n\n" total-fixes issue-string total-files file-string))
  (for ([rule+count (in-list fix-counts-by-rule)])
    (match-define (entry rule count) rule+count)
    (define occurrence-string (if (> count 1) "occurrences" "occurrence"))
    (printf "  * Fixed ~a ~a of `~a`\n" count occurrence-string rule))
  (unless (zero? total-fixes)
    (newline)))


(define (resyntax-fix-print-plain-text-summary analysis)
  (displayln "resyntax: --- summary ---\n")
  (define total-fixes (resyntax-analysis-total-fixes analysis))
  (define total-files (resyntax-analysis-total-sources-modified analysis))
  (define message
    (cond
      [(zero? total-fixes) "No issues found."]
      [(equal? total-fixes 1) "Fixed 1 issue in 1 file."]
      [(equal? total-files 1) (format "Fixed ~a issues in 1 file." total-fixes)]
      [else (format "Fixed ~a issues in ~a files." total-fixes total-files)]))
  (printf "  ~a\n\n" message)
  (define rules-applied (resyntax-analysis-rules-applied analysis))
  (transduce (in-hash-entries (multiset-frequencies rules-applied))
             (sorting #:key entry-value #:descending? #true)
             (mapping
              (λ (e)
                (match-define (entry rule-name rule-fixes) e)
                (define message
                  (if (equal? rule-fixes 1)
                      (format "Fixed 1 occurrence of ~a" rule-name)
                      (format "Fixed ~a occurrences of ~a" rule-fixes rule-name)))
                (format "  * ~a\n" message)))
             #:into (into-for-each display))
  (when (positive? total-fixes)
    (newline)))


(define (resyntax-fix-print-json analysis)
  (define total-fixes (resyntax-analysis-total-fixes analysis))
  (define total-files (resyntax-analysis-total-sources-modified analysis))
  (define fix-counts-by-rule
    (transduce (in-hash-entries (multiset-frequencies (resyntax-analysis-rules-applied analysis)))
               (sorting #:key entry-value #:descending? #true)
               #:into into-list))
  
  ;; Build commit message
  (define commit-message
    (with-output-to-string
      (λ ()
        (define issue-string (if (> total-fixes 1) "issues" "issue"))
        (define file-string (if (> total-files 1) "files" "file"))
        (if (zero? total-fixes)
            (display "Resyntax found no issues.")
            (printf "Resyntax fixed ~a ~a in ~a ~a." 
                    total-fixes issue-string total-files file-string))
        (unless (zero? total-fixes)
          (newline)
          (for ([rule+count (in-list fix-counts-by-rule)])
            (match-define (entry rule count) rule+count)
            (define occurrence-string (if (> count 1) "occurrences" "occurrence"))
            (printf "\n  * Fixed ~a ~a of `~a`" count occurrence-string rule))))))
  
  ;; Output JSON
  (write-json
   (hasheq 'commit_message_body commit-message
           'fix_count total-fixes))
  (newline))


(module+ test

  (define (parse-analyze-command-line . args)
    (parameterize ([current-command-line-arguments (list->vector args)])
      (resyntax-analyze-parse-command-line)))

  (define (parse-fix-command-line . args)
    (parameterize ([current-command-line-arguments (list->vector args)])
      (resyntax-fix-parse-command-line)))

  (define (suite-rule-names suite)
    (for/list ([rule (in-list (refactoring-suite-rules suite))])
      (object-name rule)))

  (test-case "resyntax analyze command line parsing"

    (test-case "defaults"
      (define options (parse-analyze-command-line))
      (check-equal? (resyntax-analyze-options-targets options) (vector))
      (check-equal? (resyntax-analyze-options-suite options) default-recommendations)
      (check-equal? (resyntax-analyze-options-output-format options) plain-text)
      (check-equal? (resyntax-analyze-options-output-destination options) 'console)
      (check-equal? (resyntax-analyze-options-analyzer-timeout-ms options) 10000)
      (check-equal? (resyntax-analyze-options-suite-module options)
                    'resyntax/default-recommendations)
      (check-equal? (resyntax-analyze-options-suite-name options) 'default-recommendations)
      (check-equal? (resyntax-analyze-options-selected-rule options) #false)
      (check-equal? (resyntax-analyze-options-job-count options) 1)
      (check-equal? (resyntax-analyze-options-cache-directory options) #false)
      (check-equal? (resyntax-analyze-options-compile-first? options) #false))

    (test-case "targets"
      (define options
        (parse-analyze-command-line "--file" "foo.rkt"
                                    "--file" "bar.rkt"
                                    "--directory" "subdir"
                                    "--package" "somepkg"
                                    "--local-git-repository" "somerepo" "origin/master"))
      (check-equal? (resyntax-analyze-options-targets options)
                    (vector (single-source-group "foo.rkt" all-lines)
                            (single-source-group "bar.rkt" all-lines)
                            (directory-source-group "subdir")
                            (package-source-group "somepkg")
                            (git-repository-source-group "somerepo" "origin/master"))))

    (test-case "--analyzer-timeout"
      (define options (parse-analyze-command-line "--analyzer-timeout" "250"))
      (check-equal? (resyntax-analyze-options-analyzer-timeout-ms options) 250))

    (test-case "--output-to-file"
      (define options (parse-analyze-command-line "--output-to-file" "results.txt"))
      (check-equal? (resyntax-analyze-options-output-destination options)
                    (simple-form-path "results.txt")))

    (test-case "--output-as-github-review"
      (define options (parse-analyze-command-line "--output-as-github-review"))
      (check-equal? (resyntax-analyze-options-output-format options) github-pull-request-review))

    (test-case "--refactoring-rule"
      (define options (parse-analyze-command-line "--refactoring-rule" "nested-and-to-flat-and"))
      (check-equal? (suite-rule-names (resyntax-analyze-options-suite options))
                    (list 'nested-and-to-flat-and))
      (check-equal? (resyntax-analyze-options-selected-rule options) 'nested-and-to-flat-and))

    (test-case "--refactoring-suite"
      (define options
        (parse-analyze-command-line "--refactoring-suite"
                                    "resyntax/default-recommendations/boolean-shortcuts"
                                    "boolean-shortcuts"))
      (check-equal? (resyntax-analyze-options-suite-module options)
                    'resyntax/default-recommendations/boolean-shortcuts)
      (check-equal? (resyntax-analyze-options-suite-name options) 'boolean-shortcuts)
      (check-equal? (resyntax-analyze-options-suite options)
                    (dynamic-require 'resyntax/default-recommendations/boolean-shortcuts
                                     'boolean-shortcuts)))

    (test-case "--jobs, --cache, and --make"
      (define options
        (parse-analyze-command-line "--jobs" "4" "--cache" "some/cache" "--make"))
      (check-equal? (resyntax-analyze-options-job-count options) 4)
      (check-equal? (resyntax-analyze-options-cache-directory options)
                    (simple-form-path "some/cache"))
      (check-true (resyntax-analyze-options-compile-first? options))
      (check-exn exn:fail:user? (λ () (parse-analyze-command-line "--jobs" "0")))
      (check-exn exn:fail:user? (λ () (parse-analyze-command-line "--jobs" "many")))
      (check-exn exn:fail:user?
                 (λ () (parse-analyze-command-line "--jobs" "2" "--output-as-github-review")))))

  (test-case "resyntax analyze displays the same results with and without processes"
    (define test-dir (make-temporary-directory "resyntax-test-~a"))
    (define test-file (build-path test-dir "test.rkt"))
    (display-to-file "#lang racket/base\n(define (f a b c)\n  (and a (and b c)))\n" test-file)
    (define (run . extra-args)
      (with-output-to-string
        (λ ()
          (parameterize ([current-command-line-arguments
                          (list->vector (list* "--file"
                                               (path->string test-file)
                                               "--refactoring-rule"
                                               "nested-and-to-flat-and"
                                               extra-args))]
                         [current-error-port (open-output-nowhere)])
            (resyntax-analyze-run)))))
    (define output (run))
    (check-regexp-match "nested-and-to-flat-and" output)
    (check-equal? (run "--jobs" "2") output)
    (delete-directory/files test-dir))

  (test-case "suites are recompiled when a module they require changes"
    (define test-dir (make-temporary-directory "resyntax-test-~a"))
    (define suite-file (build-path test-dir "suite.rkt"))
    (define macro-file (build-path test-dir "macro.rkt"))
    (define (write-macro! result)
      (with-output-to-file macro-file #:exists 'truncate
        (λ ()
          (printf "#lang racket/base\n(provide m)\n(define-syntax-rule (m) '~a)\n" result))))
    (display-to-file "#lang racket/base\n(require \"macro.rkt\")\n(provide suite)\n(define suite (m))\n"
                     suite-file)
    (write-macro! 'old)
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (managed-compile-zo suite-file))
    (for ([path (in-directory test-dir)]
          #:when (file-exists? path))
      (file-or-directory-modify-seconds path (- (current-seconds) 10)))
    (write-macro! 'new)
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (compile-suite `(file ,(path->string suite-file)))
      (check-equal? (dynamic-require suite-file 'suite) 'new))
    (delete-directory/files test-dir))

  (test-case "resyntax fix command line parsing"

    (test-case "defaults"
      (define options (parse-fix-command-line))
      (check-equal? (resyntax-fix-options-targets options) (vector))
      (check-equal? (resyntax-fix-options-suite options) default-recommendations)
      (check-equal? (resyntax-fix-options-fix-method options) modify-files)
      (check-equal? (resyntax-fix-options-output-format options) plain-text)
      (check-equal? (resyntax-fix-options-max-fixes options) +inf.0)
      (check-equal? (resyntax-fix-options-max-modified-files options) +inf.0)
      (check-equal? (resyntax-fix-options-max-modified-lines options) +inf.0)
      (check-equal? (resyntax-fix-options-max-pass-count options) 10)
      (check-equal? (resyntax-fix-options-analyzer-timeout-ms options) 10000))

    (test-case "targets"
      (define options (parse-fix-command-line "--file" "foo.rkt" "--directory" "subdir"))
      (check-equal? (resyntax-fix-options-targets options)
                    (vector (single-source-group "foo.rkt" all-lines)
                            (directory-source-group "subdir"))))

    (test-case "limits"
      (define options
        (parse-fix-command-line "--max-fixes" "3"
                                "--max-modified-files" "2"
                                "--max-modified-lines" "20"
                                "--max-pass-count" "4"
                                "--analyzer-timeout" "250"))
      (check-equal? (resyntax-fix-options-max-fixes options) 3)
      (check-equal? (resyntax-fix-options-max-modified-files options) 2)
      (check-equal? (resyntax-fix-options-max-modified-lines options) 20)
      (check-equal? (resyntax-fix-options-max-pass-count options) 4)
      (check-equal? (resyntax-fix-options-analyzer-timeout-ms options) 250))

    (test-case "--create-multiple-commits"
      (define options (parse-fix-command-line "--create-multiple-commits"))
      (check-equal? (resyntax-fix-options-fix-method options) create-multiple-git-commits))

    (test-case "--output-as-commit-message"
      (define options (parse-fix-command-line "--output-as-commit-message"))
      (check-equal? (resyntax-fix-options-output-format options) git-commit-message))

    (test-case "--output-as-json"
      (define options (parse-fix-command-line "--output-as-json"))
      (check-equal? (resyntax-fix-options-output-format options) json))

    (test-case "--refactoring-rule"
      (define options (parse-fix-command-line "--refactoring-rule" "nested-and-to-flat-and"))
      (check-equal? (suite-rule-names (resyntax-fix-options-suite options))
                    (list 'nested-and-to-flat-and))))

  (test-case "resyntax fix modifies files"
    (define test-dir (make-temporary-directory "resyntax-test-~a"))
    (define test-file (build-path test-dir "test.rkt"))
    (display-to-file "#lang racket/base\n(define (f a b c)\n  (and a (and b c)))\n" test-file)
    (parameterize ([current-command-line-arguments
                    (vector "--file" (path->string test-file)
                            "--refactoring-rule" "nested-and-to-flat-and")]
                   [current-output-port (open-output-nowhere)])
      (resyntax-fix-run))
    (check-equal? (file->string test-file)
                  "#lang racket/base\n(define (f a b c)\n  (and a b c))\n")
    (delete-directory/files test-dir)))


(module+ main
  (resyntax-run))
