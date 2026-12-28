;;; mat.ss
;;; Copyright 1984-2017 Cisco Systems, Inc.
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;; http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

;(eval-when (compile load eval) (current-expand sc-expand))
(import (only (cspp optional-library) optional-library-info optional-library-available?)
        (cspp utils)
        (cspp file)
        (cspp system process))

(load (if (file-exists? "mat/fixtures/test-timeout.ss") "mat/fixtures/test-timeout.ss" "tests/mat/fixtures/test-timeout.ss"))

(eval-when (load eval)
  (define mat-requires-transform
    (lambda (clause)
      (syntax-case clause (mat-requires)
        [(mat-requires (library more ...) expression)
         (for-all identifier? #'(library more ...))
         #'(mat-requires-clause (library more ...) expression)]
        [(mat-requires . rest)
         (syntax-violation 'mat-requires
                           "expected one or more library symbols and one expression" clause)]
        [_ clause])))

  #|macro:mat-requires
  The `mat-requires` macro marks a mat clause as requiring the optional `library` symbols.
  At least one library symbol and exactly one `expression` are required. The tagged clause
  preserves `expression`, including expected-condition forms. The runner validates every name
  with `optional-library-info` and skips the clause without evaluating it if any are disabled.
  |#
  (define-syntax mat-requires
    (lambda (clause)
      (with-syntax ([tag (mat-requires-transform clause)])
        #'(quote tag))))

  (define-syntax mat
    (lambda (x)
      (syntax-case x (parameters)
        [(_ x (parameters [param val ...] ...) e ...)
         #'(let f ([p* (list param ...)] [v** (list (list val ...) ...)])
             (if (null? p*)
                 (mat x e ...)
                 (let ([p (car p*)])
                   (for-each
                     (lambda (v)
                       (parameterize ([p v])
                         (f (cdr p*) (cdr v**))))
                     (car v**)))))]
        [(_ x e ...)
         (with-syntax ([(clause ...) (map mat-requires-transform #'(e ...))]
                       [(source ...)
                        (map (lambda (clause)
                               (let ([a (syntax->annotation clause)])
                                 (and (annotation? a) (annotation-source a))))
                             #'(e ...))])
           #'(mat-run 'x '(clause source) ...))]))))

(define enable-cp0 (make-parameter #f))

(define-syntax mat/cf
  (syntax-rules (testfile)
    [(_ (testfile ?path) expr ...)
     (let* ([path ?path] [testfile.ss (format "~a.ss" path)] [testfile.so (format "~a.so" path)])
       (with-output-to-file testfile.ss
         (lambda () (begin (write 'expr) (newline)) ...)
         'replace)
       (parameterize ([generate-inspector-information #t])
         (compile-file testfile.ss))
       (load testfile.so)
       #t)]
    [(_ expr ...) (mat/cf (testfile "testfile") expr ...)]))

(define mat-output (make-parameter (current-output-port)))
(define mat-verbose (make-parameter #f))

#|proc:mat-failed?
The `mat-failed?` parameter returns whether MAT has reported a failure.
An optional boolean `failed?` sets the flag. Parameterize it to isolate a nested MAT run.
|#
(define mat-failed?
  (make-parameter #f (lambda (failed?) (pcheck ([boolean? failed?]) failed?))))

#|proc:mat-skipped
The `mat-skipped` parameter returns the number of skipped clauses in the current test run.
An optional natural-number `count` sets the counter; parameterize it to isolate a nested run.
|#
(define mat-skipped
  (make-parameter 0 (lambda (count) (pcheck ([natural? count]) count))))

(define-record-type mat-fixture-scope
  (fields (immutable instances) (mutable cleanups)))

(define mat-fixture-file-scope (make-parameter #f))
(define mat-fixture-group-scope (make-parameter #f))
(define mat-fixture-clause-scope (make-parameter #f))
(define mat-fixture-setup-lifetime (make-parameter 'clause))
(define mat-fixture-context (make-parameter '()))
(define-condition-type &mat-fixture-failure &condition
  make-mat-fixture-failure mat-fixture-failure?)

(define mat-report-fixture-failure
  (lambda (name phase context problem)
    (mat-failed? #t)
    (fprintf (mat-output) "Error in fixture ~s ~a" name phase)
    (unless (null? context)
      (apply fprintf (mat-output) " in mat ~s clause ~s" context))
    (display ": " (mat-output))
    (display-condition problem (mat-output))
    (newline (mat-output))
    (flush-output-port (mat-output))
    (condition (make-mat-fixture-failure)
               (make-error)
               (make-message-condition (format "fixture ~s ~a failed" name phase)))))

(define call-with-mat-fixture-cleanup
  (lambda (name procedure cleanup)
    (let ([entered? #f] [raising? #f])
      (dynamic-wind
        (lambda ()
          (when entered?
            (raise (mat-report-fixture-failure name 're-entry (mat-fixture-context)
                     (make-message-condition "fixture extent has already ended"))))
          (set! entered? #t))
        (lambda ()
          (with-exception-handler
            (lambda (problem)
              ;; If the outer handler escapes, cleanup preserves the original condition.
              (set! raising? #t)
              (call-with-values (lambda () (raise-continuable problem))
                (lambda results
                  (set! raising? #f)
                  (apply values results))))
            procedure))
        (lambda ()
          ;; A rejected continuation transfer from cleanup raises during unwinding.
          (let ([failure (guard (problem [raising? #f]) (cleanup))])
            (when (and failure (not raising?))
              (raise failure))))))))

(define mat-unwind-fixtures!
  (lambda (scope saved-cleanups)
    (let loop ([failure #f])
      (let ([cleanups (mat-fixture-scope-cleanups scope)])
        (if (eq? cleanups saved-cleanups)
            failure
            (let ([returned? #f])
              (mat-fixture-scope-cleanups-set! scope (cdr cleanups))
              (let ([problem
                     (call-with-mat-fixture-cleanup 'mat-fixture-cleanup!
                       (lambda ()
                         (let ([result ((car cleanups))])
                           (set! returned? #t)
                           result))
                       (lambda ()
                         (and (not returned?)
                              (let ([escape-failure
                                     (mat-report-fixture-failure
                                       'mat-fixture-cleanup! 'escape (mat-fixture-context)
                                       (make-message-condition
                                         "cleanup callback escaped through a continuation"))])
                                (loop (or failure escape-failure))))))])
                (loop (or failure problem)))))))))

(define call-with-mat-fixture-scope
  (lambda (parameter procedure)
    (let ([scope (make-mat-fixture-scope (make-eq-hashtable) '())])
      (parameterize ([parameter scope])
        (call-with-mat-fixture-cleanup 'mat-with-fixtures
          procedure
          (lambda () (mat-unwind-fixtures! scope '())))))))

#|proc:mat-load-test-file
The `mat-load-test-file` procedure loads the test object at `path` in a fresh file fixture
scope, releases that scope's resources on exit, and returns the result of loading the object.
|#
(define mat-load-test-file
  (lambda (path)
    (pcheck ([string? path])
      (call-with-mat-fixture-scope mat-fixture-file-scope (lambda () (load path))))))

#|proc:mat-fixture-cleanup!
The `mat-fixture-cleanup!` procedure registers `cleanup` with the active setup's `fixture`
registrar. The zero-argument `cleanup` procedure releases a resource and its result is ignored.
Register each resource as soon as setup acquires it. This procedure returns an unspecified value.
Cleanup callbacks must return or raise a condition. Capturing or invoking continuations
in a cleanup callback is prohibited. An escaping callback fails the fixture after the
remaining cleanups run. An existing body condition takes precedence over cleanup failures.
|#
(define mat-fixture-cleanup!
  (lambda (fixture cleanup)
    (pcheck ([procedure? fixture cleanup])
      (fixture cleanup))))

#|macro:define-mat-fixture
The `define-mat-fixture` macro defines `(define-mat-fixture id scope setup)`.
`scope` is `clause`, `mat`, or `file`. The `setup` procedure takes a cleanup registrar
followed by any arguments and returns one fixture value. Shared fixtures take no arguments.
Setup is lazy and its registered cleanups run in reverse order at the end of the scope.
Shared fixture setup may acquire fixtures of the same or a wider scope.
Failed setup rolls back new acquisitions in the same scope. Successful acquisitions in a
wider scope remain owned by that scope.
|#
(define-syntax define-mat-fixture
  (lambda (form)
    (syntax-case form ()
      [(_ id scope setup)
       (and (identifier? #'id) (memq (syntax->datum #'scope) '(clause mat file)))
       #'(define id (mat-make-fixture 'id 'scope setup))])))

(define mat-setup-fixture
  (lambda (name key scope setup arguments context)
    (let ([saved-cleanups (mat-fixture-scope-cleanups scope)]
          [setting-up? #t]
          [commit? #f])
      (define (push-cleanup! cleanup)
        (mat-fixture-scope-cleanups-set! scope
          (cons cleanup (mat-fixture-scope-cleanups scope))))
      (define (register! cleanup)
        (unless setting-up?
          (error name "fixture cleanup registration has ended"))
        (push-cleanup!
          (lambda ()
            (guard (problem [else (mat-report-fixture-failure name 'cleanup context problem)])
              (cleanup)
              #f))))
      (call-with-mat-fixture-cleanup name
        (lambda ()
          (let ([value (apply setup register! arguments)])
            (when key
              (let ([instances (mat-fixture-scope-instances scope)])
                (hashtable-set! instances key value)
                (push-cleanup! (lambda () (hashtable-delete! instances key) #f))))
            (set! commit? #t)
            value))
        (lambda ()
          (set! setting-up? #f)
          ;; Roll back nested acquisitions in this scope along with this setup.
          (and (not commit?) (mat-unwind-fixtures! scope saved-cleanups)))))))

(define mat-fixture-lifetime-rank
  (lambda (lifetime)
    (case lifetime
      [(clause) 0]
      [(mat) 1]
      [(file) 2])))

(define mat-make-fixture
  (lambda (name lifetime setup)
    (let ([key (and (not (eq? lifetime 'clause)) (gensym))])
      (lambda (get-arguments)
        (let ([context (mat-fixture-context)])
          (guard (problem
                  [(mat-fixture-failure? problem) (raise problem)]
                  [else (raise (mat-report-fixture-failure name 'setup context problem))])
            (let ([scope (case lifetime
                           [(file) (mat-fixture-file-scope)]
                           [(mat) (mat-fixture-group-scope)]
                           [(clause) (mat-fixture-clause-scope)])])
              (unless scope (error name "no active fixture scope" lifetime))
              (when (fx< (mat-fixture-lifetime-rank lifetime)
                         (mat-fixture-lifetime-rank (mat-fixture-setup-lifetime)))
                (error name "shorter-lived fixture dependency"
                       lifetime (mat-fixture-setup-lifetime)))
              (let ([instances (mat-fixture-scope-instances scope)]
                    [arguments (get-arguments)])
                (when (and key (pair? arguments))
                  (error name "shared fixtures take no arguments" lifetime))
                (if (and key (hashtable-contains? instances key))
                    (hashtable-ref instances key #f)
                    (parameterize ([mat-fixture-setup-lifetime lifetime])
                      (mat-setup-fixture name key scope setup arguments context)))))))))))

#|macro:mat-with-fixtures
The `mat-with-fixtures` macro evaluates `(mat-with-fixtures ([name (id arg ...)] ...) body)`.
It acquires fixtures left to right and binds their values to distinct `name` identifiers.
Each `arg` can refer to earlier bindings. The form returns the single body's values.
A direct MAT clause can use an expected-condition form as its body.
Argument and cleanup failures are fixture failures. All registered cleanups run on scope exit.
Invoking a continuation that would re-enter an exited fixture scope raises a fixture failure.
The same restriction applies to completed setup and cleanup callbacks.
|#
(define-syntax mat-with-fixtures
  (lambda (form)
    (syntax-case form ()
      [(_ ([name (id arg ...)] ...) body)
       (and (for-all identifier? #'(name ...))
            (for-all identifier? #'(id ...))
            (let distinct? ([names #'(name ...)])
              (or (null? names)
                  (and (not (exists (lambda (name) (bound-identifier=? name (car names)))
                                    (cdr names)))
                       (distinct? (cdr names))))))
       #'(call-with-mat-fixture-scope mat-fixture-clause-scope
           (lambda () (let* ([name (id (lambda () (list arg ...)))] ...) body)))])))

#|proc:mat-fixture-worker!
The `mat-fixture-worker!` procedure starts a thread running the zero-argument `run` procedure.
The active setup's `fixture` registrar calls the zero-argument `stop` procedure to unblock
the worker on scope exit, joins it, and reports any condition raised by `run`. The `stop`
procedure must leave the worker able to exit even if it raises a condition. The result is
unspecified. The return values of `run` and `stop` are ignored.
|#
(define mat-fixture-worker!
  (lambda (fixture run stop)
    (pcheck ([procedure? fixture run stop])
      (let* ([failure '()]
             [worker (fork-thread
                       (lambda ()
                         (guard (problem [else (set! failure (list problem))])
                           (run))))])
        (mat-fixture-cleanup! fixture
          (lambda ()
            (dynamic-wind void stop (lambda () (thread-join worker)))
            (when (pair? failure) (raise (car failure)))))))))

#|proc:mat-fixture-spawn
The `mat-fixture-spawn` procedure starts executable `program` with string-list `arguments`
and the `options` alist accepted by `process-spawn`. It returns the child process.
The active setup's `fixture` registrar owns forced termination, reaping and port closure.
Register any protocol-specific shutdown after this procedure returns.
|#
(define mat-fixture-spawn
  (lambda (fixture program arguments options)
    (pcheck ([procedure? fixture] [string? program] [list? arguments options])
      (let ([child (process-spawn program arguments options)])
        (mat-fixture-cleanup! fixture
          (lambda ()
            (dynamic-wind
              void
              (lambda ()
                (process-kill child 9)
                (process-wait child))
              (lambda () (process-close-ports! child)))))
        child))))

#|proc:mat-fixture-directory
The `mat-fixture-directory` procedure creates a private directory, registers its removal
with the active setup's `fixture` registrar, and returns the absolute directory path.
|#
(define mat-fixture-directory
  (lambda (fixture)
    (pcheck ([procedure? fixture])
      (let* ([parent (or (getenv "MAT_FIXTURE_WORKSPACE") (getenv "TMPDIR") "/tmp")]
             [template (path-build (if (path-absolute? parent)
                                       parent
                                       (path-build (current-directory) parent))
                                   "mat-fixture.XXXXXXXX")]
             [result (process-capture/check mktemp "-d" "--" (begin template))]
             [path (process-result-stdout result)])
        ;; Remove exactly mktemp's trailing newline, including when the parent ends in spaces.
        (let ([directory (substring path 0 (fx1- (string-length path)))])
          (mat-fixture-cleanup! fixture (lambda () (file-removetree directory #t)))
          directory)))))

(define mat-shell-quote
  (lambda (text)
    (call-with-string-output-port
      (lambda (port)
        (write-char #\' port)
        (string-for-each
          (lambda (character)
            (if (char=? character #\')
                (display "'\\''" port)
                (write-char character port)))
          text)
        (write-char #\' port)))))

#|proc:mat-fixture-compile-c
The `mat-fixture-compile-c` procedure builds C `source` as `name` in a private directory
owned by the active setup's `fixture` registrar. Pass `#t` for `shared?` to build a shared
object. `backend` is `#f`, `openssl`, or `websockets`. `extra-libs` is a list of linker
arguments. The procedure returns the compiled artifact's absolute path.
|#
(define mat-fixture-compile-c
  (lambda (fixture source name shared? backend extra-libs)
    (pcheck ([procedure? fixture] [string? source name] [boolean? shared?]
             [(lambda (value) (memq value '(#f openssl websockets))) backend]
             [(lambda (value) (and (list? value) (for-all string? value))) extra-libs])
      (let* ([compiler (or (getenv "MAT_FIXTURE_CC")
                           (error 'mat-fixture-compile-c "run the suite through make test"))]
             [output (path-build (mat-fixture-directory fixture) name)]
             [backend-option
              (lambda (suffix)
                (or (and backend
                         (getenv (string-append "MAT_FIXTURE_"
                                   (string-upcase (symbol->string backend)) "_" suffix)))
                    ""))]
             [command
              (format "~a ~a ~a -Wall -Wextra -O2 ~a ~a -o ~a ~a ~a ~a"
                compiler (or (getenv "MAT_FIXTURE_CPPFLAGS") "") (backend-option "CFLAGS")
                (if shared? "-fPIC -shared" "") (mat-shell-quote source) (mat-shell-quote output)
                (or (getenv "MAT_FIXTURE_LDFLAGS") "") (backend-option "LIBS")
                (apply string-append
                  (map (lambda (argument) (string-append " " (mat-shell-quote argument)))
                       extra-libs)))]
             [result (process-capture-shell (begin command) :stderr stdout)])
        (unless (process-exit-success? (process-result-status result))
          (error 'mat-fixture-compile-c "compiler failed" source (process-result-stdout result)))
        output))))

(define mat-fixture-body (make-parameter #f))

(let ()

(define mat-load
  (lambda (in)
    (call/cc
      (lambda (k)
        (parameterize ([reset-handler (lambda () (k #f))]
                       [current-expand (current-expand)]
                       [run-cp0
                        (let ([default (run-cp0)])
                          (lambda (cp0 x)
                            (if (enable-cp0) (default cp0 x) x)))])
          (with-exception-handler
            (lambda (c)
              (if (warning? c)
                  (raise-continuable c)
                  (begin
                    (fprintf (mat-output) "Error reading mat input: ")
                    (display-condition c (mat-output))
                    (reset))))
            (lambda () (load in))))
        (fprintf (mat-output) "Finished loading mat\n")))))

(define mat-one-exp
  (lambda (expect th sanitize-all?)
    (define (sanitize-condition c)
      (define sanitize
        (lambda (arg)
          (if sanitize-all?
              (cond
                [(port? arg) 'sanitized-port]
                [else 'sanitized-unhandled-type])
             ; go one level only to avoid getting bit by cyclic structures
              (if (list? arg)
                  (map sanitize1 arg)
                  (sanitize1 arg)))))
      (define sanitize1
        (lambda (arg)
         ; attempt to gloss over fixnum-size differences between
         ; 32- and 64-bit versions
          (cond
            [(ftype-pointer? arg) '<ftype-pointer>]
            [(time? arg) '<time>]
            [(date? arg) '<date>]
            [(and (eq? expect 'error)
                  (real? arg)
                  (if (>= arg 0)
                     ; look for numbers around the size in bits or quantity
                     ; of our 30- and 61-bit fixnums, 32 and 64-bit words
                      (or (or (<= 28 arg 33) (<= (expt 2 28) arg (expt 2 33)))
                          (or (<= 59 arg 65) (<= (expt 2 59) arg (expt 2 65))))
                      (or (or (<= -33 arg -28) (<= (- (expt 2 33)) arg (- (expt 2 28))))
                          (or (<= -65 arg -59) (<= (- (expt 2 65)) arg (- (expt 2 59)))))))
             (if (< arg 0) '<-int> '<int>)]
            [else arg])))
      (let ([sc* (simple-conditions c)])
        (cond
          [(find irritants-condition? sc*) =>
           (lambda (ic)
             (let ([ls (condition-irritants ic)])
               (if (list? ls)
                   (apply condition (make-irritants-condition (map sanitize ls)) (remq ic sc*))
                   c)))]
          [else c])))
    (define (condition-message c)
      (define prefix?
        (lambda (x y)
          (let ([n (string-length x)])
            (and (fx<= n (string-length y))
              (let prefix? ([i 0])
                (or (fx= i n)
                    (and (char=? (string-ref x i) (string-ref y i))
                         (prefix? (fx+ i 1)))))))))
      (define prune-prefix
        (lambda (x y)
          (and (prefix? x y)
               (substring y (string-length x) (string-length y)))))
      (let ([s (call-with-string-output-port
                 (lambda (p) (display-condition c p)))])
        (or (prune-prefix "Exception: " s)
            (prune-prefix "Exception in " s)
            (prune-prefix "Warning: " s)
            (prune-prefix "Warning in " s)
            s)))
    (define (condition-type c)
      (case (fxior (if (warning? c) 1 0) (if (error? c) 2 0) (if (violation? c) 4 0))
        [(1) 'warning]
        [else 'error]))
    (let ([blob '(reset . #f)])
      (call/cc
        (lambda (k)
          (parameterize ([reset-handler (lambda () (k blob))])
            (with-exception-handler
              (lambda (c)
                (when (mat-fixture-failure? c)
                  (set! blob 'fixture-failed)
                  (reset))
                (let ([t (condition-type c)])
                  (when (or (eq? expect 'warning) (not (eq? t 'warning)))
                    (set! blob (cons t (condition-message (sanitize-condition c))))
                    (reset))))
              (lambda ()
                (case (th)
                  [(#t) 'true]
                  [(#f) 'false]
                  [else 'bogus])))))))))

(define mat-error
  (lambda (src message . args)
    (mat-failed? #t)
    (let ([msg (apply format message args)])
     ; strip out newlines so when we grep we get the whole message
      (do ([i 0 (+ i 1)])
          ((= i (string-length msg)))
        (when (char=? (string-ref msg i) #\newline)
          (string-set! msg i #\space)))
      (if src
          (let ()
            (let ([sfd (source-object-sfd src)] [fp (source-object-bfp src)])
              (call-with-values
                (lambda () (#%$locate-source sfd fp #t))
                (case-lambda
                  [() (fprintf (mat-output) "~a at char ~a of ~a~%" msg fp (source-file-descriptor-path sfd))]
                  [(path line char) (fprintf (mat-output) "~a at line ~a, char ~a of ~a~%" msg line char path)]))))
          (fprintf (mat-output) "~a~%" msg))
      (flush-output-port (mat-output)))))

(define ununicode
 ; sanitizer for expected exception messages to make sure we don't end up
 ; with characters in mat error, experr, and report files so these files
 ; don't end up being O/S (locale) dependent
  (lambda (s)
    (let ([ip (open-input-string s)] [op (open-output-string)])
      (let f ()
        (let ([c (read-char ip)])
          (cond
            [(eof-object? c) (get-output-string op)]
            [(fx> (char->integer c) 127) (fprintf op "U+~x" (char->integer c)) (f)]
            [else (write-char c op) (f)]))))))

(define store-coverage
  (lambda (universe-ct ct path)
    (call-with-port
      (open-file-output-port path
        (file-options replace compressed)
        (buffer-mode block)
        (current-transcoder))
      (lambda (op)
        (put-source-table op
          (if (eq? universe-ct ct)
              ct
              (let ([new-ct (make-source-table)])
                (for-each
                  (lambda (p)
                    (let ([src (car p)] [count (cdr p)])
                      (when (source-table-contains? universe-ct src)
                        (source-table-set! new-ct src count))))
                  (source-table-dump ct))
                new-ct)))))))

(define load-coverage
  (lambda (ct)
    (lambda (path)
      (call-with-port
        (open-file-input-port path
          (file-options compressed)
          (buffer-mode block)
          (current-transcoder))
        (lambda (ip) (get-source-table! ip ct +))))))

(define run-mat-clause
  (lambda (clause source name count)
    (define (expected expression)
      (and (list? expression) (= (length expression) 2)
           (memq (car expression) '(sanitized-error? error? warning?))
           (car expression)))
    (let* ([wrapped? (and (list? clause) (= (length clause) 3)
                          (eq? (car clause) 'mat-with-fixtures))]
           [body (if wrapped? (caddr clause) clause)]
           [kind (expected body)]
           [expect (and kind (if (eq? kind 'warning?) 'warning 'error))])
      (define (run thunk)
        (mat-one-exp expect thunk (eq? kind 'sanitized-error?)))
      (if (and (= (optimize-level) 3) (eq? expect 'error))
          (fprintf (mat-output) "Ignoring error check at optimization level 3.~%")
          (let ([ans
                 (cond
                   [(and wrapped? expect)
                    (let ([result #f])
                      (let ([outer
                             (parameterize
                               ([mat-fixture-body
                                 (lambda (thunk) (set! result (run thunk)) #t)])
                               (mat-one-exp #f
                                 (lambda ()
                                   (eval `(mat-with-fixtures ,(cadr clause)
                                            ((mat-fixture-body)
                                             (lambda () ,(cadr body))))))
                                 #f))])
                        ;; Teardown has reported its own failure. Keep the body diagnostic too.
                        (if (and result (memq outer '(true fixture-failed))) result outer)))]
                   [expect (run (lambda () (eval (cadr body))))]
                   [else (run (lambda () (eval clause)))])])
            (cond
              [(eq? ans 'fixture-failed) (void)]
              [(and (pair? ans) expect (eq? (car ans) expect))
               (fprintf (mat-output) "Expected ~s in mat ~s: \"~a\".~%"
                 expect name (ununicode (cdr ans)))]
              [(pair? ans)
               (mat-error source "Error in mat ~s clause ~s: ~s" name count (cdr ans))]
              [(or expect (eq? ans 'false))
               (mat-error source "Bug in mat ~s clause ~s" name count)]
              [(eq? ans 'true) (void)]
              [else
               (mat-error source "Bug (nonboolean, nonstring return value) in mat ~s clause ~s"
                 name count)]))))))

(set! coverage-table (make-parameter #f))

(set! mat-file
  (lambda (dir)
    (unless (string? dir)
      (errorf 'mat-file "~s is not a string" dir))
    (unless (file-exists? dir) (mkdir dir))
    (lambda (mat)
      (unless (string? mat)
        (errorf 'mat-file "~s is not a string" mat))
      (let ([ifn (format "~a.ms" mat)] [ofn (format "~a.mo" mat)])
        (define add-here
          (let ([orig-dir (current-directory)])
            (lambda (l)
              (if (or (equal? dir ".")
                      (equal? dir orig-dir))
                  l
                  (cons "." (map (lambda (p)
                                   (define (convert p)
                                     (path-build-normal orig-dir p))
                                   (if (pair? p)
                                       (cons (convert (car p)) (convert (cdr p)))
                                       (convert p)))
                                   l))))))
        (parameterize ([current-directory dir]
                       [source-directories (add-here (source-directories))]
                       [library-directories (add-here (library-directories))])
          (printf "matting ~a with output to ~a/~a~%" ifn dir ofn)
          (delete-file ofn #f)
          (parameterize ([mat-output (open-output-file ofn)])
            (dynamic-wind
                (lambda () #f)
                (lambda ()
                  (let ([go (lambda ()
                              (call-with-mat-fixture-scope mat-fixture-file-scope
                                (lambda () (mat-load ifn))))] [universe-ct (coverage-table)])
                    (if universe-ct
                        (let-values ([(ct . ignore) (with-profile-tracker go)])
                          (store-coverage universe-ct ct (format "~a.covout" mat)))
                        (go))
                    (printf "\npeak memory use: ~s\n" (maximum-memory-bytes))))
                (lambda () (close-output-port (mat-output))))))))))

(set! record-run-coverage
  (lambda (covout th)
    (let ([universe-ct (coverage-table)])
      (if universe-ct
          (let-values ([(ct . ignore) (with-profile-tracker #t th)])
            (store-coverage universe-ct ct covout))
          (th)))))

(set! load-coverage-files
  (lambda path*
    (let ([ct (make-source-table)])
      (for-each (load-coverage ct) path*)
      ct)))

(set! combine-coverage-files
  (lambda (covout covout*)
    (let ([ct (make-source-table)])
      (for-each (load-coverage ct) covout*)
      (store-coverage ct ct covout))))

(set! coverage-percent
  (lambda (covout . covin*)
    (let ([n (source-table-size (load-coverage-files covout))]
          [d (source-table-size (apply load-coverage-files covin*))])
      (printf "~a: covered ~s of ~s source expressions (~s%)\n"
        covout n d (round (/ (* n 100) d))))))

(set! mat-run
  (case-lambda
    [(name)
     (fprintf (mat-output) "Warning: empty mat for ~s.~%" name)]
    [(name . clauses)
     (when (mat-verbose)
       (fprintf (mat-output) "~%Starting mat ~s.~%" name))
     ; release counters for reclaimed code objects between mat groups to reduce gc time
     (when (compile-profile) (profile-release-counters))
     (call-with-mat-fixture-scope mat-fixture-group-scope
       (lambda ()
         (do ([clauses clauses (cdr clauses)]
              [count 1 (+ count 1)])
           ((null? clauses) 'done)
           (let* ([raw-clause (caar clauses)]
                  [source (cadar clauses)]
                  [requires? (and (pair? raw-clause)
                                  (eq? (car raw-clause) 'mat-requires-clause))]
                  [clause (if requires? (caddr raw-clause) raw-clause)]
                  [missing (if requires?
                               (filter
                                 (lambda (library)
                                   (not (optional-library-available?
                                          (optional-library-info library))))
                                 (cadr raw-clause))
                               '())])
             (when (mat-verbose)
               (pretty-print clause (mat-output))
               (flush-output-port (mat-output)))
             (if (pair? missing)
                 (begin
                   (mat-skipped (fx1+ (mat-skipped)))
                   (fprintf (mat-output)
                     "Skipped mat ~s clause ~s: requires optional library ~s~%"
                     name count missing))
                 (parameterize ([mat-fixture-context (list name count)])
                   (run-mat-clause clause source name count)))))))]))


 );let

(define equivalent-expansion?
 ; same modulo renaming of gensyms
 ; procedure in either input is used as predicate for other
  (lambda (x y)
    (let ([alist '()] [oops? #f])
      (or (let e? ([x x] [y y])
            (or (cond
                  [(procedure? x) (x y)]
                  [(procedure? y) (y x)]
                  [(eqv? x y) #t]
                  [(pair? x)
                   (and (pair? y) (e? (car x) (car y)) (e? (cdr x) (cdr y)))]
                  [(or (and (gensym? x) (symbol? y))
                       (and (gensym? y) (symbol? x)))
                   (cond
                     [(assq x alist) => (lambda (a) (eq? y (cdr a)))]
                     [else (set! alist (cons `(,x . ,y) alist)) #t])]
                  [(string? x) (and (string? y) (string=? x y))]
                  [(bytevector? x) (and (bytevector? y) (bytevector=? x y))]
                  [(vector? x)
                   (and (vector? y)
                        (fx= (vector-length x) (vector-length y))
                        (let f ([i (fx- (vector-length x) 1)])
                          (or (fx< i 0)
                              (and (e? (vector-ref x i) (vector-ref y i))
                                   (f (fx1- i))))))]
                  [(fxvector? x)
                   (and (fxvector? y)
                        (fx= (fxvector-length x) (fxvector-length y))
                        (let f ([i (fx- (fxvector-length x) 1)])
                          (or (fx< i 0)
                              (and (fx= (fxvector-ref x i) (fxvector-ref y i))
                                   (f (fx1- i))))))]
                  [(flvector? x)
                   (and (flvector? y)
                        (fx= (flvector-length x) (flvector-length y))
                        (let f ([i (fx- (flvector-length x) 1)])
                          (or (fx< i 0)
                              (and (eqv? (flvector-ref x i) (flvector-ref y i))
                                   (f (fx1- i))))))]
                  [(box? x) (and (box? y) (e? (unbox x) (unbox y)))]
                  [else #f])
                (begin
                  (unless oops?
                    (set! oops? #t)
                    (printf "failure in equivalent-expansion?:\n")
                    (pretty-print x)
                    (printf "is not equivalent to\n")
                    (pretty-print y))
                  #f)))
          (begin
            (printf "original expressions:\n")
            (pretty-print x)
            (printf "is not equivalent to\n")
            (pretty-print y)
            #f)))))

(define *fuzz* 1e-14)

(define ~=
   (lambda (x y)
      (or (= x y)
          (and (fl~= (inexact (real-part x))
                     (inexact (real-part y)))
               (fl~= (inexact (imag-part x))
                     (inexact (imag-part y)))))))

(define fl~=
   (lambda (x y)
      (cond
         [(and (fl>= (flabs x) 2.0) (fl>= (flabs y) 2.0))
          (fl~= (fl/ x 2.0) (fl/ y 2.0))]
         [(and (fl< 0.0 (flabs x) 1.0) (fl< 0.0 (flabs y) 1.0))
          (fl~= (fl* x 2.0) (fl* y 2.0))]
         [else (let ([d (flabs (fl- x y))])
                  (or (fl<= d *fuzz*)
                      (begin (printf "fl~~=: ~s~%" d) #f)))])))

(define cfl~=
   (lambda (x y)
      (and (fl~= (cfl-real-part x) (cfl-real-part y))
           (fl~= (cfl-imag-part x) (cfl-imag-part y)))))

(define == eqv?)

(define (nan) (/ 0.0 0.0))  ; keeps "pretty-equal?" happy
(define pi (* (asin 1.0) 2))
(define +pi   3.14159265358979323846264)
(define +pi/2 1.57079632679489661923132)
(define +pi/4  .78539816339744830961566)
(define -pi (- +pi))
(define -pi/2 (- +pi/2))
(define -pi/4 (- +pi/4))

; smallest ieee flonum
(define +e 4.940656458412465e-324)
(define -e (- +e))

(define patch-exec-path
  (lambda (p)
    (if (windows?)
        (string-append "\"" (list->string (subst #\\ #\/ (string->list p))) "\"")
        p)))

(module separate-eval-tools (separate-eval run-script separate-compile)
  (define (slurp ip)
    (with-output-to-string
      (lambda ()
        (let f ()
          (let ([c (read-char ip)])
            (unless (eof-object? c)
              (write-char c)
              (f)))))))
  (define ($separate-eval who expr*)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports (format "~a -q" (patch-exec-path *scheme*))
                    (buffer-mode block)
                    (native-transcoder))])
      (pretty-print `(#%$enable-check-prelex-flags ,(#%$enable-check-prelex-flags)) to-stdin)
      (for-each (lambda (expr) (pretty-print expr to-stdin)) expr*)
      (close-port to-stdin)
      (let* ([stdout-stuff (slurp from-stdout)]
             [stderr-stuff (slurp from-stderr)])
        (when (string=? stderr-stuff "")
          (printf "$separate-eval command succeeded with\nSTDERR:\n~a\nSTDOUT:\n~a\nEND\n" stderr-stuff stdout-stuff))
        (unless (string=? stderr-stuff "")
          (printf "$separate-eval command failed with\nSTDERR:\n~a\nSTDOUT:\n~a\nEND\n" stderr-stuff stdout-stuff)
          (errorf who "~a" stderr-stuff))
        (close-port from-stdout)
        (close-port from-stderr)
        stdout-stuff)))
  (define (separate-eval . expr*) ($separate-eval 'separate-eval expr*))
  (define (run-script script)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports
                    (if (windows?)
                        (format "~a --script ~a" (patch-exec-path *scheme*) script)
                        script)
                    (buffer-mode block)
                    (native-transcoder))])
      (close-port to-stdin)
      (let* ([stdout-stuff (slurp from-stdout)]
             [stderr-stuff (slurp from-stderr)])
        (unless (string=? stderr-stuff "")
          (errorf 'run-script "~a" stderr-stuff))
        (close-port from-stdout)
        (close-port from-stderr)
        stdout-stuff)))
  (define separate-compile
    (case-lambda
      [(x) (separate-compile 'compile-file x)]
      [(cf x) ($separate-eval 'separate-compile `((,cf ,(if (symbol? x) (format "testfile-~a" x) x))))])))

(import separate-eval-tools)

#;(collect-request-handler
  (begin
    (warning #f "installing funky collect request-handler")
    (lambda ()
      (collect)
      (when (= (random 100) 17)
        (collect-maximum-generation (+ (random 254) 1))))))

(define windows?
  (if (memq (machine-type) '(i3nt ti3nt a6nt ta6nt arm64nt tarm64nt))
      (lambda () #t)
      (lambda () #f)))

(define embedded?
  (lambda () #f))

(define pb?
  (if (memq (machine-type) '(pb pb32l pb32b pb64l pb64b tpb tpb32l tpb32b tpb64l tpb64b))
      (lambda () #t)
      (lambda () #f)))

(define ($record->vector x)
  (let* ([rtd (#%$record-type-descriptor x)]
         [n (length (csv7:record-type-field-names rtd))]
         [v (make-vector (fx+ n 1) (record-type-name rtd))])
    (do ([i 0 (fx+ i 1)])
        ((fx= i n))
      (vector-set! v (fx+ i 1) ((csv7:record-field-accessor rtd i) x)))
    v))

(define $cat_flush "./cat_flush")

(define test-cp0-expansion
  (rec test-cp0-expansion
    (case-lambda
      [(expr expected) (test-cp0-expansion equivalent-expansion? expr expected)]
      [(equiv? expr expected)
       (let ([actual (parameterize ([enable-cp0 #t] [#%$suppress-primitive-inlining #f])
                       (expand/optimize `(let () (import scheme) ,expr)))])
         (unless (equiv? actual expected)
           (errorf 'test-cp0-expansion "expected ~s for ~s, got ~s\n" expected expr actual))
         #t)])))

(define rm-rf
  (lambda (path)
    (when (file-exists? path)
      (let f ([path path])
        (if (file-directory? path)
            (begin
              (for-each (lambda (x) (f (format "~a/~a" path x))) (directory-list path))
              (delete-directory path))
            (delete-file path))))))

(define mkfile
  (lambda (filename . expr*)
    (with-output-to-file filename
      (lambda () (for-each pretty-print expr*))
      'replace)))

(define touch
  (lambda (objfn srcfn)
    (let loop ()
      (let ([p (open-file-input/output-port srcfn (file-options no-fail no-truncate))])
        (put-u8 p (lookahead-u8 p))
        (close-port p))
      (when (file-exists? objfn)
        (unless (time>? (file-modification-time srcfn) (file-modification-time objfn))
          (milisleep 1001)
          (loop))))
    #t))

(define path-build-normal
  (lambda (dir fn)
    (cond
      [(path-absolute? fn) fn]
      [(equal? dir ".") fn]
      [(and (equal? ".." (path-first fn))
            (not (equal? dir (path-parent dir))))
       (path-build-normal (path-parent dir) (path-rest fn))]
      [else
       (path-build dir fn)])))

(define path-equal?
  (lambda (a b)
    (or (equal? a b)
        (equal? (path-build-normal (current-directory) a)
                (path-build-normal (current-directory) b)))))

(define find-source
  (lambda (fn)
    (or (ormap (lambda (dir)
                 (let ([fn (path-build-normal dir fn)])
                   (and (file-exists? fn) fn)))
               (source-directories))
        (format (path-build *mats-dir* fn)))))

(define preexisting-profile-dump-entry?
  (let ([ht (make-eq-hashtable)])
    (for-each (lambda (x) (eq-hashtable-set! ht (car x) #t)) (profile-dump))
    (lambda (x) (eq-hashtable-contains? ht (car x)))))

(define heap-check-interval (make-parameter 0))

(collect-request-handler
  (let ([counter 0])
    (lambda ()
      (parameterize ([#%$enable-check-heap
                       (let ([interval (heap-check-interval)])
                         (and (not (fx= interval 0))
                              (let ([n (fxmod (fx+ counter 1) interval)])
                                (set! counter n)
                                (fx= n 0))))])
        (collect)))))

(define-syntax retry-for-spurious
  (let ([mt (symbol->string (machine-type))])
    (if (or (memq (substring mt 0 2) '("a6" "i3"))
            (memq (substring mt 0 3) '("ta6" "ti3")))
        ;; no retry loop needed on x86
        (lambda (stx)
          (syntax-case stx ()
            [(_ e) #'e]))
        ;; add retry loop
        (lambda (stx)
          (syntax-case stx ()
            [(_ e) #'(let loop ([n 10])
                       ;; 10 spurious failures in a row is vanishingly unlikely?
                       (or e
                           (and (> n 0)
                                (loop (- n 1)))))])))))
