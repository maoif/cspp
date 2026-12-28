(import (cspp)
        (cspp file)
        (cspp system process)
        (cspp system signal))

;; Run from tests/ with an output mode, a coverage flag, a temporary directory, and test objects.
(define-record-type test-job
  (fields name network? output-prefix (mutable process)))

(define (worker-count)
  (let* ([text (or (getenv "TEST_JOBS") "4")]
         [count (and (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list text))
                     (string->number text 10))])
    (unless (positive-natural? count)
      (display "TEST_JOBS must be a positive integer\n" (current-error-port))
      (exit 2))
    count))

(define spawn-test
  (lambda (job coverage-inputs)
    (let* ([prefix (test-job-output-prefix job)]
           [name (test-job-name job)]
           [arguments (if coverage-inputs
                          (cons* "--script=mat/fixtures/coverage-init.ss" name
                                 (string-append prefix ".covout") coverage-inputs)
                          (list "--script=../tools/run-test.ss" name))])
      (process-spawn "/bin/sh"
        (cons* "-c"
          "out=$1 err=$2; shift 2; export MAT_FIXTURE_WORKSPACE=${out%/*}; exec ../cspp \"$@\" >\"$out\" 2>\"$err\""
          "run-tests" (string-append prefix ".stdout") (string-append prefix ".stderr")
          (string-append "--script=" (car (command-line))) "--" "worker" arguments)
        '((stdin . null))))))

(define (print-log path destination)
  (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
    (unless (eof-object? bytes)
      (put-bytevector destination bytes)
      (flush-output-port destination))))

(define (output-prefix workspace index)
  (path-build workspace (number->string index)))

(define (report-job job verbose? stdout stderr)
  (let* ([name (test-job-name job)]
         [prefix (test-job-output-prefix job)]
         [status (process-status (test-job-process job))]
         [kind (process-exit-status-kind status)]
         [code (process-exit-status-code status)]
         [failed? (not (process-exit-success? status))])
    (when verbose?
      (printf "== finished ~a ==\n" name)
      (flush-output-port (current-output-port)))
    (when (or verbose? failed?)
      (print-log (string-append prefix ".stdout") stdout)
      (print-log (string-append prefix ".stderr") stderr))
    ;; A supervisor returns 0 or 1 after reaping its children.
    (unless (and (eq? kind 'exit) (memv code '(0 1)))
      (error 'run-tests "suite supervisor failed" name kind code))
    failed?))

(define native-prctl
  (foreign-procedure "prctl" (int unsigned-long unsigned-long unsigned-long unsigned-long) int))
(define native-waitpid (foreign-procedure "waitpid" (int uptr int) int))
(define children-path (format "/proc/self/task/~a/children" (get-process-id)))

(define adopt-orphans
  (lambda ()
    (unless (file-exists? children-path)
      (error 'run-tests "requires the Linux procfs children file" children-path))
    ;; PR_SET_CHILD_SUBREAPER makes the runner adopt orphaned test helpers in any session.
    (unless (zero? (native-prctl 36 1 0 0 0))
      (error 'run-tests "could not enable child subreaping"))))

(define stop-children
  (lambda ()
    (let loop ()
      ;; Reaping a child can leave newly adopted children to stop on the next pass.
      (let ([children (read-data children-path)])
        (unless (null? children)
          (for-each (lambda (pid) (send-signal pid kill)) children)
          (for-each (lambda (pid) (native-waitpid pid 0 0)) children)
          (loop))))))

(define (with-child-cleanup run)
  (dynamic-wind #t adopt-orphans run stop-children))

;; A suite keeps its fixture until its worker and any adopted helpers are gone.
(define (run-worker arguments)
  (let ([status (with-child-cleanup
                  (lambda () (process-wait (process-spawn "../cspp" arguments '()))))])
    (if (process-exit-success? status)
        0
        (begin
          (fprintf (current-error-port) "~a failed (~a ~a)~%" (cadr arguments)
            (process-exit-status-kind status) (process-exit-status-code status))
          1))))

(define run-tests
  (lambda (jobs coverage-inputs workers verbose? stdout stderr)
    (define (start-ready pending running)
      (let loop ([pending pending] [running running] [slots (- workers (length running))])
        (cond
          [(or (null? pending) (zero? slots)) (values pending running)]
          [else
           (let ([job (car pending)])
             ;; Network suites run alone. Repeated selections also run one at a time.
             (if (exists (lambda (active)
                           (or (test-job-network? job)
                               (test-job-network? active)
                               (string=? (test-job-name job) (test-job-name active))))
                         running)
                 (values pending running)
                 (begin
                   (let ([name (test-job-name job)])
                     (printf "testing ~a.ss~%" (substring name 0 (- (string-length name) 3))))
                   (flush-output-port (current-output-port))
                   (test-job-process-set! job (spawn-test job coverage-inputs))
                   (loop (cdr pending) (cons job running) (- slots 1)))))])))
    (let loop ([pending jobs] [running '()] [failed? #f])
      (if (and (null? pending) (null? running))
          failed?
          (let*-values ([(pending running) (start-ready pending running)]
                        [(completed active)
                         (partition (lambda (job) (process-wait/no-hang (test-job-process job)))
                           running)])
            (when (null? completed) (sleep-milliseconds 10))
            (loop pending active
              (fold-left (lambda (failed? job) (or (report-job job verbose? stdout stderr) failed?))
                failed? completed)))))))

(define run-coverage-report
  (lambda (workspace coverage-inputs jobs)
    (let ([outputs (filter file-exists?
                     (map (lambda (job) (string-append (test-job-output-prefix job) ".covout"))
                          jobs))])
      (process-exit-success?
        (process-wait
          (process-spawn "../cspp"
            (cons* "--script=mat/fixtures/coverage-report.ss" (number->string (length coverage-inputs))
                   (path-build workspace "coverage.covout")
                   (append coverage-inputs outputs))
            '()))))))

(define main
  (lambda (mode coverage workspace . tests)
    (let* ([workers (worker-count)]
           [verbose? (string=? mode "verbose")]
           [coverage? (string=? coverage "1")]
           [coverage-inputs
            (and coverage?
                 (file-find-all (lambda (path)
                                  (and (string-endswith? path ".covin") (file-regular? path)))
                   "../src/cspp"))]
           [jobs (map (lambda (name index)
                        (make-test-job name (string-startswith? name "net-")
                          (output-prefix workspace index) #f))
                      tests (iota (length tests)))]
           [failed?
            (call-with-port (standard-output-port)
              (lambda (stdout)
                (call-with-port (standard-error-port)
                  (lambda (stderr) (run-tests jobs coverage-inputs workers verbose? stdout stderr)))))]
           [report-failed? (and coverage? (not (run-coverage-report workspace coverage-inputs jobs)))])
      (if (or failed? report-failed?) 1 0))))

(define (with-cancellation run)
  ;; Cancellation and scheduler failures both unwind through child cleanup.
  (call/1cc
    (lambda (escape)
      (define stopping? #f)
      (define (finish status)
        (set! stopping? #t)
        (escape status))
      (define (interrupt signal)
        (unless stopping?
          (finish (+ 128 signal))))
      (register-signal-handler (signal-number (signal hup)) interrupt)
      (register-signal-handler (signal-number (signal term)) interrupt)
      (parameterize ([keyboard-interrupt-handler (lambda () (interrupt (signal-number (signal int))))])
        (with-child-cleanup run)))))

(let ([arguments (command-line-arguments)])
  (exit
    (if (equal? (car arguments) "worker")
        (run-worker (cdr arguments))
        (with-cancellation (lambda () (apply main arguments))))))
