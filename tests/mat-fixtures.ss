(import (cspp))

(mat mat-fixture-optional-requirements
  (begin (load "mat/fixtures/mat-requires-fixture.ss") #t))

(define fixture-events '())

(define-mat-fixture fixture-probe clause
  (lambda (fixture value fail?)
    (set! fixture-events (cons value fixture-events))
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons (- value) fixture-events))))
    (when fail? (error 'fixture-probe "setup failed"))
    value))

(define-mat-fixture group-probe mat
  (lambda (fixture) (box #f)))

(define-mat-fixture file-probe file
  (lambda (fixture) (box #f)))

(mat mat-fixture-reuse
  (mat-with-fixtures ([group (group-probe)] [file (file-probe)])
    (and (not (unbox group)) (not (unbox file))
         (begin (set-box! group #t) (set-box! file #t) #t)))

  (mat-with-fixtures ([group (group-probe)] [file (file-probe)])
    (and (unbox group) (unbox file))))

(mat mat-fixture-scope-boundaries
  (mat-with-fixtures ([group (group-probe)] [file (file-probe)])
    (and (not (unbox group)) (unbox file))))

(mat mat-fixture-partial-setup
  ;; Error case: an acquisition failure must unwind the acquired resources in reverse order.
  (let ([output
         (call-with-string-output-port
           (lambda (port)
             (parameterize ([mat-output port] [mat-failed? #f] [optimize-level 2])
               (mat broken-fixture
                 (mat-with-fixtures ([first (fixture-probe 1 #f)]
                                     [second (fixture-probe (+ first 1) #t)])
                   (error? (error 'body "expected body error")))))))])
    (and (equal? fixture-events '(-1 -2 2 1))
         (string-contains? output "Error in fixture fixture-probe setup")
         (not (string-contains? output "Expected error")))))

(define fixture-with-bad-argument
  (lambda ()
    (mat-with-fixtures ([resource (fixture-probe (error 'argument "bad argument") #f)])
      resource)))

(mat mat-fixture-argument-error
  ;; Error case: argument evaluation in a helper cannot satisfy a MAT body error check.
  (let-values ([(output skipped)
                (mat-requires-capture
                 '(mat broken-argument (error? (fixture-with-bad-argument))))])
    (and (string-contains? output "Error in fixture fixture-probe setup")
         (not (string-contains? output "Expected error")))))

(define-mat-fixture inner-group-probe mat
  (lambda (fixture)
    (set! fixture-events (cons 'inner-setup fixture-events))
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons 'inner-cleanup fixture-events))))
    #t))

(define-mat-fixture outer-group-probe mat
  (lambda (fixture)
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons 'outer-cleanup fixture-events))))
    (mat-with-fixtures ([inner (inner-group-probe)]) inner)))

(define-mat-fixture failing-group-probe mat
  (lambda (fixture)
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons 'outer-cleanup fixture-events))))
    (mat-with-fixtures ([inner (inner-group-probe)])
      (error 'failing-group-probe "outer setup failed"))))

(define-mat-fixture shorter-dependency-probe mat
  (lambda (fixture)
    (mat-with-fixtures ([resource (fixture-probe 1 #f)]) resource)))

(mat mat-fixture-nested-cleanup
  (begin
    (set! fixture-events '())
    (let-values ([(output skipped)
                  (mat-requires-capture
                   '(mat nested-fixtures
                      (mat-with-fixtures ([outer (outer-group-probe)]) outer)))])
      (and (string=? output "")
           (equal? fixture-events '(outer-cleanup inner-cleanup inner-setup)))))

  ;; Error case: rollback releases nested shared fixtures and evicts their cached values.
  (begin
    (set! fixture-events '())
    (let-values ([(output skipped)
                  (mat-requires-capture
                   '(mat nested-fixtures
                      (mat-with-fixtures ([outer (failing-group-probe)]) outer)
                      (mat-with-fixtures ([inner (inner-group-probe)]) inner)))])
      (and (string-contains? output "Error in fixture failing-group-probe setup")
           (equal? fixture-events
                   '(inner-cleanup inner-setup outer-cleanup inner-cleanup inner-setup)))))

  ;; Error case: shared setup cannot acquire a resource that expires before it returns.
  (begin
    (set! fixture-events '())
    (let-values ([(output skipped)
                  (mat-requires-capture
                   '(mat shorter-dependency
                      (mat-with-fixtures ([resource (shorter-dependency-probe)])
                        (= resource 1))))])
      (and (null? fixture-events)
           (string-contains? output "shorter-lived fixture dependency")))))

(define-mat-fixture cleanup-probe clause
  (lambda (fixture)
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons 'last-cleanup fixture-events))))
    (mat-fixture-cleanup! fixture (lambda () (error 'cleanup-probe "cleanup failed")))
    #t))

(define-mat-fixture cleanup-continuation-probe clause
  (lambda (fixture cleanup)
    (mat-fixture-cleanup! fixture
      (lambda () (set! fixture-events (cons 'last-cleanup fixture-events))))
    (mat-fixture-cleanup! fixture cleanup)
    #t))

(mat mat-fixture-cleanup-error
  ;; Error case: standalone teardown raises after running the remaining cleanup.
  (let ([raised? #f])
    (set! fixture-events '())
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(error? failure) (set! raised? #t)])
            (mat-with-fixtures ([resource (cleanup-probe)]) resource)))))
    (and raised? (equal? fixture-events '(last-cleanup)))))

(define-mat-fixture worker-probe clause
  (lambda (fixture)
    (mat-fixture-worker! fixture (lambda () (raise #f)) void)
    #t))

(mat mat-fixture-worker-error
  ;; Error case: a worker failure must reach the fixture owner even when the worker raises #f.
  (let ([raised? #f])
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(mat-fixture-failure? failure) (set! raised? #t)])
            (mat-with-fixtures ([resource (worker-probe)]) resource)))))
    raised?))

(mat mat-fixture-continuations
  ;; Error case: escaping a fixture still surfaces a cleanup failure.
  (let ([raised? #f])
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(mat-fixture-failure? failure) (set! raised? #t)])
            (call/1cc
              (lambda (leave)
                (mat-with-fixtures ([resource (cleanup-probe)])
                  (leave resource))))))))
    raised?)

  ;; Error case: a released fixture scope cannot be entered a second time.
  (let ([resume #f] [entered 0] [rejected? #f])
    (set! fixture-events '())
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(mat-fixture-failure? failure) (set! rejected? #t)])
            (mat-with-fixtures ([resource (fixture-probe 1 #f)])
              (begin
                ;; Capture the continuation inside the fixture and invoke it after cleanup.
                (call/cc (lambda (continuation) (set! resume continuation)))
                (set! entered (+ entered resource))))
            (when (= entered 1) (resume))))))
    (and rejected? (= entered 1) (equal? fixture-events '(-1 1))))

  ;; Error case: escaping a cleanup callback must fail and run the remaining cleanups.
  (let ([rejected? #f])
    (set! fixture-events '())
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(mat-fixture-failure? failure) (set! rejected? #t)])
            (call/1cc
              (lambda (leave)
                (mat-with-fixtures
                    ([resource (cleanup-continuation-probe (lambda () (leave 'escaped)))])
                  resource)))))))
    (and rejected? (equal? fixture-events '(last-cleanup))))

  ;; Error case: a completed cleanup callback cannot be entered a second time.
  (let ([resume #f] [entered 0] [rejected? #f])
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [(mat-fixture-failure? failure) (set! rejected? #t)])
            (mat-with-fixtures
                ([resource
                  (cleanup-continuation-probe
                    (lambda ()
                      ;; Capture the continuation inside the callback and resume after cleanup.
                      (call/cc (lambda (continuation) (set! resume continuation)))
                      (set! entered (+ entered 1))))])
              resource)
            (when (= entered 1) (resume))))))
    (and rejected? (= entered 1))))

(mat mat-fixture-body-error
  ;; Error case: a teardown error must be reported even when the expected body error occurs.
  (let ([output
         (call-with-string-output-port
           (lambda (port)
             (parameterize ([mat-output port] [mat-failed? #f] [optimize-level 2])
               (mat failing-cleanup
                 (mat-with-fixtures ([resource (cleanup-probe)])
                   (error? (when resource (error 'body "expected body error"))))))))])
    (and (string-contains? output "Error in fixture cleanup-probe cleanup")
         (string-contains? output "Expected error in mat failing-cleanup")))

  ;; Error case: a teardown failure must preserve an exception already leaving the body.
  (let ([original (list 'body-failure)] [observed #f])
    (call-with-string-output-port
      (lambda (port)
        (parameterize ([mat-output port] [mat-failed? #f])
          (guard (failure [else (set! observed failure)])
            (mat-with-fixtures ([resource (cleanup-probe)])
              (raise original))))))
    (eq? original observed))

  ;; Error case: an illegal cleanup escape must preserve the body error and drain cleanup.
  (let ([original (list 'body-failure)] [observed #f])
    (set! fixture-events '())
    (let ([output
           (call-with-string-output-port
             (lambda (port)
               (parameterize ([mat-output port] [mat-failed? #f])
                 (set! observed
                   (call/1cc
                     (lambda (leave)
                       (guard (failure [else failure])
                         (mat-with-fixtures
                             ([resource
                               (cleanup-continuation-probe (lambda () (leave 'escaped)))])
                           (raise original)))))))))])
      (and (eq? original observed)
           (equal? fixture-events '(last-cleanup))
           (string-contains? output "cleanup callback escaped")))))
