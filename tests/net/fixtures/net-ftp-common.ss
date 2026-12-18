(import (cspp system errors)
        (cspp system process))

(define read-ftp-test-port
  (lambda (output)
    (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 (test-timeout 5)))])
      (let read-digit ([port 0] [digits 0])
        (let wait ()
          (when (time>=? (current-time 'time-monotonic) deadline)
            (error 'ftp-test-server "timed out waiting for the FTP helper"))
          (unless (input-port-ready? output) (milisleep 5) (wait)))
        ;; The helper writes one decimal port number followed by a newline.
        (let ([byte (get-u8 output)])
          (cond
            [(and (eqv? byte 10) (<= 1 port 65535)) port]
            [(and (fixnum? byte) (<= 48 byte 57) (< digits 5))
             (read-digit (+ (* port 10) (- byte 48)) (+ digits 1))]
            [else (error 'ftp-test-server "invalid FTP helper readiness message" byte)]))))))

(define-mat-fixture ftp-test-server clause
  (lambda (fixture)
    (let ([root (path-build (mat-fixture-directory fixture) "root")])
      (mkdirs (path-build root "docs"))
      (mkdirs (path-build root "slow"))
      (write-bytevector-file (path-build root "hello.txt") (string->utf8 "hello ftp"))
      (write-bytevector-file (path-build root "docs/readme.txt") (string->utf8 "doc file"))
      (write-bytevector-file (path-build root "slow/wait.txt") (string->utf8 "slow file"))
      (let* ([child (mat-fixture-spawn fixture "../cspp"
                      (list "--script=net/fixtures/net-ftp-server-process.ss" root)
                      '((stdin . pipe) (stdout . pipe) (stderr . pipe)))]
             [input (process-stdin child)]
             [output (process-stdout child)]
             [errors (transcoded-port (process-stderr child) (native-transcoder))])
        (mat-fixture-cleanup! fixture (lambda () (close-port errors)))
        (let ([port
               (guard (failure
                       [else
                        (let ([status (guard (problem [(system-timeout-error? problem) #f])
                                        (process-wait/timeout child (test-timeout 20)))])
                          (if status
                              (error 'ftp-test-server "FTP helper exited before announcing readiness"
                                     status (get-string-all errors))
                              (raise failure)))])
                 (read-ftp-test-port output))])
          (mat-fixture-cleanup! fixture
            (lambda ()
              (unless (process-wait/no-hang child)
                (put-bytevector input (string->utf8 "stop\n"))
                (flush-output-port input))
              (close-port input)
              (let* ([status (process-wait/timeout child (test-timeout 5000))]
                     [remaining (get-u8 output)]
                     [diagnostic (get-string-all errors)])
                (unless (and (process-exit-success? status)
                             (eof-object? remaining)
                             (or (eof-object? diagnostic) (string=? diagnostic "")))
                  (error 'ftp-test-server "FTP helper failed to stop cleanly"
                         status remaining diagnostic)))))
          (list root port))))))

(define-syntax with-ftp-test-server
  (syntax-rules ()
    [(_ (root port) body ...)
     (mat-with-fixtures ([server (ftp-test-server)])
       (apply (lambda (root port) body ...) server))]))

(define-mat-fixture ftp-test-session clause
  (lambda (fixture port)
    (let ([session (ftp-open (format "ftp://127.0.0.1:~a/" port))])
      (mat-fixture-cleanup! fixture (lambda () (ftp-close session)))
      (ftp-login! session "user" "pass")
      session)))

(define with-test-ftp-session
  (lambda (procedure)
    (mat-with-fixtures ([server (ftp-test-server)]
                        [session (ftp-test-session (cadr server))])
      (procedure session))))
