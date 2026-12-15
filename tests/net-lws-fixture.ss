(import (cspp system process))

(define-mat-fixture h2-program file
  (lambda (fixture)
    (mat-fixture-compile-c fixture "../src/cspp/c/net/lws_http2_fixture.c"
                           "lws-http2-fixture" #f 'websockets '())))

(define read-h2-reply
  (lambda (output reply)
    (let* ([deadline (add-duration (current-time 'time-monotonic)
                       (make-time 'time-duration 0 (test-timeout 15)))]
           [line
            (call-with-string-output-port
              (lambda (line)
                (let loop ()
                  (when (time>=? (current-time 'time-monotonic) deadline)
                    (error 'h2-server "timed out waiting for fixture reply" reply))
                  (if (input-port-ready? output)
                      (let ([byte (get-u8 output)])
                        (cond
                          [(eof-object? byte) (error 'h2-server "fixture closed its output" reply)]
                          [(= byte 10) (void)]
                          [else (put-char line (integer->char byte)) (loop)]))
                      (begin (milisleep 5) (loop))))))])
      (call-with-port (open-input-string line) read))))

(define-mat-fixture h2-server clause
  (lambda (fixture program maximum-streams credentials)
    (let* ([child (mat-fixture-spawn fixture program
                    (cons* "0" (number->string maximum-streams)
                           (number->string (test-timeout 20)) credentials)
                    '((stdin . pipe) (stdout . pipe) (stderr . pipe)))]
           [input (transcoded-port (process-stdin child) (native-transcoder))]
           [output (process-stdout child)]
           [errors (transcoded-port (process-stderr child) (native-transcoder))])
      (for-each
        (lambda (port)
          (mat-fixture-cleanup! fixture
            (lambda () (unless (port-closed? port) (close-port port)))))
        (list errors input))
      (mat-fixture-cleanup! fixture
        (lambda ()
          (unless (process-wait/no-hang child)
            (guard (problem [else (void)])
              (display "stop\n" input)
              (flush-output-port input)))
          (close-port input)
          (let* ([status (process-wait/timeout child (test-timeout 5000))]
                 [remaining (get-u8 output)]
                 [diagnostic (get-string-all errors)])
            (unless (and (process-exit-success? status)
                         (eof-object? remaining)
                         (or (pair? credentials) (eof-object? diagnostic)
                             (string=? "" diagnostic)))
              (error 'h2-server "unexpected fixture exit" status remaining diagnostic)))))
      (let ([ready (read-h2-reply output 'ready)])
        (unless (and (list? ready) (= 2 (length ready)) (eq? 'ready (car ready)))
          (error 'h2-server "fixture did not become ready" ready))
        (cons (cadr ready)
              (lambda (command)
                (display command input)
                (newline input)
                (flush-output-port input)
                (if (eq? command 'stats) (read-h2-reply output 'stats) (void))))))))

(define call-with-h2-fixture
  (lambda (maximum-streams procedure)
    (mat-with-fixtures ([program (h2-program)]
                        [server (h2-server program maximum-streams '())])
      (procedure (car server) (cdr server)))))

(define call-with-h2-tls-fixture
  (lambda (maximum-streams procedure)
    (mat-with-fixtures ([program (h2-program)]
                        [credentials (tls-san-test-files)]
                        [server (h2-server program maximum-streams credentials)])
      (procedure (car server) (cdr server) (car credentials)))))

(define await-h2-streams
  (lambda (operations command count)
    (let loop ([remaining (test-timeout 500)])
      (for-each
       (lambda (operation)
         (when (eq? 'pending (net-operation-state operation)) (net-operation-step! operation)))
       operations)
      (let ([stats (command 'stats)])
        (cond
         [(and (list? stats) (= (list-ref stats 4) count)) stats]
         [(fxzero? remaining) #f]
       [else (milisleep 1) (loop (fx1- remaining))])))))
