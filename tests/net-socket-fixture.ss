(define start-test-socket-server
  (lambda (fixture connections handler)
    (let ([listener (open-socket 'inet 'stream)]
          [lock (make-mutex)] [stopping? #f] [active-client #f])
      (mat-fixture-cleanup! fixture (lambda () (close-socket listener)))
      (socket-set-option! listener 'reuse-address #t)
      (socket-bind! listener (make-socket-address 'inet "127.0.0.1" 0))
      (socket-listen! listener 8)
      (socket-set-blocking! listener #f)
      (mat-fixture-worker! fixture
        (lambda ()
          (let next ([remaining connections])
            (when (and (positive? remaining) (not (with-mutex lock stopping?)))
              (call-with-values
                (lambda () (socket-accept/nonblocking listener))
                (case-lambda
                  [(client peer)
                   (dynamic-wind
                     void
                     (lambda ()
                       (let ([serve?
                              (with-mutex lock
                                (and (not stopping?)
                                     (begin (set! active-client client) #t)))])
                         (when serve?
                           (socket-set-blocking! client #t)
                           (guard (failure [(and (or (net-error? failure) (i/o-error? failure))
                                                 (with-mutex lock stopping?))
                                            (void)])
                             (handler client peer)))))
                     (lambda ()
                       (with-mutex lock
                         (set! active-client #f)
                         (close-socket client))))
                   (next (- remaining 1))]
                  [(pending)
                   (poll (list (make-poll-target listener '(read))) 20)
                   (next remaining)])))))
        (lambda ()
          (with-mutex lock
            (set! stopping? #t)
            (when active-client
              (guard (failure [else (void)])
                (socket-shutdown! active-client 'read/write))))))
      (socket-address-port (socket-local-address listener)))))

(define-mat-fixture test-socket-server clause
  start-test-socket-server)

(define-mat-fixture stalled-test-socket-server clause
  (lambda (fixture delay-ms)
    (start-test-socket-server fixture 1
      (lambda (client peer) (milisleep delay-ms)))))
