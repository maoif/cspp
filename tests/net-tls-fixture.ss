(define write-tls-test-files
  (lambda (fixture certificate key)
    (let* ([directory (mat-fixture-directory fixture)]
           [cert-path (path-build directory "cert.pem")]
           [key-path (path-build directory "key.pem")])
      (write-bytevector-file cert-path certificate)
      (write-bytevector-file key-path key)
      (list cert-path key-path))))

(define-mat-fixture tls-test-files file
  (lambda (fixture)
    (write-tls-test-files fixture tls-test-certificate tls-test-private-key)))

(define-mat-fixture tls-san-test-files file
  (lambda (fixture)
    (write-tls-test-files fixture tls-test-san-certificate tls-test-san-private-key)))

(define load-tls-test-key-pair!
  (lambda (context files)
    (tls-context-load-cert! context (car files))
    (tls-context-load-private-key! context (cadr files))))

(define-mat-fixture tls-echo-server clause
  (lambda (fixture connections files sni-files)
    (let ([context (make-tls-context 'server)]
          [selected-name #f])
      (mat-fixture-cleanup! fixture (lambda () (close-tls-context context)))
      (load-tls-test-key-pair! context files)
      (when sni-files
        (let ([selected (make-tls-context 'server)])
          (mat-fixture-cleanup! fixture (lambda () (close-tls-context selected)))
          (load-tls-test-key-pair! selected sni-files)
          (tls-context-sni-selector-set! context
            (lambda (name)
              (set! selected-name name)
              (and (string=? name "localhost") selected)))))
      (cons
        (start-test-socket-server fixture connections
          (lambda (client peer)
            (guard (failure [else (void)])
              (call-with-tls-server context client (test-timeout 3000)
                (lambda (session)
                  (let ([payload (tls-read session 32 (test-timeout 3000))])
                    (when (bytevector? payload)
                      (tls-write-all session payload)))
                  (when (and (= connections 1) (not sni-files))
                    (guard (failure [else (void)]) (tls-shutdown! session))))))))
        (lambda () selected-name)))))
