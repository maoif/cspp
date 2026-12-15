;; Shared parser fixture helpers. Expected binary encodings remain independent of production.
(define parser-error-from
  (lambda (thunk)
    (guard (condition [(parser-error? condition) condition])
      (thunk)
      #f)))

;; Return a boolean for the zero-argument thunk, propagating unrelated conditions.
(define raises-parser-error?
  (lambda (thunk)
    (and (parser-error-from thunk) #t)))

(define raises-decoding-error?
  (lambda (thunk)
    (guard (condition [(i/o-decoding-error? condition) #t])
      (thunk)
      #f)))

;; Call the zero-argument thunk once and return its single result and allocated byte count.
;; Build fixtures before the call and check the returned result afterward.
(define parser-test-allocation
  (lambda (thunk)
    (let* ([before (statistics)]
           [result (thunk)]
           [allocated (sstats-bytes (sstats-difference (statistics) before))])
      (values result allocated))))

(define parser-test-bytes
  (lambda bytevectors
    (let-values ([(port bytes) (open-bytevector-output-port)])
      (call-with-port port
        (lambda (port)
          (for-each (lambda (bytevector) (put-bytevector port bytevector)) bytevectors)
          (bytes))))))

(define-mat-fixture parser-file clause
  (lambda (fixture bytes)
    (let ([path (path-build (mat-fixture-directory fixture) "input")])
      (write-u8vec path bytes)
      path)))

(define with-parser-file
  (lambda (bytes procedure)
    (mat-with-fixtures ([path (parser-file bytes)])
      (procedure path))))

(define encode-wasm-u32
  (lambda (value)
    (let loop ([value value] [bytes '()])
      (let ([payload (logand value #x7f)] [remaining (ash value -7)])
        (if (zero? remaining)
            (u8-list->bytevector (reverse (cons payload bytes)))
            (loop remaining (cons (logor payload #x80) bytes)))))))
