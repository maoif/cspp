;; Watchdogs on RISC-V and LoongArch need more time, especially under QEMU.
(define test-timeout
  (let ([scale (case (machine-type)
                 [(rv64le trv64le rv64fb trv64fb rv64ob trv64ob rv64nb trv64nb
                   la64le tla64le) 2]
                 [else 1])])
    (lambda (duration) (* duration scale))))
