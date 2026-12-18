(import (cspp system process))

(define with-env
  (lambda (name value proc)
    (let ([old (getenv name)])
      (dynamic-wind
        (lambda () (putenv name value))
        proc
        (lambda () (putenv name (or old "")))))))

(define wait-for-ready-server
  (lambda (host port)
    (let loop ([attempt (test-timeout 50)])
      (if (fx= attempt 0)
          (errorf 'wait-for-ready-server "server did not start on ~a:~a" host port)
          (guard (c [else
                     (milisleep 50)
                     (loop (fx1- attempt))])
            (let ([sock (open-socket 'inet 'stream)])
              (dynamic-wind
                void
                (lambda ()
                  (socket-connect! sock (make-socket-address 'inet host port))
                  #t)
                (lambda () (close-socket sock)))))))))

(define wait-for-result
  (lambda (thunk)
    (let loop ([attempt (test-timeout 40)])
      (let ([x (thunk)])
        (cond
         [(net-would-block? x)
          (and (fx> attempt 0)
               (begin
                 (poll
                  (list
                   (make-poll-target
                    (net-would-block-resource x)
                    (net-would-block-events x)))
                  50)
                 (loop (fx1- attempt))))]
         [(eq? x #f)
          (and (fx> attempt 0)
               (begin
                 (milisleep 50)
                 (loop (fx1- attempt))))]
         [else x])))))

(define complete-sftp-write-all-nonblocking
  (lambda (file bv start stop)
    (let loop ([i start] [attempt (test-timeout 80)])
      (cond
       [(fx= i stop)
        (fx- stop start)]
       [(fx= attempt 0)
        #f]
       [else
        (let ([n (sftp-write-all/nonblocking file bv i stop)])
          (cond
           [(net-would-block? n)
            (poll
             (list
              (make-poll-target
               (net-would-block-resource n)
               (net-would-block-events n)))
             25)
            (loop i (fx1- attempt))]
           [(fx= n 0)
            (milisleep 25)
             (loop i (fx1- attempt))]
           [else
            (loop (fx+ i n) attempt)]))]))))

(define ssh-test-server-master-pid-path
  (lambda (remote-root)
    (let* ([suffix "/remote"]
           [n (string-length remote-root)]
           [m (string-length suffix)])
      (unless (and (fx>= n m)
                   (string=? (substring remote-root (fx- n m) n) suffix))
        (errorf 'ssh-test-server-master-pid-path "unexpected remote root ~s" remote-root))
      (string-append (substring remote-root 0 (fx- n m)) "/sshd.pid"))))

(define with-suspended-ssh-session-child
  (lambda (who remote-root procedure)
    (let ([pid-path (ssh-test-server-master-pid-path remote-root)]
          [pids-path (path-build remote-root ".sshd-pids")])
      (dynamic-wind
        void
        (lambda ()
          (let ([status
                 (process-run /bin/sh "-c"
                   "collect() {
                      for child in $(ps -o pid= --ppid \"$1\"); do
                        printf '%s\\n' \"$child\"
                        collect \"$child\"
                      done
                    }
                    master=$(cat \"$1\") || exit 1
                    for attempt in 1 2 3 4; do
                      collect \"$master\" > \"$2\"
                      stopped=0
                      while IFS= read -r pid; do
                        if kill -STOP \"$pid\" 2>/dev/null; then stopped=1; fi
                      done < \"$2\"
                      if [ \"$stopped\" -eq 1 ]; then exit 0; fi
                      sleep 0.05
                    done
                    exit 1"
                   "stop-ssh-session" (begin pid-path) (begin pids-path)
                   :stdout null :stderr null)])
            (unless (process-exit-success? status)
              (error who "could not suspend sshd session children" pid-path)))
          (milisleep 50)
          (procedure))
        (lambda ()
          (when (file-exists? pids-path)
            (process-run /bin/sh "-c"
              "while IFS= read -r pid; do kill -CONT \"$pid\"; done < \"$1\""
              "resume-ssh-session" (begin pids-path) :stdout null :stderr null)
            (milisleep 50)
            (delete-file pids-path #f)))))))

(define-mat-fixture ssh-test-server clause
  (lambda (fixture)
    (let* ([port (reserve-loopback-port)]
           [user (or (getenv "USER") (getenv "LOGNAME")
                     (error 'ssh-test-server "missing USER/LOGNAME environment variable"))]
           [root (mat-fixture-directory fixture)]
           [home (path-build root "home")]
           [ssh-dir (path-build home ".ssh")]
           [private-key (path-build ssh-dir "id_ed25519")]
           [host-key (path-build root "ssh_host_ed25519_key")]
           [authorized-keys (path-build root "authorized_keys")]
           [known-hosts (path-build ssh-dir "known_hosts")]
           [pid-path (path-build root "sshd.pid")]
           [log-path (path-build root "sshd.log")]
           [config-path (path-build root "sshd_config")]
           [remote-root (path-build root "remote")])
      (mkdirs ssh-dir)
      (mkdirs (path-build remote-root "nested"))
      (write-bytevector-file (path-build remote-root "hello.txt") (string->utf8 "hello sftp"))
      (write-bytevector-file (path-build remote-root "nested/base.txt") (string->utf8 "abcdef"))
      (process-run/check ssh-keygen "-q" "-t" "ed25519" "-N" "" "-f" (begin private-key))
      (process-run/check cp (string-append private-key ".pub") (begin authorized-keys))
      (process-run/check ssh-keygen "-q" "-t" "ed25519" "-N" "" "-f" (begin host-key))
      (let ([key (process-capture/check ssh-keygen "-y" "-f" (begin host-key))])
        (write-bytevector-file known-hosts
          (string->utf8 (format "[127.0.0.1]:~a ~a" port (process-result-stdout key)))))
      (process-run/check chmod "700" (begin ssh-dir))
      (process-run/check chmod "600" (begin private-key) (begin known-hosts)
        (begin authorized-keys) (begin host-key))
      (write-bytevector-file
        config-path
        (string->utf8
          (format "Port ~a\nListenAddress 127.0.0.1\nHostKey ~s\nPidFile ~s\nAuthorizedKeysFile ~s\nPasswordAuthentication no\nKbdInteractiveAuthentication no\nChallengeResponseAuthentication no\nPubkeyAuthentication yes\nUsePAM no\nPermitRootLogin prohibit-password\nStrictModes no\nLogLevel ERROR\nAcceptEnv CSPP_TEST_ENV\nSubsystem sftp internal-sftp\nAllowUsers ~a\n"
            port host-key pid-path authorized-keys user)))
      (let* ([lookup (process-capture-shell "command -v sshd" :success '(0))]
             [program (string-trim-right (process-result-stdout lookup) #\newline)]
             [child (mat-fixture-spawn fixture program (list "-D" "-f" config-path "-E" log-path)
                      '((stdin . null) (stdout . null) (stderr . null)))])
        (mat-fixture-cleanup! fixture
          (lambda ()
            (process-terminate child)
            (unless (process-wait/timeout child (test-timeout 3000))
              (error 'ssh-test-server "sshd failed to stop"))))
        (guard (failure [else
                         (error 'ssh-test-server "sshd failed to start"
                                (and (file-exists? log-path) (call-with-input-file log-path get-string-all)) failure)])
          (wait-for-ready-server "127.0.0.1" port))
        (list remote-root home port user)))))

(define-syntax with-ssh-test-server
  (syntax-rules ()
    [(_ (remote-root home port user) body ...)
     (mat-with-fixtures ([server (ssh-test-server)])
       (apply (lambda (remote-root home port user) body ...) server))]))

(define with-test-ssh-channel
  (lambda (command proc)
    (with-ssh-test-server (remote-root home port user)
      (with-env "HOME" home
        (lambda ()
          (call-with-ssh-session "127.0.0.1" port user
            (lambda (session)
              (ssh-auth-publickey! session user)
              (let ([channel (ssh-exec session command)])
                (dynamic-wind
                  void
                  (lambda () (proc channel))
                  (lambda () (ssh-close-channel channel)))))))))))

(define with-test-sftp-session
  (lambda (procedure)
    (with-ssh-test-server (remote-root home port user)
      (with-env "HOME" home
        (lambda ()
          (call-with-ssh-session "127.0.0.1" port user
            (lambda (session)
              (ssh-auth-publickey! session user)
              (call-with-sftp-session session
                (lambda (sftp) (procedure sftp remote-root))))))))))

(define with-test-scp-session
  (lambda (procedure)
    (with-ssh-test-server (remote-root home port user)
      (with-env "HOME" home
        (lambda ()
          (call-with-ssh-session "127.0.0.1" port user
            (lambda (session)
              (ssh-auth-publickey! session user)
              (call-with-scp-session session
                (lambda (scp) (procedure scp remote-root))))))))))

(define ssh-test-pty
  (lambda (session)
    (call-with-ssh-channel
     session
     (lambda (channel)
       (and (ssh-channel? channel)
            (eq? (ssh-request-pty! channel) channel))))))

(define ssh-test-read-slice
  (lambda (session)
    (let ([channel (ssh-exec session "printf abcde")]
          [buf (make-bytevector 8 0)])
      (dynamic-wind
        void
        (lambda ()
          (let ([n (ssh-read! channel buf 1 6)])
            (and (= n 5)
                 (equal? (slice-bytevector buf 1 6) (string->utf8 "abcde"))
                 (= (ssh-channel-exit-status channel) 0))))
        (lambda () (ssh-close-channel channel))))))

(define ssh-test-session-exec
  (lambda (session)
    (let ([channel (ssh-exec session "printf session-exec")])
      (dynamic-wind
        void
        (lambda ()
          (and (equal? (utf8->string (ssh-read channel 32)) "session-exec")
               (= (ssh-channel-exit-status channel) 0)))
        (lambda () (ssh-close-channel channel))))))

(define ssh-test-blocking-write
  (lambda (session)
    (let ([channel (ssh-exec session "sh -c 'IFS= read -r line; printf \"%s\" \"$line\"'")]
          [payload (string->utf8 "hello\n")])
      (dynamic-wind
        void
        (lambda ()
          (and (= (ssh-write channel payload 0 2) 2)
               (= (ssh-write-all channel payload 2 (bytevector-length payload)) 4)
               (equal? (utf8->string (ssh-read channel 16)) "hello")
               (= (ssh-channel-exit-status channel) 0)))
        (lambda () (ssh-close-channel channel))))))

(define ssh-test-nonblocking-io
  (lambda (session)
    (let ([channel (ssh-exec session "sh -c 'IFS= read -r line; printf \"%s\" \"$line\"'")]
          [payload (string->utf8 "world\n")]
          [buf (make-bytevector 8 0)])
      (dynamic-wind
        void
        (lambda ()
          (let ([n1 #f] [n2 #f] [n3 #f])
            (and (net-would-block? (ssh-read/nonblocking channel 8))
                 (begin
                   (set! n1 (wait-for-result
                             (lambda ()
                               (ssh-write/nonblocking channel payload 0 2))))
                   #t)
                 (begin
                   (set! n2 (wait-for-result
                             (lambda ()
                               (ssh-write-all/nonblocking channel payload 2 (bytevector-length payload)))))
                   #t)
                 (begin
                   (set! n3 (wait-for-result
                             (lambda ()
                               (ssh-read!/nonblocking channel buf 0 5))))
                   #t)
                 (fixnum? n1)
                 (= n1 2)
                 (fixnum? n2)
                 (= n2 4)
                 (fixnum? n3)
                 (= n3 5)
                 (equal? (slice-bytevector buf 0 5) (string->utf8 "world"))
                 (= (ssh-channel-exit-status channel) 0))))
        (lambda () (ssh-close-channel channel))))))

(define ssh-test-read-timeout
  (lambda (session timeout?)
    (let ([channel-1 (ssh-exec session "sh -c 'sleep 1; printf late'")]
          [channel-2 (ssh-exec session "sh -c 'sleep 1; printf later'")]
          [buf (make-bytevector 8 0)])
      (dynamic-wind
        void
        (lambda ()
          (and (timeout?
                (lambda ()
                  (ssh-read channel-1 4 (test-timeout 50))))
               (timeout?
                (lambda ()
                  (ssh-read! channel-2 buf 1 6 (test-timeout 50))))))
        (lambda ()
          (ssh-close-channel channel-1)
          (ssh-close-channel channel-2))))))

(define ssh-test-shell
  (lambda (session)
    (let ([channel (ssh-open-channel session)])
      (dynamic-wind
        void
        (lambda ()
          (and (ssh-channel? (ssh-shell channel))
               (= (ssh-write-all channel (string->utf8 "exit\n")) 5)))
        (lambda () (ssh-close-channel channel))))))

(define ssh-test-setup-timeouts
  (lambda (session remote-root timeout?)
    (and
     (timeout?
      (lambda ()
        (with-suspended-ssh-session-child
         'ssh-test-setup-timeouts
         remote-root
         (lambda ()
           (ssh-open-channel session (test-timeout 50))))))
     (timeout?
      (lambda ()
        (with-suspended-ssh-session-child
         'ssh-test-setup-timeouts
         remote-root
         (lambda ()
           (call-with-ssh-channel session (test-timeout 50) ssh-channel?)))))
     (let ([channel (ssh-open-channel session)])
       (dynamic-wind
         void
         (lambda ()
           (timeout?
            (lambda ()
              (with-suspended-ssh-session-child
               'ssh-test-setup-timeouts
               remote-root
               (lambda ()
                 (ssh-request-pty! channel (test-timeout 50)))))))
          (lambda () (ssh-close-channel channel))))
     (let ([channel (ssh-open-channel session)])
       (dynamic-wind
         void
         (lambda ()
           (timeout?
            (lambda ()
              (with-suspended-ssh-session-child
               'ssh-test-setup-timeouts
               remote-root
               (lambda ()
                 (ssh-exec channel "printf late" (test-timeout 50)))))))
          (lambda () (ssh-close-channel channel))))
     (let ([channel (ssh-open-channel session)])
       (dynamic-wind
         void
         (lambda ()
           (timeout?
            (lambda ()
              (with-suspended-ssh-session-child
               'ssh-test-setup-timeouts
               remote-root
               (lambda ()
                 (ssh-shell channel (test-timeout 50)))))))
          (lambda () (ssh-close-channel channel))))
     (timeout?
      (lambda ()
        (with-suspended-ssh-session-child
         'ssh-test-setup-timeouts
         remote-root
         (lambda ()
           (ssh-exec session "printf late" (test-timeout 50))))))
     (timeout?
      (lambda ()
        (with-suspended-ssh-session-child
         'ssh-test-setup-timeouts
         remote-root
         (lambda ()
           (ssh-shell session (test-timeout 50)))))))))

(define ssh-test-port-wrappers
  (lambda (session)
    (let ([channel (ssh-exec session "sh -c 'IFS= read -r line; printf \"%s\" \"$line\"; printf err 1>&2'")])
      (dynamic-wind
        void
        (lambda ()
          (call-with-port
           (open-ssh-channel-input-port channel)
           (lambda (ip)
             (call-with-port
              (open-ssh-channel-error-port channel)
              (lambda (ep)
                (call-with-port
                 (open-ssh-channel-output-port channel)
                 (lambda (op)
                   (put-bytevector op (string->utf8 "ports\n"))
                   (flush-output-port op)
                   (and (equal? (utf8->string (get-bytevector-n ip 5)) "ports")
                        (equal? (utf8->string (get-bytevector-n ep 3)) "err")
                        (= (ssh-channel-exit-status channel) 0)))))))))
        (lambda () (ssh-close-channel channel))))))

(define sftp-test-list-and-stat
  (lambda (sftp remote-root)
    (and
     (let ([entries (sftp-list sftp remote-root)])
       (let ([name* (map sftp-attributes-name entries)])
         (and (member "." name*)
              (member ".." name*)
              (member "hello.txt" name*)
              (member "nested" name*))))
     (let ([info (sftp-stat sftp (string-append remote-root "/hello.txt"))])
       (and (eq? (sftp-attributes-type info) 'regular)
            (= (sftp-attributes-size info) 10))))))

(define sftp-test-read-apis
  (lambda (sftp remote-root)
    (and
     (let ([file (sftp-open-file sftp (string-append remote-root "/hello.txt") 'read)])
       (dynamic-wind
         void
         (lambda ()
           (let ([x (utf8->string (sftp-read file 32))])
             (unless (equal? x "hello sftp")
               (errorf 'sftp-test-read-apis "unexpected hello.txt contents: ~s" x))
             #t))
         (lambda () (sftp-close-file file))))
     (let ([file (sftp-open-file sftp (string-append remote-root "/nested/base.txt") 'read)]
           [buf (make-bytevector 10 0)])
       (dynamic-wind
         void
         (lambda ()
           (let* ([n1 (sftp-read! file buf 1 4)]
                  [n2 (wait-for-result
                       (lambda ()
                         (sftp-read!/nonblocking file buf 4 7)))])
             (unless (= n1 3)
               (errorf 'sftp-test-read-apis "unexpected first read count: ~s" n1))
             (unless (= n2 3)
               (errorf 'sftp-test-read-apis "unexpected second read count: ~s" n2))
             (let ([x (slice-bytevector buf 1 7)])
               (unless (equal? x (string->utf8 "abcdef"))
                 (errorf 'sftp-test-read-apis "unexpected slice contents: ~s" x))
               #t)))
         (lambda () (sftp-close-file file)))))))

(define sftp-test-write-apis
  (lambda (sftp remote-root)
    (and
     (let ([file (sftp-open-file sftp (string-append remote-root "/written.txt")
                                 '(write create truncate))]
           [payload (string->utf8 "ABCDEF")])
       (dynamic-wind
         void
         (lambda ()
           (and (= (sftp-write file payload 0 2) 2)
                (= (sftp-write-all file payload 2 (bytevector-length payload)) 4)))
         (lambda () (sftp-close-file file))))
     (let ([file (sftp-open-file sftp (string-append remote-root "/written.txt") 'read)])
       (dynamic-wind
         void
         (lambda ()
           (let ([x (wait-for-result
                     (lambda ()
                       (sftp-read/nonblocking file 16)))])
             (and (bytevector? x)
                  (equal? (utf8->string x) "ABCDEF"))))
         (lambda () (sftp-close-file file))))
     (let ([file (sftp-open-file sftp (string-append remote-root "/nonblocking.txt")
                                 '(write create truncate))]
           [payload (string->utf8 "nb-data")])
       (dynamic-wind
         void
         (lambda ()
           (let ([n1 #f] [n2 #f])
             (and (begin
                    (set! n1 (wait-for-result
                              (lambda ()
                                (sftp-write/nonblocking file payload 0 2))))
                    #t)
                 (begin
                    (set! n2 (complete-sftp-write-all-nonblocking
                              file
                              payload
                              2
                              (bytevector-length payload)))
                    #t)
                 (fixnum? n1)
                 (= n1 2)
                 (fixnum? n2)
                 (= n2 5))))
         (lambda () (sftp-close-file file)))))))

(define sftp-test-port-apis
  (lambda (sftp remote-root)
    (and
     (let ([file (sftp-open-file sftp (string-append remote-root "/port.txt")
                                 '(write create truncate))])
       (dynamic-wind
         void
         (lambda ()
           (call-with-port
            (open-sftp-output-port file)
            (lambda (op)
              (put-bytevector op (string->utf8 "port-data"))
              (flush-output-port op)
              #t)))
         (lambda () (sftp-close-file file))))
     (let ([file (sftp-open-file sftp (string-append remote-root "/port.txt") 'read)])
       (dynamic-wind
         void
         (lambda ()
           (call-with-port
            (open-sftp-input-port file)
            (lambda (ip)
              (equal? (utf8->string (read-port->bytevector ip)) "port-data"))))
         (lambda () (sftp-close-file file)))))))

(define sftp-test-nonblocking-apis
  (lambda (sftp remote-root)
    (let ([file (sftp-open-file sftp (string-append remote-root "/hello.txt") 'read)])
      (dynamic-wind
        void
        (lambda ()
          (let ([x (wait-for-result
                    (lambda ()
                      (sftp-read/nonblocking file 32)))])
            (unless (bytevector? x)
              (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking read result: ~s" x))
            (unless (equal? (utf8->string x) "hello sftp")
              (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking read contents: ~s" x))
            #t))
        (lambda () (sftp-close-file file))))
    (let ([file (sftp-open-file sftp (string-append remote-root "/nested/base.txt") 'read)]
          [buf (make-bytevector 8 0)])
      (dynamic-wind
        void
        (lambda ()
          (let ([n (wait-for-result
                    (lambda ()
                      (sftp-read!/nonblocking file buf 1 7)))])
            (unless (fixnum? n)
              (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking read! count: ~s" n))
            (unless (= n 6)
              (errorf 'sftp-test-nonblocking-apis "wrong nonblocking read! count: ~s" n))
            (let ([x (slice-bytevector buf 1 7)])
              (unless (equal? x (string->utf8 "abcdef"))
                (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking read! contents: ~s" x))
              #t)))
        (lambda () (sftp-close-file file))))
    (let ([file (sftp-open-file sftp (string-append remote-root "/nb-write.txt")
                                '(write create truncate))]
          [payload (string->utf8 "non")])
      (dynamic-wind
        void
        (lambda ()
          (let ([n1 (wait-for-result
                     (lambda ()
                       (sftp-write/nonblocking file payload 0 (bytevector-length payload))))])
            (unless (fixnum? n1)
              (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking write count: ~s" n1))
            (unless (= n1 3)
              (errorf 'sftp-test-nonblocking-apis "wrong nonblocking write count: ~s" n1))
            #t))
        (lambda () (sftp-close-file file))))
    (let ([file (sftp-open-file sftp (string-append remote-root "/nb-write.txt") 'read)])
      (dynamic-wind
        void
        (lambda ()
          (let ([x (sftp-read file 32)])
            (unless (bytevector? x)
              (errorf 'sftp-test-nonblocking-apis "unexpected verify read result: ~s" x))
            (unless (equal? (utf8->string x) "non")
              (errorf 'sftp-test-nonblocking-apis "unexpected verify read contents: ~s" x))
            #t))
        (lambda () (sftp-close-file file))))
    (let ([file (sftp-open-file sftp (string-append remote-root "/nb-write-all.txt")
                                '(write create truncate))]
          [payload (string->utf8 "nonblock")])
      (dynamic-wind
        void
        (lambda ()
          (let ([n (complete-sftp-write-all-nonblocking
                    file
                    payload
                    0
                    (bytevector-length payload))])
            (unless (fixnum? n)
              (errorf 'sftp-test-nonblocking-apis "unexpected nonblocking write-all count: ~s" n))
            (unless (= n (bytevector-length payload))
              (errorf 'sftp-test-nonblocking-apis "wrong nonblocking write-all count: ~s" n))
            #t))
        (lambda () (sftp-close-file file))))
    (let ([file (sftp-open-file sftp (string-append remote-root "/nb-write-all.txt") 'read)])
      (dynamic-wind
        void
        (lambda ()
          (let ([x (sftp-read file 32)])
            (unless (bytevector? x)
              (errorf 'sftp-test-nonblocking-apis "unexpected verify write-all read result: ~s" x))
            (unless (equal? (utf8->string x) "nonblock")
              (errorf 'sftp-test-nonblocking-apis "unexpected verify write-all contents: ~s" x))
            #t))
        (lambda () (sftp-close-file file))))
    #t))

(define sftp-test-transfer-apis
  (lambda (sftp remote-root upload-path download-path)
    (write-bytevector-file upload-path (string->utf8 "upload-bytes"))
    (and
     (equal? (sftp-upload sftp upload-path (string-append remote-root "/uploaded.txt"))
             (string-append remote-root "/uploaded.txt"))
     (equal? (sftp-download sftp (string-append remote-root "/uploaded.txt") download-path)
             download-path)
     (equal? (read-u8vec download-path) (string->utf8 "upload-bytes"))
     (eq? (sftp-mkdir! sftp (string-append remote-root "/tmpdir")) sftp)
     (eq? (sftp-rename! sftp
                        (string-append remote-root "/uploaded.txt")
                        (string-append remote-root "/renamed.txt"))
          sftp)
     (let ([entries (sftp-list sftp remote-root)])
       (let ([name* (map sftp-attributes-name entries)])
         (and (member "renamed.txt" name*)
              (member "tmpdir" name*))))
     (eq? (sftp-delete! sftp (string-append remote-root "/renamed.txt")) sftp)
     (eq? (sftp-rmdir! sftp (string-append remote-root "/tmpdir")) sftp)
     (let ([entries (sftp-list sftp remote-root)])
       (let ([name* (map sftp-attributes-name entries)])
         (and (not (member "renamed.txt" name*))
              (not (member "tmpdir" name*))))))))

(define sftp-test-timeouts
  (lambda (session sftp remote-root timeout?)
    (let ([read-path-1 (string-append remote-root "/hello.txt")]
          [read-path-2 (string-append remote-root "/nested/base.txt")]
          [write-path (string-append remote-root "/timeout-write.txt")])
      (and
       (let ([file (sftp-open-file sftp read-path-1 'read)])
         (dynamic-wind
           void
           (lambda ()
             (with-suspended-ssh-session-child
              'sftp-test-timeouts
              remote-root
              (lambda ()
                (let ([answer (sftp-read/nonblocking file 16)])
                  (and (net-would-block? answer)
                       (fixnum? (net-would-block-resource answer))
                       (pair? (net-would-block-events answer)))))))
           (lambda () (sftp-close-file file))))
       (let ([file (sftp-open-file sftp read-path-1 'read)])
         (dynamic-wind
           void
           (lambda ()
             (with-suspended-ssh-session-child
              'sftp-test-timeouts
              remote-root
              (lambda ()
                (timeout?
                 (lambda ()
                   (sftp-read file 16 (test-timeout 50)))))))
           (lambda () (sftp-close-file file))))
       (let ([file (sftp-open-file sftp read-path-2 'read)]
             [buf (make-bytevector 32 0)])
         (dynamic-wind
           void
           (lambda ()
             (with-suspended-ssh-session-child
              'sftp-test-timeouts
              remote-root
              (lambda ()
                (timeout?
                 (lambda ()
                   (sftp-read! file buf 2 18 (test-timeout 50)))))))
           (lambda () (sftp-close-file file))))
       (let ([file (sftp-open-file sftp write-path '(write create truncate))]
             [payload (make-bytevector (* 1024 1024) 65)])
         (dynamic-wind
           void
           (lambda ()
             (with-suspended-ssh-session-child
              'sftp-test-timeouts
              remote-root
              (lambda ()
                (timeout?
                 (lambda ()
                   (sftp-write-all file payload 0 (bytevector-length payload) (test-timeout 50)))))))
            (lambda () (sftp-close-file file))))))))

(define run-net-sftp-test
  (lambda (remote-root home port user)
    (with-env
     "HOME"
     home
     (lambda ()
       (let ([session (ssh-open "127.0.0.1" port user)]
             [upload-path (path-build (path-parent remote-root) "upload.bin")]
             [download-path (path-build (path-parent remote-root) "download.bin")])
         (dynamic-wind
           void
           (lambda ()
             (and
              (eq? (ssh-auth-publickey! session user) session)
              (call-with-sftp-session session sftp-session?)
              (let ([sftp (sftp-open session)])
                (dynamic-wind
                  void
                  (lambda ()
                    (and
                     (sftp-session? sftp)
                     (sftp-test-list-and-stat sftp remote-root)
                     (sftp-test-read-apis sftp remote-root)
                     (sftp-test-write-apis sftp remote-root)
                     (sftp-test-port-apis sftp remote-root)
                     (sftp-test-transfer-apis
                      sftp
                      remote-root
                      upload-path
                      download-path)))
                  (lambda () (sftp-close sftp))))))
           (lambda () (ssh-close session))))))))

(define run-net-sftp-nonblocking-test
  (lambda (remote-root home port user)
    (with-env
     "HOME"
     home
     (lambda ()
       (let ([session (ssh-open "127.0.0.1" port user)])
         (dynamic-wind
           void
           (lambda ()
             (and
              (eq? (ssh-auth-publickey! session user) session)
              (let ([sftp (sftp-open session)])
                (dynamic-wind
                  void
                  (lambda ()
                    (and (sftp-session? sftp)
                         (sftp-test-nonblocking-apis sftp remote-root)))
                  (lambda () (sftp-close sftp))))))
           (lambda () (ssh-close session))))))))

(define run-net-sftp-timeout-test
  (lambda (remote-root home port user timeout?)
    (with-env
     "HOME"
     home
     (lambda ()
       (let ([session (ssh-open "127.0.0.1" port user)])
         (dynamic-wind
           void
           (lambda ()
             (and
              (eq? (ssh-auth-publickey! session user) session)
              (let ([sftp (sftp-open session)])
                (dynamic-wind
                  void
                  (lambda ()
                    (and (sftp-session? sftp)
                         (sftp-test-timeouts session sftp remote-root timeout?)))
                  (lambda () (sftp-close sftp))))))
           (lambda () (ssh-close session))))))))
