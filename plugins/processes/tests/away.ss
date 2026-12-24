#!tuna
(import (tuna) (test) (test-runner) (timers) (jobs) (processes) (test-remote) (prefix (processes running) running:) (only (process) spawn-error?) (only (remote-server job) clock-with-sleep)
        (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))

(define (home-path name) (string-append (getenv "HOME") "/" name))
(define held-folder (format "~a/tuna-~a/held" (getenv "TUNA_TMPDIR") ((foreign-procedure "getuid" () unsigned-32))))

;; The first program there makes the folder.
(processes:run "true" '() #f (processes:options [directory (test-remote:there "/")]))
(for-each (lambda (folder) (mkdir folder #o700)) (list (path-parent held-folder) held-folder))

(define (launch! id line mode start-by)
  (running:set-log-limit! 1048576)
  (running:launch-holder!
    (running:make-place held-folder "" held-folder held-folder (car (command-line)) running:holder-script (format "~s" (library-directories)) #f)
    id "sh" (list "-c" line) (running:make-options (getenv "HOME") #f #f #f #t mode) (list (cons "PATH" (getenv "PATH"))) #f '(test) #f "here" mode start-by))

(define (frame type datum)
  (let* ([payload (string->utf8 (format "~s" datum))] [n (bytevector-length payload)] [bv (make-bytevector (+ 5 n))])
    (bytevector-u8-set! bv 0 type)
    (bytevector-u32-set! bv 1 n (endianness big))
    (bytevector-copy! payload 0 bv 5 n)
    bv))

;; A reader that says what it has seen only when the test does, as one
;; behind a connection that was cut.
(define heard '())
(define (listen! connection)
  (running:attach! connection 0 0)
  (chez:fork-thread
    (lambda ()
      (let loop ()
        (let ([f (running:read-frame (car connection))])
          (unless (eof-object? f)
            (set! heard
              (append heard
                (list (if (= (car f) running:frame-output)
                          (let-values ([(offset bytes) (running:offset-payload (cdr f))]) (cons offset (bytevector-length bytes)))
                          (running:bytes->datum (cdr f))))))
            (loop)))))))
(define (seen! connection offset) (running:send-frame! (car connection) (frame 8 (list offset 0))))
(define (bytes-heard) (apply + (map cdr (filter pair? heard))))

(define (now) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(test "a reader that says nothing gets 256 KB, and after 10 seconds the program goes on without it; back, it gets the newest and the end"
  (let ([c (launch! "00000000000000aa" (format "head -c 5000000 /dev/zero; echo > '~a'" (home-path "ended")) 'drop #f)] [from (now)])
    (listen! c)
    (test-runner:wait-until (lambda () (= 262144 (bytes-heard))))
    (test-runner:wait-until (lambda () (file-exists? (home-path "ended"))))
    (check (<= 9.5 (- (now) from) 15))
    (check-equal? 262144 (bytes-heard))
    (seen! c 262144)
    (test-runner:wait-until (lambda () (= 524288 (bytes-heard))))
    (let ([gap (find (lambda (h) (and (pair? h) (> (car h) 262144))) heard)])
      (check (> (car gap) 2000000)))
    (let loop ()
      (unless (memv 0 (filter fixnum? heard))
        (let ([last (car (reverse (filter pair? heard)))]) (seen! c (+ (car last) (cdr last))))
        (timers:sleep .02)
        (loop)))
    (check-equal? 5000000 (let ([last (car (reverse (filter pair? heard)))]) (+ (car last) (cdr last))))
    (running:stop-connection! c)))

(test "one that speaks now and then is never taken for one that is away, and gets all"
  (set! heard '())
  (let ([c (launch! "00000000000000bb" "head -c 3000000 /dev/zero" 'drop #f)] [from (now)])
    (listen! c)
    (let loop ([told 0])
      (test-runner:wait-until (lambda () (or (memv 0 (filter fixnum? heard)) (> (bytes-heard) told))))
      (unless (memv 0 (filter fixnum? heard))
        (let ([n (bytes-heard)])
          (timers:sleep .9)
          (seen! c n)
          (loop n))))
    (check (> (- (now) from) 10))
    (check-equal? 3000000 (bytes-heard))
    (running:stop-connection! c)))

(test "a holder that comes to its program too late never starts it, and says so"
  (let* ([mark (home-path "late")] [c (launch! "00000000000000cc" (format "echo > '~a'" mark) 'drop (- (clock-with-sleep) 1))])
    (check-equal? "not done: it could not start within 10 seconds" (condition-message (running:holder-info-status (cdr c))))
    (check-equal? #f (file-exists? mark))
    (running:stop-connection! c)))

(test "a held program whose holder the system does not start ends with the condition the system gave"
  (let* ([status #f]
         ;; No system takes an argument this long.
         [place (running:make-place held-folder "" held-folder held-folder (car (command-line)) running:holder-script (make-string 5000000 #\a) #f)]
         [p (running:start-held! "true" '() (running:make-options #f #f #f #f #t 'drop) (lambda (thunk) (thunk)) '(test) #f 'drop place
              (lambda (bytes end) (void)) (lambda (s) (set! status s)) #f)])
    (test-runner:reports-during (lambda () (test-runner:wait-until (lambda () status))))
    (check (spawn-error? status))
    (check-equal? "could not start" (processes:status-text status))))
