;; Runs on another computer, in Tuna's remote server. What it tells Tuna is
;; vectors of plain data.
(library (processes there)
  (export run-there hold-there join-there signal-there foreground-there programs-there list-there stop-there logout-ends-programs?
          own-folder variable)
  (import (except (chezscheme) process) (only (process) environment-variables run-process process-options process-result-stdout process-result-status exit-status-code)
          (only (remote-server job) start-by check-in-time! user-environment) (only (host) host-name) (prefix (processes running) running:))

  (define user-id (foreign-procedure "getuid" () unsigned-32))

  ;; Not XDG_RUNTIME_DIR, which the system deletes at the last logout.
  (define tuna-folder (format "~a/tuna-~a" (or (getenv "TUNA_TMPDIR") "/tmp") (user-id)))
  (define held-folder (string-append tuna-folder "/held"))

  ;; The folder NAME among those that Tuna keeps in /tmp, which no other user
  ;; reaches.
  (define (own-folder name)
    (let ([folder (string-append tuna-folder "/" name)])
      (make-own-folder tuna-folder)
      (make-own-folder folder)
      folder))

  (define (path-of id) (string-append held-folder "/" id))

  (define (make-own-folder path)
    (guard (c [(file-directory? path) (void)]) (mkdir path #o700))
    (unless (running:safe-folder? path) (error 'processes (format "~a is not the user's alone" path))))

  (define boot
    (guard (c [#t ""]) (call-with-input-file "/proc/sys/kernel/random/boot_id" get-line)))

  (define (environment-with changes) (running:resolve-environment (or changes '()) (or (user-environment) (environment-variables))))

  ;; What the user's shell gives a program there as NAME, or #f.
  (define (variable name)
    (let ([environment (user-environment)])
      (cond
        [(not environment) (getenv name)]
        [(assoc name environment) => cdr]
        [else #f])))

  ;; The job waits for a stop, so another thread waits for the program. The
  ;; job goes on after the result until Tuna stops it.
  (define (run-there folder input emit receive)
    (let-values ([(program arguments changes bytes separate-stderr) (apply values (vector->list input))])
      (let ([environment (environment-with changes)] [over? #f])
        (check-in-time! (start-by))
        (let ([p (running:start-apart program arguments folder environment separate-stderr)])
          (fork-thread
            (lambda ()
              (guard (c [#t (void)])
                (let-values ([(status out errors) (running:finish-run! p bytes)])
                  (set! over? #t)
                  (emit (vector 'result status out errors))))))
          (dynamic-wind
            void
            (lambda () (let loop () (receive) (loop)))
            (lambda () (unless over? (running:stop! p))))))))

  ;; The holder's script comes with each program, since what is in this
  ;; folder may be deleted for its age, but for sockets.
  (define (place script)
    (own-folder "held")
    (let* ([file (string-append held-folder "/holder.ss")] [new (format "~a.~a" file (running:new-id))])
      (call-with-output-file new (lambda (p) (put-string p script)))
      (rename-file new file)
      (running:make-place held-folder "" held-folder held-folder (car (command-line)) file (format "~s" (library-directories)) #f)))

  (define (hold-there folder input emit receive)
    (let-values ([(id program arguments changes separate-stderr starter source computer mode size limit script) (apply values (vector->list input))])
      (let ([environment (environment-with changes)])
        (check-in-time! (start-by))
        (running:set-log-limit! limit)
        (relay
          (running:launch-holder! (place script) id program arguments
            (running:make-options folder #f size separate-stderr #t mode) environment size
            starter source computer mode (if size (min limit running:window) limit) (start-by))
          id 0 0 emit receive))))

  ;; SETTLE? says that whether the program ever started is not known: one
  ;; that has not then never does.
  (define (join-there id from errors-from settle? emit receive)
    (let ([c (if settle? (running:connect-started (path-of id) (running:spec-deadline (path-of id))) (running:connect-held (path-of id)))])
      (cond
        [(not c) (emit (vector 'gone boot))]
        [(not (pair? c)) (emit (vector 'elsewhere))]
        [(not (eqv? (running:holder-info-version (cdr c)) running:protocol-version))
         (running:close-connection! c)
         (emit (vector 'older))]
        [else (relay c id from errors-from emit receive)])))

  ;; Maps the id of each program that a job here is joined to to what sends
  ;; its holder a frame and what asks it for the group in front.
  (define relays (make-hashtable string-hash string=?))
  (define relays-mutex (make-mutex))

  (define (relay-of id) (with-mutex relays-mutex (hashtable-ref relays id #f)))

  (define (relay c id from errors-from emit receive)
    (let ([s (car c)] [info (cdr c)] [sending (make-mutex)] [asking (make-mutex)] [told (make-condition)] [questions '()])
      (define (hear type . arguments) (emit (list->vector (cons type arguments))))
      (define (send! frame) (with-mutex sending (running:send-frame! s frame)))
      ;; The holder answers in the order it was asked.
      (define (foreground)
        (let ([answer (box 'none)] [until (add-duration (current-time 'time-utc) (make-time 'time-duration 0 5))])
          (with-mutex asking
            (set! questions (append questions (list answer)))
            (send! running:foreground-question)
            (let wait ()
              (cond
                [(not (eq? 'none (unbox answer))) (unbox answer)]
                [(condition-wait told asking until) (wait)]
                [else #f])))))
      (define (answered! group)
        (with-mutex asking
          (when (pair? questions)
            (set-box! (car questions) (and (fixnum? group) group))
            (set! questions (cdr questions))
            (condition-broadcast told))))
      (define (listen)
        (let loop ()
          (let ([f (running:read-frame s)])
            (cond
              [(eof-object? f) (hear 'closed)]
              [else
               (let ([type (car f)])
                 (cond
                   [(or (fx= type running:frame-output) (fx= type running:frame-errors))
                    (let-values ([(offset bytes) (running:offset-payload (cdr f))])
                      (hear (if (fx= type running:frame-output) 'output 'errors) offset bytes))]
                   [(fx= type running:frame-exit) (hear 'exit (running:bytes->datum (cdr f)))]
                   [(fx= type running:frame-unread) (hear 'unread (running:bytes->datum (cdr f)))]
                   [(fx= type running:frame-foreground) (answered! (running:bytes->datum (cdr f)))]))
               (loop)]))))
      (define own (cons send! foreground))
      (dynamic-wind
        (lambda () (with-mutex relays-mutex (hashtable-set! relays id own)))
        (lambda ()
          (let ([seen (running:holder-info-seen info)])
            (hear 'joined boot (running:holder-info-pid info) (car seen) (running:holder-info-command-line info)
              (running:holder-info-separate-stderr? info) (running:holder-info-size info) (host-name)))
          (running:attach! c from errors-from)
          (fork-thread (lambda () (guard (c [#t (void)]) (listen))))
          (let loop ()
            (send! (receive))
            (loop)))
        (lambda ()
          (with-mutex relays-mutex (when (eq? own (hashtable-ref relays id #f)) (hashtable-delete! relays id)))
          (running:close-connection! c)))))

  (define (foreground-there id)
    (let ([relay (relay-of id)]) (and relay ((cdr relay)))))

  ;; Signals the program, or the group in front of its terminal. Returns
  ;; whether there was one to signal.
  (define (signal-there id name front?)
    (let* ([relay (relay-of id)] [group (and relay front? ((cdr relay)))])
      (check-in-time! (start-by))
      (cond
        [(not relay) #f]
        [(not front?) ((car relay) (running:signal-frame name)) #t]
        ;; kill takes -1 for every process of the user's.
        [else (and group (> group 1) (eqv? 0 (signal-group! group (string-upcase (symbol->string name)))))])))

  ;; Where the user's shell finds each of NAMES, or #f.
  (define (programs-there names)
    (let ([folders (running:path-folders (or (variable "PATH") ""))])
      (map (lambda (name) (running:program-in name folders)) names)))

  (define (each-on-a-thread procedure items)
    (let ([mutex (make-mutex)] [told (make-condition)] [left (length items)] [results (make-vector (length items) #f)])
      (for-each
        (lambda (item i)
          (fork-thread
            (lambda ()
              (let ([result (guard (c [#t #f]) (procedure item))])
                (with-mutex mutex
                  (vector-set! results i result)
                  (set! left (- left 1))
                  (condition-broadcast told))))))
        items (iota (length items)))
      (with-mutex mutex (let wait () (unless (= left 0) (condition-wait told mutex) (wait))))
      (filter values (vector->list results))))

  (define (list-there)
    (each-on-a-thread
      (lambda (id)
        (let ([c (running:connect-held (path-of id))])
          (when (pair? c) (running:close-connection! c))
          (let ([info (if (pair? c) (cdr c) c)])
            (and info
                 (vector id (running:holder-info-command-line info) (running:holder-info-directory info) (running:holder-info-started info)
                   (running:encode-status (running:holder-info-status info)) (running:holder-info-computer info))))))
      (if (file-directory? held-folder)
          (filter (lambda (name) (string=? "" (path-extension name))) (directory-list held-folder))
          '())))

  (define (signal-group! pid name)
    (exit-status-code
      (process-result-status (run-process "/bin/sh" (list "-c" "kill -s \"$1\" -- \"-$2\" 2>/dev/null" "sh" name (number->string pid))))))

  (define (wait-until-gone path seconds)
    (let wait ([n (* seconds 20)])
      (cond
        [(not (file-exists? path)) #t]
        [(= n 0) #f]
        [else (sleep (make-time 'time-duration 50000000 0)) (wait (- n 1))])))

  ;; Waits by the second. The Tuna that has the program may leave without
  ;; taking its end, which the holder then keeps for the next one.
  (define (ended-within? path seconds)
    (let wait ([left seconds])
      (or (wait-until-gone path 1)
          (let ([c (running:connect-held path)])
            (cond
              [(not c) #t]
              [(pair? c) (running:stop-connection! c) (wait-until-gone path 10)]
              [(running:holder-info-status c) #t]
              [(= left 1) #f]
              [else (wait (- left 1))])))))

  ;; Returns whether the program has ended. One that another Tuna has takes
  ;; no word from this one, so with ANYBODYS? its group is signalled.
  (define (stop-there id anybodys?)
    (let* ([path (path-of id)] [c (running:connect-started path (running:spec-deadline path))])
      (cond
        [(not c) #t]
        [(pair? c) (running:stop-connection! c) (wait-until-gone path 10)]
        [(running:holder-info-status c) #t]
        [(and anybodys? (fixnum? (running:holder-info-pid c)) (fx> (running:holder-info-pid c) 1))
         (signal-group! (running:holder-info-pid c) "HUP")
         (or (ended-within? path 1)
             (begin
               (signal-group! (running:holder-info-pid c) "KILL")
               (ended-within? path 10)))]
        [else #f])))

  (define (logout-ends-programs?)
    (and (file-directory? "/run/systemd/system")
         (guard (c [#t #f])
           (equal? "b true\n"
             (utf8->string
               (process-result-stdout
                 (run-process "busctl"
                   '("get-property" "org.freedesktop.login1" "/org/freedesktop/login1" "org.freedesktop.login1.Manager" "KillUserProcesses")
                   #f (process-options [stderr 'null])))))))))
