#!tuna
(import (buffers) (hooks) (options) (plugins) (commands) (ask) (ending) (prefix (processes running) running:)
        (only (plugins files) make-folders! runtime-folder string-prefix?)
        (rename (only (chezscheme) command-line) (command-line chez:command-line)))

(define %self (current-owner))

(options:define-option log-size 1048576 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many bytes of output Tuna holds per process."
  running:set-log-limit!)

(options:define-option hold? #t boolean?
  "Whether a program started with the held option runs under a holder of its own, so that it outlives Tuna.")

(options:define-option confirm-kill? #t boolean?
  "When true, ending:exit-tuna and ending:restart-tuna ask before they end Tuna while a process whose processes:query-on-exit? is true runs, as Emacs's confirm-kill-processes.")

(define-enumeration signal (hup int quit kill term cont stop tstp usr1 usr2) %signals)

(define-enumeration held-mode (wait drop) %held-modes)

(define (%path-folders path)
  (let loop ([i 0] [start 0] [folders '()])
    (cond
      [(fx= i (string-length path)) (reverse (cons (substring path start i) folders))]
      [(char=? (string-ref path i) #\:) (loop (fx+ i 1) (fx+ i 1) (cons (substring path start i) folders))]
      [else (loop (fx+ i 1) start folders)])))

(define (program-path program)
  (unless (and (string? program) (fx> (string-length program) 0))
    (assertion-violation 'processes:program-path "not a program's name" program))
  (if (memv #\/ (string->list program))
      (and (file-regular? program) program)
      (exists (lambda (folder)
                (and (fx> (string-length folder) 0)
                     (let ([path (string-append folder "/" program)])
                       (and (file-regular? path) path))))
              (%path-folders (or (getenv "PATH") "")))))

;;; Held programs

(define %held-folder (string-append (runtime-folder) "/held/" (plugins:instance-key)))

(define %log-folder
  (string-append
    (let ([state (getenv "XDG_STATE_HOME")])
      (if (and state (fx> (string-length state) 0)) state (string-append (or (getenv "HOME") "") "/.local/state")))
    "/tuna/held"))

;; A unit's stop ends every process in its control group. The unified
;; hierarchy's line is the one systemd's units are in, whatever lines a
;; hybrid system lists before it.
(define %own-unit?
  (let ([line (guard (c [#t #f])
                (call-with-input-file "/proc/self/cgroup"
                  (lambda (port)
                    (let loop ()
                      (let ([line (get-line port)])
                        (cond
                          [(eof-object? line) #f]
                          [(string-prefix? "0::" line) line]
                          [else (loop)]))))))])
    (and (string? line)
         (exists (lambda (suffix)
                   (let ([n (string-length line)] [k (string-length suffix)])
                     (and (fx>= n k) (string=? suffix (substring line (fx- n k) n)))))
                 '(".service" ".scope")))))

(define (%holder-directories)
  (filter values
    (map (lambda (file)
           (find (lambda (pair) (file-regular? (string-append (car pair) "/" file))) (library-directories)))
         '("processes/running.sls" "host.sls" "process.sls" "net.sls"))))

;; A configuration may change the PATH that programs are found on, which
;; must not keep the holder from starting.
(define %systemd-run (program-path "systemd-run"))

;; Without XDG_RUNTIME_DIR the folders are in one every user may write,
;; where another user could make one first and put what they like below.
(define (%folders-to-check)
  (let ([runtime (getenv "XDG_RUNTIME_DIR")])
    (if (and runtime (fx> (string-length runtime) 0))
        (list %held-folder)
        (list (path-parent (runtime-folder)) (runtime-folder) (path-parent %held-folder) %held-folder))))

(define %refusal #f)

(define (%refuse-holding! message)
  (unless (equal? %refusal message)
    (set! %refusal message)
    (report-warning 'processes "~a; held programs run unheld, and end with Tuna" message)))

;; As Emacs's server-ensure-safe-dir: a folder another user can reach
;; would let them talk to the user's programs.
(define (%place)
  (cond
    ;; A holder listens on ID.new, ID being 16 hexadecimal digits.
    [(fx> (fx+ (string-length %held-folder) (string-length "/0123456789abcdef.new")) running:path-limit)
     (%refuse-holding! (format "the folder for held programs' sockets, ~a, is too long" %held-folder))
     #f]
    [(guard (c [(i/o-error? c) #f])
       (make-folders! %log-folder #o700)
       (make-folders! (plugins:data-folder) #o755)
       (make-folders! %held-folder #o700)
       #t)
     (cond
       [(find (lambda (folder) (not (running:safe-folder? folder))) (%folders-to-check))
        => (lambda (folder)
             (%refuse-holding! (format "~a is not the user's alone" folder))
             #f)]
       [(not running:holder-script)
        (%refuse-holding! "the holder's script is missing")
        #f]
       [else
        (running:make-place %held-folder (plugins:instance-key) (plugins:data-folder) %log-folder
          (car (chez:command-line)) running:holder-script (format "~s" (%holder-directories))
          (and %own-unit? %systemd-run))])]
    [else
     (%refuse-holding! (format "cannot make ~a" %held-folder))
     #f]))

(module %internals
  (check-main-thread check-process check-signal check-procedure input-bytes environment-changes? command-line-strings? make-checked-options no-options
   ignore-exit without-cancels start-program run-program first-line call-back reporting)

  (define (check-main-thread who)
    (unless (running:on-main-thread?)
      (assertion-violation who "not on the main thread")))

  (define (check-signal who v)
    (unless (and (symbol? v) (memq v (enum-set->list (enum-set-universe (%signals)))))
      (assertion-violation who "not a processes:signal name" v)))

  (define (check-process who v)
    (unless (running:process? v)
      (assertion-violation who "not a process" v)))

  (define (c-string? s)
    (and (string? s)
         (let loop ([i 0])
           (or (fx= i (string-length s))
               (and (not (char=? (string-ref s i) #\nul)) (loop (fx+ i 1)))))))

  (define (command-line-strings? v)
    (and (list? v) (pair? v) (for-all c-string? v)))

  (define (check-command who program arguments)
    (unless (c-string? program)
      (assertion-violation who "not a string free of NUL characters" program))
    (unless (and (list? arguments) (for-all c-string? arguments))
      (assertion-violation who "not a list of strings free of NUL characters" arguments)))

  (define (check-procedure who v)
    (unless (procedure? v)
      (assertion-violation who "not a procedure" v)))

  (define (check-options who v)
    (unless (running:options? v)
      (assertion-violation who "not processes:options" v)))

  (define (input-bytes who input)
    (cond
      [(string? input) (string->utf8 input)]
      [(bytevector? input) input]
      [else (assertion-violation who "not a string or bytevector" input)]))

  (define (environment-change? change)
    (and (pair? change)
         (c-string? (car change))
         (fx> (string-length (car change)) 0)
         (not (memv #\= (string->list (car change))))
         (or (not (cdr change)) (c-string? (cdr change)))))

  (define (environment-changes? v)
    (and (list? v) (for-all environment-change? v)))

  (define (dimension? v) (and (fixnum? v) (fx<= 0 v 65535)))

  (define (make-checked-options directory environment terminal separate-stderr query-on-exit held)
    (define who 'processes:options)
    (unless (or (not directory) (c-string? directory))
      (assertion-violation who "not a directory string or #f" directory))
    (unless (or (not environment) (environment-changes? environment))
      (assertion-violation who "not an association list of variable names and values" environment))
    (unless (or (not terminal) (and (pair? terminal) (dimension? (car terminal)) (dimension? (cdr terminal))))
      (assertion-violation who "not a pair of rows and columns from 0 to 65535, or #f" terminal))
    (unless (boolean? separate-stderr)
      (assertion-violation who "not a boolean" separate-stderr))
    (unless (boolean? query-on-exit)
      (assertion-violation who "not a boolean" query-on-exit))
    (unless (or (not held) (memq held (enum-set->list (enum-set-universe (%held-modes)))))
      (assertion-violation who "not a processes:held-mode name or #f" held))
    (when (and terminal separate-stderr)
      (assertion-violation who "a terminal joins standard error to the output" terminal))
    (running:make-options directory environment terminal separate-stderr query-on-exit held))

  (define no-options (running:make-options #f #f #f #f #t #f))

  (define (ignore-exit status) (void))

  ;; A cancel landing between the steps of a change to a process would
  ;; leave it half made, such as input queued that no thread writes, and
  ;; one landing in a delivery would lose output its modules never see
  ;; again.
  (define (without-cancels thunk)
    (call-with-cancellation-masked (lambda (restore) (thunk))))

  ;; A raise is reported, as a hook reports an entry's, so the other
  ;; modules following the process still get theirs.
  (define (reporting procedure)
    (lambda arguments
      (call/cc
        (lambda (k)
          (with-exception-handler
            (lambda (c)
              (report c)
              (unless (warning-only? c)
                (k (void))))
            (lambda () (apply procedure arguments)))))))

  (define (start-program program arguments on-output on-exit options on-error-output)
    (check-main-thread 'processes:start)
    (check-command 'processes:start program arguments)
    (check-procedure 'processes:start on-output)
    (check-procedure 'processes:start on-exit)
    (check-options 'processes:start options)
    (when on-error-output
      (check-procedure 'processes:start on-error-output)
      (when (running:options-terminal options)
        (assertion-violation 'processes:start "a terminal joins standard error to the output" options)))
    (without-cancels
      (lambda ()
        (let ([options (if on-error-output (running:options-with-separate-stderr options) options)]
              [place (and (running:options-held options) (hold?) (%place))])
          (if place
              (running:start-held! program arguments options (call-back) (current-owner)
                (plugins:module-source (current-owner)) (running:options-held options) place
                (reporting on-output) (reporting on-exit) (and on-error-output (reporting on-error-output)))
              (running:start! program arguments options (call-back)
                (reporting on-output) (reporting on-exit) (and on-error-output (reporting on-error-output))))))))

  (define (call-back)
    (let ([owner (current-owner)])
      (lambda (thunk) (call-as-owner owner thunk))))

  ;; A cancel, stop or raise that ends the task, such as the stop exit
  ;; sends, reaches the task where it paused, and stops the program on its
  ;; way.
  (define (run-program program arguments input options)
    (check-command 'processes:run program arguments)
    (check-options 'processes:run options)
    (when (running:options-terminal options)
      (assertion-violation 'processes:run "a program run to its end has no terminal" options))
    (let ([bytes (and input (input-bytes 'processes:run input))] [process #f])
      (with-exception-handler
        (lambda (c)
          (when process (running:stop! process))
          (raise-continuable c))
        (lambda ()
          (suspend
            (lambda (resume)
              (without-cancels
                (lambda ()
                  (set! process
                    (running:start-run! program arguments bytes options (call-back) resume))))))))))

  (define (first-line bytes)
    (let ([text (utf8->string bytes)])
      (let loop ([i 0])
        (cond
          [(fx= i (string-length text)) text]
          [(char=? (string-ref text i) #\newline) (substring text 0 i)]
          [else (loop (fx+ i 1))])))))

(import %internals)

(define-syntax options
  (lambda (x)
    (define defaults
      (list (cons 'directory #'#f) (cons 'environment #'#f) (cons 'terminal #'#f) (cons 'separate-stderr #'#f)
            (cons 'query-on-exit #'#t) (cons 'held #'#f)))
    (define names (map car defaults))
    (define (check-names given)
      (let loop ([given given] [seen '()])
        (unless (null? given)
          (let ([name (syntax->datum (car given))])
            (unless (memq name names)
              (syntax-violation 'processes:options "unknown clause" x (car given)))
            (when (memq name seen)
              (syntax-violation 'processes:options "clause given twice" x (car given)))
            (loop (cdr given) (cons name seen))))))
    (syntax-case x ()
      [(_ [name value] ...)
       (for-all identifier? #'(name ...))
       (begin
         (check-names #'(name ...))
         (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
           (with-syntax ([(argument ...)
                          (let ([given (map cons (syntax->datum #'(name ...)) #'(temporary ...))])
                            (map (lambda (name) (cdr (or (assq name given) (assq name defaults)))) names))])
             #'(let* ([temporary value] ...) (make-checked-options argument ...)))))]
      [_ (syntax-violation 'processes:options "expected (processes:options [name value] ...)" x)])))

(define (options? v) (running:options? v))

(define (environment? v) (environment-changes? v))

(define (command-line? v) (command-line-strings? v))

(define (options-directory options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-directory "not processes:options" options))
  (running:options-directory options))

(define (options-environment options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-environment "not processes:options" options))
  (running:options-environment options))

(define (options-terminal options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-terminal "not processes:options" options))
  (running:options-terminal options))

(define (options-separate-stderr options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-separate-stderr "not processes:options" options))
  (running:options-separate-stderr options))

(define (options-query-on-exit options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-query-on-exit "not processes:options" options))
  (running:options-query-on-exit options))

(define (options-held options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-held "not processes:options" options))
  (running:options-held options))

(define start
  (case-lambda
    [(program arguments on-output) (start-program program arguments on-output ignore-exit no-options #f)]
    [(program arguments on-output on-exit)
     (start-program program arguments on-output on-exit no-options #f)]
    [(program arguments on-output on-exit options)
     (start-program program arguments on-output on-exit options #f)]
    [(program arguments on-output on-exit options on-error-output)
     (start-program program arguments on-output on-exit options on-error-output)]))

(define run
  (case-lambda
    [(program arguments) (run-program program arguments #f no-options)]
    [(program arguments input) (run-program program arguments input no-options)]
    [(program arguments input options) (run-program program arguments input options)]))

;; Lines are decoded only once whole, since a chunk can end inside a
;; character.
(define line-receiver
  (case-lambda
    [(on-line) (line-receiver on-line 10)]
    [(on-line separator)
     (check-procedure 'processes:line-receiver on-line)
     (unless (and (fixnum? separator) (fx<= 0 separator 255))
       (assertion-violation 'processes:line-receiver "not a byte" separator))
     (let ([held '()] [skipping? #f] [last-end 0] [trim? (fx= separator 10)])
       (define (line-text parts)
         (let* ([bytes (cond
                         [(null? (cdr parts)) (car parts)]
                         [else
                          (let ([joined (make-bytevector
                                          (fold-left (lambda (n part) (+ n (bytevector-length part))) 0 parts))])
                            (fold-left
                              (lambda (at part)
                                (bytevector-copy! part 0 joined at (bytevector-length part))
                                (+ at (bytevector-length part)))
                              0 parts)
                            joined)])]
                [n (bytevector-length bytes)])
           (utf8->string
             (cond
               [(and trim? (fx> n 0) (fx= (bytevector-u8-ref bytes (fx- n 1)) 13))
                (let ([trimmed (make-bytevector (fx- n 1))])
                  (bytevector-copy! bytes 0 trimmed 0 (fx- n 1))
                  trimmed)]
               [else bytes]))))
       (define (part bytes start end)
         (let ([p (make-bytevector (fx- end start))])
           (bytevector-copy! bytes start p 0 (fx- end start))
           p))
       (lambda (bytes end)
         (cond
           [(eof-object? bytes)
            (unless (or skipping? (null? held))
              (on-line (line-text (reverse held)) end))
            (set! held '())
            (on-line bytes end)]
           [else
            (let ([start (- end (bytevector-length bytes))] [n (bytevector-length bytes)])
              (when (> start last-end)
                (set! held '())
                (set! skipping? #t))
              (set! last-end end)
              (let loop ([i 0])
                (let scan ([j i])
                  (cond
                    [(fx= j n)
                     (unless (or skipping? (fx= i n))
                       (set! held (cons (part bytes i n) held)))]
                    [(fx= (bytevector-u8-ref bytes j) separator)
                     (cond
                       [skipping? (set! skipping? #f)]
                       [else
                        (let ([line (line-text (reverse (cons (part bytes i j) held)))])
                          (set! held '())
                          (on-line line (+ start j 1)))])
                     (loop (fx+ j 1))]
                    [else (scan (fx+ j 1))]))))])))]))

(define (text-receiver on-text)
  (check-procedure 'processes:text-receiver on-text)
  (let ([held #vu8()] [last-end 0])
    (define (continuation? b) (fx= (fxand b #xC0) #x80))
    (define (sequence-length lead)
      (cond [(fx>= lead #xF0) 4] [(fx>= lead #xE0) 3] [(fx>= lead #xC0) 2] [else 1]))
    (define (cut-at bytes)
      (let ([n (bytevector-length bytes)])
        (let loop ([i (fx- n 1)])
          (cond
            [(or (fx< i 0) (fx< i (fx- n 3))) n]
            [(continuation? (bytevector-u8-ref bytes i)) (loop (fx- i 1))]
            [(fx< (fx- n i) (sequence-length (bytevector-u8-ref bytes i))) i]
            [else n]))))
    (define (skip-cut-start bytes)
      (let ([n (bytevector-length bytes)])
        (let loop ([i 0])
          (if (and (fx< i n) (continuation? (bytevector-u8-ref bytes i)))
              (loop (fx+ i 1))
              i))))
    (define (slice bytes start end)
      (let ([part (make-bytevector (fx- end start))])
        (bytevector-copy! bytes start part 0 (fx- end start))
        part))
    (lambda (bytes end)
      (cond
        [(eof-object? bytes)
         (when (fx> (bytevector-length held) 0)
           (let ([rest held])
             (set! held #vu8())
             (on-text (utf8->string rest) end)))
         (on-text bytes end)]
        [else
         (let* ([gap? (> (- end (bytevector-length bytes)) last-end)]
                [skip (cond [gap? (set! held #vu8()) (skip-cut-start bytes)] [else 0])]
                [joined (if (and (fx= skip 0) (fx= (bytevector-length held) 0))
                            bytes
                            (let* ([n (fx- (bytevector-length bytes) skip)]
                                   [h (bytevector-length held)]
                                   [all (make-bytevector (fx+ h n))])
                              (bytevector-copy! held 0 all 0 h)
                              (bytevector-copy! bytes skip all h n)
                              all))]
                [cut (cut-at joined)])
           (set! last-end end)
           (set! held (slice joined cut (bytevector-length joined)))
           (when (fx> cut 0)
             (on-text (utf8->string (if (fx= cut (bytevector-length joined)) joined (slice joined 0 cut)))
                      (- end (bytevector-length held)))))]))))

(define (send! process input)
  (check-main-thread 'processes:send!)
  (check-process 'processes:send! process)
  (let ([bytes (input-bytes 'processes:send! input)])
    (when (running:process-input-ended? process)
      (assertion-violation 'processes:send! "the input was closed" process))
    (without-cancels (lambda () (running:send! process bytes)))
    (void)))

(define (close-input! process)
  (check-main-thread 'processes:close-input!)
  (check-process 'processes:close-input! process)
  (without-cancels (lambda () (running:close-input! process)))
  (void))

(define (resize! process rows columns)
  (check-main-thread 'processes:resize!)
  (check-process 'processes:resize! process)
  (unless (running:process-terminal process)
    (assertion-violation 'processes:resize! "not a process with a terminal" process))
  (unless (and (fixnum? rows) (fx<= 0 rows 65535))
    (assertion-violation 'processes:resize! "not a number of rows from 0 to 65535" rows))
  (unless (and (fixnum? columns) (fx<= 0 columns 65535))
    (assertion-violation 'processes:resize! "not a number of columns from 0 to 65535" columns))
  (running:resize! process rows columns)
  (void))

(define (stop! process)
  (check-main-thread 'processes:stop!)
  (check-process 'processes:stop! process)
  (without-cancels (lambda () (running:stop! process)))
  (void))

(define (signal! process name)
  (check-main-thread 'processes:signal!)
  (check-process 'processes:signal! process)
  (check-signal 'processes:signal! name)
  (running:signal! process name)
  (void))

;; (process) signals a group only through the process that leads it, which
;; a shell's job is not; sh knows the signals' numbers on each system.
(define (signal-foreground! process name)
  (check-main-thread 'processes:signal-foreground!)
  (check-process 'processes:signal-foreground! process)
  (check-signal 'processes:signal-foreground! name)
  (unless (running:process-terminal process)
    (assertion-violation 'processes:signal-foreground! "not a process with a terminal" process))
  (let ([group (foreground-group process)])
    ;; kill takes -1 for every process of the user's.
    (and group
         (> group 1)
         (let-values ([(status output errors)
                       (run "/bin/sh"
                         (list "-c" "kill -s \"$1\" -- \"-$2\"" "sh" (string-upcase (symbol->string name)) (number->string group)))])
           (eqv? status 0)))))

(define (all) (running:all-processes))

(define (id process)
  (check-process 'processes:id process)
  (running:process-id process))

(define (pid process)
  (check-process 'processes:pid process)
  (running:process-pid process))

(define (command-line process)
  (check-process 'processes:command-line process)
  (running:process-command-line process))

(define (status process)
  (check-process 'processes:status process)
  (running:process-status process))

(define (status-text status)
  (cond
    [(eqv? status 0) "finished"]
    [(and (fixnum? status) (fx> status 0)) (format "exited with code ~a" status)]
    [(fixnum? status) (format "ended by signal ~a" (fx- 0 status))]
    [(condition? status) "could not start"]
    [else (assertion-violation 'processes:status-text "not an exit status" status)]))

(define (foreground-group process)
  (check-process 'processes:foreground-group process)
  (if (running:process-held? process)
      (suspend
        (lambda (resume)
          (running:foreground-group process (lambda (group) (resume (lambda () group))))))
      (running:foreground-group process values)))

(define (output-end process)
  (check-process 'processes:output-end process)
  (running:output-end process))

(define (error-output process)
  (check-process 'processes:error-output process)
  (running:error-output process))

(define (report-error-output process who)
  (check-process 'processes:report-error-output process)
  (unless (or (symbol? who) (string? who))
    (assertion-violation 'processes:report-error-output "not a symbol or string" who))
  (let ([errors (running:error-output process)])
    (when (and errors (fx> (bytevector-length errors) 0))
      (report-warning who "~a" (first-line errors)))))

(define (set-buffer! process buffer)
  (check-main-thread 'processes:set-buffer!)
  (check-process 'processes:set-buffer! process)
  (unless (or (not buffer) (buffers:buffer? buffer))
    (assertion-violation 'processes:set-buffer! "not a buffer or #f" buffer))
  (running:process-buffer-set! process buffer)
  (void))

(define (buffer process)
  (check-process 'processes:buffer process)
  (let ([b (running:process-buffer process)])
    (and b (buffers:live? b) b)))

(define (query-on-exit? process)
  (check-process 'processes:query-on-exit? process)
  (and (running:process-query-on-exit? process) (not (running:process-held? process))))

(define (set-query-on-exit! process query?)
  (check-main-thread 'processes:set-query-on-exit!)
  (check-process 'processes:set-query-on-exit! process)
  (unless (boolean? query?)
    (assertion-violation 'processes:set-query-on-exit! "not a boolean" query?))
  (running:process-query-on-exit?-set! process query?)
  (void))

(define (%active-processes-question verb)
  (and (confirm-kill?)
       (exists (lambda (p) (and (query-on-exit? p) (not (status p)))) (all))
       (format "Active processes exist; kill them and ~a anyway? " verb)))

(define (process? v) (running:process? v))

(define (%held-paths)
  (if (file-directory? %held-folder)
      (let loop ([names (directory-list %held-folder)] [ids '()])
        (if (null? names)
            (map (lambda (id) (string-append %held-folder "/" id)) ids)
            (let ([id (if (string=? (path-extension (car names)) "spec") (path-root (car names)) (car names))])
              (loop (cdr names) (if (or (memv #\. (string->list id)) (member id ids)) ids (cons id ids))))))
      '()))

(define (%on-thread thunk)
  (let-values ([(how detail) (join-task (fork-task (lambda (restore) (thunk))))])
    (case how
      [(returned) (apply values detail)]
      [(raised) (raise detail)]
      [else (raise (make-cancelled detail))])))

;; A holder attached to this Tuna would keep a scan waiting, as for a
;; Tuna that has just died, so a reattach waits for a scan under way and
;; a scan passes over what is attached. The folder is listed here, not on
;; the scan's thread, where it could hold the spec of a program this Tuna
;; has started since. Callers at once share one scan.
(define %scan-waiters #f)

(define (%scan!)
  (let* ([attached (map running:process-id (filter running:process-held? (running:all-processes)))]
         [paths (remp (lambda (path) (member (path-last path) attached)) (%held-paths))])
    (%on-thread
      (lambda ()
        (filter values
          (map (lambda (path)
                 (let ([c (running:connect-started path (running:spec-deadline path))])
                   (cond
                     [(pair? c) (running:close-connection! c) (cdr c)]
                     [else c])))
               paths))))))

(define (%await-scan)
  (when %scan-waiters
    (suspend (lambda (resume) (set! %scan-waiters (cons resume %scan-waiters))))))

(define (%holders)
  (cond
    [%scan-waiters (suspend (lambda (resume) (set! %scan-waiters (cons resume %scan-waiters))))]
    [else
     (set! %scan-waiters '())
     (let ([outcome (guard (c [#t (lambda () (raise c))])
                      (let ([found (%scan!)]) (lambda () found)))])
       (let ([waiters %scan-waiters])
         (set! %scan-waiters #f)
         (for-each (lambda (resume) (resume outcome)) waiters))
       (outcome))]))

(define (%attached? info)
  (exists (lambda (p) (string=? (running:process-id p) (running:holder-info-id info))) (running:all-processes)))

(define (%current? info) (eqv? (running:holder-info-version info) running:protocol-version))

;; A plugin takes its programs back in the task that asks for them, so
;; its restoring is over once that task has ended. One that did not
;; return may have left a program it would take back at the next start.
(define %asking '())
(define %restored '())
(define %unrestored '())

(define (%note-asking!)
  (let ([task (current-task)])
    (%settle-asking!)
    (unless (assq task %asking)
      (set! %asking (cons (cons task (current-owner)) %asking)))))

(define (%settle-asking!)
  (let-values ([(ended going) (partition (lambda (asking) (eq? (task-state (car asking)) 'done)) %asking)])
    (set! %asking going)
    (for-each
      (lambda (asking)
        (let-values ([(how detail) (join-task (car asking))])
          (if (eq? how 'returned)
              (set! %restored (%including (cdr asking) %restored))
              (set! %unrestored (%including (cdr asking) %unrestored)))))
      ended)))

(define (%including v items) (if (member v items) items (cons v items)))

(define (%other-asking)
  (%settle-asking!)
  (find (lambda (asking) (not (eq? (car asking) (current-task)))) %asking))

;; What a plugin took back, or could not reach as it asked, was not left
;; by it, though the holder of a program that has ended answers for a
;; moment more, and another Tuna may let go of a program at any time.
(define %accounted '())

(define (%account! id) (set! %accounted (%including id %accounted)))

(define (%held-by-caller)
  (%note-asking!)
  (let* ([owner (current-owner)]
         [infos (filter (lambda (info)
                          (and (not (%attached? info))
                               (let ([starter (running:holder-info-starter info)]) (or (not starter) (equal? starter owner)))))
                        (%holders))])
    (for-each %account! (map running:holder-info-id (filter running:holder-info-refused? infos)))
    infos))

(define (held)
  (check-main-thread 'processes:held)
  (remp held-elsewhere? (%held-by-caller)))

;; A program that another Tuna of this data folder has, or whose holder
;; does not answer, may still run, so a plugin that must not start a second
;; asks for these too. A holder that does not answer names no starter.
(define (held-anywhere)
  (check-main-thread 'processes:held-anywhere)
  (%held-by-caller))

(define (held-elsewhere? held)
  (%check-held 'processes:held-elsewhere? held)
  (or (running:holder-info-refused? held) (not (%current? held))))

(define (held-program? v) (running:holder-info? v))

(define (%check-held who v)
  (unless (running:holder-info? v) (assertion-violation who "not a held program" v)))

(define (held-id held)
  (%check-held 'processes:held-id held)
  (running:holder-info-id held))

(define (held-command-line held)
  (%check-held 'processes:held-command-line held)
  (running:holder-info-command-line held))

(define (held-directory held)
  (%check-held 'processes:held-directory held)
  (running:holder-info-directory held))

(define (held-started held)
  (%check-held 'processes:held-started held)
  (running:holder-info-started held))

(define (held-status held)
  (%check-held 'processes:held-status held)
  (running:holder-info-status held))

(define (%id? v)
  (and (string? v) (fx= (string-length v) 16)
       (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) (string->list v))))

;; The receivers exist before output can arrive, as at a start, so a
;; plugin makes its buffer or chat first.
(define reattach
  (case-lambda
    [(id on-output on-exit) (reattach id on-output on-exit 0 #f)]
    [(id on-output on-exit from) (reattach id on-output on-exit from #f)]
    [(id on-output on-exit from on-error-output)
     (check-main-thread 'processes:reattach)
     (unless (%id? id) (assertion-violation 'processes:reattach "not a held program's id" id))
     (check-procedure 'processes:reattach on-output)
     (check-procedure 'processes:reattach on-exit)
     (unless (or (not on-error-output) (procedure? on-error-output))
       (assertion-violation 'processes:reattach "not a procedure or #f" on-error-output))
     (unless (and (integer? from) (exact? from) (>= from 0))
       (assertion-violation 'processes:reattach "not an offset" from))
     (%await-scan)
     (let ([path (string-append %held-folder "/" id)])
       (and (not (exists (lambda (p) (string=? (running:process-id p) id)) (running:all-processes)))
            (file-exists? path)
            (let ([c (%on-thread (lambda () (running:connect-held path)))])
              (cond
                [(not (pair? c)) #f]
                [(not (%current? (cdr c))) (running:close-connection! c) #f]
                [else
                 (without-cancels
                   (lambda ()
                     (%account! id)
                     (running:reattach! c from (call-back) (reporting on-output) (reporting on-exit)
                       (and on-error-output (reporting on-error-output)))))]))))]))

(define (held? process)
  (check-process 'processes:held? process)
  (running:process-held? process))

(define (seen process)
  (check-process 'processes:seen process)
  (running:process-held-seen process))

;; A plugin may ask while the holders are asked here.
(define (%unclaimed)
  (cond
    [(%other-asking) => (lambda (asking) (join-task (car asking)) (%unclaimed))]
    [else
     (let ([infos (%holders)])
       (if (%other-asking)
           (%unclaimed)
           (remp (lambda (info)
                   (or (%attached? info) (running:holder-info-refused? info) (member (running:holder-info-id info) %accounted)))
                 infos)))]))

(define (%described info)
  (let ([command (running:holder-info-command-line info)])
    (string-append
      (if (and (list? command) (for-all string? command))
          (apply string-append (car command) (map (lambda (a) (string-append " " a)) (cdr command)))
          "an unknown program")
      (cond
        [(not (%current? info)) " (of another Tuna version)"]
        [(running:holder-info-status info) => (lambda (status) (string-append " (" (status-text status) ")"))]
        [else ""]))))

(define (%stop-unattached! infos)
  (%on-thread
    (lambda ()
      (for-each
        (lambda (info)
          (let ([c (running:connect-held (string-append %held-folder "/" (running:holder-info-id info)))])
            (when (pair? c) (running:stop-connection! c))))
        infos))))

(commands:define-command (stop-held)
  "Ends every held program of this Tuna's data folder, after asking, as tmux's kill-server ends every pane."
  (let* ([attached (filter (lambda (p) (and (running:process-held? p) (not (running:process-status p)))) (all))]
         [unattached (filter (lambda (info) (not (or (%attached? info) (running:holder-info-refused? info)))) (%holders))]
         [names (append (map (lambda (p) (apply string-append (car (command-line p))
                                           (map (lambda (a) (string-append " " a)) (cdr (command-line p)))))
                             attached)
                        (map %described unattached))])
    (cond
      [(null? names) (ask:message "No held programs")]
      [(ask:yes-or-no? (format "End ~a held program~a: ~{~a~^, ~}? " (length names) (if (null? (cdr names)) "" "s") names))
       (for-each stop! attached)
       (%stop-unattached! unattached)])))

(commands:define-command (stop-unclaimed)
  "Ends the held programs that no plugin took back, which Tuna reports at its start."
  (let ([unclaimed (%unclaimed)])
    (if (null? unclaimed)
        (ask:message "No unclaimed held programs")
        (%stop-unattached! unclaimed))))

;; A plugin that asked takes back every program its saved data names, so an
;; ended one it left would be shown by no later Tuna either. Saved data is
;; filed by its plugin's source, so a plugin of the same name from another
;; source has none of what the program's own plugin may yet show.
(define (%forgotten? info)
  (let ([starter (running:holder-info-starter info)])
    (and (%current? info)
         (running:holder-info-status info)
         (member starter %restored)
         (not (member starter %unrestored))
         (equal? (running:holder-info-source info) (plugins:module-source starter)))))

;; A mistaken edit of the configuration must end no work, so a program
;; nobody took back keeps running.
(define (%report-unclaimed next)
  (next)
  (when (file-directory? %held-folder)
    (spawn-task
      (lambda (restore)
        (let-values ([(forgotten kept) (partition %forgotten? (%unclaimed))])
          (unless (null? forgotten)
            (report-warning 'processes "held programs that no plugin took back had ended: ~{~a~^, ~}" (map %described forgotten))
            (%stop-unattached! forgotten))
          (unless (null? kept)
            (report-warning 'processes
              "held programs that no plugin took back are kept: ~{~a~^, ~}; processes:stop-unclaimed ends them"
              (map %described kept))))))))

(define (%stop-buffer-processes killed)
  (for-each
    (lambda (process)
      (when (eq? (running:process-buffer process) killed)
        (stop! process)))
    (all)))

(define (%post thunk)
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (thunk))))))

(hooks:add! buffers:killed %stop-buffer-processes)
;; After files' question at -20, since a process may end while the user
;; answers it, and below the default 0, since Emacs runs
;; kill-emacs-query-functions after both.
(hooks:add! ending:questions %active-processes-question -10)
(advice-add! plugins:configuration-loaded %report-unclaimed)

;; Threads forked by the library act for no owner, so what they post goes
;; through this module; advice on report may change what only the main
;; thread may change, so another thread's report is posted there.
(running:set-poster! (lambda (p) (%post (lambda () (without-cancels (lambda () (running:deliver! p)))))))
(running:set-reporter! (lambda (c) (if (running:on-main-thread?) (report c) (%post (lambda () (report c))))))
(running:set-log-limit! (log-size))
(on-exit running:wait-for-spawns!)
(on-exit running:flush-held!)
;; A held program's socket, or its spec while it starts, is in the folder
;; for as long as its holder runs, so an empty folder at exit has no
;; holder that this Tuna started or could start.
(on-exit (lambda () (delete-directory %held-folder)))
