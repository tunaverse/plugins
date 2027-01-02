#!tuna
(plugin processes)
(import (paths) (jobs) (tables) (timers) (saved) (buffers) (hooks) (options) (plugins) (commands) (ask) (ending)
        (prefix (paths text) text:) (prefix (processes running) running:) (only (host) host-name) (only (remote-server job) clock-with-sleep)
        (only (plugins files) runtime-folder string-prefix?) (only (store) make-folders!)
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

(define (%check-program v)
  (unless (and (string? v) (fx> (string-length v) 0))
    (assertion-violation 'processes:program-path "not a program's name" v)))

;; With FOLDER, whose computer is asked, PROGRAM may be a list, for a list
;; at one question.
(define program-path
  (case-lambda
    [(program)
     (%check-program program)
     (running:program-in program (running:path-folders (or (getenv "PATH") "")))]
    [(program folder)
     (unless (text:path? folder)
       (assertion-violation 'processes:program-path "not a path" folder))
     (cond
       [(not (list? program)) (car (program-path (list program) folder))]
       [(not (%elsewhere? folder)) (map program-path program)]
       [else
        (for-each %check-program program)
        (let ([found (jobs:call %program-finder folder program)])
          (unless (and (list? found) (fx= (length found) (length program)) (for-all (lambda (v) (or (not v) (string? v))) found))
            (error 'processes:program-path (string-append "on " (%computer-label folder) ": what it says of its programs makes no sense")))
          (map (lambda (name) (and name (paths:name->path name folder))) found))])]))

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
         '("processes/running.sls" "host.sls" "process.sls" "net.sls" "remote-server/job.sls"))))

;; A configuration may change the PATH that programs are found on, which
;; must not keep the holder from starting.
(define %systemd-run (program-path "systemd-run"))

;; Without XDG_RUNTIME_DIR the folders are in one every user may write,
;; where another user could make one first and put what they like below.
(define (%folders-to-check)
  (let ([runtime (getenv "XDG_RUNTIME_DIR")])
    (if (and runtime (fx> (string-length runtime) 0))
        (list %held-folder)
        (let* ([held (path-parent %held-folder)] [runtime (path-parent held)])
          (list (path-parent runtime) runtime held %held-folder)))))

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

;;; Programs on other computers

(jobs:define-disk-worker (%runner folder input emit receive)
  (import (processes there))
  (run-there folder input emit receive))

(jobs:define-disk-worker (%holder folder input emit receive)
  (import (processes there))
  (hold-there folder input emit receive))

(jobs:define-disk-worker (%joiner top input emit receive)
  (may-run-late)
  (import (processes there))
  (join-there (vector-ref input 0) (vector-ref input 1) (vector-ref input 2) (vector-ref input 3) emit receive))

;; A stop is as right an hour later.
(jobs:define-disk-worker (%stopper top input emit)
  (may-run-late)
  (import (processes there))
  (emit (stop-there (car input) (cdr input))))

(jobs:define-disk-worker (%signaller top input emit)
  (import (processes there))
  (emit (signal-there (vector-ref input 0) (vector-ref input 1) (vector-ref input 2))))

(jobs:define-disk-worker (%foreground-finder top id emit)
  (may-run-late)
  (import (processes there))
  (emit (foreground-there id)))

(jobs:define-disk-worker (%program-finder folder names emit)
  (may-run-late)
  (import (processes there))
  (emit (programs-there names)))

(jobs:define-disk-worker (%lister top input emit)
  (may-run-late)
  (import (processes there))
  (emit (list-there)))

(jobs:define-disk-worker (%logout-asker top input emit)
  (may-run-late)
  (import (processes there))
  (emit (logout-ends-programs?)))

(define (%elsewhere? folder)
  (and folder (fx> (text:computer-length folder) 0) (not (string=? (paths:computer folder) "/"))))

(define (%computer-label path)
  (let ([computer (paths:computer path)]) (substring computer 1 (fx- (string-length computer) 2))))

(define (%holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length text))
           (or (string=? (substring text i (fx+ i n)) part) (loop (fx+ i 1)))))))

;; What a program on COMPUTER is given for S: the name, when S is a path
;; there. A path inside S would reach the program with its computer, which
;; many programs pass over without a word.
(define (%name-for who computer s)
  (let ([given (cond
                 [(or (not (text:path? s)) (string=? (paths:computer s) "/")) s]
                 [(string=? (paths:computer s) computer) (paths:path->name s)]
                 [else (assertion-violation who "a path on another computer than the program's folder" s)])])
    (when (%holds? given computer)
      (assertion-violation who "a path inside a text; put its name there with paths:path->name" s))
    given))

(define (%environment-for who computer changes)
  (and changes (map (lambda (change) (cons (car change) (and (cdr change) (%name-for who computer (cdr change))))) changes)))

;; The programs on other computers that Tuna has yet to see the end of:
;; each its id, that computer's own id of its start, or #f, and whether it
;; is to end, as the user stopped it or its starter was told of its end.
;; That is kept until the computer has answered, or its holder would stay
;; for ever.
(saved:define-saved %known '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e) (and (vector? e) (fx= (vector-length e) 3) (string? (vector-ref e 0)) (or (not (vector-ref e 1)) (string? (vector-ref e 1)))
                                   (boolean? (vector-ref e 2))))
                  v))))

(define (%known-of id) (find (lambda (e) (string=? id (vector-ref e 0))) (%known)))

(define (%forget-known! id) (when (%known-of id) (saved:set! %known (remp (lambda (e) (string=? id (vector-ref e 0))) (%known)))))

(define (%note-known! id boot stopped?)
  (let ([e (vector id boot stopped?)])
    (unless (equal? e (%known-of id))
      (saved:set! %known (cons e (remp (lambda (e) (string=? id (vector-ref e 0))) (%known)))))))

(define (%note-stopped! id) (let ([e (%known-of id)]) (%note-known! id (and e (vector-ref e 1)) #t)))

;; A held program on another computer. PROCESS is #f until it is joined,
;; when a reattach waits for it, whose ANSWER is called once, with the
;; process or what is known in place of it. UNSETTLED? says that whether its
;; holder ever started is not known. KEPT holds what was typed while it was
;; not joined, the newest first, and TIMER the one that finds the oldest of
;; it late. REFUSES? says that something typed was lost, and that the user
;; has yet to say that he knows; then KEPT holds nothing typed. HOST is
;; the computer's own name. JOINS? says that JOB is to join a program that
;; may go on whatever becomes of the job, and is not the one that starts it.
(define-record-type %away
  (sealed #t)
  (fields id (mutable process) (mutable job) make-process (mutable answer) (mutable from) (mutable unsettled?) (mutable tried?) (mutable over?) (mutable exited?)
          (mutable kept) (mutable timer) (mutable refuses?) (mutable host) (mutable joins?))
  (protocol
    (lambda (new)
      (lambda (id make-process answer from)
        (new id #f #f make-process answer from #f #f #f #f '() #f #f #f #f)))))

(define %aways '())

(define (%away-of process) (find (lambda (a) (eq? process (%away-process a))) %aways))

(define (%tell a) (lambda (frame) (jobs:send! (%away-job a) frame)))

(define (%answer! a v)
  (let ([answer (%away-answer a)])
    (when answer
      (%away-answer-set! a #f)
      (answer v))))

(define (%over! a)
  (%away-over?-set! a #t)
  (%away-kept-set! a '())
  (when (%away-timer a) (timers:cancel! (%away-timer a)))
  (set! %aways (remq a %aways))
  (when (%away-job a) (jobs:stop! (%away-job a))))

(define-condition-type &program-gone &error %make-program-gone program-gone?)

;; Of what processes:reattach raises for a program that goes on under an
;; older Tuna's holder.
(define-condition-type &older-holder &error %make-older-holder older-holder?)

(define (%failure message) (condition (make-error) (make-who-condition 'processes) (make-message-condition message)))

(define (%on a message) (string-append "on " (%computer-label (%away-id a)) ": " message))

;; What became of the program is not known here, though it may go on there.
(define (%lost a message) (condition (jobs:make-unanswered) (%failure (%on a message))))

(define %end-away!
  (case-lambda
    [(a ending) (%end-away! a ending #f)]
    [(a ending reported?)
     (%over! a)
     (if (%away-process a)
         (running:there-ended! (%away-process a) ending reported?)
         (%answer! a ending))]))

(define (%start-job! a worker path input)
  (define job #f)
  (%away-tried?-set! a #f)
  (set! job
    (call-as-owner %self
      (lambda ()
        (jobs:start worker path input
          (lambda (v) (when (and (eq? job (%away-job a)) (not (%away-over? a))) (%hear-away! a v)))
          (lambda (ended) (when (and (eq? job (%away-job a)) (not (%away-over? a))) (%job-ended! a ended)))))))
  (%away-job-set! a job))

(define (%join! a)
  (let ([p (%away-process a)] [id (%away-id a)])
    (%away-joins?-set! a #t)
    (%start-job! a %joiner (paths:computer id)
      (vector (path-last id) (if p (running:output-end p) (%away-from a)) (if p (running:errors-end p) 0) (%away-unsettled? a)))))

;; A login that was refused is not tried again by itself; once the user has
;; seen to it, the computer's state says so.
(define (%join-when-reachable! a)
  (timers:run-after 5
    (lambda ()
      (cond
        [(%away-over? a) (void)]
        [(or (jobs:computer-state (%away-id a)) (jobs:needed-consent (%away-id a))) (%join-when-reachable! a)]
        [else (%join! a) (%away-tried?-set! a #t)]))))

(define (%job-ended! a ended)
  (cond
    [(jobs:unanswered? ended)
     (when (%away-process a) (running:there-interrupted! (%away-process a)))
     (if (%away-tried? a)
         (%join-when-reachable! a)
         (begin (%join! a) (%away-tried?-set! a #t)))]
    [(condition? ended)
     (let ([goes-on? (or (%away-joined? a) (%away-joins? a))])
       (unless goes-on? (%forget-known! (%away-id a)))
       (%end-away! a (if goes-on? (condition (jobs:make-unanswered) ended) ended) #t))]
    [else (%end-away! a (%lost a "the program was lost from sight"))]))

(define (%away-joined? a) (let ([p (%away-process a)]) (and p (running:process-pid p) #t)))

(define (%fields? v type . checks)
  (and (eq? (vector-ref v 0) type) (fx= (vector-length v) (fx+ 1 (length checks)))
       (let loop ([i 1] [checks checks]) (or (null? checks) (and ((car checks) (vector-ref v i)) (loop (fx+ i 1) (cdr checks)))))))

(define (%group? v) (or (not v) (and (fixnum? v) (fx< 0 v #x80000000))))
(define (%offset? v) (and (fixnum? v) (fx<= 0 v #x1FFFFFFFFFFFFF)))
(define (%size? v)
  (define (dimension? n) (and (fixnum? n) (fx<= 0 n 65535)))
  (or (not v) (and (pair? v) (dimension? (car v)) (dimension? (cdr v)))))
(define (%exit? v)
  (or (and (fixnum? v) (fx<= -255 v 255))
      (and (list? v) (fx= (length v) 3) (eq? (car v) 'failed) (string? (caddr v)))))

;; What comes is from a computer that is not trusted with this one, so each
;; value is looked at before anything is done with it.
(define (%hear-away! a v)
  (define p (%away-process a))
  (cond
    [(not (and (vector? v) (fx> (vector-length v) 0) (symbol? (vector-ref v 0)))) (%nonsense! a)]
    [(%fields? v 'joined string? %group? %offset? command-line-strings? boolean? %size? string?)
     (let-values ([(type boot pid seen command separate-stderr? size host) (apply values (vector->list v))])
       (%away-unsettled?-set! a #f)
       (%away-tried?-set! a #f)
       (unless p (%away-process-set! a ((%away-make-process a) command separate-stderr? size (%tell a))))
       (let ([p (%away-process a)])
         (%note-known! (%away-id a) boot
           (or (running:process-stopped? p) (let ([e (%known-of (%away-id a))]) (and e (vector-ref e 2)))))
         (%away-host-set! a host)
         (running:there-joined! p pid seen size)
         (%type-kept! a)
         (%answer! a p)))]
    [(and p (%fields? v 'output values values)) (unless (running:there-output! p (vector-ref v 1) (vector-ref v 2)) (%nonsense! a))]
    [(and p (%fields? v 'errors values values)) (unless (running:there-errors! p (vector-ref v 1) (vector-ref v 2)) (%nonsense! a))]
    [(and p (%fields? v 'exit %exit?))
     (%away-exited?-set! a #t)
     (running:there-ended! p (running:decode-status (vector-ref v 1)) #f)]
    [(and p (%fields? v 'unread %offset?)) (running:there-unread! p (vector-ref v 1))]
    [(%fields? v 'closed)
     (%forget-known! (%away-id a))
     (%over! a)
     (when p (running:there-lost! p))]
    [(%fields? v 'gone string?) (%gone! a (vector-ref v 1))]
    [(%fields? v 'elsewhere)
     (%end-away! a (%lost a "another Tuna has the program, or its holder does not answer"))]
    [(%fields? v 'older)
     (%end-away! a (condition (%make-older-holder) (%lost a "the program was started by an older Tuna and goes on; processes:stop-held ends it")))]
    [else (%nonsense! a)]))

(define (%nonsense! a) (%end-away! a (%lost a "what it says of the program makes no sense")))

;; Only the computer that ran the program, and that has run since, can say
;; that it ended.
(define (%gone! a boot)
  (let* ([known (%known-of (%away-id a))] [started (and known (vector-ref known 1))])
    (%forget-known! (%away-id a))
    (cond
      [(and started (not (string=? started boot)))
       (%end-away! a (condition (%make-program-gone) (%lost a "it was restarted, or is another computer now, so the program is gone")))]
      [(%away-process a)
       (%end-away! a (if (%away-unsettled? a) (%failure (%on a "not done: the program never started")) running:lost-status))]
      [else (%end-away! a #f)])))

;; That the program ended is noted only now: a Tuna that dies before it has
;; shown the end leaves the holder, which has it, to the next one.
(define (%noting-end a on-exit)
  (lambda (status)
    (on-exit status)
    (when (%away-exited? a) (%note-stopped! (%away-id a)))))

(define (%follow! id make-process answer from)
  (let ([a (make-%away id make-process answer from)])
    (set! %aways (cons a %aways))
    a))

;;; What is typed there

;; ON-LOST is #f for what may be dropped when it is late. What reaches the
;; computer before the job that is to pass it on has begun is dropped with
;; nobody told, so it is kept here until then.
(define (%type! a bytes age on-lost)
  ;; Its holder takes a longer frame for a broken peer's and hangs up.
  (when (fx> (bytevector-length bytes) running:frame-limit) (%refuse! a))
  (cond
    [(and on-lost (%away-refuses? a)) (%tell-lost! on-lost (jobs:loss not-done))]
    [(running:there-ready? (%away-process a)) (%type-there! a bytes age on-lost)]
    [else
     (%away-kept-set! a (cons (vector bytes (- (clock-with-sleep) age) on-lost) (%away-kept a)))
     (%lose-late! a)]))

(define (%type-there! a bytes age on-lost)
  (let ([frame (running:input-frame bytes)])
    (if on-lost
        (jobs:send-in-time! (%away-job a) frame age
          (lambda (how)
            (unless (%away-over? a)
              (on-lost how)
              (%refuse! a))))
        (jobs:send-or-drop! (%away-job a) frame age))))

(define (%tell-lost! on-lost how) (spawn-task (lambda (restore) (on-lost how))))

(define (%age kept) (- (clock-with-sleep) (vector-ref kept 1)))
(define (%on-lost kept) (vector-ref kept 2))

;; What was typed after something lost was meant to come after it, so what
;; is kept is lost too.
(define (%refuse! a)
  (%away-refuses?-set! a #t)
  (let-values ([(typed others) (partition %on-lost (%away-kept a))])
    (%away-kept-set! a others)
    (for-each (lambda (kept) (%tell-lost! (%on-lost kept) (jobs:loss not-done))) (reverse typed))))

(define (%lose-late! a)
  (define (late? kept) (>= (%age kept) jobs:late-after))
  (when (exists (lambda (kept) (and (%on-lost kept) (late? kept))) (%away-kept a)) (%refuse! a))
  (%away-kept-set! a (remp late? (%away-kept a)))
  (%watch-kept! a))

(define (%watch-kept! a)
  (unless (or (null? (%away-kept a)) (%away-timer a))
    (%away-timer-set! a
      (call-as-owner %self
        (lambda ()
          (timers:run-after (max 0 (- jobs:late-after (apply max (map %age (%away-kept a)))))
            (lambda ()
              (%away-timer-set! a #f)
              (unless (%away-over? a) (%lose-late! a)))))))))

(define (%type-kept! a)
  (%lose-late! a)
  (let ([kept (reverse (%away-kept a))])
    (%away-kept-set! a '())
    (for-each (lambda (k) (%type-there! a (vector-ref k 0) (%age k) (%on-lost k))) kept)))

(define (%refuse-elsewhere who what folder)
  (error who (format "~a, not yet on another computer: ~a" what folder)))

(define %asked-about-logout '())

(define (%warn-of-logout! folder)
  (let ([computer (paths:computer folder)])
    (unless (member computer %asked-about-logout)
      (set! %asked-about-logout (cons computer %asked-about-logout))
      (call-as-owner %self
        (lambda ()
          (jobs:start %logout-asker computer #f
            (lambda (ends?) (when (eq? ends? #t) (report-warning 'processes "~a ends your programs when you log out, and each time the connection to it is lost" (paths:computer-name computer))))
            (lambda (ended) (void))))))))

(define (%start-elsewhere program arguments options call-back on-output on-exit on-errors)
  (define who 'processes:start)
  (let* ([folder (running:options-directory options)] [computer (paths:computer folder)])
    (define (name s) (%name-for who computer s))
    (unless (running:options-held options) (%refuse-elsewhere who "A program that is not held" folder))
    (let* ([key (running:new-id)] [id (string-append computer key)] [owner (current-owner)]
           [input (vector key (name program) (map name arguments) (%environment-for who computer (running:options-environment options))
                    (running:options-separate-stderr options) owner (plugins:module-source owner) (host-name)
                    (running:options-held options) (running:options-terminal options) (log-size) (call-with-input-file running:holder-script get-string-all))]
           [a (%follow! id #f #f 0)])
      (guard (c [#t (set! %aways (remq a %aways)) (raise c)])
        (%start-job! a %holder folder input))
      (%away-unsettled?-set! a #t)
      (%away-process-set! a
        (running:start-there! id (cons program arguments) options call-back owner on-output (%noting-end a on-exit) on-errors 0 0 (%tell a)))
      (%warn-of-logout! folder)
      (%away-process a))))

(define (%run-elsewhere program arguments bytes options)
  (define who 'processes:run)
  (let* ([folder (running:options-directory options)] [computer (paths:computer folder)])
    (define (name s) (%name-for who computer s))
    (let ([job #f] [result #f]
          [input (vector (name program) (map name arguments) (%environment-for who computer (running:options-environment options))
                   bytes (running:options-separate-stderr options))])
      (with-exception-handler
        (lambda (c)
          (when job (jobs:stop! job))
          (raise-continuable c))
        (lambda ()
          (suspend
            (lambda (resume)
              (define (told v)
                (unless result
                  (set! result #t)
                  (jobs:stop! job)
                  (resume
                    (lambda ()
                      (if (and (vector? v) (fx> (vector-length v) 0) (%fields? v 'result fixnum? bytevector? bytevector?) (%exit? (vector-ref v 1)))
                          (values (vector-ref v 1) (vector-ref v 2) (vector-ref v 3))
                          (error who (format "on ~a: what it says of the program makes no sense" (%computer-label folder))))))))
              (set! job
                (call-as-owner %self
                  (lambda ()
                    (jobs:start %runner folder input told
                      (lambda (ended)
                        (unless result
                          (set! result #t)
                          (resume (lambda () (raise (if (condition? ended) ended (make-cancelled 'stopped))))))))))))))))))

;; As running:connect-started, for a stop: whatever becomes of the
;; connection, the computer is asked again until it has answered.
(define (%stop-elsewhere! id)
  (let again ()
    (call-as-owner %self
      (lambda ()
        (jobs:start %stopper (paths:computer id) (cons (path-last id) #f)
          (lambda (ended?) (when (eq? ended? #t) (%forget-known! id)))
          (lambda (ended)
            (when (jobs:unanswered? ended)
              (let wait ()
                (timers:run-after 5
                  (lambda ()
                    (if (or (jobs:computer-state id) (jobs:needed-consent id)) (wait) (again))))))))))))

(define (%reattach-elsewhere id call-back on-output on-exit from on-errors)
  (let* ([owner (current-owner)] [a #f]
         [answer (guard (c [#t (when a (%over! a)) (raise c)])
                   (suspend
                     (lambda (resume)
                       (set! a
                         (%follow! id
                           (lambda (command separate-stderr? size tell)
                             (running:start-there! id command (running:make-options #f #f size separate-stderr? #t 'drop) call-back owner
                               on-output (%noting-end a on-exit) (and separate-stderr? (or on-errors void)) from 0 tell))
                           (lambda (v) (resume (lambda () v))) from))
                       (%join! a))))])
    (if (condition? answer) (raise answer) answer)))

(define (computer process)
  (check-process 'processes:computer process)
  (let ([id (running:process-id process)])
    (if (text:path? id) (paths:computer id) "/")))

(define (command-shell folder)
  (unless (text:path? folder)
    (assertion-violation 'processes:command-shell "not a path" folder))
  (if (string=? (paths:computer folder) "/")
      (list (let ([s (getenv "SHELL")]) (if (and s (fx> (string-length s) 0)) s "/bin/sh")) "-c")
      ;; This computer's shell need not be there, nor the account's take a
      ;; line of sh, as Emacs has it for a shell command there.
      (list "/bin/sh" "-c")))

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
        (let* ([options (if on-error-output (running:options-with-separate-stderr options) options)]
               [away? (%elsewhere? (running:options-directory options))]
               [place (and (not away?) (running:options-held options) (hold?) (%place))]
               [on-output (reporting on-output)] [on-exit (reporting on-exit)] [on-errors (and on-error-output (reporting on-error-output))])
          (cond
            [away? (%start-elsewhere program arguments options (call-back) on-output on-exit on-errors)]
            [place
             (running:start-held! program arguments options (call-back) (current-owner)
               (plugins:module-source (current-owner)) (running:options-held options) place on-output on-exit on-errors)]
            [else (running:start! program arguments options (call-back) on-output on-exit on-errors)])))))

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
    (let ([bytes (and input (input-bytes 'processes:run input))])
      (if (%elsewhere? (running:options-directory options))
          (%run-elsewhere program arguments bytes options)
          (run-here program arguments bytes options))))

  (define (run-here program arguments bytes options)
    (let ([process #f])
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
     (let ([kept '()] [skipping? #f] [last-end 0] [trim? (fx= separator 10)])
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
            (unless (or skipping? (null? kept))
              (on-line (line-text (reverse kept)) end))
            (set! kept '())
            (on-line bytes end)]
           [else
            (let ([start (- end (bytevector-length bytes))] [n (bytevector-length bytes)])
              (when (> start last-end)
                (set! kept '())
                (set! skipping? #t))
              (set! last-end end)
              (let loop ([i 0])
                (let scan ([j i])
                  (cond
                    [(fx= j n)
                     (unless (or skipping? (fx= i n))
                       (set! kept (cons (part bytes i n) kept)))]
                    [(fx= (bytevector-u8-ref bytes j) separator)
                     (cond
                       [skipping? (set! skipping? #f)]
                       [else
                        (let ([line (line-text (reverse (cons (part bytes i j) kept)))])
                          (set! kept '())
                          (on-line line (+ start j 1)))])
                     (loop (fx+ j 1))]
                    [else (scan (fx+ j 1))]))))])))]))

(define (text-receiver on-text)
  (check-procedure 'processes:text-receiver on-text)
  (let ([kept #vu8()] [last-end 0])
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
         (when (fx> (bytevector-length kept) 0)
           (let ([rest kept])
             (set! kept #vu8())
             (on-text (utf8->string rest) end)))
         (on-text bytes end)]
        [else
         (let* ([gap? (> (- end (bytevector-length bytes)) last-end)]
                [skip (cond [gap? (set! kept #vu8()) (skip-cut-start bytes)] [else 0])]
                [joined (if (and (fx= skip 0) (fx= (bytevector-length kept) 0))
                            bytes
                            (let* ([n (fx- (bytevector-length bytes) skip)]
                                   [h (bytevector-length kept)]
                                   [all (make-bytevector (fx+ h n))])
                              (bytevector-copy! kept 0 all 0 h)
                              (bytevector-copy! bytes skip all h n)
                              all))]
                [cut (cut-at joined)])
           (set! last-end end)
           (set! kept (slice joined cut (bytevector-length joined)))
           (when (fx> cut 0)
             (on-text (utf8->string (if (fx= cut (bytevector-length joined)) joined (slice joined 0 cut)))
                      (- end (bytevector-length kept)))))]))))

(define (%check-terminal-or-here who process)
  (when (and (%away-of process) (not (running:process-terminal process)))
    (%refuse-elsewhere who "Input or a signal to a program without a terminal" (running:process-id process))))

(define (%warn-lost process)
  (lambda (how)
    (report-warning 'processes "on ~a: what was sent to ~a ~a" (%computer-label (running:process-id process)) (car (running:process-command-line process))
      (if (eq? how (jobs:loss not-done)) "did not reach it" "may not have reached it"))))

;; INPUT to a terminal on another computer is taken there within ten
;; seconds of the user's typing it, which was AGE seconds ago, or never.
;; Then ON-LOST is called with a jobs:loss, and none is sent after it, since
;; the half of a command could run, until processes:take-input-again!. A
;; program here takes its input at any time.
(define send!
  (case-lambda
    [(process input) (send! process input 0 (%warn-lost process))]
    [(process input age on-lost)
     (let ([bytes (%checked-input 'processes:send! process input)])
       (unless (and (real? age) (>= age 0))
         (assertion-violation 'processes:send! "not a number of seconds" age))
       (check-procedure 'processes:send! on-lost)
       (%send! process bytes age (let ([owner (current-owner)]) (lambda (how) (call-as-owner owner (lambda () (on-lost how)))))))]))

;; For what the user did not type, such as an answer to a program's
;; question, which would be typed at the next prompt if it came late.
(define (send-or-drop! process input)
  (%send! process (%checked-input 'processes:send-or-drop! process input) 0 #f))

(define (%checked-input who process input)
  (check-main-thread who)
  (check-process who process)
  (%check-terminal-or-here who process)
  (let ([bytes (input-bytes who input)])
    (when (running:process-input-ended? process)
      (assertion-violation who "the input was closed" process))
    bytes))

(define (%send! process bytes age on-lost)
  (let ([a (%away-of process)])
    (without-cancels
      (lambda ()
        (if a
            (unless (running:process-status process) (%type! a bytes age on-lost))
            (running:send! process bytes))))
    (void)))

(define (refuses-input? process)
  (check-process 'processes:refuses-input? process)
  (let ([a (%away-of process)]) (and a (%away-refuses? a))))

(define (take-input-again! process)
  (check-main-thread 'processes:take-input-again!)
  (check-process 'processes:take-input-again! process)
  (let ([a (%away-of process)])
    (when a
      (%away-refuses?-set! a #f)
      (jobs:go-on! (%away-job a)))))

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
  (let ([a (%away-of process)]) (when (and a (not (running:process-status process))) (%note-stopped! (%away-id a))))
  (without-cancels (lambda () (running:stop! process)))
  (void))

(define (signal! process name)
  (check-main-thread 'processes:signal!)
  (check-process 'processes:signal! process)
  (%check-terminal-or-here 'processes:signal! process)
  (check-signal 'processes:signal! name)
  (let ([a (%away-of process)])
    (if a
        (call-as-owner %self (lambda () (jobs:start %signaller (paths:computer (%away-id a)) (vector (path-last (%away-id a)) name #f)
                                       (lambda (done?) (unless (eq? done? #t) (report-warning 'processes "on ~a: not done: ~a could not be reached" (%computer-label (%away-id a)) (car (command-line process))))))))
        (running:signal! process name)))
  (void))

;; (process) signals a group only through the process that leads it, which
;; a shell's job is not; sh knows the signals' numbers on each system.
(define (signal-foreground! process name)
  (check-main-thread 'processes:signal-foreground!)
  (check-process 'processes:signal-foreground! process)
  (check-signal 'processes:signal-foreground! name)
  (unless (running:process-terminal process)
    (assertion-violation 'processes:signal-foreground! "not a process with a terminal" process))
  (let ([a (%away-of process)])
    (if a
        (eq? #t (jobs:call %signaller (paths:computer (%away-id a)) (vector (path-last (%away-id a)) name #t)))
        (let ([group (foreground-group process)])
          ;; kill takes -1 for every process of the user's.
          (and group
               (> group 1)
               (let-values ([(status output errors)
                             (run "/bin/sh"
                               (list "-c" "kill -s \"$1\" -- \"-$2\"" "sh" (string-upcase (symbol->string name)) (number->string group)))])
                 (eqv? status 0)))))))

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
    [(jobs:unanswered? status) "was lost from sight"]
    [(condition? status) "could not start"]
    [else (assertion-violation 'processes:status-text "not an exit status" status)]))

(define (foreground-group process)
  (check-process 'processes:foreground-group process)
  (cond
    [(%away-of process)
     => (lambda (a)
          (let ([group (jobs:call %foreground-finder (paths:computer (%away-id a)) (path-last (%away-id a)))])
            (and (%group? group) group)))]
    [(running:process-held? process)
     (suspend
       (lambda (resume)
         (running:foreground-group process (lambda (group) (resume (lambda () group))))))]
    [else (running:foreground-group process values)]))

(define (output-end process)
  (check-process 'processes:output-end process)
  (running:output-end process))

(define (unread-size process)
  (check-process 'processes:unread-size process)
  (running:unread-size process))

;; The name that PROCESS's computer gives itself, as a program there tells
;; it, or #f while that is not known.
(define (own-host-name process)
  (check-process 'processes:own-host-name process)
  (cond
    [(%away-of process) => %away-host]
    [(text:path? (running:process-id process)) #f]
    [else (host-name)]))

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

;; An older Tuna's program cannot be taken back, though it goes on.
(define (held-by-older? held)
  (%check-held 'processes:held-by-older? held)
  (and (running:holder-info-version held) (not (%current? held))))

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
     (unless (or (%id? id) (%id-elsewhere? id)) (assertion-violation 'processes:reattach "not a held program's id" id))
     (check-procedure 'processes:reattach on-output)
     (check-procedure 'processes:reattach on-exit)
     (unless (or (not on-error-output) (procedure? on-error-output))
       (assertion-violation 'processes:reattach "not a procedure or #f" on-error-output))
     (unless (and (integer? from) (exact? from) (>= from 0))
       (assertion-violation 'processes:reattach "not an offset" from))
     (cond
       [(exists (lambda (p) (string=? (running:process-id p) id)) (running:all-processes)) #f]
       [(%id? id) (%reattach-here id on-output on-exit from on-error-output)]
       [else
        (%reattach-elsewhere id (call-back) (reporting on-output) (reporting on-exit) from (and on-error-output (reporting on-error-output)))])]))

(define (%id-elsewhere? id) (and (text:path? id) (%elsewhere? id) (%id? (path-last id)) (string=? id (string-append (paths:computer id) (path-last id)))))

(define (%reattach-here id on-output on-exit from on-error-output)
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
                    (and on-error-output (reporting on-error-output)))))])))))

;; For one no reattach has taken back, wherever its computer is now.
(define (stop-by-id! id)
  (check-main-thread 'processes:stop-by-id!)
  (unless (%id-elsewhere? id) (assertion-violation 'processes:stop-by-id! "not the id of a program on another computer" id))
  (%note-stopped! id)
  (%stop-elsewhere! id))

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
  (string-append (%command-text (running:holder-info-command-line info))
    (cond
      [(not (%current? info)) " (of another Tuna version)"]
      [(running:holder-info-status info) => (lambda (status) (string-append " (" (status-text status) ")"))]
      [else ""])))

(define (%stop-unattached! ids)
  (%on-thread
    (lambda ()
      (for-each
        (lambda (id)
          (let ([c (running:connect-held (string-append %held-folder "/" id))])
            (when (pair? c) (running:stop-connection! c))))
        ids))))

(define (%command-text command)
  (if (command-line-strings? command)
      (apply string-append (car command) (map (lambda (a) (string-append " " a)) (cdr command)))
      "an unknown program"))

(define (%date-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))
    (format "~a-~a-~a ~a:~a" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)))))

;; What was told of a holder may be another computer's word.
(define (%held-label command directory started status computer)
  (string-append (%command-text command)
    (if (string? directory) (string-append ", in " directory) "")
    (if (and (fixnum? started) (fx<= 0 started #xFFFFFFFFFF)) (string-append ", started " (%date-text started)) "")
    (if (string? computer) (string-append " from " computer) "")
    (if (and status (%exit? status)) (string-append ", " (status-text (running:decode-status status))) "")))

(define (%held-on computer)
  (cond
    [(string=? computer "/")
     (append
       (map (lambda (p) (cons (string-append (%command-text (command-line p)) ", of this Tuna") (id p)))
            (filter (lambda (p) (and (running:process-held? p) (not (%away-of p)) (not (running:process-status p)))) (all)))
       (map (lambda (info)
              (cons (%held-label (running:holder-info-command-line info) (running:holder-info-directory info) (running:holder-info-started info)
                      (running:encode-status (running:holder-info-status info)) (running:holder-info-computer info))
                    (running:holder-info-id info)))
            (filter (lambda (info) (not (or (%attached? info) (running:holder-info-refused? info)))) (%holders))))]
    [else
     (let ([told (jobs:call %lister computer #f)])
       (if (list? told)
           (filter values
             (map (lambda (v)
                    (and (vector? v) (fx= (vector-length v) 6) (%id? (vector-ref v 0))
                         (cons (apply %held-label (cdr (vector->list v))) (string-append computer (vector-ref v 0)))))
                  told))
           '()))]))

(define (%allowed-computers)
  (filter (lambda (computer) (not (jobs:needed-consent computer)))
    (apply append
      (map (lambda (entry) (map (lambda (name) (string-append "/" (car entry) ":" name ":/")) ((cdr entry))))
           (tables:entries jobs:computer-names)))))

(define (%read-held)
  (let* ([others (%allowed-computers)]
         [computer (if (null? others)
                       "/"
                       (ask:choice "Held programs on: "
                         (cons (cons "this computer" "/") (map (lambda (computer) (cons (paths:computer-name computer) computer)) others))))]
         [held (%held-on computer)])
    (values computer
      (cond
        [(null? held) '()]
        [else
         (ask:choice "End: "
           (append
             (map (lambda (h) (cons (car h) (list (cdr h)))) held)
             (if (null? (cdr held)) '() (list (cons (format "all ~a" (length held)) (map cdr held))))))]))))

(commands:define-command (stop-held [(computer ids) (%read-held)])
  "Ends the held programs that IDS name on COMPUTER, a top folder such as / or /ssh:box:/, whichever Tuna started them; asks which, one or all, as tmux's choose-tree does."
  (let-values ([(attached others) (partition (lambda (id) (find (lambda (p) (string=? id (running:process-id p))) (all))) ids)])
    (for-each (lambda (id) (stop! (find (lambda (p) (string=? id (running:process-id p))) (all)))) attached)
    (if (string=? computer "/")
        (%stop-unattached! others)
        (for-each
          (lambda (id)
            (if (eq? #t (jobs:call %stopper computer (cons (path-last id) #t)))
                (%forget-known! id)
                (report-warning 'processes "on ~a, ~a does not end" (paths:computer-name computer) id)))
          others))
    (ask:message (if (null? ids) "No held programs" (format "Ended ~a held program~a" (length ids) (if (null? (cdr ids)) "" "s"))))))

(commands:define-command (stop-unclaimed)
  "Ends the held programs that no plugin took back, which Tuna reports at its start."
  (let ([unclaimed (%unclaimed)])
    (if (null? unclaimed)
        (ask:message "No unclaimed held programs")
        (%stop-unattached! (map running:holder-info-id unclaimed)))))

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
  ;; Asked for before Tuna last ended.
  (for-each (lambda (e) (when (vector-ref e 2) (guard (c [#t (report c)]) (%stop-elsewhere! (vector-ref e 0))))) (%known))
  (when (file-directory? %held-folder)
    (spawn-task
      (lambda (restore)
        (let-values ([(forgotten kept) (partition %forgotten? (%unclaimed))])
          (unless (null? forgotten)
            (report-warning 'processes "held programs that no plugin took back had ended: ~{~a~^, ~}" (map %described forgotten))
            (%stop-unattached! (map running:holder-info-id forgotten)))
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

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list stop-held stop-unclaimed))
