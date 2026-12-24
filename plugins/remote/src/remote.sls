#!tuna
(import (paths) (jobs) (tables) (processes) (program-requests) (askpass) (ask) (commands) (options) (saved) (files) (views) (ui) (status-line) (downloads) (echo-area)
        (only (remote-server link) frame))

(define %self (current-owner))

(options:define-option server-program #f
  (lambda (v) (or (not v) (and (pair? v) (string? (car v)) (string? (cdr v)) (fx= (string-length (cdr v)) 64)
                               (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) (string->list (cdr v))))))
  "The program that is put on another computer in place of the released one, which is downloaded: a pair of its file here and its SHA-256, in lower case.")

(downloads:define-artifact server "Tuna's remote server" "0.1.0"
  [any (downloads:file "https://github.com/tunaverse/remote-server/releases/download/v0.1.0/tuna-remote-server-linux-x86_64"
         "0ee23c4c291a62269d4149e227ccf9eed02000ec74de34cd3b8a24455984f775" 4892456 "tuna-remote-server")])

(saved:define-saved %answers '()
  (lambda (v) (and (list? v) (for-all (lambda (a) (and (pair? a) (string? (car a)) (boolean? (cdr a)))) v))))

(saved:define-saved %logged-in '() (lambda (v) (and (list? v) (for-all string? v))))

;; Another Tuna of the user's on this or any computer has a server of its
;; own there, so that one's libraries never meet the other's. So has a
;; %computer made after one whose line failed, since the server of that
;; one has counted greetings that this one does not know of.
(define (%new-id)
  (format "~(~x~)" (bytevector-uint-ref (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 16)))
                     0 (endianness big) 16)))

(define-record-type %computer
  (sealed #t)
  (fields name id jobs (mutable line) (mutable process) (mutable last-job) (mutable state) (mutable asking?)
          (mutable held) (mutable reason)))

(define-record-type %job
  (sealed #t)
  (fields number on-message on-end))

(define %computers (make-hashtable string-hash string=?))

;; One thread for each computer numbers, keeps and cuts up what is sent
;; and puts together what comes, so a large file holds up no key. Events
;; name the login they are of, since one that was closed may yet speak.
(jobs:define-worker (%line input emit receive)
  (import (remote-server calling) (remote sources))
  (let ([caller (make-caller)] [sent '()] [login 0] [last-job 0])
    (define (now) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))
    ;; Each value a job gives costs the main thread a turn of its loop.
    (define (with-writes-joined actions)
      (let-values ([(writes rest) (partition (lambda (action) (eq? (car action) 'write)) actions)])
        (if (or (null? writes) (null? (cdr writes)))
            actions
            (let-values ([(out extract) (open-bytevector-output-port)])
              (for-each (lambda (write) (put-bytevector out (cdr write))) writes)
              (append rest (list (cons 'write (extract))))))))
    (define (do! actions)
      (for-each
        (lambda (action)
          (case (car action)
            [(dial) (set! login (+ login 1)) (emit (cons 'dial login))]
            ;; The main thread may have started others since.
            [(new-server failed) (set! sent '()) (emit (cons (car action) last-job))]
            [else (emit action)]))
        (with-writes-joined actions)))
    (define (say! message folders)
      (guard (c [#t (emit (vector 'unsent (vector-ref message 1)
                            (call-with-string-output-port (lambda (p) (display-condition c p)))))])
        (cond
          [(eq? (vector-ref message 0) 'start)
           (let* ([sources (library-sources (vector-ref message 3) sent folders)] [message (vector-copy message)])
             (vector-set! message 2 (map cdr sources))
             (let ([actions (caller-say! caller (now) message)])
               (set! sent (append (map car sources) sent))
               (set! last-job (vector-ref message 1))
               (do! actions)))]
          [else (do! (caller-say! caller (now) message))])))
    (let loop ()
      (let* ([wait (caller-wait caller (now))] [event (if wait (receive wait) (receive))])
        (cond
          [(eof-object? event) (void)]
          [(eq? (vector-ref event 0) 'say) (say! (vector-ref event 1) (vector-ref event 2))]
          [(not (eqv? login (vector-ref event 1))) (void)]
          [else
           (do! (case (vector-ref event 0)
                  [(connected) (caller-connected! caller (now))]
                  [(asked) (caller-asked! caller (now))]
                  [(heard) (caller-heard! caller (now) (vector-ref event 2))]
                  [else (caller-lost! caller (now) (vector-ref event 2))]))])
        (do! (caller-tick! caller (now)))
        (loop)))))

(define (%failure message) (condition (make-error) (make-who-condition 'remote) (make-message-condition message)))

(define (%text-of c)
  (cond
    [(not (message-condition? c)) (format "~s" c)]
    [(format-condition? c) (apply format (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

(define (%computer-of name)
  (or (hashtable-ref %computers name #f)
      (let ([c (make-%computer name (%new-id) (make-eqv-hashtable) #f #f 0 'idle #f '() "")])
        (hashtable-set! %computers name c)
        (%computer-line-set! c
          (call-as-owner %self
            (lambda ()
              (jobs:start %line #f (lambda (action) (%act! c action))
                ;; As when what came from there made no sense.
                (lambda (ended)
                  (hashtable-delete! %computers name)
                  (%end-all! c "the connection to it failed")
                  (%end-login! c))))))
        c)))

(define (%end! c j ended)
  (hashtable-delete! (%computer-jobs c) (%job-number j))
  ((%job-on-end j) ended))

(define %end-all!
  (case-lambda
    [(c message) (%end-all! c message (%computer-last-job c))]
    [(c message last)
     (vector-for-each (lambda (j) (when (<= (%job-number j) last) (%end! c j (%failure message))))
       (hashtable-values (%computer-jobs c)))]))

(define (%refused-text c)
  (string-append "not connected: " (cdr (%computer-state c)) " (M-x remote:connect tries again)"))

(define (%end-login! c)
  (let ([process (%computer-process c)])
    (when process
      (%computer-process-set! c #f)
      (processes:signal! process 'kill))))

(define (%act! c action)
  (case (if (pair? action) (car action) (vector-ref action 0))
    [(dial) (%log-in! c (cdr action))]
    [(write) (when (%computer-process c) (processes:send! (%computer-process c) (cdr action)))]
    [(close) (%end-login! c)]
    [(waiting) (%computer-state-set! c 'waiting)]
    [(up)
     (%computer-state-set! c 'up)
     (unless (member (%computer-name c) (%logged-in))
       (saved:set! %logged-in (cons (%computer-name c) (%logged-in))))]
    [(message) (%hear! c (cdr action))]
    [(new-server) (%end-all! c "Tuna's remote server there ended while this ran" (cdr action))]
    [(failed)
     (%end-login! c)
     (%computer-state-set! c (cons 'refused (%computer-reason c)))
     (%end-all! c (%refused-text c) (cdr action))]
    [(unsent)
     (let ([j (hashtable-ref (%computer-jobs c) (vector-ref action 1) #f)])
       (when j (%end! c j (%failure (vector-ref action 2)))))]))

(define (%hear! c message)
  (let ([j (hashtable-ref (%computer-jobs c) (vector-ref message 1) #f)])
    (when j
      (case (vector-ref message 0)
        [(result) ((%job-on-message j) (vector-ref message 2))]
        [(end)
         (let ([ended (vector-ref message 2)])
           (%end! c j (if (vector? ended) (%failure (vector-ref ended 1)) ended)))]))))

;;; Logging in

;; One login finds the program or takes it, and becomes the line to it.
;; The user's shell there reads this, so it is one line with no quote of
;; its kind inside; a shell's own files may print before it.
(define (%script id hash)
  (string-append
    "exec sh -c 'echo; p=\"$HOME/.cache/tuna-remote-server/" hash "\"; "
    "[ -x \"$p\" ] || (echo \"need $(uname -s) $(uname -m)\"; read -r n || exit 1; umask 077; "
    "mkdir -p \"${p%/*}\" && head -c \"$n\" > \"$p.$$\" && [ \"$(sha256sum < \"$p.$$\" | cut -c1-64)\" = " hash " ] "
    "&& chmod 700 \"$p.$$\" && mv \"$p.$$\" \"$p\" || { rm -f \"$p.$$\"; echo \"failed copying to $p\"; exit 1; }) || exit 1; "
    "exec \"$p\" connect " id "'"))

;; A shared login would go down the connection that is dead, and the
;; user's forwarded ports would be asked for at each login.
(define (%ssh-arguments name id hash)
  (list "-T" "-S" "none" "-o" "ClearAllForwardings=yes" "-o" "RemoteCommand=none"
        ;; For the time in which the program is copied, when nothing comes back.
        "-o" "ServerAliveInterval=5" "-o" "ServerAliveCountMax=2"
        "--" name (%script id hash)))

(define (%starts-with? text start)
  (and (fx>= (string-length text) (string-length start)) (string=? start (substring text 0 (string-length start)))))

(define (%holds? text part)
  (let loop ([i 0])
    (and (fx<= (fx+ i (string-length part)) (string-length text))
         (or (%starts-with? (substring text i (string-length text)) part) (loop (fx+ i 1))))))

;; ssh ends with 255 whatever went wrong, and its words are never
;; translated. Trying again would only be refused again, and a server may
;; shut out whoever is refused too often. A mistyped password, and a shell
;; file there that may not read something, print Permission denied with no
;; list of the ways to log in after it.
(define (%refusal? text)
  (exists (lambda (part) (%holds? text part))
    '("Permission denied (" "Host key verification failed" "Too many authentication failures")))

(define (%last-line text)
  (fold-left (lambda (last line) (if (string=? line "") last line)) "" (%lines text)))

(define (%lines text)
  (let loop ([i 0] [from 0] [lines '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text from i) lines))]
      [(memv (string-ref text i) '(#\newline #\return)) (loop (fx+ i 1) (fx+ i 1) (cons (substring text from i) lines))]
      [else (loop (fx+ i 1) from lines)])))

(define (%log-in! c login)
  (let ([program (server-program)])
    (%computer-reason-set! c "it did not answer")
    (call-as-owner %self
      (lambda ()
        (if program
            (%start-ssh! c login (lambda () (car program)) (cdr program))
            (%start-ssh! c login %fetch-server! (downloads:artifact-sha256 server)))))))

;; The question about logging in has said what is put there, so nothing
;; more is asked.
(define (%fetch-server!)
  (options:with ([downloads:when-missing (if (eq? (downloads:when-missing) (downloads:missing never)) (downloads:missing never) (downloads:missing always))])
    (downloads:fetch! server)))

(define (%tell! c event login . rest) (jobs:send! (%computer-line c) (apply vector event login rest)))

;; The line is told first, since the kill can be refused, as macOS refuses
;; one while ssh is ending, and only what the line is told ends the jobs.
(define (%give-up! c login reason)
  (%computer-reason-set! c reason)
  (%tell! c 'lost login #t)
  (%end-login! c))

(define (%start-ssh! c login find-file hash)
  (define process #f)
  (define ready? #f)
  (define errors "")
  (define requests (program-requests:output-wrapper))
  (define (heed-line line end)
    (when (string? line)
      (cond
        [(%starts-with? line "need ")
         (%tell! c 'asked login)
         (%copy-program! c login process find-file hash (substring line 5 (string-length line)))]
        [(%starts-with? line "failed ") (%give-up! c login line)]
        [(string=? line "ready") (set! ready? #t) (%end-copying! c) (%tell! c 'connected login)])))
  (define heed (processes:line-receiver heed-line))
  (define (current?) (eq? process (%computer-process c)))
  (set! process
    (processes:start "ssh" (%ssh-arguments (%computer-name c) (%computer-id c) hash)
      (lambda (bytes end)
        (when (current?)
          (if ready? (when (bytevector? bytes) (%tell! c 'heard login bytes)) (heed bytes end))))
      (lambda (status)
        (program-requests:program-ended! requests)
        (%end-copying! c)
        (when (current?)
          (%computer-process-set! c #f)
          (%computer-reason-set! c (string-append "ssh says: " (%last-line errors)))
          (%tell! c 'lost login (and (not ready?) (%refusal? errors)))))
      (processes:options [environment (append (program-requests:environment) (askpass:environment))]
                         [separate-stderr #t] [query-on-exit #f])
      (requests
        (processes:text-receiver
          (lambda (text end)
            (when (string? text)
              (set! errors (string-append errors text))
              (when (program-requests:open? requests) (%tell! c 'asked login))))))))
  (%computer-process-set! c process))

(define %systems '("Linux x86_64"))

(jobs:define-worker (%file-reader path emit)
  (emit (call-with-port (open-file-input-port path) get-bytevector-all)))

(define (%copying-text c) (format "Putting Tuna's remote server on ~a" (%computer-name c)))

(define (%end-copying! c)
  (when (equal? (echo-area:current-message) (%copying-text c)) (echo-area:message! "")))

(define (%copy-program! c login process find-file hash system)
  (define (give-up! reason) (when (eq? process (%computer-process c)) (%give-up! c login reason)))
  (spawn-task
    (lambda (restore)
      (guard (c [#t (give-up! (%text-of c))])
        (unless (member system %systems)
          (error 'remote (string-append "Tuna's remote server does not run on " system)))
        (let* ([file (find-file)] [bytes (jobs:call %file-reader file)])
          ;; Hashed as it is sent, so no other program can change it between.
          (let-values ([(status output errors) (processes:run "sha256sum" '() bytes)])
            (unless (and (eqv? status 0) (%starts-with? (utf8->string output) hash))
              (error 'remote (string-append file " does not have the SHA-256 " hash))))
          (ask:message (%copying-text c))
          (when (eq? process (%computer-process c))
            (processes:send! process (format "~a\n" (bytevector-length bytes)))
            (processes:send! process bytes)))))))

;;; Jobs

(define (%say! c message) (jobs:send! (%computer-line c) (vector 'say message (map car (library-directories)))))

(define (%send! c message)
  (if (%computer-asking? c)
      (%computer-held-set! c (cons message (%computer-held c)))
      (%say! c message)))

;; The user may be typing, so the answer is a word and no single key.
(define (%ask-to-log-in name)
  (let ([answer (ask:yes-or-no? (format "Log in to ~a, and put Tuna's remote server there? " name))])
    (%save-answer! name answer)
    answer))

(define (%ask! c)
  (%computer-asking?-set! c #t)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (let ([answer (guard (c [(cancelled? c) 'canceled])
                          (%ask-to-log-in (%computer-name c)))]
                [held (reverse (%computer-held c))])
            (%computer-asking?-set! c #f)
            (%computer-held-set! c '())
            (case answer
              [(#t) (for-each (lambda (message) (%say! c message)) held)]
              [(#f) (%end-all! c %not-allowed)]
              [else (%end-all! c "canceled")])))))))

(define %not-allowed "not connected: you chose not to log in there (M-x remote:connect asks again)")

(define (%save-answer! name answer)
  (saved:set! %answers (cons (cons name answer) (remp (lambda (a) (string=? (car a) name)) (%answers)))))

(define (%start-job name job on-message on-end)
  (let*-values ([(imports source names input may-run-late?) (apply values (vector->list job))]
                [(c) (%computer-of name)] [(n) (+ 1 (%computer-last-job c))] [(j) (make-%job n on-message on-end)])
    (define (running?) (eq? j (hashtable-ref (%computer-jobs c) n #f)))
    (define (end-soon! ended) (spawn-task (lambda (restore) (when (running?) (%end! c j ended)))))
    (%computer-last-job-set! c n)
    (hashtable-set! (%computer-jobs c) n j)
    (cond
      [(not may-run-late?)
       (end-soon! (%failure "Tuna can open and save files on another computer, and does nothing yet there that must not run late"))]
      [(pair? (%computer-state c)) (end-soon! (%failure (%refused-text c)))]
      [else
       (let ([answer (assoc name (%answers))])
         (cond
           [(and answer (not (cdr answer))) (end-soon! (%failure %not-allowed))]
           [else
            (unless (or answer (%computer-asking? c)) (%ask! c))
            (%send! c (vector 'start n '() imports source names input))]))])
    (values
      (lambda (v) (%send! c (vector 'send n v)))
      (lambda ()
        (%send! c (vector 'stop n))
        (end-soon! 'stopped)))))

(jobs:define-disk-worker (%greeter name input emit)
  (may-run-late)
  (emit #t))

(define (%read-computer)
  (let ([names (vector->list (hashtable-keys %computers))])
    (when (null? names)
      (error 'remote:connect "No other computer has been asked for since Tuna started"))
    (if (null? (cdr names)) (car names) (ask:choice "Connect to: " names))))

(commands:define-command (connect [name (%read-computer)])
  "Logs in to the computer that ssh knows as NAME again, after a login failed or was answered with no."
  (unless (string? name)
    (assertion-violation 'remote:connect "not a string" name))
  (let ([c (%computer-of name)])
    (when (pair? (%computer-state c)) (%computer-state-set! c 'idle))
    (saved:set! %answers (remp (lambda (a) (and (string=? (car a) name) (not (cdr a)))) (%answers)))
    (jobs:call %greeter (string-append "/ssh:" name ":/") #f)
    (ask:message (format "Connected to ~a" name))))

(define (%shown-name name)
  (let* ([c (hashtable-ref %computers name #f)] [state (and c (%computer-state c))])
    (cond
      [(eq? state 'waiting) (string-append name " waiting")]
      [(pair? state) (string-append name " refused")]
      [else name])))

(define (show-computer view)
  (unless (views:view? view)
    (assertion-violation 'remote:show-computer "not a view" view))
  (let* ([b (views:buffer view)] [computer (if b (paths:computer (files:directory b)) "/")])
    (and (%starts-with? computer "/ssh:")
         (%shown-name (substring computer 5 (- (string-length computer) 2))))))

(ui:define-segment computer (show show-computer))

(define (%say-goodbye!)
  (vector-for-each
    (lambda (c)
      (when (and (%computer-process c) (eq? (%computer-state c) 'up))
        (processes:send! (%computer-process c) (frame (vector 'goodbye)))))
    (hashtable-values %computers)))

(jobs:define-worker (%configured-reader file emit)
  (import (remote configuration))
  (emit (configured-names file)))

(define (%known-names)
  (let* ([configured (jobs:call %configured-reader (string-append (or (getenv "HOME") "") "/.ssh/config"))] [logged-in (%logged-in)])
    (append logged-in (remp (lambda (name) (member name logged-in)) configured))))

(define (%silence-of name)
  (let ([shown (%shown-name name)]) (and (not (string=? shown name)) shown)))

(define (%consent-to name)
  (let ([answer (assoc name (%answers))])
    (and (not (and answer (cdr answer)))
         (cons (string-append "logs in to " name) (lambda () (%ask-to-log-in name))))))

(tables:set! jobs:computers "ssh" %start-job)
(tables:set! jobs:computer-consents "ssh" %consent-to)
(tables:set! jobs:computer-names "ssh" %known-names)
(tables:set! jobs:computer-states "ssh" %silence-of)
(tables:set! status-line:segments computer (status-line:right 20))
(on-exit %say-goodbye!)
