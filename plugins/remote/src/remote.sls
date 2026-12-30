#!tuna
(plugin remote)
(import (paths) (jobs) (tables) (processes) (program-requests) (askpass) (ask) (commands) (options) (saved) (files) (views) (ui) (status-line) (downloads) (echo-area) (plugins)
        (only (plugins files) make-folders!) (only (plugins locks) try-lock-file! unlock-file!) (only (host) host-name)
        (only (remote-server link) frame) (only (remote-server job) clock-with-sleep))

(define %self (current-owner))

(options:define-option server-program #f
  (lambda (v) (or (not v) (and (pair? v) (string? (car v)) (string? (cdr v)) (fx= (string-length (cdr v)) 64)
                               (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) (string->list (cdr v))))))
  "The program that is put on another computer in place of the released one, which is downloaded: a pair of its file here and its SHA-256, in lower case.")

(downloads:define-artifact server "Tuna's remote server" "0.3.0"
  [any (downloads:file "https://github.com/tunaverse/remote-server/releases/download/v0.3.0/tuna-remote-server-linux-x86_64"
         "b13301ec46f43793bb8ee940f43a79ad59161d06b4296106d048717d068e43fd" 5081128 "tuna-remote-server")])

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

;;; Servers of runs that ended

;; A Tuna that dies, or that quits while the connection is down, says no
;; goodbye, and its server goes on holding the programs it had joined, so
;; the next run ends it. Each server has a file named by its id, locked for
;; as long as the run that started it may use it. A lock may not reach
;; over a shared home, so the file names the computer the run was on.
(define %servers-folder (string-append (plugins:data-folder) "/remote-servers"))

(define (%server-file id) (string-append %servers-folder "/" id))

(define (%lock-server! id name)
  (make-folders! %servers-folder #o700)
  (let ([lock (try-lock-file! (%server-file id) 'exclusive)])
    (call-with-output-file (%server-file id) (lambda (p) (write (list (host-name) name) p)) 'truncate)
    lock))

(define (%left-servers name)
  (let ([mine (list (host-name) name)])
    (fold-left
      (lambda (found id)
        (let ([lock (try-lock-file! (%server-file id) 'exclusive)])
          (cond
            [(not lock) found]
            [(equal? mine (guard (c [#t #f]) (call-with-input-file (%server-file id) read))) (cons (cons id lock) found)]
            [else (unlock-file! lock) found])))
      '() (if (file-directory? %servers-folder) (directory-list %servers-folder) '()))))

(define-record-type %computer
  (sealed #t)
  (fields name id lock jobs (mutable left) (mutable line) (mutable process) (mutable last-job) (mutable state) (mutable asking?)
          (mutable held) (mutable reason)))

;; START is the message that starts the job and when it was asked for, while
;; the job may be started again: once, and only before it has said or been
;; sent anything, since another could not go on from there.
(define-record-type %job
  (sealed #t)
  (fields (mutable number) may-run-late? on-message on-end (mutable start)))

(define %computers (make-hashtable string-hash string=?))

;; One thread for each computer numbers, keeps and cuts up what is sent
;; and puts together what comes, so a large file holds up no key. Events
;; name the login they are of, since one that was closed may yet speak.
(jobs:define-worker (%line input emit receive)
  (import (remote-server calling) (only (remote-server job) clock-with-sleep) (remote sources))
  (let ([caller (make-caller)] [there '()] [on-the-way '()] [login 0] [last-job 0])
    (define now clock-with-sleep)
    ;; A job overtakes a larger one, or one that may run late, and with it
    ;; the libraries that one brings, and one that is late never comes. So
    ;; the libraries a job brought count as there once the server has said
    ;; anything of the job, and until then others bring them too.
    (define (answered! job)
      (let ([brought (assv job on-the-way)])
        (when brought
          (set! on-the-way (remq brought on-the-way))
          (set! there (append (cdr brought) there)))))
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
            [(new-server failed)
             (set! there '())
             (set! on-the-way '())
             (emit (cons* (car action) last-job (cdr action)))]
            [(message)
             (answered! (vector-ref (cdr action) 1))
             (emit action)]
            [else (emit action)]))
        (with-writes-joined actions)))
    (define (say! message folders asked)
      (guard (c [#t (emit (vector 'unsent (vector-ref message 1)
                            (call-with-string-output-port (lambda (p) (display-condition c p)))))])
        (cond
          [(eq? (vector-ref message 0) 'start)
           (let* ([sources (library-sources (vector-ref message 3) there folders)] [message (vector-copy message)])
             (vector-set! message 2 (map cdr sources))
             (let ([actions (caller-say! caller (now) message asked)])
               (unless (null? sources) (set! on-the-way (cons (cons (vector-ref message 1) (map car sources)) on-the-way)))
               (set! last-job (vector-ref message 1))
               (do! actions)))]
          [else (do! (caller-say! caller (now) message asked))])))
    (let loop ()
      (let* ([wait (caller-wait caller (now))] [event (if wait (receive wait) (receive))])
        (cond
          [(eof-object? event) (void)]
          [(eq? (vector-ref event 0) 'say) (say! (vector-ref event 1) (vector-ref event 2) (vector-ref event 3))]
          [(eq? (vector-ref event 0) 'say-or-drop) (do! (caller-say-or-drop! caller (now) (vector-ref event 1) (vector-ref event 2)))]
          [(eq? (vector-ref event 0) 'go-on) (do! (caller-go-on! caller (vector-ref event 1)))]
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

(define (%unanswered message) (condition (jobs:make-unanswered) (%failure message)))

(define (%text-of c)
  (cond
    [(not (message-condition? c)) (format "~s" c)]
    [(format-condition? c) (apply format (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

(define (%computer-of name)
  (or (hashtable-ref %computers name #f)
      (let* ([left (%left-servers name)] [id (%new-id)]
             [c (make-%computer name id (%lock-server! id name) (make-eqv-hashtable) left #f #f 0 'idle #f '() "")])
        (hashtable-set! %computers name c)
        (%computer-line-set! c
          (call-as-owner %self
            (lambda ()
              (jobs:start %line #f (lambda (action) (%act! c action))
                ;; As when what came from there made no sense.
                (lambda (ended)
                  (hashtable-delete! %computers name)
                  (for-each unlock-file! (cons (%computer-lock c) (map cdr (%computer-left c))))
                  (%end-all! c (%computer-last-job c) (lambda (j) (%failure "the connection to it failed")))
                  (%end-login! c))))))
        c)))

(define (%end! c j ended)
  (hashtable-delete! (%computer-jobs c) (%job-number j))
  ((%job-on-end j) ended))

(define (%end-all! c last ended)
  (vector-for-each (lambda (j) (when (<= (%job-number j) last) (%end! c j (ended j))))
    (hashtable-values (%computer-jobs c))))

(define (%next-number! c)
  (let ([n (+ 1 (%computer-last-job c))])
    (%computer-last-job-set! c n)
    n))

;; Under a number of its own, since the line may already have told of the
;; end of another server, and of every job up to a number, before it hears
;; of this.
(define (%start-again! c j)
  (let* ([start (%job-start j)] [message (vector-copy (car start))] [n (%next-number! c)])
    (hashtable-delete! (%computer-jobs c) (%job-number j))
    (hashtable-set! (%computer-jobs c) n j)
    (%job-number-set! j n)
    (%job-start-set! j #f)
    (vector-set! message 1 n)
    (%send! c message (cdr start))))

;; The jobs up to LAST went with the server, and those of UNWRITTEN never
;; reached it. What may run late does no harm twice. A command is started
;; again only when none was lost and none went to the next server before
;; it, since the order may matter, as of a commit and its staging.
(define (%server-ended! c last unwritten)
  (define (never-came? j) (memv (%job-number j) unwritten))
  (let*-values ([(all) (vector->list (hashtable-values (%computer-jobs c)))]
                [(lost later) (partition (lambda (j) (<= (%job-number j) last)) all)]
                [(jobs) (list-sort (lambda (a b) (< (%job-number a) (%job-number b))) lost)]
                [(commands?)
                 (and (for-all %job-may-run-late? later)
                      (for-all (lambda (j) (or (%job-may-run-late? j) (and (%job-start j) (never-came? j)))) jobs))])
    (for-each
      (lambda (j)
        (cond
          [(and (%job-start j) (or (%job-may-run-late? j) commands?)) (%start-again! c j)]
          [(%job-may-run-late? j) (%end! c j (%unanswered "Tuna's remote server there ended while this ran"))]
          [(never-came? j) (%end! c j (%failure "not done: Tuna's remote server there had ended"))]
          [else (%end! c j (%unanswered "Tuna's remote server there ended, and whether this was done is not known"))]))
      jobs)))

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
    [(nonsense)
     (let ([j (hashtable-ref (%computer-jobs c) (cdr action) #f)])
       (when j
         (%send! c (vector 'stop (%job-number j)) #f)
         (%end! c j (%failure %no-sense))))]
    [(late)
     (if (eq? 'send (vector-ref (cdr action) 0))
         (%tell-lost! c (cdr action) (jobs:loss not-done))
         (let ([j (hashtable-ref (%computer-jobs c) (vector-ref (cdr action) 1) #f)])
           (when j (%end! c j (%failure "not done: it did not answer within 10 seconds")))))]
    [(unknown) (%tell-lost! c (cdr action) (jobs:loss not-known))]
    [(new-server) (%server-ended! c (cadr action) (cddr action))]
    [(failed)
     (%end-login! c)
     (%computer-state-set! c (cons 'refused (%computer-reason c)))
     (%end-all! c (cadr action) (%refused c (cddr action)))]
    [(unsent)
     (let ([j (hashtable-ref (%computer-jobs c) (vector-ref action 1) #f)])
       (when j (%end! c j (%failure (vector-ref action 2)))))]))

;; What to call when a message that must not come late was lost. The line
;; gives back the very message it was given, which may be after its job has
;; ended here: the line hears of a new server before the main thread does.
(define %on-lost (make-weak-eq-hashtable))

(define (%tell-lost! c message how)
  (let ([on-lost (eq-hashtable-ref %on-lost message #f)]) (when on-lost (on-lost how))))

(define (%hear! c message)
  (let ([j (hashtable-ref (%computer-jobs c) (vector-ref message 1) #f)])
    (when j
      (%job-start-set! j #f)
      (case (vector-ref message 0)
        [(result) ((%job-on-message j) (vector-ref message 2))]
        [(end) (%end! c j (%ending (vector-ref message 2)))])))
  (when (and (eq? 'notice (vector-ref message 0)) (string? (vector-ref message 2)))
    (report-warning 'remote "~a: ~a" (%computer-name c) (%first-of-line (vector-ref message 2)))))

(define (%first-of-line text)
  (car (%lines (substring text 0 (fxmin 400 (string-length text))))))

(define %no-sense "what it sent makes no sense")

(define (%ending v)
  (cond
    [(memv v '(#f stopped)) v]
    [(eq? v 'not-done) (%failure "not done: it could not start within 10 seconds")]
    [(and (vector? v) (fx= (vector-length v) 2) (string? (vector-ref v 1))) (%failure (vector-ref v 1))]
    [else (%failure %no-sense)]))

;; A procedure of a job that gives its end when no login came about. No
;; connection took the jobs of UNWRITTEN.
(define (%refused c unwritten)
  (let ([text (%refused-text c)])
    (lambda (j)
      (if (and (memv (%job-number j) unwritten) (not (%job-may-run-late? j)))
          (%failure (string-append "not done: " text))
          (%unanswered text)))))

;;; Logging in

;; One login finds the program or takes it, and becomes the line to it.
;; The user's shell there reads this, so it is one line with no quote of
;; its kind inside; a shell's own files may print before it.
(define (%script id hash left)
  (string-append
    "exec sh -c 'echo; p=\"$HOME/.cache/tuna-remote-server/" hash "\"; "
    "[ -x \"$p\" ] || (echo \"need $(uname -s) $(uname -m)\"; read -r n || exit 1; umask 077; "
    "e=$({ mkdir -p \"${p%/*}\" && LC_ALL=C head -c \"$n\" > \"$p.$$\"; } 2>&1) && [ \"$(sha256sum < \"$p.$$\" | cut -c1-64)\" = " hash " ] "
    "&& chmod 700 \"$p.$$\" && mv \"$p.$$\" \"$p\" || { rm -f \"$p.$$\"; "
    "case $e in *\"o space left\"*|*\"uota exceeded\"*) echo \"failed copying to $p: disk full\";; *) echo \"failed copying to $p\";; esac; exit 1; }) || exit 1; "
    (if (null? left) "" (string-append "\"$p\" end" (apply string-append (map (lambda (id) (string-append " " id)) left)) "; "))
    "exec \"$p\" connect " id "'"))

;; A shared login would go down the connection that is dead, and the
;; user's forwarded ports would be asked for at each login.
(define (%ssh-arguments name id hash left)
  (list "-T" "-S" "none" "-o" "ClearAllForwardings=yes" "-o" "RemoteCommand=none"
        ;; For the time in which the program is copied, when nothing comes back.
        "-o" "ServerAliveInterval=5" "-o" "ServerAliveCountMax=2"
        "--" name (%script id hash left)))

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
  (define staying '())
  (define errors "")
  (define requests (program-requests:output-wrapper))
  (define (heed-line line end)
    (when (string? line)
      (cond
        [(%starts-with? line "need ")
         (%tell! c 'asked login)
         (%copy-program! c login process find-file hash (substring line 5 (string-length line)))]
        [(%starts-with? line "failed ") (%give-up! c login line)]
        [(%starts-with? line "stuck ")
         (%tell! c 'asked login)
         (%ask-to-end-server! c process)]
        [(%starts-with? line "stays ") (set! staying (cons (substring line 6 (string-length line)) staying))]
        [(string=? line "ready")
         (set! ready? #t)
         (%end-copying! c)
         (%forget-left! c staying)
         (%tell! c 'connected login)])))
  (define heed (processes:line-receiver heed-line))
  (define (current?) (eq? process (%computer-process c)))
  (set! process
    (processes:start "ssh" (%ssh-arguments (%computer-name c) (%computer-id c) hash (map car (%computer-left c)))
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

;; The one that stays is asked about again at the next start.
(define (%forget-left! c staying)
  (for-each
    (lambda (left)
      (unless (member (car left) staying) (delete-file (%server-file (car left))))
      (unlock-file! (cdr left)))
    (%computer-left c))
  (%computer-left-set! c '()))

(define (%ask-to-end-server! c process)
  (spawn-task
    (lambda (restore)
      (let ([yes? (guard (c [(cancelled? c) #f])
                    (ask:yes-or-no?
                      (format "On ~a, the remote server of a Tuna that has ended does not answer, and holds your programs. End it? A file it is writing could be cut short. "
                        (%computer-name c))))])
        (when (eq? process (%computer-process c))
          (processes:send! process (if yes? "end\n" "no\n")))))))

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

(define (%say! c message asked) (jobs:send! (%computer-line c) (vector 'say message (map car (library-directories)) asked)))

;; What the line is told waits for the user's answer about logging in.
(define (%once-asked! c thunk)
  (if (%computer-asking? c)
      (%computer-held-set! c (cons thunk (%computer-held c)))
      (thunk)))

;; ASKED is when the user asked for what must not be done late, or #f. It
;; is taken on the main thread, since this computer may sleep before
;; another has the message.
(define (%send! c message asked) (%once-asked! c (lambda () (%say! c message asked))))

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
          ;; More may be held while the question stands.
          (let* ([answer (guard (c [(cancelled? c) 'canceled])
                           (%ask-to-log-in (%computer-name c)))]
                 [held (reverse (%computer-held c))])
            (%computer-asking?-set! c #f)
            (%computer-held-set! c '())
            (case answer
              [(#t) (for-each (lambda (thunk) (thunk)) held)]
              [else
               (let ([text (if answer "canceled" %not-allowed)])
                 (%end-all! c (%computer-last-job c) (%unasked text)))])))))))

;; A procedure of a job that never left this computer.
(define (%unasked text) (lambda (j) (if (%job-may-run-late? j) (%unanswered text) (%failure text))))

(define %not-allowed "not connected: you chose not to log in there (M-x remote:connect asks again)")

(define (%save-answer! name answer)
  (saved:set! %answers (cons (cons name answer) (remp (lambda (a) (string=? (car a) name)) (%answers)))))

(define (%start-job name job on-message on-end)
  (let*-values ([(imports source names input may-run-late?) (apply values (vector->list job))]
                [(c) (%computer-of name)] [(n) (%next-number! c)] [(message) (vector 'start n '() imports source names input)]
                [(j) (make-%job n may-run-late? on-message on-end #f)])
    (define (running?) (eq? j (hashtable-ref (%computer-jobs c) (%job-number j) #f)))
    (define spoken-to? #f)
    (define (speaks!)
      (set! spoken-to? #t)
      (%job-start-set! j #f))
    (define (end-soon! ended) (spawn-task (lambda (restore) (when (running?) (%end! c j ended)))))
    (hashtable-set! (%computer-jobs c) n j)
    (cond
      [(pair? (%computer-state c)) (end-soon! ((%refused c (list n)) j))]
      [else
       (let ([answer (assoc name (%answers))])
         (cond
           [(and answer (not (cdr answer))) (end-soon! ((%unasked %not-allowed) j))]
           [else
            (unless (or answer (%computer-asking? c)) (%ask! c))
            (%once-asked! c
              (lambda ()
                (let ([asked (and (not may-run-late?) (clock-with-sleep))])
                  (unless spoken-to? (%job-start-set! j (cons message asked)))
                  (%say! c message asked))))]))])
    (values
      (lambda (v age on-lost)
        (speaks!)
        (let ([message (vector 'send (%job-number j) v)] [asked (and age (- (clock-with-sleep) age))])
          (cond
            [(and asked (not on-lost)) (%once-asked! c (lambda () (jobs:send! (%computer-line c) (vector 'say-or-drop message asked))))]
            [else
             (when on-lost (eq-hashtable-set! %on-lost message on-lost))
             (%send! c message asked)])))
      (lambda ()
        (speaks!)
        (%send! c (vector 'stop (%job-number j)) #f)
        (end-soon! 'stopped))
      (lambda () (%once-asked! c (lambda () (jobs:send! (%computer-line c) (vector 'go-on (%job-number j)))))))))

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

(tables:set! commands:command-modes connect #t)
