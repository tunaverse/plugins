#!tuna
(plugin (mail sign-in))
(import (mail servers) (mail imap) (mail cleanup) (processes) (timers) (only (base64) bytevector->base64) (only (mail html) clean-text))

(define-record-type (%refusal %make-refusal refusal?)
  (sealed #t)
  (fields reason text))

(define (%check-refusal who v) (unless (refusal? v) (assertion-violation who "not a refusal" v)))

(define (refusal-reason v) (%check-refusal 'mail/sign-in:refusal-reason v) (%refusal-reason v))
(define (refusal-text v) (%check-refusal 'mail/sign-in:refusal-text v) (%refusal-text v))

(define-record-type (%mailbox make-mailbox mailbox?)
  (sealed #t)
  (fields roles all-mail messages bytes))

(define (%check-mailbox who v) (unless (mailbox? v) (assertion-violation who "not a mailbox" v)))

(define (mailbox-roles v) (%check-mailbox 'mail/sign-in:mailbox-roles v) (%mailbox-roles v))
(define (mailbox-all-mail v) (%check-mailbox 'mail/sign-in:mailbox-all-mail v) (%mailbox-all-mail v))
(define (mailbox-messages v) (%check-mailbox 'mail/sign-in:mailbox-messages v) (%mailbox-messages v))
(define (mailbox-bytes v) (%check-mailbox 'mail/sign-in:mailbox-bytes v) (%mailbox-bytes v))

(define %most-seconds 30)

(define %most-bytes 4000000)

;; One try is several runs of curl, which end together when its time is
;; over.
(define-record-type (%try %make-try %try?)
  (sealed #t)
  (fields (mutable over?) (mutable running))
  (protocol (lambda (new) (lambda () (new #f '())))))

(define (%end-try! t)
  (%try-over?-set! t #t)
  (for-each processes:stop! (%try-running t)))

(define (%quoted s)
  (let-values ([(out done) (open-string-output-port)])
    (put-char out #\")
    (string-for-each
      (lambda (c)
        (case c
          [(#\" #\\) (put-char out #\\) (put-char out c)]
          [(#\tab) (put-string out "\\t")]
          [(#\vtab) (put-string out "\\v")]
          [else (put-char out c)]))
      s)
    (put-char out #\")
    (done)))

(define (%transfer server scheme address password request)
  (format "url = \"~a://~a:~a/\"\nuser = ~a\n~a~a"
    scheme (server-host server) (server-port server)
    (%quoted (string-append (server-login server address) ":" password))
    (if (eq? (server-security server) 'starttls) "ssl-reqd\n" "")
    (if request (format "request = ~a\n" (%quoted request)) "")))

(define (%lines bytes)
  (let ([text (utf8->string bytes)])
    (let loop ([i 0] [start 0] [lines '()])
      (cond
        [(fx= i (string-length text)) (reverse (if (fx= i start) lines (cons (substring text start i) lines)))]
        [(char=? (string-ref text i) #\newline)
         (let ([end (if (and (fx> i start) (char=? (string-ref text (fx- i 1)) #\return)) (fx- i 1) i)])
           (loop (fx+ i 1) (fx+ i 1) (cons (substring text start end) lines)))]
        [else (loop (fx+ i 1) start lines)]))))

(define (%starts-with? s start)
  (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

(define (%index-of s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0]) (cond [(fx> (fx+ i m) n) #f] [(string=? part (substring s i (fx+ i m))) i] [else (loop (fx+ i 1))]))))

(define (%after s part) (let ([i (%index-of s part)]) (and i (substring s (fx+ i (string-length part)) (string-length s)))))

;; Without -q curl reads the user's ~/.curlrc, which can have it write the
;; whole conversation to a file. Told in full, the conversation holds the
;; password, so nothing but these lines, taken apart below, comes of it.
;; A wrong password tried once more by the next transfer would count twice
;; towards a lock-out, so the first failure ends them unless go-on?.
(define (%curl t transfers go-on?)
  (let ([arguments (append '("-q" "--silent" "--show-error" "--verbose") (if go-on? '() '("--fail-early")) '("--config" "-"))]
        [input (apply string-append (car transfers) (map (lambda (t) (string-append "next\n" t)) (cdr transfers)))])
    (if (%try-over? t)
        (values %timed-out '() '())
        (let-values ([(status output errors) (%run-within t arguments input)])
          (values status (%lines output) (%lines errors))))))

;; What curl itself ends with when its time is over.
(define %timed-out 28)

(define (%bytes pieces)
  (let-values ([(out done) (open-bytevector-output-port)])
    (for-each (lambda (piece) (put-bytevector out piece)) (reverse pieces))
    (done)))

(define (%run-within t arguments input)
  (let ([process #f] [output '()] [errors '()] [too-much? #f])
    (define (receiver keep!)
      (lambda (piece end)
        (unless (or too-much? (eof-object? piece))
          (if (> end %most-bytes)
              (begin (set! too-much? #t) (processes:stop! process))
              (keep! piece)))))
    (mail/cleanup:after
      (lambda ()
        (let ([status
               (suspend
                 (lambda (resume)
                   (set! process
                     (processes:start "curl" arguments (receiver (lambda (piece) (set! output (cons piece output))))
                       (lambda (status) (resume (lambda () status)))
                       (processes:options [environment '(("LC_ALL" . "C"))] [query-on-exit #f])
                       (receiver (lambda (piece) (set! errors (cons piece errors))))))
                   (%try-running-set! t (cons process (%try-running t)))
                   (processes:send! process input)
                   (processes:close-input! process)))])
          (values (cond [too-much? 'too-much] [(%try-over? t) %timed-out] [(condition? status) (raise status)] [else status])
                  (%bytes output) (%bytes errors))))
      (lambda ()
        (when process
          (%try-running-set! t (remq process (%try-running t)))
          (unless (processes:status process) (processes:stop! process)))))))

(define (%told lines start) (map (lambda (line) (substring line 2 (string-length line))) (filter (lambda (line) (%starts-with? line start)) lines)))

(define (%word-end s) (or (%index-of s " ") (string-length s)))

(define (%without-first-space s) (if (%starts-with? s " ") (substring s 1 (string-length s)) s))

;; IMAP refuses with NO or BAD after the command's tag, SMTP with a number
;; from 400 on.
(define (%refusal-of line)
  (let* ([end (%word-end line)] [rest (if (fx< end (string-length line)) (substring line (fx+ end 1) (string-length line)) "")])
    (cond
      [(and (fx>= (string-length line) 3) (memv (string-ref line 0) '(#\4 #\5)) (for-all char-numeric? (string->list (substring line 0 3))))
       (if (fx> (string-length line) 4) (substring line 4 (string-length line)) "")]
      [(string=? (substring line 0 end) "*") #f]
      [(or (%starts-with? rest "NO") (%starts-with? rest "BAD"))
       (let ([text (%without-first-space (substring rest (%word-end rest) (string-length rest)))])
         (if (%starts-with? text "[") (or (%after text "]") text) text))]
      [else #f])))

(define (%base64 text) (bytevector->base64 (string->utf8 text)))

;; The forms in which a server that is signed in to is sent PASSWORD.
(define (secrets password logins)
  (define who 'mail/sign-in:secrets)
  (unless (string? password) (assertion-violation who "not a password" password))
  (unless (and (list? logins) (for-all string? logins)) (assertion-violation who "not a list of user names" logins))
  (if (string=? password "")
      '()
      (cons* password (%base64 password) (map (lambda (login) (%base64 (string-append "\x0;" login "\x0;" password))) logins))))

;; A server has the password once it was signed in to, and could write it
;; where its own words go. What clean-text takes out of them could part it.
(define (holds-secret? text secrets)
  (define (clean s) (clean-text s (fx+ (string-length s) 1)))
  (let ([cleaned (clean text)])
    (exists (lambda (secret) (or (%index-of text secret) (let ([secret (clean secret)]) (and (not (string=? secret "")) (%index-of cleaned secret)))))
      secrets)))

(define (refused-text host said) (string-append host " refused the password" (if (string=? said "") "" (string-append ": " said))))

(define (%why-refused status conversation host password login)
  (let* ([said (%told conversation "< ")] [asked (%told conversation "> ")]
         [signed-in-asked? (exists (lambda (line) (or (%starts-with? line "AUTH ") (%index-of line " AUTHENTICATE ") (%index-of line " LOGIN "))) asked)]
         [own (or (find (lambda (line) (%starts-with? line "curl: ")) conversation) "")]
         [reason (or (%after own ") ") "")])
    (cond
      [(and (memv status '(0 67)) (not signed-in-asked?)) (%make-refusal 'no-password (string-append host " takes no password at all"))]
      [(eqv? status 67)
       (let ([refusals (filter values (map %refusal-of said))])
         (%make-refusal 'password
           (refused-text host
             (let ([text (fold-left (lambda (text more) (string-append text " " more)) "" refusals)])
               (if (holds-secret? text (secrets password (list login))) "" (clean-text text))))))]
      [(eq? status 'too-much) (%make-refusal 'network (format "~a sends more than Tuna reads" host))]
      [(memv status '(51 60))
       (%make-refusal 'certificate
         (format "~a shows a certificate this computer does not trust: ~a" host
           (clean-text (or (%after reason "certificate problem: ") reason))))]
      [(eqv? status 6) (%make-refusal 'not-found (format "~a cannot be found" host))]
      [(memv status '(7 28)) (%make-refusal 'network (format "~a does not answer" host))]
      [else (%make-refusal 'network (format "~a: ~a" host (clean-text (if (string=? reason "") (processes:status-text status) reason))))])))

(define (%try-receiving t server address password)
  (let-values ([(status output conversation)
                (%curl t (list (%transfer server "imaps" address password #f) (%transfer server "imaps" address password "CAPABILITY")) #f)])
    (if (eqv? status 0)
        (values #f output)
        (values (%why-refused status conversation (server-host server) password (server-login server address)) '()))))

;; curl ends well at a server that offers no sign-in, having signed in to
;; nothing.
(define (%try-sending t server address password)
  (let-values ([(status output conversation)
                (%curl t (list (%transfer server (if (eq? (server-security server) 'tls) "smtps" "smtp") address password "NOOP")) #f)])
    (if (and (eqv? status 0) (exists (lambda (line) (%starts-with? line "235")) (%told conversation "< ")))
        #f
        (%why-refused status conversation (server-host server) password (server-login server address)))))

(define (%at-once first second)
  (define (start thunk)
    (spawn-task (lambda (restore) (guard (c [(not (cancelled? c)) (lambda () (raise c))]) (call-with-values thunk (lambda results (lambda () (apply values results))))))))
  (define (result task)
    (let-values ([(how detail) (join-task task)])
      (if (eq? how 'returned) (car detail) (raise (make-cancelled how)))))
  (let ([tasks (map start (list first second))])
    (mail/cleanup:after
      (lambda () (let* ([a (result (car tasks))] [b (result (cadr tasks))]) (values a b)))
      (lambda () (for-each (lambda (task) (unless (eq? (task-state task) 'done) (cancel-task task))) tasks)))))

;; A server that keeps a copy of each message under every label names one
;; folder that holds them all, and the drafts, trash and spam beside it.
(define (%labels? abilities) (exists (lambda (a) (string-ci=? a "X-GM-EXT-1")) abilities))

(define (%sum numbers) (and (pair? numbers) (for-all values numbers) (apply + numbers)))

(define (%count-request folder size?) (format "STATUS ~a (MESSAGES~a)" (quoted-name folder) (if size? " SIZE" "")))

(define (%count folders ask size?)
  (let-values ([(answered? lines) (ask (map (lambda (f) (%count-request f size?)) folders))])
    (let ([counts (map (lambda (line) (let-values ([(messages bytes) (read-status (list line))]) (cons messages bytes))) lines)])
      (if answered?
          (values (or (%sum (filter values (map car counts))) 0) (%sum (map cdr counts)))
          (values #f #f)))))

(define (%read-mailbox t server address password listed)
  (define abilities (read-capabilities listed))
  (define (able? name) (exists (lambda (a) (string-ci=? a name)) abilities))
  (define (ask requests)
    (if (null? requests)
        (values #t '())
        (let-values ([(status output conversation) (%curl t (map (lambda (r) (%transfer server "imaps" address password r)) requests) #t)])
          (values (not (memv status (list 'too-much %timed-out))) output))))
  (define-values (named? namespace) (if (able? "NAMESPACE") (ask '("NAMESPACE")) (values #t '())))
  (if (not named?)
      ;; Without it no folder's name here is known, and mail sent would have
      ;; nowhere to be kept.
      (values #f (%make-refusal 'network (format "~a does not answer" (server-host server))))
      (let*-values
        ([(prefix separator) (read-namespace namespace)]
         [(folders) (filter server-folder-path (read-folders listed prefix))]
         [(all-mail) (and (%labels? abilities) (marked-folder folders "\\All"))]
         [(roles) (if all-mail
                      (cons* '(sent . server) '(archive . remove)
                        (filter cdr (map (lambda (role mark) (cons role (marked-folder folders mark))) '(drafts trash spam) '("\\Drafts" "\\Trash" "\\Junk"))))
                      (folder-roles folders))]
         [(fetched) (if all-mail
                        (filter (lambda (f) (member (server-folder-path f) (cons* "INBOX" all-mail (filter string? (map cdr roles))))) folders)
                        folders)]
         [(messages bytes) (%count fetched ask (able? "STATUS=SIZE"))])
        (values (make-mailbox roles all-mail messages bytes) #f))))

(define (try receiving sending address password)
  (define who 'mail/sign-in:try)
  (unless (and (server? receiving) (server? sending)) (assertion-violation who "not servers" (list receiving sending)))
  (unless (and (string? password) (not (exists (lambda (c) (memv c '(#\newline #\return #\nul))) (string->list password))))
    (error who "A password is one line"))
  (let* ([t (%make-try)] [timer (timers:run-after %most-seconds (lambda () (%end-try! t)))])
    (mail/cleanup:after
      (lambda ()
        (let*-values ([(received sent)
                       (%at-once
                         (lambda () (let-values ([(refusal listed) (%try-receiving t receiving address password)]) (cons refusal listed)))
                         (lambda () (%try-sending t sending address password)))]
                      [(received) (received)]
                      [(sent) (sent)])
          (if (or (car received) sent)
              (values (car received) sent #f)
              (let-values ([(mailbox refusal) (%read-mailbox t receiving address password (cdr received))])
                (values refusal #f mailbox)))))
      (lambda () (timers:cancel! timer)))))
