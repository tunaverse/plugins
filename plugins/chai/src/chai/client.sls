#!tuna
(plugin (chai client))
(import (chai records) (processes) (timers) (hooks) (options) (saved) (files)
        (only (json) string->json json->string json-error?) (net) (net unix))

(define %self (current-owner))

(options:define-option command '("chai")
  processes:command-line?
  "The program and its first arguments that run Chai; Tuna adds start when none runs.")

(hooks:define-hook session-changed "Called with a session whenever what is known of it changes.")

(hooks:define-hook listed "Called when the sessions that work without a chat, or the children of one, change.")

(hooks:define-hook connection-changed "Called when the connection to Chai, or what keeps it from being made, changes.")

(hooks:define-hook file-changed "Called with a session and the path of a file that a call has changed since the session was opened here.")

(hooks:define-hook noticed "Called with what Chai told every client of itself.")

(hooks:define-hook models-changed "Called when the models that Chai knows have changed.")

(hooks:define-hook not-set "Called with a session and why Chai did not take its choice of model or effort.")

(hooks:define-hook given-back
  "Called with a session, what the sender of a message that did not go had it hold, and why, or #f when the user took it
back himself.")

(define-condition-type &refused &error %make-refused refused?)

(define (%refuse message . irritants)
  (raise (condition (%make-refused) (make-message-condition (apply format message irritants)))))

(define (%object . fields) (filter values fields))

(define (%field name v) (and v (cons name v)))

(define (title-of text)
  "The name a session gets from TEXT, its first message."
  (let loop ([i 0])
    (cond
      [(or (= i (string-length text)) (= i 100) (char=? (string-ref text i) #\newline)) (substring text 0 i)]
      [else (loop (+ i 1))])))

;;; Sessions

;; An outbox entry is (id text after? images sent? held), held being plain
;; data of its sender's that comes back with a message that does not go. sent?
;; is set before the entry is first written to a connection, as Chai may have
;; it from then on.
;; busy? follows the session's state and goes-on? its list, which also counts
;; a command or a subagent that will begin another turn.
(define-record-type (%session %make-session session?)
  (sealed #t)
  (fields (immutable id session-id) (immutable folder session-folder) (mutable title session-title %title-set!)
          (mutable created? session-created? %created-set!) (mutable chat? session-chat? %chat-set!)
          (mutable model %chosen-model %model-set!) (mutable effort %chosen-effort %effort-set!)
          (mutable parent session-parent-id %parent-set!) (mutable call session-call-id %call-set!)
          (mutable outbox session-outbox %outbox-set!) (immutable log session-log)
          (mutable state session-state %state-set!) (mutable live %live %live-set!)
          (mutable asking? %asking? %asking-set!) (mutable again? %again? %again-set!)
          (mutable watched? %watched? %watched-set!) (mutable opened session-opened %opened-set!)
          (mutable busy? session-busy? %busy-set!) (mutable goes-on? session-goes-on? %goes-on-set!)
          (mutable gone? session-gone? %gone-set!) (mutable tools %tools %tools-set!))
  (protocol
    (lambda (new)
      (lambda (id folder title created?)
        (new id folder title created? #f #f #f #f #f '() (chai/records:new-log) #f #f #f #f #f (%now) #f #f #f #f)))))

(define (%now) (current-time 'time-utc))

(define %sessions (make-hashtable string-hash string=?))

(define %chats '())

(define (chats) (list-copy %chats))

(define (session id) (hashtable-ref %sessions id #f))

(define (%all) (vector->list (hashtable-values %sessions)))

(define (session-children s)
  (list-sort (lambda (a b) (string<? (session-id a) (session-id b)))
    (filter (lambda (c) (equal? (session-parent-id c) (session-id s))) (%all))))

(define (session-parent s) (let ([id (session-parent-id s)]) (and id (session id))))

(define (session-live s) "The number of the request whose reply comes in and its text so far, or #f." (%live s))

;;; Kept over a restart

(define (%entry? e)
  (and (list? e) (= (length e) 6) (string? (car e)) (string? (cadr e)) (boolean? (caddr e)) (list? (cadddr e))
       (boolean? (list-ref e 4))))

(define (entry-id e) (car e))
(define (entry-text e) (cadr e))
(define (%entry-after? e) (caddr e))
(define (entry-images e) (cadddr e))
(define (%entry-sent? e) (list-ref e 4))
(define (entry-held e) (list-ref e 5))

(define (held)
  "What the entries of every outbox hold of their senders'."
  (apply append (map (lambda (s) (map entry-held (session-outbox s))) (%all))))

(define (%kept? v)
  (and (list? v)
       (for-all (lambda (e)
                  (and (vector? e) (= (vector-length e) 8) (string? (vector-ref e 0)) (string? (vector-ref e 1)) (string? (vector-ref e 2))
                       (boolean? (vector-ref e 3))
                       (or (not (vector-ref e 4)) (string? (vector-ref e 4))) (or (not (vector-ref e 5)) (string? (vector-ref e 5)))
                       (or (not (vector-ref e 6)) (string? (vector-ref e 6)))
                       (list? (vector-ref e 7)) (for-all %entry? (vector-ref e 7))))
                v)))

(define (%with change)
  (lambda (entries) (map (lambda (e) (let ([e (vector-copy e)]) (vector-set! e 1 (change (vector-ref e 1))) e)) entries)))

(saved:define-saved %kept '() %kept? (%with files:portable-path) (%with files:expanded-path))

;; Those kept for their outbox alone, their chats closed.
(saved:define-saved %closed-unsent '() (lambda (v) (and (list? v) (for-all string? v))))

;; The tools of each session that is held to some and that Chai does not
;; have yet, which keeps them from then on.
(saved:define-saved %held-to '()
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (string? (car e)) (list? (cdr e)) (for-all string? (cdr e)))) v))))

(define (%save!)
  (let* ([closed (filter (lambda (s) (and (not (session-chat? s)) (pair? (session-outbox s)))) (%all))]
         [kept (map (lambda (s)
                      (vector (session-id s) (session-folder s) (session-title s) (session-created? s) (%chosen-model s)
                              (%chosen-effort s) (session-parent-id s) (session-outbox s)))
                    (append %chats closed))]
         [ids (map session-id closed)]
         [held-to (map (lambda (s) (cons (session-id s) (%tools s))) (filter (lambda (s) (and (%tools s) (not (session-created? s)))) (append %chats closed)))])
    ;; Before the sessions, which are none without their limit.
    (unless (equal? held-to (%held-to)) (saved:set! %held-to held-to))
    (unless (equal? kept (%kept)) (saved:set! %kept kept))
    (unless (equal? ids (%closed-unsent)) (saved:set! %closed-unsent ids))))

;; Sessions whose chats were closed and that have yet to be told to stop, so
;; that they are when Chai is there again.
(saved:define-saved %to-stop '() (lambda (v) (and (list? v) (for-all string? v))))

;;; The connection

;; Sent and received by threads of their own, so that a Chai that does not
;; read or a long history holds up nothing.
(define-record-type (%link %make-link link?)
  (sealed #t)
  (fields socket mutex wake (mutable out) (mutable closed?))
  (protocol (lambda (new) (lambda (socket) (new socket (make-mutex) (make-condition) '() #f)))))

(define %connection #f)

(define %connecting? #f)

(define %trouble #f)

(define %waiting '())

(define (connected?) (and %connection #t))

(define (trouble) %trouble)

(define (%changed!) (connection-changed))

(define (%socket-path)
  (let ([data (getenv "XDG_DATA_HOME")])
    (string-append (if (and data (> (string-length data) 0)) data (string-append (or (getenv "HOME") "") "/.local/share"))
                   "/chai/socket")))

(define (picture-path file)
  "Where the picture that a record names FILE is."
  (string-append (path-parent (%socket-path)) "/pictures/" file))

(define (%try-connect)
  (guard (c [(i/o-error? c) #f]) (unix-connect (%socket-path))))

(define (%close! c)
  (with-mutex (%link-mutex c)
    (unless (%link-closed? c)
      (%link-closed?-set! c #t)
      (guard (e [(i/o-error? e) (void)]) (socket-shutdown! (%link-socket c)))
      (condition-broadcast (%link-wake c)))))

(define (%write-loop c)
  (let loop ()
    (let ([work (with-mutex (%link-mutex c)
                  (let wait ()
                    (cond
                      [(%link-closed? c) #f]
                      [(pair? (%link-out c))
                       (let ([work (reverse (%link-out c))]) (%link-out-set! c '()) work)]
                      [else (condition-wait (%link-wake c) (%link-mutex c)) (wait)])))])
      (when (and work
                 (guard (e [(i/o-error? e) #f])
                   (for-each (lambda (bytes) (socket-send (%link-socket c) bytes)) work)
                   #t))
        (loop))))
  (%close! c))

(define (%read-loop c)
  (define (line parts)
    (let ([bytes (let-values ([(out get) (open-bytevector-output-port)])
                   (for-each (lambda (part) (put-bytevector out part)) (reverse parts))
                   (get))])
      (guard (e [(json-error? e) #f]) (string->json (utf8->string bytes)))))
  (define (part bytes from to)
    (let ([v (make-bytevector (- to from))]) (bytevector-copy! bytes from v 0 (- to from)) v))
  (let loop ([parts '()])
    (let ([bytes (guard (e [(i/o-error? e) (eof-object)]) (socket-receive (%link-socket c) 65536))])
      (if (eof-object? bytes)
          (begin
            (%close! c)
            (spawn-task (lambda (restore) (%lost! c))))
          (let split ([from 0] [at 0] [parts parts] [messages '()])
            (cond
              [(= at (bytevector-length bytes))
               (let ([messages (reverse messages)])
                 (unless (null? messages) (spawn-task (lambda (restore) (%received! c messages)))))
               (loop (if (< from at) (cons (part bytes from at) parts) parts))]
              [(= (bytevector-u8-ref bytes at) 10)
               (let ([m (line (cons (part bytes from at) parts))])
                 (split (+ at 1) (+ at 1) '() (if m (cons m messages) messages)))]
              [else (split from (+ at 1) parts messages)]))))))

(define (%transmit! c text)
  (with-mutex (%link-mutex c)
    (%link-out-set! c (cons (string->utf8 (string-append text "\n")) (%link-out c)))
    (condition-signal (%link-wake c))))

;;; Requests

;; A request that has to outlast its connection keeps its line, and the
;; procedure of any other is told #f when the connection ends.
(define %pending (make-eqv-hashtable))

(define %number 0)

(define (%request! fields keep? procedure)
  (set! %number (+ %number 1))
  (let ([line (json->string (cons (cons "number" %number) fields))])
    (hashtable-set! %pending %number (cons procedure (and keep? line)))
    (when %connection (%transmit! %connection line))))

(define (%answered! message)
  (let ([entry (hashtable-ref %pending (chai/records:ref message "answer") #f)])
    (when entry
      (hashtable-delete! %pending (chai/records:ref message "answer"))
      ((car entry) message))))

(define (%call! fields keep?)
  (unless (or %connection keep?) (%refuse "Chai is not there"))
  (let ([answer (suspend (lambda (resume) (%request! fields keep? (lambda (m) (resume (lambda () m))))))])
    (cond
      [(not answer) (%refuse "Chai is not there")]
      [(chai/records:ref answer "error") (%refuse "~a" (chai/records:ref answer "error"))]
      [else answer])))

(define (%id)
  (let ([t (%now)])
    (set! %number (+ %number 1))
    (format "tuna-~a-~a-~a" (time-second t) (time-nanosecond t) %number)))

;;; Connecting

(define (%trouble! kind text)
  (set! %trouble (cons kind text))
  (%changed!))

(define (%start!)
  (let ([words (command)])
    (unless (processes:program-path (car words))
      (%trouble! 'not-installed
        (format "Chai is not installed: there is no program ~a. Install it from https://github.com/tunaverse/chai, then try again." (car words))))
    (and (not %trouble)
         (let-values ([(status output errors)
                       (processes:run (car words) (append (cdr words) '("start")) #f (processes:options [separate-stderr #t] [query-on-exit #f]))])
           (or (eqv? status 0)
               (begin
                 (%trouble! 'not-started (string-append "Chai did not start. " (utf8->string errors) (utf8->string output)))
                 #f))))))

(define (%open-connection!)
  (let ([socket (or (%try-connect) (and (%start!) (%try-connect)))])
    (cond
      [socket
       (let ([c (%make-link socket)])
         (set! %connection c)
         (set! %trouble #f)
         (call-as-owner %self
           (lambda ()
             (fork-task (lambda (restore) (%read-loop c)))
             (fork-task (lambda (restore) (%write-loop c)))))
         (%greet!))]
      [(not %trouble) (%trouble! 'not-started "Chai does not answer. Its log is chai/log in the data folder.")])))

(define (%ready?) (and %connection (not %connecting?)))

(define (connect!)
  "Connects to Chai, starting it with chai start when none runs; returns at once."
  (unless (or %connection %connecting?)
    (set! %connecting? #t)
    (set! %trouble #f)
    (%changed!)
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (guard (e [(refused? e) (void)]
                      [(not (cancelled? e)) (%trouble! 'not-started (%condition-text e))])
              (%open-connection!)
              (when %connection
                (load-models!)
                (for-each session-changed (%all))))
            (set! %connecting? #f)
            (if %connection
                ;; A stop comes after what is still to be sent, or a message of
                ;; the outbox would begin a turn after it.
                (begin (%flush!) (%stop-closed!))
                ;; What was written and not answered stays in the outbox.
                (for-each (lambda (id) (%settle! id 'unreachable)) (vector->list (hashtable-keys %waiters))))
            (%changed!)
            (let ([waiting (reverse %waiting)])
              (set! %waiting '())
              (for-each (lambda (resume) (resume void)) waiting))))))))

(define (%condition-text e)
  (if (message-condition? e) (condition-message e) (format "~a" e)))

(define (ready!)
  "Pauses until Tuna is connected to Chai, and raises with what keeps it from that."
  (let loop ()
    (when (or (not %connection) %connecting?)
      (connect!)
      (when %connecting?
        (suspend (lambda (resume) (set! %waiting (cons resume %waiting)))))
      (cond
        [(and %connection (not %connecting?)) (void)]
        [%trouble (%refuse "~a" (cdr %trouble))]
        [else (loop)]))))

(define (read! s)
  "Pauses until the records that Chai has of the session S are here."
  (ready!)
  (when (session-created? s)
    (let ([n (chai/records:ref (%call! (list (cons "do" "state") (cons "session" (session-id s))) #f) "n")])
      (let loop ()
        (when (< (chai/records:log-last (session-log s)) n)
          (unless %connection (%refuse "Chai is not there"))
          (timers:sleep 1/50)
          (loop))))))

(define (%greet!)
  (vector-for-each
    (lambda (n)
      (let ([entry (hashtable-ref %pending n #f)])
        (when (cdr entry) (%transmit! %connection (cdr entry)))))
    (list->vector (list-sort < (vector->list (hashtable-keys %pending)))))
  (for-each (lambda (s) (%watched-set! s #f)) (%all))
  (for-each (lambda (s) (when (session-created? s) (%watch! s))) (%all))
  (for-each (lambda (s) (%load-slash-commands! (session-folder s))) %chats)
  (refresh-list!))

;; A Chai that ends right after it was connected is not connected to at
;; once again and again.
(define %connected-at #f)

(define (%lost! c)
  (when (eq? c %connection)
    (set! %connection #f)
    (let ([followed (vector->list (hashtable-values %followed))])
      (hashtable-clear! %followed)
      (for-each (lambda (procedure) (procedure #f)) followed))
    (hashtable-clear! %in-flight)
    (hashtable-clear! %creating)
    (vector-for-each
      (lambda (n)
        (let ([entry (hashtable-ref %pending n #f)])
          (when (and entry (not (cdr entry)))
            (hashtable-delete! %pending n)
            ((car entry) #f))))
      (hashtable-keys %pending))
    (for-each (lambda (s) (%asking-set! s #f) (%again-set! s #f) (%live-set! s #f) (%watched-set! s #f) (session-changed s)) (%all))
    (%changed!)
    (let ([now (time-second (%now))])
      (when (and %connected-at (< (- now %connected-at) 5))
        (timers:sleep 2))
      (set! %connected-at now))
    (when (or (pair? %chats) (> (hashtable-size %pending) 0) (pair? (%to-stop))
              (exists (lambda (s) (pair? (session-outbox s))) (%all)))
      (connect!))))

;;; Watching

(define (%watch! s)
  (unless (or (%watched? s) (session-gone? s))
    (%watched-set! s #t)
    (%request! (list (cons "do" "watch") (cons "session" (session-id s)) (cons "after" (chai/records:log-last (session-log s)))) #f
      (lambda (m)
        (cond
          [(not m) (%watched-set! s #f)]
          ;; The list says whether Chai has it at all.
          [(chai/records:ref m "error") (%watched-set! s #f) (refresh-list!)]
          [else (refresh-state! s)])))))

(define (refresh-state! s)
  "Asks for the state of the session S, once again after the one under way."
  (cond
    [(not (and %connection (session-created? s))) (void)]
    [(%asking? s) (%again-set! s #t)]
    [else
     (%asking-set! s #t)
     (%request! (list (cons "do" "state") (cons "session" (session-id s))) #f
       (lambda (m)
         (%asking-set! s #f)
         (when (and m (not (chai/records:ref m "error")))
           (%state-set! s m)
           (%busy-set! s (or (and (chai/records:ref m "turn") #t) (not (equal? (chai/records:ref m "step") "rest")) (and (chai/records:ref m "moving") #t)))
           (session-changed s)
           (when (and m (%again? s))
             (%again-set! s #f)
             (refresh-state! s)))))]))

(define (%edit-of s r)
  (let* ([body (chai/records:ref r "body")] [call (chai/records:log-call (session-log s) (chai/records:ref body "call"))])
    (and call (member (chai/records:call-name call) '("edit" "write")) (equal? (chai/records:ref body "outcome") "done")
         (let ([path (chai/records:argument call "path")])
           (and path (files:expanded-path path (session-folder s)))))))

(define (%record! s r)
  (let ([type (chai/records:ref r "type")] [key (chai/records:ref r "key")] [before (chai/records:log-last (session-log s))])
    (chai/records:log-add! (session-log s) r)
    (when (> (chai/records:log-last (session-log s)) before)
      (%created-set! s #t)
      ;; From here on the records say where the message is.
      (when (and (equal? type "message") key (> (string-length key) 7) (string=? (substring key 0 7) "client:"))
        (let ([id (substring key 7 (string-length key))])
          (%take-from-outbox! s id)
          (%settle! id 'ok)))
      (when (member type '("reply" "failed" "moved")) (%live-set! s #f))
      (when (equal? type "setting")
        (let ([title (chai/records:ref (chai/records:ref r "body") "title")])
          (when title (%title-set! s title) (%save!))))
      (when (equal? type "ended")
        (let ([path (%edit-of s r)])
          (when (and path (time>=? (chai/records:record-time r) (session-opened s))) (file-changed s path))))
      (when (member type '("ended" "message" "turn-ended")) (refresh-list!)))))

(define (%piece! s m)
  (let ([asked (chai/records:ref m "asked")] [text (chai/records:ref m "live")])
    (when (and asked text)
      (%live-set! s
        (let ([live (%live s)])
          (cons asked (if (and live (= (car live) asked) (> (chai/records:ref m "at") 0)) (string-append (cdr live) text) text)))))))

;; Each session is told of once, however much of it came in one read.
(define (%received! c messages)
  (when (eq? c %connection)
    (let ([touched '()] [recorded '()])
      (for-each
        (lambda (m)
          (cond
            [(chai/records:ref m "answer") (%answered! m)]
            [(or (chai/records:ref m "sign-in") (chai/records:ref m "sign-out"))
             => (lambda (number) (%news! number m))]
            [(chai/records:ref m "notice")
             ;; A question is drawn in its chat.
             (unless (assoc "asks" m) (noticed (chai/records:ref m "notice")))
             (refresh-list!)]
            [(chai/records:ref m "session")
             (let ([s (session (chai/records:ref m "session"))])
               (when s
                 (unless (memq s touched) (set! touched (cons s touched)))
                 (cond
                   [(chai/records:ref m "live") (%piece! s m)]
                   [else
                    (unless (memq s recorded) (set! recorded (cons s recorded)))
                    (%record! s m)])))]
            [else (void)]))
        messages)
      (for-each refresh-state! recorded)
      (for-each session-changed touched))))

;;; Signing in

;; The procedure that the news of each sign-in and sign-out go to, by the number of its request.
(define %followed (make-eqv-hashtable))

(define (%news! number m)
  (let ([procedure (hashtable-ref %followed number #f)])
    (when procedure
      (when (or (chai/records:ref m "done") (chai/records:ref m "failed")) (hashtable-delete! %followed number))
      (procedure m))))

(define (%follow! fields procedure)
  (ready!)
  (let ([number (+ %number 1)])
    ;; Before it is sent, as news can come before the answer.
    (hashtable-set! %followed number procedure)
    (guard (c [#t (hashtable-delete! %followed number) (raise c)])
      (%call! fields #f))
    number))

(define (accounts)
  "The vendors that Chai can sign in to, and their accounts, as its protocol tells them."
  (ready!)
  (chai/records:elements (chai/records:ref (%call! '(("do" . "accounts")) #f) "vendors")))

(define (sign-in! vendor account procedure)
  "Begins a sign-in to the account ACCOUNT of VENDOR and returns its number. PROCEDURE is called with each message of Chai's about it, and with #f when the connection ends before the last."
  (%follow! (list (cons "do" "sign-in") (cons "vendor" vendor) (cons "account" account)) procedure))

(define (sign-out! vendor account procedure)
  "Signs out of the account ACCOUNT of VENDOR. PROCEDURE is called as by sign-in!."
  (%follow! (list (cons "do" "sign-out") (cons "vendor" vendor) (cons "account" account)) procedure))

(define (paste! number text)
  "Passes TEXT, which the user pasted, to the sign-in NUMBER."
  (ready!)
  (%call! (list (cons "do" "sign-in-answer") (cons "sign-in" number) (cons "text" text)) #f))

(define (cancel-sign-in! number)
  "Ends the sign-in NUMBER, whose news are no longer told."
  (hashtable-delete! %followed number)
  (when %connection
    (%request! (list (cons "do" "sign-in-answer") (cons "sign-in" number) (cons "cancel" #t)) #f (lambda (m) (void)))))

;;; The sessions of Chai

(define %models '())

(define %default-model #f)

(define %models-loaded? #f)

(define (load-models!)
  "Asks again which models Chai knows, as a sign-in adds some while it runs."
  (let* ([m (%call! '(("do" . "models")) #f)] [models (chai/records:elements (chai/records:ref m "models"))]
         [changed? (not (and %models-loaded? (equal? models %models)))])
    (set! %models models)
    (set! %default-model (chai/records:ref m "default"))
    (set! %models-loaded? #t)
    (when changed? (models-changed))))

(define (models) "The models Chai knows: alists as its protocol tells them." %models)

(define (models-loaded?) %models-loaded?)

(define (default-model) %default-model)

;; Kept by folder and asked ahead, as completion cannot wait for them.
(define %slash-commands (make-hashtable string-hash string=?))

(define %asking-slash-commands (make-hashtable string-hash string=?))

(define (%load-slash-commands! folder)
  (when (and %connection (not (hashtable-contains? %asking-slash-commands folder)))
    (hashtable-set! %asking-slash-commands folder #t)
    (%request! (list (cons "do" "commands") (cons "folder" folder)) #f
      (lambda (m)
        (hashtable-delete! %asking-slash-commands folder)
        (when (and m (not (chai/records:ref m "error")))
          (hashtable-set! %slash-commands folder (chai/records:elements (chai/records:ref m "commands"))))))))

(define (slash-commands s)
  "The skills and prompts that can be called by /NAME in the session S, as Chai last listed them; asks for them again."
  (%load-slash-commands! (session-folder s))
  (hashtable-ref %slash-commands (session-folder s) '()))

(define (%about entry name) (chai/records:ref (chai/records:ref entry "about") name))

(define (%session! id folder title created?)
  (or (session id)
      (let ([s (%make-session id folder title created?)])
        (hashtable-set! %sessions id s)
        s)))

;; A session that Chai has no longer can take nothing, so what waited for it
;; goes back.
(define (%gone! s)
  (%gone-set! s #t)
  (%goes-on-set! s #f)
  (%busy-set! s #f)
  (%state-set! s #f)
  (for-each (lambda (e) (%give-back! s (entry-id e) "Chai no longer has this session")) (session-outbox s))
  (session-changed s))

;; Only sessions that are shown somewhere are watched, as a watched one stays
;; in Chai's memory.
(define (%take-list! entries)
  (let ([there (make-hashtable string-hash string=?)])
    (for-each (lambda (e) (hashtable-set! there (chai/records:ref e "session") #t)) entries)
    (for-each
      (lambda (s)
        (when (and (session-created? s) (not (session-gone? s)) (not (hashtable-contains? there (session-id s))))
          (%gone! s)))
      (%all)))
  (let loop ([changed? #f] [entries entries])
    (if (pair? entries)
        (let* ([e (car entries)] [id (chai/records:ref e "session")] [parent (chai/records:ref e "parent")] [known (session id)]
               [busy? (and (chai/records:ref e "busy") #t)] [wanted? (or (> (or (chai/records:ref e "asks") 0) 0) busy?)]
               [interesting? (or known (and parent (session parent)) (and (not parent) wanted?))])
          (if interesting?
              (let ([s (%session! id (or (%about e "folder") "/") (or (%about e "title") "") #t)])
                (let ([new? (or (not known) (not (eq? (session-goes-on? s) busy?)))])
                  (%created-set! s #t)
                  (unless (session-parent-id s) (%parent-set! s parent))
                  (unless (session-call-id s) (%call-set! s (%about e "call")))
                  (when (string=? (session-title s) "") (%title-set! s (or (%about e "title") "")))
                  (%goes-on-set! s busy?)
                  (unless (session-state s) (%busy-set! s busy?))
                  (%watch! s)
                  ;; One that began as the chat above it was closed.
                  (when (and wanted? parent (%closing? (session parent))) (%stop-all! s))
                  (loop (or changed? new?) (cdr entries))))
              (loop changed? (cdr entries))))
        (when changed? (listed)))))

(define %listing? #f)

(define %list-again? #f)

(define (refresh-list!)
  "Asks which sessions Chai has, once again after the one under way."
  (cond
    [(not %connection) (void)]
    [%listing? (set! %list-again? #t)]
    [else
     (set! %listing? #t)
     (%request! '(("do" . "list")) #f
       (lambda (m)
         (set! %listing? #f)
         (when (and m (not (chai/records:ref m "error"))) (%take-list! (chai/records:elements (chai/records:ref m "sessions"))))
         (when %list-again?
           (set! %list-again? #f)
           (refresh-list!))))]))

(define (saved-sessions folder)
  "Chai's sessions that have no parent, in FOLDER, the last active first: vectors of id and title."
  (ready!)
  (let loop ([entries (chai/records:elements (chai/records:ref (%call! '(("do" . "list")) #f) "sessions"))] [found '()])
    (if (null? entries)
        (reverse found)
        (let ([e (car entries)])
          (loop (cdr entries)
                (if (and (not (chai/records:ref e "parent")) (equal? (%about e "folder") folder))
                    (cons (vector (chai/records:ref e "session") (let ([title (%about e "title")]) (if (and title (> (string-length title) 0)) title (chai/records:ref e "session"))))
                          found)
                    found))))))

(define (unshown)
  "The sessions that work or ask and that no chat shows, subagents aside."
  (filter (lambda (s) (and (not (session-chat? s)) (not (session-parent-id s)) (session-goes-on? s))) (%all)))

;;; Chats

(define (%add-chat! s)
  (unless (memq s %chats)
    (%chat-set! s #t)
    (%opened-set! s (%now))
    (set! %chats (append %chats (list s)))
    (%save!)
    (listed)))

(define (show! s)
  "Makes the session S one that a chat shows, a subagent's too."
  (unless (session-parent-id s) (%not-closing! s))
  (%add-chat! s)
  (when (and %connection (session-created? s)) (%watch! s))
  (%load-slash-commands! (session-folder s))
  s)

(define (start folder)
  "A new session in FOLDER, which Chai gets with its first message. Returns at once, and connects."
  (let ([s (%session! (%id) folder "" #f)])
    (connect!)
    (show! s)))

(define (open id folder title)
  "The session ID in FOLDER as a chat."
  (let ([s (%session! id folder title #t)])
    (%created-set! s #t)
    (connect!)
    (show! s)))

;;; Closing

;; What begins below a closed chat within a short while was beginning as it
;; was closed; later the user may be at work there himself.
(define %closed '())

(define %seconds-closing 30)

(define (%closing? s)
  (let up ([s s])
    (and s
         (or (let ([c (assoc (session-id s) %closed)]) (and c (< (time-second (%now)) (cdr c))))
             (up (session-parent s))))))

;; The user takes it up again, itself or something below it.
(define (%not-closing! s)
  (let up ([s s])
    (when s
      (set! %closed (remp (lambda (c) (string=? (car c) (session-id s))) %closed))
      (when (member (session-id s) (%to-stop)) (saved:set! %to-stop (remove (session-id s) (%to-stop))))
      (up (session-parent s)))))

;; The state known here may be behind, and a stop has to name the turn. A
;; session that has a message and no turn yet is held by a stop between turns.
(define (%stop-all! s)
  (%request! (list (cons "do" "state") (cons "session" (session-id s))) #f
    (lambda (m)
      (when m
        (when (member (session-id s) (%to-stop)) (saved:set! %to-stop (remove (session-id s) (%to-stop))))
        (unless (chai/records:ref m "error")
          (when (or (chai/records:ref m "turn") (chai/records:ref m "moving") (not (equal? (chai/records:ref m "step") "rest")))
            (%request! (list (cons "do" "stop") (cons "session" (session-id s)) (cons "id" (%id))
                             (cons "turn" (or (chai/records:ref m "turn") 'null)))
              #t (lambda (m) (void))))
          (for-each
            (lambda (call)
              (%request! (list (cons "do" "stop-call") (cons "session" (session-id s)) (cons "call" call)) #f (lambda (m) (void))))
            (chai/records:elements (chai/records:ref m "background")))))))
  (for-each %stop-all! (session-children s)))

(define (%stop-closed!)
  (for-each (lambda (id) (let ([s (session id)]) (if s (%stop-all! s) (saved:set! %to-stop (remove id (%to-stop))))))
            (%to-stop)))

(define (close! s)
  "Takes the chat of the session S away. That of a subagent is a view of it, and nothing else ends; else what S does is
stopped, and what its subagents do. What Chai cannot have got yet goes back to the draft."
  (%chat-set! s #f)
  (set! %chats (remq s %chats))
  (for-each (lambda (e) (given-back s (entry-held e) #f)) (take-unsent! s))
  (unless (or (session-parent-id s) (session-gone? s))
    (when (or (session-created? s) (pair? (session-outbox s)))
      (set! %closed (cons (cons (session-id s) (+ (time-second (%now)) %seconds-closing)) %closed))
      (saved:set! %to-stop (cons (session-id s) (remove (session-id s) (%to-stop))))
      (cond
        ;; A subagent that is beginning is in the list only in a moment.
        [(%ready?)
         (%stop-all! s)
         (refresh-list!)
         (for-each (lambda (seconds) (timers:run-after seconds (lambda () (refresh-list!)))) '(1 3))]
        [else (connect!)])))
  (%save!)
  (listed))

;;; What is said to a session

;; The outbox sends itself: in its order, on every connection, until Chai has
;; answered each id. A task that sends only waits to hear of it.

(define %in-flight (make-hashtable string-hash string=?))

(define %creating (make-hashtable string-hash string=?))

(define %waiters (make-hashtable string-hash string=?))

(define (%settle! id outcome)
  (let ([resume (hashtable-ref %waiters id #f)])
    (and resume
         (begin
           (hashtable-delete! %waiters id)
           (resume (lambda () outcome))
           #t))))

(define (%entry s id) (find (lambda (e) (string=? (entry-id e) id)) (session-outbox s)))

(define (%take-from-outbox! s id)
  (when (%entry s id)
    (%outbox-set! s (remp (lambda (e) (string=? (entry-id e) id)) (session-outbox s)))
    (%save!)
    (session-changed s)))

(define (%give-back! s id why)
  (let ([e (%entry s id)])
    (when e
      (%take-from-outbox! s id)
      (unless (%settle! id (cons 'refused why))
        (given-back s (entry-held e) why)))))

(define %no-model "no model is set; choose one with C-c C-m, or set models:model in Chai's init.ss")

(define (%about-new s)
  (append (list (cons "folder" (session-folder s)) (cons "title" (session-title s)))
          (if (%tools s) (list (cons "tools" (list->vector (%tools s)))) '())))

(define (hold-to! s tools)
  "Lets the session S, which Chai does not have yet, use only TOOLS, a list of their names."
  (when (session-created? s) (assertion-violation 'chai/client:hold-to! "Chai has the session already" (session-id s)))
  (%tools-set! s tools)
  (%save!))

;; A vendor may list none of its models, and Chai then asks it for any.
(define (%vendor-listed? model)
  (define (vendor name)
    (let loop ([i 0]) (cond [(fx= i (string-length name)) name] [(char=? (string-ref name i) #\/) (substring name 0 i)] [else (loop (fx+ i 1))])))
  (exists (lambda (m) (string=? (vendor (chai/records:ref m "model")) (vendor model))) %models))

(define (begin! s model effort)
  "Pauses until Chai has the new session S, set to MODEL and EFFORT, each #f for its own. Raises where there is no such model or effort."
  (ready!)
  (load-models!)
  (let* ([asked (or model %default-model (%refuse "~a" %no-model))] [entry (find (lambda (m) (equal? (chai/records:ref m "model") asked)) %models)])
    (when (and model (not entry) (%vendor-listed? model)) (%refuse "Chai has no model ~a" model))
    (when effort
      (let ([efforts (chai/records:elements (chai/records:ref entry "efforts"))])
        (unless (member effort efforts)
          (%refuse "~a has no effort ~a; it has ~a" asked effort (if (null? efforts) "none" (format "~{~a~^, ~}" efforts)))))))
  (%call! (list (cons "do" "create") (cons "session" (session-id s)) (cons "about" (%about-new s))) #f)
  (%created-set! s #t)
  (%model-set! s model)
  (%effort-set! s effort)
  (%save!)
  (when (or model effort)
    (%call! (%object (cons "do" "set") (cons "session" (session-id s)) (cons "id" (%id)) (%field "model" model) (%field "effort" effort)) #f))
  (%watch! s))

(define (%create! s)
  (unless (or (session-created? s) (hashtable-ref %creating (session-id s) #f))
    (hashtable-set! %creating (session-id s) #t)
    (%request! (list (cons "do" "create") (cons "session" (session-id s))
                     (cons "about" (%about-new s)))
      #f
      (lambda (m)
        (cond
          [(not m) (void)]
          [(chai/records:ref m "error")
           (for-each (lambda (e) (%give-back! s (entry-id e) (chai/records:ref m "error"))) (session-outbox s))]
          [else (%created-set! s #t) (%save!)])))
    (when (or (%chosen-model s) (%chosen-effort s)) (%set! s (%chosen-model s) (%chosen-effort s)))))

(define (%send-entry! s e)
  (define id (entry-id e))
  (%create! s)
  (%watch! s)
  (unless (%entry-sent? e)
    (%outbox-set! s
      (map (lambda (x) (if (eq? x e) (list id (entry-text e) (%entry-after? e) (entry-images e) #t (entry-held e)) x))
        (session-outbox s)))
    ;; Saved before it is written, as a Tuna that ends now must not take it
    ;; for one that Chai cannot have.
    (%save!))
  (hashtable-set! %in-flight id #t)
  (%request! (%object (cons "do" "send") (cons "session" (session-id s)) (cons "id" id) (cons "text" (entry-text e))
               (and (%entry-after? e) (cons "when" "after"))
               (and (pair? (entry-images e))
                    (cons "images"
                      (list->vector (map (lambda (i) (list (cons "type" (car i)) (cons "data" (cdr i)))) (entry-images e))))))
    #f
    (lambda (m)
      (cond
        ;; Sent again on the next connection.
        [(not m) (void)]
        [(chai/records:ref m "error") (%give-back! s id (chai/records:ref m "error"))]
        [else
         ;; It stays in the outbox until its record is here.
         (when (chai/records:log-has-key? (session-log s) (string-append "client:" id))
           (%take-from-outbox! s id))
         (%settle! id 'ok)
         (refresh-state! s)]))))

(define (%flush!)
  (when (%ready?)
    (for-each
      (lambda (s)
        (for-each
          (lambda (e)
            (let ([id (entry-id e)])
              (cond
                [(or (hashtable-contains? %in-flight id) (not (%entry s id))) (void)]
                [(and (not (%entry-sent? e)) %models-loaded? (not (model-of s))) (%give-back! s id %no-model)]
                [else (%send-entry! s e)])))
          (session-outbox s)))
      (filter (lambda (s) (and (pair? (session-outbox s)) (not (session-gone? s)))) (%all)))))

(define (take-unsent! s)
  "Takes out of the outbox of S what Chai cannot have got, and gives it."
  (let ([unsent (remp %entry-sent? (session-outbox s))])
    (for-each
      (lambda (e)
        (%take-from-outbox! s (entry-id e))
        (%settle! (entry-id e) 'ok))
      unsent)
    unsent))

(define (send! s text after? images held)
  "Puts a message into the inbox of the session S, which Chai gets once however often it takes. AFTER? keeps it until the
turn that goes on has ended; IMAGES are (type . base64); HELD is plain data that comes back with a message that does not
go. Returns once Chai has it or it is left in the outbox, and raises when it does not go, which leaves it to the caller."
  (when (session-gone? s) (%refuse "Chai no longer has this session"))
  (when (and (%ready?) %models-loaded? (not (model-of s))) (%refuse %no-model))
  (%not-closing! s)
  (when (and (not (session-created? s)) (null? (session-outbox s))) (%title-set! s (title-of text)))
  (let ([id (%id)])
    (%outbox-set! s (append (session-outbox s) (list (list id text after? images #f held))))
    (%save!)
    (session-changed s)
    (let ([outcome
           (guard (c [(cancelled? c)
                      (hashtable-delete! %waiters id)
                      (let ([e (%entry s id)])
                        (when (and e (not (%entry-sent? e)))
                          (%take-from-outbox! s id)
                          (given-back s held #f)))
                      (raise c)])
             (suspend
               (lambda (resume)
                 (hashtable-set! %waiters id resume)
                 (if (%ready?) (%flush!) (connect!)))))])
      (cond
        [(pair? outcome) (%refuse "~a" (cdr outcome))]
        [(eq? outcome 'unreachable)
         (let ([e (%entry s id)])
           (when (and e (not (%entry-sent? e)))
             (%take-from-outbox! s id)
             (%refuse "~a" (if %trouble (cdr %trouble) "Chai is not there"))))]))))

(define (take-back! s message)
  "Takes the message of the send MESSAGE out of the inbox of the session S. Gives its text and pictures' files, or #f
when a turn has it already."
  (ready!)
  (let* ([id (%id)]
         [answer (%call! (list (cons "do" "take-back") (cons "session" (session-id s)) (cons "id" id) (cons "message" message)) #t)])
    (refresh-state! s)
    ;; Until its record is here the message is still listed as waiting.
    (unless (chai/records:ref answer "taken")
      (let wait ()
        (unless (or (not %connection) (chai/records:log-has-key? (session-log s) (string-append "client:" id)))
          (timers:sleep 1/50)
          (wait))))
    (and (not (chai/records:ref answer "taken"))
         (cons (chai/records:ref answer "text") (map (lambda (i) (chai/records:ref i "file")) (chai/records:elements (chai/records:ref answer "images")))))))

(define (name! s title)
  "Names the session S."
  (%title-set! s title)
  (%save!)
  (when (session-created? s)
    (ready!)
    (%call! (list (cons "do" "name") (cons "session" (session-id s)) (cons "id" (%id)) (cons "title" title)) #t)))

(define (output! s call from)
  "What the command CALL of the session S has written from the byte FROM on: the text, where to ask next, and whether
there will be no more."
  (let ([answer (%call! (list (cons "do" "output") (cons "session" (session-id s)) (cons "call" call) (cons "from" from)) #f)])
    (values (or (chai/records:ref answer "text") "") (chai/records:ref answer "to") (and (chai/records:ref answer "done") #t))))

(define (stop! s)
  "Ends the turn of the session S, if one goes on, or the move that waits for its summary. Gives the ids of the sends
whose messages wait for the user since."
  (cond
    [(not (or (session-created? s) (pair? (session-outbox s)))) '()]
    [else
     (ready!)
     (let* ([state (%call! (list (cons "do" "state") (cons "session" (session-id s))) #f)]
            [answer (%call! (list (cons "do" "stop") (cons "session" (session-id s)) (cons "id" (%id)) (cons "turn" (or (chai/records:ref state "turn") 'null))) #t)])
       (refresh-state! s)
       (chai/records:elements (chai/records:ref answer "waiting")))]))

(define (stop-call! s call)
  (ready!)
  (%call! (list (cons "do" "stop-call") (cons "session" (session-id s)) (cons "call" call)) #f)
  (refresh-state! s))

(define (answer! s n text)
  "Answers the question that is record N of the session S."
  (ready!)
  (%call! (list (cons "do" "answer") (cons "session" (session-id s)) (cons "question" n) (cons "text" text)) #f)
  (refresh-state! s))

(define (%messages answer)
  (map (lambda (text images) (cons text (map (lambda (i) (chai/records:ref i "file")) (chai/records:elements images))))
       (chai/records:elements (chai/records:ref answer "messages"))
       (chai/records:elements (chai/records:ref answer "images"))))

(define (move! s from to summary)
  "Moves the session S from the end FROM to record TO, with a summary of the branch left when SUMMARY is #t or what it is
to keep. Returns once the session is there, and raises when it stays. Gives the user's messages that were sent with the
one TO names, each a pair of its text and its pictures' files."
  (ready!)
  (let* ([before (chai/records:log-last (session-log s))]
         [answer (%call! (%object (cons "do" "move") (cons "session" (session-id s)) (cons "id" (%id)) (cons "from" from) (cons "to" to)
                           (and summary (cons "summary" #t)) (and (string? summary) (cons "instructions" summary)))
                   #t)])
    (refresh-state! s)
    (when (chai/records:ref answer "summarising")
      (let wait ()
        (let ([result (chai/records:log-move-result (session-log s) before)])
          (cond
            [(not result) (unless %connection (%refuse "Chai is not there")) (timers:sleep 1/20) (wait)]
            [(string? result) (%refuse "~a" result)]))))
    (%messages answer)))

(define (label! s n text)
  (ready!)
  (%call! (%object (cons "do" "label") (cons "session" (session-id s)) (cons "id" (%id)) (cons "on" n) (%field "text" text)) #t))

(define (fork! s at)
  "A copy of the session S up to record AT, which no chat shows yet, and the user's messages that AT was sent with, as
move! gives them."
  (ready!)
  (let* ([new (%id)]
         [answer (%call! (list (cons "do" "fork") (cons "session" (session-id s)) (cons "at" at) (cons "new" new)) #f)]
         [copy (%session! new (session-folder s) (session-title s) #t)])
    (values copy (%messages answer))))

(define (make-room! s words)
  (ready!)
  (%call! (list (cons "do" "make-room") (cons "session" (session-id s)) (cons "id" (%id)) (cons "words" (or words ""))) #t)
  (refresh-state! s))

(define (%set! s model effort)
  (%request! (%object (cons "do" "set") (cons "session" (session-id s)) (cons "id" (%id)) (%field "model" model) (%field "effort" effort))
    #t
    (lambda (m)
      (when (and m (chai/records:ref m "error")) (not-set s (chai/records:ref m "error")))
      (refresh-state! s))))

(define (%known-to-chai? s)
  (or (session-created? s) (hashtable-ref %creating (session-id s) #f)))

(define (set-model! s model)
  (%model-set! s model)
  (%save!)
  (when (%known-to-chai? s) (ready!) (%set! s model #f))
  (session-changed s))

(define (set-effort! s effort)
  "EFFORT of \"\" takes a choice back."
  (%effort-set! s (if (string=? effort "") #f effort))
  (%save!)
  (when (%known-to-chai? s) (ready!) (%set! s #f effort))
  (session-changed s))

(define (model-of s)
  "The model the session S asks with, as PROVIDER/ID, or #f."
  (or (chai/records:ref (session-state s) "model") (%chosen-model s) %default-model))

(define (effort-of s)
  (or (chai/records:ref (session-state s) "effort") (%chosen-effort s)))

(define (restart!)
  "Restarts Chai once the replies that come in are over."
  (ready!)
  (%request! '(("do" . "restart")) #f (lambda (m) (void))))

;;; At load

(for-each
  (lambda (e)
    (let ([s (%session! (vector-ref e 0) (vector-ref e 1) (vector-ref e 2) (vector-ref e 3))])
      (%model-set! s (vector-ref e 4))
      (%effort-set! s (vector-ref e 5))
      (%parent-set! s (vector-ref e 6))
      (%outbox-set! s (vector-ref e 7))
      (%tools-set! s (cond [(assoc (vector-ref e 0) (%held-to)) => cdr] [else #f]))
      (unless (member (vector-ref e 0) (%closed-unsent))
        (%chat-set! s #t)
        (set! %chats (append %chats (list s))))))
  (%kept))

;; A subagent's chat whose agent has none still is a subagent's.
(for-each
  (lambda (s)
    (let ([parent (session-parent-id s)])
      (when (and parent (not (session parent)))
        (%session! parent (session-folder s) "" #t))))
  (%all))

;; Nothing tells of a session that begins or ends work and is not watched.
(timers:run-after 10 (lambda () (refresh-list!)) 10)

(when (or (pair? %chats) (exists (lambda (s) (pair? (session-outbox s))) (%all)) (pair? (%to-stop)))
  (connect!))

(on-exit
  (lambda ()
    (when %connection (%close! %connection))))
