#!tuna
(plugin (database editor))
(import (buffers) (views) (layout) (files) (modes) (hooks) (options) (saved) (ask) (commands) (timers) (scratch) (sql)
        (database driver) (database transaction) (database commitment) (database definitions) (database connections) (database session) (database connecting) (database look))

(define %self (current-owner))

(hooks:define-hook changed
  "Called with a SQL buffer's editor after its connection was chosen or lost, or its transaction began or ended.")

(hooks:define-hook ending
  "Called with an editor when the connection its transaction was open on is gone, or what was set on it.")

(hooks:define-hook settled
  "Called with an editor and a transaction that was lost as it was committed, once the server has said whether it was.")

;; A SQL buffer tied to a connection. subject is a pair of a connection's
;; name and one of its server's databases, or #f for its own. session is
;; the buffer's own, made as the first statement is run. transaction is the
;; open one, or #f, and idle-since when its last statement ended. held? is
;; whether the session may hold something that a new one would lack, and
;; settings what was sent for it: a list of vectors of a statement, the
;; transaction it was in, or #f, its text, or #f where it is not named, and
;; whether what it set is nothing the server lists. noted counts the
;; statements that may have set something. link is the session's connection
;; that these are on. loss is what was lost with it, until the user goes on.
;; era is replaced with each loss and change of
;; connection, so that what was sent before is not run after. watch is the
;; timer that counts the transaction's last minutes down, or #f, and asking
;; the tasks that wait for the user's answer about it.
(define-record-type (%editor %make-editor editor?)
  (sealed #t)
  (fields (immutable buffer editor-buffer) (mutable subject editor-subject %set-subject!) (mutable connection) (mutable session)
          (mutable transaction) (mutable idle-since) (mutable held?) (mutable settings) (mutable noted) (mutable link) (mutable loss) (mutable era) (mutable watch) (mutable asking)))

;; transaction is what was open, or #f; settings the SQL that set what is
;; gone, as far as it is known; and why a condition, or #f where the user
;; ended the connection.
(define-record-type (%loss %make-loss loss?)
  (sealed #t)
  (fields (immutable transaction loss-transaction) (immutable settings loss-settings) (immutable why loss-why) (immutable at loss-at)))

(define (loss-asked l) (let ([t (loss-transaction l)]) (and t (transaction-asked t))))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %editor) (lambda (e port write) (fprintf port "#<database editor ~a>" (buffers:name (editor-buffer e)))))
    (values)))

(define %editors (make-ephemeron-eq-hashtable))
(define (of b) (and b (eq-hashtable-ref %editors b #f)))
(define (in view) (and view (of (views:buffer view))))
(define (all) (filter values (map of (buffers:all))))

(define (open-transaction e) (%editor-transaction e))

(define (transaction e) (let ([t (%editor-transaction e)]) (and t (transaction-state t))))
(define (undoable? e) (let ([t (%editor-transaction e)]) (and t (transaction-undoable t) #t)))
(define (savepoints e) (let ([t (%editor-transaction e)]) (if t (transaction-savepoints t) '())))
(define (idle-since e) (%editor-idle-since e))
(define (loss e) (%editor-loss e))
(define (era e) (%editor-era e))

(define (name e) (database/connecting:subject-text (editor-subject e)))
(define (definition e) (database/definitions:named (car (editor-subject e))))
(define (subject-kind subject) (let ([d (database/definitions:named (car subject))]) (if d (database/definitions:kind d) 'postgres)))
(define (kind e) (subject-kind (editor-subject e)))
(define (production? e) (let ([d (definition e)]) (and d (eq? 'production (database/definitions:environment d)))))

(define (connection e) (database/connecting:open-of (editor-subject e)))

(define (read-only? e) (let ([c (connection e)]) (if c (database/connections:read-only? c) (production? e))))

;;; Which connection a buffer has

(define (%tie? v)
  (and (list? v) (= (length v) 3) (string? (car v)) (string? (cadr v)) (or (not (caddr v)) (string? (caddr v)))))

;; Lists of what names a buffer, its connection's name and a database. A
;; file is named by its path, and any other by its own name.
(saved:define-saved %ties '() (lambda (v) (and (list? v) (for-all %tie? v))))

(define %most-ties 1000)

(define (%key b) (or (files:path b) (string-append "buffer " (buffers:name b))))

(define (%keep-tie! b subject)
  (let* ([key (%key b)] [others (remp (lambda (t) (string=? key (car t))) (%ties))] [others (if (fx>= (length others) %most-ties) (list-head others (fx- %most-ties 1)) others)])
    (saved:set! %ties (cons (list key (car subject) (cdr subject)) others))))

(define (%set-dialect! e)
  (buffers:with-buffer (editor-buffer e) (options:set-local! sql:dialect (if (eq? 'sqlite (kind e)) 'sqlite 'postgres))))

(define (%new-era) (list 'era))

(define (%new-editor! b subject)
  (let ([e (%make-editor b subject #f #f #f #f #f '() 0 #f #f (%new-era) #f '())])
    (eq-hashtable-set! %editors b e)
    (call-as-owner %self (lambda () (%set-dialect! e)))
    e))

;; A buffer that had a connection has it again as it is opened; nothing
;; connects by that.
(define (adopt! b)
  (unless (of b)
    (let ([tie (assoc (%key b) (%ties))])
      (when (and tie (database/definitions:named (cadr tie))) (%new-editor! b (cons (cadr tie) (caddr tie)))))))

(hooks:define-hook killed "Called with the editor of a SQL buffer that was killed, whose session is closing.")

(hooks:define-hook leave-queries
  "Called with an editor whose session is about to end, and with words for what ends it; an entry returns #f to keep it.")

;; #f when the user kept the one it had.
(define (tie! b subject)
  (let ([e (of b)])
    (cond
      [(not e) (let ([e (%new-editor! b subject)]) (%keep-tie! b subject) (changed e) e)]
      [(equal? subject (editor-subject e)) (%keep-tie! b subject) e]
      [(for-all (lambda (entry) (entry e "Turn to another connection")) (hooks:entries leave-queries))
       (leave-session! e)
       (%set-subject! e subject)
       (%editor-loss-set! e #f)
       (%set-dialect! e)
       (%keep-tie! b subject)
       (changed e)
       e]
      [else #f])))

(define (%choices current)
  (let ([own (map (lambda (d) (cons (database/definitions:name d) #f)) (database/definitions:all))]
        [others (filter cdr (map (lambda (c) (cons (database/definitions:name (database/connections:definition c)) (database/connections:database c))) (database/connections:all)))])
    (let-values ([(first rest) (partition (lambda (subject) (equal? subject current)) (append own others))])
      (map (lambda (subject)
             (let ([d (database/definitions:named (car subject))])
               (vector (database/connecting:subject-text subject) subject
                 (string-append (database/look:host-text d) (let ([e (database/definitions:environment d)]) (if e (format "  ~a" e) "")) (if (equal? subject current) "  this buffer's" "")))))
           (append first rest)))))

(define (%ask-subject b)
  (when (null? (database/definitions:all)) (error 'database "There is no connection yet. M-x database:add-connection adds one"))
  (let ([e (of b)]) (ask:choice (format "Connection of ~a: " (buffers:name b)) (%choices (and e (editor-subject e))))))

(define (need! b)
  (or (of b) (tie! b (%ask-subject b))))

(define (need-sql! who b)
  (unless (memq sql:mode (modes:ancestry (modes:major-mode b))) (error who "This is not a SQL buffer")))

;; What cut the buffer's session off likely cut the others.
(define (connect-again! e)
  (when (and (connection e) (or (loss e) (%lost? e))) (database/connections:reopen! (connection e)))
  (database/connecting:look-up! (editor-subject e) #f (lambda (link tell) (void)))
  (let ([l (loss e)])
    (when (and l (unsettled? l)) (%ask-what-became! e (editor-subject e) (loss-transaction l)))
    (cond
      [(and l (unsettled? l)) (ask:message "The server is still ending the transaction. C-c C-i asks again")]
      [else
       (%editor-loss-set! e #f)
       (changed e)
       (ask:message
         (string-append
           (case (and l (unanswered? l) (transaction-state (loss-transaction l))) [(committed) "The transaction was committed. "] [(undone) "The transaction was not committed. "] [else ""])
           (format "~a runs on ~a" (buffers:name (editor-buffer e)) (name e))))])))

(commands:define-command (choose-connection [again? (not (commands:prefix-argument))])
  "Chooses the connection the buffer's statements run on, and connects to it. Where that was lost it connects again, but with C-u."
  (let ([b (buffers:current)])
    (need-sql! 'database/editor:choose-connection b)
    (let ([e (of b)])
      (if (and e again? (or (loss e) (%lost? e)))
          (connect-again! e)
          (let ([e (tie! b (%ask-subject b))]) (when e (connect-again! e)))))))

;;; Its session

(define (%lost? e) (let ([s (%editor-session e)]) (and s (eq? 'lost (database/session:state s)))))

(define (connected? e)
  (let ([s (%editor-session e)]) (and s (memq (database/session:state s) '(ready busy)) #t)))

(define (%holds? e) (or (%editor-transaction e) (%editor-held? e)))

;; Whether the session's connection has ended, though nobody may have been
;; told yet.
(define (%gone? e)
  (let ([s (%editor-session e)])
    (and s
         (or (memq (database/session:state s) '(lost closed))
             (not (eq? (%editor-connection e) (connection e)))))))

(define (%look! e)
  (let ([s (%editor-session e)])
    (when (and s (eq? 'idle (database/session:why s))) (%editor-held?-set! e #f) (%editor-settings-set! e '()))
    (when (and (%holds? e) (%gone? e)) (%lose! e))))

;; The session that a statement of this era goes to. Everything the user
;; sends reaches the server by it, so that the rest of a lost transaction
;; never runs alone, whichever way it was sent.
(define (session! e at)
  (cond [(why-not e at) => (lambda (text) (error 'database text))])
  (let* ([c (database/connecting:connect! (editor-subject e))] [s (%editor-session e)])
    (cond
      [(and s (eq? c (%editor-connection e)) (memq s (database/connections:sessions c)))
       (when (%lost? e) (database/session:reopen! s))
       s]
      [else
       (let ([s (database/connections:add-session! c)])
         (%editor-connection-set! e c)
         (%editor-session-set! e s)
         s)])))

(define (session e) (%editor-session e))

;; The link that what is sent next belongs to, or #f where any will do.
(define (link e) (and (%holds? e) (%editor-link e)))

;; Why nothing sent in an era is run, in words, or #f where it is.
(define (why-not e at)
  (%look! e)
  (cond
    [(not (buffers:live? (editor-buffer e))) "The buffer was killed"]
    [(loss e) => (lambda (l) (string-append (loss-text e l) " " (%loss-advice l)))]
    [(not (eq? at (era e))) "The buffer’s connection was lost or changed since this was sent"]
    [else #f]))

(define (unsettled? l) (let ([t (loss-transaction l)]) (and t (eq? 'unsure (transaction-state t)))))
;; Whether its transaction was lost as it was committed.
(define (unanswered? l) (let ([t (loss-transaction l)]) (and t (transaction-commit t) (attempt-sent? (transaction-commit t)))))

(define (loss-text e l)
  (let ([t (loss-transaction l)] [settings (loss-settings l)])
    (cond
      [(not t)
       (string-append (if (connected? e) "Connected anew" "The connection was lost") ": what was set is gone"
         (if (null? settings) "" (format " (~a)" (database/connecting:join-with-and settings))) ".")]
      [(unsettled? l) (format "It is not known yet whether the transaction on ~a was committed." (name e))]
      [(unanswered? l)
       (case (transaction-state t)
         [(committed) (format "The connection to ~a was lost after the transaction was committed." (name e))]
         [(undone) (format "The connection to ~a was lost before the transaction was committed." (name e))]
         [else (format "Whether the transaction on ~a was committed cannot be told." (name e))])]
      [else (format "The transaction on ~a ~a with its connection." (name e) (if (loss-why l) "was lost" "ended"))])))

(define (%loss-advice l)
  (let ([t (loss-transaction l)])
    (cond
      [(not t) "C-c C-i goes on"]
      [(unsettled? l) "C-c C-i asks the server"]
      [(eq? 'undone (transaction-state t)) "C-c C-i connects again; then run it from its beginning"]
      [else "C-c C-i connects again"])))

(define (leave-session! e)
  (let ([s (%editor-session e)] [c (%editor-connection e)] [t (%editor-transaction e)])
    (when t (transaction-lose! t #f))
    (%editor-session-set! e #f)
    (%editor-connection-set! e #f)
    (%forget-held! e)
    (when (and s (memq s (database/connections:sessions c))) (database/connections:close-session! c s))))

(define (%forget-held! e)
  (%editor-era-set! e (%new-era))
  (%editor-transaction-set! e #f)
  (%editor-idle-since-set! e #f)
  (%editor-held?-set! e #f)
  (%editor-settings-set! e '())
  (%editor-link-set! e #f)
  (%watch! e))

(define (%lose! e)
  (let* ([s (%editor-session e)] [t (%editor-transaction e)] [why (and (eq? 'lost (database/session:state s)) (database/session:why s))])
    (when t (transaction-lose! t (and why #t)))
    (let ([l (%make-loss t (%settings-left e) why (current-time 'time-utc))])
      (%forget-held! e)
      (%editor-loss-set! e l)
      (ending e)
      (changed e)
      (cond
        [(unsettled? l) (%ask-about-loss! e l)]
        ;; Nothing is run on it before the user has read what is gone.
        [(and why (not t)) (database/session:reopen! s) (%greet! s)]))))

;;; What a statement leaves behind

;; Takes what the database answered to a statement. on is the link it ran
;; on, and the others are transaction-after's. Returns the transaction it
;; was in, or #f.
(define (note-answer! e on statement part done? tag state undoable?)
  (let* ([had (%editor-transaction e)] [was (transaction e)] [now (transaction-after had statement part done? tag state undoable?)])
    (%editor-transaction-set! e now)
    (%editor-idle-since-set! e (and now (current-time 'time-utc)))
    (when now (%editor-link-set! e on))
    (when now (transaction-commit-set! now #f))
    (%watch! e)
    (unless (and (eq? had now) (eq? was (transaction e))) (changed e))
    (and (not part) (or had now))))

;; A statement that the user would not have run leaves the transaction as
;; it was.
(define (note-refusal! e)
  (when (%editor-transaction e)
    (%editor-idle-since-set! e (current-time 'time-utc))
    (%watch! e)))

;; Returns the statement that was undone alone.
(define (note-undone! e state)
  (let* ([t (%editor-transaction e)] [s (transaction-take-back! t)])
    (transaction-state-set! t state)
    (%editor-idle-since-set! e (current-time 'time-utc))
    (%watch! e)
    (changed e)
    s))

;; For the COMMIT that is about to be sent.
(define (note-commit! e)
  (let ([t (%editor-transaction e)] [attempt (make-attempt)])
    (when t (transaction-commit-set! t attempt))
    attempt))

;; A statement that was not a plain read has run on link on, or may have,
;; where that is #f. text names it where its words say what it set, and
;; unlisted? tells that the server cannot say whether it left something.
;; In SQLite only those two leave anything.
(define (note-run! e on statement text unlisted?)
  (let ([s (%editor-session e)]) (when s (database/session:keep! s)))
  (when (or text unlisted? (eq? 'postgres (kind e)))
    (%editor-noted-set! e (fx+ (%editor-noted e) 1))
    (%editor-held?-set! e #t)
    (when on (%editor-link-set! e on)))
  (when (or text unlisted?)
    (let ([t (%editor-transaction e)])
      (%editor-settings-set! e
        (append
          (remp (lambda (s) (and text (equal? text (vector-ref s 2)) (eq? t (vector-ref s 1)))) (%editor-settings e))
          (list (vector statement t text unlisted?)))))))

;; The same for one whose answer never came. It is lost at once, unless
;; that is said already.
(define (note-lost! e statement text unlisted?)
  (unless (loss e)
    (note-run! e #f statement text unlisted?)
    (%editor-held?-set! e #t)
    (%look! e)))

(define %most-settings 5)

(define (%settings-left e)
  (let* ([named (filter (lambda (s) (let ([t (vector-ref s 1)]) (and (vector-ref s 2) (or (not t) (not (eq? 'undone (transaction-standing t (vector-ref s 0)))))))) (%editor-settings e))]
         [texts (map (lambda (s) (vector-ref s 2)) named)])
    (if (fx> (length texts) %most-settings) (list-tail texts (fx- (length texts) %most-settings)) texts)))

;; Asks the server whether the session holds something, once its statements
;; have been answered: a function can set what no statement names. What it
;; does not list stays noted, and so does everything where it cannot
;; answer. A file cannot be asked.
(define (ask-held! e)
  (let ([s (%editor-session e)] [noted (%editor-noted e)])
    (when (and s (eq? 'postgres (kind e)) (not (%editor-transaction e)) (memq (database/session:state s) '(ready busy)))
      (call-as-owner %self
        (lambda ()
          (database/session:start! s 'held
            (lambda (link tell) (cons link (guard (c [(and (failure? c) (not (eq? 'lost (failure-kind c)))) #t]) (link-holds? link))))
            (lambda (how detail)
              (when (and (eq? how 'returned) (eq? s (%editor-session e)) (not (%editor-transaction e)) (fx= noted (%editor-noted e)))
                (unless (cdar detail)
                  (%editor-settings-set! e
                    (filter (lambda (s) (and (vector-ref s 3) (let ([t (vector-ref s 1)]) (not (and t (eq? 'undone (transaction-standing t (vector-ref s 0))))))))
                      (%editor-settings e))))
                (let ([held? (or (cdar detail) (pair? (%editor-settings e)))])
                  (%editor-held?-set! e held?)
                  (when held? (%editor-link-set! e (caar detail))))))))))))

;;; A transaction whose end nobody heard of

(define %seconds-between-askings 1)
(define %most-askings 30)

;; Raises where the server cannot be asked.
(define (%ask-what-became! e subject t)
  (let* ([commit (transaction-commit t)]
         [ticket (or (and commit (attempt-ticket commit)) (let ([ticket (transaction-ticket t)]) (and (ticket? ticket) ticket)))])
    (transaction-asked-set! t 'asking)
    (changed e)
    (let ([answer (guard (c [#t (transaction-asked-set! t c) (changed e) (raise c)])
                    (if ticket (database/connecting:look-up! subject #f (lambda (link tell) (was-committed link ticket))) 'unknown))])
      (cond
        [(eq? answer 'running) (transaction-asked-set! t 'running)]
        [(eq? 'unsure (transaction-state t)) (transaction-state-set! t answer) (settled e t)])
      (changed e))))

;; Without the user, who can still ask himself.
(define (%ask-soon! e subject t still? times)
  (define (wanted?) (and (still?) (eq? 'unsure (transaction-state t)) (buffers:live? (editor-buffer e))))
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (when (wanted?)
            ;; What went wrong is shown with the results.
            (guard (c [#t (void)]) (restore (lambda () (%ask-what-became! e subject t))))
            (when (and (wanted?) (eq? 'running (transaction-asked t)) (fx< times %most-askings))
              (call-as-owner %self
                (lambda () (timers:run-after %seconds-between-askings (lambda () (when (wanted?) (%ask-soon! e subject t still? (fx+ times 1))))))))))))))

(define (%ask-first! e subject t still?)
  ;; What cut the buffer's session off likely cut the one that asks, which
  ;; nobody has told yet.
  (let ([c (database/connecting:open-of subject)])
    (when c (let ([s (database/connections:lookups c)]) (database/session:reopen! s) (database/session:renew! s))))
  (%ask-soon! e subject t still? 0))

(define (%ask-about-loss! e l)
  (%ask-first! e (editor-subject e) (loss-transaction l) (lambda () (eq? l (loss e)))))

;; For a transaction of a connection that the buffer had left before the
;; answer to its COMMIT was given up.
(define (ask-left! e subject t) (%ask-first! e subject t (lambda () #t)))

;;; Questions about its statements

;; Runs thunk, which asks the user something; the question ends with the
;; buffer.
(define (call-asking e thunk)
  (let ([task (current-task)])
    (dynamic-wind
      (lambda () (unless (memq task (%editor-asking e)) (%editor-asking-set! e (cons task (%editor-asking e)))))
      thunk
      ;; A pause runs the winder too.
      (lambda () (unless (memq (task-state task) '(paused woken)) (%editor-asking-set! e (remq task (%editor-asking e))))))))

(define (%end-questions! e) (for-each (lambda (task) (unless (eq? task (current-task)) (cancel-task task))) (%editor-asking e)))

;;; The end of a transaction that nobody goes on with

;; The seconds until the server ends it, or #f where it does not.
(define (seconds-left e)
  (let ([c (%editor-connection e)] [since (idle-since e)] [s (%editor-session e)])
    (and c since s (transaction e)
         (let ([limit (database/connections:idle-limit c)]) (and limit (max 0 (- limit (database/look:seconds-since since))))))))

;; A server that ended the connection tells it only when it is listened
;; to, which a request does as it begins.
(define (look-now! e)
  (let ([s (%editor-session e)])
    (when (and s (eq? 'ready (database/session:state s))) (%greet! s))))

(define (%greet! s) (database/session:start! s 'look (lambda (link tell) (void)) (lambda (how detail) (void))))

(define last-seconds 120)

(define (%watch! e)
  (when (%editor-watch e) (timers:cancel! (%editor-watch e)) (%editor-watch-set! e #f))
  (let ([left (seconds-left e)])
    (when left
      (%editor-watch-set! e
        (call-as-owner %self
          (lambda ()
            (timers:run-after (max 0 (- left last-seconds))
              (lambda ()
                (%editor-watch-set! e #f)
                (let ([since (idle-since e)])
                  (database/look:tick-while!
                    (lambda ()
                      (let ([left (and (eq? since (idle-since e)) (seconds-left e))])
                        (when (and left (<= left 0)) (look-now! e))
                        (and left #t)))))))))))))

(define (%follow-session! s)
  (let ([e (find (lambda (e) (eq? s (%editor-session e))) (all))])
    (when e
      (%look! e)
      (changed e))))

;;; The buffer of a connection that is no file

(define (scratch-buffer subject)
  (let ([name (format "*sql: ~a*" (database/connecting:subject-text subject))])
    (or (buffers:find name) (scratch:make name sql:mode))))

(commands:define-command (show-buffer)
  "Shows the SQL buffer of the connection used last, or a new one, whose text is kept across restarts."
  (let* ([subject (database/connecting:subject-or-ask)] [b (or (find (lambda (b) (let ([e (of b)]) (and e (equal? subject (editor-subject e))))) (buffers:all)) (scratch-buffer subject))])
    (tie! b subject)
    (layout:switch-to-buffer b)))

(define (%subject view) (let ([e (in view)]) (and e (editor-subject e))))

(define (%path-changed b old new) (let ([e (of b)]) (when e (%keep-tie! b (editor-subject e)))))

(define (rename! old new)
  (define (renamed name) (if (string=? name old) new name))
  (saved:set! %ties (map (lambda (t) (list (car t) (renamed (cadr t)) (caddr t))) (%ties)))
  (for-each (lambda (e) (%set-subject! e (cons (renamed (car (editor-subject e))) (cdr (editor-subject e))))) (all)))

(define (%forget-definitions!)
  (for-each (lambda (e) (unless (definition e) (leave-session! e) (eq-hashtable-delete! %editors (editor-buffer e)))) (all)))

(hooks:add! sql:mode-hook (lambda () (adopt! (buffers:current))))
(hooks:add! files:after-visit (lambda (b) (when (memq sql:mode (modes:ancestry (modes:major-mode b))) (adopt! b))))
(hooks:add! files:visited-path-changed %path-changed)
(hooks:add! database/connecting:subjects %subject)
(hooks:add! database/definitions:changed %forget-definitions!)
(hooks:add! database/session:changed %follow-session!)
(hooks:add! buffers:killed (lambda (b) (let ([e (of b)]) (when e (%end-questions! e) (leave-session! e) (eq-hashtable-delete! %editors b) (killed e)))))
;; Those opened as Tuna started, before this was loaded.
(for-each (lambda (b) (when (memq sql:mode (modes:ancestry (modes:major-mode b))) (adopt! b))) (buffers:all))
