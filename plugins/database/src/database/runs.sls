#!tuna
(plugin (database runs))
(import (buffers) (document) (hooks) (options) (timers) (diagnostics) (sql)
        (only (sql scanner) scan-tokens token-type token-start token-end token-word) (only (sql parameters) statement-parameters sql-parameter-name sql-parameter-start) (only (sql statements) split-statements statement-words) (only (sql completion) query-origins)
        (database shown) (database rows) (database driver) (database transaction) (database commitment) (only (database statement) numbered-text first-word postgres-dialect dialect-name) (database catalogue) (database result-fields)
        (database connections) (database session) (database connecting) (database table) (database look) (database editor) (database names) (database effects))

(define %self (current-owner))

(options:define-option most-rows 20000 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many rows of a statement's result are kept.")
(options:define-option most-bytes 50000000 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many bytes of values are kept of a statement's result, and of all the results shown together.")

(hooks:define-hook changed
  "Called with a run and what of it changed: added or ended with an entry after it in a list, or about.")

(hooks:define-hook statement-ended
  "Called with an entry when its statement has ended, however it did.")

(hooks:define-hook written
  "Called with an editor and the words for what was written, such as \"update\", once others see it.")

(hooks:define-hook defined
  "Called with an editor after a statement created, altered or dropped something.")

;; What one buffer's statements gave, in the order they were sent. at is
;; when the first was. working? is whether its statements are being run.
(define-record-type (%run %make-run run?)
  (sealed #t)
  (fields (immutable editor run-editor) (mutable entries run-entries %set-entries!) (immutable at run-at) (mutable working?)))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %run) (lambda (r port write) (put-string port "#<database run>")))
    (values)))

;; A statement to be run: its SQL, its verb and what it is called in a few
;; words, an anchor before it in the buffer, or #f where the buffer has it
;; not, and its part in a transaction, as statement-part has it. sent is
;; what is sent of it, with values, and to-index takes a place in that to
;; one in the SQL. parameters are pairs of the names of the values and
;; their types, and problem what the server said was wrong with it before
;; it was run, or #f.
(define-record-type (%statement %make-statement statement?)
  (sealed #t)
  (fields (immutable sql statement-sql) (immutable verb statement-verb) (immutable summary statement-summary) (immutable anchor statement-anchor) (immutable part %statement-part)
          (immutable sent statement-sent) (immutable values statement-values) (immutable to-index) (immutable parameters statement-names) (immutable problem statement-problem)))

(define (make-statement sql verb summary anchor dialect)
  (%make-statement sql verb summary anchor (statement-part sql dialect) sql '() (lambda (index) index) '() #f))
(define (statement-with s sent given to-index parameters)
  (%make-statement (statement-sql s) (statement-verb s) (statement-summary s) (statement-anchor s) (%statement-part s) sent given to-index parameters #f))

;; Whether it is a CREATE TABLE AS or its like, whose query has a plan.
(define (makes-table-of-query? s)
  (let ([words (statement-words (statement-sql s) (car (split-statements (statement-sql s) 'postgres)) 'postgres)])
    (and (string=? "create" (statement-verb s)) (member "as" words) (or (member "table" words) (member "materialized" words)) #t)))

;; Whether it is a SELECT INTO, which makes a table and which PREPARE does
;; not take.
(define (selects-into? s)
  (and (string=? "select" (statement-verb s)) (member "into" (statement-words (statement-sql s) (car (split-statements (statement-sql s) 'postgres)) 'postgres)) #t))

(define %longest-text 100)

(define (statement-text s) (%cut (%bare (squeezed (statement-sql s))) %longest-text))

;; Whether it says CASCADE where statement-text leaves that out.
(define (cascades? s)
  (let ([shown (string-downcase (statement-text s))])
    (and (not (%holds? shown "cascade")) (member (statement-verb s) '("drop" "alter" "truncate"))
         (exists (lambda (t) (equal? "cascade" (token-word (statement-sql s) t))) (scan-tokens (statement-sql s) 'postgres)))))

(define (%holds? text part)
  (let ([n (string-length part)]) (let loop ([i 0]) (and (fx<= (fx+ i n) (string-length text)) (or (string=? part (substring text i (fx+ i n))) (loop (fx+ i 1)))))))

(define (%cut text most) (if (fx> (string-length text) most) (string-append (substring text 0 (fx- most 1)) "…") text))
(define (%bare text) (let ([n (string-length text)]) (if (and (fx> n 0) (char=? #\; (string-ref text (fx- n 1)))) (substring text 0 (fx- n 1)) text)))

(define (statement-wrong s sent to-index failure)
  (%make-statement (statement-sql s) (statement-verb s) (statement-summary s) (statement-anchor s) (%statement-part s) sent '() to-index '() failure))

;; A statement that was sent, for the connection the buffer had then and in
;; the editor's era. version is the buffer's as it was. batch is what it
;; was sent with, by which those after one that failed are not run.
;; state is waiting, running, asking while the user is asked whether it may
;; write, done, failed, stopped, lost, or skipped. request is the session's
;; while it runs. transaction is the one it was in, or #f, or for the one
;; that ends a transaction that; and wrote? whether it wrote something, so
;; that what became of it is told by these two. left? is whether one that
;; failed may have left some of its work. total counts the rows it gave,
;; more? tells that it had yet more, not counted, and left-out the bytes of
;; those that were not kept. missed counts the notices left out, and inbox
;; is where they arrive. stopping is when it was asked to stop. place is where point was in its rows.
(define-record-type (%entry %make-entry entry?)
  (sealed #t)
  (fields (immutable run entry-run) (immutable statement entry-statement) (immutable subject entry-subject) (immutable era entry-era) (immutable version) (immutable batch)
          (mutable state entry-state %set-state!) (mutable since entry-since %set-since!) (mutable seconds entry-seconds %set-seconds!) (mutable request)
          (mutable outcome entry-outcome %set-outcome!) (mutable failure entry-failure %set-failure!) (mutable notices entry-notices %set-notices!) (mutable missed entry-missed %set-missed!) (mutable inbox)
          (mutable transaction entry-transaction %set-transaction!) (mutable wrote?) (mutable left? entry-left? %set-left!)
          (mutable table entry-table %set-table!) (mutable total entry-total %set-total!) (mutable more? entry-more? %set-more!) (mutable left-out entry-left-out %set-left-out!)
          (mutable stopping entry-stopping %set-stopping!) (mutable note entry-note %set-note!) (mutable error-place entry-error-place %set-error-place!) (mutable place entry-place set-entry-place!)
          (mutable approved?))
  (protocol
    (lambda (new)
      (lambda (run statement subject era version batch)
        (new run statement subject era version batch 'waiting (current-time 'time-utc) #f #f #f #f '() 0 #f #f #f #f #f 0 #f 0 #f #f #f #f #f)))))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %entry) (lambda (e port write) (fprintf port "#<database statement ~a>" (entry-summary e))))
    (values)))

(define (entry-editor entry) (run-editor (entry-run entry)))
(define (entry-sql entry) (statement-sql (entry-statement entry)))
(define (entry-verb entry) (statement-verb (entry-statement entry)))
(define (entry-summary entry) (statement-summary (entry-statement entry)))

(define (entry-part entry) (%statement-part (entry-statement entry)))
(define (entry-dialect entry) (if (eq? 'sqlite (database/editor:subject-kind (entry-subject entry))) 'sqlite 'postgres))

;; What became of what it wrote: open while others do not see it,
;; committed, undone, prepared, unsure or unknown, or #f where it wrote
;; nothing.
(define (entry-standing entry)
  (let ([t (entry-transaction entry)])
    (and (%entry-wrote? entry) (if t (transaction-standing t entry) 'committed))))

(define (entry-taken-back? entry) (let ([t (entry-transaction entry)]) (and t (transaction-taken-back? t entry))))

(define (%now) (current-time 'time-utc))

(define %latest (make-weak-eq-hashtable))
(define (latest e) (eq-hashtable-ref %latest e #f))
;; Those sent last together, and what was sent while they waited.
(define (newest-entries r)
  (let* ([entries (run-entries r)] [batch (fold-left (lambda (n entry) (if (eq? 'waiting (entry-state entry)) n (fxmax n (%entry-batch entry)))) 0 entries)]) (filter (lambda (entry) (fx= batch (%entry-batch entry))) entries)))

(define (forget-latest! e) (eq-hashtable-delete! %latest e))

(define (working? e) (let ([r (latest e)]) (and r (%run-working? r))))

(define (running e)
  (let ([r (latest e)]) (and r (find (lambda (entry) (eq? 'running (entry-state entry))) (run-entries r)))))

;; What it does is told by its words only for whether the user is asked, as
;; he leaves or runs it again, never for what is run. EXPLAIN with ANALYZE
;; runs what it explains, and a WITH can write on the way to its SELECT.
(define %reading-verbs '("select" "show" "explain" "pragma" "fetch"))
(define (reads-only? entry)
  (let ([verb (entry-verb entry)])
    (and (member verb %reading-verbs)
         (not (cond
                [(string=? verb "explain") (and (%says? entry "analyze" "analyse") (%says-write? entry "create" "execute" "into" "refresh"))]
                [(string=? verb "select") (%says-write? entry "into")]
                [else #f])))))

;; FOR UPDATE and FOR NO KEY UPDATE only lock.
(define (%says-write? entry . others)
  (let next ([words (%every-word entry)] [before #f])
    (and (pair? words)
         (let ([word (car words)])
           (or (member word '("insert" "delete" "merge"))
               (and (string=? word "update") (not (member before '("for" "key"))))
               (member word others)
               (next (cdr words) word))))))

;;; Sending

(define %batch 0)

(define (%run-for! e)
  (let ([r (latest e)])
    (if (and r (or (%run-working? r) (database/editor:transaction e)))
        r
        (let ([r (%make-run e '() (%now) #f)]) (eq-hashtable-set! %latest e r) r))))

;; version is the buffer's as the statements were taken from it, and era the
;; editor's as the user asked for them. Returns the entries.
(define (send! e statements version era)
  (cond [(database/editor:why-not e era) => (lambda (text) (error 'database text))])
  (let* ([r (%run-for! e)] [b (database/editor:editor-buffer e)])
    (diagnostics:clear! %errors b)
    (set! %batch (fx+ %batch 1))
    (let ([entries (map (lambda (s) (%make-entry r s (database/editor:editor-subject e) era version %batch)) statements)])
      (%set-entries! r (append (run-entries r) entries))
      (for-each (lambda (entry) (changed r (list 'added entry))) entries)
      (unless (%run-working? r)
        (%run-working?-set! r #t)
        (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%work! r restore))))))
      entries)))

(define (send-again! entry era) (send! (entry-editor entry) (list (entry-statement entry)) (%entry-version entry) era))

(define (entry-parts entry) (let ([s (entry-statement entry)]) (numbered-text (statement-sent s) (statement-values s))))

(define (entry-range entry)
  (let ([a (statement-anchor (entry-statement entry))] [b (database/editor:editor-buffer (entry-editor entry))])
    (and a (buffers:live? b)
         (let* ([doc (buffers:document b)] [start (buffers:anchor-position a)] [all (document:offset doc (document:length doc) (document:unit characters))]
                [end (sql:buffer-position b (fxmin all (fx+ (sql:buffer-index b start) (string-length (entry-sql entry)))))])
           (and (fx< start end) (cons start end))))))

;; A result's rows, for what comes after it.
(define (let-rows-go! entry) (%set-table! entry #f) (%set-note! entry 'let-go))
(define (entry-let-go? entry) (eq? 'let-go (entry-note entry)))

(define (entry-counted? entry) (let ([o (entry-outcome entry)]) (and o (not (outcome-stopped? o)))))

(define (%waiting r) (find (lambda (entry) (eq? 'waiting (entry-state entry))) (run-entries r)))

(define (%work! r restore)
  (let loop ()
    (let ([entry (%waiting r)])
      (when entry
        (guard (c [#t
                   ;; Nothing the plugin does wrong may leave the buffer waiting.
                   (%end! entry 'failed c)
                   (unless (or (failure? c) (cancelled? c)) (report c))])
          (restore (lambda () (%perform! entry))))
        (loop))))
  (%run-working?-set! r #f)
  (database/editor:ask-held! (run-editor r))
  (changed r 'about))

(define (%skip-rest! entry which?)
  (for-each
    (lambda (other) (when (and (eq? 'waiting (entry-state other)) (which? other)) (%set-state! other 'skipped)))
    (run-entries (entry-run entry))))

(define (%end! entry state failure)
  (%take-notices! entry)
  (unless (entry-seconds entry) (%set-seconds! entry (database/look:seconds-since (entry-since entry))))
  (%set-state! entry state)
  (%set-failure! entry failure)
  (case state
    [(failed) (%skip-rest! entry (lambda (other) (eqv? (%entry-batch other) (%entry-batch entry))))]
    [(stopped lost) (%skip-rest! entry (lambda (other) #t))]
    [else (void)])
  (changed (entry-run entry) (list 'ended entry))
  (statement-ended entry))

(define (skip! entry note)
  (%set-note! entry note)
  (%set-state! entry 'skipped)
  (%skip-rest! entry (lambda (other) (eqv? (%entry-batch other) (%entry-batch entry))))
  (changed (entry-run entry) (list 'ended entry)))

;;; One statement

(define %savepoint "tuna_statement")

;; Rows and notices are handed over this often, since each time they are
;; the screen is drawn.
(define %seconds-between 0.25)

;; What a statement answered: the link it ran on; its outcome, or failure in
;; its place; the seconds it took; the state its transaction is in;
;; whether it can be undone alone; whether it failed and left some of its
;; work; the rows it gave, whether it had more, the bytes of those not
;; kept, its columns and the names of those of their types that were not
;; known.
(define-record-type %answer (sealed #t) (fields link outcome failure seconds state undoable? left? total more? left-out columns types))

;; calls is what read-calls said of the statement, or #f where nobody could
;; ask.
(define (%plain? sql dialect calls) (and (read-shaped? sql dialect) calls (not (cdr calls))))

;; Runs on the session's thread. txn is the transaction that is open as it
;; is sent, or #f. mode is plain, read-only for a connection
;; that nothing is written on, or ask for one where a write is approved
;; first. release? is whether the savepoint of a statement before it still
;; stands, attempt the transaction's where this one commits it, and
;; notices where those that come are put. (tell part) hands over rows, or
;; says that there are notices.
(define (%statement-work parts sql dialect part mode release? txn attempt notices rows-kept bytes-kept)
  (lambda (link tell)
    ;; Where a write is asked about first, each statement has a savepoint
    ;; already, and one that is refused must leave the last one's.
    (define savepoint? (and (not part) (not (eq? mode 'ask)) (eq? 'open (link-transaction link))))
    (define total 0)
    (define size 0)
    (define left-out 0)
    (define more? #f)
    (define columns #f)
    (define waiting #f)
    (define told (current-time 'time-monotonic))
    (define changes (link-changes link))
    (define (hand-over!)
      (let ([rows waiting]) (when rows (set! waiting #f) (set! told (current-time 'time-monotonic)) (tell (cons 'rows rows)))))
    (define (leave-out n bytes)
      (set! total (fx+ total n))
      (set! left-out (+ left-out bytes))
      #t)
    ;; A stop is made by interrupting the statement, so its answer here is
    ;; only whether more rows are wanted.
    (define (receive rows)
      (let* ([n (rows-count rows)] [room (fxmax 0 (fx- rows-kept total))] [taken (if (> size bytes-kept) 0 (fxmin n room (rows-within rows (- bytes-kept size))))])
        (unless columns (set! columns (rows-columns rows)))
        (set! total (fx+ total n))
        (when (or (fx> taken 0) (fx= total 0))
          (let ([kept (if (fx= taken n) rows (rows-select rows 0 taken (iota (vector-length (rows-columns rows)))))])
            (set! size (+ size (rows-size kept)))
            (set! waiting (if waiting (joined waiting kept) kept))
            (when (or (fx= total n) (>= (seconds-from told) %seconds-between)) (hand-over!))))
        (when (fx< taken n)
          (set! more? #t)
          (set! left-out (+ left-out (- (rows-size rows) (if (fx= taken 0) 0 (rows-size (rows-select rows 0 taken (iota (vector-length (rows-columns rows))))))))))
        (cond [(not more?) #t] [(eq? mode 'read-only) #f] [else leave-out])))
    (define (notice n) (when (%add-notice! notices (cons (current-time 'time-utc) n)) (tell '(notices))))
    (define (release!) (link-run link (string-append "release savepoint " %savepoint)))
    ;; Both are asked before the statement runs, since its answer may never
    ;; come: which functions it calls, and what the server knows the
    ;; transaction by that it may write in.
    (define (ask-before!)
      (let* ([names (if (eq? dialect 'postgres) (called-names sql dialect) '())]
             [calls (cond [(null? names) '(#f . #f)]
                          [(eq? 'failed (link-transaction link)) #f]
                          [else (guard (c [(not (%lost? c)) #f]) (link-apart link (lambda () (read-calls link names))))])])
        (%inbox-calls-set! notices calls)
        (when (and txn (eq? dialect 'postgres) (not part) (not (eq? mode 'read-only)) (eq? 'open (link-transaction link))
                   (not (transaction-ticket txn)) (not (%plain? sql dialect calls))
                   ;; SET TRANSACTION is refused once anything was asked, and
                   ;; these write nothing.
                   (not (member (first-word postgres-dialect sql) '("set" "reset" "show" "lock"))))
          (transaction-ticket-set! txn (guard (c [(not (%lost? c)) 'unreadable]) (link-apart link (lambda () (number-transaction link))))))))
    (define (run)
      (when (and release? (equal? '(set) part)) (release!))
      (when attempt
        (when (and (eq? 'postgres (dialect-name (link-dialect link))) (eq? 'commit (car part)))
          (attempt-ticket-set! attempt (guard (c [(not (%lost? c)) #f]) (link-apart link (lambda () (read-ticket link))))))
        (attempt-sent?-set! attempt #t))
      (case mode
        [(read-only) (link-run-read-only link parts receive notice)]
        [(ask) (link-run-unless-writing link parts receive notice)]
        [else (link-run link parts receive notice)]))
    (define (caught thunk) (guard (c [(and (failure? c) (not (%lost? c))) c]) (thunk)))
    (ask-before!)
    (let* ([before (and savepoint? (caught (lambda () (when release? (release!)) (link-run link (string-append "savepoint " %savepoint)))))]
           [start (current-time 'time-monotonic)] [answer (if (failure? before) before (caught run))] [seconds (seconds-from start)] [state (link-transaction link)])
      (hand-over!)
      (make-%answer link (and (outcome? answer) answer) (and (failure? answer) answer) seconds state
        (and savepoint? (not (failure? before)) (not (eq? state 'idle)))
        (and (failure? answer) (not (eqv? changes (link-changes link))))
        total more? left-out columns
        (if (and columns (outcome? answer) (not (eq? state 'failed))) (%types link (unnamed-types columns)) '())))))

(define (%lost? c) (and (failure? c) (eq? 'lost (failure-kind c))))

;; Only names, which the result can do without, a connection that is lost
;; meanwhile included: the statement was answered.
(define (%types link unnamed)
  (if (null? unnamed)
      '()
      (guard (c [(failure? c) '()]) (map cons unnamed (link-apart link (lambda () (read-types link unnamed)))))))

(define (seconds-from start) (let ([d (time-difference (current-time 'time-monotonic) start)]) (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define (joined a b)
  (let ([builder (make-rows-builder (rows-columns a))] [width (vector-length (rows-columns a))])
    (for-each
      (lambda (rows)
        (do ([row 0 (fx+ row 1)]) ((fx= row (rows-count rows))) (do ([i 0 (fx+ i 1)]) ((fx= i width)) (builder-add-cell! builder rows row i))))
      (list a b))
    (builder-rows builder)))

(define (%mode entry c)
  (cond
    [(database/connections:read-only? c) 'read-only]
    [(and (database/editor:production? (entry-editor entry)) (not (%entry-approved? entry))) 'ask]
    [else 'plain]))

(define (%in-buffer e option) (buffers:with-buffer (database/editor:editor-buffer e) (option)))

;; Returns how the request ended, as database/session:start! has it, with
;; the detail and whether the statement's work had begun.
(define (%request! entry session mode attempt)
  (let* ([e (entry-editor entry)] [task (current-task)] [over? #f] [begun? #f] [notices (%make-inbox (make-mutex) '() '() 0 #f #f #f)] [s (entry-statement entry)]
         [work (%statement-work (entry-parts entry) (entry-sql entry) (entry-dialect entry) (%statement-part s) mode (database/editor:undoable? e)
                 (database/editor:open-transaction e) attempt notices (%in-buffer e most-rows) (%in-buffer e most-bytes))])
    (%entry-inbox-set! entry notices)
    (dynamic-wind
      void
      (lambda ()
        (suspend
          (lambda (resume)
            (%entry-request-set! entry
              (database/session:start! session #f
                (lambda (link tell) (set! begun? #t) (work link tell))
                (lambda (how detail) (set! over? #t) (resume (lambda () (values how detail begun?))))
                (lambda (part) (%take-part! entry part))
                (database/editor:link e))))))
      (lambda ()
        (unless (or over? (not (%entry-request entry)) (memq (task-state task) '(paused woken))) (database/session:cancel! (%entry-request entry)))))))

;;; Notices

;; What the session's thread tells of a statement while it runs. Its
;; notices: the first ones and the last, each the last first, and how many
;; there were. told? is whether the main thread knows that it has some to
;; take, and taken when it last took them. calls is what read-calls said.
(define-record-type (%inbox %make-inbox %inbox?) (sealed #t) (fields lock (mutable first) (mutable last) (mutable count) (mutable told?) (mutable taken) (mutable calls)))

(define %most-notices 200)
;; Of each notice's texts, which a server can make as long as it likes.
(define %longest-notice 4000)

;; Returns whether the main thread is to be told.
(define (%add-notice! inbox notice)
  (define n (cons (car notice) (map (lambda (text) (and text (%cut text %longest-notice))) (cdr notice))))
  (with-mutex (%inbox-lock inbox)
    (let ([count (%inbox-count inbox)])
      (%inbox-count-set! inbox (fx+ count 1))
      (if (fx< count %most-notices)
          (%inbox-first-set! inbox (cons n (%inbox-first inbox)))
          (let ([last (cons n (%inbox-last inbox))])
            (%inbox-last-set! inbox (if (fx> (length last) (fx* 2 %most-notices)) (list-head last %most-notices) last))))
      (and (not (%inbox-told? inbox)) (begin (%inbox-told?-set! inbox #t) #t)))))

(define (%take-notices! entry)
  (let ([inbox (%entry-inbox entry)])
    (when inbox
      (let-values ([(first last count)
                    (with-mutex (%inbox-lock inbox)
                      (%inbox-told?-set! inbox #f)
                      (values (%inbox-first inbox) (%inbox-last inbox) (%inbox-count inbox)))])
        (let ([last (if (fx> (length last) %most-notices) (list-head last %most-notices) last)])
          (%set-notices! entry (append (reverse first) (reverse last)))
          (%set-missed! entry (fx- count (length first) (length last))))))))

(define (%take-notices-in-turn! entry)
  (let* ([inbox (%entry-inbox entry)] [left (if (%inbox-taken inbox) (- %seconds-between (seconds-from (%inbox-taken inbox))) 0)])
    (define (take!)
      (when (eq? 'running (entry-state entry))
        (%inbox-taken-set! inbox (current-time 'time-monotonic))
        (%take-notices! entry)
        (changed (entry-run entry) 'about)))
    (if (> left 0) (call-as-owner %self (lambda () (timers:run-after left take!))) (take!))))

(define (%postgres? e) (eq? 'postgres (database/editor:kind e)))

(define (%take-part! entry part)
  (case (car part)
    [(notices) (%take-notices-in-turn! entry)]
    [else
     (let ([rows (cdr part)] [subject (entry-subject entry)] [c (database/connecting:open-of (entry-subject entry))])
       (when (or c (entry-table entry))
         (unless (entry-table entry)
           (%set-table! entry (database/table:make-result (car subject) (cdr subject) c (result-relation (entry-summary entry) rows (eq? 'postgres (entry-dialect entry))))))
         (when (fx> (vector-length (rows-columns rows)) 0) (database/table:add-result-rows! (entry-table entry) rows))
         (changed (entry-run entry) 'about)))]))

(define (%connection e) (or (database/editor:connection e) (error 'database "The connection was closed")))

(define (%begin! entry)
  (%set-state! entry 'running)
  (%set-since! entry (%now))
  (%set-seconds! entry #f)
  (%set-notices! entry '())
  (%set-table! entry #f)
  (database/look:tick-while! (lambda () (eq? 'running (entry-state entry))))
  (changed (entry-run entry) 'about))

(define (%perform! entry)
  (let ([e (entry-editor entry)] [problem (statement-problem (entry-statement entry))])
    (cond
      [(database/editor:why-not e (entry-era entry)) => (lambda (text) (skip! entry (string-append text ".")))]
      [problem (%begin! entry) (%mark-error! entry problem) (%end! entry 'failed problem)]
      [else (%run-entry! e entry)])))

(define (%run-entry! e entry)
  (%begin! entry)
  (let* ([session (database/editor:session! e (entry-era entry))] [mode (%mode entry (%connection e))] [part (entry-part entry)])
    (if (and (not (eq? mode 'plain)) (%runs-program? entry))
        (if (eq? mode 'ask)
            (%approve! entry)
            (%end! entry 'failed (failure-of 'read-only #f "the statement would run a program on the server" #f #f #f)))
        (%send-entry! e entry session mode part))))

;; COPY … TO PROGRAM, which a read-only transaction lets through.
(define (%runs-program? entry) (and (string=? "copy" (entry-verb entry)) (%says? entry "program")))

;; had is kept by the entry for an answer that never comes, or that the
;; buffer no longer waits for.
(define (%send-entry! e entry session mode part)
  (let* ([had (database/editor:open-transaction e)]
         [attempt (and part (memq (car part) '(commit prepare)) (eq? 'open (database/editor:transaction e)) (database/editor:note-commit! e))])
    (%set-transaction! entry had)
    (let-values ([(how detail begun?) (%request! entry session mode attempt)])
      (%entry-request-set! entry #f)
      ;; The buffer may have left the session meanwhile, whose answer this is
      ;; all the same.
      (let ([left? (not (eq? session (database/editor:session e)))])
        (cond
          [(eq? how 'returned) (if left? (%keep-answer! entry (car detail) had) (%take-answer! entry (car detail) mode))]
          [(eq? how 'raised) (raise detail)]
          [(and (not left?) (or (eq? detail 'left) (and (not begun?) (eq? how 'lost))))
           (skip! entry (string-append (or (database/editor:why-not e (entry-era entry)) "The connection was lost before it was sent") "."))]
          [(and begun? (or left? (eq? how 'lost)))
           (cond
             [(and left? attempt (attempt-sent? attempt))
              (transaction-state-set! had 'unsure)
              (database/editor:ask-left! e (entry-subject entry) had)]
             [(not (or left? had part (eq? mode 'read-only))) (%note-lost! e entry)])
           (%end! entry 'lost (and (eq? how 'lost) detail))]
          [else (%end! entry 'stopped #f)])))))

;; Without a transaction the server may have done what it never answered,
;; and set something by it.
(define (%note-lost! e entry)
  (let ([sql (entry-sql entry)] [dialect (entry-dialect entry)])
    (when (could-leave? sql dialect (%calls entry))
      (database/editor:note-lost! e entry (and (%sets? entry) (%setting-text entry)) (sets-unlisted? sql dialect (%calls entry))))))

(define (%take-figures! entry a)
  (%set-seconds! entry (%answer-seconds a))
  (%set-total! entry (%answer-total a))
  (%set-more! entry (%answer-more? a))
  (%set-left-out! entry (%answer-left-out a))
  (%set-outcome! entry (%answer-outcome a)))

;; had is the transaction that was open before the statement, or #f.
(define (%take-outcome! entry a had)
  (let ([failure (%answer-failure a)])
    (%set-left! entry (cond [(not failure) #f] [(%answer-left? a) 'some] [(and (not had) (%commits-itself? entry)) 'maybe] [else #f]))
    (%entry-wrote?-set! entry (or (eq? 'some (entry-left? entry)) (%wrote? entry)))
    (%settle! entry had)
    (cond
      [(not failure) (%end! entry 'done #f)]
      [(eq? 'interrupted (failure-kind failure)) (%end! entry 'stopped failure)]
      [else (%mark-error! entry failure) (%end! entry 'failed failure)])))

;; The answer of a session that the buffer has left is the entry's, and
;; nothing of the buffer's follows from it.
(define (%keep-answer! entry a had)
  (let ([o (%answer-outcome a)] [part (entry-part entry)])
    (%take-figures! entry a)
    (when (and had part (memq (car part) '(commit prepare)))
      (transaction-state-set! had
        (cond [(or (not o) (equal? "ROLLBACK" (outcome-tag o))) 'undone] [(eq? 'prepare (car part)) 'prepared] [else 'committed])))
    (%take-outcome! entry a had)))

(define (%take-answer! entry a mode)
  (let* ([e (entry-editor entry)] [failure (%answer-failure a)] [o (%answer-outcome a)] [had (database/editor:open-transaction e)] [part (entry-part entry)])
    (cond
      [(and (eq? mode 'ask) failure (eq? 'read-only (failure-kind failure)))
       (%set-seconds! entry (%answer-seconds a))
       (database/editor:note-refusal! e)
       (%approve! entry)]
      [else
       (%take-figures! entry a)
       (let ([in (database/editor:note-answer! e (%answer-link a) entry part (and o (not (outcome-undone? o))) (and o (outcome-tag o)) (%answer-state a) (%answer-undoable? a))])
         (unless part (%set-transaction! entry in)))
       (%note-run! e entry a mode had)
       (when (and (entry-table entry) (%answer-columns a)) (%name-columns! entry a))
       (%take-outcome! entry a had)])))

;; What it may have left on the session. Taken back by read-only, or by its
;; own failure, it left nothing that could be named.
(define (%note-run! e entry a mode had)
  (unless (or (entry-part entry) (entry-plain-read? entry))
    (let ([stayed? (and (not (eq? mode 'read-only))
                        (let ([o (%answer-outcome a)])
                          (if o (not (outcome-undone? o)) (or (%answer-left? a) (and (not had) (%commits-itself? entry))))))])
      (database/editor:note-run! e (%answer-link a) entry
        (and stayed? (%sets? entry) (%setting-text entry))
        (and stayed? (sets-unlisted? (entry-sql entry) (entry-dialect entry) (%calls entry)))))))

;;; What became of what was written

(define %session-verbs '("select" "show" "explain" "set" "reset" "listen" "unlisten" "notify" "discard" "fetch" "declare" "close" "move" "prepare" "deallocate" "lock" "checkpoint" "analyze" "analyse" "vacuum" "pragma" "values" "load"))

(define (entry-changed entry)
  (let ([o (entry-outcome entry)]) (and o (member (%done entry) '("insert" "update" "delete" "merge" "replace")) (outcome-count o))))

;; The server's word for what it did wins over the statement's own, but for
;; CREATE TABLE AS, which it calls a SELECT.
(define (%done entry)
  (let ([o (entry-outcome entry)] [verb (entry-verb entry)])
    (or (and o (outcome-tag o) (not (string=? verb "create")) (first-word postgres-dialect (outcome-tag o))) verb)))

;; Every word of the statement, those in brackets too. Only asked of
;; statements that are short, or say much in a few words.
(define (%every-word entry)
  (let ([sql (entry-sql entry)]) (filter values (map (lambda (t) (token-word sql t)) (scan-tokens sql (entry-dialect entry))))))
(define (%says? entry . words) (let ([said (%every-word entry)]) (exists (lambda (word) (member word said)) words)))

(define (%wrote? entry)
  (let ([o (entry-outcome entry)] [verb (%done entry)] [n (entry-changed entry)])
    (and o (not (outcome-undone? o)) (not (entry-part entry))
         (cond
           [n (> n 0)]
           [(string=? verb "explain") (and (%says? entry "analyze" "analyse") (%says? entry "insert" "update" "delete" "merge" "create"))]
           [(string=? verb "copy") (%copies-in? entry)]
           [(string=? verb "select") (%defines? entry)]
           [else (not (member verb %session-verbs))]))))

;; COPY's first word after what it copies.
(define (%copies-in? entry)
  (let ([direction (find (lambda (word) (member word '("from" "to"))) (statement-words (entry-sql entry) (car (split-statements (entry-sql entry) 'postgres)) 'postgres))])
    (equal? direction "from")))

;; SELECT INTO makes a table.
(define (%defines? entry)
  (let ([verb (entry-verb entry)])
    (or (and (member verb '("create" "alter" "drop")) #t)
        (and (eq? 'postgres (entry-dialect entry)) (selects-into? (entry-statement entry))))))

;; Whether it commits as it goes on, so that a failure leaves what it had
;; done.
(define (%commits-itself? entry)
  (and (eq? 'postgres (entry-dialect entry))
       (or (and (member (entry-verb entry) '("call" "do" "vacuum" "cluster" "reindex")) #t)
           (and (member (entry-verb entry) '("create" "drop" "alter" "refresh")) (%says? entry "concurrently")))))

(define (%sets? entry) (and (not (entry-part entry)) (sets-by-words? (entry-sql entry) (entry-dialect entry))))

(define (%calls entry) (let ([inbox (%entry-inbox entry)]) (and inbox (%inbox-calls inbox))))

(define (entry-plain-read? entry) (%plain? (entry-sql entry) (entry-dialect entry) (%calls entry)))

(define %longest-setting 60)

(define (%setting-text entry) (%cut (%bare (squeezed (entry-sql entry))) %longest-setting))

(define (%words entries) (let loop ([verbs (map entry-verb entries)] [kept '()]) (cond [(null? verbs) (reverse kept)] [(member (car verbs) kept) (loop (cdr verbs) kept)] [else (loop (cdr verbs) (cons (car verbs) kept))])))

(define (%tell-written! e entries)
  (when (exists %defines? entries) (defined e))
  ;; What was created is in no table that is shown.
  (let ([entries (remp (lambda (entry) (string=? "create" (entry-verb entry))) entries)])
    (unless (null? entries) (written e (database/connecting:join-with-and (%words entries))))))

;; had is the transaction that was open before the statement, or #f.
(define (%settle! entry had)
  (let ([e (entry-editor entry)] [part (entry-part entry)])
    (cond
      [(and had (eq? 'committed (transaction-state had))) (%tell-committed! e had)]
      [(eq? 'committed (entry-standing entry)) (%tell-written! e (list entry))]
      [(and (eq? 'open (entry-standing entry)) (%defines? entry)) (defined e)]
      ;; Gone back to a savepoint, it may have made something no longer.
      [(and part had (eq? 'return (car part)) (exists %defines? (transaction-taken-back had))) (defined e)])))

(define (%tell-committed! e t) (%tell-written! e (filter %entry-wrote? (transaction-statements t))))

;; What was sent as part of what is gone must not run without it.
(define (%gone! e)
  (let ([r (latest e)] [text (string-append (database/editor:loss-text e (database/editor:loss e)))])
    (when r
      (for-each (lambda (entry) (when (eq? 'waiting (entry-state entry)) (%set-state! entry 'skipped) (%set-note! entry text))) (run-entries r))
      (changed r 'about))))

(define (%settled! e t)
  (let ([r (latest e)])
    (when r
      (when (eq? 'committed (transaction-state t))
        (for-each
          (lambda (entry) (when (and (eq? 'lost (entry-state entry)) (entry-part entry) (memq (car (entry-part entry)) '(commit prepare)) (eq? t (entry-transaction entry))) (%set-state! entry 'done) (%set-note! entry 'asked-after)))
          (run-entries r))
        (%tell-committed! e t))
      (changed r 'about))))

(define (undo-last! e)
  (unless (database/editor:undoable? e) (error 'database "No statement of a transaction can be undone alone here"))
  (when (running e) (error 'database "A statement is running"))
  (let* ([state (database/session:call (database/editor:session! e (database/editor:era e)) #f
                  (lambda (link tell)
                    (link-run-uncancelled link (string-append "rollback to savepoint " %savepoint))
                    (link-run-uncancelled link (string-append "release savepoint " %savepoint))
                    (link-transaction link))
                  (database/editor:link e))]
         [entry (database/editor:note-undone! e state)])
    (when (%defines? entry) (defined e))
    (changed (entry-run entry) 'about)
    entry))

;;; Columns

;; For each column a pair of its table and what names it there, or #f.
(define (%origins entry columns)
  (if (eq? 'postgres (entry-dialect entry))
      (map column-origin (vector->list columns))
      (let* ([names (database/names:catalogue (entry-editor entry))] [found (and names (query-origins names (entry-sql entry) 'sqlite))])
        (if (and found (fx= (length found) (vector-length columns))) (map (lambda (o) (and o (cons (cons (car o) (cadr o)) (caddr o)))) found) '()))))

(define (%name-columns! entry a)
  (let* ([t (entry-table entry)] [columns (%answer-columns a)] [c (database/table:connection t)] [origins (%origins entry columns)])
    (unless (null? (%answer-types a)) (database/table:set-result-relation! t (with-types (database/table:relation t) columns (%answer-types a))))
    (when (eq? 'postgres (entry-dialect entry)) (database/table:set-origins! t origins))
    (let ([tables (let loop ([origins (filter values origins)] [found '()]) (cond [(null? origins) found] [(member (caar origins) found) (loop (cdr origins) found)] [else (loop (cdr origins) (cons (caar origins) found))]))])
      (unless (null? tables)
        ;; On the session the row view uses, where nothing of the user's is
        ;; held up by it.
        (database/session:start! (database/connections:lookups c) #f
          (lambda (link tell) (read-origins link tables))
          (lambda (how detail)
            (when (eq? how 'returned)
              (let ([keys (origin-keys (database/table:relation t) origins (car detail))]) (unless (null? keys) (database/table:set-result-keys! t keys))))))))))

;;; Errors

(define %errors (diagnostics:make-source))

;; What a mistake is in: the whole of a name with dots in it, or the token
;; there.
(define (%wrong-part sql index dialect)
  (let* ([tokens (scan-tokens sql dialect)] [at (or (memp (lambda (t) (fx<= (token-start t) index (fx- (token-end t) 1))) tokens) '())])
    (if (null? at)
        (values (fxmin index (string-length sql)) (string-length sql))
        (let loop ([end (token-end (car at))] [rest (cdr at)])
          (if (and (memq (token-type (car at)) '(word quoted)) (pair? rest) (eq? 'dot (token-type (car rest))) (pair? (cdr rest)) (memq (token-type (cadr rest)) '(word quoted)))
              (loop (token-end (cadr rest)) (cddr rest))
              (values (token-start (car at)) end))))))

;; The parameter whose value the server could not read, by its number from
;; 0, or #f. The place it tells is in no text of the user's.
(define (%wrong-parameter entry)
  (let* ([f (entry-failure entry)] [context (and (failure? f) (failure-context f))] [start "unnamed portal parameter $"] [n (string-length start)])
    (and context (fx> (string-length context) n) (string=? start (substring context 0 n))
         (let digits ([i n])
           (if (and (fx< i (string-length context)) (char<=? #\0 (string-ref context i) #\9))
               (digits (fx+ i 1))
               (let ([number (string->number (substring context n i))])
                 (and number (fx<= 1 number (length (statement-names (entry-statement entry)))) (fx- number 1))))))))

(define (entry-wrong-value entry)
  (let ([i (%wrong-parameter entry)])
    (and i (let ([p (list-ref (statement-names (entry-statement entry)) i)]) (format "The value given for ~a is no ~a." (car p) (or (cdr p) "value of its type"))))))

(define (%parameter-index entry i)
  (let* ([sql (entry-sql entry)] [name (car (list-ref (statement-names (entry-statement entry)) i))]
         [p (find (lambda (p) (equal? name (sql-parameter-name p))) (statement-parameters sql (entry-dialect entry)))])
    (and p (sql-parameter-start p))))

;; With no place told the statement's first word is marked, where M-g n
;; then leads.
(define (%mark-error! entry failure)
  (%set-failure! entry failure)
  (let* ([e (entry-editor entry)] [b (database/editor:editor-buffer e)] [sql (entry-sql entry)] [anchor (statement-anchor (entry-statement entry))] [dialect (entry-dialect entry)]
         [index (cond [(failure-offset failure) => (%statement-to-index (entry-statement entry))] [(%wrong-parameter entry) => (lambda (i) (%parameter-index entry i))] [else #f])])
    (when (and anchor (buffers:live? b))
      (let*-values ([(from to) (%wrong-part sql (or index 0) dialect)] [(start) (values (sql:buffer-index b (buffers:anchor-position anchor)))] [(doc) (values (buffers:document b))])
        (let ([from (sql:buffer-position b (fx+ start from))] [to (sql:buffer-position b (fx+ start to))])
          (when (and index (fx= (buffers:version b) (%entry-version entry)))
            (let ([line (document:line doc from)])
              (%set-error-place! entry (cons line (fx+ 1 (string-length (document:text doc (document:line-start doc line) from)))))))
          (call-as-owner %self
            (lambda ()
              (buffers:with-buffer b (options:set-local! diagnostics:mode #t))
              (diagnostics:report! %errors b
                (list (diagnostics:make-diagnostic from (fxmax to from) (diagnostics:severity error) (failure-message failure)
                        (diagnostics:details [origin (if (eq? dialect 'postgres) "PostgreSQL" "SQLite")]
                                             [code (let ([code (failure-code failure)]) (and code (string? code) code))]))))))
          (%set-error-place! entry (cons (or (entry-error-place entry) #f) (buffers:anchor b from))))))))

(define (error-line entry) (let ([p (entry-error-place entry)]) (and p (car p))))
(define (error-position entry) (let ([p (entry-error-place entry)]) (and p (buffers:anchor-position (cdr p)))))

;;; Asking before a write

(options:define-option approve? (lambda (entry) #f) procedure?
  "A procedure of a statement that would write to production, which asks the user and returns whether it may. It returns #f too, with a note set on the statement, where the user was not there to be asked.")

(define (%approve! entry)
  (%set-state! entry 'asking)
  (changed (entry-run entry) 'about)
  (cond
    ;; Leaving the question is a no.
    [(guard (c [(cancelled? c) #f]) (database/editor:call-asking (entry-editor entry) (lambda () ((approve?) entry))))
     (%entry-approved?-set! entry #t)
     (%perform! entry)]
    [else (skip! entry (or (entry-note entry) 'refused))]))

(define (set-entry-note! entry note) (%set-note! entry note))

;;; Stopping

;; The first time the statement is asked to end, and the second the
;; connection is given up. The session may be at something else that this
;; one waits for.
(define (stop! e)
  (let ([entry (running e)] [s (database/editor:session e)])
    (unless (and entry (%entry-request entry)) (error 'database "No statement is running here"))
    (cond
      [(entry-stopping entry) (%set-note! entry 'given-up) (database/session:abandon! s)]
      [else
       (%set-stopping! entry (%now))
       (for-each (lambda (other) (when (eq? 'waiting (entry-state other)) (%set-state! other 'skipped))) (run-entries (entry-run entry)))
       (database/session:cancel! (%entry-request entry))
       (changed (entry-run entry) 'about)])
    entry))

(define (dialect-of e) (if (%postgres? e) 'postgres 'sqlite))

(hooks:add! database/editor:ending %gone!)
(hooks:add! database/editor:settled %settled!)
