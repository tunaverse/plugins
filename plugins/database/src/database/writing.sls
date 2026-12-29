(library (database writing)
  (export save-changes was-written read-blockers

          saved? saved-keys saved-fewer saved-indexes saved-unplaced saved-added
          fewer? fewer-table fewer-action fewer-shown fewer-went
          conflicts? conflicts-found
          refusal? refusal-change refusal-failure refusal-by
          differences? differences-found differences-outgrown difference? difference-change difference-column difference-shown difference-stored
          altered? altered-found altered-outgrown
          misplaced? misplaced-keys misplaced-failure
          outgrown? outgrown-measured outgrown-allowed outgrown-indexes
          make-locked locked? locked-change locked-failure locked-holders
          unsure? unsure-ticket unsure-failure
          ticket? ticket-keys

          make-blocker blocker? blocker-process blocker-user blocker-application blocker-state blocker-since)
  (import (chezscheme) (database statement) (database driver) (database catalogue) (database terms) (database pages) (database changes) (database stored) (database reached) (database measured))

  (define-syntax define-data
    (syntax-rules ()
      [(_ name field ...) (define-record-type name (nongenerative) (sealed #t) (fields field ...))]))

  (define-data saved keys fewer indexes unplaced added)

  (define-data fewer table action shown went)

  (define-data conflicts found)

  (define-data refusal change failure by)

  ;; A trigger that stores otherwise may write more rows too.
  (define-data differences found outgrown)
  (define-data difference change column shown stored)

  ;; What was measured as if every row were agreed to is asked in the same
  ;; question.
  (define-data altered found outgrown)

  (define-data misplaced keys failure)

  (define-data outgrown measured allowed indexes)

  (define-data locked change failure holders)

  (define-data unsure ticket failure)

  (define-data ticket transaction process began started keys rows)

  (define-data evidence relation key before after)

  (define-data blocker process user application state since)

  ;; mark tells the row under the key from another that came to stand there.
  (define-record-type target
    (nongenerative)
    (sealed #t)
    (fields relation before (mutable key) (mutable guard) (mutable there?) (mutable own) (mutable expected) returned (mutable mark)))

  (define (postgres? link) (eq? 'postgres (dialect-name (link-dialect link))))

  (define (refuse kind message . arguments) (failure-of kind #f (apply format message arguments) #f #f #f))

  (define (table-name relation) (cons (relation-schema relation) (relation-name relation)))

  (define (read-snapshot link relation cut-length key)
    (let ([p (read-row link (make-selection relation '() '() cut-length) key)])
      (and (fx= 1 (page-count p)) (take-snapshot p 0))))

  (define (source link relation) (table-source (link-dialect link) relation))

  (define rows-per-question 100)

  (define (count-present link relation keys)
    (let loop ([keys keys] [n 0])
      (if (null? keys)
          n
          (let* ([k (min rows-per-question (length keys))]
                 [found (vector-ref
                          (car (link-query link "select count(*) from " (source link relation) " where "
                                 (join " or " (map (lambda (key) (list "(" (key-parts (link-dialect link) relation key) ")")) (list-head keys k)))))
                          0)])
            (loop (list-tail keys k) (+ n (if (string? found) (string->number found) found)))))))

  ;; The columns must be ones that may be read.
  (define (read-values link relation key names)
    (let ([p (read-row link (make-selection relation) key)])
      (define (stored name)
        (let ([i (relation-column-index relation name)])
          (if (page-cut p 0 i)
              (let-values ([(there? v) (read-value link relation key i)]) v)
              (page-value p 0 i))))
      (and (fx= 1 (page-count p)) (map stored names))))

  (define (readable? relation name) (field-readable? (relation-column relation (relation-column-index relation name))))

  (define (unmet link relation key expected)
    (let* ([expected (filter (lambda (e) (readable? relation (car e))) expected)]
           [found (read-values link relation key (map car expected))])
      (and found
           (fold-right (lambda (e v rest) (if (equal? v (cdr e)) rest (cons (cons (car e) v) rest))) '() expected found))))

  (define (postgres-table link relation columns)
    (map (lambda (v) (string=? "t" v))
      (vector->list
        (car (link-query link "select " columns " from pg_class c join pg_namespace n on n.oid = c.relnamespace
                               where n.nspname = " (bound (relation-schema relation) "text") " and c.relname = " (bound (relation-name relation) "text"))))))

  ;; Locking a row takes a right to change it.
  (define (lockable? link relation) (car (postgres-table link relation "has_any_column_privilege(c.oid, 'UPDATE')")))
  (define (row-security? link relation) (car (postgres-table link relation "row_security_active(c.oid)")))

  (define (read-naming-columns link relation)
    (define schema (bound (relation-schema relation) (and (postgres? link) "text")))
    (define name (bound (relation-name relation) (and (postgres? link) "text")))
    (append
      (apply append (map foreign-key-columns (relation-foreign-keys relation)))
      (map (lambda (r) (or (vector-ref r 0) 'all))
        (if (postgres? link)
            (link-query link
              "select a.attname from pg_index i join pg_class c on c.oid = i.indrelid join pg_namespace n on n.oid = c.relnamespace
               left join pg_attribute a on a.attrelid = c.oid and a.attnum = any(i.indkey) and i.indexprs is null
               where (i.indisunique or i.indisexclusion) and n.nspname = " schema " and c.relname = " name)
            (link-query link "select x.name from pragma_index_list(" name ", " schema ") i, pragma_index_info(i.name, " schema ") x where i.\"unique\"")))))

  (define clock-types '("timestamp with time zone" "timestamp without time zone" "date" "time without time zone" "time with time zone"))

  ;; A column without a time zone may hold the time of any, of which the
  ;; session's own and UTC are known.
  (define (time-of-save? link f start v earlier)
    (define (yes? . parts) (member (vector-ref (car (apply link-query link parts)) 0) '("t" 1)))
    (cond
      [(not (string? v)) #f]
      [(postgres? link)
       (and (member (field-bind-type f) clock-types)
            (let* ([type (field-type f)] [value (lambda (v) (list (bound v (field-bind-type f)) "::" type))])
              (define (within zone) (list (value v) " between (now()" zone ")::" type " and (clock_timestamp()" zone ")::" type))
              (yes? "select coalesce((" (within "")
                (if (member (field-bind-type f) '("timestamp without time zone" "date" "time without time zone")) (list " or " (within " at time zone 'UTC'")) "")
                ")" (if earlier (list " and " (value v) " >= " (value earlier)) "") ", false)"))
            #t)]
      [else
       (let ([v (bound v #f)] [start (bound start #f)])
         (and (yes? "select " v " glob '[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]*' and ("
                "datetime(" v ") between " start " and datetime('now') or datetime(" v ") between datetime(" start ", 'localtime') and datetime('now', 'localtime') or "
                v " in (date('now'), date('now', 'localtime')))"
                (if earlier (list " and " v " >= " (bound earlier #f)) ""))
              #t))]))

  (define lock-seconds 3)

  (define (begin! link)
    (cond
      [(postgres? link)
       (link-run link "begin isolation level read committed, read write")
       (link-run link (format "set local lock_timeout = '~as'" lock-seconds))
       ;; A computer that goes to sleep would keep the rows locked.
       (link-run link "set local idle_in_transaction_session_timeout = '60s'")]
      ;; Whoever begins without it can find at his first write that another
      ;; has written since he read.
      [else (link-run link "begin immediate")]))

  ;; An interrupt meant for what came before can end the rollback.
  (define (roll-back! link)
    (unless (eq? 'idle (link-transaction link))
      (guard (c [(and (failure? c) (eq? 'interrupted (failure-kind c))) (void)])
        (link-run-uncancelled link "rollback"))
      (roll-back! link)))

  ;; Nothing was written unless the answer is saved, misplaced or unsure. note
  ;; is called with a ticket as the last step before COMMIT, and with #f when
  ;; that is known to have failed: a loss after a ticket leaves open whether
  ;; the changes were written.
  (define save-changes
    (case-lambda
      [(link changes note) (save-changes link changes note #f)]
      [(link changes note agreed)
    (unless (link? link) (assertion-violation 'save-changes "not a link" link))
    (unless (and (list? changes) (pair? changes) (for-all change? changes)) (assertion-violation 'save-changes "not a list of changes" changes))
    (unless (procedure? note) (assertion-violation 'save-changes "not a procedure" note))
    (unless (eq? 'idle (link-transaction link)) (assertion-violation 'save-changes "a transaction is open" link))
    (let ([problem (changes-problem changes)])
      (when problem (assertion-violation 'save-changes "a change cannot stand where it does" (cdr problem) (change-id (car problem)))))
    (when (link-read-only? link) (raise (refuse 'read-only "the connection is read-only")))
    (let ([at #f] [alterations '()])
      (define (alter! a) (set! alterations (cons a alterations)))
      (define (answered answer)
        (cond
          [(or (saved? answer) (misplaced? answer) (unsure? answer)) answer]
          [else
           (roll-back! link)
           ;; What went wrong after a row was found altered may have gone
           ;; wrong because of that.
           (cond
             [(or (altered? answer) (locked? answer) (null? alterations)) answer]
             [else (make-altered (reverse alterations) #f)])]))
      (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted))))
                 (answered (if (eq? 'locked (failure-kind c)) (make-locked at c '()) (make-refusal at c '())))]
                [(and (failure? c) (eq? 'interrupted (failure-kind c))) (roll-back! link) (raise c)])
        (answered
          (call/cc
            (lambda (stop)
              (begin! link)
              (call-measured link
                (lambda (whole measured written-rows)
                  (write-all link changes agreed note stop (lambda (c) (set! at c)) alter! (lambda () (reverse alterations)) whole measured written-rows))))))))]))

  (define (table-action c) (case (change-kind c) [(add) 'insert] [(edit) 'update] [else 'delete]))

  (define (shown-tallies changes)
    (apply append
      (map (lambda (c)
             (cons (make-tally (table-name (change-relation c)) (table-action c) 1)
               (if (change-reached c) (reached-tallies (change-reached c)) '())))
        changes)))

  (define (write-all link changes agreed note stop working-on! alter! altered whole measured written-rows)
    (define dialect (link-dialect link))
    (define tables (make-hashtable equal-hash equal?))
    (define targets (make-hashtable equal-hash equal?))
    (define added (make-eq-hashtable))
    (define written '())
    ;; No count tells which row is which after such a change.
    (define alone? #f)
    (define unplaced '())
    (define own-places '())
    (define others-rows (make-hashtable equal-hash equal?))
    (define others-tables (make-hashtable equal-hash equal?))
    (define kept (make-hashtable equal-hash equal?))
    (define start (and (not (postgres? link)) (vector-ref (car (link-query link "select datetime('now')")) 0)))

    (define (every-target) (append (vector->list (hashtable-values targets)) (vector->list (hashtable-values added))))
    (define (target-name c) (cons (table-name (change-relation c)) (change-key c)))
    (define (target-of c) (if (change-seen c) (hashtable-ref targets (target-name c) #f) (eq-hashtable-ref added (change-id c) #f)))

    (define (once read)
      (let ([known (make-hashtable equal-hash equal?)])
        (lambda (relation)
          (let ([name (table-name relation)])
            (cdr (or (hashtable-ref known name #f)
                     (let ([found (cons name (read link relation))]) (hashtable-set! known name found) found)))))))
    (define naming-columns-of (once read-naming-columns))
    (define lockable-of (once lockable?))

    ;; Asked for by its name first, a table keeps its columns until the
    ;; transaction ends.
    (define table-now
      (once
        (lambda (link relation)
          (when (postgres? link) (link-run link (list "select from " (table-parts relation) " limit 0")))
          (read-relation link (relation-schema relation) (relation-name relation)))))

    ;; The weaker lock lets others
    ;; add rows that refer to this one, as the update itself will.
    (define (lock-row! relation key deletes?)
      (pair? (link-query link "select 1 from " (source link relation) " where " (key-parts dialect relation key)
               (if deletes? " for update" " for no key update"))))

    (define (place name) (cons (string-downcase (car name)) (string-downcase (cdr name))))

    (define (rowid-of name)
      (cdr (or (hashtable-ref kept (cons 'rowid (place name)) #f)
               (let* ([columns (map (lambda (r) (string-downcase (vector-ref r 0)))
                                 (link-query link "select name from pragma_table_info(" (bound (cdr name) #f) ", " (bound (car name) #f) ")"))]
                      [without? (exists (lambda (r) (eqv? 1 (vector-ref r 0)))
                                  (link-query link "select wr from pragma_table_list where schema = " (bound (car name) #f) " collate nocase and name = " (bound (cdr name) #f) " collate nocase"))]
                      [found (cons (cons 'rowid (place name))
                                   (and (not without?) (find (lambda (word) (not (member word columns))) '("_rowid_" "rowid" "oid"))))])
                 (hashtable-set! kept (car found) found)
                 found))))

    (define (mark-of relation key)
      (cond
        [(postgres? link)
         (and (relation-versioned? relation)
              (let ([found (link-query link "select tableoid::text, ctid::text from " (source link relation) " where " (key-parts dialect relation key))])
                (and (pair? found) (vector->list (car found)))))]
        [(rowid-of (table-name relation))
         => (lambda (rowid)
              (let ([found (link-query link "select " rowid " from " (source link relation) " where " (key-parts dialect relation key))])
                (and (pair? found) (vector-ref (car found) 0))))]
        [else #f]))

    (define (wrote-besides? name actions)
      (let*-values ([(tallies indexes why) (measured)])
        (let ([table (tally-table (car (whole (list (make-tally name 'insert 1)))))])
          (exists
            (lambda (t)
              (and (equal? table (tally-table t)) (memq (tally-action t) actions)
                   (> (tally-rows t)
                      (length (filter (lambda (c) (and (eq? (tally-action t) (table-action c)) (equal? table (tally-table (car (whole (list (make-tally (table-name (change-relation c)) 'insert 1)))))))) written)))))
            tallies))))

    (define (row-written? t)
      (let ([relation (target-relation t)])
        (cond
          [(and (postgres? link) (relation-versioned? relation)) (not (equal? (mark-of relation (target-key t)) (target-mark t)))]
          [(postgres? link) (wrote-besides? (table-name relation) '(insert update))]
          [(rowid-of (table-name relation))
           (let ([now (mark-of relation (target-key t))])
             (or (not (equal? now (target-mark t))) (hashtable-ref others-rows (cons (place (table-name relation)) now) #f)))]
          [else (hashtable-ref others-tables (place (table-name relation)) #f)])))

    ;; A transaction that began since has a higher number than this one too,
    ;; and its rows are taken for those the save wrote.
    (define (touched relation)
      (cond
        [(and (postgres? link) (relation-versioned? relation))
         (list "age(xmin) <= 0"
           (if (null? own-places)
               ""
               (list " and (tableoid, ctid) not in (" (join ", " (map (lambda (p) (list "(" (bound (car p) "oid") ", " (bound (cadr p) "tid") ")")) own-places)) ")")))]
        [(postgres? link) (if (wrote-besides? (table-name relation) '(insert update)) "true" "false")]
        [else
         (let* ([name (place (table-name relation))] [rowid (rowid-of (table-name relation))])
           (if (not rowid)
               (if (hashtable-ref others-tables name #f) "1" "0")
               (let ([rows (map cdr (filter (lambda (row) (equal? name (car row))) (vector->list (hashtable-keys others-rows))))])
                 (if (null? rows) "0" (list rowid " in (" (join ", " (map (lambda (n) (bound n #f)) rows)) ")")))))]))

    ;; A deletion takes with it rows that were never shown one by one, so
    ;; none may be one that this save wrote.
    (define (check-taken! c row)
      (when (read-touched link (make-delete row) touched kept)
        (stop (make-refusal c (refuse 'alone "this deletion of a row of ~a takes rows that the save has written, or rows that cannot be followed, so it has to be saved alone" (relation-name (change-relation c))) '()))))

    (define (note-rows! c t before)
      (let* ([name (place (table-name (change-relation c)))]
             [mine (and (not (eq? 'delete (change-kind c))) (mark-of (target-relation t) (target-key t)))])
        (let next ([rows (written-rows)] [own-seen? #f])
          (unless (null? rows)
            (let*-values ([(row) (car rows)]
                          [(action table) (values (car row) (place (cons (cadr row) (caddr row))))]
                          [(numbered) (values (rowid-of (cons (cadr row) (caddr row))))])
              (if (and (not own-seen?) (eq? action (table-action c)) (equal? table name)
                       (or (not numbered) (equal? (if (eq? 'add (change-kind c)) (list-ref row 4) (list-ref row 3)) (if (eq? 'add (change-kind c)) mine before))))
                  (next (cdr rows) #t)
                  (begin
                    (unless (eq? 'delete action)
                      (if numbered
                          (hashtable-set! others-rows (cons table (list-ref row 4)) #t)
                          (hashtable-set! others-tables table #t)))
                    (next (cdr rows) own-seen?))))))
        (when mine (target-mark-set! t mine))))

    (define (check-new-row c)
      (let ([now (table-now (change-relation c))])
        (and (not (same-definition? (change-relation c) now)) (make-conflict c 'definition now #f '()))))

    ;; Locking takes the right to update, which one who may only delete has
    ;; not, and with row security it passes over rows that may be read. Such a
    ;; row is deleted by the version it was compared at instead.
    (define (lock-and-compare! c)
      (let* ([seen (change-seen c)] [relation (snapshot-relation seen)] [now (table-now relation)] [key (change-key c)] [deletes? (eq? 'delete (change-kind c))])
        (define (there relation) (read-snapshot link relation (snapshot-cut-length seen) key))
        (cond
          [(not (same-definition? relation now)) (make-conflict c 'definition now (and (same-key? relation now) (there now)) '())]
          [(hashtable-ref targets (target-name c) #f)
           => (lambda (t) (find-conflict c (or (target-before t) (there relation))))]
          [else
           (let* ([locked? (or (not (postgres? link))
                               (and (or (not deletes?) (lockable-of relation)) (lock-row! relation key deletes?)))]
                  [found (there relation)])
             (when (and found (not locked?))
               (cond
                 [(and deletes? (not (snapshot-version found)))
                  (stop (make-refusal c (refuse 'denied "you may not lock this row of ~a, and cannot be shown its version to delete it by" (relation-name relation)) '()))]
                 [(and (not deletes?) (row-security? link relation))
                  (stop (make-refusal c (refuse 'denied "row security lets you read this row of ~a but not change it" (relation-name relation)) '()))]))
             (hashtable-set! targets (target-name c) (make-target relation found key (and (not locked?) found (snapshot-version found)) (and found #t) '() '() '() (and found (mark-of relation key))))
             (or (find-conflict c found)
                 (and (not locked?) (not deletes?) (make-conflict c 'changed relation found '()))))])))

    ;; A generated one says nothing that the others do not.
    (define (altered-columns t now)
      (define relation (target-relation t))
      (define (generated? name) (memq (field-generated (relation-column relation (relation-column-index relation name))) '(stored virtual)))
      (append
        (remp (lambda (n) (or (member n (target-own t)) (generated? n))) (snapshot-differences (target-before t) now))
        (if (null? (target-expected t)) '() (map car (or (unmet link relation (target-key t) (map (lambda (e) (cons (car e) (cddr e))) (target-expected t))) '())))))

    (define (value-of snapshot name) (snapshot-value snapshot (relation-column-index (snapshot-relation snapshot) name)))

    ;; A column that names a row, or that a change sets, is never taken for
    ;; the time of the save.
    (define (stamps-in c now columns agreed)
      (define relation (change-relation c))
      (define (set-by-change? n)
        (exists (lambda (other) (and (change-seen other) (equal? (target-name c) (target-name other)) (assoc n (change-wanted other)))) changes))
      (let ([naming (naming-columns-of relation)])
        (filter
          (lambda (n)
            (and (not (memq 'all naming)) (not (exists (lambda (other) (string-ci=? n other)) naming)) (not (set-by-change? n))
                 (time-of-save? link (relation-column relation (relation-column-index relation n)) start (value-of now n)
                   (and agreed (member n (alteration-stamps agreed)) (value-of (alteration-now agreed) n)))))
          columns)))

    ;; Another row can stand under the key by now, and nothing tells it
    ;; from the same one altered, so only the user can say. The save goes
    ;; on as if he had, to find all such rows at once.
    (define (check-unaltered! c t)
      (let ([now (read-snapshot link (target-relation t) (snapshot-cut-length (target-before t)) (target-key t))])
        (unless now
          (stop (make-refusal c (refuse 'moved "this row of ~a is deleted or given another key by an earlier change" (relation-name (change-relation c))) (reverse written))))
        (when (target-guard t) (target-guard-set! t (snapshot-version now)))
        (let ([columns (altered-columns t now)])
          ;; Rows that look alike are not told apart by looking.
          (when (and (null? columns) (row-written? t))
            (stop (make-refusal c (refuse 'alone "an earlier change writes this row of ~a, and nothing tells whether it is still the same one, so this one has to be saved alone" (relation-name (change-relation c))) (reverse written))))
          (unless (null? columns)
            (let* ([agreed (change-agreed c)] [stamps (stamps-in c now columns agreed)]
                   [strange (and agreed
                                 (remp (lambda (n) (and (member n stamps) (member n (alteration-stamps agreed))))
                                   (snapshot-differences (alteration-now agreed) now)))])
              (unless (and strange (null? strange))
                (let ([misses (if agreed (fx+ 1 (alteration-misses agreed)) 0)])
                  (alter! (make-alteration c (target-before t) now columns stamps (reverse written) misses (if (fx>= misses 2) strange '()))))))))
        now))

    ;; A row whose table has a
    ;; trigger that runs after it is saved alone.
    (define (given-value c g)
      (let ([t (eq-hashtable-ref added (given-change g) #f)] [name (given-column g)])
        (unless (readable? (target-relation t) name)
          (stop (make-refusal c (refuse 'denied "you may not read ~a of ~a, which this change refers to" name (relation-name (target-relation t))) '())))
        (cdr (assoc name (target-returned t)))))

    (define (as-stored relation name g v)
      (let* ([index (relation-column-index relation name)] [f (relation-column relation index)]
             [from (change-relation (find (lambda (c) (eq? (given-change g) (change-id c))) changes))]
             [given-type (field-type (relation-column from (relation-column-index from (given-column g))))])
        (if (or (not v) (bytevector? v) (string=? given-type (field-type f)))
            v
            (let-values ([(stored misfit) (read-stored link relation index (if (string? v) v (number->string v)) (and (number? v) v))]) stored))))

    (define (one-row c n)
      (unless (eqv? n 1)
        (stop (make-refusal c (refuse 'rows "the database changed ~a rows of ~a in place of one" (or n 0) (relation-name (change-relation c))) '()))))

    (define (write! c)
      (define (given-now g) (given-value c g))
      (let* ([t (target-of c)] [relation (change-relation c)] [names (returned-names changes c)]
             ;; Where the version of the row that this statement makes is,
             ;; before anything that runs after it.
             [names (if (and (postgres? link) (relation-versioned? relation) (not (eq? 'delete (change-kind c)))) (append names '("tableoid" "ctid")) names)]
             [before (and t (target-mark t))]
             [parts (change-statement dialect c (and t (target-key t)) names (lambda (g type) (bound (given-now g) type)))]
             [parts (if (and t (target-guard t)) (list parts " and xmin = " (bound (target-guard t) "xid")) parts)]
             [returned (if (null? names)
                           (begin (one-row c (outcome-count (link-run link parts))) '())
                           (let ([rows (link-query link parts)]) (one-row c (length rows)) (map cons names (vector->list (car rows)))))])
        (define (placed! t)
          (cond
            [(assoc "ctid" returned)
             => (lambda (ctid)
                  (let ([at (list (cdr (assoc "tableoid" returned)) (cdr ctid))])
                    (set! own-places (cons at own-places))
                    (target-mark-set! t at)))]))
        (define (value-given column)
          (let ([v (change-expected c column)]) (if (given? v) (as-stored relation column v (given-now v)) v)))
        (define (key-given key)
          (map (lambda (part v)
                 (let ([name (key-part-name part)])
                   (cond [(assoc name returned) => cdr] [(assoc name (change-wanted c)) (value-given name)] [else v])))
            (relation-key relation) key))
        (define (expected before)
          (fold-left
            (lambda (all w)
              (let ([all (remp (lambda (e) (string=? (car w) (car e))) all)])
                (cond
                  [(not (eq? 'default (cdr w))) (cons (cons* (car w) c (value-given (car w))) all)]
                  [(assoc (car w) returned) => (lambda (found) (cons (cons* (car w) c (cdr found)) all))]
                  [else all])))
            before (change-wanted c)))
        (set! written (cons c written))
        (case (change-kind c)
          [(delete) (target-there?-set! t #f)]
          [(add)
           (set! t (make-target relation #f (key-given (map (lambda (part) #f) (relation-key relation))) #f #t (map car (change-wanted c)) (expected '()) returned #f))
           (eq-hashtable-set! added (change-id c) t)
           (placed! t)]
          [else
           (target-own-set! t (append (map car (change-wanted c)) (target-own t)))
           (target-expected-set! t (expected (target-expected t)))
           (target-key-set! t (key-given (target-key t)))
           (placed! t)])
        (unless (postgres? link) (note-rows! c t before))))

    (define (change-on t)
      (or (find (lambda (c) (eq? t (target-of c))) written) (car changes)))

    (define (by-table targets)
      (let ([groups (make-hashtable equal-hash equal?)])
        (for-each (lambda (t) (hashtable-update! groups (table-name (target-relation t)) (lambda (g) (cons t g)) '())) targets)
        (vector->list (hashtable-values groups))))

    (define (differing)
      ;; A default shows no value that what is stored could differ from.
      (define (shown-value? e) (not (eq? 'default (cdr (assoc (car e) (change-wanted (cadr e)))))))
      (define (of-target t)
        (let ([found (unmet link (target-relation t) (target-key t) (map (lambda (e) (cons (car e) (cddr e))) (filter shown-value? (target-expected t))))])
          (cond
            [found
             (map (lambda (f)
                    (let ([e (assoc (car f) (target-expected t))]) (make-difference (cadr e) (car f) (cddr e) (cdr f))))
               found)]
            ;; A trigger of its own may have moved it, which is then all
            ;; that can be said.
            [alone? (set! unplaced (list (change-id (car changes)))) '()]
            [else
             (stop (make-refusal (change-on t) (refuse 'moved "the row of ~a is not there under its key once all is written" (relation-name (target-relation t))) (reverse written)))])))
      (apply append (map of-target (filter target-there? (every-target)))))

    ;; Under a deleted row's key another can stand by now, one of these or
    ;; one that a trigger put there, but not a row just like it.
    (define (check-deleted!)
      (define taken (make-hashtable equal-hash equal?))
      (define (place t) (cons (table-name (target-relation t)) (target-key t)))
      (define (back? t)
        (let ([now (read-snapshot link (target-relation t) (snapshot-cut-length (target-before t)) (target-key t))])
          (and now (null? (snapshot-differences (target-before t) now)))))
      (let-values ([(there deleted) (partition target-there? (every-target))])
        (for-each (lambda (t) (hashtable-set! taken (place t) #t)) there)
        (for-each
          (lambda (group)
            (unless (eqv? 0 (count-present link (target-relation (car group)) (map target-key group)))
              (let ([t (find back? group)])
                (when t
                  (stop (make-refusal (change-on t) (refuse 'rows "the row of ~a is still there after it was deleted" (relation-name (target-relation t))) '()))))))
          (by-table (remp (lambda (t) (hashtable-contains? taken (place t))) deleted)))))

    (define (written-ticket)
      (define places (make-hashtable equal-hash equal?))
      (define (note-place! relation key before)
        (hashtable-update! places (cons (table-name relation) key) (lambda (e) (if before (cons relation before) e)) (cons relation #f)))
      (let* ([all (every-target)] [some (list-head all (min most-evidence (length all)))]
             [keys (fold-right (lambda (c rest) (let ([t (target-of c)]) (if (target-there? t) (cons (cons (change-id c) (target-key t)) rest) rest))) '() changes)])
        (for-each
          (lambda (t)
            (when (target-before t) (note-place! (target-relation t) (snapshot-key (target-before t)) (target-before t)))
            (when (target-there? t) (note-place! (target-relation t) (target-key t) #f)))
          some)
        (let-values ([(names found) (hashtable-entries places)])
          (let ([rows (map (lambda (name e)
                             (let ([before (cdr e)] [key (cdr name)])
                               (make-evidence (car e) key before
                                 (read-snapshot link (car e) (if before (snapshot-cut-length before) default-cut-length) key))))
                        (vector->list names) (vector->list found))])
            (if (postgres? link)
                (let ([r (car (link-query link "select pg_current_xact_id()::text, pid, backend_start::text, " started-sql " from pg_stat_activity where pid = pg_backend_pid()"))])
                  (make-ticket (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (vector-ref r 3) keys rows))
                (make-ticket #f #f #f #f keys rows))))))

    (define (find-conflicts)
      (let loop ([changes changes] [found '()])
        (if (null? changes)
            (reverse found)
            (let ([c (car changes)])
              (working-on! c)
              (let ([conflict (if (change-seen c) (lock-and-compare! c) (check-new-row c))])
                (loop (cdr changes) (if conflict (cons conflict found) found)))))))

    (define (passing)
      (filter (lambda (c)
                (and (eq? 'add (change-kind c))
                     (exists (lambda (other) (exists (lambda (w) (and (given? (cdr w)) (eq? (change-id c) (given-change (cdr w))))) (change-wanted other))) changes)))
        changes))

    ;; Counts tell nothing of which row is which, so a value is taken from
    ;; the new row of c only where the save wrote no other row of its table.
    ;; A trigger may have written the new row itself, which is the one under
    ;; its key unless another was written as well.
    (define (table-written-besides? c)
      (let* ([t (eq-hashtable-ref added (change-id c) #f)] [relation (target-relation t)] [name (table-name relation)])
        (or (wrote-besides? name '(delete))
            (cond
              [(and (postgres? link) (relation-versioned? relation))
               (pair? (link-query link "select 1 from " (source link relation) " where " (touched relation) " and (" (key-parts dialect relation (target-key t)) ") is not true limit 1"))]
              [(postgres? link) (wrote-besides? name '(insert update))]
              [(rowid-of name)
               (let ([own (mark-of relation (target-key t))])
                 (exists (lambda (row) (and (equal? (place name) (car row)) (not (equal? own (cdr row))))) (vector->list (hashtable-keys others-rows))))]
              [else (hashtable-ref others-tables (place name) #f)]))))

    (define (check-alone!)
      (let ([found (read-alone link changes (null? (cdr changes)))])
        (cond
          [(null? found) (void)]
          [(null? (cdr changes)) (set! alone? #t)]
          [else
           (let ([c (car (car found))])
             (stop (make-refusal c (refuse 'alone "this change of ~a has to be saved alone" (relation-name (change-relation c))) '())))])))

    ;; A new row saved by itself, read whole once all is written, for what
    ;; waits to take its values from.
    (define (added-rows)
      (if (and (null? (cdr changes)) (eq? 'add (change-kind (car changes))) (null? unplaced) (not (table-written-besides? (car changes))))
          (let-values ([(ids targets) (hashtable-entries added)])
            (map (lambda (id t)
                   (let* ([relation (target-relation t)]
                          [names (filter (lambda (n) (readable? relation n)) (map field-name (vector->list (relation-columns relation))))])
                     (cons id (map cons names (read-values link relation (target-key t) names)))))
              (vector->list ids) (vector->list targets)))
          '()))

    ;; A save can wait long for its turn, while another program puts
    ;; another file in this one's place.
    (link-check-place! link)
    (let ([found (find-conflicts)]) (when (pair? found) (stop (make-conflicts found))))
    (check-alone!)
    ;; Before anything is written, while the tables are as they were shown.
    (let ([allowed (or agreed (whole (shown-tallies changes)))])
      (for-each
        (lambda (c)
          (working-on! c)
          (when (and (change-seen c) (pair? written))
            (let ([row (check-unaltered! c (target-of c))])
              (when (eq? 'delete (change-kind c)) (check-taken! c row))))
          (write! c))
        changes)
      (working-on! #f)
      ;; What waits for the end may refuse, or write, only then.
      (when (postgres? link) (link-run link "set constraints all immediate"))
      (let-values ([(tallies indexes why) (measured)])
        (when why (stop (make-refusal #f (refuse 'unmeasured "~a" why) '())))
        (cond
          [(find table-written-besides? (passing))
           => (lambda (c)
                (stop (make-refusal c (refuse 'alone "the save writes other rows of ~a besides this new one, so what it passes on cannot be told, and it has to be saved alone first" (relation-name (change-relation c))) '())))])
        (let ([outgrown (and (pair? (tallies-over tallies allowed)) (make-outgrown tallies allowed indexes))])
          (when (pair? (altered)) (stop (make-altered (altered) outgrown)))
          ;; A refusal comes before a question that agreeing would not end.
          (check-deleted!)
          (let ([found (differing)])
            (cond
              [(pair? found) (stop (make-differences found outgrown))]
              [outgrown (stop outgrown)])))
        (let ([rows (added-rows)] [ticket (written-ticket)])
          (commit! link ticket note stop)
          (make-saved (ticket-keys ticket)
            (map (lambda (f) (apply make-fewer f)) (tallies-under tallies allowed))
            indexes unplaced rows)))))

  (define started-sql "extract(epoch from pg_postmaster_start_time())::text")

  ;; Rows enough to tell by, where there are thousands.
  (define most-evidence 50)

  ;; A failure that leaves the transaction open committed nothing, and so
  ;; does any that PostgreSQL answers. A file whose transaction has ended
  ;; with a failure can hold the changes all the same.
  (define (commit! link ticket note stop)
    (note ticket)
    (let ([o (guard (c [(and (failure? c) (not (eq? 'lost (failure-kind c))))
                        (when (and (not (postgres? link)) (eq? 'idle (link-transaction link))) (stop (make-unsure ticket c)))
                        (note #f)
                        (raise c)])
               (link-run link "commit"))])
      (when (and (postgres? link) (not (equal? "COMMIT" (outcome-tag o))))
        (note #f)
        (stop (make-refusal #f (refuse 'other "the server rolled the transaction back") '())))
      (guard (c [(and (failure? c) (eq? 'lost (failure-kind c))) (stop (make-misplaced (ticket-keys ticket) c))])
        (link-check-place! link))))

  ;; A row that is the same before and after says nothing.
  (define (count-evidence link rows)
    (define (stands? e snapshot)
      (let ([now (read-snapshot link (evidence-relation e) (if snapshot (snapshot-cut-length snapshot) default-cut-length) (evidence-key e))])
        (if (and now snapshot) (null? (snapshot-differences snapshot now)) (not (or now snapshot)))))
    ;; The table may be gone by now, or be another.
    (define (says? e snapshot)
      (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted)))) #f]) (stands? e snapshot)))
    (let loop ([rows rows] [after 0] [before 0] [neither 0])
      (if (null? rows)
          (values after before neither)
          (let ([after? (says? (car rows) (evidence-after (car rows)))] [before? (says? (car rows) (evidence-before (car rows)))])
            (cond
              [(and after? before?) (loop (cdr rows) after before neither)]
              [after? (loop (cdr rows) (+ after 1) before neither)]
              [before? (loop (cdr rows) after (+ before 1) neither)]
              [else (loop (cdr rows) after before (+ neither 1))])))))

  (define (by-evidence link rows)
    (let-values ([(after before neither) (count-evidence link rows)])
      (cond
        [(> neither 0) 'unclear]
        [(and (> after 0) (= before 0)) 'written]
        [(and (> before 0) (= after 0)) 'not-written]
        [else 'unclear])))

  ;; The server's word that a transaction was committed is not enough: after a
  ;; crash it can give the same number to another, who may have written some
  ;; of the same rows as we would have. So it is unclear when
  ;; - the server says committed, and any row is as before or as neither left
  ;; it, or none says anything;
  ;; - the server does not know, having been replaced or restored, or it is a
  ;; file, and not all rows agree;
  ;; - the changes left every row as it was;
  ;; - the server is a standby, which may lag behind.
  (define (was-written link ticket)
    (unless (ticket? ticket) (assertion-violation 'was-written "not a ticket" ticket))
    (if (not (ticket-transaction ticket))
        (by-evidence link (ticket-rows ticket))
        (let* ([r (car (link-query link "select " started-sql ", pg_is_in_recovery()"))] [same-server? (equal? (ticket-started ticket) (vector-ref r 0))])
          (if (string=? "t" (vector-ref r 1))
              'unclear
              (case (transaction-status link (ticket-transaction ticket))
                [("committed")
                 (let-values ([(after before neither) (count-evidence link (ticket-rows ticket))]) (if (and (> after 0) (= before 0) (= neither 0)) 'written 'unclear))]
                [("aborted") (if same-server? 'not-written (by-evidence link (ticket-rows ticket)))]
                [("in progress") (if same-server? (begin (end-abandoned! link ticket) 'running) (by-evidence link (ticket-rows ticket)))]
                [else (by-evidence link (ticket-rows ticket))])))))

  ;; #f for a number too old to be known, or not given yet.
  (define (transaction-status link transaction)
    (guard (c [(and (failure? c) (equal? "22023" (failure-code c))) #f])
      (vector-ref (car (link-query link "select pg_xact_status(" (bound transaction "xid8") ")")) 0)))

  ;; The server did not hear COMMIT, and waits for a client that is gone,
  ;; with the rows locked.
  (define (end-abandoned! link ticket)
    (link-query link "select pg_terminate_backend(pid) from pg_stat_activity where pid = " (bound (ticket-process ticket) "integer")
      " and backend_start = " (bound (ticket-began ticket) "timestamp with time zone") " and backend_xid = " (bound (ticket-transaction ticket) "xid8") "::xid and state = 'idle in transaction'"))

  (define (read-blockers link process)
    (map (lambda (r)
           (make-blocker (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (vector-ref r 3) (and (vector-ref r 4) (string->number (vector-ref r 4)))))
         (link-query link
           "select b.pid, a.usename, a.application_name, a.state, extract(epoch from a.xact_start)::bigint
            from (select distinct unnest(pg_blocking_pids(" (bound process "integer") ")) as pid) b left join pg_stat_activity a on a.pid = b.pid order by b.pid"))))
