#!tuna
(plugin (database table))
(import (hooks) (options) (only (database statement) dialect-name) (database driver) (database catalogue) (database terms) (database pages) (database held)
        (database session) (database definitions) (database connections))

;; What the grid does with it: replacing before and replaced after other rows take the place of those
;; held, (after N) and (before N) for N more at an end, (dropped INDEXES)
;; for held rows that a page read again further on, as they stood, linked
;; when a result's rows were found in their tables, and
;; about for what is said of them.
(hooks:define-hook changed "Called with a table and what of it changed.")

(options:define-option rows-at-a-time 200 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many rows are read at a time.")
(options:define-option most-rows 20000 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many rows of a table are held before reading on waits to be asked for.")
(options:define-option most-bytes 100000000 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many bytes of values are held of a table before reading on waits to be asked for.")

;; stage is unread, reading before the first rows have come, ready, or
;; failed with a condition in problem. order is () for the key's own.
;; allowance is how often reading on was asked for past the limits, and
;; end the end that rows which cannot be continued were read from.
;; changed-at is when another connection changed the data, if it did, and
;; changed-by what that was.
;; coming is the order and the terms of rows that are being read to
;; replace these, as a pair, or #f. waits are what the user waits for,
;; the last first.
(define-record-type (%table %make-table table?)
  (sealed #t)
  (fields definition-name database schema name marks
          (mutable connection) (mutable relation) (mutable held) (mutable order) (mutable terms)
          (mutable stage) (mutable since) (mutable problem) (mutable counted) (mutable allowance) (mutable end)
          (mutable reading) (mutable read-at) (mutable changed-at) (mutable changed-by) (mutable again-at) (mutable request) (mutable coming) (mutable waits)))

;; Printed whole, a table would bring all its rows with it.
(define-values ()
  (begin
    (record-writer (record-type-descriptor %table) (lambda (r port write) (fprintf port "#<database table ~a:~a>" (connection-name r) (%table-name r))))
    (values)))

(define (%now) (current-time 'time-utc))

(define (make definition-name database schema name)
  (%make-table definition-name database schema name (make-hashtable equal-hash equal?)
    #f #f #f '() '() 'unread (%now) #f #f 1 'first #f #f #f #f #f #f #f '()))

;; The rows a statement gave, as they come. relation lists their columns.
;; It has no schema, and nothing of it is read again.
(define (make-result definition-name database c relation)
  (let ([t (make definition-name database #f (relation-name relation))])
    (%table-connection-set! t c)
    (%table-relation-set! t relation)
    (%table-held-set! t (make-held (make-selection relation '() '())))
    (%table-stage-set! t 'ready)
    t))

(define (result? t) (not (%table-schema t)))

(define (add-result-rows! t rows)
  (let ([page (page-of-rows (held-selection (%table-held t)) rows)])
    (held-add-after! (%table-held t) page)
    (%tell! t (list 'after (page-count page)))))

;; A result's row leads to its own in the table it is from, once that
;; table's key is known, as a foreign key does to another.
(define (set-result-keys! t keys)
  (let ([r (%table-relation t)])
    (set-result-relation! t (make-relation #f (relation-name r) (relation-kind r) #f #f (relation-columns r) #f #f #f keys #f))))

(define (set-result-relation! t relation)
  (%table-relation-set! t relation)
  (%tell! t 'linked))

(define (definition-name t) (%table-definition-name t))
(define (database t) (%table-database t))
(define (schema t) (%table-schema t))
(define (name t) (%table-name t))
(define (marks t) (%table-marks t))
(define (connection t) (%table-connection t))
(define (relation t) (%table-relation t))
(define (held t) (%table-held t))
(define (order t) (%table-order t))
(define (terms t) (%table-terms t))

;; What a change of the order or the filter starts from: one made before
;; the last one's rows are here adds to it.
(define (coming-order t) (cond [(%table-coming t) => car] [else (%table-order t)]))
(define (coming-terms t) (cond [(%table-coming t) => cdr] [else (%table-terms t)]))

(define (coming? t) (and (%table-coming t) #t))

(define-record-type %wait (sealed #t) (fields text since task))

(define (while-waiting t text thunk)
  (let ([w (make-%wait text (%now) (current-task))])
    (dynamic-wind
      void
      (lambda ()
        (%table-waits-set! t (cons w (%table-waits t)))
        (%tell! t 'about)
        (thunk))
      ;; A pause runs the winder too, after which the task goes on.
      (lambda ()
        (unless (memq (task-state (%wait-task w)) '(paused woken))
          (%table-waits-set! t (remq w (%table-waits t))))))))

(define (waiting t) (let ([waits (%table-waits t)]) (and (pair? waits) (cons (%wait-text (car waits)) (%wait-since (car waits))))))

(define (stage t) (%table-stage t))
(define (since t) (%table-since t))
(define (problem t) (%table-problem t))
(define (counted t) (%table-counted t))
(define (read-at t) (%table-read-at t))
(define (changed-at t) (%table-changed-at t))
(define (changed-by t) (%table-changed-by t))
(define (again-at t) (%table-again-at t))
(define (reading? t) (and (%table-reading t) #t))

(define (definition t) (database/definitions:named (%table-definition-name t)))

(define (connection-name t)
  (if (%table-database t) (string-append (%table-definition-name t) "/" (%table-database t)) (%table-definition-name t)))

(define (dialect t)
  (let ([d (definition t)]) (if (and d (eq? 'sqlite (database/definitions:kind d))) 'sqlite 'postgres)))

(define (%tell! t what) (changed t what))

(define (connect! t)
  (let ([c (%table-connection t)])
    (if (and c (memq c (database/connections:all)))
        c
        (let ([c (database/connections:open (or (definition t) (error 'database (format "There is no connection ~a any more" (%table-definition-name t))))
                                            (%table-database t))])
          (%table-connection-set! t c)
          c))))

(define (count t) (let ([h (%table-held t)]) (if h (held-count h) 0)))

(define (size t) (let ([h (%table-held t)]) (if h (held-size h) 0)))

(define (%whole? t) (let ([h (%table-held t)]) (and h (not (selection-continues? (held-selection h))))))

(define (more-before? t) (let ([h (%table-held t)]) (and h (held-more-before? h))))
(define (more-after? t) (let ([h (%table-held t)]) (and h (held-more-after? h))))
(define (all-read? t) (and (%table-held t) (not (more-before? t)) (not (more-after? t))))

(define (full? t)
  (let ([h (%table-held t)] [k (%table-allowance t)])
    (and h (or (fx>= (held-count h) (fx* k (most-rows))) (>= (held-size h) (* k (most-bytes)))))))

(define (estimate t) (and (null? (%table-terms t)) (%table-relation t) (relation-estimate (%table-relation t))))

;; The number of a row, counted from the first, when it is known; else
;; minus its number from the last when that is, else #f.
(define (row-number t i)
  (let ([n (count t)])
    (cond
      [(not (more-before? t)) (fx+ i 1)]
      [(more-after? t) #f]
      [(%table-counted t) => (lambda (all) (- all (- n i 1)))]
      [else (fx- i n)])))

(define (row-key t i)
  (let-values ([(page row) (held-row (%table-held t) i)])
    (let ([key (page-key page row)]) (if (null? key) (list 'unnamed (held-id (%table-held t) i)) key))))

(define (row-index t key)
  (let ([h (%table-held t)])
    (and h
         (if (and (pair? key) (eq? 'unnamed (car key)))
             (let loop ([i 0]) (cond [(fx= i (held-count h)) #f] [(eqv? (cadr key) (held-id h i)) i] [else (loop (fx+ i 1))]))
             (held-index-of h key)))))

(define (row-id t i) (held-id (%table-held t) i))

(define (named-row? key) (and (pair? key) (not (eq? 'unnamed (car key)))))

(define (value t i column) (held-value (%table-held t) i column))
(define (cut t i column) (let-values ([(page row) (held-row (%table-held t) i)]) (page-cut page row column)))

(define (foreign-key-of t column)
  (let ([name (field-name (relation-column (%table-relation t) column))])
    (find (lambda (k) (member name (foreign-key-columns k))) (relation-foreign-keys (%table-relation t)))))

(define (key-column? t column)
  (let ([key (relation-key (%table-relation t))]) (and key (exists (lambda (p) (eqv? column (key-part-index p))) key))))

;; The order as shown: with none asked for, the key's own, in which every
;; column of it goes up.
(define (shown-order t) (%as-shown t (%table-order t)))
(define (coming-shown-order t) (%as-shown t (coming-order t)))

(define (%as-shown t order)
  (let ([relation (%table-relation t)])
    (cond
      [(pair? order) order]
      [(and relation (relation-key relation))
       => (lambda (key)
            (if (for-all key-part-index key) (map (lambda (p) (cons (field-name (relation-column relation (key-part-index p))) #t)) key) '()))]
      [else '()])))

;;; Reading

;; place is first, last, or a list of the key of the row to read those around.
;; Returns whether the row sought was there. The state is changed only once
;; the rows are here, so what is stopped or refused leaves the table as it was.
(define (read! t place order terms)
  (let* ([c (connect! t)] [relation (and (pair? terms) (%table-relation t))] [n (rows-at-a-time)] [whole (fxmax n (if (%whole? t) (count t) 0))]
         [coming (cons order terms)])
    (when (memq (%table-stage t) '(unread failed))
      (%table-stage-set! t 'reading)
      (%table-since-set! t (%now))
      (%table-problem-set! t #f)
      (%tell! t 'about))
    (when (eq? 'lost (database/connections:state c)) (database/connections:reopen! c))
    (%table-coming-set! t coming)
    (let-values ([(relation held there?)
                  (guard (x [#t (when (eq? coming (%table-coming t)) (%table-coming-set! t #f))
                                (unless (%table-held t)
                                  (%table-stage-set! t 'failed)
                                  (%table-problem-set! t (if (and (cancelled? x) (not (failure? (cancelled-reason x)))) #f (if (cancelled? x) (cancelled-reason x) x)))
                                  (%tell! t 'about))
                            (raise x)])
                    (%table-request-set! t (current-task))
                    (database/session:call (database/connections:rows c) t (%reading (%table-schema t) (%table-name t) place order terms n whole)))])
      (when (eq? coming (%table-coming t)) (%table-coming-set! t #f))
      (%tell! t 'replacing)
      (%table-relation-set! t relation)
      (%table-held-set! t held)
      (unless (equal? terms (%table-terms t)) (%table-counted-set! t #f))
      (%table-order-set! t order)
      (%table-terms-set! t terms)
      (%table-end-set! t (if (eq? place 'last) 'last 'first))
      (%table-allowance-set! t 1)
      (%table-reading-set! t #f)
      (%table-stage-set! t 'ready)
      (%table-read-at-set! t (%now))
      (%table-changed-at-set! t #f)
      (%tell! t 'replaced)
      there?)))

(define (%reading schema name place order terms n whole)
  (lambda (link tell)
    (let* ([relation (read-relation link schema name)]
           ;; A column may be gone since the order was chosen.
           [order (filter (lambda (o) (relation-column-index relation (car o))) order)]
           [s (make-selection relation order terms)] [h (make-held s)] [goes-on? (selection-continues? s)])
      (define (from-start! there?) (held-add-after! h (read-first link s (if goes-on? n whole))) (values relation h there?))
      (define (around! key)
        (let ([row (read-row link s key)])
          (cond
            [(fx= 0 (page-count row)) (from-start! #f)]
            [else
             (let ([before (read-before link s (page-first row) (fxmax 1 (fxdiv n 2)))] [after (read-after link s (page-last row) n)])
               (held-add-after! h row)
               (held-add-before! h before)
               (held-add-after! h after)
               (values relation h #t))])))
      (cond
        [(eq? place 'first) (from-start! #t)]
        [(eq? place 'last)
         (unless (selection-has-end? s) (raise (failure-of 'other #f (format "~a has no order, so it has no last row; sort it first" name) #f #f #f)))
         (held-add-after! h (read-last link s (if goes-on? n whole)))
         (values relation h #t)]
        [(not goes-on?) (from-start! #f)]
        [else (around! (car place))]))))

;; The key of the row that terms name, which another table's foreign key
;; may do by columns that are not this one's own key.
(define (find-key t terms)
  (let ([c (connect! t)] [schema (%table-schema t)] [name (%table-name t)])
    (database/session:call (database/connections:lookups c) 'find-key
      (lambda (link tell)
        (let* ([relation (read-relation link schema name)] [found (read-first link (make-selection relation '() terms) 1)])
          (when (fx= 0 (page-count found))
            (raise (failure-of 'missing #f (format "No row of ~a has ~a" name (terms-text (link-dialect link) relation terms)) #f #f #f)))
          (page-key found 0))))))

;; Each term as it is written among others, where one that "and" would
;; tear apart needs brackets.
(define (texts-of dialect relation terms)
  (let ([several? (and (pair? terms) (pair? (cdr terms)))])
    (map (lambda (term)
           (let ([text (term-text dialect relation term)])
             (if (and several? (eq? 'condition (term-operator term)) (not (conjuncts (dialect-name dialect) text)))
                 ;; The line ends a comment the text may finish with.
                 (string-append "(" text (if (commented? (dialect-name dialect) text) "\n)" ")"))
                 text)))
         terms)))

(define (terms-text dialect relation terms)
  (let ([texts (texts-of dialect relation terms)])
    (if (null? texts) "" (fold-left (lambda (all text) (string-append all " and " text)) (car texts) (cdr texts)))))

(define (stop! t)
  (let ([task (if (pair? (%table-waits t)) (%wait-task (car (%table-waits t))) (%table-request t))])
    (and task (not (eq? 'done (task-state task))) (begin (cancel-task task 'quit) #t))))

;; More rows at one end, below or above, one read at a time: a screen
;; drawn meanwhile would ask for the same ones. Those of an order or a
;; filter on its way would go with these, and must not take its place.
(define (read-more! t side)
  (let ([h (%table-held t)] [c (%table-connection t)])
    (when (and h c (not (coming? t)) (not (%table-reading t)) (not (eq? 'lost (database/connections:state c)))
               (if (eq? side 'below) (held-more-after? h) (held-more-before? h)))
      (let ([n (rows-at-a-time)] [s (held-selection h)] [held (held-count h)] [end (%table-end t)])
        (%table-reading-set! t side)
        (database/session:start! (database/connections:rows c) t
          (lambda (link tell)
            (cond
              [(not (selection-continues? s)) (if (eq? end 'last) (read-last link s (fx+ held n)) (read-first link s (fx+ held n)))]
              [(eq? side 'below) (read-after link s (held-last h) n)]
              [else (read-before link s (held-first h) n)]))
          (lambda (how detail)
            (when (eq? h (%table-held t))
              (%table-reading-set! t #f)
              (case how
                [(returned) (%take! t h (car detail) side)]
                [(raised) (%table-problem-set! t detail) (%tell! t 'about) (raise detail)]
                [else (%tell! t 'about)]))))))))

(define (%take! t h page side)
  (cond
    [(not (selection-continues? (held-selection h)))
     (let ([before (held-count h)])
       (held-replace! h page)
       (%tell! t (list 'again before (%table-end t))))]
    [else
     (let* ([ids (map (lambda (i) (held-id h i)) (iota (held-count h)))]
            [older (if (eq? side 'below) (held-add-after! h page) (held-add-before! h page))]
            [n (page-count page)])
       (unless (null? older)
         (%tell! t (list 'dropped (let loop ([ids ids] [i 0]) (cond [(null? ids) '()] [(memv (car ids) older) (cons i (loop (cdr ids) (fx+ i 1)))] [else (loop (cdr ids) (fx+ i 1))])))))
       (%tell! t (list (if (eq? side 'below) 'after 'before) n)))]))

(define (allow-more! t) (%table-allowance-set! t (fx+ 1 (fxmax (%table-allowance t) (fxdiv (count t) (most-rows))))))

(define %counters (make-weak-eq-hashtable))

;; Counting two million rows must hold up neither the rows nor the row
;; view.
(define (%counter c)
  (let ([s (eq-hashtable-ref %counters c #f)])
    (if (and s (memq s (database/connections:sessions c)))
        s
        (let ([s (database/connections:add-counting-session! c)]) (eq-hashtable-set! %counters c s) s))))

(define (count-selection c selection)
  (let ([s (%counter c)])
    (when (eq? 'lost (database/session:state s)) (database/session:reopen! s))
    (database/session:call s #f (lambda (link tell) (count-rows link selection)))))

(define (count! t)
  (let* ([h (%table-held t)] [n (count-selection (%table-connection t) (held-selection h))])
    (when (eq? h (%table-held t))
      (%table-counted-set! t n)
      (%tell! t 'about))
    n))

(define (read-condition-term t text)
  (let ([relation (%table-relation t)])
    (database/session:call (database/connections:lookups (%table-connection t)) #f (lambda (link tell) (read-condition link relation text)))))

(define (note-again! t) (%table-again-at-set! t (%now)))
(define (forget-again! t) (%table-again-at-set! t #f))

;; by says what changed the data, as "your update".
(define (note-changed! t by)
  (when (and (%table-held t) (not (%table-changed-at t)))
    (%table-changed-at-set! t (%now))
    (%table-changed-by-set! t by)
    (%tell! t 'about)))
