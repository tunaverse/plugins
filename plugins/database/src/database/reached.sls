(library (database reached)
  (export read-reached read-touched reached-tallies reached? reached-foreign-key reached-action reached-count)
  (import (chezscheme) (database statement) (database driver) (database catalogue) (database terms) (database changes) (database measured))

  (define-record-type reached (nongenerative) (sealed #t) (fields foreign-key action verb count))

  ;; Keys that lead back to where they began could be followed for ever,
  ;; and each step's condition holds those of all before it.
  (define most-steps 8)

  (define (not-followed k action verb)
    (make-reached k action verb (failure-of 'other #f "what these rows reach in turn was not counted" #f #f #f)))

  (define (table-name relation) (cons (relation-schema relation) (relation-name relation)))

  (define (out-of-reach before relation columns)
    (filter
      (lambda (c)
        (and (equal? (table-name relation) (table-name (change-relation c)))
             (or (eq? 'delete (change-kind c))
                 (and (eq? 'edit (change-kind c)) (exists (lambda (w) (member (car w) columns)) (change-wanted c))))))
      before))

  ;; A count from which row security may hide some rows says so: a foreign key
  ;; does not heed that. It can take as long as reading the tables does.
  (define (read-reached link changes change)
    (define dialect (link-dialect link))
    (define before (let loop ([changes changes]) (if (or (null? changes) (eq? (change-id change) (change-id (car changes)))) '() (cons (car changes) (loop (cdr changes))))))
    (define (row-is relation key) (list "(" (key-parts dialect relation key) ")"))

    (define (hides-rows? relation)
      (and (eq? 'postgres (dialect-name dialect))
           (string=? "t" (vector-ref (car (link-query link "select row_security_active(c.oid) from pg_class c join pg_namespace n on n.oid = c.relnamespace
                                                             where n.nspname = " (bound (relation-schema relation) "text") " and c.relname = " (bound (relation-name relation) "text")))
                                     0))))

    (define (count-where relation condition)
      (attempt
        (lambda ()
          (when (hides-rows? relation)
            (raise (failure-of 'denied #f (format "some rows of ~a may be hidden from you" (relation-name relation)) #f #f #f)))
          (let ([n (vector-ref (car (link-query link "select count(*) from " (table-source dialect relation) " where " condition)) 0)])
            (if (string? n) (string->number n) n)))))

    (define (own-names relation names)
      (map (lambda (n) (let ([i (relation-column-index relation n)]) (and i (field-name (relation-column relation i))))) names))

    (define (follow relation condition effect steps counted)
      (define (action-of k)
        (cond
          [(eq? effect 'deleted) (foreign-key-on-delete k)]
          [(exists (lambda (n) (member n effect)) (own-names relation (foreign-key-other-columns k))) (foreign-key-on-update k)]
          [else #f]))
      (define (by-key k action)
        (let ([child (attempt (lambda () (read-relation link (foreign-key-schema k) (foreign-key-table k))))]
              [verb (cond
                      [(string=? action "refuse") #f]
                      [(and (eq? effect 'deleted) (string=? action "cascade")) 'delete]
                      [else 'update])])
          (if (failure? child)
              (list (make-reached k action verb child))
              (let* ([names (own-names child (foreign-key-columns k))]
                     [left-out (append
                                 (map cdr (filter (lambda (c) (equal? (table-name child) (car c))) counted))
                                 (map (lambda (c) (row-is child (change-key c))) (out-of-reach before child names)))]
                     [condition (list (referring dialect relation child (foreign-key-other-columns k) names condition)
                                  (map (lambda (c) (list " and (" c ") is not true")) left-out))]
                     [n (count-where child condition)])
                (cond
                  [(eqv? n 0) '()]
                  [(or (failure? n) (string=? action "refuse")) (list (make-reached k action verb n))]
                  [(fx= steps 0) (list (make-reached k action verb n) (not-followed k action verb))]
                  [else
                   (cons (make-reached k action verb n)
                     (follow child condition (if (and (eq? effect 'deleted) (string=? action "cascade")) 'deleted names) (fx- steps 1)
                       (cons (cons (table-name child) condition) counted)))])))))
      (apply append
        (map (lambda (k)
               (let ([action (action-of k)])
                 (if action (by-key k (if (member action '("no action" "restrict")) "refuse" action)) '())))
             (read-referrers link (relation-schema relation) (relation-name relation)))))

    ;; A table that is locked, or that the user may not read, is told of in
    ;; place of its count. In a transaction PostgreSQL would take nothing
    ;; more after that.
    (define (attempt thunk)
      (define (tried) (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted)))) c]) (thunk)))
      (if (and (eq? 'postgres (dialect-name dialect)) (eq? 'open (link-transaction link)))
          (begin
            (link-run link "savepoint tuna_count")
            (let ([found (tried)])
              (when (failure? found) (link-run link "rollback to savepoint tuna_count"))
              (link-run link "release savepoint tuna_count")
              found))
          (tried)))

    (let ([relation (change-relation change)])
      (define (start effect)
        (let ([own (row-is relation (change-key change))])
          (follow relation own effect most-steps (list (cons (table-name relation) own)))))
      (case (change-kind change)
        [(add) '()]
        [(delete) (start 'deleted)]
        [else
         (start
           (map car
             (remp (lambda (w) (equal? (cdr w) (snapshot-value (change-seen change) (relation-column-index relation (car w)))))
               (change-wanted change))))])))

;; True as well where that cannot be followed to the end, as through a table
;; the user may not read or one that may hide rows from him.
  (define (read-touched link change touched kept)
    (define dialect (link-dialect link))
    (define (once key read)
      (or (hashtable-ref kept key #f) (let ([found (read)]) (hashtable-set! kept key found) found)))
    (define (referrers relation)
      (once (list 'referrers (relation-schema relation) (relation-name relation))
        (lambda () (read-referrers link (relation-schema relation) (relation-name relation)))))
    (define (relation-named schema name)
      (once (list 'relation schema name) (lambda () (read-relation link schema name))))
    (define (hides? relation)
      (and (eq? 'postgres (dialect-name dialect))
           (string=? "t" (once (list 'hides (relation-schema relation) (relation-name relation))
                           (lambda ()
                             (vector-ref (car (link-query link "select row_security_active(c.oid) from pg_class c join pg_namespace n on n.oid = c.relnamespace
                                                                 where n.nspname = " (bound (relation-schema relation) "text") " and c.relname = " (bound (relation-name relation) "text")))
                               0))))))
    (define (names-of relation columns)
      (map (lambda (n) (let ([i (relation-column-index relation n)]) (and i (field-name (relation-column relation i))))) columns))
    (define (acting relation effect)
      (filter values
        (map (lambda (k)
               (let ([action (cond
                               [(eq? effect 'deleted) (foreign-key-on-delete k)]
                               [(exists (lambda (n) (member n effect)) (names-of relation (foreign-key-other-columns k))) (foreign-key-on-update k)]
                               [else #f])])
                 (and (member action '("cascade" "set null" "set default")) (cons k action))))
             (referrers relation))))
    (define (any-where relation condition)
      (pair? (link-query link "select 1 from " (table-source dialect relation) " where " condition " limit 1")))
    ;; seen has the conditions of the rows looked at before, by table, which
    ;; rows that refer in a ring would meet again.
    (define (walk relation condition effect steps seen)
      (exists
        (lambda (found)
          (let* ([k (car found)]
                 [child (relation-named (foreign-key-schema k) (foreign-key-table k))]
                 [names (names-of child (foreign-key-columns k))]
                 [effect (if (and (eq? effect 'deleted) (string=? "cascade" (cdr found))) 'deleted names)]
                 [met (list (referring dialect relation child (foreign-key-other-columns k) names condition)
                        (map (lambda (s) (list " and (" (cdr s) ") is not true")) (filter (lambda (s) (equal? (table-name child) (car s))) seen)))])
            (or (hides? child)
                (any-where child (list "(" met ") and (" (touched child) ")"))
                (and (pair? (acting child effect))
                     (any-where child met)
                     (or (fx= steps 0) (walk child met effect (fx- steps 1) (cons (cons (table-name child) met) seen)))))))
        (acting relation effect)))
    (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted)))) #t])
      (let* ([relation (change-relation change)] [own (list "(" (key-parts dialect relation (change-key change)) ")")])
        (walk relation own 'deleted most-steps (list (cons (table-name relation) own))))))

  ;; A foreign key compares a child as its parent's column does, which a query
  ;; does not by itself: PostgreSQL keeps the blanks at the end of a text that
  ;; is not char, and SQLite does not take a number in a column without a type
  ;; for its text. In SQLite the column on the left says how texts compare.
  (define (referring dialect relation child referred names condition)
    (define (column table name) (relation-column table (relation-column-index table name)))
    (define (as-parent name parent)
      (let ([own (column child name)] [type (field-bind-type (column relation parent))] [parts (field-parts child name)])
        (cond
          [(and (equal? type "bpchar") (not (equal? type (field-bind-type own)))) (list parts "::bpchar")]
          [(and (eq? type 'text) (or (eq? 'none (field-bind-type own)) (string-ci=? "any" (field-type own))))
           (list "case when typeof(" parts ") in ('integer', 'real') then cast(" parts " as text) else " parts " end")]
          [else parts])))
    (if (eq? 'postgres (dialect-name dialect))
        (list "(" (join ", " (map as-parent names referred)) ") in (select "
          (join ", " (map (lambda (n) (field-parts relation n)) referred)) " from " (table-source dialect relation) " where " condition ")")
        (list "exists (with tuna_parent (" (join ", " (map (lambda (i) (format "p~a" i)) (iota (length referred)))) ") as materialized (select "
          (join ", " (map (lambda (n) (field-parts relation n)) referred)) " from " (table-source dialect relation) " where " condition ") select 1 from tuna_parent where "
          (join " and " (map (lambda (n parent i) (list "tuna_parent.p" (number->string i) " = " (as-parent n parent))) names referred (iota (length names)))) ")")))

  (define (reached-tallies found)
    (fold-right (lambda (r rest)
                  (let ([k (reached-foreign-key r)])
                    (if (and (reached-verb r) (not (failure? (reached-count r))))
                        (cons (make-tally (cons (foreign-key-schema k) (foreign-key-table k)) (reached-verb r) (reached-count r)) rest)
                        rest)))
      '() found)))
