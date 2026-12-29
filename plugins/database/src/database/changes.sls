(library (database changes)
  (export take-snapshot snapshot? snapshot-relation snapshot-key snapshot-value snapshot-cut snapshot-cut-length snapshot-version snapshot-differences same-key?

          make-edit make-add make-delete change-with-wanted change-accepting change-showing change-agreeing
          change? change-id change-kind change-relation change-seen change-key change-wanted change-accepted change-expected change-reached change-agreed
          make-given given? given-change given-column
          column-refusal missing-columns changes-problem

          change-statement change-text returned-names gives-key? key-parts

          make-conflict conflict? conflict-change conflict-reason conflict-relation conflict-there conflict-columns
          find-conflict keep-mine same-definition?

          make-alteration alteration? alteration-change alteration-before alteration-now alteration-columns alteration-stamps
          alteration-restless alteration-misses alteration-by)
  (import (chezscheme) (only (sql scanner) next-token token-type token-word token-end)
          (database rows) (database statement) (database driver) (database catalogue) (database pages))

  (define-record-type (snapshot new-snapshot snapshot?)
    (nongenerative)
    (sealed #t)
    (fields relation cut-length key cells version cuts))

  (define (take-snapshot page row)
    (let* ([s (page-selection page)] [relation (selection-relation s)] [version (page-version page row)])
      (new-snapshot relation (selection-cut-length s) (page-key page row)
        (vector-map (lambda (i) (if (field-readable? (relation-column relation i)) (page-value page row i) 'unreadable))
          (list->vector (iota (vector-length (relation-columns relation)))))
        (car version) (cdr version))))

  (define (snapshot-value s index) (vector-ref (snapshot-cells s) index))

  ;; The value's whole length in bytes when only its start is here, else #f.
  (define (snapshot-cut s index) (cond [(assv index (snapshot-cuts s)) => cadr] [else #f]))

  ;; Of a column that may not be read nothing is known.
  (define (snapshot-differences a b)
    (define relation (snapshot-relation a))
    (define (differs? i)
      (or (not (equal? (snapshot-value a i) (snapshot-value b i)))
          (not (equal? (assv i (snapshot-cuts a)) (assv i (snapshot-cuts b))))))
    (map (lambda (i) (field-name (relation-column relation i))) (filter differs? (iota (vector-length (snapshot-cells a))))))

  (define (same-definition? a b)
    (define (shape r)
      (list (relation-kind r) (relation-read-only r) (relation-versioned? r) (relation-conflict-rules? r) (key-shape r)
        (map (lambda (f) (list (field-name f) (field-type f) (field-generated f) (field-readable? f))) (vector->list (relation-columns r)))))
    (equal? (shape a) (shape b)))

  (define (key-shape r)
    (map (lambda (p) (list (key-part-name p) (key-part-index p) (key-part-collation p) (key-part-type p))) (or (relation-key r) '())))

  ;; A column of the same name at another place may be another.
  (define (same-key? a b) (and (relation-key a) (relation-key b) (equal? (key-shape a) (key-shape b))))

  (define-record-type (given new-given given?)
    (nongenerative)
    (sealed #t)
    (fields change column))

  ;; kind is edit, add or delete, and seen the row as it was when the change
  ;; was made, #f for one to add. wanted is a list of (column . value), a
  ;; value being #f for NULL, the symbol default, a given, or what the
  ;; database gives for one: for text someone typed, what read-stored
  ;; answers. accepted has what the database was seen to store in place of
  ;; some of them, and the user agreed to. reached is what read-reached
  ;; answered of it and the user was shown, or #f, and agreed the
  ;; alteration of its row that he agreed to, or #f.
  (define-record-type (change new-change change?)
    (nongenerative)
    (sealed #t)
    (fields id kind relation seen wanted accepted reached agreed))

  (define (change-key c) (and (change-seen c) (snapshot-key (change-seen c))))

  (define (make-given c column)
    (unless (and (change? c) (eq? 'add (change-kind c))) (assertion-violation 'make-given "not a new row" c))
    (unless (relation-column-index (change-relation c) column) (assertion-violation 'make-given "not a column of the new row" column))
    (new-given (change-id c) column))

  (define (column-refusal relation index kind)
    (let ([f (relation-column relation index)])
      (case (field-generated f)
        [(stored virtual) 'generated]
        [(always) 'identity]
        ;; What is told of a column is the right to change it. A row can be
        ;; added without that right.
        [else (and (eq? kind 'edit) (not (field-writable? f)) 'denied)])))

  (define (value? v)
    (or (not v) (string? v) (flonum? v) (bytevector? v) (damaged? v) (eq? v 'default) (given? v)
        (and (integer? v) (exact? v) (<= (- (expt 2 63)) v (- (expt 2 63) 1)))))

  (define (check-wanted who relation kind wanted)
    (unless (and (list? wanted) (for-all (lambda (w) (and (pair? w) (string? (car w)) (value? (cdr w)))) wanted))
      (assertion-violation who "not a list of columns and values" wanted))
    (let loop ([names (map car wanted)])
      (unless (null? names)
        (let ([i (relation-column-index relation (car names))])
          (unless (and i (string=? (car names) (field-name (relation-column relation i)))) (assertion-violation who "not a column of the table" (car names)))
          (when (member (car names) (cdr names)) (assertion-violation who "a column has two values" (car names)))
          (when (column-refusal relation i kind) (assertion-violation who "the column takes no value" (car names))))
        (loop (cdr names)))))

  (define (check-editable who relation)
    (unless (and (relation-key relation) (not (relation-read-only relation)))
      (assertion-violation who "the table's rows cannot be edited" (relation-name relation))))

  (define (make-edit seen wanted)
    (unless (snapshot? seen) (assertion-violation 'make-edit "not a snapshot" seen))
    (check-editable 'make-edit (snapshot-relation seen))
    (when (null? wanted) (assertion-violation 'make-edit "no column is changed" wanted))
    (check-wanted 'make-edit (snapshot-relation seen) 'edit wanted)
    (new-change (gensym) 'edit (snapshot-relation seen) seen wanted '() #f #f))

  (define (make-add relation wanted)
    (unless (relation? relation) (assertion-violation 'make-add "not a relation" relation))
    (check-editable 'make-add relation)
    (check-wanted 'make-add relation 'add wanted)
    (new-change (gensym) 'add relation #f wanted '() #f #f))

  (define (make-delete seen)
    (unless (snapshot? seen) (assertion-violation 'make-delete "not a snapshot" seen))
    (check-editable 'make-delete (snapshot-relation seen))
    (new-change (gensym) 'delete (snapshot-relation seen) seen '() '() #f #f))

  ;; The id is kept, so that what refers to the change's row still does.
  (define (change-with-wanted c wanted)
    (check-wanted 'change-with-wanted (change-relation c) (change-kind c) wanted)
    (when (and (eq? 'edit (change-kind c)) (null? wanted)) (assertion-violation 'change-with-wanted "no column is changed" wanted))
    (new-change (change-id c) (change-kind c) (change-relation c) (change-seen c) wanted
      ;; What was agreed to was for the value it had.
      (filter (lambda (a) (let ([new (assoc (car a) wanted)]) (and new (equal? (cdr new) (cdr (assoc (car a) (change-wanted c))))))) (change-accepted c))
      #f (change-agreed c)))

  (define (change-accepting c column stored)
    (unless (assoc column (change-wanted c)) (assertion-violation 'change-accepting "not a column of the change" column))
    (new-change (change-id c) (change-kind c) (change-relation c) (change-seen c) (change-wanted c)
      (cons (cons column stored) (remp (lambda (a) (string=? column (car a))) (change-accepted c)))
      (change-reached c) (change-agreed c)))

  (define (change-showing c reached)
    (new-change (change-id c) (change-kind c) (change-relation c) (change-seen c) (change-wanted c) (change-accepted c) reached (change-agreed c)))

  (define (change-agreeing c alteration)
    (unless (alteration? alteration) (assertion-violation 'change-agreeing "not an alteration" alteration))
    (unless (eq? (change-id c) (change-id (alteration-change alteration))) (assertion-violation 'change-agreeing "an alteration of another change's row" alteration))
    (new-change (change-id c) (change-kind c) (change-relation c) (change-seen c) (change-wanted c) (change-accepted c) (change-reached c) alteration))

  (define (change-expected c column)
    (cdr (or (assoc column (change-accepted c)) (assoc column (change-wanted c)))))

  ;; A trigger of the table's may still fill them.
  (define (missing-columns c)
    (define relation (change-relation c))
    (define key (or (relation-key relation) '()))
    ;; SQLite numbers the rows of a table whose key is one INTEGER column.
    (define (numbered? i f)
      (and (null? (cdr key)) (eqv? i (key-part-index (car key))) (eq? 'integer (field-bind-type f)) (string-ci=? "integer" (field-type f))))
    (define (required? i)
      (let ([f (relation-column relation i)])
        (and (or (not (field-nullable? f)) (exists (lambda (p) (eqv? i (key-part-index p))) key))
             (not (field-generated f)) (not (numbered? i f)))))
    (define (missing? i)
      (let* ([f (relation-column relation i)] [w (assoc (field-name f) (change-wanted c))])
        (and (required? i)
             (cond
               [w (or (not (cdr w)) (and (eq? 'default (cdr w)) (not (field-default f))))]
               [else (and (eq? 'add (change-kind c)) (not (field-default f)))]))))
    (if (eq? 'delete (change-kind c))
        '()
        (map (lambda (i) (field-name (relation-column relation i))) (filter missing? (iota (vector-length (relation-columns relation)))))))

  (define (row-name c) (list (relation-schema (change-relation c)) (relation-name (change-relation c)) (change-key c)))

  (define (changes-problem changes)
    (let loop ([changes changes] [added '()] [lost (make-hashtable equal-hash equal?)])
      (if (null? changes)
          #f
          (let ([c (car changes)])
            (cond
              [(exists (lambda (w) (and (given? (cdr w)) (not (memq (given-change (cdr w)) added)))) (change-wanted c)) (cons c 'needs-new-row)]
              [(and (change-seen c) (hashtable-ref lost (row-name c) #f)) => (lambda (why) (cons c why))]
              [else
               (case (change-kind c)
                 [(delete) (hashtable-set! lost (row-name c) 'deleted)]
                 [(edit) (when (gives-key? c) (hashtable-set! lost (row-name c) 'unknown-key))])
               (loop (cdr changes) (if (eq? 'add (change-kind c)) (cons (change-id c) added) added) lost)])))))

  (define (key-then changes c)
    (define (after key earlier)
      (map (lambda (part v) (if (assoc (key-part-name part) (change-wanted earlier)) (change-expected earlier (key-part-name part)) v))
        (relation-key (change-relation c)) key))
    (let loop ([changes changes] [key (change-key c)])
      (cond
        [(or (not key) (null? changes) (eq? (change-id c) (change-id (car changes)))) key]
        [(and (eq? 'edit (change-kind (car changes))) (equal? (row-name c) (row-name (car changes)))) (loop (cdr changes) (after key (car changes)))]
        [else (loop (cdr changes) key)])))

  (define (postgres? dialect) (eq? 'postgres (dialect-name dialect)))

  ;; The schema stands before the table's name, or a table of the same name
  ;; earlier in the search path would be written to. SQLite looks in main
  ;; before anything but the session's own temporary tables.
  (define (written-table dialect relation)
    (define (name s) (written-name dialect s))
    (cond
      [(and (not (postgres? dialect)) (string=? "main" (relation-schema relation))) (name (relation-name relation))]
      [else (list (name (relation-schema relation)) "." (name (relation-name relation)))]))

  (define (only-parts dialect relation) (if (and (postgres? dialect) (eq? 'table (relation-kind relation))) "only " ""))

  (define (named-column relation name) (relation-column relation (relation-column-index relation name)))

  (define (type-for dialect relation name) (and (postgres? dialect) (field-bind-type (named-column relation name))))

  (define (value-parts dialect relation name v)
    (cond
      [(not (eq? v 'default)) (bound v (type-for dialect relation name))]
      [(postgres? dialect) "default"]
      [(field-default (named-column relation name)) => default-parts]
      [else (bound #f #f)]))

  ;; SQLite takes a default that is only a name for the name's letters. In
  ;; a statement it would be a column.
  (define (default-parts text)
    (let ([t (next-token text 0 'sqlite #f #f)])
      (cond
        [(not (fx= (token-end t) (string-length text))) (list "(" text ")")]
        [(and (eq? 'quoted (token-type t)) (fx> (string-length text) 1)) (bound (unquoted text) #f)]
        [(and (eq? 'word (token-type t)) (not (member (token-word text t) '("null" "true" "false" "current_time" "current_date" "current_timestamp"))))
         (bound text #f)]
        [else (list "(" text ")")])))

  (define (unquoted text)
    (let ([mark (string-ref text 0)] [end (fx- (string-length text) 1)])
      (let loop ([i 1] [chars '()])
        (cond
          [(fx>= i end) (list->string (reverse chars))]
          [(char=? mark (string-ref text i)) (loop (fx+ i 2) (cons mark chars))]
          [else (loop (fx+ i 1) (cons (string-ref text i) chars))]))))

  ;; PostgreSQL finds no type for these where they are only written.
  (define (needs-type? relation part)
    (let ([type (key-part-type part)] [i (key-part-index part)])
      (and type (or (and i (field-composite? (relation-column relation i)))
                    (and (fx> (string-length type) 3) (string=? "reg" (substring type 0 3)))))))

  ;; The condition that names one row. A collation says how texts compare.
  (define key-parts
    (case-lambda
      [(dialect relation key) (key-parts dialect relation key #f)]
      [(dialect relation key resolve)
       (join " and "
         (map (lambda (part v)
                (list (written-name dialect (key-part-name part))
                  (if (and (key-part-collation part) (not (number? v))) (list " collate " (quote-name (key-part-collation part))) "")
                  " = " (if (given? v) (resolve v (key-part-type part)) (bound v (key-part-type part)))
                  (if (needs-type? relation part) (list "::" (key-part-type part)) "")))
              (relation-key relation) key))]))

  (define (gives-key? c)
    (exists
      (lambda (part)
        (let ([w (assoc (key-part-name part) (change-wanted c))] [i (key-part-index part)])
          (or (and w (eq? 'default (cdr w)))
              (and i (memq (field-generated (relation-column (change-relation c) i)) '(stored virtual)) #t))))
      (relation-key (change-relation c))))

  ;; The key of a row that is new, or whose key is set, is returned: a trigger
  ;; can store another, and read by the typed one another row could stand
  ;; there. What a later change takes of a new row. And what a default came
  ;; to, where a later change writes the same row, which is then compared.
  (define (returned-names changes c)
    (define relation (change-relation c))
    (define key (map key-part-name (relation-key relation)))
    (define (written-again?)
      (let ([rest (memq c changes)])
        (and rest (exists (lambda (other) (and (change-seen other) (equal? (row-name c) (row-name other)))) (cdr rest)))))
    (define (defaulted)
      (map car
        (filter (lambda (w) (and (eq? 'default (cdr w)) (not (member (car w) key)) (field-readable? (named-column relation (car w)))))
          (change-wanted c))))
    (case (change-kind c)
      [(delete) '()]
      [(edit)
       (append (if (or (gives-key? c) (exists (lambda (w) (member (car w) key)) (change-wanted c))) key '())
         (if (written-again?) (defaulted) '()))]
      [else
       (fold-left
         (lambda (names other)
           (fold-left
             (lambda (names w)
               (let ([g (cdr w)])
                 (if (and (given? g) (eq? (change-id c) (given-change g)) (not (member (given-column g) names)))
                     (append names (list (given-column g)))
                     names)))
             names (change-wanted other)))
         key changes)]))

  ;; An explicit ABORT overrides what SQLite's schema says of a conflict, by
  ;; which it could delete another row to make room. It overrides what
  ;; triggers say as well, such as INSERT OR IGNORE, so it stands only where
  ;; there is something to override.
  (define (change-statement dialect c key returned resolve)
    (define relation (change-relation c))
    (define table (written-table dialect relation))
    (define wanted (change-wanted c))
    (define or-abort (if (relation-conflict-rules? relation) "or abort " ""))
    (define returning (if (null? returned) "" (list "\nreturning " (join ", " (map (lambda (n) (written-name dialect n)) returned)))))
    (define (value w) (if (given? (cdr w)) (resolve (cdr w) (type-for dialect relation (car w))) (value-parts dialect relation (car w) (cdr w))))
    (define (name w) (written-name dialect (car w)))
    (case (change-kind c)
      [(edit)
       (list "update " or-abort (only-parts dialect relation) table "\n   set "
         (join ",\n       " (map (lambda (w) (list (name w) " = " (value w))) wanted))
         "\n where " (key-parts dialect relation key resolve)
         returning)]
      [(add)
       (let ([wanted (remp (lambda (w) (eq? 'default (cdr w))) wanted)])
         (list "insert " or-abort "into " table " "
           (if (null? wanted)
               "default values"
               (list "(" (join ", " (map name wanted)) ")\nvalues (" (join ", " (map value wanted)) ")"))
           returning))]
      [else (list "delete from " (only-parts dialect relation) table "\n where " (key-parts dialect relation key resolve))]))

  (define (change-text dialect changes c)
    (let* ([givens '()]
           [parts (change-statement dialect c (key-then changes c) (returned-names changes c)
                    (lambda (g type)
                      (unless (member-given g givens) (set! givens (append givens (list g))))
                      (format "$~a" (member-given g givens))))])
      (values (statement-text dialect parts) givens)))

  (define (member-given g givens)
    (let loop ([givens givens] [n 1])
      (cond
        [(null? givens) #f]
        [(and (eq? (given-change g) (given-change (car givens))) (string=? (given-column g) (given-column (car givens)))) n]
        [else (loop (cdr givens) (fx+ n 1))])))

  ;; there is #f where there is no row, and where a table that has another key
  ;; cannot tell which it is.
  (define-record-type conflict (nongenerative) (sealed #t) (fields change reason relation there columns))

  (define (find-conflict c there)
    (let ([seen (change-seen c)])
      (cond
        [(not seen) #f]
        [(not there) (make-conflict c 'gone (change-relation c) #f '())]
        [(not (same-definition? (snapshot-relation seen) (snapshot-relation there))) (make-conflict c 'definition (snapshot-relation there) there '())]
        [else (let ([columns (snapshot-differences seen there)]) (and (pair? columns) (make-conflict c 'changed (change-relation c) there columns)))])))

  (define (check-still-taken relation kind wanted)
    (unless (and (relation-key relation) (not (relation-read-only relation)))
      (raise (failure-of 'missing #f (format "the rows of ~a cannot be edited any more" (relation-name relation)) #f #f #f)))
    (for-each
      (lambda (w)
        (let ([i (relation-column-index relation (car w))])
          (unless (and i (string=? (car w) (field-name (relation-column relation i))) (not (column-refusal relation i kind)))
            (raise (failure-of 'missing #f (format "~a has no column ~a any more that takes a value" (relation-name relation) (car w)) #f #f #f)))))
      wanted))

  ;; A column of needed waits for a value, so what stands there does not do
  ;; for it.
  (define keep-mine
    (case-lambda
      [(conflict) (keep-mine conflict '())]
      [(conflict needed)
    (let* ([c (conflict-change conflict)] [relation (conflict-relation conflict)] [there (conflict-there conflict)])
      (define (there-already? w)
        (let ([i (relation-column-index relation (car w))])
          (and i (not (member (car w) needed)) (not (snapshot-cut there i)) (equal? (cdr w) (snapshot-value there i)))))
      (define (again wanted)
        (new-change (change-id c) (change-kind c) relation there wanted (change-accepted c) #f #f))
      (check-still-taken relation (change-kind c) (change-wanted c))
      (case (change-kind c)
        [(add) (again (change-wanted c))]
        [(delete) (and there (again '()))]
        [else
         (let ([wanted (if there (remp there-already? (change-wanted c)) '())])
           (and (pair? wanted) (again wanted)))]))]))

  ;; Whether a row that an earlier change altered is still the same one nobody
  ;; can tell: a trigger that keeps a list in order puts another under its
  ;; key. A time of the save is another at each, and a row that comes back as
  ;; yet another from the second time on can never be agreed to, so its change
  ;; needs a save of its own.
  (define-record-type alteration
    (nongenerative)
    (sealed #t)
    (fields change before now columns stamps by misses restless)))
