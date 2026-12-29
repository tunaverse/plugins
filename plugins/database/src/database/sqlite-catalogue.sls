(library (database sqlite-catalogue)
  (export sqlite-catalogue)
  (import (chezscheme) (only (sql scanner) scan-tokens significant-token? token-word) (database statement) (database driver) (database catalogue))

  (define (text v) (bound v #f))

  (define (missing schema name)
    (raise (failure-of 'missing #f (format "there is no table or view ~a in ~a" name schema) #f #f #f)))

  (define (tolerating default thunk)
    (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted locked)))) (default)]) (thunk)))

  (define (databases link)
    (list (make-database-info (cond [(assq 'path (link-about link)) => cdr] [else "main"]) #f #f #t #t)))

  (define (schemas link)
    (map (lambda (r) (make-schema (vector-ref r 0) #f #f #t))
         (link-query link "select name from pragma_database_list where name <> 'temp' order by seq")))

  (define (master schema) (list (quote-name schema) ".sqlite_schema"))

  (define own-names "name not like 'sqlite\\_%' escape '\\'")

  ;; pragma_table_list says which tables are virtual and which hold a
  ;; virtual one's data, but fails as a whole where one of them is broken.
  (define (tables link schema)
    (tolerating
      (lambda ()
        (link-query link "select name, case when sql like 'create virtual%' then 'virtual' else type end, 0
                          from " (master schema) " where type in ('table', 'view') and " own-names " order by name"))
      (lambda ()
        (link-query link "select name, type, wr from pragma_table_list where schema = " (text schema) " and " own-names " order by name"))))

  (define (kind-of type)
    (cdr (assoc type '(("table" . table) ("view" . view) ("virtual" . virtual-table) ("shadow" . shadow-table)))))

  ;; Counts are there only since someone ran ANALYZE; the first number of
  ;; any index's line is the table's.
  (define (counts link schema)
    (tolerating
      (lambda () '())
      (lambda ()
        (map (lambda (r)
               (cons (vector-ref r 0)
                 (let ([words (vector-ref r 1)])
                   (let loop ([i 0])
                     (if (and (fx< i (string-length words)) (char<=? #\0 (string-ref words i) #\9))
                         (loop (fx+ i 1))
                         (string->number (substring words 0 i)))))))
             (link-query link "select tbl, max(stat) from " (quote-name schema) ".sqlite_stat1 where tbl is not null group by tbl")))))

  (define (objects link schema)
    (let ([known (make-hashtable string-hash string=?)])
      (for-each (lambda (count) (hashtable-set! known (car count) (cdr count))) (counts link schema))
      (map (lambda (r)
             (let ([name (vector-ref r 0)] [kind (kind-of (vector-ref r 1))])
               (make-object schema name kind name #f (and (eq? kind 'table) (hashtable-ref known name #f)) #f #t #f)))
           (tables link schema))))

  (define (every-object link)
    (apply append (map (lambda (s) (objects link (schema-name s))) (schemas link))))

  (define (integer-type? type) (string-ci=? type "integer"))

  ;; SQLite's rule, by which it converts what is written to a column.
  (define (affinity type)
    (define (holds? part)
      (let ([type (string-upcase type)] [n (string-length part)])
        (let loop ([i 0])
          (and (fx<= (fx+ i n) (string-length type)) (or (string=? part (substring type i (fx+ i n))) (loop (fx+ i 1)))))))
    (cond
      [(holds? "INT") 'integer]
      [(or (holds? "CHAR") (holds? "CLOB") (holds? "TEXT")) 'text]
      [(or (string=? type "") (holds? "BLOB")) 'none]
      [(or (holds? "REAL") (holds? "FLOA") (holds? "DOUB")) 'real]
      [else 'numeric]))

  ;; The columns as rows of name, type, not null, default, place in the
  ;; primary key and hidden, less those a virtual table hides.
  (define (columns link schema name)
    (link-query link
      "select name, type, \"notnull\", dflt_value, pk, hidden from pragma_table_xinfo(" (text name) ", " (text schema) ") where hidden <> 1 order by cid"))

  (define (row->field r)
    (let ([generated (case (vector-ref r 5) [(2) 'virtual] [(3) 'stored] [else #f])])
      (make-field (vector-ref r 0) (vector-ref r 1) (affinity (vector-ref r 1)) #t #t #f (eqv? 0 (vector-ref r 2)) (vector-ref r 3)
        generated #t (not generated) #f #f)))

  (define (indexes-of link schema name)
    (link-query link "select name, \"unique\", origin, partial from pragma_index_list(" (text name) ", " (text schema) ")"))

  (define (index-parts link schema index)
    (link-query link "select cid, name, coll from pragma_index_xinfo(" (text index) ", " (text schema) ") where key = 1 order by seqno"))

  ;; An index compares by its own collation, which can tell apart what the
  ;; column's does not, so each part says it.
  (define (key-of link schema name without-rowid? rows)
    (define names (map (lambda (r) (vector-ref r 0)) rows))
    (define (position column)
      (let loop ([names names] [i 0])
        (cond [(null? names) #f] [(string=? (car names) column) i] [else (loop (cdr names) (fx+ i 1))])))
    (define (never-null? r) (or without-rowid? (not (eqv? 0 (vector-ref r 2)))))
    (define primary (filter (lambda (r) (> (vector-ref r 4) 0)) rows))
    (define indexes (indexes-of link schema name))
    (define (parts index)
      (let ([parts (index-parts link schema (vector-ref index 0))])
        (and (pair? parts)
             (for-all (lambda (p) (and (vector-ref p 1) (position (vector-ref p 1)) (never-null? (list-ref rows (position (vector-ref p 1)))))) parts)
             (map (lambda (p) (make-key-part (vector-ref p 1) (position (vector-ref p 1)) (vector-ref p 2) #f)) parts))))
    (define (index-key origin)
      (exists
        (lambda (index)
          (and (eqv? 1 (vector-ref index 1)) (string=? origin (vector-ref index 2)) (eqv? 0 (vector-ref index 3)) (parts index)))
        indexes))
    (cond
      ;; An INTEGER PRIMARY KEY is the rowid under another name, unless it
      ;; has an index of its own, as one declared DESC does.
      [(and (not without-rowid?) (= (length primary) 1) (integer-type? (vector-ref (car primary) 1))
            (not (exists (lambda (index) (string=? "pk" (vector-ref index 2))) indexes)))
       (list (make-key-part (vector-ref (car primary) 0) (position (vector-ref (car primary) 0)) #f #f))]
      [(index-key "pk")]
      [(index-key "u")]
      [(index-key "c")]
      [without-rowid? #f]
      [(find (lambda (word) (not (exists (lambda (name) (string-ci=? word name)) names))) '("_rowid_" "rowid" "oid"))
       => (lambda (word) (list (make-key-part word #f #f #f)))]
      [else #f]))

  (define (primary-key link schema name)
    (map (lambda (r) (vector-ref r 0))
         (link-query link "select name from pragma_table_xinfo(" (text name) ", " (text schema) ") where pk > 0 order by pk")))

  ;; From rows of table, key number, other table, column, other column and
  ;; the two actions, those of one key after each other.
  (define (rows->foreign-keys link schema rows)
    (define (same-key? a b) (and (string=? (vector-ref a 0) (vector-ref b 0)) (eqv? (vector-ref a 1) (vector-ref b 1))))
    (define (foreign-key first from to)
      (make-foreign-key #f schema (vector-ref first 0) from schema (vector-ref first 2)
        ;; One that names no columns means the primary key.
        (if (memq #f to) (primary-key link schema (vector-ref first 2)) to)
        (string-downcase (vector-ref first 6)) (string-downcase (vector-ref first 5))))
    (let next-key ([rows rows] [keys '()])
      (if (null? rows)
          (reverse keys)
          (let next-column ([rest (cdr rows)] [from (list (vector-ref (car rows) 3))] [to (list (vector-ref (car rows) 4))])
            (if (and (pair? rest) (same-key? (car rows) (car rest)))
                (next-column (cdr rest) (cons (vector-ref (car rest) 3) from) (cons (vector-ref (car rest) 4) to))
                (next-key rest (cons (foreign-key (car rows) (reverse from) (reverse to)) keys)))))))

  (define key-columns "id, f.\"table\", f.\"from\", f.\"to\", f.on_update, f.on_delete")

  (define (foreign-keys-of link schema name)
    (rows->foreign-keys link schema
      (link-query link "select " (text name) ", f." key-columns " from pragma_foreign_key_list(" (text name) ", " (text schema) ") f order by f.id, f.seq")))

  ;; Where one table is broken, each is read by itself and that one is left
  ;; out.
  (define (foreign-keys-where link schema condition)
    (tolerating
      (lambda ()
        (apply append
          (map (lambda (r) (tolerating (lambda () '()) (lambda () (foreign-keys-of link schema (vector-ref r 0)))))
               (link-query link "select name from " (master schema) " where type = 'table' and " own-names " order by name"))))
      (lambda ()
        (rows->foreign-keys link schema
          (link-query link "select t.name, f." key-columns " from " (master schema) " t join pragma_foreign_key_list(t.name, " (text schema) ") f
                            where t.type = 'table'" condition " order by t.name, f.id, f.seq")))))

  (define (table-row link schema name)
    (let ([rows (tables link schema)])
      (or (find (lambda (r) (string-ci=? name (vector-ref r 0))) rows) (missing schema name))))

  (define (relation link schema asked)
    (let* ([r (table-row link schema asked)] [name (vector-ref r 0)] [kind (kind-of (vector-ref r 1))] [rows (columns link schema name)]
           [stored? (memq kind '(table shadow-table))])
      (let ([key (and stored? (key-of link schema name (eqv? 1 (vector-ref r 2)) rows))])
        (make-relation schema name kind #f (estimate link schema name) (list->vector (map row->field rows)) key #f #f
          (if stored? (foreign-keys-of link schema name) '())
          (cond [(eq? kind 'shadow-table) kind] [key #f] [stored? 'no-key] [else kind])
          (and (eq? kind 'table) (conflict-rules? link schema name))))))

  (define (conflict-rules? link schema name)
    (let ([sql (vector-ref (car (link-query link "select sql from " (master schema) " where type = 'table' and name = " (text name))) 0)])
      (let loop ([words (map (lambda (t) (token-word sql t)) (filter significant-token? (scan-tokens sql 'sqlite)))])
        (and (pair? words) (pair? (cdr words))
             (or (and (equal? "on" (car words)) (equal? "conflict" (cadr words))) (loop (cdr words)))))))

  ;; SQLite keeps no list of the keys that refer to a table, so each
  ;; table's own are read.
  (define (referrers link schema name)
    (filter (lambda (k) (string-ci=? name (foreign-key-other-table k)))
            (foreign-keys-where link schema
              (list " and exists (select 1 from pragma_foreign_key_list(t.name, " (text schema) ") g where g.\"table\" = " (text name) " collate nocase)"))))

  (define (size-of link schema name)
    (tolerating (lambda () #f)
      (lambda ()
        (vector-ref (car (link-query link "select sum(pgsize) from dbstat(" (text schema) ") where name = " (text name) " and aggregate = true")) 0))))

  (define (indexes link schema name)
    (map (lambda (r)
           (let ([index (vector-ref r 0)])
             (make-index index
               (or (let ([sql (link-query link "select sql from " (master schema) " where type = 'index' and name = " (text index))])
                     (and (pair? sql) (vector-ref (car sql) 0)))
                   (string-append (if (string=? "pk" (vector-ref r 2)) "PRIMARY KEY (" "UNIQUE (")
                     (apply string-append (join ", " (map (lambda (p) (written-name sqlite-dialect (vector-ref p 1))) (index-parts link schema index))))
                     ")"))
               #f (string=? "pk" (vector-ref r 2)) (eqv? 1 (vector-ref r 1)) #t (eqv? 1 (vector-ref r 3)) (size-of link schema index) #f)))
         (indexes-of link schema name)))

  ;; Checks and the names of constraints are only in the CREATE statement.
  (define (constraints link schema name)
    (define (named columns) (apply string-append (join ", " (map (lambda (c) (written-name sqlite-dialect c)) columns))))
    (let ([primary (primary-key link schema name)])
      (append
        (if (null? primary) '() (list (make-constraint #f 'primary-key (format "PRIMARY KEY (~a)" (named primary)) #t)))
        (map (lambda (r)
               (make-constraint #f 'unique
                 (format "UNIQUE (~a)" (named (map (lambda (p) (vector-ref p 1)) (index-parts link schema (vector-ref r 0))))) #t))
             (filter (lambda (r) (string=? "u" (vector-ref r 2))) (indexes-of link schema name)))
        (map (lambda (k)
               (make-constraint #f 'foreign-key
                 (format "FOREIGN KEY (~a) REFERENCES ~a (~a) ON DELETE ~a" (named (foreign-key-columns k))
                   (written-name sqlite-dialect (foreign-key-other-table k)) (named (foreign-key-other-columns k))
                   (string-upcase (foreign-key-on-delete k)))
                 #t))
             (foreign-keys-of link schema name)))))

  (define (triggers link schema name)
    (map (lambda (r) (make-trigger (vector-ref r 0) (vector-ref r 1) #t))
         (link-query link "select name, sql from " (master schema) " where type = 'trigger' and tbl_name = " (text name) " collate nocase order by name")))

  (define (definition link schema name)
    (let ([rows (link-query link
                  "select sql from " (master schema) " where tbl_name = " (text name) " collate nocase and sql is not null
                   order by type not in ('table', 'view'), name")])
      (when (null? rows) (missing schema name))
      (apply string-append (join "\n" (map (lambda (r) (string-append (vector-ref r 0) ";")) rows)))))

  (define (sizes link schema name)
    (let* ([table (size-of link schema name)]
           [indexes (map (lambda (r) (or (size-of link schema (vector-ref r 0)) 0)) (indexes-of link schema name))]
           [indexes (apply + indexes)])
      (make-sizes table indexes (and table (+ table indexes)))))

  (define (estimate link schema name)
    (cond [(assoc name (counts link schema)) => cdr] [else #f]))

  ;; One table that cannot be read, as a virtual one whose module is not
  ;; there, makes a query over all of them fail.
  (define (completion link)
    (define schemas* (map schema-name (schemas link)))
    (define every (every-object link))
    (define fields (make-hashtable equal-hash equal?))
    (define (note! schema)
      (lambda (r)
        (hashtable-update! fields (cons schema (vector-ref r 0)) (lambda (found) (cons (list (vector-ref r 1) (vector-ref r 2)) found)) '())))
    (for-each
      (lambda (schema)
        (tolerating
          (lambda ()
            (for-each
              (lambda (o)
                (when (string=? schema (object-schema o))
                  (for-each (lambda (r) ((note! schema) (vector (object-name o) (vector-ref r 0) (vector-ref r 1))))
                    (tolerating (lambda () '()) (lambda () (reverse (columns link schema (object-name o))))))))
              every))
          (lambda ()
            (for-each (note! schema)
              (link-query link
                "select t.name, c.name, c.type from pragma_table_list t join pragma_table_xinfo(t.name, t.schema) c
                 where t.schema = " (text schema) " and c.hidden <> 1 order by t.name, c.cid desc")))))
      schemas*)
    (list
      (map (lambda (o)
             (list (object-schema o) (object-name o) (if (eq? (object-kind o) 'view) 'view 'table)
               (hashtable-ref fields (cons (object-schema o) (object-name o)) '())))
           every)
      (map (lambda (r) (list "main" (vector-ref r 0) #f))
           (link-query link "select distinct name from pragma_function_list where name <> 'tuna_fingerprint' and name glob '[a-z]*' order by name"))
      '()
      (map (lambda (k)
             (list (foreign-key-schema k) (foreign-key-table k) (foreign-key-columns k)
               (foreign-key-other-schema k) (foreign-key-other-table k) (foreign-key-other-columns k)))
           (apply append (map (lambda (schema) (foreign-keys-where link schema "")) schemas*)))
      schemas*))

  (define sqlite-catalogue
    (make-schema-reader databases schemas objects every-object relation referrers indexes constraints triggers definition
      (lambda (link id) #f)
      sizes estimate completion (lambda (link types) (map (lambda (type) #f) types)) 
      ;; A result does not say what its columns are from, so tables are
      ;; pairs of a schema and a name here, and columns their own names.
      (lambda (link tables)
        (filter values
          (map (lambda (t)
                 (let ([key (relation-key (relation link (car t) (cdr t)))])
                   (and key (for-all key-part-index key) (list t (car t) (cdr t) (map (lambda (part) (cons (key-part-name part) (key-part-name part))) key)))))
            tables))))))
