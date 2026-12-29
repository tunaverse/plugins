(library (sql completion)
  (export make-catalogue catalogue? completions candidate? candidate-text candidate-kind candidate-note candidate-object candidate-type
          object-at column-reference query-origins)
  (import (chezscheme) (sql scanner) (sql statements))

  ;; object names what the candidate is in the catalogue: a list of a
  ;; schema and a relation, for a column with its name after them, or of a
  ;; schema and a function; #f for anything else, as for a column of a
  ;; query's. type is a column's, or #f, which its note tells with where
  ;; the column is from.
  (define-record-type candidate
    (sealed #t)
    (fields text kind note object type)
    (protocol
      (lambda (new)
        (case-lambda
          [(text kind note) (new text kind note #f #f)]
          [(text kind note object) (new text kind note object #f)]
          [(text kind note object type) (new text kind note object type)]))))

  (define-record-type relation
    (sealed #t)
    (fields schema name kind columns))

  (define-record-type (catalogue new-catalogue catalogue?)
    (sealed #t)
    (fields relations by-name functions types foreign-keys search-path schemas))

  (define-record-type source
    (sealed #t)
    (fields alias relation columns start))

  (define-record-type item
    (sealed #t)
    (fields type name word start end inside))

  (define-record-type context
    (sealed #t)
    (fields catalogue dialect point))

  (define (every? pred v) (and (list? v) (for-all pred v)))

  (define (maybe-string? v) (or (not v) (string? v)))

  (define (strings? v) (every? string? v))

  (define (make-catalogue relations functions types foreign-keys search-path)
    (define (check ok? what v)
      (unless (every? ok? v) (assertion-violation 'make-catalogue what v)))
    (define (shape n . preds)
      (lambda (v)
        (and (list? v) (= (length v) n) (for-all (lambda (ok? x) (ok? x)) preds v))))
    (check (shape 4 string? string? (lambda (k) (memq k '(table view)))
             (lambda (cs) (every? (shape 2 string? maybe-string?) cs)))
      "not a list of relations" relations)
    (check (shape 3 string? string? maybe-string?) "not a list of functions" functions)
    (check (shape 2 string? string?) "not a list of types" types)
    (check (shape 6 string? string? strings? string? string? strings?) "not a list of foreign keys" foreign-keys)
    (check string? "not a list of schemas" search-path)
    (let ([relations (map (lambda (r)
                            (make-relation (car r) (cadr r) (caddr r)
                              (map (lambda (c) (cons (car c) (cadr c))) (cadddr r))))
                          relations)]
          [by-name (make-hashtable string-hash string=?)])
      (for-each (lambda (r)
                  (hashtable-update! by-name (string-downcase (relation-name r)) (lambda (found) (cons r found)) '()))
                (reverse relations))
      (new-catalogue relations by-name functions types foreign-keys search-path
        (let loop ([names (append (map relation-schema relations) (map car functions) (map car types))] [found '()])
          (cond
            [(null? names) (reverse found)]
            [(member (car names) found) (loop (cdr names) found)]
            [else (loop (cdr names) (cons (car names) found))])))))

  (define reserved-words
    '("all" "analyse" "analyze" "and" "any" "array" "as" "asc" "asymmetric" "authorization" "binary" "both" "case"
      "cast" "check" "collate" "collation" "column" "concurrently" "constraint" "create" "cross" "current_catalog"
      "current_date" "current_role" "current_schema" "current_time" "current_timestamp" "current_user" "default"
      "deferrable" "desc" "distinct" "do" "else" "end" "except" "false" "fetch" "for" "foreign" "freeze" "from" "full"
      "grant" "group" "having" "ilike" "in" "initially" "inner" "intersect" "into" "is" "isnull" "join" "lateral"
      "leading" "left" "like" "limit" "localtime" "localtimestamp" "natural" "not" "notnull" "null" "offset" "on"
      "only" "or" "order" "outer" "overlaps" "placing" "primary" "references" "returning" "right" "select"
      "session_user" "similar" "some" "symmetric" "system_user" "table" "tablesample" "then" "to" "trailing" "true"
      "union" "unique" "user" "using" "variadic" "verbose" "when" "where" "window" "with"))

  (define sqlite-reserved-words
    '("add" "alter" "autoincrement" "between" "commit" "delete" "drop" "escape" "exists" "index" "insert" "nothing"
      "raise" "set" "transaction" "update" "values"))

  (define clause-words
    '("select" "from" "where" "join" "inner" "left" "right" "full" "cross" "natural" "lateral" "outer" "on" "using"
      "group" "order" "by" "having" "limit" "offset" "union" "intersect" "except" "as" "set" "values" "returning"
      "with" "recursive" "update" "insert" "into" "delete" "window" "for" "and" "or" "not" "when" "then" "else" "end"
      "is" "null" "materialized" "only" "fetch" "conflict" "do" "nothing" "case" "between" "like" "in" "exists"
      "asc" "desc" "default"))

  (define (plain-name? name dialect)
    (let ([n (string-length name)]
          [start? (if (eq? dialect 'postgres)
                      (lambda (c) (or (char<=? #\a c #\z) (char=? c #\_)))
                      (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_))))])
      (and (fx> n 0)
           (start? (string-ref name 0))
           (let loop ([i 1])
             (or (fx= i n)
                 (let ([c (string-ref name i)])
                   (and (or (start? c) (char<=? #\0 c #\9) (char=? c #\$))
                        (loop (fx+ i 1))))))
           (let ([word (string-downcase name)])
             (not (or (member word reserved-words)
                      (and (eq? dialect 'sqlite) (member word sqlite-reserved-words))))))))

  (define (double-quotes name)
    (list->string
      (fold-right (lambda (c rest) (if (char=? c #\") (cons* c c rest) (cons c rest))) '() (string->list name))))

  (define (identifier-text name dialect)
    (if (plain-name? name dialect) name (string-append "\"" (double-quotes name) "\"")))

  ;; PostgreSQL folds an unquoted name to lower case, so a name as meant is
  ;; compared as it is; SQLite compares names without case.
  (define (same-name? ctx a b)
    (if (eq? (context-dialect ctx) 'postgres) (string=? a b) (string-ci=? a b)))

  (define (unquote-name s)
    (let* ([n (string-length s)]
           [q (string-ref s 0)]
           [close (if (char=? q #\[) #\] q)]
           [end (if (and (fx> n 1) (char=? (string-ref s (fx- n 1)) close)) (fx- n 1) n)])
      (let loop ([i 1] [chars '()])
        (cond
          [(fx>= i end) (list->string (reverse chars))]
          [(and (char=? (string-ref s i) close) (fx< (fx+ i 1) end) (char=? (string-ref s (fx+ i 1)) close))
           (loop (fx+ i 2) (cons close chars))]
          [else (loop (fx+ i 1) (cons (string-ref s i) chars))]))))

  (define (read-tree ctx sql offset tokens)
    (define (simple t)
      (let* ([raw (token-text sql t)]
             [word (token-word sql t)]
             [type (case (token-type t)
                     [(word quoted dot comma) (token-type t)]
                     [else (if (string=? raw "::") 'cast 'other)])])
        (make-item type
          (case type
            [(word) (if (eq? (context-dialect ctx) 'postgres) word raw)]
            [(quoted) (unquote-name raw)]
            [else raw])
          word (fx+ offset (token-start t)) (fx+ offset (token-end t)) '())))
    (define (read-items tokens)
      (let loop ([tokens tokens] [items '()])
        (cond
          [(null? tokens) (values (reverse items) '())]
          [else
           (case (token-type (car tokens))
             [(close) (values (reverse items) tokens)]
             [(open)
              (let-values ([(inside rest) (read-items (cdr tokens))])
                (loop (if (pair? rest) (cdr rest) rest)
                      (cons (make-item 'open "(" #f (fx+ offset (token-start (car tokens)))
                              (if (pair? rest) (fx+ offset (token-end (car rest))) (greatest-fixnum))
                              inside)
                            items)))]
             [(semi command) (loop (cdr tokens) items)]
             [else (loop (cdr tokens) (cons (simple (car tokens)) items))])])))
    (let loop ([tokens tokens] [items '()])
      (let-values ([(read rest) (read-items tokens)])
        (let ([items (append items read)])
          (if (pair? rest) (loop (cdr rest) items) items)))))

  (define (word? t . words) (and (item-word t) (member (item-word t) words) #t))

  (define (name? t)
    (or (eq? (item-type t) 'quoted)
        (and (eq? (item-type t) 'word) (not (member (item-word t) clause-words)))))

  (define (group? t) (eq? (item-type t) 'open))

  (define (query-group? t)
    (and (group? t) (pair? (item-inside t)) (word? (car (item-inside t)) "select" "with" "values" "insert" "update" "delete")))

  (define (next-is? items . words) (and (pair? items) (apply word? (car items) words)))

  (define (skip items . words)
    (if (apply next-is? items words) (apply skip (cdr items) words) items))

  (define (read-name items)
    (cond
      [(not (and (pair? items) (name? (car items)))) (values #f #f #f)]
      [(and (pair? (cdr items)) (eq? (item-type (cadr items)) 'dot) (pair? (cddr items)))
       (values (item-name (car items)) (item-name (caddr items)) (cdddr items))]
      [else (values #f (item-name (car items)) (cdr items))]))

  (define (find-relation ctx schema name)
    (let* ([cat (context-catalogue ctx)]
           [found (filter (lambda (r) (same-name? ctx name (relation-name r)))
                          (hashtable-ref (catalogue-by-name cat) (string-downcase name) '()))])
      (define (in schema) (find (lambda (r) (same-name? ctx schema (relation-schema r))) found))
      (cond
        [schema (in schema)]
        [(exists in (catalogue-search-path cat))]
        [else (and (pair? found) (car found))])))

  (define (relation-columns-of relation)
    (lambda () (if relation (relation-columns relation) '())))

  (define (untyped names) (map (lambda (n) (cons n #f)) names))

  ;; A query's columns come from those of the queries it selects from, so
  ;; reading them again for each column grows exponentially along a chain
  ;; of WITH queries.
  (define (once columns)
    (let ([read (delay (columns))])
      (lambda () (force read))))

  ;; The column names a WITH query or an alias lists, renaming the first of
  ;; columns as PostgreSQL does.
  (define (renamed names columns)
    (lambda ()
      (let loop ([names names] [columns (columns)])
        (cond
          [(null? names) columns]
          [else (cons (cons (car names) (if (pair? columns) (cdar columns) #f))
                      (loop (cdr names) (if (pair? columns) (cdr columns) '())))]))))

  (define (listed-names group) (map item-name (filter name? (item-inside group))))

  (define (read-with ctx items ctes)
    (if (not (next-is? items "with"))
        (values ctes items)
        (let loop ([items (skip (cdr items) "recursive")] [ctes ctes])
          (if (not (and (pair? items) (name? (car items))))
              (values ctes items)
              (let* ([name (item-name (car items))]
                     [rest (cdr items)]
                     [listed (and (pair? rest) (group? (car rest)) (not (query-group? (car rest)))
                                  (listed-names (car rest)))]
                     [rest (skip (if listed (cdr rest) rest) "as" "not" "materialized")])
                (if (not (and (pair? rest) (group? (car rest))))
                    (values ctes items)
                    (let* ([body (item-inside (car rest))]
                           [seen ctes]
                           [columns (lambda () (query-columns ctx body seen))]
                           [ctes (cons (cons name (once (if listed (renamed listed columns) columns))) ctes)]
                           [rest (cdr rest)])
                      (if (and (pair? rest) (eq? (item-type (car rest)) 'comma))
                          (loop (cdr rest) ctes)
                          (values ctes rest)))))))))

  (define (arms items)
    (let loop ([items items] [arm '()] [found '()])
      (cond
        [(null? items) (reverse (cons (reverse arm) found))]
        [(word? (car items) "union" "intersect" "except") (loop (cdr items) '() (cons (reverse arm) found))]
        [else (loop (cdr items) (cons (car items) arm) found)])))

  (define (read-sources ctx items ctes)
    (define found '())
    (define (add! alias relation columns start)
      (set! found (cons (make-source alias relation (once columns) start) found)))
    (define (aliased items default relation columns start into?)
      (let* ([items (skip items "as")]
             [alias (and (pair? items) (name? (car items)) (item-name (car items)))]
             [items (if alias (cdr items) items)]
             [listed (and alias (not into?) (pair? items) (group? (car items)) (not (query-group? (car items)))
                          (listed-names (car items)))]
             [items (if listed (cdr items) items)])
        (add! (or alias default) (and (not listed) relation) (if listed (renamed listed columns) columns) start)
        (if (and (pair? items) (eq? (item-type (car items)) 'comma))
            (source (cdr items) #f)
            items)))
    (define (source items into?)
      (let ([items (skip items "lateral" "only")])
        (cond
          [(null? items) items]
          [(query-group? (car items))
           (let ([body (item-inside (car items))])
             (aliased (cdr items) #f #f (lambda () (query-columns ctx body ctes)) (item-start (car items)) #f))]
          [(group? (car items))
           (walk (item-inside (car items)))
           (cdr items)]
          [else
           (let-values ([(schema name rest) (read-name items)])
             (cond
               [(not name) items]
               [(and (not into?) (pair? rest) (group? (car rest)))
                ;; A function's columns are not in the catalogue, so it has
                ;; the one its alias names unless the alias lists them.
                (let* ([after (cdr rest)]
                       [after* (skip after "as")]
                       [alias (if (and (pair? after*) (name? (car after*))) (item-name (car after*)) name)])
                  (aliased after name #f (lambda () (list (cons alias #f))) (item-start (car items)) #f))]
               [else
                (let ([cte (and (not schema) (assoc name ctes))])
                  (if cte
                      (aliased rest name #f (cdr cte) (item-start (car items)) into?)
                      (let ([relation (find-relation ctx schema name)])
                        (aliased rest name relation (relation-columns-of relation) (item-start (car items)) into?))))]))])))
    (define (walk items)
      (cond
        [(null? items) (void)]
        [(word? (car items) "from" "join" "update" "table" "merge")
         (walk (source (skip (cdr items) "if" "exists" "into") #f))]
        [(word? (car items) "using")
         ;; JOIN ... USING (columns) names no source; DELETE ... USING t does.
         (if (and (pair? (cdr items)) (group? (cadr items)) (not (query-group? (cadr items))))
             (walk (cddr items))
             (walk (source (cdr items) #f)))]
        [(word? (car items) "into") (walk (source (cdr items) #t))]
        [else (walk (cdr items))]))
    (walk items)
    (reverse found))

  (define (query-columns ctx items ctes)
    (let*-values ([(ctes items) (read-with ctx items ctes)])
      (let* ([arm (car (arms items))]
             [sources (read-sources ctx arm ctes)]
             [selected (let find-select ([items arm])
                         (cond
                           [(null? items) '()]
                           [(word? (car items) "select" "returning") (cdr items)]
                           [else (find-select (cdr items))]))])
        (define (all-columns) (apply append (map (lambda (s) ((source-columns s))) sources)))
        (define (plain-columns entry)
          (cond
            [(null? entry) '()]
            [(string=? (item-name (car entry)) "*")
             (if (and (pair? (cdr entry)) (eq? (item-type (cadr entry)) 'dot) (pair? (cddr entry)))
                 (let ([s (find-source ctx sources (item-name (caddr entry)))]) (if s ((source-columns s)) '()))
                 (all-columns))]
            [(name? (car entry))
             (let ([name (item-name (car entry))])
               (list (cons name (column-type ctx sources entry))))]
            [(and (group? (car entry)) (pair? (cdr entry)) (name? (cadr entry)))
             (untyped (list (item-name (cadr entry))))]
            [else '()]))
        ;; x::int y and x::int AS y are named y, x::double precision x.
        (define (entry-columns entry)
          (let ([uncast (let loop ([rest entry] [before-cast #f])
                          (cond
                            [(null? rest) before-cast]
                            [(eq? (item-type (car rest)) 'cast) (loop (cdr rest) (cdr rest))]
                            [else (loop (cdr rest) before-cast)]))])
            (cond
              [(not uncast) (plain-columns entry)]
              [(and (name? (car entry)) (not (memq (item-type (cadr entry)) '(cast dot)))
                    (not (word? (car entry) "precision" "varying" "zone")))
               (untyped (list (item-name (car entry))))]
              ;; The cast changes the column's type.
              [else (untyped (map car (plain-columns uncast)))])))
        (let loop ([items selected] [entry '()] [found '()])
          (cond
            [(or (null? items) (word? (car items) "from" "where" "group" "order" "limit"))
             (apply append (reverse (cons (entry-columns entry) found)))]
            [(eq? (item-type (car items)) 'comma) (loop (cdr items) '() (cons (entry-columns entry) found))]
            [(word? (car items) "distinct" "all") (loop (cdr items) entry found)]
            [else (loop (cdr items) (cons (car items) entry) found)])))))

  (define (column-type ctx sources entry)
    (let* ([name (item-name (car entry))]
           [qualified? (and (pair? (cdr entry)) (eq? (item-type (cadr entry)) 'dot) (pair? (cddr entry)))])
      (and (or qualified? (null? (cdr entry)))
           (exists (lambda (s)
                     (let ([c (find (lambda (c) (same-name? ctx name (car c))) ((source-columns s)))])
                       (and c (cdr c))))
             (if qualified?
                 (let ([s (find-source ctx sources (item-name (caddr entry)))]) (if s (list s) '()))
                 sources)))))

  (define (find-source ctx sources name)
    (find (lambda (s) (and (source-alias s) (same-name? ctx name (source-alias s)))) sources))

  (define (statement-target ctx items)
    (define (at items)
      (let-values ([(schema name rest) (read-name (skip items "only" "if" "not" "exists"))])
        (and name
             (let ([relation (find-relation ctx schema name)])
               (make-source (let ([rest (skip rest "as")])
                              (if (and (pair? rest) (name? (car rest))) (item-name (car rest)) name))
                 relation (relation-columns-of relation) 0)))))
    (define (after words items)
      (cond
        [(null? items) #f]
        [(apply word? (car items) words) (at (cdr items))]
        [else (after words (cdr items))]))
    (cond
      [(next-is? items "insert" "replace") (after '("into") items)]
      [(next-is? items "with") (or (after '("into" "update") items) (after '("from") items))]
      [(next-is? items "update") (at (skip (cdr items) "or" "rollback" "abort" "replace" "fail" "ignore"))]
      [(next-is? items "delete") (after '("from") items)]
      [(next-is? items "alter") (after '("table") items)]
      [(next-is? items "create") (and (create-index? items) (after '("on") items))]
      [(next-is? items "copy") (at (cdr items))]
      [else #f]))

  (define (create-table? items)
    (and (next-is? items "create")
         (next-is? (skip (cdr items) "or" "replace" "temp" "temporary" "unlogged" "global" "local" "foreign") "table")))

  (define (create-index? items)
    (and (next-is? items "create")
         (next-is? (skip (cdr items) "unique") "index")))

  (define (insert-statement? items)
    (or (next-is? items "insert" "replace")
        (and (next-is? items "with") (exists (lambda (t) (word? t "insert")) items))))

  (define (relation-object relation) (list (relation-schema relation) (relation-name relation)))

  (define (column-candidates ctx columns label relation)
    (map (lambda (c)
           (let ([note (cond
                         [(and (cdr c) label) (string-append (cdr c) " · " label)]
                         [else (or (cdr c) label)])])
             (make-candidate (identifier-text (car c) (context-dialect ctx)) 'column note
               (and relation (append (relation-object relation) (list (car c)))) (cdr c))))
         columns))

  (define (source-candidates ctx s)
    (column-candidates ctx ((source-columns s)) (source-alias s) (source-relation s)))

  (define (keywords words) (map (lambda (w) (make-candidate w 'keyword #f)) words))

  (define statement-keywords
    '("SELECT" "WITH" "INSERT INTO" "UPDATE" "DELETE FROM" "CREATE" "ALTER" "DROP" "EXPLAIN" "BEGIN" "COMMIT" "ROLLBACK"))

  (define after-table-keywords
    '("WHERE" "JOIN" "LEFT JOIN" "INNER JOIN" "CROSS JOIN" "ON" "AS" "GROUP BY" "ORDER BY" "LIMIT" "SET" "VALUES"
      "RETURNING"))

  (define expression-keywords
    '("FROM" "WHERE" "AND" "OR" "NOT" "AS" "IN" "IS" "NULL" "LIKE" "BETWEEN" "EXISTS" "CASE" "WHEN" "THEN" "ELSE" "END"
      "GROUP BY" "ORDER BY" "LIMIT"))

  (define (searched? ctx schema)
    (exists (lambda (s) (same-name? ctx schema s)) (catalogue-search-path (context-catalogue ctx))))

  (define (relation-candidate ctx r qualified?)
    (make-candidate (identifier-text (relation-name r) (context-dialect ctx))
      (relation-kind r)
      (and (not qualified?) (relation-schema r))
      (relation-object r)))

  (define (table-candidates ctx ctes)
    (let ([cat (context-catalogue ctx)] [dialect (context-dialect ctx)])
      (append
        (map (lambda (c) (make-candidate (identifier-text (car c) dialect) 'cte #f)) ctes)
        (map (lambda (r) (relation-candidate ctx r #f))
             (filter (lambda (r) (searched? ctx (relation-schema r))) (catalogue-relations cat)))
        (map (lambda (s) (make-candidate (identifier-text s dialect) 'schema #f)) (catalogue-schemas cat)))))

  (define (function-candidates ctx in?)
    (map (lambda (f) (make-candidate (identifier-text (cadr f) (context-dialect ctx)) 'function (caddr f) (list (car f) (cadr f))))
         (filter (lambda (f) (in? (car f))) (catalogue-functions (context-catalogue ctx)))))

  (define (type-candidates ctx)
    (let ([types (catalogue-types (context-catalogue ctx))])
      (if (and (null? types) (eq? (context-dialect ctx) 'sqlite))
          (map (lambda (name) (make-candidate name 'type #f)) '("INTEGER" "TEXT" "REAL" "BLOB" "NUMERIC"))
          (map (lambda (t)
                 (let ([name (identifier-text (cadr t) (context-dialect ctx))])
                   (make-candidate
                     (if (searched? ctx (car t)) name (string-append (identifier-text (car t) (context-dialect ctx)) "." name))
                     'type (car t))))
               types))))

  (define (join-candidates ctx joined others)
    (let ([dialect (context-dialect ctx)]
          [mine (source-relation joined)])
      (define (is? relation schema name)
        (and (string=? (relation-schema relation) schema) (string=? (relation-name relation) name)))
      (define (condition a a-columns b b-columns)
        (make-candidate
          (let ([terms (map (lambda (x y)
                              (string-append (identifier-text (source-alias a) dialect) "." (identifier-text x dialect)
                                " = " (identifier-text (source-alias b) dialect) "." (identifier-text y dialect)))
                            a-columns b-columns)])
            (fold-left (lambda (so-far term) (string-append so-far " AND " term)) (car terms) (cdr terms)))
          'join "foreign key"))
      (if (not (and mine (source-alias joined)))
          '()
          (apply append
            (map (lambda (other)
                   (let ([theirs (source-relation other)])
                     (if (not (and theirs (source-alias other)))
                         '()
                         (apply append
                           (map (lambda (key)
                                  (apply
                                    (lambda (schema table columns to-schema to-table to-columns)
                                      (append
                                        (if (and (is? mine schema table) (is? theirs to-schema to-table))
                                            (list (condition joined columns other to-columns))
                                            '())
                                        (if (and (is? theirs schema table) (is? mine to-schema to-table))
                                            (list (condition joined to-columns other columns))
                                            '())))
                                    key))
                                (catalogue-foreign-keys (context-catalogue ctx)))))))
                 others)))))

  (define (dedupe candidates)
    (let ([seen (make-hashtable equal-hash equal?)])
      (filter (lambda (c)
                (let ([key (list (candidate-text c) (candidate-kind c) (candidate-note c))])
                  (and (not (hashtable-ref seen key #f))
                       (begin (hashtable-set! seen key #t) #t))))
              candidates)))

  (define clause-starts
    '("select" "from" "join" "where" "on" "having" "group" "order" "set" "into" "update" "using" "returning" "values"
      "truncate" "table" "limit" "offset" "with" "insert" "delete" "references" "copy" "view" "analyze" "vacuum"
      "column"))

  (define (clause-of before)
    (let ([found (find (lambda (t) (apply word? t clause-starts)) before)])
      (and found (item-word found))))

  (define-record-type scope
    (sealed #t)
    (fields statement before arm own visible ctes depth))

  (define (offer ctx s)
    (let* ([before (scope-before s)]
           [previous (and (pair? before) (car before))]
           [statement (scope-statement s)]
           [qualified? (and previous (eq? (item-type previous) 'dot) (pair? (cdr before)))]
           [clause (or (clause-of before) (clause-of (scope-arm s)))]
           [ctes (scope-ctes s)]
           [visible (scope-visible s)]
           [depth (scope-depth s)]
           [nested? (fx> depth 0)]
           [target (statement-target ctx statement)])
      (define (after? . words) (and previous (apply word? previous words)))
      (define (comma?) (and previous (eq? (item-type previous) 'comma)))
      (define (table-place? items)
        (and (pair? items)
             (let ([t (car items)])
               (cond
                 [(word? t "table") (not (next-is? statement "create"))]
                 ;; Inside a function's parentheses FROM is its own syntax, as in
                 ;; extract(epoch FROM x), and so is IS DISTINCT FROM.
                 [(word? t "from") (not (or nested? (next-is? (cdr items) "distinct")))]
                 [(word? t "join" "into" "update" "truncate" "references" "only" "lateral" "merge") #t]
                 [(word? t "view") (next-is? statement "drop" "alter" "refresh" "comment")]
                 [(word? t "copy" "analyze" "vacuum") (eq? t (car statement))]
                 [(word? t "exists")
                  (and (next-is? (cdr items) "if") (not (exists (lambda (t) (word? t "column")) items)))]
                 [(word? t "on") (next-is? statement "create")]
                 [(eq? (item-type t) 'comma) (and (member clause '("from" "truncate" "table" "update")) #t)]
                 [else #f]))))
      (cond
        [(and previous (eq? (item-type previous) 'cast)) (type-candidates ctx)]
        [qualified?
         (let* ([name (item-name (cadr before))]
                [rest (cddr before)]
                [schema (and (pair? rest) (eq? (item-type (car rest)) 'dot) (pair? (cdr rest)) (item-name (cadr rest)))]
                [start (if schema (cddr rest) rest)])
           (define (columns-of relation) (column-candidates ctx (relation-columns relation) (relation-name relation) relation))
           (define (table-position?) (table-place? start))
           (cond
             [schema
              (let ([r (find-relation ctx schema name)])
                (if r (columns-of r) '()))]
             [(and (same-name? ctx name "excluded") target (insert-statement? statement))
              (column-candidates ctx ((source-columns target)) "excluded" (source-relation target))]
             [(and (not (table-position?)) (find-source ctx visible name)) => (lambda (source) (source-candidates ctx source))]
             [(find (lambda (s) (same-name? ctx name s)) (catalogue-schemas (context-catalogue ctx)))
              => (lambda (found)
                   (append
                     (map (lambda (r) (relation-candidate ctx r #t))
                          (filter (lambda (r) (string=? (relation-schema r) found))
                                  (catalogue-relations (context-catalogue ctx))))
                     (if (table-position?) '() (function-candidates ctx (lambda (s) (string=? s found))))))]
             [(find-relation ctx #f name) => columns-of]
             [else '()]))]
        [(and (create-table? statement)
              (case depth
                [(0) (after? "table" "exists")]
                [(1) (or (not previous) (comma?))]
                [else #f]))
         '()]
        [(table-place? before) (table-candidates ctx ctes)]
        [(and (next-is? statement "alter") (not nested?))
         (let* ([action (find (lambda (t) (word? t "add" "drop" "alter" "rename")) before)]
                [adding? (and action (word? action "add"))])
           (cond
             [(not target) (keywords '("TABLE"))]
             [(or (after? "to") (and adding? (after? "column" "constraint" "exists"))) '()]
             [(and adding? (after? "add")) (keywords '("COLUMN" "CONSTRAINT"))]
             [(after? "column") (source-candidates ctx target)]
             [(after? "exists")
              (if (exists (lambda (t) (word? t "column")) before) (source-candidates ctx target) '())]
             [(after? "drop" "alter" "rename") (append (source-candidates ctx target) (keywords '("COLUMN" "CONSTRAINT")))]
             [else (keywords '("ADD" "DROP" "ALTER" "RENAME" "COLUMN" "CONSTRAINT" "TO"))]))]
        [(and (equal? clause "set") target (or (after? "set") (comma?))) (source-candidates ctx target)]
        [(and (equal? clause "on") (after? "on" "and") (not (next-is? statement "create")) (pair? (scope-own s)))
         (let* ([on (find (lambda (t) (word? t "on")) before)]
                [earlier (filter (lambda (source) (fx< (source-start source) (item-start on))) (scope-own s))])
           (append
             (if (pair? earlier)
                 (join-candidates ctx (car (last-pair earlier)) (list-head earlier (fx- (length earlier) 1)))
                 '())
             (expression-candidates ctx s)))]
        [(and (member clause '("from" "join" "into" "update")) previous (name? previous)
              (not (and nested? (equal? clause "from"))))
         (keywords after-table-keywords)]
        [else (expression-candidates ctx s)])))

  (define (expression-candidates ctx s)
    (append
      (apply append (map (lambda (source) (source-candidates ctx source)) (scope-visible s)))
      (map (lambda (source)
             (make-candidate (identifier-text (source-alias source) (context-dialect ctx)) 'alias
               (and (source-relation source) (relation-name (source-relation source)))
               (and (source-relation source) (relation-object (source-relation source)))))
           (filter source-alias (scope-visible s)))
      (function-candidates ctx (lambda (schema) (searched? ctx schema)))
      (keywords expression-keywords)))

  (define (items-before items point)
    (let loop ([items items] [before '()])
      (if (and (pair? items) (fx< (item-start (car items)) point))
          (loop (cdr items) (cons (car items) before))
          before)))

  (define (holding items point)
    (find (lambda (t) (and (group? t) (fx< (item-start t) point) (fx< point (item-end t)))) items))

  (define (column-list ctx statement before)
    (define (named)
      (cond
        [(null? before) (values #f #f '())]
        [(not (name? (car before))) (values #f #f '())]
        [(and (pair? (cdr before)) (eq? (item-type (cadr before)) 'dot) (pair? (cddr before)))
         (values (item-name (caddr before)) (item-name (car before)) (cdddr before))]
        [else (values #f (item-name (car before)) (cdr before))]))
    (define (columns-of relation)
      (if relation (column-candidates ctx (relation-columns relation) (relation-name relation) relation) '()))
    (let-values ([(schema name rest) (named)])
      (cond
        [(and name (next-is? rest "into" "references" "copy")) (columns-of (find-relation ctx schema name))]
        [(create-index? statement)
         (let ([target (statement-target ctx statement)])
           (and target (append (source-candidates ctx target)
                               (function-candidates ctx (lambda (schema) (searched? ctx schema))))))]
        [(and (next-is? before "conflict") (statement-target ctx statement))
         => (lambda (target) (source-candidates ctx target))]
        [(and (next-is? statement "alter") (not (next-is? before "check")) (statement-target ctx statement))
         => (lambda (target) (source-candidates ctx target))]
        [else #f])))

  (define (complete-query ctx statement items ctes outer)
    (let*-values ([(point) (context-point ctx)]
                  [(ctes body) (read-with ctx items ctes)])
      (let ([named (find (lambda (t) (and (query-group? t) (not (memq t body)) (holding (list t) point))) items)])
        (if named
            (complete-query ctx statement (item-inside named) ctes outer)
            (let* ([arm (let pick ([arms (arms body)])
                          (if (or (null? (cdr arms)) (null? (cadr arms)) (fx< point (item-start (car (cadr arms)))))
                              (car arms)
                              (pick (cdr arms))))]
                   [own (read-sources ctx arm ctes)]
                   [visible (append own outer)])
              (let descend ([level arm] [cast? #f] [depth 0])
                (let ([group (holding level point)])
                  (if (not group)
                      (let ([before (items-before level point)])
                        (cond
                          [(and cast? (exists (lambda (t) (word? t "as")) before)) (type-candidates ctx)]
                          [(and (null? before) (eq? level statement)) (keywords statement-keywords)]
                          [else
                           (offer ctx (make-scope statement before (items-before arm point) own visible ctes depth))]))
                      (let ([before (items-before level (item-start group))])
                        (cond
                          [(query-group? group) (complete-query ctx statement (item-inside group) ctes visible)]
                          [(column-list ctx statement before)]
                          [else (descend (item-inside group) (next-is? before "cast") (fx+ depth 1))]))))))))))

  (define (token-around tokens offset point)
    (find (lambda (t)
            (and (fx< (fx+ offset (token-start t)) point) (fx<= point (fx+ offset (token-end t)))))
          tokens))

  (define (inside-text? sql t offset point)
    (and (memq (token-type t) '(string comment))
         (or (fx< point (fx+ offset (token-end t)))
             (not (token-closed? t))
             (and (eq? (token-type t) 'comment) (char=? (string-ref sql (token-start t)) #\-)))))

  (define (completions cat text point dialect)
    (unless (catalogue? cat) (assertion-violation 'completions "not a catalogue" cat))
    (unless (string? text) (assertion-violation 'completions "not a string" text))
    (unless (and (fixnum? point) (fx<= 0 point (string-length text)))
      (assertion-violation 'completions "not a position in the text" point))
    (unless (dialect? dialect) (assertion-violation 'completions "neither postgres nor sqlite" dialect))
    (let* ([statement (fold-left (lambda (found s) (if (fx< (statement-code-start s) point) s found))
                        #f (split-statements text dialect))]
           [from (if statement (statement-code-start statement) 0)]
           [to (if statement (fxmax point (statement-end statement)) point)]
           [sql (substring text from to)]
           [tokens (scan-tokens sql dialect)]
           [around (token-around tokens from point)])
      (cond
        [(and around (inside-text? sql around from point)) (values point '())]
        [(and statement (memq (statement-kind statement) '(psql-command shell-command copy-data)) (fx<= point (statement-end statement)))
         (values point '())]
        [(or (not statement) (and (statement-terminated? statement) (fx<= (statement-end statement) point)))
         (values (word-start sql around from point) (keywords statement-keywords))]
        [else
         (let* ([ctx (make-context cat dialect point)]
                [start (word-start sql around from point)]
                ;; Left in, the word being typed would read as a table or
                ;; alias already there.
                [typed (if (and around (memq (token-type around) '(word quoted number)))
                           (fx+ from (token-start around))
                           #f)]
                [tree (read-tree ctx sql from
                        (filter (lambda (t)
                                  (and (significant-token? t) (not (and typed (fx= (fx+ from (token-start t)) typed)))))
                                tokens))]
                [found (complete-query ctx tree tree '() '())])
           (values start
                   (dedupe
                     (if (and around (quoted-inside? sql around from point))
                         (map (lambda (c)
                                (make-candidate (bare (candidate-text c)) (candidate-kind c) (candidate-note c) (candidate-object c) (candidate-type c)))
                              found)
                         found))))])))

  ;; The candidate that the name at point stands for, and where that name
  ;; starts and ends, or three #f. A name is read as completing it would
  ;; have offered it.
  (define (object-at cat text point dialect)
    (let ([t (find (lambda (t) (and (memq (token-type t) '(word quoted)) (fx<= (token-start t) point (token-end t)))) (scan-tokens text dialect))])
      (if (not t)
          (values #f #f #f)
          (let-values ([(start found) (completions cat text (token-end t) dialect)])
            (let* ([name (token-text text t)] [ctx (make-context cat dialect point)]
                   [meant (cond [(eq? 'quoted (token-type t)) (unquote-name name)] [(eq? dialect 'postgres) (string-downcase name)] [else name])]
                   [same (find (lambda (c) (and (candidate-object c) (same-name? ctx meant (bare (candidate-text c))))) found)])
              (if same (values same (token-start t) (token-end t)) (values #f #f #f)))))))

  (define (column-reference cat schema table column)
    (exists
      (lambda (key)
        (apply
          (lambda (from-schema from-table columns to-schema to-table to-columns)
            (and (string=? schema from-schema) (string=? table from-table)
                 (exists (lambda (a b) (and (string=? a column) (string-append to-table "." b))) columns to-columns)))
          key))
      (catalogue-foreign-keys cat)))

  ;; For each column that a SELECT gives, a list of the schema, the relation
  ;; and the column its values are taken from as they are, or #f; and #f in
  ;; place of the list for a statement whose rows are not each made of one
  ;; row of its tables, or that is no SELECT.
  (define (query-origins cat text dialect)
    (let* ([ctx (make-context cat dialect 0)] [items (read-tree ctx text 0 (filter significant-token? (scan-tokens text dialect)))])
      (let-values ([(ctes items) (read-with ctx items '())])
        (and (next-is? items "select") (null? (cdr (arms items)))
             (not (exists (lambda (t) (word? t "distinct" "group" "having")) items))
             (let ([sources (read-sources ctx items ctes)])
               (define (origin s name)
                 (let ([r (source-relation s)])
                   (and r (let ([c (find (lambda (c) (same-name? ctx name (car c))) ((source-columns s)))]) (and c (append (relation-object r) (list (car c))))))))
               (define (every-column s) (map (lambda (c) (origin s (car c))) ((source-columns s))))
               (define (name-only? rest)
                 (or (null? rest) (and (word? (car rest) "as") (pair? (cdr rest)) (null? (cddr rest))) (and (name? (car rest)) (null? (cdr rest)))))
               (define (star? t) (string=? "*" (item-name t)))
               (define (dot? rest) (and (pair? rest) (eq? 'dot (item-type (car rest))) (pair? (cdr rest))))
               (define (origins-of entry)
                 (cond
                   [(null? entry) (list #f)]
                   [(and (star? (car entry)) (null? (cdr entry))) (apply append (map every-column sources))]
                   [(and (name? (car entry)) (dot? (cdr entry)) (star? (caddr entry)) (null? (cdddr entry)))
                    (let ([s (find-source ctx sources (item-name (car entry)))]) (if s (every-column s) (list #f)))]
                   [(and (name? (car entry)) (dot? (cdr entry)) (name? (caddr entry)) (name-only? (cdddr entry)))
                    (let ([s (find-source ctx sources (item-name (car entry)))]) (list (and s (origin s (item-name (caddr entry))))))]
                   [(and (name? (car entry)) (name-only? (cdr entry)))
                    (let ([found (filter values (map (lambda (s) (origin s (item-name (car entry)))) sources))]) (list (and (pair? found) (null? (cdr found)) (car found))))]
                   [else (list #f)]))
               (let loop ([items (skip (cdr items) "all")] [entry '()] [found '()])
                 (cond
                   [(or (null? items) (word? (car items) "from" "where" "order" "limit" "window")) (append found (origins-of (reverse entry)))]
                   [(eq? 'comma (item-type (car items))) (loop (cdr items) '() (append found (origins-of (reverse entry))))]
                   [else (loop (cdr items) (cons (car items) entry) found)])))))))

  ;; Between a typed pair of quotes a quoted name would double them.
  (define (quoted-inside? sql t offset point)
    (and (eq? (token-type t) 'quoted) (token-closed? t) (fx< point (fx+ offset (token-end t)))))

  (define (bare text)
    (if (and (fx> (string-length text) 1) (char=? (string-ref text 0) #\")) (unquote-name text) text))

  (define (word-start sql t offset point)
    (cond
      [(and t (quoted-inside? sql t offset point)) (fx+ offset (token-start t) 1)]
      [(and t (memq (token-type t) '(word quoted number))) (fx+ offset (token-start t))]
      [else point])))
