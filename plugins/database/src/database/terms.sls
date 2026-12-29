(library (database terms)
  (export make-term read-condition term? term-operator term-column term-value term-parts term-text conjuncts commented? null-test not-null-test
          reference-terms referrer-terms
          table-parts table-source field-parts)
  (import (chezscheme) (only (sql scanner) scan-tokens token-type token-text token-word token-start token-end) (database statement) (database driver) (database catalogue))

  (define operators '(equal not-equal less at-most greater at-least contains one-of null not-null anywhere))

  ;; column is a column's name, or #f for anywhere, which looks through all
  ;; of them. The value of one-of is a list; of null and not-null it is #f.
  ;; One more operator is condition, whose value is SQL that read-condition
  ;; had the server read.
  (define-record-type (term new-term term?)
    (nongenerative)
    (sealed #t)
    (fields operator column value))

  (define (make-term operator column value)
    (unless (memq operator operators) (assertion-violation 'make-term "not an operator" operator))
    (unless (if (eq? operator 'anywhere) (not column) (string? column))
      (assertion-violation 'make-term "not a column's name" column))
    (unless (case operator
              [(null not-null) (not value)]
              [(one-of) (and (list? value) (pair? value) (for-all values value))]
              [(contains anywhere) (string? value)]
              [else value])
      (assertion-violation 'make-term "not a value for this operator" value operator))
    (new-term operator column value))

  (define (table-parts relation) (list (quote-name (relation-schema relation)) "." (quote-name (relation-name relation))))

  ;; A table read by its key has no children by inheritance, whose rows the
  ;; key would not cover, and is held to that should it be given one.
  (define (table-source dialect relation)
    (if (and (eq? (dialect-name dialect) 'postgres) (eq? (relation-kind relation) 'table) (not (eq? (relation-read-only relation) 'children)))
        (list "only " (table-parts relation))
        (table-parts relation)))

  ;; A composite value is null only when all of its fields are, by IS NULL,
  ;; and with some of them neither null nor not null.
  (define (null-test composite?) (if composite? " is not distinct from null" " is null"))
  (define (not-null-test composite?) (if composite? " is distinct from null" " is not null"))

  ;; SQLite reads a quoted name it does not know as a string, unless the
  ;; table stands before it.
  (define (field-parts relation name) (list (quote-name (relation-name relation)) "." (quote-name name)))

  (define (pattern text)
    (string-append "%"
      (apply string-append (map (lambda (c) (if (memv c '(#\% #\_ #\\)) (string #\\ c) (string c))) (string->list text)))
      "%"))

  (define text-types '("text" "character varying" "bpchar" "citext"))

  (define (like dialect subject text)
    (let ([p (pattern text)])
      (if (eq? (dialect-name dialect) 'postgres)
          (list subject " ilike " (bound p "text"))
          (list subject " like " (bound p #f) (if (= (string-length p) (+ (string-length text) 2)) "" " escape '\\'")))))

  ;; A row's own text names every column, so it cannot be had where one of
  ;; them may not be read, and a column can have the table's name.
  ;; What a row's text writes otherwise than the column does, or puts
  ;; between two columns.
  (define (survives-in-row? text) (not (exists (lambda (c) (memv c '(#\" #\\ #\, #\( #\)))) (string->list text))))

  (define (anywhere dialect relation refer text whole-row)
    (define names (map field-name (filter field-readable? (vector->list (relation-columns relation)))))
    (cond
      [(and (eq? (dialect-name dialect) 'postgres) (survives-in-row? text) (relation-readable? relation) (not (member (relation-name relation) names)))
       (like dialect (list whole-row "::text") text)]
      [else
       (list "("
         (join " or "
           (map (lambda (name) (like dialect (if (eq? (dialect-name dialect) 'postgres) (list (refer name) "::text") (refer name)) text)) names))
         ")")]))

  (define (parts dialect relation term refer whole-row)
    (define postgres? (eq? (dialect-name dialect) 'postgres))
    (define (field)
      (let ([i (relation-column-index relation (term-column term))])
        (unless i (raise (failure-of 'missing #f (format "~a has no column ~a" (relation-name relation) (term-column term)) #f #f #f)))
        (relation-column relation i)))
    (define (subject f) (refer (field-name f)))
    (define (compared f operator)
      (if (or (not postgres?) (field-exact? f))
          (list (subject f) operator (bound (term-value term) (and postgres? (field-bind-type f))))
          (list (subject f) "::text" operator (bound (term-value term) "text"))))
    (case (term-operator term)
      [(equal) (compared (field) " = ")]
      [(not-equal) (compared (field) " <> ")]
      [(less) (compared (field) " < ")]
      [(at-most) (compared (field) " <= ")]
      [(greater) (compared (field) " > ")]
      [(at-least) (compared (field) " >= ")]
      [(null) (let ([f (field)]) (list (subject f) (null-test (field-composite? f))))]
      [(not-null) (let ([f (field)]) (list (subject f) (not-null-test (field-composite? f))))]
      [(one-of)
       (let* ([f (field)] [cast? (and postgres? (not (field-exact? f)))])
         (list (subject f) (if cast? "::text" "") " in ("
           (join ", " (map (lambda (v) (bound v (and postgres? (if cast? "text" (field-bind-type f))))) (term-value term)))
           ")"))]
      [(contains)
       (let ([f (field)])
         (like dialect (if (and postgres? (not (member (field-bind-type f) text-types))) (list (subject f) "::text") (subject f)) (term-value term)))]
      [(anywhere) (anywhere dialect relation refer (term-value term) whole-row)]
      ;; The line ends a comment the text may finish with.
      [else (list "(\n" (term-value term) "\n)")]))

  (define (term-parts dialect relation term)
    (parts dialect relation term (lambda (name) (field-parts relation name)) (quote-name (relation-name relation))))

  (define (term-text dialect relation term)
    (if (eq? (term-operator term) 'condition)
        (term-value term)
        (statement-text dialect
          (parts dialect relation term (lambda (name) (written-name dialect name)) (written-name dialect (relation-name relation))))))

  ;; The conditions that the "and"s outside all brackets join, or #f where
  ;; the text cannot be taken apart there: an "or" binds less than they do,
  ;; and a comment may hide one.
  (define (conjuncts dialect text)
    (define (piece from to)
      (let* ([blank? (lambda (i) (char-whitespace? (string-ref text i)))]
             [from (let loop ([i from]) (if (and (fx< i to) (blank? i)) (loop (fx+ i 1)) i))]
             [to (let loop ([i to]) (if (and (fx> i from) (blank? (fx- i 1))) (loop (fx- i 1)) i))])
        (substring text from to)))
    (let loop ([tokens (scan-tokens text dialect)] [depth 0] [between 0] [from 0] [pieces '()])
      (if (null? tokens)
          (let ([pieces (reverse (cons (piece from (string-length text)) pieces))])
            (and (fx= depth 0) (not (member "" pieces)) pieces))
          (let* ([t (car tokens)] [type (token-type t)] [word (if (eq? type 'word) (token-word text t) (token-text text t))])
            (define (on depth between) (loop (cdr tokens) depth between from pieces))
            (cond
              [(eq? type 'comment) #f]
              [(memq type '(string quoted)) (on depth between)]
              [(member word '("(" "[" "case")) (on (fx+ depth 1) between)]
              [(member word '(")" "]" "end")) (and (fx> depth 0) (on (fx- depth 1) between))]
              [(fx> depth 0) (on depth between)]
              [(string=? word "or") #f]
              [(string=? word "between") (on depth (fx+ between 1))]
              [(not (string=? word "and")) (on depth between)]
              [(fx> between 0) (on depth (fx- between 1))]
              [else (loop (cdr tokens) 0 0 (token-end t) (cons (piece from (token-start t)) pieces))])))))

  (define (commented? dialect text) (exists (lambda (t) (eq? 'comment (token-type t))) (scan-tokens text dialect)))

  ;; The term for a condition someone wrote, which the server reads first
  ;; without running it. Raises its failure with the offset counted in the
  ;; condition. A text that reads in both places is an expression: the
  ;; brackets of the one refuse a second clause, and the other, which has
  ;; none, refuses a stray bracket.
  (define (read-condition link relation text)
    (define source (table-source (link-dialect link) relation))
    (define (check before after)
      (let* ([before (list "explain select 1 from " source " where " before)]
             [start (string-length (statement-text (link-dialect link) before))])
        (guard (c [(failure? c)
                   (let ([offset (failure-offset c)])
                     (raise
                       (failure-of (failure-kind c) (failure-code c) (failure-message c) (failure-detail c) (failure-hint c)
                         (and offset (max 0 (min (- offset start) (string-length text)))))))])
          (link-run link (list before text after))
          (void))))
    (unless (string? text) (assertion-violation 'read-condition "not a string" text))
    (check "(\n" "\n)")
    (check "case when\n" "\nthen true end")
    (new-term 'condition #f text))

  (define (equal-terms columns found) (map (lambda (column v) (make-term 'equal column v)) columns found))

  (define (reference-terms key found) (and (for-all values found) (equal-terms (foreign-key-other-columns key) found)))

  (define (referrer-terms key found) (and (for-all values found) (equal-terms (foreign-key-columns key) found))))
