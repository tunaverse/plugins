(library (database effects)
  (export read-shaped? called-names read-calls sets-by-words? sets-unlisted? could-leave?)
  (import (chezscheme) (only (sql scanner) scan-tokens significant-token? token-type token-text token-word) (database driver) (database statement))

  (define (significant sql dialect) (filter significant-token? (scan-tokens sql dialect)))
  (define (words sql tokens) (filter values (map (lambda (t) (token-word sql t)) tokens)))

  ;; Whether its words only read, by a short list of what does, so that a
  ;; statement nobody thought of counts as one that may have written. SELECT …
  ;; FOR UPDATE is not taken for reading, and what a function does the words
  ;; cannot tell.
  (define (read-shaped? sql dialect)
    (let ([said (words sql (significant sql dialect))])
      (and (pair? said)
           (member (car said) '("select" "with" "values" "table" "show" "explain"))
           (not (exists (lambda (word) (member word said)) '("insert" "update" "delete" "merge" "into")))
           ;; ANALYZE runs what is explained, whatever that is.
           (not (and (string=? "explain" (car said)) (or (member "analyze" said) (member "analyse" said)))))))

  ;; A quoted name keeps its letters, and any other is folded.
  (define (name-of sql t)
    (case (token-type t)
      [(word) (token-word sql t)]
      [(quoted)
       (let ([text (token-text sql t)])
         (let loop ([i 1] [kept '()])
           (cond
             [(fx>= i (fx- (string-length text) 1)) (list->string (reverse kept))]
             [else (loop (fx+ i (if (char=? #\" (string-ref text i)) 2 1)) (cons (string-ref text i) kept))])))]
      [else #f]))

  ;; The names with a bracket after them, which are all that can be calls.
  (define (called-names sql dialect)
    (let loop ([tokens (significant sql dialect)] [found '()])
      (if (or (null? tokens) (null? (cdr tokens)))
          (reverse found)
          (let ([name (and (eq? 'open (token-type (cadr tokens))) (name-of sql (car tokens)))])
            (loop (cdr tokens) (if (and name (not (member name found))) (cons name found) found))))))

  ;; Of PostgreSQL alone: a pair of whether one of the names is of a function
  ;; that could set what the server does not list, and whether one is of a
  ;; function that acts at all.
  (define (read-calls link names)
    (let ([r (car (link-query link
                    "select coalesce(bool_or(pronamespace <> 'pg_catalog'::pg_catalog.regnamespace or proname = 'set_config'), false),"
                    " coalesce(bool_or(pronamespace <> 'pg_catalog'::pg_catalog.regnamespace or provolatile = 'v'), false)"
                    " from pg_catalog.pg_proc where proname in (" (join ", " (map (lambda (n) (bound n "name")) names)) ")"))])
      (cons (string=? "t" (vector-ref r 0)) (string=? "t" (vector-ref r 1)))))

  (define (sets-by-words? sql dialect)
    (let* ([tokens (significant sql dialect)] [said (words sql tokens)])
      (and (pair? said)
           (let ([verb (car said)])
             (cond
               [(string=? verb "set") (not (member "local" said))]
               [(member verb '("listen" "prepare" "load" "attach")) #t]
               ;; A pragma sets by either of these forms.
               [(string=? verb "pragma") (exists (lambda (t) (or (eq? 'open (token-type t)) (string=? "=" (token-text sql t)))) tokens)]
               [(string=? verb "create") (and (or (member "temp" said) (member "temporary" said)) #t)]
               [else #f])))))

  ;; SET of a name with a dot, which is a setting of an application's or an
  ;; extension's own.
  (define (sets-dotted? sql)
    (let ([tokens (significant sql 'postgres)])
      (and (pair? tokens) (equal? "set" (token-word sql (car tokens)))
           (let ([rest (if (and (pair? (cdr tokens)) (equal? "session" (token-word sql (cadr tokens)))) (cddr tokens) (cdr tokens))])
             (and (pair? rest)
                  (or (and (pair? (cdr rest)) (eq? 'dot (token-type (cadr rest))))
                      (and (eq? 'quoted (token-type (car rest))) (memv #\. (string->list (token-text sql (car rest)))) #t)))))))

  ;; Whether it may set what the server cannot list, by itself or by code it
  ;; runs. calls is what read-calls said, or #f where it could not be asked.
  ;; In SQLite nothing sets but by its own words, and nothing is listed.
  (define (sets-unlisted? sql dialect calls)
    (if (eq? dialect 'sqlite)
        (sets-by-words? sql dialect)
        (let ([said (words sql (significant sql dialect))])
          (or (sets-dotted? sql)
              (and (pair? said) (member (car said) '("do" "call" "load")) #t)
              (not calls)
              (car calls)))))

  ;; For a statement whose answer never came, so that nobody can be asked
  ;; what it did: whether it could have left anything at all.
  (define (could-leave? sql dialect calls)
    (or (sets-by-words? sql dialect)
        (sets-unlisted? sql dialect calls)
        (exists (lambda (name) (member name '("pg_advisory_lock" "pg_advisory_lock_shared" "pg_try_advisory_lock" "pg_try_advisory_lock_shared")))
          (called-names sql dialect)))))
