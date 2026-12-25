(library (sql parameters)
  (export statement-parameters bind-parameters sql-parameter? sql-parameter-name sql-parameter-start sql-parameter-end)
  (import (chezscheme) (sql scanner))

  (define-record-type sql-parameter
    (sealed #t)
    (fields name start end))

  ;; In a[1:n] and a[:n] the colon is a slice's, not a variable's, where
  ;; in ARRAY[:n] it is a variable's.
  (define (array-bracket? sql previous brackets)
    (and previous
         (or (equal? (token-word sql previous) "array")
             (and (memq (token-type previous) '(open-bracket comma)) (pair? brackets) (car brackets)))))

  (define (slice-colon? sql previous)
    (case (token-type previous)
      [(number quoted string parameter variable close close-bracket open-bracket) #t]
      [(word)
       (not (member (token-word sql previous)
              '("and" "or" "not" "then" "else" "when" "case" "select" "between" "like" "ilike" "in" "to" "escape")))]
      [else #f]))

  (define (quoted-variable? sql t)
    (char=? (string-ref sql (fx+ (token-start t) 1)) #\"))

  (define (variable-name sql t)
    (let ([s (substring sql (fx+ (token-start t) 1) (token-end t))])
      (if (memv (string-ref s 0) '(#\' #\"))
          (substring s 1 (fx- (string-length s) 1))
          s)))

  (define (sqlite-parameters sql)
    (fold-right
      (lambda (t found)
        (if (eq? (token-type t) 'parameter)
            (let ([name (token-text sql t)])
              (cons (make-sql-parameter (and (not (string=? name "?")) name) (token-start t) (token-end t)) found))
            found))
      '()
      (scan-tokens sql 'sqlite)))

  (define (postgres-parameters sql)
    (let loop ([tokens (filter significant-token? (scan-tokens sql 'postgres))]
               [previous #f]
               [brackets '()]
               [found '()])
      (if (null? tokens)
          (reverse found)
          (let* ([t (car tokens)] [rest (cdr tokens)])
            (define (next brackets found) (loop rest t brackets found))
            (case (token-type t)
              [(open-bracket) (next (cons (array-bracket? sql previous brackets) brackets) found)]
              [(close-bracket) (next (if (pair? brackets) (cdr brackets) brackets) found)]
              [(parameter)
               (next brackets (cons (make-sql-parameter (token-text sql t) (token-start t) (token-end t)) found))]
              [(variable)
               (if (and (pair? brackets) (not (car brackets)) (slice-colon? sql previous))
                   (next brackets found)
                   (next brackets (cons (make-sql-parameter (variable-name sql t) (token-start t) (token-end t)) found)))]
              [else (next brackets found)])))))

  (define (statement-parameters sql dialect)
    (unless (string? sql) (assertion-violation 'statement-parameters "not a string" sql))
    (case dialect
      [(postgres) (postgres-parameters sql)]
      [(sqlite) (sqlite-parameters sql)]
      [else (assertion-violation 'statement-parameters "neither postgres nor sqlite" dialect)]))

  (define (positional? sql p) (char=? (string-ref sql (sql-parameter-start p)) #\$))

  ;; PostgreSQL takes only $n.
  (define (bind-parameters sql)
    (unless (string? sql) (assertion-violation 'bind-parameters "not a string" sql))
    (let*-values ([(parameters) (postgres-parameters sql)]
                  [(positional named) (partition (lambda (p) (positional? sql p)) parameters)])
      (when (and (pair? positional) (pair? named))
        (error 'bind-parameters "the statement has both $n and :name parameters"))
      (for-each
        (lambda (p)
          (when (char=? (string-ref sql (fx+ (sql-parameter-start p) 1)) #\")
            (error 'bind-parameters "psql's :\"name\" puts in an identifier, which cannot be sent as a value"
              (sql-parameter-name p))))
        named)
      (let loop ([rest named] [copied 0] [parts '()] [names '()] [swaps '()] [length-sent 0])
        (if (null? rest)
            (values
              (apply string-append (reverse (cons (substring sql copied (string-length sql)) parts)))
              names
              (lambda (position)
                (unless (and (fixnum? position) (fx> position 0))
                  (assertion-violation 'bind-parameters "not a position from 1" position))
                (let* ([sent (fx- position 1)]
                       ;; Each swap is (from to start end), the newest first.
                       [swap (find (lambda (s) (fx>= sent (car s))) swaps)])
                  (fxmin (string-length sql)
                    (cond
                      [(not swap) sent]
                      [(fx< sent (cadr swap)) (caddr swap)]
                      [else (fx+ (cadddr swap) (fx- sent (cadr swap)))])))))
            (let* ([p (car rest)]
                   [name (sql-parameter-name p)]
                   [names (if (member name names) names (append names (list name)))]
                   [dollar (string-append "$" (number->string (fx+ 1 (fx- (length names) (length (member name names))))))]
                   ;; PostgreSQL reads LIMIT$1 as one name.
                   [joins? (and (fx> (sql-parameter-start p) 0)
                                (identifier-char? (string-ref sql (fx- (sql-parameter-start p) 1))))]
                   [before (string-append (substring sql copied (sql-parameter-start p)) (if joins? " " ""))]
                   [from (fx+ length-sent (string-length before))]
                   [to (fx+ from (string-length dollar))])
              (loop (cdr rest) (sql-parameter-end p) (cons* dollar before parts) names
                    (cons (list from to (sql-parameter-start p) (sql-parameter-end p)) swaps) to)))))))
