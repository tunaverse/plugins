#!tuna
(import (tuna) (test) (test-runner) (options) (files) (buffers) (document) (syntax) (lsp) (ion))

;; Ion's own server is the reference for where strings, comments and
;; brackets are, through its semantic tokens; it is not distributed, so
;; the comparison runs where a user names it and a folder of .ion files.
(define program (getenv "ION_PROGRAM"))
(define folder (getenv "ION_FILES"))
(unless (and program folder (path-absolute? program) (file-regular? program) (file-directory? folder))
  (test-runner:skip-file "set ION_PROGRAM to the absolute path of an ion program and ION_FILES to a folder of .ion files"))

(options:set! ion:program (list program))

(define (files-under path)
  (cond
    [(file-directory? path)
     (apply append (map (lambda (name) (files-under (string-append path "/" name))) (list-sort string<? (directory-list path))))]
    [(and (file-regular? path) (> (string-length path) 4) (string=? ".ion" (substring path (- (string-length path) 4) (string-length path))))
     (list path)]
    [else '()]))

(define (ref v . keys)
  (let loop ([v v] [keys keys])
    (if (null? keys) v (let ([p (and (list? v) (assoc (car keys) v))]) (and p (loop (cdr p) (cdr keys)))))))

(define (tokens c b)
  (let ([data (ref (lsp:request c "textDocument/semanticTokens/full" `(("textDocument" ("uri" . ,(lsp:path->uri (files:path b)))))) "data")]
        [legend (lsp:connection-capability c "semanticTokensProvider" "legend" "tokenTypes")]
        [doc (buffers:document b)])
    (let loop ([i 0] [line 0] [character 0] [acc '()])
      (if (>= i (vector-length data))
          (reverse acc)
          (let* ([line (+ line (vector-ref data i))]
                 [character (if (= (vector-ref data i) 0) (+ character (vector-ref data (+ i 1))) (vector-ref data (+ i 1)))])
            (let-values ([(s e) (lsp:range-bounds c b `(("start" ("line" . ,line) ("character" . ,character))
                                                        ("end" ("line" . ,line) ("character" . ,(+ character (vector-ref data (+ i 2))))))
                                                  (buffers:version b))])
              (loop (+ i 5) line character
                    (cons (list (vector-ref legend (vector-ref data (+ i 3))) s e (document:text doc s e)) acc))))))))

;; The server marks a docs block as one comment, while the lexer reads the
;; code in it.
(define (docs-blocks c b)
  (let ([answer (lsp:request c "ion/docs" `(("textDocument" ("uri" . ,(lsp:path->uri (files:path b))))))])
    (map (lambda (d)
           (let-values ([(s e) (lsp:range-bounds c b (ref d "range") (buffers:version b))]) (cons s e)))
         (if (vector? answer) (vector->list answer) '()))))

(define (outside? blocks start end)
  (not (exists (lambda (block) (and (<= (car block) start) (<= end (cdr block)))) blocks)))

;; The words that head a docs statement, such as doc file, are marked as
;; comment too.
(define (docs-head? doc blocks t)
  (and (string=? (car t) "comment")
       (not (char=? #\; (string-ref (cadddr t) 0)))
       (exists (lambda (block) (and (< (cadr t) (car block)) (= (document:line doc (cadr t)) (document:line doc (car block))))) blocks)))

(define (last-char text) (string-ref text (- (string-length text) 1)))

;; A string runs from its quote to the token that ends with the same
;; quote, its lines and a double-quoted string's interpolations included,
;; as a quote reads in Ion's Emacs syntax table; one left open runs to
;; the end of the text, whose line breaks the server gives no token. The
;; server splits a ''' string at its line breaks.
(define (ends-with? text end)
  (let ([n (string-length text)] [m (string-length end)])
    (and (>= n m) (string=? end (substring text (- n m) n)))))

(define (quote-of text)
  (if (and (>= (string-length text) 3) (string=? "'''" (substring text 0 3))) "'''" (string (string-ref text 0))))

(define (reference-spans tokens end)
  (let loop ([tokens tokens] [open #f] [acc '()])
    (if (null? tokens)
        (reverse (if open (cons (list 'string (car open) end) acc) acc))
        (let* ([t (car tokens)] [type (car t)] [s (cadr t)] [e (caddr t)] [text (cadddr t)])
          (cond
            [open
             (if (and (string=? type "string") (ends-with? text (cdr open)))
                 (loop (cdr tokens) #f (cons (list 'string (car open) e) acc))
                 (loop (cdr tokens) open acc))]
            [(and (string=? type "string") (memv (string-ref text 0) '(#\' #\")))
             (let ([mark (quote-of text)])
               (if (and (>= (string-length text) (* 2 (string-length mark))) (ends-with? text mark))
                   (loop (cdr tokens) #f (cons (list 'string s e) acc))
                   (loop (cdr tokens) (cons s mark) acc)))]
            [(string=? type "comment") (loop (cdr tokens) #f (cons (list 'comment s e) acc))]
            [(member text '("(" "[" "{")) (loop (cdr tokens) #f (cons (list 'open s e) acc))]
            [(member text '(")" "]" "}")) (loop (cdr tokens) #f (cons (list 'close s e) acc))]
            [(and (string=? type "type") (memv (string-ref text (- (string-length text) 1)) '(#\( #\[ #\{))) (loop (cdr tokens) #f (cons (list 'open (- e 1) e) acc))]
            [else (loop (cdr tokens) #f acc)])))))

;; The lexer ends a double-quoted string at a quote inside one of its
;; interpolations, so such a string is not compared; the server sends it in
;; pieces around the interpolations, whose parentheses say where it ends.
(define (strings-with-interpolated-quotes tokens)
  (define (quotes text) (filter (lambda (c) (char=? c #\")) (string->list text)))
  (define (parens type text)
    (if (member type '("punctuation" "type"))
        (fold-left (lambda (depth c) (+ depth (case c [(#\() 1] [(#\)) -1] [else 0]))) 0 (string->list text))
        0))
  (let loop ([tokens tokens] [found '()])
    (if (null? tokens)
        (reverse found)
        (let* ([t (car tokens)] [text (cadddr t)])
          (if (and (string=? (car t) "string") (char=? #\" (string-ref text 0)) (not (and (> (string-length text) 1) (ends-with? text "\""))))
              (let piece ([rest (cdr tokens)] [depth 0] [quoted? #f])
                (if (null? rest)
                    (loop (cdr tokens) found)
                    (let* ([u (car rest)] [type (car u)] [u-text (cadddr u)] [string? (string=? type "string")])
                      (cond
                        [(and string? (= depth 0) (ends-with? u-text "\""))
                         (loop (cdr rest) (if quoted? (cons (cons (cadr t) (caddr u)) found) found))]
                        [else
                         (piece (cdr rest) (+ depth (parens type u-text))
                                (or quoted? (and string? (> depth 0) (pair? (quotes u-text)))))]))))
              (loop (cdr tokens) found))))))

(define (lexer-spans b)
  (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l)))
       (filter (lambda (l) (memq (syntax:lexeme-class l) '(string comment open close)))
               (vector->list ((syntax:lexer ion:mode) (buffers:document b))))))

(define cases (string-append (getenv "HOME") "/cases"))

(mkdir cases)

(for-each
  (lambda (i text) (with-output-to-file (format "~a/~a.ion" cases i) (lambda () (display text))))
  (iota 11)
  '("str upper \"a ;; b\"\nstr upper 'a ;; b'\n"
    "set x 'it\\'s' ; set y 2\nset x a;b;;c\nx ;;; y\n  ;; z\n"
    "set x \"a \\\"q\\\" (+ 1 2) b\"\nset x \"\\(x)\"\n"
    "set x 'a\nset y 2\n"
    "set x \"a\nset y 2\n"
    "set x [1 2];; c\nset y {a 1}\nset x a'b'c ;;x\n"
    "x a\"b\"c\nx a:'b' $x'a' #'a' ('a') ['a'] {'a'} <'a'> a;'b' =\"c\" -'d'\n"
    "x 'a\\nb' \"a\\nb\" 'a\\\\' \"x\\\\\" y\nx 'a''b' \"\"\n(x ;; (\ny)\n"
    "x [a]'b' (a)'c' {a}\"d\"\nset f #(x) {+ $x 1}\nset m #{a 1}\n"
    "set a '''x ;; y 'q' ( [ }'''\nset b '''\n  multi ;; line\n  ''' ;; after\nset e '' ;; z\nset f ''''''\n"
    "set f #(x) {\n  'Doubles (x) ;; twice.'\n  example {body {f 1} result 2}\n} {* $x 2}\n"))

(define (differences path leave-out-interpolated-quotes?)
  (let* ([b (files:visit path)] [c (lsp:attach! b ion:server)])
    (test-runner:wait-until (lambda () (lsp:connection-capability c "semanticTokensProvider")))
    (let* ([doc (buffers:document b)] [docs (docs-blocks c b)]
           [served (filter (lambda (t) (and (outside? docs (cadr t) (caddr t)) (not (docs-head? doc docs t)))) (tokens c b))]
           [left (if leave-out-interpolated-quotes? (strings-with-interpolated-quotes served) '())]
           [reference (reference-spans (filter (lambda (t) (outside? left (cadr t) (caddr t))) served) (- (document:length doc) 1))]
           [all (filter (lambda (s) (outside? docs (cadr s) (caddr s))) (lexer-spans b))]
           [lexed (filter (lambda (s) (outside? left (cadr s) (caddr s))) all)]
           [marked (lambda (side) (lambda (s) (list side s (document:text doc (cadr s) (caddr s)))))])
      (values (length reference)
              (- (length all) (length lexed))
              (append (map (marked 'server) (filter (lambda (s) (not (member s lexed))) reference))
                      (map (marked 'lexer) (filter (lambda (s) (not (member s reference))) lexed)))))))

(test "for every string, comment and bracket Ion's server finds in each file outside its docs blocks and double-quoted strings with a quote in an interpolation, the lexer has the same, and no other"
  (let ([paths (append (files-under cases) (files-under folder))] [compared 0] [left-out 0])
    (check (pair? paths))
    (for-each
      (lambda (path)
        (let-values ([(count left found) (differences path #t)])
          (set! compared (+ compared count))
          (set! left-out (+ left-out left))
          (check-equal? (list path '()) (list path found))))
      paths)
    (printf "~a files, ~a spans of the server's compared, ~a of the lexer's left out for a quote in an interpolation\n" (length paths) compared left-out)))

(test "a quote inside a double-quoted string's interpolation ends the string for the lexer, as for Ion's Emacs syntax table"
  (let ([path (string-append (getenv "HOME") "/nested.ion")])
    (with-output-to-file path (lambda () (display "set x \"a (str upper \")\") b\"\n")))
    (let-values ([(count left found) (differences path #f)])
      (check-equal? '((server (string 7 24) "\"a (str upper \")\"") (server (close 24 25) ")")
                      (lexer (string 7 22) "\"a (str upper \"") (lexer (close 22 23) ")") (lexer (string 23 28) "\") b\""))
                    found))))
