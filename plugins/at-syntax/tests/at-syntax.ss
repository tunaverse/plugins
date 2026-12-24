#!tuna
(import (tuna) (test) (at-syntax lexer) (racket lexer))

(define plain (make-header #\@ #t '()))

(define (lexemes text)
  (let ([found '()])
    (lex text #f plain read-lexeme #t (lambda (i) i)
      (lambda (class start end depth open-ended? mismatched? role)
        (set! found (cons (list class (substring text start end)) found)))
      (lambda (index state) #f))
    (reverse found)))

(test "a command, its arguments and its body touch, and a command alone is a name"
  (check-equal? '((prefix "@") (atom "foo") (open "[") (atom "1") (close "]") (open "{") (atom "bar") (close "}")
                  (prefix "@") (atom "baz") (atom "[x]"))
                (lexemes "@foo[1]{bar} @baz [x]"))
  (check-equal? '((prefix "@") (atom "a") (atom "'b,c")) (lexemes "@a'b,c")))

(test "braces nest in a body and are text outside one"
  (check-equal? '((prefix "@") (atom "f") (open "{") (atom "a") (open "{") (atom "b") (close "}") (atom "c") (close "}")
                  (atom "}{"))
                (lexemes "@f{a{b}c} }{")))

(test "an alternative body closes at its own delimiter, and its commands start with its prefix"
  (check-equal? '((prefix "@") (atom "f") (open "|<<{") (atom "a") (atom "}|") (atom "@b") (prefix "|<<@") (atom "c")
                  (open "{") (atom "d") (close "}") (close "}>>|"))
                (lexemes "@f|<<{a }| @b |<<@c{d}}>>|")))

(test "@; comments to the line's end, and @;{ } comments a balanced body"
  (check-equal? '((atom "a") (comment "@; b {") (atom "c") (comment "@;{d {e} @f{g}}") (atom "h"))
                (lexemes "a @; b {\nc @;{d {e} @f{g}} h"))
  (check-equal? '((atom "a") (comment "@;|{}b}|") (atom "c")) (lexemes "a @;|{}b}| c")))

(test "@|name| and @|(expr)| are escapes, @|| an empty one, and a bar ends a name in one"
  (check-equal? '((prefix "@") (open "|") (atom "a") (close "|") (atom ".") (prefix "@") (open "|") (close "|")
                  (prefix "@") (open "|") (atom "b") (close "|") (atom "c"))
                (lexemes "@|a|. @|| @|b|c"))
  (check-equal? '((prefix "@") (open "|") (open "(") (atom "f") (atom "|x y|") (close ")") (close "|"))
                (lexemes "@|(f |x y|)|"))
  (check-equal? '((prefix "@") (open "|") (atom "a") (atom "b")) (lexemes "@|a b")))

(test "in a body a bar after the command character is an escape even before a brace"
  (check-equal? '((prefix "@") (open "|") (open "{") (atom "a") (close "}") (close "|"))
                (lexemes "@|{a}|")))

(test "@\"…\" is literal text, and prefixes come before the command"
  (check-equal? '((prefix "@") (string "\"a@b{\"") (prefix "@") (prefix "'") (atom "x") (open "{") (close "}")
                  (prefix "@") (prefix "#,@") (atom "y"))
                (lexemes "@\"a@b{\" @'x{} @#,@y")))

(test "a command may be a form, and a form a command again"
  (check-equal? '((prefix "@") (open "(") (atom "f") (close ")") (open "{") (atom "a") (close "}") (prefix "@")
                  (prefix "@") (atom "x") (open "{") (atom "a") (close "}") (open "{") (atom "b") (close "}"))
                (lexemes "@(f){a} @@x{a}{b}")))

(test "the Scheme among commands is read by its own lexer, and commands nest in it"
  (check-equal? '((prefix "@") (atom "f") (open "[") (atom "#\\]") (atom "a@b") (prefix "@") (atom "c") (open "{")
                  (atom "d") (close "}") (close "]"))
                (lexemes "@f[#\\] a@b @c{d}]")))

(test "a closing bracket of another shape is mismatched, and an unclosed string, comment or body is read"
  (define (marks text)
    (let ([found '()])
      (lex text #f plain read-lexeme #t (lambda (i) i)
        (lambda (class start end depth open-ended? mismatched? role)
          (when (or open-ended? mismatched?) (set! found (cons (list (substring text start end) open-ended? mismatched?) found))))
        (lambda (index state) #f))
      (reverse found)))
  (check-equal? '(("}" #f #t)) (marks "@f[a}"))
  (check-equal? '(("\"b" #t #f)) (marks "@f[\"b"))
  (check-equal? '(("@;{c" #t #f)) (marks "@;{c"))
  (check-equal? '() (marks "@f{d"))
  (check-equal? '() (marks "@|foo| x"))
  (check-equal? '() (marks "@f{@|#t| x}")))

(define (all-lexemes text header)
  (let ([found '()] [states '()])
    (lex text #f header read-lexeme #t (lambda (i) i)
      (lambda (class start end depth open-ended? mismatched? role)
        (set! found (cons (list class start end depth open-ended? mismatched?) found)))
      (lambda (index state) (set! states (cons (cons index state) states))))
    (values (reverse found) (reverse states))))

;; As the resumer does, from the state at a line start, reading again the
;; string or comment the line is inside.
(define (resumed text line state)
  (let* ([from (or (state-open-start state) line)] [found '()])
    (lex (substring text from (string-length text)) state plain read-lexeme #t (lambda (i) (+ i from))
      (lambda (class start end depth open-ended? mismatched? role)
        (when (>= (+ end from) line)
          (set! found (cons (list class (+ start from) (+ end from) depth open-ended? mismatched?) found))))
      (lambda (index state) #f))
    (reverse found)))

(define (resumes-as-whole? text)
  (let-values ([(whole states) (all-lexemes text plain)])
    (for-all (lambda (s)
               (equal? (filter (lambda (l) (>= (caddr l) (car s))) whole) (resumed text (car s) (cdr s))))
             states)))

(test "a lex resumed at any line start gives the lexemes of the whole text after it"
  (check (resumes-as-whole? "a\n@f[\"b\nc\" d]{e\nf\n@;{g\n@h{\n}\n} i\n|<<{j}\n@k|<<{\nl |<<@m{\nn}}>>|\n}\n@(p\n #| q\n |# r)\n@\"s\nt\"\n@'x{y}\n"))
  (check (resumes-as-whole? "@a[\n;b\n#;(c\n d)\n#<<END\ne\nEND\n]{f}\n")))

(test "no text makes the lex raise, and lexemes are in order within it"
  (define alphabet "@@@@[]{}()|;'`,#\\\"<> ab\n")
  (define (next seed) (mod (+ (* seed 1103515245) 12345) 2147483648))
  (let loop ([i 0] [seed 1])
    (when (< i 3000)
      (let build ([j 0] [seed seed] [chars '()])
        (if (< j 40)
            (build (+ j 1) (next seed) (cons (string-ref alphabet (mod (div seed 65536) (string-length alphabet))) chars))
            (let* ([text (list->string chars)])
              (let-values ([(found states) (all-lexemes text plain)])
                (unless (let ordered ([ls found] [after 0])
                          (or (null? ls)
                              (and (<= after (cadr (car ls))) (< (cadr (car ls)) (caddr (car ls)))
                                   (<= (caddr (car ls)) (string-length text))
                                   (ordered (cdr ls) (caddr (car ls))))))
                  (error 'lex "lexemes out of order" text)))
              (loop (+ i 1) seed)))))))
