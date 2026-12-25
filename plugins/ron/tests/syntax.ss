#!tuna
(import (tuna) (test) (ron) (buffers) (document) (modes) (syntax) (comment-syntax) (syntax-test edits))

(define (ron-buffer text)
  (let ([b (buffers:make (buffers:free-name "lexed.ron") text)])
    (modes:set-major-mode ron:mode b)
    b))

(test "the mode's lexer is the plugin's; its language writes ; comments and has two bracket pairs"
  (check (eq? ron:lexer (syntax:lexer ron:mode)))
  (check-equal? '((#\[ . #\]) (#\{ . #\})) (syntax:mode-bracket-pairs ron:mode))
  (let-values ([(start end) (comment-syntax:delimiters (ron-buffer ""))])
    (check-equal? '(";" "") (list start end))))

(test "the questions read strings, comments and brackets as the lexer does"
  (let ([b (ron-buffer "title Bagwell's (x) ; c\nitems [\n '''\n  a [\n  '''\n]\n")])
    (check-equal? 'atom (syntax:lexeme-class (syntax:lexeme-at b 10)))
    (check-equal? 'comment (syntax:lexeme-class (syntax:lexeme-at b 23)))
    (check-equal? 'string (syntax:lexeme-class (syntax:lexeme-at b 38)))
    (check-equal? '(31) (map syntax:lexeme-start (syntax:openings b 38)))
    (check-equal? 51 (syntax:sexp-after b 31))))

(define pieces '("'" "''" "'''\n" "," "(" "[" "]" "{" "}" ";" "\n" " " "x" "<" ">" "#t "))

(define fragments
  '("name Ada Lovelace, ; who\n" "items [\n Ada Lovelace\n x [y] z\n" " '''\n  a ''x''\n  '''\n" "]\n" "m {a[;b 1 <x !y>\n"
    " b ''don't''}\n" "note see it\n"))

(test "after any edits, the lexemes and the lexeme an insertion would make are those of the lexer on the new text"
  (syntax-test/edits:check-lexemes fragments pieces ron-buffer))

(test "a map's opening brace matches its closing brace lines below, asked first in a fresh buffer"
  (let* ([b (ron-buffer "m {\n  a 1\n  b 2\n}\nn 3\n")]
         [open (find (lambda (l) (eq? 'open (syntax:lexeme-class l))) (syntax:lexemes b 0 4))]
         [close (syntax:match b open)])
    (check-equal? 'close (and close (syntax:lexeme-class close)))
    (check-equal? "}" (and close (document:text (buffers:document b) (syntax:lexeme-start close) (syntax:lexeme-end close))))))
