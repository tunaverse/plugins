#!tuna
(import (tuna) (test) (dust) (buffers) (document) (modes) (syntax) (comment-syntax) (syntax-test edits))

(define (dust-buffer text)
  (let ([b (buffers:make (buffers:free-name "lexed.dust") text)])
    (modes:set-major-mode dust:mode b)
    b))

(test "the mode's lexer is the plugin's; its language writes ; comments and has three bracket pairs"
  (check (eq? dust:lexer (syntax:lexer dust:mode)))
  (check-equal? '((#\( . #\)) (#\[ . #\]) (#\{ . #\})) (syntax:mode-bracket-pairs dust:mode))
  (let-values ([(start end) (comment-syntax:delimiters (dust-buffer ""))])
    (check-equal? '(";" "") (list start end))))

(test "the questions read strings, comments and brackets as the lexer does"
  (let ([b (dust-buffer "(def x ''don't'') ; c\n[a'b '''\n (x\n ''']\n")])
    (check-equal? 'string (syntax:lexeme-class (syntax:lexeme-at b 10)))
    (check-equal? 'comment (syntax:lexeme-class (syntax:lexeme-at b 20)))
    (check-equal? 'atom (syntax:lexeme-class (syntax:lexeme-at b 26)))
    (check-equal? 'string (syntax:lexeme-class (syntax:lexeme-at b 33)))
    (check-equal? '(23) (map syntax:lexeme-start (syntax:openings b 33)))
    (check-equal? 18 (syntax:sexp-after b 1))))

(define pieces '("'" "''" "'''\n" "~'" "," "(" ")" "[" "]" "{" "}" ";" "\n" " " "x" "/a/" "<" ">" "\\"))

(define fragments
  '("(defn f 'doc' [x]\n" "  ~'a ,(g\n    x) b'\n" "  {k '''\n    text\n    '''})\n" "; c\n" "[don't a;b /p/,(h)/q]\n"))

(test "after any edits, the lexemes and the lexeme an insertion would make are those of the lexer on the new text"
  (syntax-test/edits:check-lexemes fragments pieces dust-buffer))

(test "a quote typed at the start of a line that a template runs over makes the text above it no template, and a second one leaves the lexemes in order"
  (let ([b (dust-buffer "~'a ,(g\nx) b'\n")])
    (for-each
      (lambda (expected)
        (syntax:lexeme-at b 1)
        (buffers:insert! b 9 "'")
        (check-equal? expected (map (lambda (l) (document:text (buffers:document b) (syntax:lexeme-start l) (syntax:lexeme-end l)))
                                    (syntax:lexemes b 0 (document:length (buffers:document b))))))
      '(("~" "'a ,(g" "'x) b'") ("~" "'a ,(g" "''x) b'")))))
