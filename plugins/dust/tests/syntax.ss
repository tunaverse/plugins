#!tuna
(import (tuna) (test) (dust) (buffers) (document) (modes) (syntax) (comment-syntax))

(define (dust-buffer text)
  (let ([b (buffers:make (buffers:free-name "lexed.dust") text)])
    (modes:set-major-mode dust:mode b)
    b))

(define (as-list l)
  (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l) (syntax:lexeme-depth l)
        (syntax:lexeme-open-ended? l) (syntax:lexeme-mismatched? l)))

(define (asked b) (map as-list (syntax:lexemes b 0 (document:length (buffers:document b)))))

(define (fresh b) (map as-list (vector->list (dust:lexer (buffers:document b)))))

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

(define seed 20261218)

(define (next-random! n)
  (set! seed (modulo (+ (* seed 1103515245) 12345) 2147483648))
  (modulo (quotient seed 65536) n))

;; The plugin keeps the lexemes above an edit and lexes on from the line
;; it touched, to the position asked about, so a question between edits
;; leaves the next one to resume inside what an earlier one read.
(test "after each random edit, asked about near it and then over the whole text, the lexemes are those of the lexer on the new text"
  (let* ([unit "(defn f 'doc' [x]\n  ~'a ,(g\n    x) b'\n  {k '''\n    text\n    '''})\n; c\n[don't a;b /p/,(h)/q]\n"]
         [b (dust-buffer (apply string-append (map (lambda (i) unit) (iota 40))))])
    (let loop ([i 0])
      (when (< i 300)
        (let* ([size (document:length (buffers:document b))]
               [at (+ 1 (next-random! (- size 2)))])
          (if (= 0 (next-random! 3))
              (buffers:replace! b at (min (- size 1) (+ at 1 (next-random! 3))) "")
              (buffers:replace! b at at (list-ref pieces (next-random! (length pieces)))))
          (syntax:lexeme-at b (min (- (document:length (buffers:document b)) 1) (+ at (next-random! 400))))
          (let ([expected (fresh b)] [actual (asked b)])
            (if (equal? expected actual)
                (loop (+ i 1))
                (check-equal? expected actual))))))))

;; A value read alone from its start reads as a key, and a template's
;; later line read alone as plain text, so the text is read from its
;; line's start with the state there.
(test "inserted-lexeme gives the lexeme the lexer reads the inserted text's first character in within the whole text, after random edits"
  (let* ([unit "(defn f 'doc' [x]\n  ~'a ,(g\n    x) b'\n  {k '''\n    text\n    '''})\n; c\n[don't a;b /p/,(h)/q]\n"]
         [b (dust-buffer (apply string-append (map (lambda (i) unit) (iota 10))))])
    (let loop ([i 0])
      (when (< i 300)
        (let* ([doc (buffers:document b)] [size (document:length doc)]
               [at (+ 1 (next-random! (- size 2)))]
               [piece (list-ref pieces (next-random! (length pieces)))]
               [expected (let ([l (find (lambda (l) (and (<= (syntax:lexeme-start l) at) (< at (syntax:lexeme-end l))))
                                        (vector->list (dust:lexer (document:replace doc at at (document:from-datum piece)))))])
                           (and l (as-list l)))]
               [actual (let ([l (syntax:inserted-lexeme b at piece)]) (and l (as-list l)))])
          (if (equal? expected actual)
              (begin
                (if (= 0 (next-random! 3))
                    (buffers:replace! b at (min (- size 1) (+ at 1 (next-random! 3))) "")
                    (buffers:replace! b at at piece))
                (loop (+ i 1)))
              (check-equal? (list at piece expected) (list at piece actual))))))))
