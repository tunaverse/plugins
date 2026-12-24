#!tuna
(import (tuna) (test) (ron lexer))

(define (lex-all text)
  (let ([acc '()] [lines '()])
    (lex text start-state values values #t
      (lambda (class start end depth open-ended? mismatched?)
        (set! acc (cons (list class start end depth open-ended? mismatched?) acc)))
      (lambda (index state) (set! lines (cons (cons index state) lines))))
    (values (reverse acc) (reverse lines))))

(define (lexemes text)
  (let-values ([(all lines) (lex-all text)])
    (map (lambda (l)
           (let-values ([(class start end depth open-ended? mismatched?) (apply values l)])
             (append (list class (substring text start end) depth)
                     (if open-ended? '(open-ended) '())
                     (if mismatched? '(mismatched) '()))))
         all)))

(test "a member's bare value runs to its line's end, a closing bracket or a comment after a blank, less a final comma"
  (check-equal? '((atom "name" 0) (atom "Ada Lovelace" 0) (atom "summary" 0) (atom "Plain text, with punctuation" 0)
                  (atom "title" 0) (atom "Bagwell's ideas (notes)" 0) (atom "a" 0) (atom "a;b" 0) (atom "b" 0) (atom "a" 0)
                  (comment "; note" 0 open-ended))
                (lexemes "name Ada Lovelace\nsummary Plain text, with punctuation,\ntitle Bagwell's ideas (notes)\na a;b\nb a ; note\n"))
  (check-equal? '((atom "person" 0) (open "{" 1) (atom "name" 1) (atom "Ada {x" 1) (close "}" 1) (atom "age" 0) (atom "36" 0) (close "}" 0))
                (lexemes "person {\n name Ada {x}\n age 36}")))

(test "a block list's line is one value unless a word on it starts a container; a packed or compact list holds words"
  (check-equal? '((atom "items" 0) (open "[" 1) (atom "Ada Lovelace" 1) (atom "42" 1) (atom "a 'b c' d" 1)
                  (atom "x" 1) (open "[" 2) (atom "y" 2) (close "]" 2) (atom "z" 1) (string "'q'" 1) (atom "r" 1) (close "]" 1))
                (lexemes "items [\n Ada Lovelace\n 42\n a 'b c' d\n x [y] z\n 'q' r\n]"))
  (check-equal? '((open "[" 1) (atom "Ada" 1) (atom "Lovelace" 1) (atom "42" 1) (close "]" 1)
                  (open "[" 1) (atom "don't" 1) (atom "(x)" 1) (atom "\"hi\"" 1) (atom "a;b" 1) (close "]" 1))
                (lexemes "[Ada Lovelace\n 42]\n[don't (x) \"hi\" a;b]")))

(test "a ; starts a comment at a token's start, as right after an opening bracket"
  (check-equal? '((atom "fields" 0) (open "[" 1) (comment "; c" 1 open-ended) (atom "1 2" 1) (close "]" 1))
                (lexemes "fields [; c\n  1 2]")))

(test "keys hold brackets and semicolons; tags, tag groups and quoted keys"
  (check-equal? '((atom "m" 0) (open "{" 1) (atom "a[;b" 1) (atom "1" 1) (string "'age in years'" 1) (atom "2" 1)
                  (atom "<" 1) (atom "x" 1) (prefix "!" 1) (atom "y" 1) (atom ">" 1) (close "}" 1)
                  (atom "ref" 0) (prefix "#link" 0) (atom "42" 0) (atom "ref" 0) (prefix "#mute" 0) (open "[" 1) (atom "one" 1) (close "]" 1))
                (lexemes "m {a[;b 1 'age in years' 2 <x !y>}\nref #link 42\nref #mute [one]"))
  (check-equal? '((atom "k" 0) (open "{" 1) (atom "a" 1) (close "}" 1)) (lexemes "k {a}")))

(test "quoted, empty, fenced and multiline strings"
  (check-equal? '((atom "a" 0) (string "''" 0) (atom "b" 0) (string "''don't''" 0) (atom "c" 0) (string "'a\\nb'" 0)
                  (atom "note" 0) (string "'''\n ; text\n ''x''\n'''" 0) (atom "next" 0) (atom "42" 0))
                (lexemes "a ''\nb ''don't''\nc 'a\\nb'\nnote '''\n ; text\n ''x''\n'''\nnext 42")))

(test "a string its line leaves open ends there; a multiline string the text leaves open runs to its end"
  (check-equal? '((atom "q" 0) (string "'Ada" 0 open-ended) (atom "z" 0) (atom "1" 0)) (lexemes "q 'Ada\nz 1"))
  (check-equal? '((atom "q" 0) (string "'''\nopen\n" 0 open-ended)) (lexemes "q '''\nopen\n")))

(test "a closing bracket of another shape is mismatched, one with no opening has depth 0; parentheses are text"
  (check-equal? '((open "[" 1) (atom "a" 1) (close "}" 1 mismatched) (atom "x" 0) (atom "a" 0) (close "]" 0) (atom "b" 0))
                (lexemes "[a}\nx a]b"))
  (check-equal? '((atom "(" 0)) (lexemes "(")))

(define sample
  "name Ada Lovelace, ; who\nitems [\n Ada Lovelace\n x [y] z\n '''\n  a ''x''\n  '''\n]\nm {a[;b 1 <x !y>\n b ''don't''}\nnote '''\n text\n'''\nref #link [1 2]\nq 'open\n")

(test "the lexer never raises: every prefix of a text of every kind lexes"
  (check (for-all (lambda (n) (let-values ([(all lines) (lex-all (substring sample 0 n))]) (list? all)))
                  (iota (+ (string-length sample) 1)))))

;; The syntax plugin lexes on from any line start it holds the state of.
(test "lexing from each line start with its state gives the lexemes lexing the whole text gives from there"
  (let-values ([(all lines) (lex-all sample)])
    (for-each
      (lambda (line)
        (let* ([state (cdr line)] [from (or (state-open-start state) (car line))] [acc '()])
          (lex (substring sample from (string-length sample)) state (lambda (i) (+ i from)) (lambda (i) (+ i from)) #t
            (lambda (class start end depth open-ended? mismatched?)
              (set! acc (cons (list class start end depth open-ended? mismatched?) acc)))
            (lambda (index state) #f))
          (check-equal? (filter (lambda (l) (>= (cadr l) from)) all) (reverse acc))))
      lines)
    (check-equal? (length lines) (length (filter (lambda (c) (char=? c #\newline)) (string->list sample))))))

(test "text that is not the last and ends inside a multiline string lexes to #f"
  (check-equal? #f (lex "a '''\n b\n" start-state values values #f (lambda args #f) (lambda args #f)))
  (check (lex "a 'b\n" start-state values values #f (lambda args #f) (lambda args #f))))
