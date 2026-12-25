#!tuna
(import (tuna) (test) (dust lexer))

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

(define (strings-and-comments text)
  (filter (lambda (l) (memq (car l) '(string comment))) (lexemes text)))

(test "words, strings, comments and brackets, each with its depth"
  (check-equal? '((open "(" 1) (atom "def" 1) (atom "x" 1) (atom "1" 1) (close ")" 1) (comment ";c" 0 open-ended)
                  (open "[" 1) (atom "don't" 1) (string "'a ; b'" 1) (atom "a;b" 1) (close "]" 1)
                  (open "{" 1) (atom "k" 1) (atom "v" 1) (close "}" 1))
                (lexemes "(def x 1) ;c\n[don't 'a ; b' a;b]\n{k v}")))

(test "an apostrophe opens a string only at the start of a token, and ; starts a comment only there"
  (check-equal? '((atom "a'b'c" 0) (string "'d'" 0) (atom "e" 0) (atom "a;b" 0) (atom "a" 0) (comment ";b" 0 open-ended))
                (lexemes "a'b'c 'd'e a;b a ;b"))
  (check-equal? '((open "(" 1) (atom "f" 1) (atom "x" 1) (close ")" 1) (comment ";c" 0 open-ended) (string "'a'" 0) (comment ";b" 0 open-ended))
                (lexemes "(f x);c\n'a';b"))
  (check-equal? '((open "[" 1) (comment ";c" 1 open-ended) (atom "1" 1) (close "]" 1)) (lexemes "[;c\n1]")))

(test "quoted, empty, fenced and multiline strings, escapes, a closing run longer than the fence, and a fence line followed by text inside a multiline string"
  (check-equal? '((string "'a\\nb'" 0) (string "''" 0) (string "''don't''" 0) (string "'''two '' here'''" 0)
                  (string "''ends with an apostrophe'''" 0) (string "''\\u0027tis''" 0) (string "'C:\\\\x'" 0))
                (strings-and-comments "'a\\nb' '' ''don't'' '''two '' here''' ''ends with an apostrophe''' ''\\u0027tis'' 'C:\\\\x'"))
  (check-equal? '((atom "note" 0) (string "'''\n ; text\n ''x''\n'''" 0) (atom "next" 0))
                (lexemes "note '''\n ; text\n ''x''\n'''\nnext"))
  (check-equal? '((open "[" 1) (string "'''\n a\n '''" 1) (close "]" 1)) (lexemes "['''\n a\n ''']"))
  (check-equal? '((string "'''\n a\n '''x\n'''" 0)) (strings-and-comments "'''\n a\n '''x\n''' ")))

(test "a template is a prefix and one string, embedded forms and strings included, over lines too"
  (check-equal? '((prefix "~" 0) (string "'a ,(str 'x') b'" 0)) (lexemes "~'a ,(str 'x') b'"))
  (check-equal? '((prefix "~" 0) (string "'Hi ,name,!'" 0) (prefix "~" 0) (string "''a ,'x' b''" 0) (prefix "~" 0) (string "'x,,y'" 0))
                (lexemes "~'Hi ,name,!' ~''a ,'x' b'' ~'x,,y'"))
  (check-equal? '((prefix "~" 0) (string "''" 0) (prefix "~" 0) (string "'''\n hi ,name\n '''" 0))
                (lexemes "~'' ~'''\n hi ,name\n '''"))
  (check-equal? '((open "(" 1) (atom "f" 1) (prefix "~" 1) (string "'a ,(g ;c\n  1) b'" 1) (close ")" 1))
                (lexemes "(f ~'a ,(g ;c\n  1) b')")))

(test "a JSON Pointer is one atom, with the parentheses its text holds; a comma embeds a form"
  (check-equal? '((open "(" 1) (atom "get" 1) (atom "m" 1) (atom "/items/0/-1" 1) (close ")" 1) (atom "/a(b)c/d" 0) (atom "/a~1b" 0))
                (lexemes "(get m /items/0/-1) /a(b)c/d /a~1b"))
  (check-equal? '((atom "/users/" 0) (prefix "," 0) (atom "id" 0) (atom "/name" 0) (atom "/users/" 0) (prefix "," 0) (atom "id/name" 0))
                (lexemes "/users/,id,/name /users/,id/name"))
  (check-equal? '((atom "/a/" 0) (prefix "," 0) (open "(" 1) (atom "f" 1) (atom "x" 1) (close ")" 1) (atom "/b" 0))
                (lexemes "/a/,(f x)/b")))

(test "an invocation's head may be one name starting with / or <; elsewhere < opens a tag group"
  (check-equal? '((open "(" 1) (atom "/" 1) (atom "10" 1) (atom "2" 1) (close ")" 1)
                  (open "(" 1) (atom "<" 1) (atom "n" 1) (atom "1" 1) (close ")" 1)
                  (open "(" 1) (atom "<=" 1) (atom "a" 1) (close ")" 1))
                (lexemes "(/ 10 2) (< n 1) (<= a)"))
  (check-equal? '((atom "<" 0) (atom "staff" 0) (prefix "!" 0) (atom "admin" 0) (string "'a b'" 0) (atom ">" 0))
                (lexemes "<staff !admin 'a b'>")))

(test "prefixes: quotation, mute, tags, and a semicolon right after a prefix is an atom"
  (check-equal? '((prefix "`" 0) (open "(" 1) (atom "a" 1) (prefix "," 1) (atom "b" 1) (prefix ",@" 1) (atom "c" 1) (close ")" 1)
                  (prefix "\\" 0) (open "(" 1) (atom "f" 1) (close ")" 1) (prefix "#mute" 0) (atom "x" 0)
                  (prefix "\\" 0) (atom ";y" 0) (prefix "," 0) (atom ";z" 0))
                (lexemes "`(a ,b ,@c) \\(f) #mute x \\;y ,;z")))

(test "a bare key holds brackets and semicolons, but a } no { in it opened closes the map"
  (check-equal? '((open "{" 1) (atom "a[;b" 1) (atom "1" 1) (atom "/people/{id}" 1) (atom "2" 1) (close "}" 1))
                (lexemes "{a[;b 1 /people/{id} 2}"))
  (check-equal? '((open "{" 1) (open "[" 2) (atom "name" 2) (close "]" 2) (atom "true" 1) (atom "false" 1)
                  (atom "<" 1) (atom "a" 1) (atom ">" 1) (string "'k'" 1) (atom "v" 1) (close "}" 1))
                (lexemes "{[name] true false <a> 'k' v}"))
  (check-equal? '((open "{" 1) (atom "a" 1) (close "}" 1)) (lexemes "{a}"))
  (check-equal? '((open "{" 1) (atom "a" 1) (open "(" 2) (atom "f" 2) (close ")" 2) (atom "b[" 1) (atom "1" 1) (close "}" 1))
                (lexemes "{a (f)\n b[ 1}")))

(test "a string its line leaves open ends there, a multiline string the text leaves open runs to its end"
  (check-equal? '((open "(" 1) (atom "def" 1) (atom "x" 1) (string "'Ada" 1 open-ended) (open "(" 2) (atom "y" 2) (close ")" 2))
                (lexemes "(def x 'Ada\n(y)"))
  (check-equal? '((string "''don't" 0 open-ended) (atom "x" 0)) (lexemes "''don't\nx"))
  (check-equal? '((string "'''\nopen\n" 0 open-ended)) (lexemes "'''\nopen\n")))

(test "depth counts from the start; a closing bracket of another shape is mismatched, one with no opening has depth 0"
  (check-equal? '((open "(" 1) (atom "a" 1) (close "]" 1 mismatched) (open "[" 1) (atom "b" 1) (close ")" 1 mismatched) (close ")" 0))
                (lexemes "(a] [b) )")))

(define sample
  "(defn greet 'Hello.' [name] ~'Hi ,name,!')\n{a[;b 1\n /people/{id} '''\n  text ''x''\n  '''}\n(f ~'a ,(g\n  1) b' /x/,(h)/y \\(m) #t 1)\n<staff !admin\n 'a b'> ;c\n''don't'' a;b '\n")

(test "the lexer never raises: every prefix of a text of every kind lexes"
  (check (for-all (lambda (n) (let-values ([(all lines) (lex-all (substring sample 0 n))]) (list? all)))
                  (iota (+ (string-length sample) 1)))))

;; The syntax plugin lexes on from any line start it holds the state of.
(test "lexing from each line start with its state gives the lexemes lexing the whole text gives from there; a line start in a template has none"
  (let-values ([(all lines) (lex-all sample)])
    (for-each
      (lambda (line)
        (let* ([state (cdr line)] [from (or (state-open-start state) (car line))] [acc '()])
          (lex (substring sample from (string-length sample)) state (lambda (i) (+ i from)) (lambda (i) (+ i from)) #t
            (lambda (class start end depth open-ended? mismatched?)
              (set! acc (cons (list class start end depth open-ended? mismatched?) acc)))
            (lambda (index state) #f))
          (check-equal? (filter (lambda (l) (>= (cadr l) from)) all) (reverse acc))))
      (filter cdr lines))
    (check-equal? '("  1) b'") (map (lambda (line) (substring sample (car line) (+ (car line) 7))) (remp cdr lines)))
    (check-equal? (length lines) (length (filter (lambda (c) (char=? c #\newline)) (string->list sample))))))

(test "text that is not the last and ends inside a multiline string or template lexes to #f"
  (check-equal? #f (lex "a '''\n b\n" start-state values values #f (lambda args #f) (lambda args #f)))
  (check-equal? #f (lex "~'a\n" start-state values values #f (lambda args #f) (lambda args #f)))
  (check (lex "'a\n" start-state values values #f (lambda args #f) (lambda args #f))))
