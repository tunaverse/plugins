#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (hooks) (lsp) (syntax-tree) (ion) (ion-test server))

(define path (ion-test/server:in-project "tree.ion"))
(ion-test/server:write-file! (ion-test/server:in-project ".git/HEAD") "ref: refs/heads/main\n")
(ion-test/server:write-file! path "set x 1\n")

(define changed '())
(hooks:add! syntax-tree:changed (lambda (b) (set! changed (cons (syntax-tree:sources-of b) changed))))

(define b (ion-test/server:visit! path))

;; An answer's tree as Ion's server sends it; a node here is its kind, its
;; text, its line and character, and its children.
(define (ast node)
  (let-values ([(kind text line character) (apply values (list-head node 4))])
    `(("kind" . ,kind) ("text" . ,text) ("line" . ,line) ("character" . ,character) ("cursor" . #f) ("path" . #f)
      ("children" . ,(list->vector (map ast (list-tail node 4)))))))

(define answer 'null)
(define asked #f)
(define before-answer void)

(define (request-tree request c method params . rest)
  (cond
    [(string=? method "ion/describe")
     (set! asked params)
     (before-answer)
     `(("token" . null) ("ast" . ,(if (eq? answer 'null) 'null `(("path" . #()) ("tree" . ,(ast answer))))))]
    [else (apply request c method params rest)]))

(advice-add! lsp:request request-tree)

(define (source) (car (syntax-tree:sources-of b)))

(define (tree text node)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) text)
  (test-user:settle)
  (set! answer node)
  (syntax-tree:ask (source) b 1))

;; Each node's kind and text, by the ends worked out, outermost first.
(define (texts n)
  (let ([doc (buffers:document b)])
    (let loop ([n n])
      (cons (list (syntax-tree:node-kind n) (document:text doc (syntax-tree:node-start n) (syntax-tree:node-end n)))
            (apply append (map loop (syntax-tree:node-children n)))))))

(test "a buffer has its server's trees once the server manages it, and viewers are told, with nothing typed"
  (test-runner:wait-until (lambda () (pair? changed)))
  (check-equal? '("Ion's language server") (map syntax-tree:source-title (car changed)))
  (test-runner:wait-until (lambda () (ion-test/server:ion-connection b))))

(test "text the server sends whole gives the end, past characters of two UTF-16 units"
  (check-equal? '(("Statement" "set x '😀é' 1") ("Word" "set") ("Word" "x") ("Raw" "'😀é'") ("Word" "1"))
    (texts (tree "set x '😀é' 1\n"
             '("Statement" "set x '😀é' 1" 0 0 ("Word" "set" 0 0) ("Word" "x" 0 4) ("Raw" "'😀é'" 0 6) ("Word" "1" 0 12)))))
  (syntax-tree:ask (source) b 10)
  (check-equal? '(("line" . 0) ("character" . 10)) (cdr (assoc "position" asked))))

(test "a string, a block and forms in brackets over several lines end where they close, and a statement with its last child"
  (check-equal? '(("Statement" "set x \"a\nb\" #(i\n j) {\n  c (d\n 1)\n}") ("Word" "set") ("Word" "x") ("Template" "\"a\nb\"")
                  ("Parameters" "#(i\n j)") ("Word" "i") ("Word" "j") ("Block" "{\n  c (d\n 1)\n}") ("Statement" "c (d\n 1)") ("Word" "c")
                  ("Invocation" "(d\n 1)") ("Word" "d") ("Word" "1"))
    (texts (tree "set x \"a\nb\" #(i\n j) {\n  c (d\n 1)\n}\n"
             '("Statement" "set x \"a…" 0 0 ("Word" "set" 0 0) ("Word" "x" 0 4) ("Template" "\"a…" 0 6)
               ("Parameters" "#(i…" 1 3 ("Word" "i" 1 5) ("Word" "j" 2 1))
               ("Block" "{…" 2 4
                 ("Statement" "c (d…" 3 2 ("Word" "c" 3 2) ("Invocation" "(d…" 3 4 ("Word" "d" 3 5) ("Word" "1" 4 1)))))))))

(test "a word that itself ends in … is whole, and a statement ends no sooner than its last child, whatever it starts with"
  (check-equal? '(("Statement" "echo wait… more") ("Word" "echo") ("Word" "wait…") ("Word" "more"))
    (texts (tree "echo wait… more\n" '("Statement" "echo wait… more" 0 0 ("Word" "echo" 0 0) ("Word" "wait…" 0 5) ("Word" "more" 0 11)))))
  (check-equal? '(("Statement" "(a b) c (d\n e)") ("Invocation" "(a b)") ("Word" "a") ("Word" "b") ("Word" "c") ("Invocation" "(d\n e)") ("Word" "d") ("Word" "e"))
    (texts (tree "(a b) c (d\n e)\n"
             '("Statement" "(a b) c (d…" 0 0 ("Invocation" "(a b)" 0 0 ("Word" "a" 0 1) ("Word" "b" 0 3)) ("Word" "c" 0 6)
               ("Invocation" "(d…" 0 8 ("Word" "d" 0 9) ("Word" "e" 1 1)))))))

(test "in a list left open the tree ends with the word the cursor is in, and cut text that nothing ends goes to its line's end"
  (check-equal? '(("Statement" "set x [list 1\nec") ("Word" "set") ("Word" "x") ("List" "[list 1\nec") ("Word" "list") ("Word" "1") ("Word" "ec"))
    (texts (tree "set x [list 1\necho $x\n"
             '("Statement" "set x [list 1…" 0 0 ("Word" "set" 0 0) ("Word" "x" 0 4)
               ("List" "[list 1…" 0 6 ("Word" "list" 0 7) ("Word" "1" 0 12) ("Word" "ec" 1 0))))))
  (check-equal? '(("Word" "a-word-cut-by-the-server and more")) (texts (tree "a-word-cut-by-the-server and more\nx\n" '("Word" "a-word-cut…" 0 0)))))

(test "where the server has no tree there is none, and an edit made while it answers raises nothing"
  (check (not (tree "\n\n" 'null)))
  (set! before-answer (lambda () (buffers:replace! b 1 3 "")))
  (check-equal? '(1 10) (let ([n (tree "f {\n a\n}\n" '("Statement" "f {…" 0 0 ("Word" "f" 0 0) ("Block" "{…" 0 2 ("Statement" "a" 1 1 ("Word" "a" 1 1)))))])
                          (list (syntax-tree:node-start n) (+ 3 (syntax-tree:node-end n)))))
  (set! before-answer void))
