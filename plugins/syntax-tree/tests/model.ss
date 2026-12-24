#!tuna
(import (tuna) (test) (test-user) (hooks) (buffers) (syntax-tree))

(define make-node syntax-tree:make-node)

(define (leaf kind start end) (make-node kind start end '()))

(define (kinds nodes) (map syntax-tree:node-kind nodes))

(define (raised thunk)
  (guard (c [(message-condition? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'nothing))

(define (path-kinds . arguments) (kinds (apply syntax-tree:path arguments)))

;; f(a, b) + c at 1
(define sum
  (make-node "sum" 1 13
    (list (make-node "call" 1 8
            (list (leaf "name" 1 2)
                  (make-node "arguments" 2 8 (list (leaf "(" 2 3) (leaf "a" 3 4) (leaf "," 4 5) (leaf "b" 6 7) (leaf ")" 7 8)))))
          (leaf "c" 11 12))))

(test "a node has what it was made with, and what no option gave it is absent"
  (let ([plain (leaf "name" 3 5)]
        [full (make-node "+" 4 5 (lambda () '())
                (syntax-tree:node-options [role "operator"] [minor #t] [problem (syntax-tree:problem missing)] [count 3] [minor-count 1]))])
    (define (facts n)
      (map (lambda (part) (part n))
           (list syntax-tree:node-kind syntax-tree:node-start syntax-tree:node-end syntax-tree:node-role syntax-tree:node-minor?
                 syntax-tree:node-problem syntax-tree:node-count syntax-tree:node-minor-count)))
    (check-equal? '("name" 3 5 #f #f #f 0 0) (facts plain))
    (check-equal? '("+" 4 5 "operator" #t missing 3 1) (facts full))
    (check-equal? '(#t #f) (map syntax-tree:node? (list plain "name")))))

(test "children read are counted, whatever the count said"
  (let ([n (make-node "call" 1 5 (lambda () (list (leaf "a" 1 2) (make-node "," 2 3 '() (syntax-tree:node-options [minor #t]))))
             (syntax-tree:node-options [count 7]))])
    (define (facts) (list (syntax-tree:node-children-read? n) (syntax-tree:node-count n) (syntax-tree:node-minor-count n)))
    (check-equal? '(#f 7 0) (facts))
    (syntax-tree:node-children n)
    (check-equal? '(#t 2 1) (facts))))

(test "a children procedure is called once, when first needed, though two tasks need it at once"
  (let* ([calls 0] [resume #f] [answers '()]
         [n (make-node "block" 1 5 (lambda () (set! calls (+ calls 1)) (suspend (lambda (r) (set! resume r))) (list (leaf "a" 1 2))))]
         [read! (lambda () (spawn-task (lambda (restore) (set! answers (cons (kinds (syntax-tree:node-children n)) answers)))))])
    (check-equal? 0 calls)
    (read!)
    (read!)
    (test-user:settle)
    (check-equal? '(1 ()) (list calls answers))
    (resume void)
    (test-user:settle)
    (test-user:settle)
    (check-equal? '((("a") ("a")) ("a") 1) (list answers (kinds (syntax-tree:node-children n)) calls))))

(test "a children procedure that raises, or whose task is cancelled, is called again"
  (let* ([calls 0] [resume #f] [answer '()]
         [n (make-node "block" 1 5
              (lambda ()
                (set! calls (+ calls 1))
                (case calls
                  [(1) (error 'source "broken")]
                  [(2) (suspend (lambda (r) (set! resume r)))]
                  [else (list (leaf "a" 1 2))])))])
    (check-equal? '(source "broken") (raised (lambda () (syntax-tree:node-children n))))
    (let ([first (spawn-task (lambda (restore) (guard (c [(cancelled? c) (void)]) (syntax-tree:node-children n))))])
      (spawn-task (lambda (restore) (set! answer (kinds (syntax-tree:node-children n)))))
      (test-user:settle)
      (cancel-task first)
      (test-user:settle)
      (test-user:settle)
      (check-equal? '(("a") 3) (list answer calls)))))

(test "the path to a bare position prefers what starts there to what ends there, else ends at what holds it"
  (check-equal? '("sum" "call" "name") (path-kinds sum 1 1))
  (check-equal? '("sum" "call" "arguments" "(") (path-kinds sum 2 2))
  (check-equal? '("sum" "call" "arguments" "a") (path-kinds sum 3 3))
  (check-equal? '("sum" "call" "arguments" ",") (path-kinds sum 5 5))
  (check-equal? '("sum" "call" "arguments" ")") (path-kinds sum 8 8))
  (check-equal? '("sum") (path-kinds sum 9 9))
  (check-equal? '("sum" "c") (path-kinds sum 12 12))
  (check-equal? '("sum") (path-kinds sum 40 40)))

(test "a node with no text is on the path only where no other is"
  (let ([missing (lambda (before) (make-node "group" 1 6 (list before (leaf "missing" 4 4))))])
    (check-equal? '("group" "a") (path-kinds (missing (leaf "a" 1 4)) 4 4))
    (check-equal? '("group" "missing") (path-kinds (missing (leaf "a" 1 3)) 4 4))))

(test "the path to a range ends at the smallest node that holds it"
  (check-equal? '("sum" "call" "arguments") (path-kinds sum 3 7))
  (check-equal? '("sum" "call" "arguments" "a") (path-kinds sum 3 4))
  (check-equal? '("sum") (path-kinds sum 3 12)))

(test "a viewer that hides some children finds the path among the others"
  (define (words n) (filter (lambda (c) (char-alphabetic? (string-ref (syntax-tree:node-kind c) 0))) (syntax-tree:node-children n)))
  (check-equal? '("sum" "call" "arguments" "a") (path-kinds sum 4 4 words))
  (check-equal? '("sum" "call" "arguments" "b") (path-kinds sum 7 7 words)))

(test "the sources of a buffer are in the order of their entries, without those that have none for it"
  (let* ([b (buffers:make "sources" "x")] [source (lambda (title) (syntax-tree:make-source title (lambda (b position) #f)))]
         [server (source "Server")] [grammar (source "Grammar")])
    (check-equal? '() (syntax-tree:sources-of b))
    (buffers:with-buffer b
      (hooks:add-local! syntax-tree:sources (lambda (b) grammar) 10)
      (hooks:add-local! syntax-tree:sources (lambda (b) #f))
      (hooks:add-local! syntax-tree:sources (lambda (b) server) -10))
    (check-equal? '("Server" "Grammar") (map syntax-tree:source-title (syntax-tree:sources-of b)))
    (check (eq? server (car (syntax-tree:sources-of b))))
    (buffers:with-buffer b (hooks:add-local! syntax-tree:sources (lambda (b) 'source) -20))
    (check-equal? '(syntax-tree:sources "an entry returned neither a source, a sentence nor #f") (raised (lambda () (syntax-tree:sources-of b))))))

(test "an entry with no source for a buffer may say why, and the first that does is told"
  (let ([b (buffers:make "why" "x")] [source (syntax-tree:make-source "Source" (lambda (b position) #f))])
    (check-equal? #f (syntax-tree:why-none b))
    (buffers:with-buffer b
      (hooks:add-local! syntax-tree:sources (lambda (b) source))
      (hooks:add-local! syntax-tree:sources (lambda (b) "Too large") 10)
      (hooks:add-local! syntax-tree:sources (lambda (b) "Too odd") 20))
    (check-equal? (list (list source) "Too large") (list (syntax-tree:sources-of b) (syntax-tree:why-none b)))))

(test "a source is asked with its buffer current, and answers a node or #f"
  (let* ([b (buffers:make "asked" "x")] [answer (leaf "name" 1 2)] [seen #f]
         [source (syntax-tree:make-source "Source" (lambda (b position) (set! seen (list (eq? b (buffers:current)) position)) answer))])
    (check (eq? answer (syntax-tree:ask source b 1)))
    (check-equal? '(#t 1) seen)
    (set! answer #f)
    (check (not (syntax-tree:ask source b 1)))
    (set! answer '())
    (check-equal? '(syntax-tree:ask "the source returned neither a node nor #f") (raised (lambda () (syntax-tree:ask source b 1))))))

(test "each procedure checks what it is given"
  (define (options-of role count minor-count) (lambda () (syntax-tree:node-options [role role] [count count] [minor-count minor-count])))
  (let ([dead (buffers:make "dead" "")] [source (syntax-tree:make-source "Source" (lambda (b position) #f))])
    (buffers:kill! dead)
    (check-equal? '((syntax-tree:make-node "not a string of one line") (syntax-tree:make-node "not a string of one line")
                    (syntax-tree:make-node "not a position") (syntax-tree:make-node "not a position at or after the start")
                    (syntax-tree:make-node "neither a list of nodes nor a procedure") (syntax-tree:make-node "not node options")
                    (syntax-tree:node-options "neither a string nor #f") (syntax-tree:node-options "neither a count nor #f")
                    (syntax-tree:node-options "not a count of some of the children counted")
                    (syntax-tree:node-options "neither a syntax-tree:problem nor #f") (syntax-tree:node-options "not a boolean")
                    (syntax-tree:node-children "the procedure returned what is not a list of nodes")
                    (syntax-tree:path "not a node") (syntax-tree:path "not a position at or after the start") (syntax-tree:path "not a procedure")
                    (syntax-tree:make-source "not a title") (syntax-tree:make-source "not a procedure")
                    (syntax-tree:sources-of "not a live buffer") (syntax-tree:ask "not a source") (syntax-tree:ask "not a live buffer"))
      (map raised
           (list (lambda () (leaf 'name 1 2)) (lambda () (leaf "a\nb" 1 2)) (lambda () (leaf "name" -1 2)) (lambda () (leaf "name" 3 2))
                 (lambda () (make-node "name" 1 2 (list "child"))) (lambda () (make-node "name" 1 2 '() 'minor))
                 (options-of 'left 1 0) (options-of #f -1 0) (options-of #f 1 2)
                 (lambda () (syntax-tree:node-options [problem 'broken])) (lambda () (syntax-tree:node-options [minor 1]))
                 (lambda () (syntax-tree:node-children (make-node "name" 1 2 (lambda () 'none))))
                 (lambda () (syntax-tree:path "node" 1 1)) (lambda () (syntax-tree:path sum 2 1)) (lambda () (syntax-tree:path sum 1 1 'children))
                 (lambda () (syntax-tree:make-source 'title void)) (lambda () (syntax-tree:make-source "Title" #f))
                 (lambda () (syntax-tree:sources-of dead)) (lambda () (syntax-tree:ask "source" (buffers:current) 1))
                 (lambda () (syntax-tree:ask source dead 1)))))))
