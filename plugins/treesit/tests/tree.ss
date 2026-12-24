#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (modes) (languages) (jobs) (timers) (options) (tables) (treesit) (python) (syntax-tree)
        (treesit-test grammar))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) (treesit:grammar-file python:python))

(define count 0)

(define (python . datums)
  (set! count (+ count 1))
  (let ([b (buffers:make (format "tree-~a.py" count) (if (null? datums) "" (car datums)))])
    (unless (or (null? datums) (null? (cdr datums)))
      (buffers:replace! b (- (document:length (buffers:document b)) 1) (- (document:length (buffers:document b)) 1)
        (apply document:from-datum (cdr datums))))
    (modes:set-major-mode python:mode b)
    b))

(define (source b) (let ([ss (syntax-tree:sources-of b)]) (and (pair? ss) (car ss))))

(define (position b text)
  (let* ([doc (buffers:document b)] [whole (document:text doc)] [n (string-length text)])
    (let loop ([i 0])
      (if (string=? text (substring whole i (+ i n)))
          (document:position doc i (document:unit characters))
          (loop (+ i 1))))))

(define (ask b text) (syntax-tree:ask (source b) b (position b text)))

(define (text-of b n) (document:text (buffers:document b) (syntax-tree:node-start n) (syntax-tree:node-end n)))

(define (facts n) (map (lambda (part) (part n)) (list syntax-tree:node-role syntax-tree:node-kind syntax-tree:node-minor? syntax-tree:node-problem)))

(define (path b n text)
  (let ([p (position b text)]) (map syntax-tree:node-kind (syntax-tree:path n p p))))

(define total "def total(items, rate=0.2):\n    net = sum(items)\n    return net * (1 + rate)\n\n\nprint(total([1]))\n")

(define running 0)

(define (count-tree-jobs start worker input on-result on-end)
  (cond
    [(string=? "#<worker %tree-job>" (format "~a" worker))
     (set! running (+ running 1))
     (start worker input on-result (lambda (ended) (set! running (- running 1)) (on-end ended)))]
    [else (start worker input on-result on-end)]))

(advice-add! jobs:start count-tree-jobs)

(test "a buffer whose language has a grammar has its trees, and one without has none"
  (check-equal? '("tree-sitter" #f)
    (map (lambda (b) (let ([s (source b)]) (and s (syntax-tree:source-title s)))) (list (python total) (buffers:make "plain" "x = 1\n")))))

(test "a buffer of more bytes than treesit:max-tree-size has no trees, and says so; the limit is read in the buffer"
  (let ([b (python "x = 'é'\n")])
    (define (at limit)
      (buffers:with-buffer b (options:set-local! treesit:max-tree-size limit))
      (list (and (source b) #t) (syntax-tree:why-none b)))
    (check-equal? '((#t #f) (#f "This file is too large for a syntax tree")) (list (at 9) (at 8)))
    (check-equal? 2097152 (options:default treesit:max-tree-size))
    (check-equal? #f (syntax-tree:why-none (buffers:make "plain too" "x")))))

(test "a position has the outermost node below the file's root: the one that holds it, or, between two, the one before"
  (let ([b (python (string-append "\n" total))])
    (define (kind-at p) (let ([n (syntax-tree:ask (source b) b p)]) (and n (syntax-tree:node-kind n))))
    (check-equal? '(#f "function_definition" "function_definition" "expression_statement")
      (map kind-at (list 1 (position b "rate)") (+ (position b "\nprint") 0) (position b "print"))))))

(test "roles, tokens and the children of the path come with the form"
  (let* ([b (python total)] [form (ask b "rate)\n")])
    (check-equal? '("function_definition" "block" "return_statement" "binary_operator" "parenthesized_expression" "binary_operator" "identifier")
                  (path b form "rate)\n"))
    (let ([p (position b "+ rate")])
      (check-equal? '(("left" "integer" #f #f) ("operator" "\"+\"" #f #f) ("right" "identifier" #f #f))
        (map facts (syntax-tree:node-children (list-ref (syntax-tree:path form p p) 5)))))
    (check-equal? '((#f "\"def\"" #t #f) ("name" "identifier" #f #f) ("parameters" "parameters" #f #f) (#f "\":\"" #t #f) ("body" "block" #f #f))
                  (map facts (syntax-tree:node-children form)))
    (check-equal? '(5 3) (let ([parameters (caddr (syntax-tree:node-children form))])
                           (list (syntax-tree:node-count parameters) (syntax-tree:node-minor-count parameters))))))

(test "ranges are the buffer's positions, past accents, emoji, raw bytes and atoms"
  (let* ([b (python "s = 'é😀'\n" '(document:raw-byte ((byte . 233))) "\nx = 'ü'; last(s)\n")] [form (ask b "last")])
    (check-equal? '("last(s)" "last" "(s)")
      (cons (text-of b form)
            (map (lambda (n) (text-of b n)) (syntax-tree:node-children (car (syntax-tree:node-children form))))))
    (check-equal? "s = 'é😀'" (text-of b (ask b "s =")))))

(test "what the parser could not read is an error, what it put in is missing, and what holds either says so"
  (let* ([b (python "def broken(items):\n    net = sum(items)\n    return round((net * rate, 2)\n")] [form (ask b "rate")])
    (check-equal? '(("function_definition" inside) ("block" inside) ("ERROR" error))
      (map (lambda (n) (list (syntax-tree:node-kind n) (syntax-tree:node-problem n)))
           (list-head (syntax-tree:path form (position b "rate") (position b "rate")) 3))))
  (let* ([b (python "for x in :\n    y\n")] [form (ask b "for")] [right (list-ref (syntax-tree:node-children form) 3)])
    (check-equal? '("right" "identifier" #f missing) (facts right))
    (check-equal? '(9 9) (list (syntax-tree:node-start right) (syntax-tree:node-end right)))))

(test "a text no rule fits is one form, the error"
  (check-equal? '("ERROR" error) (let ([n (ask (python ")\n") ")")]) (list (syntax-tree:node-kind n) (syntax-tree:node-problem n)))))

(test "a branch first opened after an edit has the children of the text it came from"
  (let* ([b (python total)] [form (ask b "rate)\n")] [parameters (caddr (syntax-tree:node-children form))])
    (buffers:replace! b 1 (+ 1 (string-length "def total(items, rate=0.2)")) "x = (")
    (check-equal? '("(" "identifier" "," "default_parameter" ")")
      (map (lambda (n) (let ([k (syntax-tree:node-kind n)]) (if (syntax-tree:node-minor? n) (substring k 1 2) k))) (syntax-tree:node-children parameters)))
    (check-equal? '(11 16) (let ([items (cadr (syntax-tree:node-children parameters))]) (list (syntax-tree:node-start items) (syntax-tree:node-end items))))))

(test "a minute after the last question the job ends, and the next question is answered by another"
  (let ([b (python total)])
    (timers:hold-clock!)
    (ask b "total")
    (check-equal? 1 running)
    (timers:advance! 40)
    (ask b "print")
    (timers:advance! 40)
    (check-equal? 1 running)
    (timers:advance! 21)
    (test-runner:wait-until (lambda () (= running 0)))
    (check-equal? "function_definition" (syntax-tree:node-kind (ask b "total")))
    (timers:release-clock!)))

(test "a grammar that cannot be loaded raises in the task that asks, and is reported only by the highlighter"
  (let ([file (string-append (getenv "HOME") "/broken.so")] [b (python total)] [said #f])
    (define (colouring? text) (string=? "Loading the tree-sitter grammar" (substring text 0 (min 31 (string-length text)))))
    (call-with-output-file file (lambda (p) (put-string p "no parser")))
    (tables:set! languages:grammar "python" (let () (languages:define-grammar broken (file file)) broken))
    (check-equal? '()
      (remp colouring?
        (map condition-message
             (test-runner:reports-during
               (lambda () (set! said (guard (c [(message-condition? c) (condition-who c)]) (ask b "total"))))))))
    (check-equal? 'treesit said)
    (tables:remove! languages:grammar "python")))
