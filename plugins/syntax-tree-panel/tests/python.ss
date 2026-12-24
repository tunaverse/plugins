#!tuna
(import (tuna) (test) (test-runner) (test-user) (modes) (buffers) (document) (views) (layout) (ui) (languages) (timers) (editing) (kill-ring) (echo-area)
        (treesit) (python) (syntax-tree-panel) (syntax-tree-panel-test toy) (syntax-tree-panel-test panel) (treesit-test grammar)
        (only (tree-sitter) load-language make-query query-pattern-count))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) (treesit:grammar-file python:python))

(define user syntax-tree-panel-test/panel:user)
(define rows syntax-tree-panel-test/panel:rows)
(define wait-for syntax-tree-panel-test/panel:wait-for)
(define move! syntax-tree-panel-test/panel:move!)
(define go-to-row! syntax-tree-panel-test/panel:go-to-row!)

(define panel (syntax-tree-panel-test/panel:view))

(define total "def total(items, rate=0.2):\n    net = sum(item.price for item in items)\n    return net * (1 + rate)\n")

(define (show! name text at)
  (let ([b (buffers:make name text)])
    (modes:set-major-mode python:mode b)
    (layout:select! user)
    (views:set-buffer! user b)
    (move! user at)
    b))

(test "a function's tree is open to the cursor, with roles, code and the operators"
  (show! "total.py" total "rate)\n")
  (wait-for
    '(" - function_definition" " .name: identifier total" " .+ parameters: parameters (items, rate=0.2)" " .- body: block"
      " ..+ expression_statement net = sum(item.price for item in items)" " ..- return_statement" " ...- binary_operator"
      " ....left: identifier net" " ....operator: \"*\"" " ....- right: parenthesized_expression" " .....- binary_operator"
      " ......left: integer 1" " ......operator: \"+\"" ">......right: identifier rate")))

(test "a missing bracket shows as an error with its tokens, and mending it brings the tree back"
  (let ([b (show! "broken.py" "def broken(items):\n    net = sum(items)\n    return round((net * rate, 2)\n" "rate")])
    (wait-for
      '(" - function_definition" " .name: identifier broken" " .+ parameters: parameters (items)" " .- body: block" " ..+ expression_statement net = sum(items)" " ..- ERROR"
        " ...\"return\"" " ...identifier round" " ...\"(\"" " ...- tuple" " ....- binary_operator" " .....left: identifier net"
        " .....operator: \"*\"" ">.....right: identifier rate" " ....integer 2"))
    (buffers:insert! b (+ 4 (syntax-tree-panel-test/toy:position b "rate")) ")")
    (wait-for
      '(" - function_definition" " .name: identifier broken" " .+ parameters: parameters (items)" " .- body: block" " ..+ expression_statement net = sum(items)"
        " ..- return_statement" " ...- call" " ....function: identifier round" " ....- arguments: argument_list" " .....- parenthesized_expression"
        " ......- binary_operator" " .......left: identifier net" " .......operator: \"*\"" ">.......right: identifier rate" " .....integer 2"))))

(define (compiles? pattern)
  (= 1 (query-pattern-count (make-query (load-language (treesit:grammar-file python:python) "python") pattern))))

(test "a copied node is a query the grammar takes, whatever it holds"
  (define (copied text row)
    (show! (buffers:free-name "copied.py") text (substring text 0 3))
    (wait-for-row! row)
    (go-to-row! row)
    (let ([before (kill-ring:current)])
      (test-user:press! "w")
      (test-runner:wait-until (lambda () (not (eq? before (kill-ring:current)))))
      (kill-ring:text (kill-ring:current))))
  (define (wait-for-row! row)
    (test-runner:wait-until (lambda () (test-user:settle) (string=? row (substring (car (rows)) 1 (string-length (car (rows))))))))
  (check-equal? "(expression_statement\n  (assignment\n    left: (identifier) ; x\n    right: (binary_operator\n      left: (integer) ; 1\n      operator: \"+\"\n      right: (string\n        (string_start) ; '\n        (string_content) ; éa b\n        (string_end))))) ; '"
    (copied "x = 1 + 'éa  b'\n" "- expression_statement"))
  (for-each
    (lambda (text+row) (let ([pattern (copied (car text+row) (cadr text+row))]) (check (compiles? pattern))))
    `(("x = 1 + 'éa  b'\n" "- expression_statement")
      (,total "- function_definition")
      ("for x in :\n    y\n" "- for_statement")
      ("def broken(items):\n    net = sum(items)\n    return round((net * rate, 2)\n" "- function_definition"))))
