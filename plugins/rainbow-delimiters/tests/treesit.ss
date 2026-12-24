#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (hooks) (options) (languages) (modes)
        (syntax) (treesit) (python) (rainbow-delimiters) (layout-test parts) (treesit-test grammar))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) (treesit:grammar-file python:python))

(hooks:add! python:mode-hook (lambda () (options:set-local! rainbow-delimiters:mode #t)))

(define (faces view)
  (test-user:settle)
  (fold-right
    (lambda (e acc)
      (let ([face (test-user:element-attribute e "data-face")])
        (if (and (> (string-length face) 19) (string=? "rainbow-delimiters." (substring face 0 19)))
            (cons (string->symbol (substring face 19 (string-length face))) acc)
            acc)))
    '()
    (test-user:elements-with (layout-test/parts:view-element view) "data-face")))

(define (bracket-count b)
  (length (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length (buffers:document b)))))

(test "a Python buffer, highlighted by tree-sitter, gets its brackets coloured by depth; those in its strings and comments stay plain"
  (let ([b (buffers:make "colours.py" "x = f(a[1], {'k': '(['})  # )\ny = )\n")] [v (layout:selected-view)])
    (modes:set-major-mode python:mode b)
    (views:set-buffer! v b)
    (test-runner:wait-until (lambda () (= 7 (bracket-count b))))
    (check-equal? '(depth-1 depth-2 depth-2 depth-2 depth-2 depth-1 unmatched) (faces v))
    (buffers:with-buffer b (options:set-local! rainbow-delimiters:mode #f))
    (test-runner:wait-until (lambda () (= 0 (bracket-count b))))
    (check-equal? '() (faces v))))
