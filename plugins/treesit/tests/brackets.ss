#!tuna
(import (tuna) (test) (test-runner) (tables) (buffers) (document) (modes) (languages) (syntax) (syntax-highlighting)
        (treesit) (python) (treesit-test) (treesit-test grammar))

(define python python:python)
(treesit-test/grammar:build-python! (languages:grammar-commit python) (treesit:grammar-file python))

(define used '())

(tables:set! syntax:bracket-users 'brackets-test (lambda (b) (and (memq b used) #t)))

(define (use! b)
  (set! used (cons b used))
  (syntax-highlighting:update! b)
  b)

(define (brackets b)
  (let ([doc (buffers:document b)])
    (map (lambda (s) (list (document:text doc (car s) (cadr s)) (cdr (assq 'bracket (caddr s)))))
         (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length doc)))))

(define (brackets-become b expected) (test-runner:wait-for-value expected (lambda () (brackets b))))

(define (spans-of b) (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length (buffers:document b))))

(define (python-buffer text) (treesit-test:buffer "brackets.py" text python:mode))

;; A buffer opened on the edited text is the reference for what the edits
;; must leave.
(define (as-fresh b)
  (let ([fresh (use! (python-buffer (treesit-test:text-of b)))])
    ;; The job answers brackets with its first answer, before any face.
    (test-runner:wait-until
      (lambda () (and (pair? (treesit-test:spans fresh)) (equal? (spans-of fresh) (spans-of b)))))
    (buffers:kill! fresh)))

(test "a bracket of Python code gets a span with its depth, counted from the start of the text"
  (brackets-become (use! (python-buffer "x = f(a[1], {'k': g()})\ny = [(1,\n      2)]\n"))
    '(("(" 1) ("[" 2) ("]" 2) ("{" 2) ("(" 3) (")" 3) ("}" 2) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1))))

(test "a bracket inside a string or a comment gets none; an f-string's replacement field is code, so its braces do"
  (brackets-become (use! (python-buffer "s = '(['  # ) and {\nt = \"\"\"\n(\n\"\"\"\nu = f'({v})'\n"))
    '(("{" 1) ("}" 1))))

(test "a closing bracket with no opening is unmatched, and one of another shape than its opening mismatched"
  (brackets-become (use! (python-buffer "x = 1)\ny = (2]\n"))
    '((")" unmatched) ("(" 1) ("]" mismatched))))

(test "the spans go while no plugin uses brackets, and come back when one does"
  (let ([b (use! (python-buffer "f(x)\n"))])
    (brackets-become b '(("(" 1) (")" 1)))
    (set! used (remq b used))
    (syntax-highlighting:update! b)
    (brackets-become b '())
    (use! b)
    (brackets-become b '(("(" 1) (")" 1)))))

(test "after an edit, the depths of the brackets after it are counted again"
  (let ([b (use! (python-buffer "a = (b)\nc = [d, (e)]\n"))])
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1)))
    (buffers:insert! b (treesit-test:line-start b 2) "(")
    (brackets-become b '(("(" 1) (")" 1) ("(" 1) ("[" 2) ("(" 3) (")" 3) ("]" 2)))
    (as-fresh b)
    (buffers:insert! b (- (document:length (buffers:document b)) 1) ")")
    (brackets-become b '(("(" 1) (")" 1) ("(" 1) ("[" 2) ("(" 3) (")" 3) ("]" 2) (")" 1)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 1) "'")
      (buffers:insert! b (+ at 1) "'"))
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1) (")" unmatched)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 2) ""))
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1) (")" unmatched)))
    (as-fresh b)))

(test "a string made by an edit takes the brackets in it out of the code, and unmaking it puts them back"
  (let ([b (use! (python-buffer "x = 1\ny = (2)\nz = [3]\n"))])
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("]" 1)))
    (buffers:insert! b (treesit-test:line-start b 2) "\"\"\"")
    (as-fresh b)
    (buffers:insert! b (treesit-test:line-start b 3) "\"\"\"")
    (brackets-become b '(("[" 1) ("]" 1)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 3) "(")
      (buffers:replace! b (treesit-test:line-start b 3) (+ (treesit-test:line-start b 3) 3) ")"))
    (brackets-become b '(("(" 1) ("(" 2) (")" 2) (")" 1) ("[" 1) ("]" 1)))
    (as-fresh b)))

(test "brackets count characters where tree-sitter counts bytes"
  (let ([b (use! (python-buffer "s = 'é日😀'; f([s])\n"))])
    (brackets-become b '(("(" 1) ("[" 2) ("]" 2) (")" 1)))
    (buffers:insert! b 1 "😀 = 1\n")
    (brackets-become b '(("(" 1) ("[" 2) ("]" 2) (")" 1)))
    (as-fresh b)))
