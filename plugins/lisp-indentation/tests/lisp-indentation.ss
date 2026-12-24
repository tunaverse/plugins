#!tuna
(import (tuna) (test) (lisp-indentation) (chez-scheme) (buffers) (document) (modes) (indentation) (options))

(define (buffer-of text)
  (let ([b (buffers:make (buffers:free-name "case.ss") text)])
    (modes:set-major-mode chez-scheme:mode b)
    b))

;; The column the line break before text's last line would be indented
;; to, asked with a form that gives the head's method to method-column.
(define (column text method)
  (let* ([b (buffer-of text)]
         [doc (buffers:document b)]
         [position (indentation:text-start doc (document:line doc (document:length doc)))])
    (lisp-indentation:line b position
      (lambda (open children)
        (if (lisp-indentation:name b (car children))
            (or (lisp-indentation:method-column b open children method)
                (lisp-indentation:normal-column b open children))
            (lisp-indentation:data-column b open children))))))

(test "a line outside every list is at 0, and one in a list with nothing in it is after its bracket"
  (check-equal? 0 (column "(f)\n" #f))
  (check-equal? 3 (column "  (\n" #f)))

(test "a line in a string or a block comment is left alone"
  (check-equal? #f (column "(f \"a\n" #f))
  (check-equal? #f (column "(f #| a\n" #f)))

(test "a ;;; line is left alone, and a ; line goes to the comment column"
  (check-equal? #f (column "(f\n;;; a" #f))
  (check-equal? 40 (column "(f\n; a" #f)))

(test "with no method, a plain argument lines up under the first one, or under the head when it has none"
  (check-equal? 3 (column "(f a\n" #f))
  (check-equal? 1 (column "(f\n" #f))
  (check-equal? 3 (column "(f a\n   b\n" #f)))

(test "with defun, the line after the last expression on the bracket's line is one step in"
  (check-equal? 2 (column "(def a\n" 'defun))
  (check-equal? 5 (column "(def a\n     b\n" 'defun)))

(test "with a count, the distinguished arguments are two steps in and the body one"
  (check-equal? 4 (column "(form\n" 1))
  (check-equal? 2 (column "(form a\n" 1))
  (check-equal? 4 (column "(form a\n" 2)))

(test "a list whose first expression is no symbol lines up under it"
  (check-equal? 1 (column "((a b) c\n" 1)))

(test "calculate asks about a comment line as code, for modes whose comments indent as code"
  (let* ([b (buffer-of "(f a\n;; x")] [position 6])
    (check-equal? 3 (lisp-indentation:calculate b position (lambda (open children)
                                                             (lisp-indentation:normal-column b open children))))))

(test "children are a list's expressions with their prefixes, comments left out"
  (let* ([b (buffer-of "(f 'a ; c\n (g h) \"s\")")])
    ;; A buffer's text starts at position 1, inside its root node.
    (check-equal? '(2 4 12 18)
                  (map lisp-indentation:sexp-start (lisp-indentation:children b 2 21)))))

(test "a sexp is first on its line when only blanks come before it"
  (let ([b (buffer-of "(f a\n   b)")])
    (check-equal? '(#t #f #t) (map (lambda (p) (lisp-indentation:first-on-line? b p)) '(1 4 9)))))

(test "the public procedures check their buffer and position"
  (check-raises (lambda (c) (eq? 'lisp-indentation:line (condition-who c))) (lisp-indentation:line 'b 0 list))
  (let ([b (buffer-of "x")])
    (check-raises (lambda (c) (eq? 'lisp-indentation:calculate (condition-who c)))
                  (lisp-indentation:calculate b 99 list))
    (check-raises (lambda (c) (eq? 'lisp-indentation:children (condition-who c))) (lisp-indentation:children b 0 99))
    (check-raises (lambda (c) (eq? 'lisp-indentation:name (condition-who c))) (lisp-indentation:name b 'x))
    (check-raises (lambda (c) (eq? 'lisp-indentation:normal-column (condition-who c)))
                  (lisp-indentation:normal-column b 'x '()))))
