#!tuna
(import (tuna) (test) (test-user) (emacs-lisp) (buffers) (document) (modes) (tables) (indentation) (editing) (sexp-test scene))

(define (indented marked)
  (sexp-test/scene:show-in! emacs-lisp:mode marked)
  (test-user:press! "RET")
  (sexp-test/scene:shown))

(define (column-of shown)
  (let loop ([i (- (string-length shown) 1)] [n 0])
    (cond
      [(char=? (string-ref shown i) #\|) (loop (- i 1) n)]
      [(char=? (string-ref shown i) #\space) (loop (- i 1) (+ n 1))]
      [(char=? (string-ref shown i) #\newline) n]
      [else (error 'column-of "not a new line" shown)])))

;; Each case is a form before RET and the column Emacs's
;; emacs-lisp-mode gives the new line.
(define cases
  '(("a defun's body" "(defun f (x)|" 2)
    ("a defun's argument list on its own line" "(defun f|" 4)
    ("a defvar, a form with defun's rule" "(defvar x|" 2)
    ("a call's arguments under the first" "(foo a|" 5)
    ("a head alone" "(foo|" 1)
    ("arguments on a later line" "(foo\n bar baz|" 1)
    ("no rule for a name starting with def" "(define-thing x|" 14)
    ("if's condition" "(if c|" 4)
    ("if's then branch" "(if c\n    a|" 2)
    ("when's body" "(when c|" 2)
    ("let's bindings" "(let ((a 1))|" 2)
    ("a let's second binding" "(let ((a 1)|" 6)
    ("a progn's body" "(progn|" 2)
    ("condition-case's handlers" "(condition-case err\n    (f)|" 2)
    ("with-current-buffer" "(with-current-buffer b|" 2)
    ("lambda" "(lambda (x)|" 2)
    ("a plist's keywords" "(list :a 1|" 6)
    ("a quoted list" "'(a b|" 4)
    ("a vector, as a list" "[a b|" 3)
    ("a list whose head is a string" "(\"a\" b|" 1)
    ("a head starting with a backslash is no symbol" "(\\n\n _|" 1)
    ("a head after a comma is looked up" "`(,when c|" 3)
    ("a cl-flet definition's body indents as defun's" "(cl-flet ((f (x)|" 12)
    ("a ;; line is indented as code" "(defun f ()\n  ;; note|" 2)))

(for-each
  (lambda (example)
    (apply
      (lambda (name before column)
        (test (string-append "RET in an Emacs Lisp buffer: " name)
          (check-equal? column (column-of (indented before)))))
      example))
  cases)

(define (column-asked text)
  (let ([b (buffers:make (buffers:free-name "a.el") text)])
    (modes:set-major-mode emacs-lisp:mode b)
    (let ([doc (buffers:document b)])
      (emacs-lisp:indenter b (indentation:text-start doc (document:line doc (document:length doc)))))))

(test "a line in a string is left as it is, and so is a ;;; line"
  (check-equal? #f (column-asked "(f \"a\n"))
  (check-equal? #f (column-asked "(f\n;;; a")))

(test "a line starting with a keyword lines up under the keyword that starts the nearest line above"
  (check-equal? 3 (column-asked "(f x\n   :a (g\n       y)\n:b"))
  (check-equal? 1 (column-asked "(f x\n :a (g\n     y)\n:b")))

(test "a ; line goes to the comment column"
  (check-equal? 40 (column-asked "(f\n; a")))

(test "the indent rules take a user's own macros"
  (tables:set! emacs-lisp:indent-rules 'my-form 1)
  (check-equal? 2 (column-of (indented "(my-form a|")))
  (tables:set! emacs-lisp:indent-rules 'my-form (emacs-lisp:indent-method defun))
  (check-equal? 2 (column-of (indented "(my-form a|")))
  (tables:remove! emacs-lisp:indent-rules 'my-form))
