#!tuna
(import (tuna) (test) (test-user) (racket) (buffers) (document) (modes) (tables) (indentation) (editing) (sexp-test scene))

(define (indented marked)
  (sexp-test/scene:show-in! racket:mode marked)
  (test-user:press! "RET")
  (sexp-test/scene:shown))

;; Each case is a form before RET and the column racket-mode's
;; racket-indent-line gives the new line.
(define cases
  '(("a define's body" "(define (f x)|" 2)
    ("a call's arguments under the first" "(foo a|" 5)
    ("a head alone" "(foo|" 1)
    ("arguments on a later line" "(foo\n bar baz|" 1)
    ("a form that starts with def" "(define-thing x|" 2)
    ("a form that starts with with-" "(with-thing x|" 2)
    ("a form that starts with begin" "(begin-thing|" 2)
    ("when's condition" "(when c|" 2)
    ("if, which has no rule" "(if c|" 4)
    ("cond's clauses" "(cond|" 2)
    ("a clause of cond" "(cond [a|" 7)
    ("a list of data with a list as its head" "((a) b|" 5)
    ("case's value before its clauses" "(case x|" 2)
    ("a let's bindings" "(let ([a 1])|" 2)
    ("a let's second binding" "(let ([a 1]|" 6)
    ("a named let" "(let loop ([x 1])|" 2)
    ("a typed named let" "(let loop : T ([x 1])|" 2)
    ("for's clauses" "(for ([x xs])|" 2)
    ("for/list" "(for/list ([x xs])|" 2)
    ("for/list with #:length, the later ones under the first" "(for/list #:length 3|" 10)
    ("for/fold's second list of accumulators" "(for/fold ([a 0])|" 10)
    ("for/fold's body" "(for/fold ([a 0])\n          ([x xs])|" 2)
    ("a struct's fields" "(struct point (x y)|" 2)
    ("lambda" "(lambda (x)|" 2)
    ("λ" "(λ (x)|" 2)
    ("syntax-case's clauses" "(syntax-case stx ()|" 2)
    ("do, past its two lists" "(do ([i 0])\n    (#t)|" 2)
    ("#:keyword arguments of a contract" "(->* ()\n     (#:a any/c|" 6)
    ("a #hash's pairs" "#hash((a . 1)|" 6)
    ("a quoted list is no different" "'(a b|" 4)
    ("a --- line" "(--- x|" 1)
    ("a blank after the bracket takes no rule" "( when x|" 7)
    ("a typed result on its own line" "(define (f x)\n  : (Listof Integer)|" 2)
    ("a ;; line is indented as code" "(define (f x)\n  ;; note|" 2)
    ("an argument that starts its line" "(f a\n   (g b)|" 3)))

(define (column-of shown)
  (let loop ([i (- (string-length shown) 1)] [n 0])
    (cond
      [(char=? (string-ref shown i) #\|) (loop (- i 1) n)]
      [(char=? (string-ref shown i) #\space) (loop (- i 1) (+ n 1))]
      [(char=? (string-ref shown i) #\newline) n]
      [else (error 'column-of "not a new line" shown)])))

(for-each
  (lambda (example)
    (apply
      (lambda (name before column)
        (test (string-append "RET in a Racket buffer: " name)
          (check-equal? column (column-of (indented before)))))
      example))
  cases)

(define (column-asked text)
  (let ([b (buffers:make (buffers:free-name "a.rkt") text)])
    (modes:set-major-mode racket:mode b)
    (let ([doc (buffers:document b)])
      (racket:indenter b (indentation:text-start doc (document:line doc (document:length doc)))))))

(test "a line in a string or a block comment is left as it is"
  (check-equal? #f (column-asked "(f \"a\n"))
  (check-equal? #f (column-asked "(f #| a\n")))

(test "the indent rules take a user's own forms"
  (tables:set! racket:indent-rules 'my-form 1)
  (check-equal? 2 (column-of (indented "(my-form a|")))
  (tables:set! racket:indent-rules 'my-form (racket:indent-method defun))
  (check-equal? 2 (column-of (indented "(my-form a|")))
  (tables:set! racket:indent-rules 'my-form (lambda (buffer bracket) 'many))
  (let ([b (sexp-test/scene:show-in! racket:mode "(my-form a\nb|")])
    (check-raises (lambda (c) (eq? 'racket:indenter (condition-who c)))
                  (racket:indenter b (indentation:text-start (buffers:document b) 2))))
  (tables:remove! racket:indent-rules 'my-form))
