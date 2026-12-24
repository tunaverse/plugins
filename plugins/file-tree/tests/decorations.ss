#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (faces) (buffers) (views) (layout) (files-test) (ui) (file-tree) (file-tree-test))

(file-tree-test:make! "~/d/dir/" "~/d/a.txt" "~/d/b.txt")

(define b (file-tree-test:plant! "Decorated" '("~/d") '("~/d/dir" "~/d/a.txt" "~/d/b.txt")))

(define (parts path)
  (let* ([row (file-tree-test:row-element path)] [name (car (test-user:elements row "file-tree-name"))])
    (list (test-user:element-attribute name "data-face") (test-user:element-attribute name "title")
          (map (lambda (e) (list (test-user:element-text e) (test-user:element-attribute e "data-face"))) (test-user:elements row "file-tree-letter")))))

(define seen '())

(define (state path folder?)
  (set! seen (cons (list (path-last path) folder?) seen))
  (and (string=? (path-last path) "a.txt") (file-tree:decoration faces:warning "M" "modified")))

(define (count path folder?) (and (not folder?) (file-tree:decoration faces:error "2" "2 errors")))

(define (plain path folder?) (and folder? (file-tree:decoration #f #f "a folder")))

(test "the first decoration with a face colours the name; letters follow it in order, and titles join its path"
  (check-equal? '(#f "~/d/a.txt" ()) (parts "~/d/a.txt"))
  (hooks:add! file-tree:decorators state)
  (hooks:add! file-tree:decorators count 10)
  (hooks:add! file-tree:decorators plain 20)
  (test-user:press! "n")
  (check-equal? '("warning" "~/d/a.txt • modified • 2 errors" (("M" "warning") ("2" "error"))) (parts "~/d/a.txt"))
  (check-equal? '("error" "~/d/b.txt • 2 errors" (("2" "error"))) (parts "~/d/b.txt"))
  (check-equal? '(#f "~/d/dir • a folder" ()) (parts "~/d/dir"))
  (check-equal? '(("dir" #t) ("a.txt" #f)) (list (assoc "dir" seen) (assoc "a.txt" seen))))

(test "a decorator that raises, or returns something else, is reported once until the next read, and the others still draw"
  (define (bad path folder?) (error 'bad "no state"))
  (define (odd path folder?) 'red)
  (hooks:add! file-tree:decorators bad -10)
  (check-equal? '("no state") (file-tree-test:messages (lambda () (test-user:press! "n p n"))))
  (check-equal? '("error" "~/d/b.txt • 2 errors" (("2" "error"))) (parts "~/d/b.txt"))
  (check-equal? '("no state") (file-tree-test:awaited-messages 1 (lambda () (file-tree-test:press! "g"))))
  (hooks:remove! file-tree:decorators bad)
  (hooks:add! file-tree:decorators odd)
  (check-equal? '("an entry returned neither a decoration nor #f") (file-tree-test:awaited-messages 1 (lambda () (file-tree-test:press! "g")))))

(test "a decoration of the wrong parts is refused"
  (check-raises (test-runner:raised-with 'file-tree:decoration "neither a face nor #f") (file-tree:decoration "red" #f #f))
  (check-raises (test-runner:raised-with 'file-tree:decoration "neither a string nor #f") (file-tree:decoration #f #\M #f)))
