#!tuna
(import (tuna) (test) (test-user) (codicons) (file-tree) (file-tree-test))

(file-tree-test:make! "~/p/folder/" "~/p/a.txt")

(define (icon-of path)
  (map (lambda (e) (list (test-user:element-attribute e "data-icon") (test-user:element-attribute e "data-icon-set")))
       (test-user:elements-with (car (test-user:elements (file-tree-test:row-element path) "file-tree-icon")) "data-icon")))

(test "with no set of file icons loaded, a file and a folder, closed or open, take the interface's icons"
  (let ([b (file-tree-test:plant! "Plain" '("~/p") '("~/p/folder" "~/p/a.txt"))])
    (check-equal? '((("folder" "codicons:codicons")) (("file" "codicons:codicons"))) (map icon-of '("~/p/folder" "~/p/a.txt")))
    (file-tree-test:open! b "~/p/folder" '("~/p/folder" "~/p/a.txt"))
    (check-equal? '(("folder" "codicons:codicons")) (icon-of "~/p/folder"))))
