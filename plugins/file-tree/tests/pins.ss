#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (buffers) (views) (layout) (files) (files-test) (ui) (file-tree) (file-tree-test))

(define make! file-tree-test:make!)
(define wait-shown file-tree-test:wait-shown)

(make! "~/work/app/a.txt" "~/work/app/sub/" "~/notes/n.txt")

(define b (file-tree:buffer))
(views:set-buffer! (layout:selected-view) (buffers:make "*nothing*" ""))
(file-tree-test:quiet!)
(views:set-buffer! (layout:selected-view) b)

(define (pin! keys . answers)
  (options:set! ask:file-name-reader (files-test:answer (car answers)))
  (when (pair? (cdr answers)) (options:set! ask:line-reader (files-test:answer (cadr answers))))
  (file-tree-test:press! keys))

(define (refusal thunk) (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'done))

(test "C-c C-p a pins the folder read, C-u with a name, and the tree in the only view shows them at once"
  (pin! "C-c C-p a" "~/work/app/")
  (wait-shown b '("~/work/app/sub" "~/work/app/a.txt"))
  (pin! "C-u C-c C-p a" "~/notes" "My notes")
  (wait-shown b '("~/work/app" "~/work/app/sub" "~/work/app/a.txt" "~/notes" "~/notes/n.txt"))
  (check-equal? '("app" "sub" "a.txt" "My notes" "n.txt") (file-tree-test:labels b))
  (check-equal? (list (files-test:expand "~/work/app") (cons "My notes" (files-test:expand "~/notes"))) (file-tree:pinned-folders)))

(test "a folder pinned already, one under a pinned one and a path that is no folder are refused in words that name them"
  (check-equal? '("~/notes is already pinned" "~/work/app/sub is under ~/work/app, which is pinned" "~/work/app/a.txt is not a folder" "~/none is not a folder")
    (map (lambda (path) (refusal (lambda () (file-tree:pin-folder path #f)))) '("~/notes/" "~/work/app/sub" "~/work/app/a.txt" "~/none")))
  (check-equal? 2 (length (file-tree:pinned-folders))))

(test "C-c C-p d takes out the top folder at point, or the one the row at point is in, the only one too"
  (file-tree-test:go! "~/notes")
  (file-tree-test:press! "C-c C-p d")
  (wait-shown b '("~/work/app/sub" "~/work/app/a.txt"))
  (check-equal? "~/notes is not pinned" (refusal (lambda () (file-tree:unpin-folder "~/notes"))))
  (pin! "C-c C-p a" "~/notes")
  (wait-shown b '("~/work/app" "~/work/app/sub" "~/work/app/a.txt" "~/notes" "~/notes/n.txt"))
  (file-tree-test:go! "~/work/app/sub")
  (file-tree-test:press! "C-c C-p d")
  (wait-shown b '("~/notes/n.txt"))
  (file-tree-test:go! "~/notes/n.txt")
  (file-tree-test:press! "C-c C-p d")
  (test-runner:wait-for-value '() (lambda () (file-tree:pinned-folders)))
  (pin! "C-c C-p a" "~/notes")
  (wait-shown b '("~/notes/n.txt")))

(test "in a tree of other roots both refuse and name the option, before anything is asked"
  (let ([other (file-tree-test:plant! "Other" '("~/notes") '("~/notes/n.txt"))] [says "This tree does not show the pinned folders: file-tree:roots gives its folders"])
    (files-test:questions)
    (check-equal? (list says) (file-tree-test:messages (lambda () (pin! "C-c C-p a" "~/work"))))
    (check-equal? (list says) (file-tree-test:messages (lambda () (file-tree-test:go! "~/notes/n.txt") (file-tree-test:press! "C-c C-p d"))))
    (check-equal? '() (files-test:questions))
    (check-equal? 1 (length (file-tree:pinned-folders)))))
