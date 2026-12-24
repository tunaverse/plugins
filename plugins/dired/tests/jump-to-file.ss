#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (keys) (buffers) (views) (layout) (files) (completion) (dired) (dired-test))

(dired-test:touch! "names/d.txt" "d\n")
(dired-test:touch! "names/i.txt" "i\n")

(layout:switch-to-buffer (buffers:make "scratch" "s\n"))

(keys:bind! keys:global "C-c j" dired:jump-to-file)

(test "j jumps to a file named in any read of file names, or found at point"
  (check (eq? dired:jump-to-file (keys:lookup-in (list completion:file-action-keymap) "j"))))

(test "dired:jump-to-file takes a path as typed, with ~, when called from code"
  (dired:jump-to-file "~/names/i.txt" #f)
  (test-runner:wait-until (lambda () (equal? "i.txt" (dired-test:point-name))))
  (layout:switch-to-buffer (buffers:find "scratch")))

(test "dired:jump-to-file reads a file name and shows the listing of its folder with point on it; a folder's is its parent's"
  (options:set! ask:file-name-reader (dired-test:answer "~/names/d.txt"))
  (dired-test:press-until! "C-c j" (lambda () (equal? "d.txt" (dired-test:point-name))))
  (check-equal? (list (dired-test:home-path "names/")) (list (dired:folder (views:buffer (dired-test:view)))))
  (check-equal? '("Jump to file: ") (dired-test:questions))
  (options:set! ask:file-name-reader (dired-test:answer "~/names/"))
  (dired-test:press-until! "C-c j" (lambda () (equal? "names" (dired-test:point-name))))
  (check-equal? (list (dired-test:home-path "")) (list (dired:folder (views:buffer (dired-test:view))))))

(test "C-u before dired:jump-to-file shows the listing in another view, which it selects"
  (layout:switch-to-buffer (buffers:find "scratch"))
  (let ([start (dired-test:view)])
    (options:set! ask:file-name-reader (dired-test:answer "~/names/d.txt"))
    (dired-test:press-until! "C-u C-c j" (lambda () (equal? "d.txt" (dired-test:point-name))))
    (check-equal? (list #f "scratch") (list (eq? start (dired-test:view)) (buffers:name (views:buffer start))))
    (layout:delete-view)))
