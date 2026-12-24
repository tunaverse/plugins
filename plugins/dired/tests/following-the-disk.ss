#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (commands) (modes) (minibuffer) (runs) (file-watch) (auto-revert) (views) (buffers)
        (layout) (layout-split) (dired) (dired-test))

(options:set! runs:shell '("/bin/sh" "-c") file-watch:delay 0.01)

(dired-test:touch! "w/a.txt" "x\n")
(dired-test:touch! "w/b.txt" "x\n")

(layout:switch-to-buffer (dired:visit (dired-test:home-path "w")))

(define (typed key line)
  (test-user:press! key)
  (test-runner:wait-until minibuffer:current-prompt)
  (test-user:type! line)
  (test-user:press! "RET"))

(test "! and & run on the marked entries, and a listing shows what the command made"
  (dired-test:goto! "a.txt")
  (test-user:press! "m m")
  (typed "!" "cp ? `?`.copy")
  (test-runner:wait-for-value '("  ." "  .." "* a.txt" "  a.txt.copy" "* b.txt" "  b.txt.copy") dired-test:shown-lines)
  (typed "&" "mkdir sub && mv * sub")
  (test-runner:wait-for-value '("  ." "  .." "  a.txt.copy" "  b.txt.copy" "  sub") dired-test:shown-lines))

(test "M-x offers a listing's own commands in listings only"
  (let* ([listing (dired-test:view)] [elsewhere (layout-split:split-view! listing (layout-split:direction row))]
         [own (filter (lambda (name) (let ([s (symbol->string name)]) (and (< 6 (string-length s)) (string=? "dired:" (substring s 0 6)))))
                      (commands:public-command-names))])
    (define (offered view) (filter (lambda (name) (modes:command-for-view? (commands:command-named name) view)) own))
    (views:set-buffer! elsewhere (buffers:make "plain" ""))
    (check-equal? '(dired:jump dired:jump-to-file dired:open)
      (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (offered elsewhere)))
    (check-equal? (remq 'dired:mouse-find-file own) (offered listing))))
