#!tuna
(import (tuna) (test) (test-runner) (test-user) (files) (buffers) (views) (layout) (layout-split) (status-line) (remote) (remote-test))

(remote-test:set-up!)

(define (there name) (string-append remote-test:box "/" name))

(remote-test:write-text! (there "a.c") "there\n")
(remote-test:write-text! (string-append (getenv "HOME") "/a.c") "here\n")

;; What each view's status line says of a computer, as a page is sent it,
;; by the view's buffer.
(define (said)
  (test-user:settle)
  (map
    (lambda (line)
      (test-user:element-text
        (find (lambda (e) (equal? "remote:computer" (test-user:element-attribute e "data-segment")))
          (test-user:elements line "status-line-segment"))))
    (test-user:elements (test-user:screen) "status-line")))

(remote-test:answer! (lambda () #t))

(test "side by side, the view on a file there names its computer and the one on a file here says nothing, connected and waiting"
  (layout:switch-to-buffer (files:visit (string-append (getenv "HOME") "/a.c")))
  (test-user:press! "C-x 3")
  (test-user:press! "C-x o")
  (let ([b (files:visit (string-append "/ssh:box:" (there "a.c")))])
    (layout:switch-to-buffer b)
    (check-equal? '("" "box") (said))
    (remote-test:ssh-first! "sleep 2")
    (buffers:replace! b 1 1 "x")
    (let ([saving #f])
      (test-runner:reports-during
        (lambda ()
          (remote-test:kill-server!)
          (set! saving (spawn-task (lambda (restore) (files:save-buffer b))))
          (test-runner:wait-until (lambda () (equal? '("" "box waiting") (said))))
          (test-runner:join saving))))
    (check-equal? '("" "box") (said))
    (remote-test:ssh-first! "echo 'me@box: Permission denied (publickey).' >&2; exit 255")
    (test-runner:reports-during
      (lambda ()
        (remote-test:kill-server!)
        (guard (c [#t (void)]) (files:revert-from-file b))))
    (check-equal? '("" "box refused") (said))))
