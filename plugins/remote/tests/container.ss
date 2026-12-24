#!tuna
(import (tuna) (test) (test-runner) (files) (buffers) (document) (views) (layout) (layout-split) (processes) (runs) (shell-commands) (compilation-errors)
        (options) (ask) (timers) (remote) (remote-test container))

(remote-test/container:start!)

(define on-box remote-test/container:on-box)
(define folder "/ssh:box:/srv/people/ada/src/")

(on-box "mkdir -p /srv/people/ada/src/lib && cd /srv/people/ada/src && printf 'one\\ntwo\\n' > a.c && printf 'one\\ntwo\\n' > lib/b.c && printf 'one\\ntwo\\n' > ../in-home.c && chown -R ada /srv/people/ada")

(define said #f)
(options:set! ask:message-writer (lambda (text) (set! said text)))
(define (text b) (document:text (buffers:document b)))
(define (ended b) (test-runner:wait-until (lambda () (runs:status b))) (runs:status b))

(define a.c (files:visit (string-append folder "a.c")))

(define (says line)
  (buffers:with-buffer a.c (shell-commands:shell-command line #f))
  said)

(define (outcome thunk)
  (let ([message #f])
    (test-runner:reports-during (lambda () (guard (c [#t (set! message (condition-message c))]) (thunk))))
    message))

(test "a disk there that is full is said to be, and what was asked works once there is room"
  (remote-test/container:fill-disk!)
  (let ([message (outcome (lambda () (says "echo $0")))])
    (check-equal? "on ssh:box: disk full: " (substring message 0 (min 23 (string-length message)))))
  (remote-test/container:empty-disk!)
  (check-equal? "/bin/sh" (says "echo $0")))

(test "M-! runs in the shell of that computer, as its user, with what that user's start files give"
  (check-equal? "/bin/sh" (says "echo $0"))
  (check-equal? "ada 4321 /srv/people/ada /srv/people/ada/src box" (says "echo $(id -un) $(id -u) $HOME $PWD $(hostname)"))
  (check-equal? "of ada, /bin/bash" (says "echo \"$FROM_PROFILE, $SHELL\"")))

;; A file here that each name an error may give would name.
(define (decoy! path) (call-with-output-file path (lambda (p) (put-string p "decoy\n"))))
(mkdir (string-append (getenv "HOME") "/src"))
(for-each (lambda (name) (decoy! (string-append (getenv "HOME") name))) '("/src/a.c" "/a.c" "/in-home.c"))
(current-directory (string-append (getenv "HOME") "/src"))

(on-box "cat > /srv/people/ada/src/Makefile"
  "all:\n\t@echo 'a.c:2:1: error: relative'\n\t@echo '/srv/people/ada/src/lib/b.c:2:1: error: absolute'\n\t@echo '/ssh:other:/x.c:1:1: error: evil'\n\t@echo '~/in-home.c:1:1: error: home'\n\t@echo 'gone.c:1:1: error: gone'\n\t@exit 1\n")

(test "a build runs there, and RET on an error opens that computer's file, whatever name the error gives"
  (let ([b (buffers:with-buffer a.c (shell-commands:compile "make"))])
    (define (position part)
      (let* ([text (text b)] [n (string-length part)])
        (let loop ([i 0]) (if (string=? part (substring text i (+ i n))) (+ i 1) (loop (+ i 1))))))
    (define (opened part)
      (layout:switch-to-buffer b)
      (let ([v (layout:selected-view)])
        (views:set-point! v (position part))
        (guard (c [#t (condition-message c)])
          (views:with-view v (compilation-errors:goto-error))
          (let* ([target (layout:selected-view)] [doc (buffers:document (views:buffer target))])
            (layout:select! v)
            (cons (files:path (views:buffer target)) (document:line doc (views:point target)))))))
    (check-equal? 2 (ended b))
    (check-equal? (cons (string-append folder "a.c") 2) (opened "a.c:2:1: error: relative"))
    (check-equal? (cons (string-append folder "lib/b.c") 2) (opened "/srv/people/ada/src/lib/b.c:2"))
    (check-equal? "/ssh:box:/ssh:other:/x.c does not exist" (opened "/ssh:other:/x.c:1"))
    (check-equal? "No error here" (opened "~/in-home.c:1"))
    (check-equal? (string-append folder "gone.c does not exist") (opened "gone.c:1:1"))))

(test "a computer that stands still for 15 seconds: a command asked meanwhile is not done and never is, and a build goes on"
  (let ([b (buffers:with-buffer a.c (shell-commands:compile "for i in 1 2 3; do echo line $i; sleep 1; done; exit 5"))])
    (test-runner:wait-until (lambda () (let ([p (runs:process b)]) (and p (processes:pid p)))))
    (remote-test/container:pause!)
    (timers:run-after 15 (lambda () (spawn-task (lambda (restore) (remote-test/container:unpause!)))))
    (check-equal? "on ssh:box: not done: it did not answer within 10 seconds" (outcome (lambda () (says "echo ran >> ran"))))
    (check-equal? 5 (ended b))
    (check-equal? "none" (on-box "cat /srv/people/ada/src/ran 2>/dev/null || echo none"))))
