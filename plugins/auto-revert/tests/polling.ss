#!tuna
(import (tuna) (test) (test-runner) (test-remote) (options) (buffers) (document) (files) (auto-revert) (file-watch-test) (auto-revert-test))

(define (home name) (file-watch-test:home name))

(options:set! auto-revert:interval 0.05)

(test "a buffer whose watch is inactive, as when its folder is missing, is checked every auto-revert:interval seconds and reloads"
  (let ([later (files:visit (home "later/l.txt"))])
    (file-watch-test:folder! "later")
    (file-watch-test:write! "later/l.txt" "made later\n")
    (auto-revert-test:wait-for-text later "made later\n")
    (file-watch-test:write! "later/l.txt" "made later, changed\n")
    (auto-revert-test:wait-for-text later "made later, changed\n")))

(test "polled buffers are checked together, and killing one leaves the others polled"
  (let ([a (files:visit (home "none/a.txt"))] [b (files:visit (home "none/b.txt"))] [together? #f])
    (define (note-checked revert-changed-buffers checked?)
      (when (and (checked? a) (checked? b)) (set! together? #t))
      (revert-changed-buffers checked?))
    (advice-add! files:revert-changed-buffers note-checked)
    (test-runner:wait-until (lambda () together?))
    (advice-remove! files:revert-changed-buffers note-checked)
    (buffers:kill! a)
    (file-watch-test:folder! "none")
    (file-watch-test:write! "none/b.txt" "b made\n")
    (auto-revert-test:wait-for-text b "b made\n")))

(test "with auto-revert:use-notify? false no buffer is watched, and every buffer is polled; set again, the buffers are watched and each checked once"
  (file-watch-test:write! "p.txt" "p\n")
  (let ([p (files:visit (home "p.txt"))])
    (options:set! auto-revert:use-notify? #f)
    (check-equal? 0 (auto-revert-test:watched-folders))
    (file-watch-test:write! "p.txt" "p polled\n")
    (auto-revert-test:wait-for-text p "p polled\n")
    (options:set! auto-revert:interval 1000)
    (file-watch-test:write! "p.txt" "p checked once\n")
    (options:unset! auto-revert:use-notify?)
    (check (> (auto-revert-test:watched-folders) 0))
    (auto-revert-test:wait-for-text p "p checked once\n")))

(test "a file on another computer is neither watched nor looked at"
  (options:set! auto-revert:interval 0.05)
  (options:set! auto-revert:use-notify? #f)
  (file-watch-test:write! "q.txt" "q\n")
  (file-watch-test:write! "r.txt" "r\n")
  (let ([there (files:visit (test-remote:there (home "q.txt")))] [here (files:visit (home "r.txt"))])
    (file-watch-test:write! "q.txt" "q changed\n")
    (file-watch-test:write! "r.txt" "r changed\n")
    (auto-revert-test:wait-for-text here "r changed\n")
    (check-equal? "q\n" (document:text (buffers:document there))))
  (options:unset! auto-revert:use-notify?))
