#!tuna
(import (test) (test-runner) (processes))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (chat))

(define (run-in! home . files)
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") home))])
        (check-equal? 0 status)
        (check-equal? "" errors)))
    files))

(test "the unsent prompt comes back after a restart, from saved data, in the chat started again on its session"
  (run-in! "/restarted" "chat-restart/first.ss" "chat-restart/second.ss"))

(test "so does an edit, with the place it is meant for and the draft it set aside"
  (run-in! "/edited" "chat-restart/editing.ss" "chat-restart/edited.ss"))

(test "a Pi that ends as it starts is no conversation without messages: the edit keeps its place, shown once Pi runs"
  (run-in! "/not-started" "chat-restart/editing.ss" "chat-restart/not-started.ss"))

(test "a message that was on its way comes back over its edit, not claimed to be sent or not; the tree that was open is in its window"
  (run-in! "/moving" "chat-restart/moving.ss" "chat-restart/moved.ss"))

(test "a chat scrolled back shows the same lines after a restart"
  (run-in! "/scrolled" "chat-restart/scrolled.ss" "chat-restart/scrolled-back.ss"))

(test "a chat left at its bottom comes back there and follows, whether a window showed it or not"
  (run-in! "/bottom" "chat-restart/bottom.ss" "chat-restart/at-bottom.ss"))

(test "two chats of one folder come back each to its window, though their conversations come in the other order"
  (run-in! "/pair" "chat-restart/pair.ss" "chat-restart/pair-late.ss"))

(test "a chat does not wait for a long one's history to be converted"
  (run-in! "/beside" "chat-restart/pair.ss" "chat-restart/beside-long.ss"))

(test "a chat opened from the agents list while its conversation is on its way keeps its window, and fills the one waiting for it"
  (run-in! "/opened" "chat-restart/pair.ss" "chat-restart/opened-loading.ss"))

(test "a chat can be ended while its conversation is on its way, its name free again"
  (run-in! "/ended" "chat-restart/pair.ss" "chat-restart/ended-loading.ss"))

(test "a Pi that does not start at a restart still gives its chat's window a chat"
  (run-in! "/never-started" "chat-restart/scrolled.ss" "chat-restart/never-started.ss"))

(test "a second restart while the chats are still loading keeps their windows' histories, places, last points and order"
  (run-in! "/twice" "chat-restart/left.ss" "chat-restart/during.ss" "chat-restart/late.ss"))

(test "so does a kill of Tuna while they load"
  (let ([home (string-append (getenv "HOME") "/killed")] [ended #f])
    (run-in! "/killed" "chat-restart/left.ss")
    (let ([tuna (processes:start (car (command-line))
                  (list (string-append "--test-file=" (test-runner:plugins-folder) "/pi/tests/chat-restart/killed.ss"))
                  (lambda (bytes end) (void)) (lambda (status) (set! ended #t))
                  (processes:options [directory home] [environment (test-runner:home-environment home)]))])
      (test-runner:wait-until (lambda () (file-exists? (string-append home "/during"))))
      (processes:signal! tuna (processes:signal kill))
      (test-runner:wait-until (lambda () ended)))
    (run-in! "/killed" "chat-restart/late.ss")))
