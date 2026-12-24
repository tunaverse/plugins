#!tuna
(import (test) (test-runner))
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
