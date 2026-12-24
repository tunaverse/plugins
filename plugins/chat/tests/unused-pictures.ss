#!tuna
(import (tuna) (test) (test-runner) (saved) (timers) (files) (chat) (chat pictures) (chat source) (chat conversation) (chat-test fake-talks) (chat-test fake-agents) (chat-test pictures))

(define folder (path-parent (chat/pictures:path (chat/source:picture "x.png" 1 1 1))))

(define (kept width) (let ([p (chat/pictures:keep! (chat/pictures:from-bytes (chat-test/pictures:png width 10 100)) "it")]) p))

(define (in-task thunk) (test-runner:join (spawn-task (lambda (restore) (thunk)))))

(define (put-old! name)
  (system (format "mkdir -p '~a'; printf x > '~a/~a'; touch -t 202601011000 '~a/~a'" folder folder name folder name)))

(define (there? name) (file-exists? (string-append folder "/" name)))

(for-each put-old! '("draft.png" "held.png" "unused.png"))

(saved:set! chat-test/fake-agents:echo-drafts (list (cons "s" (list "words" (chat/source:picture "draft.png" 1 1 1)))))
(chat-test/fake-agents:holds (list (list "words" (chat/source:picture "held.png" 1 1 1))))

(test "nothing goes while a source that was here before is not loaded, since its drafts are not seen"
  (saved:set! chat/pictures:%sources '(gone:source))
  (in-task (lambda () (kept 4)))
  (let ([over? #f])
    (timers:run-after 1/5 (lambda () (set! over? #t)))
    (test-runner:wait-until (lambda () over?)))
  (check (there? "unused.png"))
  (saved:set! chat/pictures:%sources '()))

(test "an old file that a draft names, or that a source holds for its agent, stays, and one that nothing names goes"
  (in-task (lambda () (kept 5)))
  (test-runner:wait-until (lambda () (not (there? "unused.png"))))
  (check-equal? '(#t #t) (map there? '("draft.png" "held.png"))))
