(import (tuna) (test) (test-user) (test-runner) (agents) (pi) (pi-chat-test kept))

(test "after a restart every chat's state is as it was, but for the turn that ended meanwhile"
  (pi-chat-test/kept:wait-for '(finished #f #f "Finished: Done while away"))
  (test-user:settle)
  (check-equal? (pi-chat-test/kept:expected '(finished #f #f "Finished: Done while away")) (pi-chat-test/kept:states)))

(test "only that is told of as new, once"
  (let ([told (getprop 'pi-chat-test 'told '())])
    (check-equal? '("meanwhile") (fold-left (lambda (seen change) (if (member (car change) seen) seen (cons (car change) seen))) '() told))
    (check-equal? 1 (length (filter (lambda (change) (eq? 'finished (caddr change))) told)))))

(for-each pi:stop! (pi:chats))
