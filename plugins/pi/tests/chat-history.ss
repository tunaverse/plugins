#!tuna
(import (tuna) (test) (test-user) (test-runner) (pi client) (chat) (chat conversation) (pi) (test-pi) (pi-test chat))

(define (reply-numbers)
  (fold-right (lambda (reply acc)
                (let ([strong (test-user:elements reply "rich-text-strong")])
                  (if (pair? strong) (cons (string->number (test-user:element-text (car strong))) acc) acc)))
              '() (pi-test/chat:elements "chat-reply")))

(test "a session's whole history comes in at once, its Markdown made on chat's thread, the messages drawn in order to the last"
  (test-pi:save-session! "long-session"
    (apply append
      (map (lambda (n)
             (list (test-pi:entry (format "u~a" n) (and (> n 0) (format "a~a" (- n 1))) (test-pi:user-message (format "Ask ~a" n)))
                   (test-pi:entry (format "a~a" n) (format "u~a" n)
                     (test-pi:assistant-message "stop" (test-pi:text-block (format "Reply **~a**" n))))))
           (iota 50))))
  (let ([chat (pi/client:start (getenv "HOME") "long-session")])
    (test-runner:wait-until (lambda () (= 100 (length (pi/client:chat-transcript chat)))))
    (chat/conversation:show! chat)
    ;; How many messages a first screen draws is views' to decide; those it
    ;; draws are the history's last, in order.
    (test-runner:wait-until (lambda () (let ([ns (reply-numbers)]) (and (pair? ns) (= 49 (car (last-pair ns)))))))
    (let ([ns (reply-numbers)])
      (check-equal? (map (lambda (i) (+ i (- 50 (length ns)))) (iota (length ns))) ns))))
