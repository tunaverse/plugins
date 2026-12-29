#!tuna
(import (tuna) (test-user) (test-runner) (buffers) (views) (layout) (chat) (chat conversation) (pi) (pi-test chat) (pi-test long) (pi-test place) (views-test page))

(for-each pi-test/long:save! '("left-session" "middle-session" "shown-session") '("Left" "Middle" "Shown"))

(define left (pi-test/chat:started (getenv "HOME") "left-session"))
(define middle (pi-test/chat:started (getenv "HOME") "middle-session"))
(define shown (pi-test/chat:started (getenv "HOME") "shown-session"))

(define v (layout:selected-view))

;; A buffer no later start makes, so its going shows that the first idle
;; has passed.
(layout:switch-to-buffer (buffers:make "*gone*" "gone\n"))

(chat/conversation:show! left)
(test-runner:wait-until (lambda () (pair? (pi-test/chat:texts "chat-reply"))))
(test-user:settle)
(views-test/page:report! (views-test/page:open 200) v (pi-test/place:line-of v "Left question 5") 0 #t)
(define left-top (pi-test/place:top v))

(chat/conversation:show! middle)
(test-user:settle)
(chat/conversation:show! shown)
(test-user:settle)

(call-with-output-file "left"
  (lambda (p)
    (write (list left-top (views:last-point (chat/conversation:buffer left))
                 (remp buffers:internal-name? (map buffers:name (buffers:all))))
      p))
  'replace)
