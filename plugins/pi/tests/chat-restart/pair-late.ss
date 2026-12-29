#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (buffers) (views) (layout) (agents) (completion) (chat) (chat conversation) (chat source)
        (pi client) (pi) (test-pi) (pi-test chat) (pi-test long))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define (fake session) (pi-test/chat:fake (chat-on session)))

(define (tell! session name)
  (test-pi:respond! (fake session) (test-pi:take-held! (fake session) "get_entries") (pi-test/long:answer name)))

(define saved (call-with-input-file "windows" read))

;; The session each of the saved windows shows, or #f while it shows none.
(define (windows)
  (map (lambda (window)
         (let ([b (views:buffer (views:find (car window)))])
           (and b (cond [(chat/conversation:conversation-of b) => pi/client:chat-session-id] [else (buffers:name b)]))))
    saved))

(define (window session)
  (let loop ([shown (windows)] [saved saved])
    (if (equal? session (cdr (car saved))) (car shown) (loop (cdr shown) (cdr saved)))))

(define (name-of session) (buffers:name (chat/conversation:buffer (chat-on session))))

(define (prompt-of session) (pi-test/chat:prompt-text (chat-on session)))

(define first-name (string-append "*pi: " (path-last (getenv "HOME")) "*"))

(define second-name (string-append first-name "<2>"))

(test "until Pi tells their conversations, two chats of one folder have internal names, their own names promised, and their windows wait"
  (test-runner:wait-until (lambda () (= 2 (length (pi/client:chats)))))
  (for-each (lambda (session) (test-runner:wait-until (lambda () (pi/client:chat-process (chat-on session)))))
    '("first-session" "second-session"))
  (test-user:settle)
  (check-equal? '(#f #f) (windows))
  (check-equal? (list (string-append " " first-name) (string-append " " second-name))
    (map name-of '("first-session" "second-session")))
  (check-equal? (list #t #t) (map buffers:promised? (list first-name second-name)))
  (check-equal? (string-append first-name "<3>") (buffers:free-name first-name))
  (check-equal? 2 (length (agents:all))))

(test "a chat command from a window still blank says that it shows no buffer"
  (check-equal? '("this window shows no buffer yet") (pi-test/chat:press! "C-c a t")))

(test "a place previewed in a window still blank leaves it waiting"
  (let ([v (layout:selected-view)])
    (let-values ([(show end) (completion:buffer-place-preview v)])
      (check-equal? '() (pi-test/chat:reports-during (lambda () (show (list (buffers:make "found" "found\n") 0)) (end #f)))))
    (check-equal? #f (views:buffer v))))

(test "what a stop gives back meanwhile is in the prompt, before the draft"
  (let ([stopping #f])
    (test-pi:answer! (fake "first-session") "clear_queue" (lambda (r) '(("steering" . #()) ("followUp" . #("queued words")))))
    (set! stopping (spawn-task (lambda (restore) (chat/conversation:cancel! (chat-on "first-session")))))
    (test-runner:join stopping)
    (check-equal? "queued words\nfirst draft" (prompt-of "first-session"))))

(test "told in the other order, each comes back in its own window under its own name, with what was handed to it"
  (check-equal? 2 (length saved))
  (tell! "second-session" "Second")
  (test-runner:wait-until (lambda () (equal? "second-session" (window "second-session"))) windows)
  (check-equal? #f (window "first-session"))
  (tell! "first-session" "First")
  (test-runner:wait-until (lambda () (equal? (map cdr saved) (windows))) windows)
  (test-user:settle)
  (check-equal? (list first-name second-name) (map name-of '("first-session" "second-session")))
  (check-equal? (list #f #f) (map buffers:promised? (list first-name second-name)))
  (check-equal? "queued words\nfirst draft" (prompt-of "first-session")))
