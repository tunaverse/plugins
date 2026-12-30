#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (agents) (buffers) (views) (layout))

(chai-test:serve!)

(define s (chai-test:started))

;; A message with other versions has their count and labels below it.
(define (messages)
  (map (lambda (text)
         (let loop ([i 0])
           (cond
             [(= i (string-length text)) text]
             [(memv (string-ref text i) '(#\x2039 #\newline)) (substring text 0 i)]
             [else (loop (+ i 1))])))
    (chai-test:texts "chat-user-message")))

(define (to-message! text)
  (chat/conversation:show! s)
  (chat-test:at! (chat/conversation:buffer s) text))

(chai-test:ask-and-wait! s "first words")

(chai-test:ask-and-wait! s "second words")

(test "a message is edited, which moves the session before it, and both versions are kept"
  (to-message! "second words\n")
  (test-user:press! "e")
  (chai-test:waiting-for (lambda () (equal? "second words" (chai-test:prompt))))
  (test-user:press! "C-a")
  (test-user:type! "changed ")
  (test-user:press! "RET")
  (chai-test:waiting-for chat-test:asking)
  (test-user:press! "n")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: changed second words")))
  (chai-test:done s)
  (check-equal? '("first words" "changed second words") (messages))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "2 of 2")))
  (to-message! "changed second")
  (test-user:press! "[")
  (chai-test:waiting-for (lambda () (equal? '("first words" "second words") (messages))))
  (test-user:press! "]")
  (chai-test:waiting-for (lambda () (equal? '("first words" "changed second words") (messages)))))

(test "a move that leaves finished work can summarise it, and the summary stands where the conversation goes on"
  (to-message! "changed second")
  (test-user:press! "e")
  (chai-test:waiting-for (lambda () (equal? "changed second words" (chai-test:prompt))))
  (test-user:press! "C-a")
  (test-user:type! "again ")
  (test-user:press! "RET")
  (chai-test:waiting-for chat-test:asking)
  (test-user:press! "s")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "A branch that was left, summarised")))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: again changed second words")))
  (chai-test:done s))

(test "compaction summarises the conversation"
  (chat/conversation:show! s)
  (chai-test:say! "/compact")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "Chai summarised the conversation")))
  (chai-test:waiting-for (lambda () (not (chai/client:session-busy? s)))))

(test "the tree shows the branches, and a label is put on a message"
  (chat/conversation:show! s)
  (test-user:press! "C-c C-t")
  (chai-test:waiting-for (lambda () (chai-test:contains? (test-user:element-text (test-user:screen)) "changed second words")))
  (check (chai-test:contains? (test-user:element-text (test-user:screen)) "second words"))
  (test-user:press! "q")
  (chai-test:waiting-for (lambda () (null? (test-user:elements (test-user:screen) "chat-tree-row"))))
  (to-message! "again changed")
  (test-user:press! "C-c C-l")
  (test-user:type! "here")
  (test-user:press! "RET")
  (chai-test:waiting-for (lambda () (pair? (chai/records:log-labels (chai/client:session-log s)))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "here"))))

(test "f goes on in a copy before the message at point, whose text is in the prompt"
  (to-message! "again changed")
  (test-user:press! "f")
  (chai-test:waiting-for (lambda () (not (eq? s (chat-test:current)))))
  (let ([c (chat-test:current)])
    (chai-test:waiting-for (lambda () (equal? '("first words") (messages))))
    (check-equal? "again changed second words" (chai-test:prompt))
    (check (not (memq s (chai/client:chats))))
    (chat/conversation:set-prompt! c "")
    (chai-test:ask-and-wait! c "in the copy")
    (check (chai-test:contains? (chai-test:shown c) "You said: in the copy"))))

(test "Resume lists this folder's sessions by their first messages, and goes on in one"
  (chat/conversation:show! (chat-test:current))
  (test-user:press! "C-c C-n")
  (chai-test:waiting-for (lambda () (null? (messages))))
  (let ([new (chat-test:current)])
    (chai-test:ask-and-wait! new "another one")
    (test-user:press! "C-c C-r")
    (chai-test:waiting-for (lambda () (chai-test:contains? (test-user:element-text (test-user:screen)) "Resume session")))
    (test-user:type! "first words")
    (test-user:press! "RET")
    (chai-test:waiting-for (lambda () (equal? "first words" (and (pair? (messages)) (car (messages))))))
    (check (not (eq? new (chat-test:current))))))
