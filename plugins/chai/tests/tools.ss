#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (tables) (agents) (buffers) (keys) (transient) (transient-test) (files))

;; Nothing is asked of the network: nobody listens on the port.
(chai-test:serve! "(options:set! web:exa-url \"http://127.0.0.1:1/\")")

(define s (chai-test:started))

(define %png
  (bytevector 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6 0 0 0 31 21 196 137 0 0 0 13 73 68 65 84
    120 218 99 252 255 255 63 3 0 5 254 2 254 167 53 107 22 0 0 0 0 73 69 78 68 174 66 96 130))

(call-with-port (open-file-output-port (chai-test:work "p.png") (file-options no-fail)) (lambda (p) (put-bytevector p %png)))
(chai-test:write-file! (chai-test:work "a.txt") "one\ntwo\n")

(tables:set! chai:tool-drawings "find"
  (lambda (call folder unfolded?)
    (values "my own drawing" (if unfolded? (list) (list)))))

(define (blocks) (test-user:elements (test-user:screen) "chai-command"))

(test "read, edit, write, bash and search are drawn, an edit and a write as diffs, a picture shown"
  (chai-test:ask-and-wait! s
    (chai-test:script "done"
      (list (chai-test:tool "read" "path" "p.png"))
      (list (chai-test:tool "edit" "path" "a.txt" "edits" (vector '(("oldText" . "one") ("newText" . "uno")))))
      (list (chai-test:tool "write" "path" "b.txt" "content" "new line\n"))
      (list (chai-test:tool "bash" "command" "echo hi; exit 3"))
      (list (chai-test:tool "grep" "pattern" "two"))
      (list (chai-test:tool "find" "pattern" "*.txt"))))
  (let ([shown (chai-test:shown s)])
    (check (chai-test:contains? shown "a.txt"))
    (check (chai-test:contains? shown "exit 3"))
    (check (chai-test:contains? shown "my own drawing")))
  (check-equal? 1 (length (test-user:elements (test-user:screen) "chat-pictures"))))

(test "a finished edit unfolds to its diff, and RET on its header opens the file"
  (chat-test:at! (chat/conversation:buffer s) "edit a.txt")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-diff"))))
  (check (chai-test:contains? (car (chai-test:texts "chat-diff")) "uno"))
  (test-user:press! "RET")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "a.txt"))))

(test "a file the agent edits that is open is read again"
  (chai-test:write-file! (chai-test:work "c.txt") "before\n")
  (let ([b (files:visit (chai-test:work "c.txt"))])
    (chat/conversation:show! s)
    (chai-test:ask-and-wait! s
      (chai-test:script "done" (list (chai-test:tool "write" "path" "c.txt" "content" "after\n"))))
    (chai-test:waiting-for (lambda () (chai-test:contains? (chat-test:text b) "after")))))

(test "a command that goes on stands above the prompt, unfolds to its output, and stops"
  (chai-test:ask-and-wait! s
    (chai-test:script "gone on" (list (chai-test:tool "bash" "command" "echo going; sleep 30" "background" #t))))
  (chai-test:waiting-for (lambda () (pair? (blocks))))
  (check (chai-test:contains? (test-user:element-text (car (blocks))) "sleep 30"))
  (chat-test:at! (chat/conversation:buffer s) "bash echo going; sleep 30 · since")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (pair? (test-user:elements (car (blocks)) "chat-output"))))
  (chai-test:waiting-for
    (lambda () (chai-test:contains? (test-user:element-text (car (test-user:elements (car (blocks)) "chat-output"))) "going")))
  (test-user:click-element! (car (test-user:elements (car (blocks)) "ui-button")))
  (chai-test:waiting-for (lambda () (null? (blocks))))
  (chai-test:done s))

(test "a search, a page and a look back are drawn with what was asked, their results folded"
  (chai-test:ask-and-wait! s
    (chai-test:script "looked"
      (list (chai-test:tool "web_search" "queries" (vector "chez scheme" "tuna")))
      (list (chai-test:tool "fetch" "url" "http://127.0.0.1:1/page"))
      (list (chai-test:tool "recall" "words" "uno"))))
  (let ([shown (chai-test:shown s)])
    (check (chai-test:contains? shown "web_search chez scheme, tuna"))
    (check (chai-test:contains? shown "fetch http://127.0.0.1:1/page"))
    (check (chai-test:contains? shown "recall uno"))
    (check (not (chai-test:contains? shown "What follows comes from the network")))))

(test "a subagent's line names its model and effort"
  (chai-test:ask-and-wait! s
    (chai-test:script "begun" (list (chai-test:tool "subagent" "task" "count" "title" "Counter" "effort" "low"))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "stand-in · low"))))

(test "C-c C-p offers Chai's model and effort, and restarting it"
  (test-user:press! "C-c C-p")
  (check-equal? '("m" "Model (stand-in)") (cadr (assoc "Settings" (cdr (transient-test:menu)))))
  (check-equal? '("t" "Effort (default)") (caddr (assoc "Settings" (cdr (transient-test:menu)))))
  (check-equal? '("Chai" ("a" "Accounts") ("X" "Restart Chai")) (assoc "Chai" (cdr (transient-test:menu))))
  (test-user:press! "C-g"))
