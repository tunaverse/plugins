#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (agents) (browse-url) (json) (views) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake)
        (chat-test) (acp-test chat))

(define s (acp-test/chat:shown (getenv "HOME")))

(define (last-answer)
  (let ([answers (acp-test/fake:answers (acp-test:agent-pid s))])
    (and (pair? answers)
         (let* ([line (car (reverse answers))] [space (let loop ([i 0]) (if (char=? (string-ref line i) #\space) i (loop (+ i 1))))] [rest (substring line (+ space 1) (string-length line))])
           (list (substring line 0 space) (if (char=? (string-ref rest 0) #\{) (string->json rest) rest))))))

(define (elements class) (acp-test/chat:elements class))

(define (texts class) (map test-user:element-text (elements class)))

(define (asked! step)
  (acp/client:send! s (format "~s" step))
  (test-runner:wait-until (lambda () (pair? (acp/client:waiting-questions s))) (lambda () (acp-test:transcript s)))
  (test-user:settle)
  (test-user:press! "C-x a"))

(define (done!)
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? '() (elements "chat-question")))

(define (accepted . content) (list '("action" . "accept") (cons "content" content)))

(test "a question of Claude's with one choice takes a digit; the session waits and the agent needs you"
  (asked! '(questions "q1" ("Which way to sign in?" "Auth" #f ("Token" "Renews itself") ("Password"))))
  (check-equal? '(("Which way to sign in?") ("Token  Renews itself (1)" "Password (2)"))
    (list (texts "chat-header") (map test-user:element-text (test-user:elements (car (elements "chat-answers")) "ui-label"))))
  (check-equal? '(waiting 1) (list (acp/client:session-activity s) (length (agents:that-need-you))))
  (check-equal? "Asks: Which way to sign in? Auth" (agents:description (car (agents:in-buffer (chat/conversation:buffer s)))))
  (test-user:press! "TAB 1")
  (done!)
  (check-equal? (list "q1" (accepted '("question_0" . "Token"))) (last-answer)))

(test "words of your own go in the field beside the question's"
  (asked! '(questions "q2" ("Which way?" "Auth" #f ("Token") ("Password"))))
  (test-user:press! "TAB TAB")
  (test-user:type! "A passkey")
  (test-user:press! "RET")
  (done!)
  (check-equal? (list "q2" (accepted '("question_0_custom" . "A passkey"))) (last-answer)))

(test "several questions are answered at once: a choice with a note, several choices, and one left out"
  (asked! '(questions "q3" ("Which store?" "Store" #f ("SQLite") ("Files")) ("Which checks?" "Checks" #t ("Lint") ("Types") ("Tests")) ("Anything else?" "Rest" #f ("No"))))
  (check-equal? '("Please answer the following questions.") (texts "chat-header"))
  (check-equal? "Store: Which store?" (car (texts "chat-message")))
  (test-user:press! "TAB 1")
  (test-user:press! "1")
  (test-user:press! "3")
  (test-user:click-element! (car (test-user:elements (car (elements "chat-actions")) "ui-button")))
  (done!)
  (check-equal? (list "q3" (accepted '("question_0" . "SQLite") '("question_1" . #("Lint" "Tests")))) (last-answer)))

(test "what shows a choice before it is made is shown under it"
  (asked! '(questions "q4" ("Which layout?" "Layout" #f ("Wide" "Two columns" "[a][b]") ("Tall" #f "[a]\n[b]"))))
  (check-equal? '("Wide (1)  Two columns" "Tall (2)") (texts "chat-option"))
  (check-equal? '("Layout" "[a][b]" "[a][b]") (list-head (texts "chat-message") 3))
  (check-equal? '("nothing is answered yet; Decline goes on without")
    (chat-test:reports-during (lambda () (test-user:click-element! (car (test-user:elements (car (elements "chat-actions")) "ui-button"))))))
  (test-user:click-element! (cadr (test-user:elements (car (elements "chat-actions")) "ui-button")))
  (done!)
  (check-equal? (list "q4" '(("action" . "decline"))) (last-answer)))

(test "C-c C-k in a question cancels it, and so does stopping the turn"
  (asked! '(questions "q5" ("Go on?" "Go" #f ("Yes"))))
  (test-user:press! "C-c C-k")
  (done!)
  (check-equal? (list "q5" '(("action" . "cancel"))) (last-answer))
  (asked! '(questions "q6" ("Go on?" "Go" #f ("Yes"))))
  (test-user:press! "M-> C-c C-k")
  (done!)
  (check-equal? (list "q6" '(("action" . "cancel"))) (last-answer)))

(define (form . properties)
  (list '("mode" . "form") '("message" . "Set up the server")
    (cons "requestedSchema" (list '("type" . "object") (cons "properties" properties) '("required" . #("name"))))))

(define (answer!) (chat-test:reports-during (lambda () (test-user:click-element! (car (test-user:elements (car (elements "chat-actions")) "ui-button"))))))

(test "a server's form has text, numbers, a yes or no and choices, each with what it starts as; what is required is asked for and a number is one"
  (asked! `(elicit "f1" ,(form '("name" . (("type" . "string") ("title" . "Name")))
                              '("port" . (("type" . "integer") ("title" . "Port") ("default" . 80)))
                              '("secure" . (("type" . "boolean") ("title" . "Secure") ("default" . #t)))
                              '("zone" . (("type" . "string") ("enum" . #("eu" "us")) ("default" . "us"))))))
  (check-equal? '("Name" "Port (optional)" "Secure (optional)" "zone (optional)") (texts "chat-message"))
  (check-equal? '("this has no answer yet") (answer!))
  (test-user:type! "box")
  (test-user:press! "TAB")
  (test-user:type! "x")
  (check-equal? '("not a number: 80x") (answer!))
  (test-user:press! "DEL")
  (answer!)
  (done!)
  (check-equal? (list "f1" (accepted '("name" . "box") '("port" . 80) '("secure" . #t) '("zone" . "us"))) (last-answer)))

(test "a form that asks for nothing takes a yes"
  (asked! '(elicit "f2" (("mode" . "form") ("message" . "Delete it?") ("requestedSchema" . (("type" . "object") ("properties" . ()))))))
  (test-user:press! "TAB RET")
  (done!)
  (check-equal? (list "f2" (accepted)) (last-answer)))

(test "a form with something Tuna cannot show is refused at once, and the chat says so"
  (acp-test:turn! s (format "~s" `(elicit "f3" ,(form '("name" . (("type" . "string"))) '("where" . (("type" . "object")))))))
  (check-equal? '("f3" "error -32602") (last-answer))
  (test-user:settle)
  (check (member "Fake asked for something of a kind it does not know, where, which Tuna cannot show, and was told so" (texts "chat-notice"))))

(test "a question the agent takes back goes"
  (asked! `(elicit "f4" ,(form '("name" . (("type" . "string")))) "back"))
  (acp-test/fake:open-gate! "back")
  (done!)
  (check-equal? '("f4" "error -32800") (last-answer)))

(define (click-option! text)
  (test-user:click-element! (find (lambda (e) (equal? text (test-user:element-text e))) (elements "chat-option"))))

(test "a server's field named after another is a field of its own, but beside choices"
  (asked! `(elicit "g1" ,(form '("name" . (("type" . "string"))) '("name_custom" . (("type" . "string") ("title" . "Custom"))))))
  (check-equal? '("name" "Custom (optional)") (texts "chat-message"))
  (test-user:press! "TAB")
  (test-user:type! "red")
  (answer!)
  (done!)
  (check-equal? (list "g1" (accepted '("name" . "red"))) (last-answer))
  (asked! `(elicit "g2" ,(form '("name" . (("type" . "string") ("enum" . #("a" "b")))) '("name_custom" . (("type" . "integer") ("title" . "Custom"))))))
  (check-equal? '("name" "Custom (optional)") (texts "chat-message"))
  (test-user:press! "C-c C-k")
  (done!))

(test "a number is one that JSON can hold, and what is none keeps the question"
  (asked! `(elicit "g3" ,(form '("name" . (("type" . "number"))))))
  (test-user:press! "TAB")
  (for-each
    (lambda (words said)
      (test-user:type! words)
      (check-equal? (list said) (answer!))
      (check-equal? 1 (length (elements "chat-question")))
      (test-user:press! "C-a C-k"))
    '("1e999" "#xff" "1/2" "+inf.0" "1." ".5")
    '("too large a number: 1e999" "not a number: #xff" "not a number: 1/2" "not a number: +inf.0" "not a number: 1." "not a number: .5"))
  (test-user:type! "-2.5e1")
  (answer!)
  (done!)
  (check-equal? (list "g3" (accepted '("name" . -25.0))) (last-answer)))

(test "none of several choices is an answer, and so is a text that is cleared, but not of a question of Claude's own"
  (asked! `(elicit "g4" (("mode" . "form") ("message" . "Which?")
                         ("requestedSchema" . (("type" . "object")
                            ("properties" . (("checks" . (("type" . "array") ("items" . (("enum" . #("lint" "types")))) ("default" . #("lint"))))
                                             ("note" . (("type" . "string") ("default" . "hello"))))))))))
  (click-option! "lint (1)")
  (test-user:press! "TAB TAB")
  (test-user:press! "C-a C-k")
  (answer!)
  (done!)
  (check-equal? (list "g4" (accepted '("checks" . #()) '("note" . ""))) (last-answer))
  (asked! '(questions "g5" ("Which checks?" "Checks" #t ("Lint") ("Types"))))
  (check-equal? '("nothing is answered yet; Decline goes on without") (answer!))
  (test-user:press! "C-c C-k")
  (done!))

(test "what may be left out and starts as something can be left out, and a no that it starts as is shown"
  (asked! `(elicit "g6" (("mode" . "form") ("message" . "Which?")
                         ("requestedSchema" . (("type" . "object")
                            ("properties" . (("zone" . (("type" . "string") ("enum" . #("eu" "us")) ("default" . "us")))
                                             ("fast" . (("type" . "boolean") ("default" . #f))))))))))
  (check-equal? '("us (2)" "No (2)") (map test-user:element-text (filter (lambda (e) (test-user:element-attribute e "data-chosen")) (elements "chat-option"))))
  (click-option! "us (2)")
  (answer!)
  (done!)
  (check-equal? (list "g6" (accepted '("fast" . #f))) (last-answer)))

(define (visit url) `(elicit "u" (("mode" . "url") ("message" . "Sign in") ("url" . ,url) ("elicitationId" . "e"))))

(define (buttons) (map test-user:element-text (test-user:elements (car (elements "chat-actions")) "ui-button")))

(test "an address says the site it goes to, as the browser reads it, and one that hides it does not open"
  (for-each
    (lambda (url shown goes opens?)
      (asked! (visit url))
      (check-equal? (list shown goes (if opens? '("Open it" "Decline") '("Decline"))) (list (car (texts "chat-message")) (cadr (texts "chat-message")) (buttons)))
      (test-user:press! "C-c C-k")
      (done!))
    (list "https://example.org/a" "https://github.com@evil.example/" "https://\x430;\x440;\x440;\x4cf;\x435;.com/login" "https://github.com\n.evil.example/login" "https://github.com/\x202e;moc.live"
          (string-append "https://github.com" (make-string 5 #\space) "@evil.example/"))
    '("https://example.org/a" "https://github.com@evil.example/" "https://\x430;\x440;\x440;\x4cf;\x435;.com/login" "https://github.com%0A.evil.example/login" "https://github.com/%E2%80%AEmoc.live"
      "https://github.com%20%20%20%20%20@evil.example/")
    '("Goes to example.org" "Goes to evil.example" "Goes to xn--80ak6aa92e.com" "Goes to github.com.evil.example" "Goes to github.com" "Goes to evil.example")
    '(#t #t #t #f #f #f))
  (asked! (visit (string-append "https://example.org/" (make-string 3000 #\a))))
  (check-equal? '("Decline") (buttons))
  (test-user:press! "C-c C-k")
  (done!))

(test "what is no question of Claude's own says that it may be a server's"
  (asked! `(elicit "g7" ,(form '("name" . (("type" . "string"))))))
  (check-equal? '("Fake asks, for itself or a server it uses") (texts "chat-asker"))
  (test-user:press! "C-c C-k")
  (done!)
  (asked! '(questions "g8" ("Go on?" "Go" #f ("Yes"))))
  (check-equal? '() (texts "chat-asker"))
  (test-user:press! "C-c C-k")
  (done!))

(define opened '())

(define (note next . arguments) (set! opened (cons (car arguments) opened)))

(test "an address is shown and opened only when you say so"
  (advice-add! browse-url:open note)
  (asked! '(elicit "u1" (("mode" . "url") ("message" . "Sign in to the server") ("url" . "https://example.org/in?a=1") ("elicitationId" . "e"))))
  (check-equal? '(("Sign in to the server") ("https://example.org/in?a=1" "Goes to example.org") ()) (list (texts "chat-header") (texts "chat-message") opened))
  (test-user:press! "TAB RET")
  (done!)
  (check-equal? (list '("https://example.org/in?a=1") "u1" '(("action" . "accept"))) (cons opened (last-answer)))
  (asked! '(elicit "u2" (("mode" . "url") ("message" . "Read this") ("url" . "file:///etc/passwd") ("elicitationId" . "e"))))
  (check-equal? '("Decline") (map test-user:element-text (test-user:elements (car (elements "chat-actions")) "ui-button")))
  (test-user:press! "TAB RET")
  (done!)
  (check-equal? 1 (length opened))
  (advice-remove! browse-url:open note))

(test "a subagent's question is in its agent's chat, which says who asks"
  (acp-test:turn! s "(tell #f ((\"sessionUpdate\" . \"subagent_update\") (\"sessionId\" . \"a\") (\"title\" . \"Look around\") (\"state\" . ((\"state\" . \"running\")))))")
  (asked! '(subagent-questions "a" "q7" ("Which folder?" "Folder" #f ("src") ("lib"))))
  (check-equal? '(("Look around asks") ("agent Look around · running" "Which folder?" "Subagents · 1 waiting")) (list (texts "chat-asker") (texts "chat-header")))
  (test-user:press! "TAB 2")
  (test-runner:wait-until (lambda () (equal? "q7" (car (last-answer)))))
  (check-equal? (list "q7" (accepted '("question_0" . "lib"))) (last-answer)))
