#!tuna
(import (tuna) (web) (test) (test-user) (buffers) (document) (views) (layout) (chat) (chat conversation) (chat questions) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! e)

(define b (chat/conversation:buffer e))

(define (answered) (chat-test/fake-talks:talk-answered e))

(define (questions) (test-user:elements (test-user:screen) "chat-question"))

(define (in-prompt?)
  (let ([p (views:point (chat-test:view))]) (and (>= p (chat/conversation:prompt-start e)) (<= p (chat/conversation:prompt-end e)))))

(test "a question is drawn above the prompt, and point stays in the prompt"
  (test-user:type! "draft")
  (chat-test/fake-talks:ask! e "d1" "Allow rm?" '(((label . "Allow") (key . #f) (value . allow)) ((label . "Block") (key . #f) (value . block))))
  (test-user:settle)
  (check-equal? 1 (length (questions)))
  (check-equal? "Allow rm?" (test-user:element-text (car (test-user:elements (car (questions)) "chat-header"))))
  (check (in-prompt?))
  (test-user:type! "!")
  (check-equal? "draft!" (chat-test:prompt-text e)))

(define (to-answer!)
  (layout:switch-to-buffer (or (buffers:find "other") (buffers:make "other" "")))
  (test-user:press! "C-x a TAB"))

(test "C-x a shows a chat that asks with point on its question; TAB goes to its first answer, and RET answers with the answer at point"
  (to-answer!)
  (check (eq? b (views:buffer (chat-test:view))))
  (test-user:press! "C-n RET")
  (check-equal? '(("d1" . block)) (answered))
  (check-equal? '() (questions)))

(test "a question with buttons answers with the button at point; TAB puts point on its first button"
  (chat-test/fake-talks:ask! e "d2" "Clear?" 'buttons)
  (test-user:settle)
  (chat-test:at! b "No")
  (check-equal? '("no answer on n" "no answer on SPC") (chat-test:press! "n SPC"))
  (test-user:press! "RET")
  (check-equal? '("d2" . #f) (car (answered)))
  (chat-test/fake-talks:ask! e "d3" "Again?" 'buttons)
  (test-user:settle)
  (to-answer!)
  (test-user:press! "RET")
  (check-equal? '("d3" . #t) (car (answered))))

(test "off its buttons, a question answers nothing and says which key goes to them"
  (chat-test/fake-talks:ask! e "d4" "Sure?" 'buttons)
  (test-user:settle)
  (chat-test:at! b "Sure?")
  (check-equal? '("TAB goes to the answers") (chat-test:press! "RET"))
  (test-user:press! "C-c C-k")
  (check-equal? '() (questions))
  (check-equal? #f (assoc "d4" (answered))))

(test "a field without lines refuses a line break, RET answers with what is typed, and a rewrite of the chat keeps it"
  (chat-test/fake-talks:ask! e "d5" "Name" 'field)
  (test-user:settle)
  (to-answer!)
  (test-user:type! "Zep")
  (chat-test/fake-talks:queue! e '("x") '())
  (test-user:settle)
  (test-user:type! "po")
  (check-equal? '("the node refuses the edit") (chat-test:press! "S-RET"))
  (test-user:press! "RET")
  (check-equal? '("d5" . "Zeppo") (car (answered))))

(test "a field of many lines takes S-RET, and TAB from the question puts point after the text it holds"
  (chat-test/fake-talks:ask! e "d6" "Edit" 'lines)
  (test-user:settle)
  (to-answer!)
  (test-user:type! "One")
  (to-answer!)
  (test-user:press! "S-RET")
  (test-user:type! "Two")
  (test-user:press! "RET")
  (check-equal? '("d6" . "One\nTwo") (car (answered))))

(test "C-c C-k in a question cancels it; outside one it cancels the agent's turn"
  (chat-test/fake-talks:ask! e "d7" "Pick" '(((label . "a") (key . #f) (value . a))))
  (test-user:settle)
  (chat-test:at! b "Pick")
  (let ([before (length (answered))])
    (test-user:press! "C-c C-k")
    (check-equal? '() (questions))
    (check-equal? before (length (answered))))
  (chat-test/fake-talks:queue! e '() '("queued"))
  (views:set-point! (chat-test:view) (chat/conversation:prompt-start e))
  (test-user:press! "C-c C-k")
  (check-equal? "queued\ndraft!" (chat-test:prompt-text e)))

(test "RET where no question is raises, and so does an answers list with no row at point"
  (chat/conversation:set-prompt! e "")
  (chat-test/fake-talks:reply! e "Said")
  (test-user:settle)
  (check-equal? '("no question is at point") (chat-test:reports-during (lambda () (chat-test:at! b "Said") (chat-test:run! chat/questions:answer))))
  (check-equal? '("no question is at point") (chat-test:reports-during (lambda () (chat-test:run! chat/questions:go-to-answer)))))

;; Each with the message a RET off the answers gives, and what TAB, then
;; typing or nothing, then RET answers.
(define kinds
  (list
    (list "buttons" 'buttons "TAB goes to the answers" "" #t)
    (list "a list" '(((label . "Allow") (key . #f) (value . allow)) ((label . "Block") (key . #f) (value . block))) "TAB goes to the answers" "" 'allow)
    (list "a field" 'field "TAB goes to the field" "Zep Po" "Zep Po")
    (list "several lines" 'lines "TAB goes to the field" "Zep" "Zep")))

(for-each
  (lambda (kind)
    (let-values ([(name answers message typed value) (apply values kind)])
      (test (string-append "RET twice after C-x a answers nothing, nor does a letter, for a question with " name "; TAB, then RET, answers it")
        (chat-test/fake-talks:ask! e name "Drop the table?" answers)
        (test-user:settle)
        (let ([before (answered)])
          (layout:switch-to-buffer (buffers:find "other"))
          (check-equal? (list message message) (chat-test:press! "C-x a RET RET"))
          (check-equal? (list message message) (chat-test:press! "a SPC"))
          (check-equal? before (answered))
          (test-user:press! "TAB")
          (test-user:type! typed)
          (test-user:press! "RET")
          (check-equal? (cons (cons name value) before) (answered))))))
  kinds)

(define (element-of class text)
  (find (lambda (el) (equal? text (test-user:element-text el))) (test-user:elements (test-user:screen) class)))

(for-each
  (lambda (kind)
    (let-values ([(name answers message typed value) (apply values kind)])
      (test (string-append "a click on its answer answers a question with " name)
        (chat-test/fake-talks:ask! e name "Drop the table?" answers)
        (layout:switch-to-buffer (buffers:find "other"))
        (test-user:settle)
        (let ([before (answered)])
          (test-user:press! "C-x a")
          (case answers
            [(buttons) (test-user:click-element! (element-of "ui-button" "Yes"))]
            [(field lines)
             (test-user:press! "TAB")
             (test-user:type! typed)
             (test-user:click-element! (element-of "ui-button" "Answer"))]
            [else (test-user:click-element! (element-of "ui-label" "Allow"))])
          (check-equal? (cons (cons name value) before) (answered))))))
  kinds)

(test "TAB in a field indents as in any text, and stays in the field"
  (chat-test/fake-talks:ask! e "tab" "Edit" 'lines)
  (test-user:settle)
  (to-answer!)
  (test-user:type! "a")
  (test-user:press! "S-RET TAB")
  (test-user:type! "b")
  (test-user:press! "RET")
  (check-equal? "tab" (car (car (answered)))))

(test "keys typed at once behind an answer go in the prompt, whether a field, a key, a button or a cancel settles the question"
  (chat/conversation:set-prompt! e "")
  (for-each
    (lambda (id answers place keys)
      (chat-test/fake-talks:ask! e id "Quick" answers)
      (test-user:settle)
      (chat-test:at! b place)
      ;; Nothing settles between them, so one batch runs them all.
      (for-each (lambda (key) (web:post-input! (test-user:client) (list '("type" . "key") (cons "name" key)))) (append keys '("o" "k")))
      (test-user:settle)
      (check-equal? (cons id "ok") (cons id (chat-test:prompt-text e)))
      (chat/conversation:set-prompt! e "")
      (test-user:settle))
    '("quick-1" "quick-2" "quick-3" "quick-4" "quick-5")
    '(field (((label . "Yes") (key . "y") (value . yes))) (((label . "Yes") (key . "y") (value . yes))) buttons buttons)
    '("Quick" "Quick" "Quick" "No" "No")
    '(("TAB" "a" "RET") ("TAB" "y") ("TAB" "RET") ("RET") ("C-c" "C-k"))))
