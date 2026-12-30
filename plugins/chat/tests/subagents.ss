#!tuna
(import (tuna) (web) (test) (test-user) (test-runner) (agents) (ask) (options) (buffers) (document) (views) (layout) (chat) (chat conversation) (chat source)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (rich-text-test page))

(define home (getenv "HOME"))

(define t (chat-test/fake-talks:start 'echo home))

(chat/conversation:show! t)

(define b (chat/conversation:buffer t))

(define (done outcome . message)
  (agents:turn outcome (current-time 'time-utc) (if (pair? message) (car message) #f)))

(define (sub title activity . rest)
  (let ([turn (and (pair? rest) (car rest))] [doing (and (pair? rest) (pair? (cdr rest)) (cadr rest))] [below (if (and (pair? rest) (pair? (cdr rest)) (pair? (cddr rest))) (caddr rest) '())])
    (agents:facts [title title] [program "Sub"] [folder home] [activity activity] [turn turn] [doing doing] [subagents below])))

(define (working title . doing)
  (sub title (agents:activity working) #f (if (pair? doing) (car doing) #f)))

(define (ended title outcome . message)
  (sub title (agents:activity idle) (apply done outcome message)))

(define (tell! subagents)
  (chat-test/fake-talks:subagents! t subagents)
  (test-user:settle))

(define (texts class) (map rich-text-test/page:text (test-user:elements (test-user:screen) class)))

(define (rows)
  (map (lambda (row) (list (test-user:element-attribute row "data-status") (test-user:element-text (car (test-user:elements row "chat-subagent-title")))))
       (test-user:elements (test-user:screen) "chat-subagent")))

(define (title-line) (let ([headers (texts "chat-subagents")]) (and (pair? headers) (car (texts "chat-header")))))

(define (at-row! title)
  (let loop ([i 0])
    (let ([text (chat-test:text b)])
      (let ([start (let find ([i 0]) (if (string=? (substring text i (+ i (string-length title))) title) i (find (+ i 1))))])
        (views:set-point! (chat-test:view) (document:position (buffers:document b) start (document:unit characters)))))))

(define (send! text)
  (views:set-point! (chat-test:view) (chat/conversation:prompt-end t))
  (chat/conversation:set-prompt! t text)
  (test-user:press! "RET")
  (test-user:settle))

(test "with no subagents there is no block"
  (test-user:settle)
  (check-equal? '() (rows))
  (check-equal? #f (title-line)))

(test "a row for each, children indented under their parent, with its state in the agents list's words, what it does or how it ended, and its age"
  (tell! (list (cons "r" (sub "Research" (agents:activity working) #f "Reading files" (list (cons "c" (working "Child")))))
               (cons "f" (ended "Fix" (agents:outcome failed) "No network"))
               (cons "d" (ended "Docs" (agents:outcome finished) "Wrote them"))))
  (check-equal? "Subagents · 1 working, 1 failed, 1 finished" (title-line))
  (check-equal? '(("working" "Research") ("working" "Child") ("failed" "Fix") ("finished" "Docs")) (rows))
  (check-equal? '("Working, with 1 subagent" "Working" "Failed" "Finished") (texts "chat-subagent-state"))
  (check-equal? '("· Reading files" "· No network" "· Wrote them") (texts "chat-subagent-detail"))
  (check-equal? '("now" "now" "now" "now") (texts "chat-subagent-age")))

(test "a report that changes nothing seen draws nothing"
  (let ([version (buffers:version b)])
    (chat/conversation:changed! t)
    (test-user:settle)
    (check-equal? version (buffers:version b))))

;; A page tells whether it shows the rows, which its stylesheet decides.
(test-user:set-screened! (test-user:client)
  (lambda (client)
    (let ([asked (filter (lambda (call) (equal? "tunaSubagentsShown" (car call))) (test-user:take-page-calls!))])
      (for-each (lambda (call) (web:post-report! client (list '("type" . "chat-subagents") (assoc "q" (cdr call)) (cons "shown" (pair? (rows)))))) asked)
      (pair? asked))))

(test "TAB folds the block to its header and unfolds it"
  (at-row! "Subagents ·")
  (test-user:press! "TAB")
  (check-equal? '() (rows))
  (check-equal? "Subagents · 1 working, 1 failed, 1 finished" (title-line))
  (test-user:press! "TAB")
  (check-equal? 4 (length (rows))))

(test "your next message lets the ended ones go; a failed one stays until opened, and a working one whatever you send"
  (send! "go on")
  (check-equal? '(("working" "Research") ("working" "Child") ("failed" "Fix")) (rows))
  (tell! (list (cons "r" (working "Research")) (cons "f" (ended "Fix" (agents:outcome failed) "No network"))))
  (send! "again")
  (check-equal? '(("working" "Research") ("failed" "Fix")) (rows)))

(test "more than five: those that wait, failed or work first, then the rest, which opens"
  (tell! (append (map (lambda (n) (cons n (ended (string-append "Done " n) (agents:outcome finished)))) '("1" "2" "3"))
                 (list (cons "f" (ended "Fix" (agents:outcome failed)))
                       (cons "w1" (working "Work 1")) (cons "w2" (working "Work 2")) (cons "w3" (working "Work 3")))))
  (check-equal? '(("failed" "Fix") ("working" "Work 1") ("working" "Work 2") ("working" "Work 3") ("finished" "Done 1")) (rows))
  (check-equal? '("2 more") (texts "chat-more-subagents"))
  (at-row! "2 more")
  (test-user:press! "RET")
  (check-equal? 7 (length (rows)))
  (check-equal? '() (texts "chat-more-subagents")))

;; A subagent the source can show is a talk that is not live.
(define child (chat-test/fake-talks:hidden 'echo home))

(chat-test/fake-talks:talk-items-set! child (list (vector 0 'user "Task of the child") (vector 1 'reply "Child's answer")))

(chat-test/fake-talks:talk-views-set! t
  (lambda (keys)
    (cond
      [(equal? keys '("w1")) child]
      [(equal? keys '("f")) (chat/source:subagent-summary "Fix the build" '("read" "bash") "It could not fetch.")]
      [else #f])))

(test "RET on a row opens its subagent as a chat that takes nothing, with a line to its agent's, which q goes back to; nothing of it is an agent or saved"
  (tell! (list (cons "w1" (working "Work 1")) (cons "f" (ended "Fix" (agents:outcome failed)))))
  (at-row! "Work 1")
  (test-user:press! "RET")
  (test-user:settle)
  (let ([view-buffer (views:buffer (chat-test:view))])
    (check-equal? "*echo subagent: Work 1*" (buffers:name view-buffer))
    (check-equal? '("Task of the child" "Child's answer") (append (texts "chat-user-message") (texts "chat-reply")))
    (check-equal? '() (texts "chat-prompt"))
    (check-equal? (list (string-append "Subagent of " (buffers:name b) " · Working Back")) (texts "chat-parent-line"))
    (check-equal? (list t) (chat/conversation:chats-for #f))
    (check-equal? 1 (length (agents:all)))
    (check-equal? #f (chat/conversation:conversation-of view-buffer))
    (check-equal? '("a subagent takes nothing from you") (chat-test:reports-during (lambda () (chat-test:run! chat:send))))
    ;; It follows as the subagent works.
    (chat-test/fake-talks:talk-items-set! child (append (chat-test/fake-talks:talk-items child) (list (vector 2 'reply "Still at it"))))
    (chat/conversation:changed! t)
    (test-user:settle)
    (check-equal? '("Child's answer" "Still at it") (texts "chat-reply"))
    (test-user:press! "q")
    (test-user:settle)
    (check (eq? b (views:buffer (chat-test:view))))
    (buffers:kill! view-buffer)
    (test-user:settle)
    (check-equal? (list t) (chat/conversation:chats-for #f))))

(test "the line's button goes back too, and agents:open on a subagent goes to the same place"
  (let ([s (find (lambda (s) (string=? (agents:title s) "Work 1")) (agents:children (chat/conversation:agent-of t)))])
    (agents:open s)
    (test-user:settle)
    (check-equal? "*echo subagent: Work 1*" (buffers:name (views:buffer (chat-test:view))))
    (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
    (test-user:settle)
    (check (eq? b (views:buffer (chat-test:view))))))

(test "a row of one that cannot be shown opens to its task, last tools and output, which counts as opening it"
  (at-row! "Fix")
  (test-user:press! "RET")
  (test-user:settle)
  (check-equal? '("Task: Fix the build\n\nLast tools: read, bash\n\nIt could not fetch.")
    (map (lambda (e) (apply string-append (let join ([lines (map test-user:element-text (test-user:elements e "line"))])
                                            (if (null? lines) '() (cons (car lines) (if (null? (cdr lines)) '() (cons "\n" (join (cdr lines)))))))))
         (test-user:elements (car (test-user:elements (test-user:screen) "chat-subagents")) "chat-output")))
  (let ([s (find (lambda (s) (string=? (agents:title s) "Fix")) (agents:children (chat/conversation:agent-of t)))])
    (check-equal? #f (agents:unopened-failure? s)))
  ;; Closed, it goes: it was opened, and you have sent a message since.
  (at-row! "Fix")
  (test-user:press! "RET")
  (test-user:settle)
  (check-equal? '(("working" "Work 1")) (rows))
  (check-equal? '() (texts "chat-output")))

(define (watch! title)
  (agents:open (find (lambda (s) (string=? (agents:title s) title)) (agents:children (chat/conversation:agent-of t))))
  (test-user:settle)
  (views:buffer (chat-test:view)))

(chat-test/fake-talks:talk-items-set! child
  (list (vector 0 'user "Task of the child") (vector 1 'tool '((subject . "inner") (output . "inner output")))))

(define (buffer-text* buffer) (buffers:text-between (buffers:document buffer) 0 (document:length (buffers:document buffer))))

(test "a subagent's chat refuses what is typed anywhere in it, and C-c C-o unfolds it as it does its agent's"
  (let ([view-buffer (watch! "Work 1")])
    (check-equal? '() (texts "chat-output"))
    (test-user:press! "C-c C-o")
    (test-user:settle)
    (check-equal? '("inner output") (texts "chat-output"))
    (let ([before (buffer-text* view-buffer)])
      ;; The end of the line that leads back.
      (views:set-point! (chat-test:view) (- (document:length (buffers:document view-buffer)) 2))
      (check (pair? (chat-test:reports-during (lambda () (test-user:press! "x")))))
      (check-equal? before (buffer-text* view-buffer)))
    (test-user:press! "q")
    (test-user:settle)
    (buffers:kill! view-buffer)
    (test-user:settle)))

(test "hiding the chat after q from a subagent's does not show the subagent's in its place"
  (let ([view-buffer (watch! "Work 1")])
    (test-user:press! "q")
    (test-user:settle)
    (chat-test:run! chat:toggle)
    (test-user:settle)
    (check-equal? #f (exists (lambda (v) (memq (views:buffer v) (list b view-buffer))) (layout:views)))
    (chat-test:run! chat:toggle)
    (test-user:settle)
    (check (eq? b (views:buffer (chat-test:view))))
    (buffers:kill! view-buffer)
    (test-user:settle)))

(test "a subagent that asks is opened in its agent's chat, on its question"
  (chat-test/fake-talks:ask! t "q1" "Allow rm?" 'buttons)
  (chat-test/fake-talks:subagents! t
    (lambda (question-for)
      (list (cons "w1" (agents:facts [title "Work 1"] [program "Sub"] [folder home] [activity (agents:activity working)]
                         [questions (list (question-for (car (chat-test/fake-talks:talk-questions t))))])))))
  (test-user:settle)
  (check (eq? b (watch! "Work 1")))
  (check-equal? "Allow rm?" (let ([at (views:point (chat-test:view))]) (buffers:text-between (buffers:document b) at (+ at 9))))
  (chat-test/fake-talks:talk-questions-set! t '())
  (chat-test/fake-talks:subagents! t (list (cons "w1" (working "Work 1"))))
  (chat/conversation:changed! t)
  (test-user:settle))

(test "C-c C-o unfolds the calls though the block of subagents is open"
  (let ([u (chat-test/fake-talks:start 'echo home)])
    (chat/conversation:show! u)
    (chat-test/fake-talks:add! u 'tool '((subject . "one") (output . "o1")))
    (chat-test/fake-talks:add! u 'tool '((subject . "two") (output . "o2")))
    (chat-test/fake-talks:subagents! u (list (cons "w" (working "Worker"))))
    (test-user:settle)
    (check-equal? '() (texts "chat-output"))
    (test-user:press! "C-c C-o")
    (test-user:settle)
    (check-equal? '("o1" "o2") (texts "chat-output"))
    (check-equal? 1 (length (rows)))
    (chat-test/fake-talks:end! u)
    (test-user:settle)
    (chat/conversation:show! t)
    (test-user:settle)))

(test "a chat whose subagent failed closes at once when its buffer is killed, from its row or by chat:stop, though the failure was never opened"
  (define asked '())
  (define (closes? close!)
    (let ([u (chat-test/fake-talks:start 'echo home)])
      (chat/conversation:show! u)
      (chat-test/fake-talks:subagents! u (list (cons "f" (ended "Fix" (agents:outcome failed) "No network"))))
      (test-user:settle)
      (let ([buffer (chat/conversation:buffer u)])
        (close! u)
        (test-user:settle)
        (not (buffers:live? buffer)))))
  (options:with ([ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f)])
    (check-equal? '(#t #t #t)
      (map closes?
        (list (lambda (u) (buffers:kill! (chat/conversation:buffer u)))
              (lambda (u) (agents:end (chat/conversation:agent-of u)))
              (lambda (u) (chat-test:run! chat:stop))))))
  (check-equal? '() asked)
  (chat/conversation:show! t)
  (test-user:settle))

(test "a chat whose agent goes takes its subagents' chats with it"
  (at-row! "Work 1")
  (test-user:press! "RET")
  (test-user:settle)
  (let ([view-buffer (views:buffer (chat-test:view))])
    (chat-test/fake-talks:end! t)
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (buffers:live? view-buffer))))))
