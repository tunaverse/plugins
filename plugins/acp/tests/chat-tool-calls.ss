#!tuna
(import (tuna) (test) (test-user) (test-runner) (tables) (buffers) (document) (views) (layout) (layout-split) (files) (undo) (echo-area)
        (chat) (chat conversation) (chat drawing) (acp client) (acp) (acp drawing) (acp-test) (acp-test fake) (chat-test) (acp-test chat))

(define home (getenv "HOME"))

(define notes (string-append home "/notes.txt"))

(define (write-file! text) (call-with-output-file notes (lambda (p) (put-string p text)) 'replace))

(write-file! "apple\nbanana\ncherry\n")

(define file-buffer (files:visit notes))

(define s (acp-test/chat:shown home))

(define (text b) (chat-test:text b))

(define (idle)
  (acp-test:idle s)
  (test-user:settle))

(define (edit-script id old new gate)
  (format "(edit ~s \"Edit notes.txt\" ~s 2 ~s ~s) (gate ~s) (write ~s ~s) (done ~s) (say ~s \"Edited\")"
          id notes old new gate notes (string-append "apple\n" new "\ncherry\n") id (string-append "after-" id)))

(define (send! text)
  (acp-test/chat:to-prompt! s)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (tool-call-shown id)
  (test-runner:wait-until (lambda () (exists (lambda (i) (and (acp/client:tool-call? i) (equal? id (acp/client:tool-call-id i)))) (acp/client:session-transcript s))))
  (test-user:settle))

(test "a tool call shows folded: its title, + and - line counts for an edit, and its state; while it runs, the last line of its output"
  (send! (edit-script "e1" "banana" "berry" "edit"))
  (tool-call-shown "e1")
  (check-equal? '("Edit notes.txt · +1 -1 · pending") (acp-test/chat:texts "chat-tool-call"))
  (check-equal? '("pending") (map (lambda (e) (test-user:element-attribute e "data-state")) (acp-test/chat:elements "chat-tool-call")))
  (check-equal? '(#f) (acp-test/chat:opens "chat-tool-call"))
  (acp-test/fake:open-gate! "edit")
  (idle)
  (send! "(tool \"r1\" \"Run tests\" \"execute\") (running \"r1\") (output \"r1\" \"line one\\nline two\") (gate \"run\") (done \"r1\")")
  (test-runner:wait-until
    (lambda () (exists (lambda (i) (and (acp/client:tool-call? i) (equal? "r1" (acp/client:tool-call-id i)) (pair? (acp/client:tool-call-content i))))
                       (acp/client:session-transcript s))))
  (test-user:settle)
  (check-equal? "Run tests · runningline two" (car (reverse (acp-test/chat:texts "chat-tool-call"))))
  (check-equal? "Fake · Default · Manual · running Execute" (acp-test/chat:status))
  (acp-test/fake:open-gate! "run")
  (idle)
  (check-equal? "Run tests" (car (reverse (acp-test/chat:texts "chat-tool-call")))))

(test "TAB on a tool call unfolds its input, its output and each diff's removed and added lines"
  (acp-test/chat:at-last! s "Edit notes.txt")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? #t (car (acp-test/chat:opens "chat-tool-call")))
  (check-equal? (list (format "{\"file_path\":~s}" notes)) (map test-user:element-text (test-user:elements (car (acp-test/chat:elements "chat-tool-call")) "chat-output")))
  (check-equal? '("banana") (acp-test/chat:texts "chat-removed"))
  (check-equal? '("berry") (acp-test/chat:texts "chat-added"))
  (acp-test/chat:at-last! s "Run tests")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("line one" "line two")
    (map test-user:element-text (test-user:elements (car (test-user:elements (cadr (acp-test/chat:elements "chat-tool-call")) "chat-output")) "line"))))

(test "an edit the agent reports done reverts an unmodified buffer visiting the file, as one undoable edit"
  (check-equal? "apple\nberry\ncherry\n" (text file-buffer))
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-/")
  (check-equal? "apple\nbanana\ncherry\n" (text file-buffer))
  (files:revert-from-file file-buffer)
  (chat/conversation:show! s))

(test "RET on a tool call with a location opens its file in another view at the location's line, the chat kept"
  (acp-test/chat:at-last! s "Edit notes.txt")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (eq? file-buffer (views:buffer (chat-test:view)))))
  (check-equal? 2 (document:line (buffers:document file-buffer) (views:point (chat-test:view))))
  (check (memq (chat/conversation:buffer s) (map views:buffer (layout:views))))
  (layout:reset-layout)
  (chat/conversation:show! s))

(test "an edit of a file whose buffer has unsaved changes leaves the buffer, with a notice naming the agent"
  (buffers:insert! file-buffer 1 "x")
  (send! (edit-script "e2" "berry" "blueberry" "edit2"))
  (tool-call-shown "e2")
  (acp-test/fake:open-gate! "edit2")
  (idle)
  (test-runner:wait-until
    (lambda () (member '("warning" "notes.txt has unsaved changes, so Fake's edit of its file is not shown in it") (acp-test/chat:notices))))
  (check-equal? "xapple\nberry\ncherry\n" (text file-buffer)))

(test "a session opened again takes the edits in its history as done long ago: it reverts no buffer"
  (files:revert-from-file file-buffer)
  (write-file! "changed on disk\n")
  (let ([id (acp/client:session-id s)])
    (acp/client:close! s)
    (let ([loaded (acp/client:start 'fake home id)])
      (acp-test:idle loaded)
      (chat/conversation:show! loaded)
      (test-user:settle)
      (check-equal? 3 (length (acp-test/chat:texts "chat-tool-call")))
      (check-equal? "apple\nblueberry\ncherry\n" (text file-buffer))
      (set! s loaded))))

(test "the agent's plan shows above the prompt, below the queue, each update replacing it; it folds as the conversation's blocks do, to its first entry not done and a count"
  (send! "(plan (\"Read\" \"completed\") (\"Edit\" \"in_progress\") (\"Test\" \"pending\")) (gate \"plan\")")
  (test-runner:wait-until (lambda () (pair? (acp/client:session-plan s))))
  (test-user:settle)
  (check-equal? '("Plan · 1 of 3 done✓ Read→ Edit○ Test") (acp-test/chat:texts "acp-plan"))
  (check-equal? '("completed" "in-progress" "pending")
    (map (lambda (e) (test-user:element-attribute e "data-status")) (acp-test/chat:elements "acp-plan-entry")))
  (let ([b (chat/conversation:buffer s)])
    (check (< (chat-test:position-of b "Edit notes.txt" 0) (chat-test:position-of b "Plan · " 0) (chat/conversation:prompt-start s))))
  (check (tables:ref chat/drawing:block-kinds acp/drawing:plan #f))
  (test-user:press! "C-c C-o")
  (check-equal? '(("Plan · 1 of 3 done→ Edit") (#f #f #f)) (list (acp-test/chat:texts "acp-plan") (acp-test/chat:opens "chat-tool-call")))
  (test-user:press! "C-c C-o")
  (check-equal? '(#t #t #t) (acp-test/chat:opens "chat-tool-call"))
  (check-equal? '("Plan · 1 of 3 done✓ Read→ Edit○ Test") (acp-test/chat:texts "acp-plan"))
  (acp-test/chat:at! s "Plan · ")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("Plan · 1 of 3 done→ Edit") (acp-test/chat:texts "acp-plan"))
  (acp-test/fake:open-gate! "plan")
  (idle)
  (send! "(plan (\"Read\" \"completed\") (\"Edit\" \"completed\") (\"Test\" \"completed\"))")
  (idle)
  (check-equal? '("Plan · 3 of 3 done") (acp-test/chat:texts "acp-plan"))
  (acp-test/chat:at! s "Plan · ")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("Plan · 3 of 3 done✓ Read✓ Edit✓ Test") (acp-test/chat:texts "acp-plan")))
