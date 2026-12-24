#!tuna
(import (tuna) (test) (test-runner) (tables) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(test "a session has the agent's modes, configuration options with choices, and commands"
  (check-equal? '(("default" "Manual" "Always ask") ("plan" "Plan" "Plan first") ("auto" "Auto" #f))
    (map (lambda (m) (list (acp/client:mode-id m) (acp/client:mode-name m) (acp/client:mode-description m))) (acp/client:session-modes s)))
  (check-equal? "default" (acp/client:mode-id (acp/client:session-mode s)))
  (check-equal? '(("model" "Model" "default") ("mode" "Mode" "default"))
    (map (lambda (o) (list (acp/client:config-option-id o) (acp/client:config-option-name o) (acp/client:config-option-value o)))
         (acp/client:session-config-options s)))
  (check-equal? '(("default" "Default" #f) ("haiku" "Haiku 5.5" "Fastest"))
    (map (lambda (c) (list (acp/client:config-choice-value c) (acp/client:config-choice-name c) (acp/client:config-choice-description c)))
         (acp/client:config-option-choices (acp/client:session-model s))))
  (test-runner:wait-until (lambda () (pair? (acp/client:session-commands s))))
  (check-equal? '(("compact" "Compact the session") ("review" "Review the changes"))
    (map (lambda (c) (list (acp/client:slash-command-name c) (acp/client:slash-command-description c))) (acp/client:session-commands s)))
  (check (acp/client:session-takes-prompts? s))
  (check (acp/client:session-steers? s)))

(test "a session's folder is as files:expanded-path gives it, so it is the same folder after a restart"
  (let ([s (acp-test:started (string-append (getenv "HOME") "/./gone/../"))])
    (check-equal? (string-append (getenv "HOME") "/") (acp/client:session-directory s))
    (acp/client:close! s)))

(test "acp/client:agent-title gives an agent's title by its name"
  (check-equal? "Fake" (acp/client:agent-title 'fake))
  (check-equal? "Claude" (acp/client:agent-title acp/client:claude))
  (check-raises assertion-violation? (acp/client:agent-title 'nobody)))

(test "acp/client:agent-command gives an agent's command by its name"
  (check-equal? '("claude-agent-acp") (acp/client:agent-command acp/client:claude))
  (check-equal? (acp-test/fake:command) (acp/client:agent-command 'fake))
  (check-raises assertion-violation? (acp/client:agent-command 'nobody)))

(test "acp/client:config-option-choice gives the choice an option is set to"
  (let ([model (acp/client:session-model s)])
    (check-equal? "Default" (acp/client:config-choice-name (acp/client:config-option-choice model)))
    (acp/client:set-config-option! s model "haiku")
    (check-equal? "Haiku 5.5" (acp/client:config-choice-name (acp/client:config-option-choice (acp/client:session-model s))))
    (acp/client:set-config-option! s (acp/client:session-model s) "default")
    (check-raises assertion-violation? (acp/client:config-option-choice "model"))))

(test "acp/client:config-option-value-name gives the name of the choice in effect, else the value the agent gave"
  (check-equal? "Default" (acp/client:config-option-value-name (acp/client:session-model s)))
  (mkdir (string-append (getenv "HOME") "/opus"))
  (tables:set! acp/client:agents 'opus (acp/client:agent "Opus" (acp-test/fake:command) [config-options '(("model" . "opus"))]))
  (let ([opus (acp/client:start 'opus (string-append (getenv "HOME") "/opus"))])
    (acp-test:idle opus)
    (check-equal? '("opus" #f "opus")
      (let ([model (acp/client:session-model opus)])
        (list (acp/client:config-option-value model) (acp/client:config-option-choice model) (acp/client:config-option-value-name model))))
    (acp/client:close! opus))
  (check-raises assertion-violation? (acp/client:config-option-value-name "model")))

(test "the agent's plan, usage, title and mode reach the session"
  (acp-test:turn! s "(plan (\"Read\" \"completed\") (\"Edit\" \"in_progress\")) (usage 25284 1000000 0.41) (title \"Notes\") (mode \"plan\")")
  (check-equal? '(("Read" completed) ("Edit" in-progress))
    (map (lambda (e) (list (acp/client:plan-entry-text e) (acp/client:plan-entry-status e))) (acp/client:session-plan s)))
  (let ([u (acp/client:session-usage s)])
    (check-equal? '(25284 1000000 0.41) (list (acp/client:usage-used u) (acp/client:usage-size u) (acp/client:usage-cost u))))
  (check-equal? "Notes" (acp/client:session-title s))
  (check-equal? "plan" (acp/client:mode-id (acp/client:session-mode s))))

(test "acp/client:set-mode! sets the mode; acp/client:saved-sessions lists the folder's sessions"
  (acp/client:set-mode! s (caddr (acp/client:session-modes s)))
  (check-equal? "auto" (acp/client:mode-id (acp/client:session-mode s)))
  (let ([saved (acp/client:saved-sessions 'fake (getenv "HOME"))])
    (check-equal? (list (list (acp/client:session-id s) "Notes")) (map (lambda (v) (list (acp/client:saved-session-id v) (acp/client:saved-session-title v))) saved))
    (check (time? (acp/client:saved-session-updated (car saved))))))

(test "a text sent while a turn runs goes to the agent at once and waits in the queue until the prompt before it is answered, then shows as your message"
  (acp/client:send! s "(say \"m1\" \"First\") (gate \"queued\")")
  (test-runner:wait-until (lambda () (member '(reply "First") (acp-test:transcript s))))
  (acp/client:send! s "(say \"m2\" \"Second\")")
  (check-equal? '(("(say \"m2\" \"Second\")") ()) (call-with-values (lambda () (acp/client:session-queue s)) list))
  (acp-test/fake:open-gate! "queued")
  (acp-test:idle s)
  (check-equal? '((reply "First") (user "(say \"m2\" \"Second\")") (reply "Second")) (list-tail (acp-test:transcript s) 2))
  (check-equal? '(() ()) (call-with-values (lambda () (acp/client:session-queue s)) list)))

(test "acp/client:send-now! steers a running turn, and with none running sends the text as a prompt"
  (acp/client:send! s "(say \"m3\" \"Long\") (gate \"steered\") (say \"m3\" \" never\")")
  (test-runner:wait-until (lambda () (member '(reply "Long") (acp-test:transcript s))))
  (acp/client:send-now! s "(say \"m4\" \"Steered\")")
  (acp-test:idle s)
  (check-equal? '((reply "Long") (user "(say \"m4\" \"Steered\")") (reply "Steered")) (list-tail (acp-test:transcript s) 6))
  (acp/client:send-now! s "(say \"m5\" \"Idle\")")
  (acp-test:idle s)
  (check-equal? '((user "(say \"m5\" \"Idle\")") (reply "Idle")) (list-tail (acp-test:transcript s) 9)))

(test "acp/client:fork! starts a session holding a copy of the conversation, on the same agent"
  (let ([copy (acp/client:fork! s)])
    (check (not (equal? (acp/client:session-id s) (acp/client:session-id copy))))
    (check-equal? (acp-test:transcript s) (acp-test:transcript copy))
    (check-equal? 'idle (acp/client:session-activity copy))
    (check-equal? (acp-test:agent-pid s) (acp-test:agent-pid copy))))

(test "acp/client:send-now! refuses while the session starts"
  (let ([starting (acp/client:start 'fake (getenv "HOME"))])
    (check-equal? 'starting (acp/client:session-activity starting))
    (check-equal? '(refused "Fake is starting")
      (guard (c [(acp/client:refused? c) (list 'refused (condition-message c))]) (acp/client:send-now! starting "now")))))

(test "acp/client:session-working? holds while a turn runs"
  (check-equal? #f (acp/client:session-working? s))
  (acp/client:send! s "(gate \"working\")")
  (check-equal? #t (acp/client:session-working? s))
  (acp-test/fake:open-gate! "working")
  (acp-test:idle s)
  (check-equal? #f (acp/client:session-working? s)))
