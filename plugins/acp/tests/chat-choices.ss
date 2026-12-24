#!tuna
(import (tuna) (test) (test-user) (test-runner) (transient-test) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake)
        (chat-test) (chat-test picking) (acp-test chat) (buffers) (views) (layout))

(define home (getenv "HOME"))

(define s (acp-test/chat:shown home))

(define (last-params method)
  (let ([found (acp-test/chat:requests s method)])
    (and (pair? found) (cdr (assoc "params" (car (last-pair found)))))))

(define (param method key) (let ([p (last-params method)]) (and p (cdr (assoc key p)))))

(define (group name) (assoc name (cdr (transient-test:menu))))

(test "the menu has the agent's model and mode with what is in use, a key for the next mode, its events log and its commands"
  (test-user:press! "C-c C-p")
  (check-equal? '(("Settings" ("m" "Model (Default)") ("M" "Mode (Manual)")) ("Agent" ("a" "Next mode") ("e" "Events log"))
                  ("More" ("/" "Command (2)") ("," "Any setting")))
    (map group '("Settings" "Agent" "More")))
  (test-user:press! "a")
  (test-runner:wait-until (lambda () (equal? '("M" "Mode (Plan)") (caddr (group "Settings")))))
  (check-equal? "plan" (acp/client:mode-id (acp/client:session-mode s)))
  (test-user:press! "e")
  (check (exists (lambda (v) (equal? "*Fake events*" (buffers:name (views:buffer v)))) (layout:views)))
  (layout:reset-layout)
  (chat/conversation:show! s))

(test "the model's choices are the agent's, with their descriptions; the one read is set, and the status shows it"
  (test-user:press! "C-c C-m")
  (check-equal? '(("Default") ("Haiku 5.5" (shadow . "Fastest"))) (chat-test/picking:rows))
  (chat-test/picking:pick! "hai")
  (test-runner:wait-until (lambda () (equal? "Fake · Haiku 5.5 · Plan · idle" (acp-test/chat:status))))
  (check-equal? '("model" "haiku") (list (param "session/set_config_option" "configId") (param "session/set_config_option" "value"))))

(test "the settings are the agent's configuration options and its modes, which it tells twice"
  (test-user:press! "C-c C-s")
  (check-equal? '(("Model" (shadow . "Haiku 5.5")) ("Mode" (shadow . "Plan"))) (chat-test/picking:rows))
  (test-user:press! "C-n RET")
  (check-equal? '(("Plan" (shadow . "Plan first")) ("Manual" (shadow . "Always ask")) ("Auto")) (chat-test/picking:rows))
  (chat-test/picking:pick! "Auto")
  (test-runner:wait-until (lambda () (equal? "auto" (acp/client:mode-id (acp/client:session-mode s)))))
  (check-equal? "auto" (param "session/set_mode" "modeId")))

(test "a session that offers no choice yet refuses to read one"
  (acp-test/chat:define-agent! 'slow "Slow" '("ACP_FAKE_START_GATE" . "picked"))
  (let ([slow (acp/client:start 'slow home)])
    (chat/conversation:show! slow)
    (check-equal? '("Slow offers no model") (chat-test:press! "C-c C-m"))
    (check-equal? '("Slow has no settings") (chat-test:press! "C-c C-s"))
    (check-equal? '("Slow offers no mode") (chat-test:press! "C-c C-a"))
    (acp-test/fake:open-gate! "picked")
    (acp-test:idle slow)
    (acp/client:close! slow)
    (chat/conversation:show! s)))
