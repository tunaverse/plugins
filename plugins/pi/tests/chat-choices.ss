#!tuna
(import (tuna) (test) (test-user) (test-runner) (tables) (commands) (transient) (transient-test) (echo-area) (chat) (chat conversation) (chat-test)
        (chat-test picking) (pi client) (pi) (test-pi) (pi-test chat))

(define chat (pi-test/chat:shown-chat (getenv "HOME")))

(define f (pi-test/chat:fake chat))

(define ref pi-test/chat:ref)

(define (last-ref type key) (let ([r (test-pi:last-request f type)]) (and r (ref r key))))

(define (group name) (assoc name (cdr (transient-test:menu))))

(test-pi:answer! f "get_available_models"
  (lambda (r) '(("models" . #((("id" . "m1") ("name" . "One") ("provider" . "p") ("contextWindow" . 1000) ("reasoning" . #f))
                              (("id" . "fake-model") ("name" . "Fake Model") ("provider" . "fake") ("contextWindow" . 200000) ("reasoning" . #t)))))))

(test-pi:answer! f "set_model" (lambda (r) `(("id" . ,(ref r "modelId")) ("name" . ,(ref r "modelId")) ("provider" . ,(ref r "provider")))))

(test-pi:answer! f "get_available_thinking_levels" (lambda (r) '(("levels" . #("off" "low" "medium" "high")))))

(test "Pi's model, thinking level and own compaction are in the menu with what is in use, and its export"
  (test-user:press! "C-c C-p")
  (check-equal? '("Settings" ("m" "Model (Fake Model)") ("t" "Thinking level (medium)") ("a" "Pi's own compaction (on)")) (group "Settings"))
  (check-equal? '("Pi" ("e" "Export as HTML")) (group "Pi"))
  (test-user:press! "a")
  (test-runner:wait-until (lambda () (equal? '("a" "Pi's own compaction (off)") (cadddr (group "Settings")))))
  (check-equal? #f (last-ref "set_auto_compaction" "enabled"))
  (test-user:press! "C-g"))

(test "the models are Pi's, each as provider/id with its name and context window, the one in use first"
  (test-user:press! "C-c C-m")
  (check-equal? '(("fake/fake-model" (shadow . "Fake Model · 200k tokens")) ("p/m1" (shadow . "One · 1k tokens"))) (chat-test/picking:rows))
  (chat-test/picking:pick! "p/")
  (test-runner:wait-until (lambda () (equal? "m1" (last-ref "set_model" "modelId"))))
  (check-equal? "p" (last-ref "set_model" "provider")))

(test "/thinking reads the model's levels, the one in use first, or takes one"
  (test-user:type! "/thinking")
  (test-user:press! "RET")
  (check-equal? '("medium" "off" "low" "high") (chat-test/picking:texts))
  (test-user:press! "C-g")
  (test-user:type! "/thinking low")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? "low" (last-ref "set_thinking_level" "level")))))

(test "Pi's commands stand by kind: skills, prompt templates, extensions'"
  (test-pi:answer! f "get_commands"
    (lambda (r) '(("commands" . #((("name" . "review") ("description" . "Review the diff\nin detail") ("source" . "extension"))
                                  (("name" . "skill:tdd") ("description" . "Test first") ("source" . "skill"))
                                  (("name" . "fix-tests") ("description" . "Fix failing tests") ("source" . "prompt")))))))
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (test-runner:wait-until (lambda () (= 3 (length (pi/client:chat-commands chat)))))
  (test-user:press! "C-c C-p /")
  (check-equal? '(("skill:tdd" (shadow . "Test first")) ("fix-tests" (shadow . "Fix failing tests")) ("review" (shadow . "Review the diff")))
    (chat-test/picking:rows))
  (check-equal? '("Skills" "Prompt templates" "Extension commands") (chat-test/picking:titles))
  (chat-test/picking:pick! "fix")
  (test-user:type! "the parser")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? "/fix-tests the parser" (last-ref "prompt" "message")))))
