#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test))

(chai-test:write-file! (chai-test:home ".agents/skills/notes/SKILL.md")
  "---\nname: notes\ndescription: Write the notes.\n---\nHeadings first.\n")
(chai-test:serve!)

(define s (chai-test:started))

(test "/skill: completes before the chat has a session, and the chat shows what was typed, not the skill's text"
  (chai-test:waiting-for (lambda () (pair? (chai/client:skills s))))
  (test-user:type! "/skill:n")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:prompt) "/skill:notes")))
  (chai-test:ask-and-wait! s " now")
  (check-equal? '("/skill:notes now") (map chai/records:message-text (filter chai/records:message? (chai/records:log-items (chai/client:session-log s)))))
  (check (chai-test:contains? (car (chai-test:texts "chat-user-message")) "/skill:notes now"))
  (check (not (chai-test:contains? (car (chai-test:texts "chat-user-message")) "Headings first")))
  (check (chai-test:contains? (chai-test:shown s) "Headings first")))
