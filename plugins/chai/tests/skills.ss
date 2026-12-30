#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat source) (chat conversation) (chat slash) (chat-test))

(chai-test:write-file! (chai-test:home ".agents/skills/notes/SKILL.md")
  "---\nname: notes\ndescription: Write the notes.\n---\nHeadings first.\n")
(chai-test:write-file! (chai-test:home ".agents/prompts/review.md")
  "---\ndescription: Read the change.\nargument-hint: <path>\n---\nRead $1 as a reviewer.\n")
(chai-test:write-file! (chai-test:home ".agents/prompts/model.md") "Say which model you are.\n")
(chai-test:serve!)

(define s (chai-test:started))

(test "/skill: completes before the chat has a session, and the chat shows what was typed, not the skill's text"
  (chai-test:waiting-for (lambda () (pair? (chai/client:slash-commands s))))
  (test-user:type! "/skill:n")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:prompt) "/skill:notes")))
  (chai-test:ask-and-wait! s " now")
  (check-equal? '("/skill:notes now") (map chai/records:message-text (filter chai/records:message? (chai/records:log-items (chai/client:session-log s)))))
  (check (chai-test:contains? (car (chai-test:texts "chat-user-message")) "/skill:notes now"))
  (check (not (chai-test:contains? (car (chai-test:texts "chat-user-message")) "Headings first")))
  (check (chai-test:contains? (chai-test:shown s) "Headings first")))

(define (%agent-commands)
  (map (lambda (command) (cons (chat/source:slash-command-name command) (chat/source:slash-command-description command)))
    (chat/source:agent-commands (chat/source:entry-of s) s)))

(test "a prompt completes beside the skills, with its hint and description, and the chat shows what was typed"
  (check-equal? '("skill:notes" . "Write the notes.") (assoc "skill:notes" (%agent-commands)))
  (check-equal? '("review" . "<path> — Read the change.") (assoc "review" (%agent-commands)))
  (test-user:type! "/rev")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:prompt) "/review")))
  (chai-test:ask-and-wait! s " notes.md")
  (check (chai-test:contains? (car (reverse (chai-test:texts "chat-user-message"))) "/review notes.md"))
  (check (not (chai-test:contains? (car (reverse (chai-test:texts "chat-user-message"))) "as a reviewer")))
  (check (chai-test:contains? (chai-test:shown s) "Read notes.md as a reviewer.")))

(test "a prompt with the name of a command of the chat's leaves the command its name"
  (check (not (assoc "model" (%agent-commands))))
  (check (chat/slash:command-in (chat/source:entry-of s) s "/model")))
