#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (minibuffer) (completion) (completion-test picking) (completion-test sessions) (completion-list) (denote)
        (denote notes) (denote-test commands))

(denote-test/commands:setup!)

(denote-test/commands:write! "20240101T000000--a__philosophy_travel.md" "a\n")
(denote-test/commands:write! "20240102T000000--b__travel.md" "b\n")
(options:set! denote/notes:known-keywords '("Poetry"))
(denote/notes:refresh!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(options:set! denote:prompts '(keywords))

(define (candidates)
  (let ([s (completion-test/picking:session)])
    (completion-test/sessions:wait-matches s)
    (map (lambda (m) (list (completion:text s m) (map cdr (completion:annotation s m))))
         (completion-test/sessions:matches s))))

(define (keywords)
  (let* ([b (denote-test/commands:current)]
         [name (path-last (files:path b))])
    (buffers:set-modified! b #f)
    (buffers:kill! b)
    (layout:switch-to-buffer (buffers:find "*start*"))
    (substring name 15 (string-length name))))

(define (ask!)
  (denote-test/commands:prompt-with "C-c n n")
  (check-equal? "Keywords: " (denote-test/commands:question)))

(test "the keyword prompt offers known keywords and those in names, each with how many notes have it, and nothing is selected"
  (ask!)
  (check-equal? '(("philosophy" ("1 note")) ("poetry" ("0 notes")) ("travel" ("2 notes"))) (candidates))
  (check-equal? #f (completion-test/picking:selected))
  (denote-test/commands:quit!))

(test "TAB completes the last keyword and keeps reading, chosen ones are not offered again, and RET takes the text as typed"
  (ask!)
  (denote-test/commands:type! "ph")
  (denote-test/commands:press! "TAB")
  (check-equal? "philosophy" (denote-test/commands:input))
  (denote-test/commands:type! ",")
  (check-equal? '("poetry" "travel") (map car (candidates)))
  (denote-test/commands:type! "tr")
  (denote-test/commands:press! "TAB")
  (denote-test/commands:finish! "RET" denote:new)
  (check-equal? "__philosophy_travel.md" (keywords)))

(test "C-n then RET takes a candidate; a keyword typed and matching nothing is taken as typed"
  (ask!)
  (denote-test/commands:type! "tr")
  (denote-test/commands:press! "C-n")
  (denote-test/commands:finish! "RET" denote:new)
  (check-equal? "__travel.md" (keywords))
  (ask!)
  (denote-test/commands:type! "tra, New Thing")
  (denote-test/commands:finish! "RET" denote:new)
  (check-equal? "__newthing_tra.md" (keywords)))

(test "with infer-keywords? off, only the known keywords are offered"
  (options:set! denote/notes:infer-keywords? #f)
  (ask!)
  (check-equal? '(("poetry" ("0 notes"))) (candidates))
  (denote-test/commands:quit!)
  (options:unset! denote/notes:infer-keywords?))
