#!tuna
(import (tuna) (test) (test-user) (test-runner) (git) (git-mode) (git-sequence) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define git! git-sequence-test:git!)

(define fails! git-sequence-test:fails!)

(define (resolve! text)
  (git-test/repositories:write-file! "repo/f.txt" text)
  (git-test/repositories:write-file! "repo/g.txt" "resolved\n")
  (git! "add" "f.txt" "g.txt"))

(define ended '())

(define (continue! message)
  (set! ended '())
  (let ([started (git-sequence:continue-with-message! repo message (lambda (c) (set! ended (cons (list (git:command-exit c) (list-head (git:command-arguments c) 2)) ended))))])
    (when started
      (test-runner:wait-until (lambda () (pair? ended))))
    (git-status-test:settle!)
    ended))

(define (refusal) (guard (c [(error? c) (condition-message c)]) (continue! "Message")))

(define (fresh!) (git-sequence-test:reset-to! repo "start"))

(git! "tag" "start")

(test "git-sequence:continue-with-message! makes a merge with the message"
  (fails! "merge" "other")
  (resolve! "a\nboth\nc\n")
  (check-equal? '((0 ("commit" "--file=-"))) (continue! "Both sides\n\n# kept"))
  (check-equal? '("Both sides" #f) (list (git-sequence-test:subject "HEAD") (git:sequence-state repo)))
  (fresh!))

(test "it gives a rebase the message once, and its on-end the end of the rebase"
  (git! "checkout" "-q" "-B" "moving" "other")
  (fails! "rebase" "main")
  (resolve! "a\nmoved\nc\n")
  (check-equal? 1 (length (continue! "Moved\n\n#1 stays")))
  (check-equal? "Moved\n\n#1 stays\n\n" (git-sequence-test:out "log" "-1" "--format=%B"))
  (check-equal? #f (git:sequence-state repo))
  (git! "checkout" "-q" "main")
  (git-sequence-test:refresh! repo))

(test "a rebase keeps the lines that start with the user's own comment character"
  (git! "config" "core.commentChar" ";")
  (git! "checkout" "-q" "-B" "moving" "other")
  (fails! "rebase" "main")
  (resolve! "a\nmoved\nc\n")
  (continue! "Topic\n\n; note\n# too")
  (check-equal? "Topic\n\n; note\n# too\n\n" (git-sequence-test:out "log" "-1" "--format=%B"))
  (git! "config" "--unset" "core.commentChar")
  (git! "checkout" "-q" "main")
  (git-sequence-test:refresh! repo))

(test "it commits a stopped pick and goes on with those left, asking for no message of theirs"
  (fails! "cherry-pick" "other" "clean")
  (check (git:sequence-state repo))
  (resolve! "a\npicked\nc\n")
  (check-equal? '((0 ("cherry-pick" "--continue"))) (continue! "Picked"))
  (check-equal? '("Clean" "Picked" #f) (list (git-sequence-test:subject "HEAD") (git-sequence-test:subject "HEAD~1") (git:sequence-state repo)))
  (fresh!))

(test "with conflicts, or with nothing under way, it raises"
  (fails! "cherry-pick" "other")
  (check-equal? "Cannot continue due to unresolved conflicts" (refusal))
  (fresh!)
  (check-equal? "No merge, rebase, cherry-pick or revert in progress" (refusal)))
