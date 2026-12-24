#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (sidebar) (ask) (buffers) (views) (layout) (git) (git-mode) (git-commit) (git-changes) (git-status-test) (git-test repositories)
        (git-changes-test))

(define write! git-changes-test:write!)
(define git! git-changes-test:git!)
(define path git-changes-test:path)
(define press! git-changes-test:press!)
(define text git-changes-test:box-text)
(define step git-changes-test:step)
(define message! git-changes-test:write-message!)

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer))

(define (refresh!) (git-changes:refresh) (git-changes-test:settle!))

(define (show! name)
  (git-changes-test:visit! (string-append name "/a.txt"))
  (git-changes-test:show!)
  (git-changes-test:go-to-box!)
  (refresh!))

(define (click!) (git-changes-test:click-in-box! "git-changes-commit") (git-changes-test:settle!))

(define (remote-subject name) (car (git-changes-test:log-lines (string-append name ".git") "--format=%s" "main")))

(define (commit-elsewhere! name)
  (let ([clone (string-append name "-elsewhere")])
    (git! "" "clone" "-q" (path (string-append name ".git")) clone)
    (git-changes-test:commit! clone "b.txt")
    (git! clone "push" "-q")
    (git! name "fetch" "-q")))

(test "after the last commit the button pushes it, and says how many there are; then it has nothing to do"
  (git-changes-test:init-with-remote! "shop" "a.txt" "b.txt")
  (git-changes-test:commit! "shop" "b.txt")
  (git-changes-test:edit! "shop/a.txt")
  (git! "shop" "add" "a.txt")
  (show! "shop")
  (message! "Second")
  (press! "C-c C-c")
  (check-equal? '("Push 2" #f "main is 2 commits ahead of origin/main  C-c C-c") (list (step) (git-changes-test:greyed?) (git-changes-test:step-why)))
  (let ([selected (layout:selected-view)])
    (click!)
    (check-equal? '("Second" "Commit" #t) (list (remote-subject "shop") (step) (git-changes-test:greyed?)))
    (check (eq? selected (layout:selected-view)))))

(test "C-c C-c pushes as the button does, and a text in the box stays for the next commit"
  (git-changes-test:commit! "shop" "b.txt")
  (refresh!)
  (message! "For later")
  (press! "C-c C-c")
  (check-equal? '("b.txt" "For later" "Commit") (list (remote-subject "shop") (text) (step)))
  (press! "C-c C-k")
  (git-changes-test:go-to-box!))

(test "behind the remote it pulls before it pushes"
  (commit-elsewhere! "shop")
  (git-changes-test:commit! "shop" "a.txt")
  (refresh!)
  (check-equal? "Pull 1" (step))
  (git! "shop" "reset" "-q" "--hard" "HEAD~1")
  (refresh!)
  (click!)
  (check-equal? '("b.txt" "Commit") (list (car (git-changes-test:log-lines "shop" "--format=%s")) (step))))

(test "a branch the remote lacks is published, its remote branch asked for; without a remote there is nothing to do"
  (git! "shop" "checkout" "-q" "--no-track" "-b" "tidy")
  (refresh!)
  (check-equal? '("Publish tidy" "tidy has no remote branch  C-c C-c") (list (step) (git-changes-test:step-why)))
  (git-status-test:answer! "origin/tidy")
  (click!)
  (check-equal? '("Commit" #t) (list (step) (git-changes-test:greyed?)))
  (check (git-status-test:contains? (git-status-test:git-out "shop" "rev-parse" "--abbrev-ref" "tidy@{upstream}") "origin/tidy"))
  (git-changes-test:init! "alone" "a.txt")
  (show! "alone")
  (check-equal? '("Commit" #t) (list (step) (git-changes-test:greyed?))))

(test "a branch behind and with changes commits, and offers the pull once there are none"
  (git! "shop" "checkout" "-q" "main")
  (git! "shop" "reset" "-q" "--hard" "HEAD~1")
  (git-changes-test:edit! "shop/a.txt")
  (show! "shop")
  (check-equal? "Commit all" (step))
  (git! "shop" "checkout" "-q" "a.txt")
  (refresh!)
  (check-equal? "Pull 1" (step)))

;; Runs the command ssh would run there, once the password is right.
(define (guard-remote! name)
  (write! "asking-ssh" "#!/bin/sh\nanswer=$(\"$SSH_ASKPASS\" \"ada@example.org's password: \") || exit 255\n[ \"$answer\" = s3cret ] || { echo 'Permission denied' >&2; exit 255; }\nfor c; do :; done\nexec sh -c \"$c\"\n")
  (git-test/repositories:run! "" "chmod" "+x" (path "asking-ssh"))
  (git! name "config" "ssh.variant" "simple")
  (git! name "config" "core.sshCommand" (path "asking-ssh"))
  (git! name "remote" "set-url" "--push" "origin" (string-append "ada@example.org:" (path (string-append name ".git")))))

(define (answering-password answer thunk)
  (let ([asked '()] [before (ask:password-reader)])
    (options:set! ask:password-reader (lambda (question) (set! asked (cons question asked)) answer))
    (thunk)
    (options:set! ask:password-reader before)
    asked))

(test "a push to a remote that asks for a password asks the user; a wrong one is told as every Git error is, and the button still pushes"
  (git-changes-test:init-with-remote! "guarded" "a.txt")
  (git-changes-test:commit! "guarded" "a.txt")
  (guard-remote! "guarded")
  (show! "guarded")
  (git-status-test:take-said!)
  (check-equal? '("ada@example.org's password: ") (answering-password "wrong" click!))
  (check (exists (lambda (said) (git-status-test:contains? said "Git error")) (git-status-test:take-said!)))
  (check-equal? '("Push 1" "base") (list (step) (remote-subject "guarded")))
  (check-equal? 1 (length (answering-password "s3cret" click!)))
  (check-equal? '("Commit" "a.txt") (list (step) (remote-subject "guarded"))))

(test "a push the remote refuses leaves the button as it was"
  (git-changes-test:init-with-remote! "refused" "a.txt")
  (git-changes-test:commit! "refused" "a.txt")
  (write! "refused.git/hooks/pre-receive" "#!/bin/sh\necho closed; exit 1\n")
  (git-test/repositories:run! "" "chmod" "+x" (path "refused.git/hooks/pre-receive"))
  (show! "refused")
  (click!)
  (check-equal? '("Push 1" "base" ()) (list (step) (remote-subject "refused") (git-changes-test:failure))))
