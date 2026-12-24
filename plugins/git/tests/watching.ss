#!tuna
(import (tuna) (test) (test-runner) (options) (file-watch) (git) (git-test repositories))

(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)
(define (path name) (git-test/repositories:path name))

(options:set! file-watch:delay 0.05)

(define file-watches '())
(advice-add! file-watch:watch! (lambda (next folder handler) (let ([w (next folder handler)]) (set! file-watches (cons w file-watches)) w)))

(define calls '())
(define last-time #f)
(define (note! parts time) (set! calls (cons (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) parts) calls)) (set! last-time time))
(define (take!) (let ([taken (reverse calls)]) (set! calls '()) taken))

;; What a command changes may come in more than one burst.
(define (heard thunk . expected)
  (set! calls '())
  (thunk)
  (test-runner:wait-until (lambda () (for-all (lambda (part) (exists (lambda (parts) (memq part parts)) calls)) expected)))
  (quiet!)
  (let ([found (take!)])
    (filter (lambda (part) (exists (lambda (parts) (memq part parts)) found)) (list (git:repository-part head) (git:repository-part index)))))

;; A change known to be heard comes after everything before it.
(define marks 0)
(define (quiet!)
  (let ([marked #f] [w #f])
    (set! marks (+ marks 1))
    (set! w (file-watch:watch! (path "marks") (lambda (entry kind) (set! marked #t))))
    (write! (format "marks/~a" marks) "")
    (test-runner:wait-until (lambda () (and marked (not (exists (lambda (t) (memq (task-state t) '(queued woken))) (live-tasks))))))
    (file-watch:unwatch! w)))

(define (unheard thunk) (thunk) (quiet!) (take!))

(write! "marks/0" "")
(git-test/repositories:sample! "r")
(define repo (git:find-repository (path "r")))
(define w (git:watch! repo note!))

(define-syntax check-heard
  (syntax-rules () [(_ (part ...) body ...) (check-equal? '(part ...) (heard (lambda () body ...) 'part ...))]))

(test "a stage and an unstage are the index's change, and a commit both, in one call"
  (check-heard (index) (git! "r" "add" "a.py"))
  (check-heard (index) (git! "r" "reset" "-q" "--" "a.py"))
  (set! calls '())
  (git! "r" "commit" "-qam" "more")
  (test-runner:wait-until (lambda () (pair? calls)))
  (quiet!)
  (check-equal? '((head index)) (take!)))

(test "the time given is no earlier than the change, and no later than the call"
  ;; The disk's clock may run some milliseconds behind.
  (let ([before (subtract-duration (current-time 'time-utc) (make-time 'time-duration 100000000 0))])
    (check-heard (head) (git! "r" "branch" "timed"))
    (check (time<=? before last-time))
    (check (time<=? last-time (current-time 'time-utc)))
    (git! "r" "branch" "-D" "timed" "-q")
    (quiet!)))

(test "a branch or a tag made, moved, renamed and deleted is a change of the head, in a folder made for it and one made again too"
  (check-heard (head) (git! "r" "branch" "topic"))
  (check-heard (head) (git! "r" "branch" "-f" "topic" "HEAD~1"))
  (check-heard (head) (git! "r" "branch" "-m" "topic" "feature/x"))
  (check-heard (head) (git! "r" "branch" "-f" "feature/x" "HEAD"))
  (check-heard (head) (git! "r" "branch" "feature/deep/y"))
  (check-heard (head) (git! "r" "branch" "-f" "feature/deep/y" "HEAD~1"))
  (check-heard (head) (git! "r" "branch" "-q" "-D" "feature/deep/y" "feature/x"))
  (check-heard (head) (git! "r" "branch" "feature/z"))
  (check-heard (head) (git! "r" "branch" "-f" "feature/z" "HEAD~1"))
  (check-heard (head) (git! "r" "tag" "v1"))
  (check-heard (head) (git! "r" "tag" "-d" "v1")))

(test "packed refs are followed as loose ones, their branches moved and deleted"
  (check-heard (head) (git! "r" "pack-refs" "--all"))
  (check-heard (head) (git! "r" "branch" "-q" "-D" "feature/z"))
  (check-heard (head) (git! "r" "tag" "v2")))

(test "a checkout, a detached one and a fetch of a remote's commits and of a new remote's are changes of the head"
  (git! "r" "stash" "-q")
  (quiet!)
  (check-heard (head index) (git! "r" "checkout" "-q" "-b" "same"))
  (check-heard (head index) (git! "r" "checkout" "-q" "--detach"))
  (git! "r" "checkout" "-q" "main")
  (quiet!)
  (git! "" "clone" "-q" "origin-r.git" "other")
  (write! "other/more.txt" "more\n")
  (git! "other" "add" "more.txt")
  (git! "other" "commit" "-qm" "theirs")
  (git! "other" "push" "-q")
  (check-heard (head) (git! "r" "fetch" "-q"))
  (git! "r" "remote" "add" "second" "../other")
  (check-heard (head) (git! "r" "fetch" "-q" "second"))
  (check-heard (head) (git! "other" "checkout" "-q" "-b" "theirs") (git! "r" "fetch" "-q" "second")))

(define (fails! folder . arguments)
  (git-test/repositories:run! folder "sh" "-c" (string-append (fold-left (lambda (s a) (string-append s " " a)) "git" arguments) " >/dev/null 2>&1; test $? != 0")))

(test "a merge, a cherry-pick, a revert and a rebase that stop are heard as they start and as they end"
  (git! "" "init" "-q" "-b" "main" "c")
  (for-each
    (lambda (branch text)
      (git! "c" "checkout" "-q" "-B" branch)
      (write! "c/f.txt" text)
      (git! "c" "add" "f.txt")
      (git! "c" "commit" "-qm" branch))
    '("main" "one") '("base\n" "one\n"))
  (git! "c" "checkout" "-q" "main")
  (write! "c/f.txt" "two\n")
  (git! "c" "commit" "-qam" "two")
  (git! "c" "config" "user.name" "Tuna")
  (git! "c" "config" "user.email" "tuna@example.org")
  (let ([v (git:watch! (git:find-repository (path "c")) note!)])
    (for-each
      (lambda (start end)
        (check-heard (head index) (apply fails! "c" start))
        (check-heard (head index) (apply git! "c" end)))
      '(("merge" "one") ("cherry-pick" "one") ("revert" "HEAD~1") ("rebase" "one"))
      '(("merge" "--abort") ("cherry-pick" "--abort") ("revert" "--abort") ("rebase" "--abort")))
    (git:unwatch! v)))

(test "a lock, an object, a message and a file of the working tree call nobody"
  (check-equal? '()
    (unheard
      (lambda ()
        (for-each (lambda (name) (write! (string-append "r/.git/" name) ""))
                  '("index.lock" "HEAD.lock" "refs/heads/main.lock" "packed-refs.lock" "COMMIT_EDITMSG" "ORIG_HEAD"))
        (write! "r/plain.txt" "plain\n")
        (git! "r" "hash-object" "-w" "plain.txt"))))
  (for-each (lambda (name) (delete-file (path (string-append "r/.git/" name)))) '("index.lock" "HEAD.lock" "refs/heads/main.lock" "packed-refs.lock"))
  (quiet!)
  (take!))

(test "the todo list of a rebase that has stopped, written in the folder the rebase made, calls nobody, and its end is heard"
  (let ([v (git:watch! (git:find-repository (path "c")) note!)])
    (check-heard (head index) (fails! "c" "rebase" "one"))
    (check (file-exists? (path "c/.git/rebase-merge")))
    (check-equal? '() (unheard (lambda () (write! "c/.git/rebase-merge/git-rebase-todo" "noop\n"))))
    (check-heard (head index) (git! "c" "rebase" "--abort"))
    (git:unwatch! v)))

(test "a linked worktree hears its own index and HEAD, not the main one's, and the refs both share"
  (git! "r" "worktree" "add" "-q" "-b" "linked" (path "linked"))
  (quiet!)
  (let* ([mine '()] [v (git:watch! (git:find-repository (path "linked")) (lambda (parts time) (set! mine (append parts mine))))])
    (define (linked-hears thunk) (set! mine '()) (thunk) (quiet!) mine)
    (write! "linked/new.txt" "new\n")
    (check-equal? '(index) (linked-hears (lambda () (git! "linked" "add" "new.txt"))))
    (check (memq 'head (linked-hears (lambda () (git! "linked" "commit" "-qm" "linked")))))
    (check (memq 'head (linked-hears (lambda () (git! "linked" "checkout" "-q" "--detach")))))
    (write! "r/other.txt" "other\n")
    (check-equal? '() (linked-hears (lambda () (git! "r" "add" "other.txt"))))
    (check-equal? '(head) (linked-hears (lambda () (git! "r" "branch" "shared/x"))))
    (check-equal? '(head) (linked-hears (lambda () (git! "r" "branch" "-f" "shared/x" "HEAD~1"))))
    (check-equal? '(head) (linked-hears (lambda () (git! "r" "pack-refs" "--all"))))
    (git:unwatch! v)))

(test "the refs of a repository in git's reftable format are followed"
  (when (guard (c [#t #f]) (git! "" "init" "-q" "-b" "main" "--ref-format=reftable" "t") #t)
    (git! "t" "commit" "-q" "--allow-empty" "-m" "first")
    (let ([v (git:watch! (git:find-repository (path "t")) note!)])
      (check-heard (head) (git! "t" "branch" "topic"))
      (check-heard (head index) (git! "t" "checkout" "-q" "topic"))
      (git:unwatch! v))))

(test "however many watch a repository it has one set of file watches, which the last to end takes with it; each is told, and one ended is told no more"
  (let* ([before (length file-watches)] [told '()]
         [others (map (lambda (n) (git:watch! (git:find-repository (path "r")) (lambda (parts time) (set! told (cons n told))))) '(1 2))])
    (check-equal? before (length file-watches))
    (git:unwatch! (car others))
    (check-heard (head) (git! "r" "branch" "many"))
    (check-equal? '(2) told)
    (git:unwatch! w)
    (git:unwatch! w)
    (set! told '())
    (check-equal? '() (unheard (lambda () (git! "r" "branch" "-D" "-q" "many"))))
    (check-equal? '(2) told)
    (git:unwatch! (cadr others))
    (check-equal? '() (filter file-watch:active? file-watches))))

(test "a handler that raises is reported and the next is called; where the system refuses file watches nothing is called or raised"
  (let* ([broken (git:watch! repo (lambda (parts time) (error 'broken "broken")))] [fine (git:watch! repo note!)])
    (check-equal? '("broken") (map condition-message (test-runner:reports-during (lambda () (check-heard (head) (git! "r" "branch" "again"))))))
    (git:unwatch! broken)
    (git:unwatch! fine))
  (let ([refuse (lambda (next folder handler) (next (path "nowhere/at/all") handler))])
    (advice-add! file-watch:watch! refuse)
    (let ([refused (git:watch! repo note!)])
      (advice-remove! file-watch:watch! refuse)
      (check-equal? '() (unheard (lambda () (git! "r" "branch" "unheard"))))
      (git:unwatch! refused))))

(test "a repository, a procedure and a watch are asked for"
  (check-raises (test-runner:raised-with 'git:watch! "not a repository") (git:watch! "r" note!))
  (check-raises (test-runner:raised-with 'git:watch! "not a procedure") (git:watch! repo 7))
  (check-raises (test-runner:raised-with 'git:unwatch! "not a watch") (git:unwatch! 7)))
