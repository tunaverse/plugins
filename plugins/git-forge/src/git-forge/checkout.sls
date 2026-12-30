#!tuna
(plugin (git-forge checkout))
(import (git-forge failure) (git-forge model) (git-forge remote) (git))

;; As `gh pr checkout`, with nothing forced: a branch only ever moves forward,
;; no remote's configuration changes, and what Git refuses stays refused.

(define (%fail . parts) (git-forge/failure:fail 'checkout (apply string-append parts)))

(define (%branch-config git-repository)
  (let-values ([(status out) (git:try-query git-repository '("config" "-z" "--get-regexp" "^branch\\."))])
    (let ([table (make-hashtable string-hash string=?)]
          [text (utf8->string out)])
      (let loop ([i 0] [start 0])
        (cond
          [(fx= i (string-length text)) table]
          [(char=? (string-ref text i) #\nul)
           (let* ([entry (substring text start i)]
                  [newline (let find ([j 0]) (cond [(fx= j (string-length entry)) #f]
                                                   [(char=? (string-ref entry j) #\newline) j]
                                                   [else (find (fx+ j 1))]))])
             (when newline
               (hashtable-set! table (substring entry 0 newline) (substring entry (fx+ newline 1) (string-length entry)))))
           (loop (fx+ i 1) (fx+ i 1))]
          [else (loop (fx+ i 1) start)])))))

(define (%branches git-repository)
  (git:output-lines (git:query git-repository '("for-each-ref" "--format=%(refname:lstrip=2)" "refs/heads"))))

(define (%commit git-repository revision) (git:resolve-commit git-repository revision))

(define (%branch-commit git-repository branch) (%commit git-repository (string-append "refs/heads/" branch)))

(define (%ancestor? git-repository a b) (git:merged? git-repository a b))

(define (%without-slash path)
  (if (and (fx> (string-length path) 1) (char=? (string-ref path (fx- (string-length path) 1)) #\/))
      (substring path 0 (fx- (string-length path) 1))
      path))

(define (%worktree-holding git-repository branch)
  (cond
    [(find (lambda (w) (equal? (git:worktree-branch w) branch)) (git:worktrees git-repository))
     => git:worktree-path]
    [else #f]))

;; What `branch.B.forgePull` holds, so asking again finds the branch.
(define (%identity topic)
  (let ([repository (git-forge/model:topic-repository topic)])
    (string-append (git-forge/model:host-name (git-forge/model:repository-host repository)) "/"
                   (git-forge/model:repository-full-name repository) "#"
                   (number->string (git-forge/model:topic-number topic)))))

(define (%main-branch? name default) (and (member name (list default "main" "master")) #t))

(define (%remote-repository git-repository setting)
  (and setting
       (git-forge/remote:parse
         (if (member setting (git:remotes git-repository))
             (git-forge/remote:url git-repository setting)
             setting))))

(define (%head-repository topic)
  (let ([full (git-forge/model:pull-head-repository (git-forge/model:topic-pull topic))])
    (and full
         (let loop ([i 0])
           (if (char=? (string-ref full i) #\/)
               (git-forge/model:make-repository
                 (git-forge/model:repository-host (git-forge/model:topic-repository topic))
                 (substring full 0 i) (substring full (fx+ i 1) (string-length full)))
               (loop (fx+ i 1)))))))

(define (%existing git-repository topic head-ref)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [head (git-forge/model:pull-head-branch pull)]
         [number (git-forge/model:topic-number topic)]
         [base (git-forge/model:topic-repository topic)]
         [theirs (%head-repository topic)]
         [config (%branch-config git-repository)]
         [setting (lambda (branch key) (hashtable-ref config (string-append "branch." branch "." key) #f))]
         [branches (%branches git-repository)]
         [identity (%identity topic)])
    (define (pulls-from? branch)
      (let ([merge (setting branch "merge")]
            [repository (%remote-repository git-repository (setting branch "remote"))])
        (and merge repository
             (or (and (string=? merge head-ref) (git-forge/remote:same? repository base))
                 (and theirs
                      (string=? merge (string-append "refs/heads/" head))
                      (git-forge/remote:same? repository theirs)
                      (not (%main-branch? branch (git-forge/model:pull-default-branch pull))))))))
    (or (find (lambda (b) (equal? (setting b "forgepull") identity)) branches)
        (find (lambda (b) (and (member b branches) (pulls-from? b)))
          (list head (string-append "pr-" (number->string number))))
        (find pulls-from? branches))))

(define (%new-name git-repository topic)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [head (git-forge/model:pull-head-branch pull)]
         [numbered (string-append "pr-" (number->string (git-forge/model:topic-number topic)))])
    (cond
      [(not (or (%main-branch? head (git-forge/model:pull-default-branch pull)) (%branch-commit git-repository head))) head]
      [(not (%branch-commit git-repository numbered)) numbered]
      [else (%fail "The branches " head " and " numbered " are both something else already")])))

;; P p takes a push remote's name to mean the branch's own name, which
;; would make that branch there; an address takes it to the merge ref. The
;; address is the fetch remote too, or a plain `git push` would be to
;; another repository and make the branch.
(define (%by-address address merge)
  (list (cons "remote" address) (cons "pushRemote" address) (cons "merge" merge)))

(define (%fetch git-repository base-remote topic head-ref branch)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [head (git-forge/model:pull-head-branch pull)]
         [base (git-forge/model:topic-repository topic)]
         [theirs (%head-repository topic)]
         ;; A closed pull request's branch is likely gone.
         [open? (eq? (git-forge/model:topic-state topic) 'open)]
         [their-remote (and open? theirs
                            (if (git-forge/remote:same? theirs base)
                                base-remote
                                (git-forge/remote:named git-repository theirs)))])
    (if their-remote
        (let ([tracking (string-append "refs/remotes/" their-remote "/" head)]
              [merge (string-append "refs/heads/" head)])
          (git:run git-repository
            (list "fetch" "--no-tags" their-remote (string-append "+refs/heads/" head ":" tracking)))
          (values (%commit git-repository tracking)
                  (if (string=? branch head)
                      (list (cons "remote" their-remote) (cons "merge" merge))
                      (%by-address (git-forge/remote:url git-repository their-remote) merge))))
        (let ([saved (string-append "refs/forge/" (git-forge/model:host-name (git-forge/model:repository-host base))
                                    "/" (number->string (git-forge/model:topic-number topic)) "/head")]
              [fork (and open? theirs (git-forge/model:pull-maintainer-can-modify? pull)
                         (git-forge/remote:sibling-url git-repository base-remote theirs))])
          (git:run git-repository (list "fetch" "--no-tags" base-remote (string-append "+" head-ref ":" saved)))
          (values (%commit git-repository saved)
                  (%by-address (or fork (git-forge/remote:url git-repository base-remote))
                    (if fork (string-append "refs/heads/" head) head-ref)))))))

(define (%set-up! git-repository branch settings topic)
  (for-each (lambda (entry)
              (git:set-config! git-repository (string-append "branch." branch "." (car entry)) (cdr entry)))
    (append settings (list (cons "forgePull" (%identity topic))))))

(define (%behind? git-repository branch target)
  (let ([old (%branch-commit git-repository branch)])
    (cond
      [(%ancestor? git-repository target old) #f]
      [(%ancestor? git-repository old target) #t]
      [else (%fail "The branch " branch " has commits the pull request does not; it is left as it is")])))

;; Without these, a setting of the user's could stash uncommitted work, and
;; Git would write over an ignored file.
(define (%forward! git-repository target)
  (git:run git-repository (list "merge" "--ff-only" "--no-autostash" "--no-overwrite-ignore" target)))

(define (%here git-repository branch existing target)
  (let ([current (git:head-branch git-repository)]
        [root (%without-slash (git:repository-root git-repository))])
    (cond
      [(not existing)
       (git:run git-repository (list "switch" "--no-overwrite-ignore" "--no-track" "-c" branch target))]
      [(equal? current branch)
       (when (%behind? git-repository branch target)
         (%forward! git-repository target))]
      [else
       (let ([behind? (%behind? git-repository branch target)]
             [elsewhere (%worktree-holding git-repository branch)]
             [before (%commit git-repository "HEAD")])
         (when elsewhere
           (%fail "The branch " branch " is checked out in " elsewhere))
         (git:run git-repository (list "switch" "--no-overwrite-ignore" branch))
         (when behind?
           ;; A forward step Git refuses must not leave the user moved.
           (guard (c [(git:failed-condition? c)
                      (git:run git-repository
                        (if current (list "switch" current) (list "switch" "--detach" before)))
                      (raise c)])
             (%forward! git-repository target))))])
    root))

(define (%in-worktree git-repository branch existing target folder)
  (cond
    [(not existing)
     ;; Git makes the branch before it looks at the folder.
     (guard (c [(git:failed-condition? c)
                (when (and (%branch-commit git-repository branch) (not (%worktree-holding git-repository branch)))
                  (git:run git-repository (list "update-ref" "-d" (string-append "refs/heads/" branch) target)))
                (raise c)])
       (git:run git-repository (list "worktree" "add" "--no-track" "-b" branch folder target)))
     (%without-slash folder)]
    [else
     (let ([behind? (%behind? git-repository branch target)]
           [held (%worktree-holding git-repository branch)])
       (unless held
         (git:run git-repository (list "worktree" "add" folder branch)))
       (when behind?
         (let ([there (git:find-repository (or held folder))])
           (unless there
             (%fail "The branch " branch " is checked out in " held ", which is not there"))
           (%forward! there target)))
       (%without-slash (or held folder)))]))

(define (branch-for git-repository topic head-ref)
  "The local branch a checkout of the pull request TOPIC, whose head is HEAD-REF, uses."
  (or (%existing git-repository topic head-ref) (%new-name git-repository topic)))

(define (checkout git-repository base-remote topic head-ref folder)
  "Checks out the pull request TOPIC, whose repository is BASE-REMOTE and whose head there is HEAD-REF: here when FOLDER is #f, else in a worktree at FOLDER. Returns the branch and its worktree's folder."
  (unless (git-forge/model:topic-pull topic)
    (%fail "An issue has nothing to check out"))
  (let* ([existing (%existing git-repository topic head-ref)]
         [branch (or existing (%new-name git-repository topic))])
    (let-values ([(target settings) (%fetch git-repository base-remote topic head-ref branch)])
      (let ([where (if folder
                        (%in-worktree git-repository branch existing target folder)
                        (%here git-repository branch existing target))])
        (unless existing
          (%set-up! git-repository branch settings topic))
        (values branch where)))))
