#!tuna
(plugin (git-forge checkout))
(import (git-forge failure) (git-forge model) (git-forge remote) (git-forge diff) (git))

;; As `gh pr checkout`, with nothing forced: a branch leaves a commit of the
;; user's only forward, no remote's configuration changes, and what Git
;; refuses stays refused.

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

(define (%prefix? prefix s)
  (let ([n (string-length prefix)])
    (and (fx>= (string-length s) n) (string=? prefix (substring s 0 n)))))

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

;; Whether what is committed on the branch may be pushed back to the pull
;; request: not when it is closed, its repository is gone or bars edits, or
;; its head is a branch of the repository that no checkout should write.
(define (%pushable? topic)
  (let ([pull (git-forge/model:topic-pull topic)]
        [theirs (%head-repository topic)])
    (and (eq? (git-forge/model:topic-state topic) 'open)
         theirs
         (if (git-forge/remote:same? theirs (git-forge/model:topic-repository topic))
             (not (%main-branch? (git-forge/model:pull-head-branch pull) (git-forge/model:pull-default-branch pull)))
             (git-forge/model:pull-maintainer-can-modify? pull)))))

;; A branch of this name can be made beside those there are, and changes what
;; no other name means, now or after a fetch: Git reads a branch before a
;; remote's branch of the same words.
(define (%free-name? git-repository name)
  (let-values ([(status out) (git:try-query git-repository (list "rev-parse" "--verify" "--quiet" "--end-of-options" name))])
    (and (not (eqv? status 0))
         (not (exists (lambda (space) (%prefix? space name))
                (append '("refs/" "heads/" "remotes/" "tags/")
                        (map (lambda (remote) (string-append remote "/")) (git:remotes git-repository)))))
         (not (exists (lambda (branch)
                        (or (%prefix? (string-append name "/") branch) (%prefix? (string-append branch "/") name)))
                (%branches git-repository))))))

(define (%new-name git-repository topic)
  (let ([head (git-forge/model:pull-head-branch (git-forge/model:topic-pull topic))]
        [numbered (string-append "pr-" (number->string (git-forge/model:topic-number topic)))])
    (cond
      [(and (%pushable? topic)
            (not (%main-branch? head (git-forge/model:pull-default-branch (git-forge/model:topic-pull topic))))
            (%free-name? git-repository head))
       head]
      [(%free-name? git-repository numbered) numbered]
      [else (%fail "Neither " head " nor " numbered " is free as a branch's name here")])))

;; P p takes a push remote's name to mean the branch's own name, which
;; would make that branch there; an address takes it to the merge ref. The
;; address is the fetch remote too, or a plain `git push` would be to
;; another repository and make the branch.
(define (%by-address address merge)
  (list (cons "remote" address) (cons "pushRemote" address) (cons "merge" merge)))

;; No remote has this name and Git reads it as no address, so it refuses a
;; push there, under every push.default, in words that say why.
(define %no-push "pull-request-cannot-be-pushed")

(define (%fetch git-repository base-remote topic head-ref branch)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [head (git-forge/model:pull-head-branch pull)]
         [base (git-forge/model:topic-repository topic)]
         [theirs (%head-repository topic)]
         [pushable? (%pushable? topic)]
         [their-remote (and pushable?
                            (if (git-forge/remote:same? theirs base)
                                base-remote
                                (git-forge/remote:named git-repository theirs)))])
    (if their-remote
        (let ([tracking (string-append "refs/remotes/" their-remote "/" head)]
              [merge (string-append "refs/heads/" head)])
          (git:run git-repository
            (list "fetch" "--no-tags" their-remote (string-append "+refs/heads/" head ":" tracking)))
          (values (%commit git-repository tracking)
                  (cond
                    [(not (string=? branch head))
                     (%by-address (git-forge/remote:url git-repository their-remote) merge)]
                    [(git-forge/remote:same? theirs base)
                     (list (cons "remote" their-remote) (cons "merge" merge))]
                    ;; remote.pushDefault would send a fork's branch elsewhere.
                    [else
                     (list (cons "remote" their-remote) (cons "pushRemote" their-remote) (cons "merge" merge))])))
        (let ([saved (string-append "refs/forge/" (git-forge/model:host-name (git-forge/model:repository-host base))
                                    "/" (number->string (git-forge/model:topic-number topic)) "/head")])
          (git:run git-repository (list "fetch" "--no-tags" base-remote (string-append "+" head-ref ":" saved)))
          (values (%commit git-repository saved)
                  (if pushable?
                      (%by-address (git-forge/remote:sibling-url git-repository base-remote theirs)
                        (string-append "refs/heads/" head))
                      (list (cons "remote" base-remote) (cons "pushRemote" %no-push) (cons "merge" head-ref))))))))

(define (%set-up! git-repository branch settings topic)
  (for-each (lambda (entry)
              (git:set-config! git-repository (string-append "branch." branch "." (car entry)) (cdr entry)))
    (append settings (list (cons "forgePull" (%identity topic))))))

;; A branch at a head the forge gave before holds nothing of the user's, so it
;; may follow where the author wrote other commits in its place.
(define (%move git-repository topic branch target)
  (let ([old (%branch-commit git-repository branch)])
    (cond
      [(string=? old target) #f]
      [(%ancestor? git-repository old target) 'forward]
      [(git-forge/diff:kept-head? git-repository topic old) 'rewritten]
      [(%ancestor? git-repository target old) #f]
      [else (%fail "The branch " branch " has commits the pull request does not; it is left as it is")])))

;; With submodule.recurse set, these would write over uncommitted work in a
;; submodule.
(define (%tree! git-repository . arguments)
  (git:run git-repository (append '("-c" "submodule.recurse=false") arguments)))

;; Without these, a setting of the user's could stash uncommitted work, and
;; Git would write over an ignored file, as `git reset --keep` does.
(define (%move! git-repository branch move target)
  (case move
    [(forward) (%tree! git-repository "merge" "--ff-only" "--no-autostash" "--no-overwrite-ignore" target)]
    [(rewritten) (%tree! git-repository "switch" "--no-overwrite-ignore" "-C" branch target)]))

(define (%delete-branch! git-repository branch target)
  (git:run git-repository (list "update-ref" "-d" (string-append "refs/heads/" branch) target)))

(define (%here git-repository topic branch existing target)
  (let ([current (git:head-branch git-repository)]
        [root (%without-slash (git:repository-root git-repository))])
    (cond
      [(not existing)
       ;; A switch that makes the branch and then cannot has left the branch's
       ;; files in the index, so the branch is made first.
       (git:run git-repository (list "branch" "--no-track" branch target))
       (guard (c [(git:failed-condition? c)
                  (unless (equal? (git:head-branch git-repository) branch)
                    (%delete-branch! git-repository branch target))
                  (raise c)])
         (%tree! git-repository "switch" "--no-overwrite-ignore" branch))]
      [(equal? current branch)
       (cond [(%move git-repository topic branch target)
              => (lambda (move) (%move! git-repository branch move target))])]
      [else
       (let ([move (%move git-repository topic branch target)]
             [elsewhere (%worktree-holding git-repository branch)]
             [before (%commit git-repository "HEAD")])
         (when elsewhere
           (%fail "The branch " branch " is checked out in " elsewhere))
         (if (eq? move 'rewritten)
             (%move! git-repository branch move target)
             (begin
               (%tree! git-repository "switch" "--no-overwrite-ignore" branch)
               (when move
                 ;; A forward step Git refuses must not leave the user moved.
                 (guard (c [(git:failed-condition? c)
                            (if current
                                (%tree! git-repository "switch" current)
                                (%tree! git-repository "switch" "--detach" before))
                            (raise c)])
                   (%move! git-repository branch move target))))))])
    root))

(define (%in-worktree git-repository topic branch existing target folder)
  (cond
    [(not existing)
     ;; Git makes the branch before it looks at the folder.
     (guard (c [(git:failed-condition? c)
                (when (and (%branch-commit git-repository branch) (not (%worktree-holding git-repository branch)))
                  (%delete-branch! git-repository branch target))
                (raise c)])
       (%tree! git-repository "worktree" "add" "--no-track" "-b" branch folder target))
     (%without-slash folder)]
    [else
     (let ([move (%move git-repository topic branch target)]
           [held (%worktree-holding git-repository branch)])
       (when (and held (not (file-directory? held)))
         (%fail "The branch " branch " is checked out in " held ", which is not there"))
       (unless held
         (%tree! git-repository "worktree" "add" folder branch))
       (when move
         (%move! (git:find-repository (or held folder)) branch move target))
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
      (git-forge/diff:keep-head! git-repository topic target)
      (let ([where (if folder
                        (%in-worktree git-repository topic branch existing target folder)
                        (%here git-repository topic branch existing target))])
        (unless existing
          (%set-up! git-repository branch settings topic))
        (values branch where)))))
