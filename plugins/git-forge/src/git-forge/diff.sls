#!tuna
(plugin (git-forge diff))
(import (git-forge failure) (git-forge model) (git))

(define (%prefix topic)
  (string-append "refs/forge/"
    (git-forge/model:host-name (git-forge/model:repository-host (git-forge/model:topic-repository topic)))
    "/" (number->string (git-forge/model:topic-number topic)) "/"))

(define (%have? git-repository commit) (and (git:resolve-commit git-repository commit) #t))

(define (%line bytes)
  (let ([lines (git:output-lines bytes)])
    (and (pair? lines) (car lines))))

(define (%fetch! git-repository remote refspecs)
  (git:run git-repository (append (list "fetch" "--no-tags" remote) refspecs)))

;; A ref for each head fetched keeps its commits after a force push: what was
;; read can still be compared, and a branch that holds one is known to hold
;; nothing of the user's.
(define (keep-head! git-repository topic commit)
  (git:run git-repository (list "update-ref" (string-append (%prefix topic) commit) commit)))

(define (kept-head? git-repository topic commit)
  (%have? git-repository (string-append (%prefix topic) commit)))

(define (range git-repository remote topic head-ref)
  "Fetches what the pull request TOPIC changes from REMOTE, its repository, and returns the range of its diff, MERGE-BASE..HEAD."
  (let* ([pull (git-forge/model:topic-pull topic)]
         [head (git-forge/model:pull-head-commit pull)]
         [recorded (git-forge/model:pull-base-commit pull)]
         [open? (eq? (git-forge/model:topic-state topic) 'open)]
         [prefix (%prefix topic)]
         [head-spec (string-append "+" head-ref ":" prefix "head")])
    (if open?
        (%fetch! git-repository remote
          (list head-spec (string-append "+refs/heads/" (git-forge/model:pull-base-branch pull) ":" prefix "base")))
        ;; A merged pull request's base branch has moved past it, or is gone.
        (let ([missing (append (if (%have? git-repository head) '() (list head-spec))
                               (if (%have? git-repository recorded) '() (list recorded)))])
          (unless (null? missing)
            (%fetch! git-repository remote missing))))
    ;; Force-pushed since it was read.
    (unless (%have? git-repository head)
      (%fetch! git-repository remote (list head)))
    (keep-head! git-repository topic head)
    (let ([base (%line (git:query git-repository
                         (list "merge-base" (if open? (string-append prefix "base") recorded) head)))])
      (unless base
        (git-forge/failure:fail 'checkout "The pull request shares no commit with its base branch"))
      (string-append base ".." head))))
