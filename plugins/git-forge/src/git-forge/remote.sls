#!tuna
(plugin (git-forge remote))
(import (git-forge failure) (git-forge model) (git) (forges))

(define (%strip s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (char-whitespace? (string-ref s (fx- end 1))))
        (loop (fx- end 1))
        (substring s 0 end))))

(define (url git-repository remote)
  "Returns the address of REMOTE as git would use it."
  (%strip (utf8->string (git:query git-repository (list "remote" "get-url" remote)))))

(define (%last-slash s)
  (let loop ([i (fx- (string-length s) 1)])
    (cond
      [(fx< i 0) #f]
      [(char=? (string-ref s i) #\/) i]
      [else (loop (fx- i 1))])))

(define (parse address)
  "Returns the repository at ADDRESS, a remote's URL, or #f when it is on no known forge."
  (let* ([remote (forges:parse-remote address)]
         [forge (and remote (forges:forge-for remote))])
    (and forge
         (let* ([path (forges:remote-path remote)]
                [slash (%last-slash path)]
                [name (forges:remote-host remote)])
           (and slash
                (git-forge/model:make-repository
                  (git-forge/model:make-host (forges:forge-kind forge)
                    ;; GitHub's SSH over port 443, an address of the same host.
                    (if (string=? name "ssh.github.com") "github.com" name))
                  (substring path 0 slash)
                  (substring path (fx+ slash 1) (string-length path))))))))

(define (same? a b)
  "Returns whether the repositories A and B are one."
  (and (string-ci=? (git-forge/model:host-name (git-forge/model:repository-host a))
                    (git-forge/model:host-name (git-forge/model:repository-host b)))
       (string-ci=? (git-forge/model:repository-full-name a) (git-forge/model:repository-full-name b))))

;; gh's order: the repository a fork was made from before the fork.
(define (%ordered git-repository)
  (let ([names (git:remotes git-repository)])
    (let ([preferred (filter (lambda (n) (member n names)) '("upstream" "github" "origin"))])
      (append preferred (filter (lambda (n) (not (member n preferred))) names)))))

(define (%remote-repositories git-repository)
  (fold-right (lambda (name rest)
                (let ([r (parse (url git-repository name))])
                  (if r (cons (cons name r) rest) rest)))
    '()
    (%ordered git-repository)))

;; `gh repo set-default` records its choice as remote.NAME.gh-resolved, "base"
;; or "OWNER/NAME".
(define (%chosen git-repository remotes)
  (exists (lambda (entry)
            (let ([value (git:config git-repository (string-append "remote." (car entry) ".gh-resolved"))])
              (cond
                [(not value) #f]
                [(string=? value "base") (cdr entry)]
                [(%last-slash value)
                 => (lambda (slash)
                      (git-forge/model:make-repository (git-forge/model:repository-host (cdr entry))
                        (substring value 0 slash) (substring value (fx+ slash 1) (string-length value))))]
                [else #f])))
    remotes))

(define (base git-repository)
  "Returns the repository a pull request from GIT-REPOSITORY would go to."
  (let ([remotes (%remote-repositories git-repository)])
    (when (null? remotes)
      (git-forge/failure:fail 'unsupported
        "No remote of this repository is on a forge Tuna knows; see forges:forges"))
    (or (%chosen git-repository remotes) (cdar remotes))))

(define (named git-repository repository)
  "Returns the name of the remote of GIT-REPOSITORY that is REPOSITORY, or #f."
  (cond
    [(find (lambda (entry) (same? (cdr entry) repository)) (%remote-repositories git-repository)) => car]
    [else #f]))

(define (%find-last-ci s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i (fx- n m)])
      (cond
        [(fx< i 0) #f]
        [(string-ci=? part (substring s i (fx+ i m))) i]
        [else (loop (fx- i 1))]))))

;; Keeping what comes before the path keeps the protocol, the user, the port
;; and an SSH alias the user reaches the host by.
(define (sibling-url git-repository remote repository)
  "Returns the address of REPOSITORY, on the host of REMOTE, written as REMOTE's is."
  (let* ([address (url git-repository remote)]
         [own (git-forge/model:repository-full-name (parse address))]
         [at (%find-last-ci address own)])
    (unless at
      (git-forge/failure:fail 'checkout (string-append "Cannot tell how to reach a fork from " address)))
    (string-append (substring address 0 at) (git-forge/model:repository-full-name repository)
                   (substring address (fx+ at (string-length own)) (string-length address)))))
