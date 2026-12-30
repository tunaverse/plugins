#!tuna
(plugin (git-forge auth))
(import (git-forge failure) (forges) (tables) (processes) (options))

(options:define-option gh-program "gh" string? "The GitHub CLI, asked for the token of a host it is signed in to.")

;; Tokens stay in memory and go nowhere but the header of a request.
(define %tokens (make-hashtable string-hash string=?))

(define (%login-command host)
  (if (string=? host "github.com") "gh auth login" (string-append "gh auth login --hostname " host)))

(define (%ends-with? s suffix)
  (let ([n (string-length s)] [m (string-length suffix)])
    (and (fx> n m) (string=? suffix (substring s (fx- n m) n)))))

(define (%gh options . arguments)
  (guard (c [(and (serious-condition? c) (not (cancelled? c)))
             (git-forge/failure:fail 'no-gh
               "Cannot sign in: the GitHub CLI, gh, does not run; install it and run gh auth login")])
    (processes:run (gh-program) arguments #f options)))

(define (%configured? host)
  (exists (lambda (entry) (exists (lambda (h) (string-ci=? h host)) (forges:forge-hosts (cdr entry))))
    (tables:entries forges:forges)))

;; The variables that hold a token for GitHub Enterprise make gh answer for
;; any host at all, so they are unset for this question and gh answers from
;; what it has stored. For a subdomain of github.com or of localhost it would
;; answer with the token of that domain.
(define (%stored? host)
  (and (not (%ends-with? host ".github.com")) (not (%ends-with? host ".localhost"))
       (guard (c [(git-forge/failure:failure? c) #f])
         (let-values ([(status out err)
                       (%gh (processes:options [separate-stderr #t]
                              [environment '(("GH_ENTERPRISE_TOKEN" . #f) ("GITHUB_ENTERPRISE_TOKEN" . #f))])
                         "auth" "token" "--hostname" host)])
           (eqv? status 0)))))

(define %trusted (make-hashtable string-hash string=?))

(define (trusted? host)
  "Returns whether HOST may be asked for pull requests and sent a token: github.com, a tenant of ghe.com, a host of forges:forges, GH_HOST, or one gh is signed in to by that name."
  (or (string=? host "github.com")
      (%ends-with? host ".ghe.com")
      (%configured? host)
      (equal? host (getenv "GH_HOST"))
      (hashtable-ref %trusted host #f)
      (and (%stored? host)
           (begin (hashtable-set! %trusted host #t) #t))))

(define (%strip s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (char-whitespace? (string-ref s (fx- end 1))))
        (loop (fx- end 1))
        (substring s 0 end))))

(define (token host)
  "Returns the token gh holds for HOST, running gh when none is kept."
  (unless (string? host)
    (assertion-violation 'git-forge/auth:token "not a string" host))
  (unless (trusted? host)
    (git-forge/failure:fail 'unsupported
      (string-append "Tuna sends no token to " host ": gh is not signed in to it, and forges:forges does not name it")))
  (or (hashtable-ref %tokens host #f)
      (let-values ([(status out err)
                    (%gh (processes:options [separate-stderr #t]) "auth" "token" "--hostname" host)])
        (let ([token (and (eqv? status 0) (%strip (utf8->string out)))])
          (unless (and token (fx> (string-length token) 0))
            (git-forge/failure:fail 'signed-out (string-append "Not signed in to " host "; sign in with: " (%login-command host))))
          (hashtable-set! %tokens host token)
          token))))

(define (forget-token! host)
  "Forgets the token kept for HOST, so the next request asks gh again."
  (hashtable-delete! %tokens host)
  (hashtable-delete! %trusted host))
