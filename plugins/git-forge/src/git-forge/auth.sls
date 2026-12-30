#!tuna
(plugin (git-forge auth))
(import (git-forge failure) (processes) (options))

(options:define-option gh-program "gh" string? "The GitHub CLI, asked for the token of a host it is signed in to.")

;; Tokens stay in memory and go nowhere but the header of a request.
(define %tokens (make-hashtable string-hash string=?))

(define (%login-command host)
  (if (string=? host "github.com") "gh auth login" (string-append "gh auth login --hostname " host)))

(define (%strip s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (char-whitespace? (string-ref s (fx- end 1))))
        (loop (fx- end 1))
        (substring s 0 end))))

(define (token host)
  "Returns the token gh holds for HOST, running gh when none is kept."
  (unless (string? host)
    (assertion-violation 'git-forge/auth:token "not a string" host))
  (or (hashtable-ref %tokens host #f)
      (let-values ([(status out err)
                    (guard (c [(and (serious-condition? c) (not (cancelled? c)))
                               (git-forge/failure:fail 'no-gh
                                 "Cannot sign in: the GitHub CLI, gh, does not run; install it and run gh auth login")])
                      (processes:run (gh-program) (list "auth" "token" "--hostname" host) #f
                        (processes:options [separate-stderr #t])))])
        (let ([token (and (eqv? status 0) (%strip (utf8->string out)))])
          (unless (and token (fx> (string-length token) 0))
            (git-forge/failure:fail 'signed-out (string-append "Not signed in to " host "; sign in with: " (%login-command host))))
          (hashtable-set! %tokens host token)
          token))))

(define (forget-token! host)
  "Forgets the token kept for HOST, so the next request asks gh again."
  (hashtable-delete! %tokens host))
