#!tuna
(import (tuna) (test) (test-runner) (processes))
;; The file this one runs imports them, so a system that does not load them
;; skips this file too.
(import (program-requests) (treesit))

(define (under name) (string-append (getenv "HOME") "/" name))

(test "with a home folder that cannot be written and the XDG folders elsewhere, plugins write in the XDG folders"
  (let ([home (under "read-only")] [data (under "data")] [cache (under "cache")])
    (test-runner:make-home! home)
    (mkdir data)
    (mkdir cache)
    (dynamic-wind
      (lambda () (chmod home #o555))
      (lambda ()
        (let-values ([(status output errors)
                      (processes:run (car (command-line))
                        (list (string-append "--test-file=" (path-parent (test-runner:plugins-folder)) "/tests/read-only-home/there.ss")) ""
                        (processes:options [directory home] [separate-stderr #t]
                          [environment (append (list (cons "XDG_CONFIG_HOME" (string-append home "/.config"))
                                                     (cons "XDG_DATA_HOME" data) (cons "XDG_CACHE_HOME" cache))
                                         (remp (lambda (v) (member (car v) '("XDG_CONFIG_HOME" "XDG_DATA_HOME" "XDG_CACHE_HOME")))
                                           (test-runner:home-environment home)))]))])
          (check-equal? "" (utf8->string errors))
          (check-equal? 0 status)))
      (lambda () (chmod home #o755)))))
