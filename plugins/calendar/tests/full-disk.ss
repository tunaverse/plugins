#!tuna
(import (tuna) (test) (test-runner) (processes) (calendar-test events))

;; A file system of one and a half megabytes, mounted over the calendar's
;; folder in a user namespace, is a disk that fills for real.
(define (namespaces?)
  (let-values ([(status output errors)
                (processes:run "sh" '("-c" "command -v unshare >/dev/null && unshare -rm true") #f)])
    (eqv? 0 status)))

(if (namespaces?)
    (test "a change on a full disk is refused and said, and loses nothing"
      (let ([home (string-append (getenv "HOME") "/full")])
        (test-runner:make-home! home)
        (let-values ([(status output errors)
                      (processes:run "unshare"
                        (list "-rm" "sh" "-c"
                          "mkdir -p \"$HOME/.local/share/tuna/calendar\" && mount -t tmpfs -o size=1536k tmpfs \"$HOME/.local/share/tuna/calendar\" && exec \"$0\" --test-file=\"$1\""
                          (car (command-line))
                          (string-append (path-parent (path-parent (path-parent (module-file '(calendar-test events))))) "/full/disk.ss"))
                        #f (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
          (check-equal? "" (utf8->string errors))
          (check-equal? 0 status))))
    (test-runner:skip-test "a change on a full disk is refused and said, and loses nothing" "no user namespaces"))
