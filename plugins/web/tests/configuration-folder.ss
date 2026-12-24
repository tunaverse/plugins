#!tuna
(import (tuna) (test) (test-runner) (web) (processes))

(test "a style file init.ss names by a relative path is found beside init.ss where XDG_CONFIG_HOME puts it"
  (let* ([home (string-append (getenv "HOME") "/moved")] [settings (string-append home "/settings/tuna")])
    (test-runner:make-home! home "configuration-folder/init.ss")
    (mkdir (string-append home "/settings"))
    (rename-file (string-append home "/.config/tuna") settings)
    (call-with-output-file (string-append settings "/mine.css") (lambda (p) (put-string p "body { color: red }")))
    (let-values ([(status output errors)
                  (processes:run (car (command-line)) '() ""
                    (processes:options [directory home] [separate-stderr #t]
                      [environment (cons (cons "XDG_CONFIG_HOME" (string-append home "/settings"))
                                         (remp (lambda (e) (equal? (car e) "XDG_CONFIG_HOME")) (test-runner:home-environment home)))]))])
      (check-equal? '(0 "") (list status (utf8->string errors)))
      (check-equal? "body { color: red }" (call-with-input-file (string-append home "/served") get-string-all)))))
