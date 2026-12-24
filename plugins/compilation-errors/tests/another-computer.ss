#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-remote) (buffers) (views) (layout) (layout-split) (files) (processes) (runs) (compilation-errors) (compilation-errors-test))

(define (home-path name) (compilation-errors-test:home-path name))
(define (there name) (test-remote:there (home-path name)))

(mkdir (home-path "proj"))
(compilation-errors-test:write-file! "proj/a.c" "one\ntwo\nthree\n")
(compilation-errors-test:write-file! "in-home.c" "one\n")

(define (build! name folder)
  (let ([b (runs:start name (string-append "cat " (home-path "errors")) (processes:options [directory folder]) compilation-errors:mode)])
    (test-runner:wait-until (lambda () (runs:status b)))
    b))

;; The file that RET opens on the error at TEXT, or what it says.
(define (opened b text)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (views:set-point! v (compilation-errors-test:find-text b text))
    (let ([said (test-runner:reports-during (lambda () (guard (c [#t (report c)]) (views:with-view v (compilation-errors:goto-error)))))])
      (if (null? said)
          (let ([path (files:path (views:buffer (layout:selected-view)))])
            (layout:select! v)
            path)
          (condition-message (car said))))))

(compilation-errors-test:write-file! "errors"
  (format "a.c:2:1: error: relative\n~a:2:1: error: absolute\n/ssh:other:/x.c:2:1: error: evil\n~~/in-home.c:1:1: error: home\ngone.c:2:1: error: gone\n"
    (home-path "proj/a.c")))

(test "an error of a program there opens the file there, and never the one here that its name would name"
  (let ([b (build! "*there*" (there "proj"))])
    (check-equal? (there "proj/a.c") (opened b "a.c:2:1: error: relative"))
    (check-equal? (there "proj/a.c") (opened b "2:1: error: absolute"))
    (check-equal? "/test:self:/ssh:other:/x.c does not exist" (opened b "2:1: error: evil"))
    (check-equal? "No error here" (opened b "1:1: error: home"))
    (check-equal? (format "~a does not exist" (there "proj/gone.c")) (opened b "gone.c:2"))))

(test "an error of a program here opens the file here, and names no other computer"
  (let ([b (build! "*here*" (home-path "proj"))])
    (check-equal? (home-path "proj/a.c") (opened b "a.c:2:1: error: relative"))
    (check-equal? (home-path "proj/a.c") (opened b "2:1: error: absolute"))
    (check-equal? "/./ssh:other:/x.c does not exist" (opened b "2:1: error: evil"))
    (check-equal? (home-path "in-home.c") (opened b "1:1: error: home"))
    (check-equal? "~/proj/gone.c does not exist" (opened b "gone.c:2"))))
