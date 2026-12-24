(import (tuna) (test) (test-runner) (test-user) (buffers) (files) (native) (command-line-test))

(define client (test-user:client))

(command-line-test:write-file! "a.txt" "one\n")
(command-line-test:write-file! "+5" "five\n")
(command-line-test:write-file! "--eval=(set! evaluated #t)" "flag\n")
(mkdir (command-line-test:home-path "folder"))

(define evaluated #f)

(load-module! '(command-line))

(define reported
  (test-runner:reports-during
    (lambda ()
      (native:open-files client (map command-line-test:home-path '("a.txt" "folder" "+5" "--eval=(set! evaluated #t)")))
      (test-runner:wait-until (lambda () (command-line-test:showing? "--eval=(set! evaluated #t)"))))))

(test "files opened with the app are visited whatever their names, one that cannot be is reported, and the last is shown"
  (check-equal? '("+5" "--eval=(set! evaluated #t)" "a.txt") (list-sort string<? (map buffers:name (files:buffers))))
  (check-equal? #f evaluated)
  (check-equal? '("~a is a folder") (map condition-message reported)))
