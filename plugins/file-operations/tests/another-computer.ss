#!tuna
(import (tuna) (test) (test-runner) (test-remote) (options) (ask) (commands) (jobs) (files-test) (file-operations))

(files-test:folder! "~/d")
(files-test:write-text! "~/d/a.txt" "a\n")

(define here (files-test:expand "~/d/a.txt"))
(define there (test-remote:there here))
(define new-there (test-remote:there (files-test:expand "~/d/new")))

(define jobs 0)
(define (count next . arguments) (set! jobs (+ jobs 1)) (apply next arguments))
(advice-add! jobs:start count)
(advice-add! jobs:call count)

(define (refusal thunk) (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'done))

(define (refused path) (string-append "Not yet on another computer: " path))

(test "a file here is not moved, copied or linked to another computer, nor one there brought here"
  (for-each
    (lambda (operation)
      (check-equal? (refused new-there) (refusal (lambda () (operation (list here) new-there))))
      (check-equal? (refused there) (refusal (lambda () (operation (list there) (files-test:expand "~/d/new"))))))
    (list file-operations:rename file-operations:copy file-operations:make-symbolic-link))
  (for-each
    (lambda (operation)
      (check-equal? (refused new-there) (refusal (lambda () (operation here new-there))))
      (check-equal? (refused there) (refusal (lambda () (operation there (files-test:expand "~/d/new"))))))
    (list file-operations:rename-file file-operations:copy-file))
  (check-equal? (refused new-there) (refusal (lambda () (file-operations:rename-matching (list here) "^.*$" new-there #t))))
  (check-equal? (refused there) (refusal (lambda () (file-operations:rename-matching (list there) "a" "b" #f)))))

(test "no job looks for a file there on this computer before it is refused"
  (set! jobs 0)
  (check-equal? (refused there) (refusal (lambda () (file-operations:copy (list there) (files-test:expand "~/d/new")))))
  (check-equal? 0 jobs))

(test "no file or folder is made there"
  (check-equal? (refused new-there) (refusal (lambda () (file-operations:make-folder new-there))))
  (check-equal? (refused new-there) (refusal (lambda () (file-operations:make-file new-there)))))

(test "a file there given to rename or copy is refused before its target is asked for"
  (let ([asked '()])
    (options:set! ask:file-name-reader (lambda (question . rest) (set! asked (cons question asked)) there))
    (check-equal? (list (refused there) (refused there))
      (map condition-message
           (test-runner:reports-during (lambda () (for-each commands:run (list file-operations:rename-file file-operations:copy-file))))))
    (options:unset! ask:file-name-reader)
    (check-equal? '("Copy file: " "Rename file: ") asked)))
