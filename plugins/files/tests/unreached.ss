#!tuna
(import (tuna) (test) (test-runner) (processes) (saved) (files))

(define home (string-append (getenv "HOME") "/unreached"))

(define (start-with configuration)
  (test-runner:make-home! home configuration)
  (when (file-exists? (string-append home "/events")) (delete-file (string-append home "/events")))
  (let-values ([(status output errors)
                (processes:run (car (command-line)) '() ""
                  (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
    (check-equal? '(0 "") (list status (utf8->string errors)))
    (events)))

(define (events)
  (if (file-exists? (string-append home "/events"))
      (call-with-input-file (string-append home "/events")
        (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))
      '()))

(test "a file on a computer that is not reached at one start is opened at the next that reaches it"
  (test-runner:make-home! home)
  (call-with-output-file (string-append home "/a.txt") (lambda (p) (put-string p "a\n")))
  (check-equal? '("opened") (start-with "unreached/first.ss"))
  (check-equal? '("reported: no plugin reaches this computer") (start-with "unreached/second.ss"))
  (check-equal? '("reopened") (start-with "unreached/third.ss")))

;; The files open at the last exit, as files saves them.
(define visits-file (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(files) '%visits)))

(define (visited! . paths) (call-with-output-file visits-file (lambda (p) (write paths p)) 'replace))

(test "a file on a computer that never answers holds back no other's"
  (visited! "/away:x:/a.txt" "~/a.txt")
  (check-equal? '("opened here") (start-with "unreached/away.ss")))

(test "a file whose computer answered that it is a folder is not kept for the next start"
  (visited! (string-append "/test:self:" home "/.local"))
  (check-equal? '("reported: ~a is a folder") (start-with "unreached/folder.ss"))
  (check-equal? '() (call-with-input-file visits-file read)))
