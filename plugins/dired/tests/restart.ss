#!tuna
(import (tuna) (test) (test-runner) (saved))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (dired))

(define home (string-append (getenv "HOME") "/restarted"))

(define (passes file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

;; A link is deleted, not followed, which would delete what it points to.
(define (delete-tree! path)
  (if (file-directory? path #f)
      (begin (for-each (lambda (n) (delete-tree! (string-append path "/" n))) (directory-list path)) (delete-directory path))
      (delete-file path)))

(test "the open listings' folders are saved, so a restart lists them again; a killed one is not, and one gone since is left out, and a message names it"
  (passes "restart/first.ss")
  (delete-tree! (string-append home "/notes"))
  (passes "restart/second.ss"))

(test "another computer's folder listed long after the start is still in the window's history, where it was left"
  (passes "restart/late-first.ss")
  (passes "restart/late-second.ss"))

(test "a window waiting for another computer's folder that is gone shows another buffer"
  (passes "restart/gone-first.ss")
  (delete-tree! (string-append home "/far"))
  (passes "restart/gone-second.ss"))

(define folders-file (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(dired) '%folders)))

(test "a listing on a computer that does not answer is kept for the next start"
  (call-with-output-file folders-file (lambda (p) (write '("/away:x:/d/" "~/src/") p)) 'replace)
  (passes "restart/away.ss")
  (check-equal? '("/away:x:/d/" "~/src/") (list-sort string<? (call-with-input-file folders-file read))))

(test "a listing that could not be reopened, once opened by hand and killed, is not saved"
  (call-with-output-file folders-file (lambda (p) (write (list (string-append "/test:self:" home "/src/")) p)) 'replace)
  (passes "restart/refused.ss")
  (check-equal? '() (call-with-input-file folders-file read)))
