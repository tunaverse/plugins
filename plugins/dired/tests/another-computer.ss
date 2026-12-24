#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (test-remote) (options) (ask) (commands) (echo-area) (buffers) (views) (layout) (files) (files attributes)
        (dired) (dired-test))

(define (there name) (test-remote:there (dired-test:home-path name)))

(for-each (lambda (name) (dired-test:touch! name "x\n")) '("d/b.txt" "d/a.txt" "d/sub/deep.txt" "d/sub/full/x"))
(dired-test:touch! "d/long.txt" "12345\n")
(dired-test:symlink! "d/sub" "link")

(define d (dired:visit (there "d")))
(define d/ (string-append (there "d") "/"))
(define sub/ (string-append (there "d/sub") "/"))

(define (shown-buffer) (views:buffer (dired-test:view)))
(define (names b) (map dired-test:entry-name (dired:entries b)))

(layout:switch-to-buffer d)

(test "a folder there is listed with its attributes under its path there, once, however it is named"
  (check-equal? (list d/ d/ '("a.txt" "b.txt" "long.txt" "sub")) (list (dired:folder d) (buffers:name d) (names d)))
  (check-equal? (list (there "d/a.txt") (file-type file) 2)
    (let* ([e (car (dired:entries d))] [a (dired:entry-attributes e)]) (list (dired:entry-path e) (file-attributes-type a) (file-attributes-size a))))
  (check-compare eq? d (dired:visit d/))
  (check-compare eq? (dired:visit (there "d/sub")) (dired:visit (there "link")))
  (check-equal? #f (eq? d (dired:visit (dired-test:home-path "d")))))

(test "RET opens a folder and a file there, ^ goes up with point on the folder left and stays at the top of that computer, and C-x C-j lists a file's folder"
  (dired-test:goto! "sub")
  (dired-test:press-until-shown! "RET" sub/)
  (check-equal? '("deep.txt" "full") (names (shown-buffer)))
  (dired-test:press-until-shown! "^" d/)
  (check-equal? "sub" (dired-test:point-name))
  (dired-test:goto! "a.txt")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (files:path (shown-buffer))))
  (check-equal? (there "d/a.txt") (files:path (shown-buffer)))
  (dired-test:press-until-shown! "C-x C-j" d/)
  (check-equal? "a.txt" (dired-test:point-name))
  (let ([top (dired:visit (test-remote:there "/"))])
    (layout:switch-to-buffer top)
    (dired:up top)
    (check-compare eq? top (shown-buffer))))

(test "the header's links are the folders of that computer, from its top"
  (layout:switch-to-buffer d)
  (test-user:settle)
  (check-equal? "/test:self:/" (car (dired-test:drawn-texts "ui-link")))
  (dired-test:click-link! "d")
  (test-user:settle)
  (check-equal? d/ (buffers:name (shown-buffer))))

(test "s sorts and g reads again there, keeping marks"
  (layout:switch-to-buffer d)
  (dired-test:goto! "b.txt")
  (test-user:press! "m")
  (dired-test:touch! "d/new.txt" "")
  (check (buffers:with-buffer d ((buffers:stale-function) d)))
  (dired-test:press-until-listed! "g")
  (check-equal? '("  ." "  .." "  a.txt" "* b.txt" "  long.txt" "  new.txt" "  sub") (dired-test:shown-lines))
  (check-equal? #f (buffers:with-buffer d ((buffers:stale-function) d)))
  (options:with ([dired:sort (dired:sorting size)]) (dired:refresh d))
  (check-equal? '("sub" "long.txt") (list-head (names d) 2))
  (dired:unmark-all d)
  (dired:refresh d))

(test "what would change something there, or run a program on it, is refused before anything is asked, naming the file"
  (define asked 0)
  (define (asks . arguments) (set! asked (+ asked 1)) #f)
  (define (refused keys) (car (dired-test:refused keys)))
  (define readers (list ask:yes-or-no-reader ask:file-name-reader ask:line-with-history-reader))
  (for-each (lambda (reader) (options:set! reader asks)) readers)
  (dired-test:goto! "a.txt")
  (for-each
    (lambda (keys) (check-equal? (list keys (string-append "Not yet on another computer: " (there "d/a.txt"))) (list keys (refused keys))))
    '("D" "S-<delete>" "R" "C" "S" "!" "&" "=" "% R"))
  (check-equal? (string-append "Not yet on another computer: " d/) (refused "+"))
  (dired-test:goto! "a.txt")
  (test-user:press! "d")
  (check-equal? (string-append "Not yet on another computer: " (there "d/a.txt")) (refused "x"))
  (check-equal? (string-append "Not yet on another computer: " (there "d/b.txt"))
    (guard (c [(message-condition? c) (condition-message c)]) (dired:compare (dired-test:home-path "d/a.txt") (there "d/b.txt"))))
  (for-each options:unset! readers)
  (check-equal? 0 asked)
  (check (dired-test:exists? "d/a.txt")))

(test "a folder there that is gone, one that cannot be read and a file are said by their paths there"
  (define (message-of path)
    (guard (c [(i/o-filename-error? c) (list (i/o-error-filename c) (apply format (condition-message c) (condition-irritants c)))]) (dired:visit path)))
  (check-equal? (list (string-append (there "none") "/") (format "Cannot read ~a/: no such folder" (there "none"))) (message-of (there "none")))
  (check-equal? (format "~a is not a folder" (there "d/a.txt")) (cadr (message-of (there "d/a.txt"))))
  (dired-test:folder! "locked")
  (chmod (dired-test:home-path "locked") 0)
  (check-equal? (list (string-append (there "locked") "/") (format "failed for ~a/: permission denied" (there "locked"))) (message-of (there "locked")))
  (chmod (dired-test:home-path "locked") #o755))
