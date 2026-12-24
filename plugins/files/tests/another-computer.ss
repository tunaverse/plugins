#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (buffers) (paths) (files) (files-test) (test-remote))

(define (there name) (test-remote:there (files-test:expand name)))

(files-test:folder! "~/src")
(files-test:write-text! "~/src/a.c" "int a;\n")
(files-test:symlink! "~/src/a.c" "~/link.c")

(define a (files:visit (there "~/src/a.c")))

(define (saved name text)
  (let ([b (files:visit (there name))])
    (buffers:replace! b 1 1 text)
    (files:save-buffer b)
    (files-test:take-said!)))

(test "a file there is visited, named, edited and saved by its path there, beside the file of that name here"
  (check-equal? (list (there "~/src/a.c") (there "~/src/") "int a;\n")
    (list (files:path a) (files:directory a) (files-test:text a)))
  (let ([here (files:visit "~/src/a.c")])
    (check-equal? #f (eq? a here))
    (buffers:kill! here))
  (files-test:take-said!)
  (check-equal? (list (string-append "Wrote " (there "~/src/a.c"))) (saved "~/src/a.c" "static "))
  (check-equal? '("static int a;\n" #f) (list (files-test:read-text "~/src/a.c") (buffers:modified? a))))

(test "a link there leads to the buffer of the file it names, and ~ is the home folder there"
  (check-compare eq? a (files:visit (there "~/link.c")))
  (check-compare eq? a (files:visit "/test:self:~/src/../src/a.c"))
  (check-equal? (there "~/src/b") (files:expanded-path "b" (there "~/src")))
  (check-equal? (files-test:expand "~/b") (files:expanded-path "~/b" (there "~/src"))))

(test "a file that is not there is new, and its folder is made there once the user says so"
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (saved "~/new/folder/b.txt" "b\n")
  (check-equal? (list (string-append "Folder " (there "~/new/folder") " does not exist; create? ")) (files-test:questions))
  (options:unset! ask:y-or-n-reader)
  (check-equal? "b\n" (files-test:read-text "~/new/folder/b.txt")))

(test "a file another program changed there, or one that is write-protected, is written only after a yes"
  (buffers:replace! a 1 1 "mine ")
  (files-test:write-text! "~/src/a.c" "theirs\n")
  (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
  (check-raises files:canceled-condition? (files:save-buffer a))
  (check-equal? (list (string-append (there "~/src/a.c") " changed on disk since it was read; save anyway? ")) (files-test:questions))
  (options:set! ask:multiple-choice-reader (files-test:pressing "r"))
  (files:save-buffer a)
  (check-equal? "theirs\n" (files-test:text a))
  (options:unset! ask:multiple-choice-reader)
  (files-test:questions)
  (files-test:set-mode! "~/src/a.c" #o444)
  (buffers:replace! a 1 1 "mine ")
  (options:set! ask:yes-or-no-reader (files-test:answer #t))
  (files:save-buffer a)
  (check-equal? (list (string-append "File " (there "~/src/a.c") " is write-protected; try to save anyway? ")) (files-test:questions))
  (options:unset! ask:yes-or-no-reader)
  (check-equal? '("mine theirs\n" #o444) (list (files-test:read-text "~/src/a.c") (files-test:mode "~/src/a.c"))))

(define (named-in-failure thunk) (guard (c [(i/o-filename-error? c) (i/o-error-filename c)]) (thunk) #f))

(test "a failure there names the file by its path there"
  (check-equal? (there "~/src/none") (named-in-failure (lambda () (files:delete-file (there "~/src/none")))))
  (check-equal? (there "~/src") (named-in-failure (lambda () (files:visit-temporarily (there "~/src"))))))

(test "files:kind tells what paths are, through links, here and there, for one path or a list in its order"
  (let ([pipe (files-test:expand "~/pipe")])
    (test-runner:join (fork-task (lambda (restore) (system (string-append "mkfifo '" pipe "'")))))
    (for-each
      (lambda (path-of)
        (check-equal? '(file folder file #f other)
          (files:kind (map path-of '("~/src/a.c" "~/src" "~/link.c" "~/none" "~/pipe"))))
        (check-equal? 'folder (files:kind (path-of "~/src"))))
      (list there files-test:expand)))
  (check-equal? '(folder unknown) (files:kind '("/dev/fd/" "/dev/null/below")))
  (check-equal? '() (files:kind '())))
