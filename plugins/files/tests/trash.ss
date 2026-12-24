#!tuna
(import (tuna) (test) (test-runner) (options) (buffers) (files) (files-test) (files-test trash))

(define c-geteuid (begin (load-shared-object #f) (foreign-procedure "geteuid" () unsigned-32)))

(define c-open (foreign-procedure "creat" (string int) int))
(define c-close (foreign-procedure "close" (int) int))
(define c-ftruncate (foreign-procedure "ftruncate" (int integer-64) int))

(define (truncate-file path length)
  (let* ([fd (c-open path #o600)] [result (c-ftruncate fd length)])
    (c-close fd)
    result))

(define (message-of thunk)
  (guard (c [(i/o-error? c) (list (condition-who c) (condition-message c))]) (thunk) #f))

(define (write! path) (files-test:write-text! path (string-append path "\n")))

(define (infos) (files-test:folder-files "~/.local/share/Trash/info"))

(define (decoded s)
  (let-values ([(out bytes) (open-bytevector-output-port)])
    (let loop ([i 0])
      (cond
        [(= i (string-length s)) (utf8->string (bytes))]
        [(char=? (string-ref s i) #\%) (put-u8 out (string->number (substring s (+ i 1) (+ i 3)) 16)) (loop (+ i 3))]
        [else (put-u8 out (char->integer (string-ref s i))) (loop (+ i 1))]))))

(define (info-path name)
  (call-with-port (open-input-string (files-test:read-text (string-append "~/.local/share/Trash/info/" name ".trashinfo")))
    (lambda (p)
      (let* ([heading (get-line p)] [path (get-line p)])
        (and (string=? heading "[Trash Info]") (string=? "Path=" (substring path 0 5))
             (files:abbreviated-path (decoded (substring path 5 (string-length path)))))))))

(define (trashed-texts)
  (list-sort string<? (map (lambda (name) (files-test:read-text (files-test/trash:path name))) (files-test/trash:names))))

(files-test:folder! "~/w")

(test "two files of one name go in, each whole and under a name of its own"
  (for-each (lambda (folder) (files-test:folder! folder) (write! (string-append folder "/same.txt"))) '("~/w/one" "~/w/two"))
  (files:move-to-trash "~/w/one/same.txt")
  (files:move-to-trash "~/w/two/same.txt")
  (check-equal? '(() () #t ("~/w/one/same.txt\n" "~/w/two/same.txt\n"))
    (list (files-test:folder-files "~/w/one") (files-test:folder-files "~/w/two") (files-test/trash:holds? "same.txt") (trashed-texts))))

(test "each file has its .trashinfo, as the freedesktop.org specification asks, naming the path it came from"
  (check-equal? '(("same.txt.2.trashinfo" "same.txt.trashinfo") "~/w/one/same.txt" "~/w/two/same.txt")
    (list (infos) (info-path "same.txt") (info-path "same.txt.2"))))

(test "a folder goes in with everything in it, and a link goes in itself, whatever it leads to"
  (files:make-folder "~/w/folder/deep")
  (write! "~/w/folder/deep/inside.txt")
  (write! "~/w/kept.txt")
  (files:make-folder "~/w/kept")
  (write! "~/w/kept/inside.txt")
  (files-test:symlink! "~/w/kept" "~/w/to-folder")
  (files-test:symlink! "~/w/kept.txt" "~/w/to-file")
  (files-test:symlink! "~/w/nowhere" "~/w/dangling")
  (for-each files:move-to-trash '("~/w/folder" "~/w/to-folder" "~/w/to-file" "~/w/dangling"))
  (check-equal? '("kept" "kept.txt" "one" "two") (files-test:folder-files "~/w"))
  (check-equal? "~/w/folder/deep/inside.txt\n" (files-test:read-text (files-test/trash:path "folder/deep/inside.txt")))
  (check-equal? '(#t #t #t) (map (lambda (name) (files-test:symlink? (files-test/trash:path name))) '("to-folder" "to-file" "dangling")))
  (check-equal? '("inside.txt") (files-test:folder-files "~/w/kept")))

(define odd-names (list "two words" "caf\xe9; \x1F600;" "first\nsecond" "a%b~c:d" (make-string 255 #\n) (string-append (make-string 100 #\é) ".md")))

(test "a name goes in whatever its characters and its length"
  (let ([before (length (files-test/trash:names))])
    (for-each
      (lambda (name)
        (let ([path (string-append "~/w/" name)])
          (write! path)
          (files:move-to-trash path)
          (check (not (files-test:exists? path)))
          (check (member (string-append path "\n") (map (lambda (n) (guard (c [#t #f]) (files-test:read-text (files-test/trash:path n)))) (files-test/trash:names))))))
      odd-names)
    (check-equal? (+ before (length odd-names)) (length (files-test/trash:names))))
  (for-each (lambda (name) (check-equal? (string-append "~/w/" name) (info-path name))) (list-head odd-names 4)))

(test "files of one name trashed at once all go in"
  (let* ([folders (map (lambda (i) (format "~~/w/at-once-~a" i)) (iota 12))] [before (length (files-test/trash:names))])
    (for-each (lambda (folder) (files-test:folder! folder) (write! (string-append folder "/again.txt"))) folders)
    (for-each test-runner:join
      (map (lambda (folder) (spawn-task (lambda (restore) (files:move-to-trash (string-append folder "/again.txt"))))) folders))
    (check-equal? (list '() (+ before 12))
      (list (filter (lambda (folder) (pair? (files-test:folder-files folder))) folders) (length (files-test/trash:names))))))

(test "a path that is gone raises, naming it, and nothing goes in"
  (let ([before (files-test/trash:names)])
    (check-equal? '(files:move-to-trash "failed for ~/w/none: no such file or directory") (message-of (lambda () (files:move-to-trash "~/w/none"))))
    (check-equal? before (files-test/trash:names))
    (check-equal? (length before) (length (infos)))))

(if (zero? (c-geteuid))
    (test-runner:skip-test "a file in a folder without permission" "root may write any folder")
    (test "a file the user may not take from its folder raises, and stays"
      (files-test:folder! "~/w/locked")
      (write! "~/w/locked/a.txt")
      (files-test:set-mode! "~/w/locked" #o500)
      (let ([before (files-test/trash:names)] [refused (message-of (lambda () (files:move-to-trash "~/w/locked/a.txt")))])
        (files-test:set-mode! "~/w/locked" #o700)
        (check-equal? '(files:move-to-trash "failed for ~/w/locked/a.txt: permission denied") refused)
        (check-equal? (list before (length before) '("a.txt"))
          (list (files-test/trash:names) (length (infos)) (files-test:folder-files "~/w/locked"))))))

(define shared "/dev/shm")

(define (trash-later path) (spawn-task (lambda (restore) (files:move-to-trash path))))

(if (file-directory? shared)
    (let* ([other (format "~a/tuna-trash-~a" shared (get-process-id))] [in (lambda (name) (string-append other "/" name))])
      (on-exit (lambda () (system (format "rm -rf '~a'" other))))
      (files:make-folder other)
      (test "a folder on another file system is copied into the trash, then deleted"
        (files:make-folder (in "goes"))
        (write! (in "goes/a.txt"))
        (files:move-to-trash (in "goes"))
        (check-equal? (list #f (string-append (in "goes/a.txt") "\n") (in "goes"))
          (list (files-test:exists? (in "goes")) (files-test:read-text (files-test/trash:path "goes/a.txt")) (info-path "goes"))))
      (test "one whose copy fails part way stays whole, and leaves nothing in the trash, though a folder copied may not be written"
        (files:make-folder (in "special/closed"))
        (write! (in "special/closed/a.txt"))
        (files-test:set-mode! (in "special/closed") #o500)
        (files-test:fifo! (in "special/pipe"))
        (let ([before (files-test/trash:names)])
          (check-equal? '(files:move-to-trash "cannot copy a special file") (message-of (lambda () (files:move-to-trash (in "special")))))
          (check-equal? (list before (length before)) (list (files-test/trash:names) (length (infos)))))
        (files-test:set-mode! (in "special/closed") #o700)
        (check-equal? '(("closed" "pipe") ("a.txt")) (map (lambda (name) (files-test:folder-files (in name))) '("special" "special/closed"))))
      (test "one whose trashing is quit while it is copied stays whole, and leaves nothing in the trash"
        (files:make-folder (in "big"))
        (write! (in "big/a.txt"))
        ;; A file with no blocks of its own, too long to be copied before
        ;; the quit lands.
        (assert (zero? (truncate-file (in "big/b.bin") 17179869184)))
        (let ([before (files-test/trash:names)] [task (trash-later (in "big"))])
          (test-runner:wait-until (lambda () (files-test/trash:holds? "big/b.bin")))
          (cancel-task task 'quit)
          (check-raises cancelled? (test-runner:join task))
          (test-runner:wait-for-value (list before (length before)) (lambda () (list (files-test/trash:names) (length (infos))))))
        (check-equal? '("a.txt" "b.bin") (files-test:folder-files (in "big"))))
      (unless (zero? (c-geteuid))
        (test "one that is copied whole but cannot be deleted whole raises, and its copy can be restored"
          (files:make-folder (in "stays/locked"))
          (write! (in "stays/a.txt"))
          (write! (in "stays/locked/b.txt"))
          (files-test:set-mode! (in "stays/locked") #o500)
          (check (message-of (lambda () (files:move-to-trash (in "stays")))))
          (files-test:set-mode! (in "stays/locked") #o700)
          (check-equal? '("b.txt") (files-test:folder-files (in "stays/locked")))
          (check-equal? (list '("a.txt" "locked") '("b.txt") (in "stays"))
            (list (files-test:folder-files (files-test/trash:path "stays")) (files-test:folder-files (files-test/trash:path "stays/locked")) (info-path "stays"))))))
    (test-runner:skip-test "folders on another file system" "no /dev/shm, a second file system"))

(test "files:trash-or-delete follows files:delete-by-moving-to-trash?, and a failure is the called procedure's own"
  (write! "~/w/either.txt")
  (files:trash-or-delete "~/w/either.txt")
  (check-equal? '(#f #t) (list (files-test:exists? "~/w/either.txt") (files-test/trash:holds? "either.txt")))
  (check-equal? 'files:move-to-trash (car (message-of (lambda () (files:trash-or-delete "~/w/none")))))
  (options:set! files:delete-by-moving-to-trash? #f)
  (write! "~/w/outright.txt")
  (files:trash-or-delete "~/w/outright.txt")
  (check-equal? '(#f #f) (list (files-test:exists? "~/w/outright.txt") (files-test/trash:holds? "outright.txt")))
  (check-equal? '(files:delete-file "failed for ~/w/none: no such file or directory") (message-of (lambda () (files:trash-or-delete "~/w/none"))))
  (options:unset! files:delete-by-moving-to-trash?))
