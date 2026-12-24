#!tuna
(import (tuna) (test) (test-runner) (files) (files attributes) (files-test))

(unless (memq (machine-type) '(ta6osx tarm64osx))
  (test-runner:skip-file "only a Mac has the Finder's Trash"))

(define home (getenv "HOME"))

;; A file goes to the Trash of its own volume, so files on a volume the
;; test makes never reach the Trash of whoever runs it.
(define volume (string-append home "/volume"))

(define (sh! command) (unless (zero? (system command)) (error 'sh! "failed" command)))

(sh! (format "hdiutil create -quiet -size 10m -fs APFS -volname tuna-trash-test '~a/image.dmg'" home))
(sh! (format "hdiutil attach -quiet -nobrowse -mountpoint '~a' '~a/image.dmg'" volume home))
(on-exit (lambda () (sh! (format "hdiutil detach -quiet -force '~a'" volume))))

(define trash (format "~a/.Trashes/~a" volume (file-attributes-uid (read-file-attributes home))))

(define (in name) (string-append volume "/" name))

(define (trashed) (if (file-exists? trash) (remove ".DS_Store" (files-test:folder-files trash)) '()))

(define (trashed-texts)
  (list-sort string<?
    (map (lambda (name) (files-test:read-text (string-append trash "/" name)))
         (filter (lambda (name) (file-regular? (string-append trash "/" name) #f)) (trashed)))))

(define (write! name) (files-test:write-text! (in name) name))

(define (message-of thunk)
  (guard (c [(i/o-error? c) (list (condition-who c) (condition-message c))]) (thunk) #f))

(test "two files of one name leave their folders for the Trash, each whole and under a name of its own"
  (for-each (lambda (folder) (files:make-folder (in folder)) (write! (string-append folder "/same.txt"))) '("one" "two"))
  (files:move-to-trash (in "one/same.txt"))
  (files:move-to-trash (in "two/same.txt"))
  (check-equal? '(() ()) (map (lambda (folder) (files-test:folder-files (in folder))) '("one" "two")))
  (check-equal? '("one/same.txt" "two/same.txt") (trashed-texts)))

(test "a folder goes in with everything in it, and a link goes in itself, whatever it leads to"
  (files:make-folder (in "folder/deep"))
  (write! "folder/deep/inside.txt")
  (files:make-folder (in "kept"))
  (write! "kept/inside.txt")
  (write! "kept.txt")
  (files-test:symlink! (in "kept") (in "to-folder"))
  (files-test:symlink! (in "kept.txt") (in "to-file"))
  (files-test:symlink! (in "nowhere") (in "dangling"))
  (for-each (lambda (name) (files:move-to-trash (in name))) '("folder" "to-folder" "to-file" "dangling"))
  (check-equal? '(#f #f #f #f #t #t) (map (lambda (name) (files-test:exists? (in name))) '("folder" "to-folder" "to-file" "dangling" "kept/inside.txt" "kept.txt")))
  (check-equal? "folder/deep/inside.txt" (files-test:read-text (string-append trash "/folder/deep/inside.txt")))
  (check-equal? '(#t #t #t) (map (lambda (name) (files-test:symlink? (string-append trash "/" name))) '("to-folder" "to-file" "dangling"))))

(test "a name goes in whatever its characters and its length"
  (for-each
    (lambda (name)
      (write! name)
      (files:move-to-trash (in name))
      (check-equal? #f (files-test:exists? (in name)))
      (check-equal? name (files-test:read-text (string-append trash "/" name))))
    (list "two words" "caf\xe9; \x1F600;" "cafe\x301;" "first\nsecond" "a%b~c:d" (make-string 255 #\n))))

(test "files of one name trashed at once all go in"
  (let ([folders (map (lambda (i) (format "at-once-~a" i)) (iota 24))] [before (length (trashed))])
    (for-each (lambda (folder) (files:make-folder (in folder)) (write! (string-append folder "/again.txt"))) folders)
    (for-each test-runner:join
      (map (lambda (folder) (spawn-task (lambda (restore) (files:move-to-trash (in (string-append folder "/again.txt")))))) folders))
    (check-equal? (list '() (+ before 24))
      (list (filter (lambda (folder) (pair? (files-test:folder-files (in folder)))) folders) (length (trashed))))))

(test "a path that is gone raises, naming it"
  (check-equal? '(files:move-to-trash "failed for ~/volume/none: no such file or directory") (message-of (lambda () (files:move-to-trash (in "none"))))))

(test "a file the user may not take from its folder raises what the system says of it, and stays"
  (files:make-folder (in "locked"))
  (write! "locked/held.txt")
  (files-test:set-mode! (in "locked") #o500)
  (let ([before (trashed)] [refused (message-of (lambda () (files:move-to-trash (in "locked/held.txt"))))])
    (files-test:set-mode! (in "locked") #o700)
    (check-equal? '(files:move-to-trash "\x201c;held.txt\x201d; couldn\x2019;t be moved to the trash because you don\x2019;t have permission to access it.") refused)
    (check-equal? (list before '("held.txt")) (list (trashed) (files-test:folder-files (in "locked"))))))

(if (getenv "GITHUB_ACTIONS")
    (test "a file on the home folder's volume goes to ~/.Trash"
      (sh! (format "eval echo ~~$(id -un) > '~a/user-home'" home))
      (let* ([user-home (call-with-input-file (string-append home "/user-home") get-line)]
             [name (format "tuna-trash-test-~a" (get-process-id))] [there (format "~a/.Trash/~a" user-home name)])
        (files-test:write-text! (string-append home "/" name) "gone\n")
        (files:move-to-trash (string-append home "/" name))
        (check-equal? '(#f "gone\n") (list (files-test:exists? (string-append home "/" name)) (files-test:read-text there)))
        (delete-file there)))
    (test-runner:skip-test "a file on the home folder's volume goes to ~/.Trash" "it would use the Trash of whoever runs the test"))
