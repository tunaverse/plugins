#!tuna
(import (tuna) (test) (test-runner) (mail drives) (mail questions) (mail-test maildir))

(define (folder! name mode)
  (mail-test/maildir:run! "mkdir" "-p" (mail-test/maildir:home name))
  (mail-test/maildir:run! "chmod" mode (mail-test/maildir:home name)))

(for-each folder! '("big drive" "again" "shut" "share" "loop" "small") '("700" "700" "500" "700" "700" "700"))

;; Its top folder is the system administrator's, and the user's own is in it.
(define user (let ([line (mail-test/maildir:run! "id" "-un")]) (substring line 0 (fx- (string-length line) 1))))
(folder! (string-append "mounted/" user) "700")
(folder! "mounted" "500")

;; Given a path, df tells of the drive it is on; without one, of all, and
;; fails when it could not read one.
(let ([line (lambda (device kilobytes name) (format "~a 9000000000 1000 ~a 10% ~a" device kilobytes (mail-test/maildir:home name)))])
  (mail-test/maildir:write-file! (mail-test/maildir:home "bin" "df")
    (format "#!/bin/sh\ncat <<'END'\nFilesystem 1024-blocks Used Available Capacity Mounted on\n/dev/one 9000 1000 74000000 10% /\nEND\n[ $# = 2 ] && exit 0\ncat <<'END'\n~a\nEND\nexit 1\n"
      (string-append (line "tmpfs" 5 "again") "\n" (line "/dev/two" 3600000000 "big drive") "\n" (line "/dev/two" 3600000000 "again") "\n"
        (line "/dev/three" 5 "shut") "\n" (line "/dev/loop7" 5 "loop") "\n" (line "a server:/share" 90000 "share") "\n" (line "/dev/four" 90000 "small") "\n"
        (line "/dev/five" 200000 "mounted")))))
(mail-test/maildir:run! "chmod" "+x" (mail-test/maildir:home "bin" "df"))
(putenv "PATH" (string-append (mail-test/maildir:home "bin") ":" (getenv "PATH")))

(test "the other drives are those that hold files and that the user can write to, in their top folder or in the user's own there, each once"
  (check-equal?
    (map (lambda (name folder bytes) (list (mail-test/maildir:home name) (mail-test/maildir:home folder) bytes))
         '("big drive" "share" "small" "mounted") (list "big drive" "share" "small" (string-append "mounted/" user)) '(3686400000000 92160000 92160000 204800000))
    (map (lambda (d) (list (mail/drives:mount d) (mail/drives:own-folder d) (mail/drives:free d))) (mail/drives:others))))

(test "each is offered as a mail folder with its room, and marked when that is too small for the mailbox"
  (check-equal?
    (list '("~/Mail" "76 GB free") '("~/big drive/Mail" "3.7 TB free") '("~/share/Mail" "92 MB free, too small") '("~/small/Mail" "92 MB free, too small")
          (list (format "~~/mounted/~a/Mail" user) "205 MB free, too small") '("Another folder…" ""))
    (map (lambda (choice) (list (vector-ref choice 0) (vector-ref choice 2))) (mail/questions:%folder-choices 1000000000 #f)))
  (check-equal? 5 (length (mail/questions:%folder-choices 1000000000 (mail-test/maildir:home "Mail")))))

(test "whether a folder that is not there could be made is told by the nearest that is"
  (check-equal? '(#t #f #f)
    (map mail/drives:writable? (list (mail-test/maildir:home "small" "a" "b") (mail-test/maildir:home "shut" "a") "/proc/Mail"))))
