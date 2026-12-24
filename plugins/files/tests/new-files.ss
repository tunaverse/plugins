#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (buffers) (files) (files paths) (files attributes) (files-test))

(define c-umask (begin (load-shared-object #f) (foreign-procedure "umask" (int) int)))
(define c-geteuid (foreign-procedure "geteuid" () unsigned-32))
(define c-getrlimit (foreign-procedure "getrlimit" (int u8*) int))
(define c-setrlimit (foreign-procedure "setrlimit" (int u8*) int))
(define c-signal (foreign-procedure "signal" (int uptr) uptr))

(define (in folder name) (string-append (true-path folder) "/" name))

(define (raised-message thunk)
  (guard (c [(error? c) (list (condition-who c) (condition-message c))])
    (thunk)))

(define (refused-with message)
  (lambda (c)
    (and (assertion-violation? c) (eq? 'files:write-new! (condition-who c)) (string=? message (condition-message c)))))

(define (utf8-length s) (bytevector-length (string->utf8 s)))

(test "a free name holds the bytes, and the result is the folder's true path and the name"
  (files-test:folder! "~/free")
  (check-equal? (in "~/free" "report.pdf") (files:write-new! "~/free" "report.pdf" #vu8(1 2 3)))
  (check-equal? #vu8(1 2 3) (files-test:read-bytes "~/free/report.pdf")))

(test "a taken name gets (2), then (3), and the file there is left byte for byte as it was"
  (files-test:folder! "~/taken")
  (files-test:write-text! "~/taken/report.pdf" "first")
  (check-equal? (list (in "~/taken" "report (2).pdf") (in "~/taken" "report (3).pdf"))
    (list (files:write-new! "~/taken" "report.pdf" (string->utf8 "second"))
          (files:write-new! "~/taken" "report.pdf" (string->utf8 "third"))))
  (check-equal? '("first" "second" "third")
    (map files-test:read-text '("~/taken/report.pdf" "~/taken/report (2).pdf" "~/taken/report (3).pdf"))))

(test "with many names taken, the first free number is written"
  (files-test:folder! "~/many")
  (for-each (lambda (name) (files-test:write-text! (string-append "~/many/" name) "old"))
            (cons "notes.txt" (map (lambda (i) (format "notes (~a).txt" (+ i 2))) (iota 8))))
  (check-equal? (in "~/many" "notes (10).txt") (files:write-new! "~/many" "notes.txt" (string->utf8 "new")))
  (check-equal? "new" (files-test:read-text "~/many/notes (10).txt")))

(test "the number goes before a final extension or a compressed archive's two, and after a name that starts with a dot"
  (files-test:folder! "~/extensions")
  (for-each (lambda (name) (files-test:write-text! (string-append "~/extensions/" name) "old"))
            '("backup.tar.gz" ".bashrc" "README" "dump.sql.zst" "photo.jpeg.gz" "a.b.c"))
  (check-equal? (map (lambda (name) (in "~/extensions" name))
                     '("backup (2).tar.gz" ".bashrc (2)" "README (2)" "dump (2).sql.zst" "photo.jpeg (2).gz" "a.b (2).c"))
    (map (lambda (name) (files:write-new! "~/extensions" name #vu8()))
         '("backup.tar.gz" ".bashrc" "README" "dump.sql.zst" "photo.jpeg.gz" "a.b.c"))))

(test "a folder, a symbolic link and a dangling one at the name count as taken, and the link's target is untouched"
  (files-test:folder! "~/links")
  (files-test:folder! "~/links/folder")
  (files-test:write-text! "~/links/target.txt" "target")
  (files-test:symlink! "target.txt" "~/links/link")
  (files-test:symlink! "gone.txt" "~/links/dangling")
  (check-equal? (map (lambda (name) (in "~/links" name)) '("folder (2)" "link (2)" "dangling (2)"))
    (map (lambda (name) (files:write-new! "~/links" name (string->utf8 "new"))) '("folder" "link" "dangling")))
  (check-equal? '("target" #f ("dangling" "dangling (2)" "folder" "folder (2)" "link" "link (2)" "target.txt"))
    (list (files-test:read-text "~/links/target.txt") (files-test:exists? "~/links/gone.txt") (files-test:folder-files "~/links"))))

(test "twenty tasks writing one name at once each get a number of their own, and each file holds its own bytes"
  (files-test:folder! "~/race")
  (let ([paths (map test-runner:join
                    (map (lambda (i)
                           (spawn-task (lambda (restore) (files:write-new! "~/race" "same.txt" (string->utf8 (number->string i))))))
                         (iota 20)))])
    (check-equal? (list-sort string<? (cons "same.txt" (map (lambda (i) (format "same (~a).txt" (+ i 2))) (iota 19))))
      (files-test:folder-files "~/race"))
    (check-equal? (map number->string (iota 20)) (map (lambda (path) (files-test:read-text path)) paths))))

;; A folder that ignores case or normalization, as APFS by default, says
;; so only by finding a name taken.
(test "a name that differs only in case or normalization is taken exactly where the folder treats the two as one"
  (files-test:folder! "~/case")
  (files-test:write-text! "~/case/Probe" "")
  (files-test:write-text! "~/case/\xE9;-probe" "")
  (let ([folds-case? (files-test:exists? "~/case/probe")] [folds-forms? (files-test:exists? "~/case/e\x301;-probe")])
    (files-test:write-text! "~/case/Report.pdf" "old")
    (files-test:write-text! "~/case/\xE9;t\xE9;.txt" "old")
    (check-equal? (list (in "~/case" (if folds-case? "report (2).pdf" "report.pdf"))
                        (in "~/case" (if folds-forms? "e\x301;te\x301; (2).txt" "e\x301;te\x301;.txt")))
      (list (files:write-new! "~/case" "report.pdf" (string->utf8 "new"))
            (files:write-new! "~/case" "e\x301;te\x301;.txt" (string->utf8 "new"))))
    (check-equal? '("old" "old") (map files-test:read-text '("~/case/Report.pdf" "~/case/\xE9;t\xE9;.txt")))))

(test "a taken name of 250 to 255 bytes is shortened before its extension, between characters, to fit its number in 255"
  (files-test:folder! "~/long")
  (let ([plain (string-append (make-string 251 #\a) ".pdf")] [accented (string-append (make-string 125 #\xE9) ".pdf")])
    (for-each (lambda (name) (files:write-new! "~/long" name #vu8())) (list plain accented))
    (let ([plain-2 (files:write-new! "~/long" plain #vu8())] [accented-2 (files:write-new! "~/long" accented #vu8())])
      (check-equal? (list (in "~/long" (string-append (make-string 247 #\a) " (2).pdf"))
                          (in "~/long" (string-append (make-string 123 #\xE9) " (2).pdf")))
        (list plain-2 accented-2))
      (check-equal? '(255 254) (map (lambda (p) (utf8-length (path-last p))) (list plain-2 accented-2))))))

(test "a name that is empty, . or .., or holds / or NUL raises not a file name, and one that is not a string raises not a string, before anything is written"
  (files-test:folder! "~/refused")
  (for-each (lambda (name) (check-raises (refused-with "not a file name") (files:write-new! "~/refused" name #vu8(1))))
            '("" "." ".." "a/b" "/" "a\x0;b"))
  (check-raises (refused-with "not a string") (files:write-new! "~/refused" 'report #vu8(1)))
  (check-raises (refused-with "not a string") (files:write-new! 'home "report" #vu8(1)))
  (check-raises (refused-with "not a bytevector") (files:write-new! "~/refused" "report" "text"))
  (check-raises (refused-with "not file options") (files:write-new! "~/refused" "report" #vu8(1) '(perm-no-other-read)))
  (check-equal? '() (files-test:folder-files "~/refused")))

(test "a name over 255 bytes raises the system's reason, file name too long, and writes nothing"
  (files-test:folder! "~/too-long")
  (let ([name (make-string 256 #\a)])
    (check-equal? (list 'files:write-new! (format "failed for ~~/too-long/~a: file name too long" name) (in "~/too-long" name))
      (guard (c [(i/o-filename-error? c) (list (condition-who c) (condition-message c) (i/o-error-filename c))])
        (files:write-new! "~/too-long" name #vu8(1)))))
  (check-equal? '() (files-test:folder-files "~/too-long")))

(test "a missing folder raises no such folder, &i/o-file-does-not-exist, and is not made"
  (check-equal? (list "no such folder" (in "~" "missing"))
    (guard (c [(i/o-file-does-not-exist-error? c) (list (condition-message c) (i/o-error-filename c))])
      (files:write-new! "~/missing" "report.pdf" #vu8(1))))
  (check-equal? #f (files-test:exists? "~/missing")))

(if (zero? (c-geteuid))
    (test-runner:skip-test "a folder the user may not write" "root may write any folder")
    (test "a folder the user may not write raises permission denied, &i/o-file-protection, and tries no other number"
      (files-test:folder! "~/read-only")
      (files-test:set-mode! "~/read-only" #o555)
      (let ([raised (guard (c [(i/o-file-protection-error? c) (list (condition-who c) (condition-message c) (i/o-error-filename c))])
                      (files:write-new! "~/read-only" "report.pdf" #vu8(1)))])
        (files-test:set-mode! "~/read-only" #o755)
        (check-equal? (list 'files:write-new! "failed for ~/read-only/report.pdf: permission denied" (in "~/read-only" "report.pdf"))
          raised))
      (check-equal? '() (files-test:folder-files "~/read-only"))))

(test "a folder reached through a symbolic link is written in its target, and the result names the target"
  (files-test:folder! "~/real")
  (files-test:symlink! (files-test:expand "~/real") "~/alias")
  (check-equal? (in "~/real" "a.txt") (files:write-new! "~/alias" "a.txt" (string->utf8 "a")))
  (check-equal? '("a.txt") (files-test:folder-files "~/real")))

(define rlimit-fsize 1)
(define sigxfsz 25)
(define sig-ign 1)

;; A file size limit makes a write fail part way, as a full disk does;
;; with SIGXFSZ ignored, write(2) returns EFBIG rather than ending Tuna.
(define (with-file-size-limit bytes thunk)
  (let ([saved (make-bytevector 16)] [limited (make-bytevector 16)])
    (assert (zero? (c-getrlimit rlimit-fsize saved)))
    (bytevector-u64-native-set! limited 0 bytes)
    (bytevector-u64-native-set! limited 8 (bytevector-u64-native-ref saved 8))
    (let ([handler (c-signal sigxfsz sig-ign)])
      (assert (zero? (c-setrlimit rlimit-fsize limited)))
      (let ([result (guard (c [#t c]) (thunk))])
        (c-setrlimit rlimit-fsize saved)
        (c-signal sigxfsz handler)
        result))))

(test "a write that fails part way deletes the file it made and raises, trying no other number"
  (files-test:folder! "~/failing")
  (let ([raised (with-file-size-limit (* 1024 1024) (lambda () (files:write-new! "~/failing" "big.bin" (make-bytevector (* 2 1024 1024) 7))))])
    (check-equal? '(#t files:write-new!) (list (i/o-error? raised) (condition-who raised))))
  (check-equal? '() (files-test:folder-files "~/failing")))

(define (size-of path)
  (guard (c [(i/o-error? c) #f]) (file-attributes-size (read-file-attributes (files-test:expand path)))))

(define whole-size (* 64 1024 1024))

;; Where the cancel lands, before the create, during the write or after
;; it, is the threads' to decide; whichever it is, no file is left part
;; written once the job has ended.
(test "a cancel of the writing task leaves no file part written: none, or the whole file"
  (files-test:folder! "~/cancel")
  (let* ([bytes (make-bytevector whole-size 9)]
         [writer (spawn-task (lambda (restore) (files:write-new! "~/cancel" "big.bin" bytes)))])
    (test-runner:wait-until (lambda () (or (files-test:exists? "~/cancel/big.bin") (eq? (task-state writer) 'done))))
    (cancel-task writer 'stopped)
    (check-equal? #t
      (and (memq (guard (c [(cancelled? c) (cancelled-reason c)]) (test-runner:join writer) 'written) '(stopped written)) #t))
    (test-runner:wait-until
      (lambda ()
        (let ([files (files-test:folder-files "~/cancel")])
          (or (null? files) (and (equal? '("big.bin") files) (eqv? whole-size (size-of "~/cancel/big.bin"))))))
      (lambda () (list (files-test:folder-files "~/cancel") (size-of "~/cancel/big.bin"))))))

(define (mode-of path) (number->string (files-test:mode path) 8))

(test "the new file's mode is 666 less the umask, less what the perm- options remove; any other option raises only permission options"
  (files-test:folder! "~/modes")
  (let ([umask (c-umask #o022)])
    (files:write-new! "~/modes" "default" #vu8(1))
    (files:write-new! "~/modes" "private" #vu8(1) (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))
    (files:write-new! "~/modes" "run" #vu8(1) (file-options perm-user-execute))
    (c-umask umask))
  (check-equal? '("644" "600" "744") (map mode-of '("~/modes/default" "~/modes/private" "~/modes/run")))
  (check-raises (refused-with "only permission options") (files:write-new! "~/modes" "replace" #vu8(1) (file-options no-fail)))
  (check-equal? #f (files-test:exists? "~/modes/replace")))

(test "each permission option gives the mode Chez's own open gives for it"
  (files-test:folder! "~/options")
  (let ([umask (c-umask 0)])
    (for-each
      (lambda (name options)
        ;; A write clears set-user-id and set-group-id, so the files stay
        ;; empty.
        (files:write-new! "~/options" name #vu8() options)
        (close-port (open-file-output-port (files-test:expand (string-append "~/options/chez-" name)) options))
        (check-equal? (list name (files-test:mode (string-append "~/options/chez-" name)))
          (list name (files-test:mode (string-append "~/options/" name)))))
      '("none" "set-user-id" "set-group-id" "sticky" "no-user-read" "no-user-write" "user-execute" "no-group-read"
        "no-group-write" "group-execute" "no-other-read" "no-other-write" "other-execute")
      (list (file-options) (file-options perm-set-user-id) (file-options perm-set-group-id) (file-options perm-sticky)
            (file-options perm-no-user-read) (file-options perm-no-user-write) (file-options perm-user-execute)
            (file-options perm-no-group-read) (file-options perm-no-group-write) (file-options perm-group-execute)
            (file-options perm-no-other-read) (file-options perm-no-other-write) (file-options perm-other-execute)))
    (c-umask umask)))

(test "empty bytes make an empty file"
  (files-test:folder! "~/empty")
  (files:write-new! "~/empty" "empty" #vu8())
  (check-equal? #vu8() (files-test:read-bytes "~/empty/empty")))

(test "a buffer visiting a file not yet saved does not take its name; its next save asks whether to write over the new file"
  (files-test:folder! "~/unsaved")
  (let ([draft (files:visit "~/unsaved/report.txt")])
    (check-equal? (in "~/unsaved" "report.txt") (files:write-new! "~/unsaved" "report.txt" (string->utf8 "attached\n")))
    (buffers:replace! draft 1 1 "mine\n")
    (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
    (check-raises files:canceled-condition? (files:save-buffer draft))
    (check-equal? '("~/unsaved/report.txt changed on disk since it was read; save anyway? ") (files-test:questions))
    (check-equal? "attached\n" (files-test:read-text "~/unsaved/report.txt"))
    (buffers:kill! draft)))
