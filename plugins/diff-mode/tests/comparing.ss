#!tuna
(import (tuna) (test) (options) (commands) (keys) (modes) (buffers) (document) (views) (layout) (layout-split) (files) (diff-mode) (diff-mode-test))

(define path diff-mode-test:path)
(define write! diff-mode-test:write!)
(define answer! diff-mode-test:answer!)
(define press! diff-mode-test:press!)

(keys:bind! keys:global "C-c d" diff-mode:compare-files)
(keys:bind! keys:global "C-c g" buffers:revert-buffer)

(define (diff-buffer) (buffers:find "*Diff*"))

(define (body b) (let ([p (open-string-input-port (diff-mode-test:text b))]) (get-line p) (get-line p) (get-string-all p)))

(define (compare! new old . more)
  (diff-mode-test:take-asked!)
  (diff-mode-test:take-said!)
  (apply answer! new old more)
  (press! "C-c d"))

(write! "c/old file.txt" "one\ntwo\nthree\n")
(write! "c/new é.txt" "one\n2\nthree\n")

(test "it asks for the new file, then the old, and shows the unified diff in *Diff*, in diff-mode, read-only, in a view not selected"
  (layout:switch-to-buffer (buffers:make "start" "s\n"))
  (compare! "~/c/new é.txt" "~/c/old file.txt")
  (check-equal? '("Diff new file: " "Diff original file: ") (diff-mode-test:take-asked!))
  (check-equal? "@@ -1,3 +1,3 @@\n one\n-two\n+2\n three\n" (body (diff-buffer)))
  (check-equal? (list diff-mode:mode #t #f "start" 1 (string-append (path "c") "/"))
    (list (modes:major-mode (diff-buffer)) (buffers:read-only? (diff-buffer)) (buffers:modified? (diff-buffer)) (buffers:name (diff-mode-test:buffer))
          (length (views:showing (diff-buffer))) (files:directory (diff-buffer)))))

(test "from a line of the diff, RET visits the new file, and C-u RET the old"
  (define (visited keys)
    (layout:switch-to-buffer (diff-buffer))
    (diff-mode-test:go-to-line! 5)
    (press! keys)
    (files:path (diff-mode-test:buffer)))
  (check-equal? (list (path "c/new é.txt") (path "c/old file.txt")) (list (visited "RET") (visited "C-u RET"))))

(test "revert-buffer in *Diff* compares the two files again"
  (write! "c/new é.txt" "one\n2\n3\n")
  (layout:switch-to-buffer (diff-buffer))
  (press! "C-c g")
  (check-equal? "@@ -1,3 +1,3 @@\n one\n-two\n-three\n+2\n+3\n" (body (diff-buffer))))

(test "files that are the same say so, as does a binary pair that differs, and neither touches *Diff*"
  (let ([before (diff-mode-test:text (diff-buffer))])
    (write! "c/same.txt" "one\n2\n3\n")
    (compare! "~/c/same.txt" "~/c/new é.txt")
    (check-equal? '("~/c/new é.txt and ~/c/same.txt are the same") (diff-mode-test:take-said!))
    (write! "c/a.bin" "a\nb\x0;c")
    (write! "c/b.bin" "a\nb\x0;d")
    (compare! "~/c/b.bin" "~/c/a.bin")
    (check-equal? '("Binary files ~/c/a.bin and ~/c/b.bin differ") (diff-mode-test:take-said!))
    (check-equal? before (diff-mode-test:text (diff-buffer)))))

(test "a file is compared to the one of its name in a folder, and never to itself; two folders show the diff of each pair"
  (write! "d/new é.txt" "x\n")
  (compare! "~/c/new é.txt" "~/d")
  (check-equal? "@@ -1 +1,3 @@\n-x\n+one\n+2\n+3\n" (body (diff-buffer)))
  (check-equal? '("Cannot compare same.txt to itself")
    (begin (answer! "~/c/same.txt" "~/c/") (diff-mode-test:reported "C-c d")))
  (write! "e/new é.txt" "y\n")
  (compare! "~/e" "~/d")
  (check-equal? '(diff "+y")
    (let ([p (open-string-input-port (diff-mode-test:text (diff-buffer)))])
      (let ([first (get-datum p)])
        (list first (let loop ([line (get-line p)] [last #f]) (if (eof-object? line) last (loop (get-line p) line))))))))

(test "a text file whose first line reads as diff's sentence for binary files is shown"
  (write! "d1/f" "Binary files are\n")
  (write! "d2/f" "x\n")
  (write! "d2/g" "x\n")
  (compare! "~/d2" "~/d1")
  (check (< 5 (string-length (body (diff-buffer)))))
  (check-equal? '() (diff-mode-test:take-said!)))

(define asked #f)

(test "with C-u it asks for the program's switches, in place of diff-mode:switches"
  (write! "c/blank.txt" "one\n2 \n3\n")
  (answer! "~/c/blank.txt" "~/c/same.txt")
  (options:set! ask:line-reader (lambda (question default) (set! asked (list question default)) "-u -b"))
  (diff-mode-test:take-said!)
  (press! "C-u C-c d")
  (check-equal? '(("Options for diff (default -u): " "-u") ("~/c/same.txt and ~/c/blank.txt are the same")) (list asked (diff-mode-test:take-said!))))

(test "a missing file, and a missing program, are refused in one sentence"
  (answer! "~/c/none.txt" "~/c/same.txt")
  (check-equal? (list (string-append "diff: " (path "c/none.txt") ": No such file or directory")) (diff-mode-test:reported "C-c d"))
  (let ([programs (getenv "PATH")])
    (putenv "PATH" "/nowhere")
    (answer! "~/c/blank.txt" "~/c/same.txt")
    (check-equal? '("cannot run diff: No such file or directory") (diff-mode-test:reported "C-c d"))
    (putenv "PATH" programs)))

(test "the files asked for start as the current buffer's file, and as the latest backup of the new one"
  (define started '())
  (options:set! ask:file-name-reader
    (lambda (question folder name)
      (set! started (cons (list (files:abbreviated-path folder) name) started))
      (string-append folder name)))
  (write! "c/blank.txt.~2~" "older\n")
  (diff-mode-test:visit! "c/blank.txt")
  (press! "C-c d")
  (check-equal? '(("~/c/" "blank.txt") ("~/c/" "blank.txt.~2~")) (reverse started)))

(test "a backup's original is its name less ~ or .~N~; the latest backup is the one written last"
  (check-equal? '("/x/a.txt" "/x/a.txt" "/a" #f #f "/x/a.~~")
    (map diff-mode:backup-original '("/x/a.txt~" "/x/a.txt.~12~" "/a~" "/x/a.txt" "/x/~" "/x/a.~~~")))
  (write! "b/a.txt" "a")
  (check-equal? #f (diff-mode:latest-backup (path "b/a.txt")))
  (write! "b/a.txt~" "b")
  (write! "b/other.txt~" "b")
  (check-equal? (path "b/a.txt~") (diff-mode:latest-backup (path "b/a.txt")))
  (check-equal? #f (diff-mode:latest-backup (path "nowhere/a.txt"))))

(test "compare-again is in no M-x"
  (check-equal? #f (modes:command-for-view? diff-mode:compare-again (diff-mode-test:view))))

(test "revert-buffer in *Diff* compares again after the plugin is loaded again"
  (let ([files '("~/c/new é.txt" "~/c/old file.txt")])
    (options:set! ask:file-name-reader (lambda (question folder . name) (let ([file (car files)]) (set! files (cdr files)) file)))
    (press! "C-c d"))
  (load-module! '(diff-mode))
  (write! "c/new é.txt" "one\ntwo\n3\n")
  (layout:switch-to-buffer (diff-buffer))
  (press! "C-c g")
  (check-equal? "@@ -1,3 +1,3 @@\n one\n two\n-three\n+3\n" (body (diff-buffer))))
