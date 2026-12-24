(import (tuna) (test) (test-runner) (buffers) (files) (files attributes) (files-test))

(define c-geteuid (begin (load-shared-object #f) (foreign-procedure "geteuid" () unsigned-32)))

(define (inode path) (file-attributes-inode (read-file-attributes (files-test:expand path))))

;; Whether the file is the one it was after a save, and its text.
(define (saved path)
  (let ([was (inode path)] [b (files:visit path)])
    (buffers:replace! b 1 1 "new ")
    (files:save-buffer b)
    (list (= was (inode path)) (files-test:read-text path) (buffers:modified? b))))

(files-test:folder! "~/open")
(files-test:write-text! "~/open/a.txt" "a\n")

(test "a file whose folder takes a new file is saved by a rename, which leaves the old text or the new whatever happens"
  (check-equal? '(#f "new a\n" #f) (saved "~/open/a.txt"))
  (check-equal? '("a.txt") (files-test:folder-files "~/open")))

(if (zero? (c-geteuid))
    (test-runner:skip-test "a file in a folder that takes no new file" "root may write any folder")
    (test "a file that may be written in a folder that takes no new file is saved in place"
      (files-test:folder! "~/closed")
      (files-test:write-text! "~/closed/a.txt" "a\n")
      (files-test:set-mode! "~/closed" #o500)
      (let ([result (saved "~/closed/a.txt")])
        (files-test:set-mode! "~/closed" #o700)
        (check-equal? '(#t "new a\n" #f) result)
        (check-equal? '("a.txt") (files-test:folder-files "~/closed")))))
