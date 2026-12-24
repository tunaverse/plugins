#!tuna
(import (tuna) (test) (test-runner) (files paths) (files attributes) (files reading) (files order) (files-test))

(define (in-order before? . names) (list-sort before? names))

(define (kept? before? . names) (equal? names (list-sort before? (reverse names))))

(test "name<? orders without regard to case, then capitals first, and numbers digit by digit"
  (check-equal? '("a" "B" "b" "file10" "file2") (in-order name<? "file2" "b" "file10" "B" "a")))

(test "numbered-name<? orders numbers in names by their value, wherever they stand"
  (check (kept? numbered-name<? "file1.txt" "file2.txt" "file10.txt" "file100.txt"))
  (check (kept? numbered-name<? "1" "2" "10" "11 b" "20"))
  (check (kept? numbered-name<? "a1b2" "a1b10" "a2b1" "a10b1"))
  (check (kept? numbered-name<? "2024-9-30" "2024-10-1"))
  (check (kept? numbered-name<? "file" "file.txt" "file1" "filename")))

(test "of numbers of one value the one with fewer leading zeros is first, unless the names differ further on"
  (check (kept? numbered-name<? "file1" "file01" "file001" "file2"))
  (check (kept? numbered-name<? "0" "00" "01" "2"))
  (check (kept? numbered-name<? "v01a" "v1b" "v001c")))

(test "case tells names apart only when nothing else does"
  (check (kept? numbered-name<? "FILE2" "file2" "File10" "file10"))
  (check (kept? numbered-name<? "a1" "B1" "b2" "B10")))

(test "digits of any count are compared as numbers"
  (let ([long (make-string 5000 #\9)])
    (check (kept? numbered-name<? (string-append "n" long) (string-append "n1" (make-string 5000 #\0))))
    (check (kept? numbered-name<? (string-append "n" long "a") (string-append "n" long "b")))
    (check (kept? numbered-name<? "n1" (string-append "n" (make-string 5000 #\0) "2")))))

(test "names of other scripts are in the order of their characters, with the numbers among them by value"
  (check (kept? numbered-name<? "z" "é2" "é10" "中文2" "中文10"))
  (check (kept? numbered-name<? "Éa1" "éa2" "Éa10")))

(test "it is a strict order: of two names one is first, and never both, and first goes on to the third"
  (let ([names '("a" "A" "a1" "a01" "a001" "a1b" "a01b" "a1B" "a10" "a2" "0" "00" "1a" "01A" "" "a " "a-1" "a.1" "é1" "É01")])
    (for-each
      (lambda (a)
        (for-each
          (lambda (b)
            (check-equal? (not (string=? a b)) (not (eq? (not (numbered-name<? a b)) (not (numbered-name<? b a)))))
            (for-each (lambda (c) (when (and (numbered-name<? a b) (numbered-name<? b c)) (check (numbered-name<? a c)))) names))
          names))
      names)))

(files-test:folder! "~/o")
(files-test:folder! "~/o/dir")
(files-test:write-text! "~/o/f10.b" "1")
(files-test:write-text! "~/o/f2.b" "123")
(files-test:write-text! "~/o/f1.a" "1")
(files-test:write-text! "~/o/.hidden" "12")

(define entries
  (remp (lambda (e) (member (listed-name e) '("." "..")))
        (vector->list (folder-read-entries (read-folder (string-append (true-path "~/o") "/"))))))

(define (names sorting reverse? folder? before?) (map listed-name (ordered entries sorting reverse? folder? before?)))

(test "ordered takes the order, whether to reverse it, which entries are folders to put first, and how names compare"
  (check-equal? '(".hidden" "dir" "f1.a" "f10.b" "f2.b") (names 'name #f #f name<?))
  (check-equal? '(".hidden" "dir" "f1.a" "f2.b" "f10.b") (names 'name #f #f numbered-name<?))
  (check-equal? '("dir" "f10.b" "f2.b" "f1.a" ".hidden") (names 'name #t listed-folder? numbered-name<?))
  (check-equal? '("dir" ".hidden" "f1.a" "f2.b" "f10.b") (names 'extension #f listed-folder? numbered-name<?))
  (check-equal? '("dir" "f2.b" ".hidden" "f1.a" "f10.b") (names 'size #f listed-folder? numbered-name<?)))
