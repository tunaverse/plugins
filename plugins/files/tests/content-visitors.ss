#!tuna
(import (tuna) (test) (hooks) (buffers) (files) (files-test))

(define asked '())
(define other (buffers:make "opened otherwise" ""))

(define (visitor path start)
  (set! asked (cons (list (path-last path) (bytevector-length start)) asked))
  (and (> (bytevector-length start) 2) (= 0 (bytevector-u8-ref start 0)) other))

(hooks:add! files:content-visitors visitor)

(test "an entry of files:content-visitors gets a file's path and first bytes and may open it, with no question about binary files"
  (files-test:write-bytes! "~/data.bin" (make-bytevector 100000 0))
  (check (eq? other (files:visit "~/data.bin")))
  (check-equal? '(("data.bin" #t)) (map (lambda (e) (list (car e) (<= 1024 (cadr e) 100000))) asked)))

(test "a file every entry returns #f for is visited as text, and one with a buffer is not asked about again"
  (set! asked '())
  (files-test:write-text! "~/a.txt" "text\n")
  (let ([b (files:visit "~/a.txt")])
    (check-equal? "text\n" (files-test:text b))
    (check (eq? b (files:visit "~/a.txt")))
    (check-equal? '(("a.txt" 5)) asked)))

(test "files:visit-literally asks no entry, nor is one asked about a new file"
  (set! asked '())
  (check-equal? 100000 (string-length (files-test:text (files:visit-literally "~/data.bin"))))
  (files:visit "~/none.bin")
  (check-equal? '() asked))
