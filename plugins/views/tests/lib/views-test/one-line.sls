#!tuna
(plugin (views-test one-line))
(import (tuna))

;; N characters of numbered words with no line break, so that no
;; stretch of sixteen characters comes twice: a reading of the page
;; that finds which part of a line the page holds finds it by its text.
(define (text n)
  (unless (and (fixnum? n) (fx>= n 0))
    (assertion-violation 'views-test/one-line:text "not a count of characters" n))
  (let ([p (open-output-string)])
    (let loop ([i 0] [size 0])
      (when (fx< size n)
        (let ([word (string-append "w" (number->string i) " ")])
          (put-string p word)
          (loop (fx+ i 1) (fx+ size (string-length word))))))
    (substring (get-output-string p) 0 n)))
