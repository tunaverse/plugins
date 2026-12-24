#!tuna
(plugin (views-test prose))
(import (tuna))

;; Lines no two of which are alike: most of words of many lengths, long
;; enough to take several rows in a view some 600 px wide; every seventh
;; a short one, an empty one, and one long word, which wraps inside it.
(define (line i)
  (cond
    [(= (mod i 7) 3) ""]
    [(= (mod i 7) 5) (format "~a ~a" i (make-string 150 (integer->char (+ 65 (mod i 26)))))]
    [(= (mod i 7) 1) (format "~a short" i)]
    [else (format "~a ~a" i (%words i (+ 20 (mod (* i 13) 40))))]))

(define (%words line n)
  (let loop ([k 0] [acc '()])
    (if (= k n)
        (apply string-append (reverse acc))
        (let ([size (+ 1 (mod (* (+ line 3) (+ k 7) 31) 9))])
          (loop (+ k 1) (cons (string-append (make-string size (integer->char (+ 97 (mod (+ line k) 26)))) " ") acc))))))

(define (text lines)
  (apply string-append (map (lambda (i) (string-append (line (+ i 1)) "\n")) (iota lines))))
