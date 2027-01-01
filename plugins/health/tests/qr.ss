#!tuna
(import (tuna) (test) (health qr))

(define (bits n width)
  (let ([s (number->string n 2)])
    (string-append (make-string (- width (string-length s)) #\0) s)))

;; The tables of ISO/IEC 18004, Annexes C and D.
(test "the words that say the level, the mask and the version are those of the standard"
  (check-equal? '("101010000010010" "101000100100101" "101111001111100" "101101101001011"
                  "100010111111001" "100000011001110" "100111110010111" "100101010100000")
    (map (lambda (mask) (bits (format-bits mask) 15)) (iota 8)))
  (check-equal? '("000111110010010100" "001000010110111100" "101000110001101001")
    (map (lambda (version) (bits (version-bits version) 18)) '(7 8 40))))

;; The worked example of a version 1 symbol at level M that holds HELLO WORLD.
(test "the correction codewords are those of the published example"
  (check-equal? #vu8(196 35 39 119 235 215 231 226 93 23)
    (error-correction #vu8(32 91 11 120 209 114 220 77 67 64 236 17 236 17 236 17) 10)))

(test "the symbol is as large as its bytes need, and no larger symbol than there is"
  (define (side n) (vector-length (qr-encode (make-bytevector n 65))))
  (check-equal? '(21 25 177) (map side '(14 15 2331)))
  (check (guard (c [#t #t]) (qr-encode (make-bytevector 2332 65)) #f)))

(test "a symbol has its three finders, and its path covers the dark modules"
  (let* ([m (qr-encode (string->utf8 "tuna"))]
         [dark (lambda (x y) (bytevector-u8-ref (vector-ref m y) x))])
    (check-equal? '(1 1 1) (list (dark 0 0) (dark 20 0) (dark 0 20)))
    (check-equal? '(0 0 0) (list (dark 7 7) (dark 13 7) (dark 7 13)))
    (check-equal? "M0 0h7v1h-7z" (substring (qr-path m) 0 12))))
