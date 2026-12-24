#!tuna
(import (tuna) (test) (rich-text picture))

(define (bytes . hex)
  (let ([hex (apply string-append hex)])
    (u8-list->bytevector (map (lambda (i) (string->number (substring hex (* 2 i) (* 2 (+ i 1))) 16)) (iota (quotient (string-length hex) 2))))))

(define (facts bytes) (let-values ([(type width height) (picture-facts bytes)]) (list type width height)))

;; Each is the start of a file of 7 pixels by 5 that ImageMagick or ffmpeg
;; wrote, up to where its size stands.
(define png (bytes "89504e470d0a1a0a0000000d4948445200000007000000050103000000b354649b"))
(define gif (bytes "47494638396107000500f00000"))
(define webp (bytes "524946463c000000574542505650382030000000d001009d012a070005000200"))
(define lossless-webp (bytes "524946461c000000574542505650384c0f0000002f060001000710fd8ffe0722a2ff0100"))
(define clear-webp (bytes "524946466000000057454250565038580a00000010000000060000040000414c5048"))

(define jpeg-start "ffd8")
(define jfif "ffe000104a46494600010100000000000000")
(define baseline "ffc00011080005000703011100021101031101ffda")
(define progressive "ffc20011080005000703011100021101031101ffda")

(define (exif order orientation)
  (if (eq? order 'little)
      (format "ffe1002e45786966000049492a000800000002000f01030001000000000000001201030001000000~2,'0x00000000000000" orientation)
      (format "ffe1002e4578696600004d4d002a000000080002010f00030000000100000000011200030000000100~2,'0x000000000000" orientation)))

(test "PNG, GIF, WebP and JPEG tell their type and size by their bytes"
  (check-equal? '("image/png" 7 5) (facts png))
  (check-equal? '("image/gif" 7 5) (facts gif))
  (check-equal? '(("image/webp" 7 5) ("image/webp" 7 5) ("image/webp" 7 5)) (map facts (list webp lossless-webp clear-webp)))
  (check-equal? '(("image/jpeg" 7 5) ("image/jpeg" 7 5))
    (map (lambda (frame) (facts (bytes jpeg-start jfif frame))) (list baseline progressive))))

(test "a JPEG its camera turned on its side is as wide as it is high in the file"
  (for-each
    (lambda (order)
      (check-equal? '(("image/jpeg" 7 5) ("image/jpeg" 7 5) ("image/jpeg" 5 7) ("image/jpeg" 5 7))
        (map (lambda (orientation) (facts (bytes jpeg-start jfif (exif order orientation) baseline))) '(1 3 6 8))))
    '(little big)))

(test "bytes that end early or say nothing sensible have a type and no size, and those of no picture neither"
  (for-each
    (lambda (whole)
      (let ([type (car (facts whole))])
        (for-each
          (lambda (n)
            (let ([found (facts (bytevector-truncate! (bytevector-copy whole) n))])
              (check (member found (list '(#f #f #f) (list type #f #f) (facts whole))))))
          (iota (bytevector-length whole)))))
    (list png gif webp lossless-webp clear-webp (bytes jpeg-start jfif (exif 'little 6) baseline) (bytes jpeg-start (exif 'big 8) progressive)))
  (check-equal? '("image/jpeg" #f #f) (facts (bytes jpeg-start "ffe00000" jfif)))
  (check-equal? '("image/gif" #f #f) (facts (bytes "47494638396100000500")))
  (check-equal? '(#f #f #f) (facts (string->utf8 "<svg width='7' height='5'/>")))
  (check-equal? '(#f #f #f) (facts #vu8())))

(test "a picture fits by its own points and by those drawn beside it"
  (check-equal? '(#t #f #t #f)
    (map picture-points-fit? (list most-picture-points (+ 1 most-picture-points) 1000000 1000001) '(0 0 299000000 299000000))))

(define (gif width height . more) (apply bytevector (append (map char->integer (string->list "GIF89a")) (list width 0 height 0) more)))

(test "a GIF is as large as its first frame where that reaches past the size it begins with"
  (check-equal? '("image/gif" 7 5) (facts (gif 7 5 0 0 0)))
  (check-equal? '("image/gif" 7 5) (facts (gif 7 5 0 0 0 #x2c 0 0 0 0 3 0 2 0 0)))
  (check-equal? '("image/gif" 1034 5) (facts (gif 7 5 #x80 0 0 1 2 3 4 5 6 #x21 #xf9 4 0 0 0 0 0 #x2c 10 0 0 0 0 4 2 0 0)))
  (check-equal? '("image/gif" 7 5) (facts (gif 7 5 0 0 0 #x21 #xf9 200 0))))
