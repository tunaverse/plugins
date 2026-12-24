(library (rich-text picture)
  (export picture-facts most-picture-points picture-points-fit?)
  (import (chezscheme))

  ;; A browser takes four bytes for each point it draws, and a file of 50 kB
  ;; can hold 400 million of them.
  (define most-picture-points 50000000)

  (define most-points-drawn 300000000)

  ;; Whether a page that draws DRAWN points can draw a picture of POINTS too.
  (define (picture-points-fit? points drawn)
    (and (<= points most-picture-points) (<= (+ drawn points) most-points-drawn)))

  (define (byte bytes i) (bytevector-u8-ref bytes i))

  (define (holds? bytes i . expected)
    (and (fx<= (fx+ i (length expected)) (bytevector-length bytes))
         (let loop ([i i] [expected expected])
           (or (null? expected) (and (fx= (byte bytes i) (car expected)) (loop (fx+ i 1) (cdr expected)))))))

  (define (text-at? bytes i text) (apply holds? bytes i (map char->integer (string->list text))))

  (define (reaches? bytes end) (fx<= end (bytevector-length bytes)))

  (define (big bytes i n) (bytevector-uint-ref bytes i (endianness big) n))

  (define (little bytes i n) (bytevector-uint-ref bytes i (endianness little) n))

  (define (sized type width height)
    (if (and (> width 0) (> height 0)) (values type width height) (values type #f #f)))

  (define (png bytes)
    (if (and (text-at? bytes 12 "IHDR") (reaches? bytes 24))
        (sized "image/png" (big bytes 16 4) (big bytes 20 4))
        (values "image/png" #f #f)))

  ;; A browser draws a GIF as large as its first frame where that reaches
  ;; past the size it begins with.
  (define (gif bytes)
    (define (table-size flags) (if (fxlogbit? 7 flags) (fx* 3 (fxsll 1 (fx+ 1 (fxlogand flags 7)))) 0))
    (define (after-blocks i) (and (reaches? bytes (fx+ i 1)) (let ([n (byte bytes i)]) (if (fx= n 0) (fx+ i 1) (after-blocks (fx+ i 1 n))))))
    (if (reaches? bytes 13)
        (let ([width (little bytes 6 2)] [height (little bytes 8 2)])
          (let loop ([i (fx+ 13 (table-size (byte bytes 10)))])
            (cond
              [(not (and i (reaches? bytes (fx+ i 10)))) (sized "image/gif" width height)]
              [(holds? bytes i #x21) (loop (after-blocks (fx+ i 2)))]
              [(holds? bytes i #x2c)
               (sized "image/gif" (max width (+ (little bytes (fx+ i 1) 2) (little bytes (fx+ i 5) 2)))
                 (max height (+ (little bytes (fx+ i 3) 2) (little bytes (fx+ i 7) 2))))]
              [else (sized "image/gif" width height)])))
        (values "image/gif" #f #f)))

  (define (webp bytes)
    (define (low-14 n) (bitwise-and n #x3fff))
    (cond
      [(not (reaches? bytes 30)) (values "image/webp" #f #f)]
      [(text-at? bytes 12 "VP8X") (sized "image/webp" (+ (little bytes 24 3) 1) (+ (little bytes 27 3) 1))]
      [(and (text-at? bytes 12 "VP8L") (holds? bytes 20 #x2f))
       (let ([bits (little bytes 21 4)])
         (sized "image/webp" (+ (low-14 bits) 1) (+ (low-14 (bitwise-arithmetic-shift-right bits 14)) 1)))]
      [(and (text-at? bytes 12 "VP8 ") (holds? bytes 23 #x9d #x01 #x2a))
       (sized "image/webp" (low-14 (little bytes 26 2)) (low-14 (little bytes 28 2)))]
      [else (values "image/webp" #f #f)]))

  ;; A camera held upright writes its picture on its side and says so in
  ;; the Exif data, by which every browser turns it.
  (define (on-its-side? bytes start end)
    (let ([order (cond [(text-at? bytes start "II") (endianness little)] [(text-at? bytes start "MM") (endianness big)] [else #f])])
      (define (number i n) (if (fx<= (fx+ i n) end) (bytevector-uint-ref bytes i order n) 0))
      (and order
           (let* ([directory (+ start (number (fx+ start 4) 4))]
                  [entries (if (< directory end) (number directory 2) 0)])
             (let loop ([n 0])
               (let ([entry (+ directory 2 (* n 12))])
                 (and (< n entries)
                      (< entry end)
                      (if (= (number entry 2) #x0112) (<= 5 (number (+ entry 8) 2) 8) (loop (+ n 1))))))))))

  (define (jpeg bytes)
    (let loop ([i 2] [side? #f])
      (cond
        [(not (and (reaches? bytes (fx+ i 4)) (holds? bytes i #xff))) (values "image/jpeg" #f #f)]
        [(holds? bytes (fx+ i 1) #xff) (loop (fx+ i 1) side?)]
        [else
         (let* ([marker (byte bytes (fx+ i 1))] [end (fx+ i 2 (big bytes (fx+ i 2) 2))])
           (cond
             [(and (fx<= #xc0 marker #xcf) (not (memv marker '(#xc4 #xc8 #xcc))) (reaches? bytes (fx+ i 9)))
              (let ([height (big bytes (fx+ i 5) 2)] [width (big bytes (fx+ i 7) 2)])
                (if side? (sized "image/jpeg" height width) (sized "image/jpeg" width height)))]
             [(or (fx= marker #xda) (not (reaches? bytes end))) (values "image/jpeg" #f #f)]
             [(and (fx= marker #xe1) (text-at? bytes (fx+ i 4) "Exif\x0;\x0;"))
              (loop end (on-its-side? bytes (fx+ i 10) end))]
             [else (loop end side?)]))])))

  (define (picture-facts bytes)
    (unless (bytevector? bytes) (assertion-violation 'picture-facts "not a bytevector" bytes))
    (cond
      [(holds? bytes 0 #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a) (png bytes)]
      [(holds? bytes 0 #xff #xd8 #xff) (jpeg bytes)]
      [(or (text-at? bytes 0 "GIF87a") (text-at? bytes 0 "GIF89a")) (gif bytes)]
      [(and (text-at? bytes 0 "RIFF") (text-at? bytes 8 "WEBP")) (webp bytes)]
      [else (values #f #f #f)])))
