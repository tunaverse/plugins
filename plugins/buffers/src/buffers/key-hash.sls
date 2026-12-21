(library (buffers key-hash)
  (export key-hash)
  (import (chezscheme))

  (define mask (fx- (fxsll 1 35) 1))

  (define (mix h n) (fxlogand (fx* (fxlogxor h n) 16777619) mask))

  (define (mix-string h s)
    (let ([n (string-length s)])
      (let loop ([i 0] [h h])
        (if (fx= i n) h (loop (fx+ i 1) (mix h (char->integer (string-ref s i))))))))

  ;; equal-hash and string-hash read only some of a long string's
  ;; characters, so paths that differ in the middle, as numbered files'
  ;; do, share a hash and a table of them is searched one by one.
  (define (key-hash key)
    (let walk ([key key] [h 2166136261])
      (cond
        [(string? key) (mix-string h key)]
        [(pair? key) (walk (cdr key) (walk (car key) (mix h 1)))]
        [(vector? key) (vector-fold-hash key (mix h 2) walk)]
        [else (mix h (fxlogand (equal-hash key) mask))])))

  (define (vector-fold-hash v h walk)
    (let ([n (vector-length v)])
      (let loop ([i 0] [h h])
        (if (fx= i n) h (loop (fx+ i 1) (walk (vector-ref v i) h)))))))
