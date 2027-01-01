(library (health qr)
  (export qr-encode qr-path error-correction format-bits version-bits)
  (import (chezscheme))

  ;; A QR code of ISO/IEC 18004 in byte mode at error correction level M,
  ;; which restores 15% of a damaged symbol. A matrix is a vector of rows,
  ;; each a bytevector with 1 for a dark module.

  (define %ecc-per-block
    '#(10 16 26 18 24 16 18 22 22 26 30 22 22 24 24 28 28 26 26 26 26 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28))

  (define %blocks
    '#(1 1 1 2 2 4 4 4 5 5 5 8 9 9 10 10 11 13 14 16 17 17 18 20 21 23 25 26 28 29 31 33 35 37 38 40 43 45 47 49))

  ;; The modules of a version left for codewords, function patterns taken out.
  (define (%raw-modules version)
    (let* ([base (+ (* (+ (* 16 version) 128) version) 64)]
           [alignments (+ (div version 7) 2)]
           [base (if (>= version 2) (- base (- (* (- (* 25 alignments) 10) alignments) 55)) base)])
      (if (>= version 7) (- base 36) base)))

  (define (%data-codewords version)
    (- (div (%raw-modules version) 8)
       (* (vector-ref %ecc-per-block (- version 1)) (vector-ref %blocks (- version 1)))))

  (define (%length-bits version) (if (<= version 9) 8 16))

  (define (%version-for bytes)
    (let loop ([v 1])
      (cond
        [(> v 40) (assertion-violation 'health/qr-encode "too long for a QR code" (bytevector-length bytes))]
        [(<= (+ 4 (%length-bits v) (* 8 (bytevector-length bytes))) (* 8 (%data-codewords v))) v]
        [else (loop (+ v 1))])))

  (define (%data bytes version)
    (let* ([capacity (%data-codewords version)]
           [out (make-bytevector capacity 0)]
           [at 0])
      (define (put! value bits)
        (do ([i (- bits 1) (- i 1)]) ((< i 0))
          (when (fxbit-set? value i)
            (let ([byte (div at 8)])
              (bytevector-u8-set! out byte (fxior (bytevector-u8-ref out byte) (fxsll 1 (- 7 (mod at 8)))))))
          (set! at (+ at 1))))
      (put! 4 4)
      (put! (bytevector-length bytes) (%length-bits version))
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length bytes))) (put! (bytevector-u8-ref bytes i) 8))
      (put! 0 (min 4 (- (* 8 capacity) at)))
      (do ([byte (div (+ at 7) 8) (+ byte 1)] [pad 236 (if (= pad 236) 17 236)])
          ((= byte capacity))
        (bytevector-u8-set! out byte pad))
      out))

  ;; Arithmetic in the field of 256 elements under x^8+x^4+x^3+x^2+1.
  (define (%times a b)
    (let loop ([i 7] [z 0])
      (if (< i 0)
          z
          (let* ([z (fxxor (fxsll z 1) (* (fxsrl z 7) #x11d))]
                 [z (fxxor z (* (fxand (fxsrl b i) 1) a))])
            (loop (- i 1) z)))))

  (define (%divisor degree)
    (let ([out (make-bytevector degree 0)])
      (bytevector-u8-set! out (- degree 1) 1)
      (let loop ([i 0] [root 1])
        (when (< i degree)
          (do ([j 0 (+ j 1)]) ((= j degree))
            (bytevector-u8-set! out j
              (fxxor (%times (bytevector-u8-ref out j) root)
                (if (< (+ j 1) degree) (bytevector-u8-ref out (+ j 1)) 0))))
          (loop (+ i 1) (%times root 2))))
      out))

  (define (error-correction data count)
    "Returns the COUNT Reed-Solomon codewords of the bytevector DATA."
    (let ([divisor (%divisor count)]
          [rest (make-bytevector count 0)])
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length data)) rest)
        (let ([factor (fxxor (bytevector-u8-ref data i) (bytevector-u8-ref rest 0))])
          (bytevector-copy! rest 1 rest 0 (- count 1))
          (bytevector-u8-set! rest (- count 1) 0)
          (do ([j 0 (+ j 1)]) ((= j count))
            (bytevector-u8-set! rest j (fxxor (bytevector-u8-ref rest j) (%times (bytevector-u8-ref divisor j) factor))))))))

  ;; The data is parted into blocks, the last ones a codeword longer, and the
  ;; blocks' codewords are dealt out in turn so that damage is spread.
  (define (%codewords data version)
    (let* ([blocks (vector-ref %blocks (- version 1))]
           [ecc (vector-ref %ecc-per-block (- version 1))]
           [total (div (%raw-modules version) 8)]
           [short (- blocks (mod total blocks))]
           [short-length (- (div total blocks) ecc)]
           [parts (let loop ([i 0] [at 0] [out '()])
                    (if (= i blocks)
                        (reverse out)
                        (let* ([length (+ short-length (if (< i short) 0 1))]
                               [part (make-bytevector length)])
                          (bytevector-copy! data at part 0 length)
                          (loop (+ i 1) (+ at length) (cons (cons part (error-correction part ecc)) out)))))]
           [out (make-bytevector total)])
      (let ([at 0])
        (define (deal! pick length)
          (do ([i 0 (+ i 1)]) ((= i length))
            (for-each (lambda (part)
                        (let ([bytes (pick part)])
                          (when (< i (bytevector-length bytes))
                            (bytevector-u8-set! out at (bytevector-u8-ref bytes i))
                            (set! at (+ at 1)))))
              parts)))
        (deal! car (+ short-length 1))
        (deal! cdr ecc))
      out))

  (define (format-bits mask)
    "Returns the 15 bits that say level M and MASK."
    (let loop ([i 0] [rest mask])
      (if (< i 10)
          (loop (+ i 1) (fxxor (fxsll rest 1) (* (fxsrl rest 9) #x537)))
          (fxxor (fxior (fxsll mask 10) rest) #x5412))))

  (define (version-bits version)
    "Returns the 18 bits that say VERSION."
    (let loop ([i 0] [rest version])
      (if (< i 12)
          (loop (+ i 1) (fxxor (fxsll rest 1) (* (fxsrl rest 11) #x1f25)))
          (fxior (fxsll version 12) rest))))

  (define (%alignments version size)
    (if (= version 1)
        '()
        (let* ([n (+ (div version 7) 2)]
               [step (if (= version 32) 26 (* 2 (div (+ (* 4 version) 4 (* 2 n) -3) (- (* 2 n) 2))))])
          (cons 6 (let loop ([i 1] [at (- size 7)] [out '()])
                    (if (= i n) out (loop (+ i 1) (- at step) (cons at out))))))))

  (define (%matrix size) (let ([rows (make-vector size)])
                           (do ([y 0 (+ y 1)]) ((= y size) rows) (vector-set! rows y (make-bytevector size 0)))))

  (define (%get m x y) (bytevector-u8-ref (vector-ref m y) x))
  (define (%set! m x y v) (bytevector-u8-set! (vector-ref m y) x v))

  (define (%format! m taken size mask)
    (let ([bits (format-bits mask)])
      (define (put! x y i) (%set! m x y (if (fxbit-set? bits i) 1 0)) (%set! taken x y 1))
      (do ([i 0 (+ i 1)]) ((= i 6)) (put! 8 i i))
      (put! 8 7 6)
      (put! 8 8 7)
      (put! 7 8 8)
      (do ([i 9 (+ i 1)]) ((= i 15)) (put! (- 14 i) 8 i))
      (do ([i 0 (+ i 1)]) ((= i 8)) (put! (- size 1 i) 8 i))
      (do ([i 8 (+ i 1)]) ((= i 15)) (put! 8 (+ (- size 15) i) i))
      (%set! m 8 (- size 8) 1)
      (%set! taken 8 (- size 8) 1)))

  ;; The finder, timing and alignment patterns, and the places of the format
  ;; and version, which TAKEN marks so that no codeword goes there.
  (define (%function-patterns m taken version size)
    (define (put! x y dark?)
      (when (and (< -1 x size) (< -1 y size))
        (%set! m x y (if dark? 1 0))
        (%set! taken x y 1)))
    (do ([i 0 (+ i 1)]) ((= i size))
      (put! 6 i (even? i))
      (put! i 6 (even? i)))
    (for-each (lambda (centre)
                (do ([dy -4 (+ dy 1)]) ((> dy 4))
                  (do ([dx -4 (+ dx 1)]) ((> dx 4))
                    (let ([far (max (abs dx) (abs dy))])
                      (put! (+ (car centre) dx) (+ (cdr centre) dy) (and (not (= far 2)) (not (= far 4))))))))
      (list (cons 3 3) (cons (- size 4) 3) (cons 3 (- size 4))))
    (let* ([at (%alignments version size)] [last (and (pair? at) (car (last-pair at)))])
      (for-each
        (lambda (x)
          (for-each
            (lambda (y)
              (unless (or (and (= x 6) (= y 6)) (and (= x 6) (eqv? y last)) (and (eqv? x last) (= y 6)))
                (do ([dy -2 (+ dy 1)]) ((> dy 2))
                  (do ([dx -2 (+ dx 1)]) ((> dx 2))
                    (put! (+ x dx) (+ y dy) (not (= (max (abs dx) (abs dy)) 1)))))))
            at))
        at))
    (%format! m taken size 0)
    (when (>= version 7)
      (let ([bits (version-bits version)])
        (do ([i 0 (+ i 1)]) ((= i 18))
          (let ([dark? (fxbit-set? bits i)] [a (+ (- size 11) (mod i 3))] [b (div i 3)])
            (put! a b dark?)
            (put! b a dark?))))))

  ;; Two columns at a time from the right, up and down by turns.
  (define (%codewords! m taken size data)
    (let ([bits (* 8 (bytevector-length data))] [i 0])
      (let columns ([right (- size 1)])
        (when (>= right 1)
          (let ([right (if (= right 6) 5 right)])
            (do ([vertical 0 (+ vertical 1)]) ((= vertical size))
              (do ([j 0 (+ j 1)]) ((= j 2))
                (let* ([x (- right j)]
                       [y (if (= (fxand (+ right 1) 2) 0) (- size 1 vertical) vertical)])
                  (when (and (= (%get taken x y) 0) (< i bits))
                    (%set! m x y (if (fxbit-set? (bytevector-u8-ref data (div i 8)) (- 7 (mod i 8))) 1 0))
                    (set! i (+ i 1))))))
            (columns (- right 2)))))))

  (define (%masked? mask x y)
    (case mask
      [(0) (= (mod (+ x y) 2) 0)]
      [(1) (= (mod y 2) 0)]
      [(2) (= (mod x 3) 0)]
      [(3) (= (mod (+ x y) 3) 0)]
      [(4) (= (mod (+ (div x 3) (div y 2)) 2) 0)]
      [(5) (= (+ (mod (* x y) 2) (mod (* x y) 3)) 0)]
      [(6) (= (mod (+ (mod (* x y) 2) (mod (* x y) 3)) 2) 0)]
      [else (= (mod (+ (mod (+ x y) 2) (mod (* x y) 3)) 2) 0)]))

  (define (%mask! m taken size mask)
    (do ([y 0 (+ y 1)]) ((= y size))
      (do ([x 0 (+ x 1)]) ((= x size))
        (when (and (= (%get taken x y) 0) (%masked? mask x y))
          (%set! m x y (- 1 (%get m x y)))))))

  ;; The score of the standard's four features that make a symbol hard to
  ;; read: runs, blocks, shapes like a finder and an uneven share of dark.
  (define (%penalty m size)
    (let ([score 0] [dark 0])
      (define (line! at)
        (let loop ([i 1] [run 1] [before (at 0)] [window (at 0)])
          (cond
            [(= i size) (when (>= run 5) (set! score (+ score (- run 2))))]
            [else
             (let* ([v (at i)] [window (fxand (fxior (fxsll window 1) v) #x7ff)])
               (when (and (>= i 10) (or (= window #x5d0) (= window #x05d))) (set! score (+ score 40)))
               (cond
                 [(= v before) (loop (+ i 1) (+ run 1) before window)]
                 [else
                  (when (>= run 5) (set! score (+ score (- run 2))))
                  (loop (+ i 1) 1 v window)]))])))
      (do ([y 0 (+ y 1)]) ((= y size))
        (line! (lambda (x) (%get m x y)))
        (line! (lambda (x) (%get m y x)))
        (do ([x 0 (+ x 1)]) ((= x size))
          (when (= (%get m x y) 1) (set! dark (+ dark 1)))
          (when (and (< x (- size 1)) (< y (- size 1))
                     (= (%get m x y) (%get m (+ x 1) y) (%get m x (+ y 1)) (%get m (+ x 1) (+ y 1))))
            (set! score (+ score 3)))))
      (let ([total (* size size)])
        (+ score (* 10 (max 0 (- (div (+ (abs (- (* 20 dark) (* 10 total))) total -1) total) 1)))))))

  (define (qr-encode bytes)
    "Returns the matrix of the QR code that holds BYTES, without the quiet zone about it."
    (let* ([version (%version-for bytes)]
           [size (+ (* 4 version) 17)]
           [m (%matrix size)]
           [taken (%matrix size)])
      (%function-patterns m taken version size)
      (%codewords! m taken size (%codewords (%data bytes version) version))
      (let loop ([mask 0] [best 0] [least #f])
        (if (< mask 8)
            (begin
              (%mask! m taken size mask)
              (%format! m taken size mask)
              (let ([score (%penalty m size)])
                (%mask! m taken size mask)
                (if (or (not least) (< score least))
                    (loop (+ mask 1) mask score)
                    (loop (+ mask 1) best least))))
            (begin
              (%mask! m taken size best)
              (%format! m taken size best)
              m)))))

  (define (qr-path matrix)
    "The SVG path data of the dark modules of MATRIX, one unit each."
    (let-values ([(port text) (open-string-output-port)])
      (do ([y 0 (+ y 1)]) ((= y (vector-length matrix)))
        (let ([row (vector-ref matrix y)])
          (let loop ([x 0])
            (when (< x (bytevector-length row))
              (if (= (bytevector-u8-ref row x) 0)
                  (loop (+ x 1))
                  (let end ([to x])
                    (if (and (< to (bytevector-length row)) (= (bytevector-u8-ref row to) 1))
                        (end (+ to 1))
                        (begin
                          (fprintf port "M~a ~ah~av1h-~az" x y (- to x) (- to x))
                          (loop to)))))))))
      (text))))
