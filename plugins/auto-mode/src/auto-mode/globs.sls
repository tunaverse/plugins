(library (auto-mode globs)
  (export glob? best-glob)
  (import (chezscheme))

  (define (any-character? wanted? s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (and (fx< i n) (or (wanted? (string-ref s i)) (loop (fx+ i 1)))))))

  (define (wild? c) (or (char=? c #\*) (char=? c #\?)))

  (define (slash? c) (char=? c #\/))

  (define (glob? pattern) (any-character? (lambda (c) (or (wild? c) (slash? c))) pattern))

  (define (plain-length glob)
    (let ([n (string-length glob)])
      (let loop ([i 0] [count 0])
        (cond
          [(fx= i n) count]
          [(wild? (string-ref glob i)) (loop (fx+ i 1) count)]
          [else (loop (fx+ i 1) (fx+ count 1))]))))

  (define (part-matches? glob text)
    (let ([g (string-length glob)] [n (string-length text)])
      (let loop ([i 0] [j 0] [star #f] [star-j 0])
        (cond
          [(fx= i g)
           (or (fx= j n)
               (and star (fx< star-j n) (loop (fx+ star 1) (fx+ star-j 1) star (fx+ star-j 1))))]
          [(char=? (string-ref glob i) #\*) (loop (fx+ i 1) j i j)]
          [(and (fx< j n) (or (char=? (string-ref glob i) #\?) (char=? (string-ref glob i) (string-ref text j))))
           (loop (fx+ i 1) (fx+ j 1) star star-j)]
          [(and star (fx< star-j n)) (loop (fx+ star 1) (fx+ star-j 1) star (fx+ star-j 1))]
          [else #f]))))

  (define (split-parts s)
    (let loop ([i (fx- (string-length s) 1)] [end (string-length s)] [acc '()])
      (cond
        [(fx< i 0) (cons (substring s 0 end) acc)]
        [(char=? (string-ref s i) #\/) (loop (fx- i 1) i (cons (substring s (fx+ i 1) end) acc))]
        [else (loop (fx- i 1) end acc)])))

  (define (matches? glob name-parts)
    (let* ([parts (if (any-character? slash? glob) (split-parts glob) (list glob))] [k (length parts)] [n (length name-parts)])
      (and (fx<= k n) (for-all part-matches? parts (list-tail name-parts (fx- n k))))))

  (define (best-glob patterns name)
    (let ([name-parts (split-parts name)])
      (let loop ([patterns patterns] [best #f] [best-length -1])
        (if (null? patterns)
            best
            (let ([pattern (caar patterns)])
              (if (and (string? pattern) (glob? pattern) (matches? pattern name-parts) (fx> (plain-length pattern) best-length))
                  (loop (cdr patterns) (car patterns) (plain-length pattern))
                  (loop (cdr patterns) best best-length))))))))
