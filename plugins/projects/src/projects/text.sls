(library (projects text)
  (export absolute? with-slash folder-name folder-above last-slash starts-with? index-of)
  (import (chezscheme))

  (define (absolute? v) (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)))

  (define (with-slash folder)
    (let ([n (string-length folder)])
      (if (char=? (string-ref folder (fx- n 1)) #\/) folder (string-append folder "/"))))

  (define (last-slash text before)
    (let loop ([i (fx- before 1)])
      (cond
        [(fx< i 0) #f]
        [(char=? (string-ref text i) #\/) i]
        [else (loop (fx- i 1))])))

  (define (folder-name folder)
    (let ([end (fx- (string-length folder) 1)])
      (substring folder (fx+ (or (last-slash folder end) -1) 1) (fxmax end 0))))

  (define (folder-above folder)
    (cond
      [(last-slash folder (fx- (string-length folder) 1)) => (lambda (slash) (substring folder 0 (fx+ slash 1)))]
      [else "/"]))

  (define (starts-with? s part at)
    (let ([n (string-length part)])
      (and (fx<= (fx+ at n) (string-length s))
           (let loop ([i 0])
             (or (fx= i n)
                 (and (char=? (string-ref s (fx+ at i)) (string-ref part i)) (loop (fx+ i 1))))))))

  (define (index-of s part from)
    (let loop ([i from])
      (and (fx<= (fx+ i (string-length part)) (string-length s))
           (if (starts-with? s part i) i (loop (fx+ i 1)))))))
