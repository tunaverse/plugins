(library (chat text)
  (export ended-line lines first-line after-first-line last-line joined trimmed shortened one-line capitalized prefix? suffix?
          with-slash without-slash absolute-path slash-name)
  (import (chezscheme))

  (define (ended-line s)
    (if (and (fx> (string-length s) 0) (char=? (string-ref s (fx- (string-length s) 1)) #\newline)) s (string-append s "\n")))

  (define (line-end s start)
    (let loop ([i start])
      (if (or (fx= i (string-length s)) (char=? (string-ref s i) #\newline)) i (loop (fx+ i 1)))))

  (define (lines s)
    (let loop ([start 0] [found '()])
      (if (fx= start (string-length s))
          (reverse found)
          (let* ([end (line-end s start)] [found (cons (substring s start end) found)])
            (if (fx= end (string-length s)) (reverse found) (loop (fx+ end 1) found))))))

  (define (first-line s) (substring s 0 (line-end s 0)))

  (define (after-first-line s)
    (let ([end (line-end s 0)])
      (if (fx= end (string-length s)) "" (substring s (fx+ end 1) (string-length s)))))

  ;; Output that ends with empty lines says nothing in them.
  (define (last-line s)
    (fold-left (lambda (last line) (if (string=? line "") last line)) "" (lines s)))

  (define (joined strings separator)
    (if (null? strings)
        ""
        (apply string-append (car strings)
          (fold-right (lambda (s rest) (cons* separator s rest)) '() (cdr strings)))))

  (define (trimmed s)
    (let loop ([i 0])
      (cond
        [(and (fx< i (string-length s)) (char-whitespace? (string-ref s i))) (loop (fx+ i 1))]
        [else
         (let back ([j (string-length s)])
           (if (and (fx> j i) (char-whitespace? (string-ref s (fx- j 1)))) (back (fx- j 1)) (substring s i j)))])))

  (define (shortened s n)
    (if (fx> (string-length s) n) (string-append (substring s 0 (fx- n 1)) "…") s))

  (define (one-line s n)
    (let loop ([cs (string->list (trimmed (if (fx> (string-length s) (fx* 2 n)) (substring s 0 (fx* 2 n)) s)))] [acc '()])
      (cond
        [(null? cs) (shortened (list->string (reverse acc)) n)]
        [(not (char-whitespace? (car cs))) (loop (cdr cs) (cons (car cs) acc))]
        [(and (pair? acc) (char=? (car acc) #\space)) (loop (cdr cs) acc)]
        [else (loop (cdr cs) (cons #\space acc))])))

  (define (capitalized s)
    (if (string=? s "") s (string-append (string (char-upcase (string-ref s 0))) (substring s 1 (string-length s)))))

  (define (prefix? part s)
    (let ([n (string-length part)]) (and (fx>= (string-length s) n) (string=? (substring s 0 n) part))))

  (define (suffix? part s)
    (let ([n (string-length s)] [m (string-length part)]) (and (fx>= n m) (string=? (substring s (fx- n m) n) part))))

  (define (slash-ended? s)
    (and (fx> (string-length s) 0) (char=? (string-ref s (fx- (string-length s) 1)) #\/)))

  (define (with-slash dir) (if (slash-ended? dir) dir (string-append dir "/")))

  (define (without-slash dir)
    (if (and (fx> (string-length dir) 1) (slash-ended? dir))
        (without-slash (substring dir 0 (fx- (string-length dir) 1)))
        dir))

  (define (absolute-path folder path)
    (if (and (fx> (string-length path) 0) (char=? (string-ref path 0) #\/)) path (string-append (without-slash folder) "/" path)))

  (define (slash-name text)
    (if (and (fx> (string-length text) 1) (char=? (string-ref text 0) #\/))
        (let loop ([i 1])
          (if (or (fx= i (string-length text)) (char-whitespace? (string-ref text i)))
              (values (substring text 0 i) (trimmed (substring text i (string-length text))))
              (loop (fx+ i 1))))
        (values #f #f))))
