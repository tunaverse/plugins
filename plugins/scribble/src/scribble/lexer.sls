(library (scribble lexer)
  (export page-header)
  (import (chezscheme) (at-syntax lexer))

  (define (prefix? prefix s i)
    (let ([n (string-length prefix)])
      (and (fx<= (fx+ i n) (string-length s)) (string=? prefix (substring s i (fx+ i n))))))

  ;; Racket reads a file by its #lang line, which ; comments may precede.
  ;; A Scribble language's text is a page; another's, as of a .scrbl of
  ;; #lang racket/base, is code.
  (define (page-header text)
    (let ([n (string-length text)])
      (define (line-end i)
        (if (or (fx= i n) (char=? (string-ref text i) #\newline)) i (line-end (fx+ i 1))))
      (let loop ([i 0] [pieces '()])
        (cond
          [(fx= i n) #f]
          [(char-whitespace? (string-ref text i)) (loop (fx+ i 1) pieces)]
          [(char=? (string-ref text i) #\;)
           (let ([end (line-end i)])
             (loop end (cons (list i end 'comment) pieces)))]
          [(prefix? "#lang " text i)
           (let* ([name (fx+ i 6)] [end (line-end i)])
             (make-header #\@ (or (prefix? "scribble" text name) (prefix? "2d scribble" text name))
               (reverse
                 (append (if (fx< name end) (list (list name end 'module)) '())
                         (list (list i (fx+ i 5) 'keyword))
                         pieces))))]
          [else #f])))))
