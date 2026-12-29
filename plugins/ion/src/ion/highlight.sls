(library (ion highlight)
  (export make-highlight)
  (import (chezscheme) (document))

  (define (blank? c) (or (char=? c #\space) (char=? c #\tab) (char=? c #\newline) (char=? c #\return)))

  (define (ends-word? c) (or (blank? c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\' #\" #\;))))

  (define (find-end text from close escape?)
    (let ([n (string-length text)] [m (string-length close)])
      (let loop ([i from])
        (cond
          [(fx>= i n) n]
          [(and escape? (char=? (string-ref text i) #\\)) (loop (fx+ i 2))]
          [(and (fx<= (fx+ i m) n) (string=? close (substring text i (fx+ i m)))) (fx+ i m)]
          [else (loop (fx+ i 1))]))))

  (define (word-face word head?)
    (cond
      [(char=? (string-ref word 0) #\$) 'variable]
      [(and (char=? (string-ref word 0) #\#) (fx> (string-length word) 1)) 'type]
      [(or (char<=? #\0 (string-ref word 0) #\9)
           (and (fx> (string-length word) 1) (char=? (string-ref word 0) #\-) (char<=? #\0 (string-ref word 1) #\9)))
       'number]
      [(member word '("true" "false" "nil")) 'constant.builtin]
      [(member word '("else" "elseif" "!!" "??")) 'keyword]
      [head? 'function.call]
      [else #f]))

  (define (lex text)
    (let ([n (string-length text)])
      (let loop ([i 0] [head? #t] [word-start? #t] [spans '()])
        (define (span end face) (if face (cons (list i end `((face . ,face))) spans) spans))
        (define (at? part) (and (fx<= (fx+ i (string-length part)) n) (string=? part (substring text i (fx+ i (string-length part))))))
        (if (fx>= i n)
            (list->vector (reverse spans))
            (let ([c (string-ref text i)])
              (cond
                [(at? ";;") (let ([end (let line ([j i]) (if (or (fx= j n) (char=? (string-ref text j) #\newline)) j (line (fx+ j 1))))])
                              (loop end head? #f (span end 'comment)))]
                [(and word-start? (or (char=? c #\') (char=? c #\")))
                 (let* ([quote-mark (cond [(at? "'''") "'''"] [(char=? c #\') "'"] [else "\""])]
                        [end (fxmin n (find-end text (fx+ i (string-length quote-mark)) quote-mark (char=? c #\")))])
                   (loop end #f #f (span end 'string)))]
                [(memv c '(#\( #\[ #\{)) (loop (fx+ i 1) (not (char=? c #\[)) #t (span (fx+ i 1) 'punctuation.bracket))]
                [(memv c '(#\) #\] #\})) (loop (fx+ i 1) #f #t (span (fx+ i 1) 'punctuation.bracket))]
                [(or (char=? c #\newline) (char=? c #\;)) (loop (fx+ i 1) #t #t spans)]
                [(blank? c) (loop (fx+ i 1) head? #t spans)]
                [else
                 (let ([end (let word ([j (fx+ i 1)]) (if (or (fx= j n) (ends-word? (string-ref text j))) j (word (fx+ j 1))))])
                   (loop end #f #f (span end (word-face (substring text i end) head?))))]))))))

  (define (make-highlight)
    (lambda (doc input edits)
      (values (list (if (eq? input 'code) (lex (document:text doc)) '#())) #f))))
