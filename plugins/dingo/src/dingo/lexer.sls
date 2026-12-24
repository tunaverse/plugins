(library (dingo lexer)
  (export read-chez page-name page-header)
  (import (chezscheme) (only (chez-scheme lexer) lex-text lexeme-kind lexeme-start lexeme-end lexeme-open-ended?)
          (only (at-syntax lexer) make-header))

  ;; (chez-scheme lexer) lexes whole texts, so a token is the first of a
  ;; window that grows until the token ends inside it. The window starts at
  ;; position 1 of no script, so a #! in it is no script line.
  (define (read-chez s i)
    (let ([n (string-length s)])
      (let window ([size 64])
        (let* ([end (fxmin n (fx+ i size))]
               [lexemes (lex-text (substring s i end) 1 #f '())])
          (cond
            [(and (fx< end n)
                  (or (fx= (vector-length lexemes) 0) (fx= (fx+ i (lexeme-end (vector-ref lexemes 0))) end)))
             (window (fx* size 2))]
            [(fx= (vector-length lexemes) 0) (values #f n n #f)]
            [else
             (let ([t (vector-ref lexemes 0)])
               (values (lexeme-kind t) (fx+ i (lexeme-start t)) (fx+ i (lexeme-end t)) (lexeme-open-ended? t)))])))))

  (define (name-char? c)
    (or (char-alphabetic? c) (char-numeric? c) (and (memv c '(#\+ #\- #\_ #\/)) #t)))

  (define (page-name text)
    (unless (string? text)
      (assertion-violation 'page-name "not a string" text))
    (let ([n (string-length text)])
      (and (fx> n 2) (char=? (string-ref text 0) #\#) (char=? (string-ref text 1) #\!)
           (let loop ([i 2])
             (if (and (fx< i n) (name-char? (string-ref text i)))
                 (loop (fx+ i 1))
                 (and (fx> i 2) (substring text 2 i)))))))

  (define (page-header languages text)
    (let ([name (page-name text)])
      (and name
           (let ([command (cond [(assoc name languages) => cdr] [else #\@])])
             (unless (char? command)
               (assertion-violation 'dingo:languages "not a command character" name command))
             (make-header command #t `((0 ,(fx+ 2 (string-length name)) directive))))))))
