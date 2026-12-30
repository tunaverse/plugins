(library (dingo lexer)
  (export read-chez page-name-span page-header)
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

  (define (blank? c) (and (memv c '(#\space #\tab #\return)) #t))

  ;; Where the name on a page's first line, #!dingo NAME, starts and ends: an
  ;; empty span where it has none, and #f for a text that is no page. A
  ;; #!dingo/plugin file holds Scheme, so it is none.
  (define (page-name-span text)
    (unless (string? text)
      (assertion-violation 'page-name-span "not a string" text))
    (let ([n (string-length text)])
      (and (fx>= n 7) (string=? (substring text 0 7) "#!dingo")
           (or (fx= n 7) (char-whitespace? (string-ref text 7)))
           (let skip ([i 7])
             (if (and (fx< i n) (blank? (string-ref text i)))
                 (skip (fx+ i 1))
                 (let name ([end i])
                   (if (or (fx= end n) (char-whitespace? (string-ref text end)))
                       (cons i end)
                       (name (fx+ end 1)))))))))

  (define (page-header languages text)
    (let ([span (page-name-span text)])
      (and span
           (let* ([name (substring text (car span) (cdr span))]
                  [command (cond [(assoc name languages) => cdr] [else #\@])])
             (unless (char? command)
               (assertion-violation 'dingo:languages "not a command character" name command))
             (make-header command #t `((0 ,(if (string=? name "") 7 (cdr span)) directive))))))))
