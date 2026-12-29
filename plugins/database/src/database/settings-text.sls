(library (database settings-text)
  (export settings-text read-settings)
  (import (chezscheme))

  (define (refuse message) (error 'database message))

  (define (quoted value)
    (string-append "'" (apply string-append (map (lambda (c) (if (memv c '(#\\ #\')) (string #\\ c) (string c))) (string->list value))) "'"))

  (define (plain? value) (and (not (string=? value "")) (for-all (lambda (c) (not (or (char-whitespace? c) (memv c '(#\\ #\'))))) (string->list value))))

  (define (settings-text settings)
    (fold-left (lambda (all s) (string-append all (if (string=? all "") "" " ") (car s) "=" (if (plain? (cdr s)) (cdr s) (quoted (cdr s))))) "" settings))

  (define (read-settings text)
    (define n (string-length text))
    (define (past pred i) (if (and (fx< i n) (pred (string-ref text i))) (past pred (fx+ i 1)) i))
    (define (value-from i quoted? letters)
      (cond
        [(fx= i n) (if quoted? (refuse "A quotation mark is missing in the settings") (values i letters))]
        [(and (char=? #\\ (string-ref text i)) (fx< (fx+ i 1) n)) (value-from (fx+ i 2) quoted? (cons (string-ref text (fx+ i 1)) letters))]
        [(if quoted? (char=? #\' (string-ref text i)) (char-whitespace? (string-ref text i))) (values (fx+ i 1) letters)]
        [else (value-from (fx+ i 1) quoted? (cons (string-ref text i) letters))]))
    (let loop ([i (past char-whitespace? 0)] [settings '()])
      (if (fx= i n)
          (reverse settings)
          (let* ([end (past (lambda (c) (not (or (char-whitespace? c) (char=? #\= c)))) i)] [equals (past char-whitespace? end)])
            (unless (and (fx< i end) (fx< equals n) (char=? #\= (string-ref text equals))) (refuse "Settings are written name=value, with a space between them"))
            (let* ([from (past char-whitespace? (fx+ equals 1))] [quoted? (and (fx< from n) (char=? #\' (string-ref text from)))])
              (let-values ([(to letters) (value-from (if quoted? (fx+ from 1) from) quoted? '())])
                (loop (past char-whitespace? to) (cons (cons (substring text i end) (list->string (reverse letters))) settings)))))))))
