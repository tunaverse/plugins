(library (mail address)
  (export split-people name-and-address mailbox sendable-address?)
  (import (chezscheme) (only (mail html) clean-text))

  (define (clean s) (clean-text s (fx+ (string-length s) 1)))

  ;; A comma inside quotes or angle brackets parts no two people.
  (define (split-people text)
    (let ([n (string-length text)])
      (let loop ([i 0] [start 0] [quoted? #f] [bracketed? #f] [people '()])
        (define (with-person end)
          (let ([person (substring text start end)]) (if (string=? "" (clean-text person 1)) people (cons person people))))
        (if (fx>= i n)
            (reverse (with-person n))
            (let ([c (string-ref text i)])
              (cond
                [(and quoted? (char=? c #\\)) (loop (fx+ i 2) start #t bracketed? people)]
                [(char=? c #\") (loop (fx+ i 1) start (not quoted?) bracketed? people)]
                [quoted? (loop (fx+ i 1) start #t bracketed? people)]
                [(char=? c #\<) (loop (fx+ i 1) start #f #t people)]
                [(char=? c #\>) (loop (fx+ i 1) start #f #f people)]
                [(and (char=? c #\,) (not bracketed?)) (loop (fx+ i 1) (fx+ i 1) #f #f (with-person i))]
                [else (loop (fx+ i 1) start #f bracketed? people)]))))))

  (define (last-index s c end)
    (let loop ([i (fx- end 1)])
      (cond [(fx< i 0) #f] [(char=? (string-ref s i) c) i] [else (loop (fx- i 1))])))

  (define (whole-quoted-text s)
    (let ([n (string-length s)])
      (and (fx> n 1) (char=? (string-ref s 0) #\")
           (let loop ([i 1] [found '()])
             (and (fx< i n)
                  (let ([c (string-ref s i)])
                    (cond
                      [(and (char=? c #\\) (fx< (fx+ i 1) n)) (loop (fx+ i 2) (cons (string-ref s (fx+ i 1)) found))]
                      [(char=? c #\") (and (fx= i (fx- n 1)) (list->string (reverse found)))]
                      [else (loop (fx+ i 1) (cons c found))])))))))

  ;; The address is the last between angle brackets: a name can hold others,
  ;; to pass for them.
  (define (name-and-address person)
    (let* ([close (last-index person #\> (string-length person))] [open (and close (last-index person #\< close))])
      (if open
          (let ([name (clean (substring person 0 open))])
            (values (clean (or (whole-quoted-text name) name)) (clean (substring person (fx+ open 1) close))))
          (values "" (clean person)))))

  ;; msmtp reads an argument as a header's list of addresses, so one with a
  ;; comma, a quote or a comment would go to other addresses than it says.
  (define (sendable-address? v)
    (and (string? v)
         (let ([at (last-index v #\@ (string-length v))]) (and at (fx< 0 at (fx- (string-length v) 1))))
         (not (exists (lambda (c)
                        (or (char-whitespace? c) (memq (char-general-category c) '(Cc Cf)) (memv c (string->list "()<>,;:\\\""))))
                      (string->list v)))))

  ;; The name, or #f, and the address of PERSON as a header writes them, or
  ;; #f when any of it is neither, so that nothing the user typed is left
  ;; out of a message in silence.
  (define (mailbox person)
    (let* ([person (clean person)] [n (string-length person)] [open (last-index person #\< n)])
      (cond
        [(not open) (and (sendable-address? person) (cons #f person))]
        [(not (char=? (string-ref person (fx- n 1)) #\>)) #f]
        [else
         (let* ([before (clean (substring person 0 open))] [address (clean (substring person (fx+ open 1) (fx- n 1)))]
                [name (or (whole-quoted-text before)
                          (and (not (exists (lambda (c) (memv c '(#\" #\< #\>))) (string->list before))) before))])
           (and name (sendable-address? address) (cons (and (not (string=? name "")) name) address)))]))))
