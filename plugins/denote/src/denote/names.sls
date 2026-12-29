(library (denote names)
  (export title-slug signature-slug keyword-slug one-line
          parse-name name-parts format-name
          date-identifier identifier-date date-identifier? free-identifier
          local-date parse-date
          name-extension text-name? encrypted-name?
          day-text title-from-slug)
  (import (chezscheme))

  ;; Characters that show nothing but would make two names look alike.
  ;; The joiners U+200C and U+200D stay, since scripts and emoji need them.
  (define invisible
    '(#\x00AD #\x200B #\x200E #\x200F #\x202A #\x202B #\x202C #\x202D #\x202E
      #\x2060 #\x2066 #\x2067 #\x2068 #\x2069 #\xFEFF))

  (define ascii-punctuation (string->list "[]{}!@#$%^&*()+'\"?,.|;:~`/=\\<>"))

  (define (kind c)
    (cond
      [(memv c invisible) 'removed]
      [(or (char-whitespace? c) (eq? (char-general-category c) 'Pc)) 'space]
      [(eq? (char-general-category c) 'Pd) 'dash]
      [(memv c ascii-punctuation) 'removed]
      [(memq (char-general-category c) '(Cc Ps Pe Pi Pf Po)) 'removed]
      [else 'kept]))

  (define (slug who s for-space for-dash for-equals)
    (unless (string? s) (assertion-violation who "not a string" s))
    (let ([out (open-output-string)])
      (let loop ([cs (string->list (string-downcase (string-normalize-nfc s)))] [pending #f] [written? #f])
        (if (null? cs)
            (get-output-string out)
            (let* ([c (car cs)]
                   [r (if (char=? c #\=)
                          for-equals
                          (case (kind c)
                            [(removed) #f]
                            [(space) for-space]
                            [(dash) for-dash]
                            [else c]))])
              (cond
                [(not r) (loop (cdr cs) pending written?)]
                [(or (eqv? r for-space) (eqv? r for-dash)) (loop (cdr cs) (or pending r) written?)]
                [else
                 (when (and pending written?) (write-char pending out))
                 (write-char r out)
                 (loop (cdr cs) #f #t)]))))))

  (define (title-slug s) (slug 'title-slug s #\- #\- #f))
  (define (signature-slug s) (slug 'signature-slug s #\= #f #\=))
  (define (keyword-slug s) (slug 'keyword-slug s #f #f #f))

  (define (one-line s)
    (unless (string? s) (assertion-violation 'one-line "not a string" s))
    (let ([out (open-output-string)] [n (string-length s)])
      (let loop ([i 0] [pending? #f] [written? #f])
        (if (fx= i n)
            (get-output-string out)
            (let ([c (string-ref s i)])
              (if (char-whitespace? c)
                  (loop (fx+ i 1) #t written?)
                  (begin
                    (when (and pending? written?) (write-char #\space out))
                    (write-char c out)
                    (loop (fx+ i 1) #f #t))))))))

  (define (digits-at? s i n)
    (and (fx<= (fx+ i n) (string-length s))
         (let loop ([k i])
           (or (fx= k (fx+ i n))
               (and (char<=? #\0 (string-ref s k) #\9) (loop (fx+ k 1)))))))

  (define (identifier-at? s i)
    (and (digits-at? s i 8)
         (fx< (fx+ i 8) (string-length s))
         (char=? (string-ref s (fx+ i 8)) #\T)
         (digits-at? s (fx+ i 9) 6)))

  (define (date-identifier? s)
    (and (string? s) (fx= (string-length s) 15) (identifier-at? s 0)))

  (define (marker-at s i)
    (and (fx< (fx+ i 1) (string-length s))
         (let ([c (string-ref s i)])
           (and (char=? c (string-ref s (fx+ i 1)))
                (case c
                  [(#\=) 'signature]
                  [(#\-) 'title]
                  [(#\_) 'keywords]
                  [(#\@) 'identifier]
                  [else #f])))))

  (define (suffix? s suffix)
    (let ([n (string-length s)] [k (string-length suffix)])
      (and (fx>= n k) (string-ci=? (substring s (fx- n k) n) suffix))))

  (define (text-name? name)
    (and (exists (lambda (suffix) (suffix? name suffix)) '(".md" ".org" ".txt")) #t))

  (define (encrypted-name? name)
    (or (suffix? name ".gpg") (suffix? name ".age")))

  (define (extension name low)
    (define (dot-before k)
      (cond
        [(fx< k low) #f]
        [(char=? (string-ref name k) #\.) k]
        [else (dot-before (fx- k 1))]))
    (let ([dot (dot-before (fx- (string-length name) 1))])
      (cond
        [(not dot) ""]
        [(encrypted-name? name)
         (substring name (or (dot-before (fx- dot 1)) dot) (string-length name))]
        [else (substring name dot (string-length name))])))

  ;; A dot that starts a name is part of it.
  (define (name-extension name)
    (unless (string? name) (assertion-violation 'name-extension "not a string" name))
    (extension name 1))

  (define (split-keywords s)
    (let loop ([i (string-length s)] [end (string-length s)] [words '()])
      (define (with-word)
        (if (fx< i end) (cons (substring s i end) words) words))
      (cond
        [(fx= i 0) (with-word)]
        [(char=? (string-ref s (fx- i 1)) #\_) (loop (fx- i 1) (fx- i 1) (with-word))]
        [else (loop (fx- i 1) end words)])))

  ;; A title may hold --, so only the other markers end it.
  (define (field-end name i field)
    (let loop ([k i])
      (cond
        [(or (fx= k (string-length name)) (char=? (string-ref name k) #\.)) k]
        [(let ([m (marker-at name k)]) (and m (not (and (eq? field 'title) (eq? m 'title))))) k]
        [else (loop (fx+ k 1))])))

  (define (parse-name name)
    (unless (string? name) (assertion-violation 'parse-name "not a string" name))
    (let ([n (string-length name)])
      (and
        (fx> n 0)
        (not (char=? (string-ref name 0) #\.))
        (not (char=? (string-ref name (fx- n 1)) #\~))
        (let ([dated? (and (identifier-at? name 0) #t)])
          (let loop ([i (if dated? 15 0)]
                     [fields (if dated? (list (cons 'identifier (substring name 0 15))) '())]
                     [empty? #f])
            (define (done)
              (let ([identifier (assq 'identifier fields)])
                (define (field key) (cond [(assq key fields) => cdr] [else #f]))
                ;; A name with no identifier and an empty marker, such as
                ;; __init__.py, is another program's.
                (and (pair? fields)
                     (or (not empty?) identifier)
                     (list (cons 'identifier (field 'identifier))
                           (cons 'signature (field 'signature))
                           (cons 'title (field 'title))
                           (cons 'keywords (or (field 'keywords) '()))
                           (cons 'extension (extension name i))))))
            (cond
              [(or (fx= i n) (char=? (string-ref name i) #\.)) (done)]
              [(marker-at name i)
               => (lambda (field)
                    (let* ([start (fx+ i 2)]
                           [end (field-end name start field)]
                           [text (substring name start end)]
                           [value (if (eq? field 'keywords) (split-keywords text) text)])
                      (cond
                        [(or (equal? value "") (null? value)) (loop end fields #t)]
                        [(assq field fields) #f]
                        [else (loop end (cons (cons field value) fields) empty?)])))]
              [else #f]))))))

  (define (name-parts name)
    (let ([n (string-length name)])
      (define (keyword-parts start end parts)
        (let loop ([from start] [i start] [parts parts])
          (define (with-word)
            (if (fx< from i) (cons (list from i 'keyword) parts) parts))
          (cond
            [(fx= i end) (with-word)]
            [(char=? (string-ref name i) #\_)
             (loop (fx+ i 1) (fx+ i 1) (cons (list i (fx+ i 1) 'delimiter) (with-word)))]
            [else (loop from (fx+ i 1) parts)])))
      (and (parse-name name)
           (let ([dated? (identifier-at? name 0)])
             (let loop ([i (if dated? 15 0)] [parts (if dated? (list (list 0 15 'identifier)) '())])
               (if (or (fx= i n) (char=? (string-ref name i) #\.))
                   (reverse parts)
                   (let* ([field (marker-at name i)]
                          [start (fx+ i 2)]
                          [end (field-end name start field)]
                          [parts (cons (list i start 'delimiter) parts)])
                     (loop end
                           (cond
                             [(eq? field 'keywords) (keyword-parts start end parts)]
                             [(fx< start end) (cons (list start end field) parts)]
                             [else parts])))))))))

  (define (utf8-length s) (bytevector-length (string->utf8 s)))

  (define (shortened s bytes)
    (let loop ([end (string-length s)])
      (let ([head (substring s 0 end)])
        (cond
          [(and (fx> end 0) (memv (string-ref s (fx- end 1)) '(#\- #\=))) (loop (fx- end 1))]
          [(fx<= (utf8-length head) bytes) head]
          [else (loop (fx- end 1))]))))

  ;; A file system takes 255 bytes of name, and saving writes a temporary
  ;; file beside it under a longer one.
  (define name-bytes 200)

  (define (without-repeats strings)
    (if (null? strings)
        '()
        (cons (car strings) (without-repeats (remove (car strings) (cdr strings))))))

  (define (format-name identifier signature title keywords extension)
    (for-each (lambda (s) (unless (string? s) (assertion-violation 'format-name "not a string" s)))
              (list identifier signature title extension))
    (unless (and (list? keywords) (for-all string? keywords))
      (assertion-violation 'format-name "not a list of strings" keywords))
    (let* ([signature (signature-slug signature)]
           [title (title-slug title)]
           [keywords (without-repeats (remove "" (map keyword-slug keywords)))]
           [keywords-part
            (if (null? keywords)
                ""
                (apply string-append "__" (car keywords)
                       (map (lambda (k) (string-append "_" k)) (cdr keywords))))]
           [identifier-part
            (cond
              [(string=? identifier "") ""]
              [(date-identifier? identifier) identifier]
              [else (string-append "@@" identifier)])])
      (define (name signature title)
        (string-append
          identifier-part
          (if (string=? signature "") "" (string-append "==" signature))
          (if (string=? title "") "" (string-append "--" title))
          keywords-part
          extension))
      (define (excess signature title)
        (fx- (utf8-length (name signature title)) name-bytes))
      (when (and (string=? identifier "") (string=? signature "") (string=? title "") (null? keywords))
        (assertion-violation 'format-name "no part to make a name of"))
      (let* ([title (let ([over (excess signature title)])
                      (if (fx> over 0) (shortened title (fxmax 0 (fx- (utf8-length title) over))) title))]
             [signature (let ([over (excess signature title)])
                          (if (fx> over 0) (shortened signature (fxmax 0 (fx- (utf8-length signature) over))) signature))])
        (name signature title))))

  (define (date-identifier date)
    (unless (date? date) (assertion-violation 'date-identifier "not a date" date))
    (format "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d~2,'0d"
            (date-year date) (date-month date) (date-day date)
            (date-hour date) (date-minute date) (date-second date)))

  (define (days-in-month month year)
    (case month
      [(4 6 9 11) 30]
      [(2) (if (and (fx= 0 (fxmod year 4)) (or (fx> (fxmod year 100) 0) (fx= 0 (fxmod year 400)))) 29 28)]
      [else 31]))

  (define (day-text date)
    (if date
        (format "~4,'0d-~2,'0d-~2,'0d" (date-year date) (date-month date) (date-day date))
        ""))

  (define (title-from-slug title)
    (list->string (map (lambda (c) (if (char=? c #\-) #\space c)) (string->list title))))

  ;; Chez has no date before 1970 or so, and raises rather than say so.
  (define local-date
    (case-lambda
      [(year month day hour minute second) (local-date year month day hour minute second #f)]
      [(year month day hour minute second offset)
       (unless (for-all fixnum? (list year month day hour minute second))
         (assertion-violation 'local-date "not fixnums" year month day hour minute second))
       (and (fx<= 1 month 12) (fx<= 1 day (days-in-month month year))
            (fx<= 0 hour 23) (fx<= 0 minute 59) (fx<= 0 second 59)
            (guard (c [(error? c) #f] [(assertion-violation? c) #f])
              (if offset
                  (make-date 0 second minute hour day month year offset)
                  (make-date 0 second minute hour day month year))))]))

  (define (number-at s i n) (string->number (substring s i (fx+ i n)) 10))

  (define (identifier-date identifier)
    (and (date-identifier? identifier)
         (local-date (number-at identifier 0 4) (number-at identifier 4 2) (number-at identifier 6 2)
                     (number-at identifier 9 2) (number-at identifier 11 2) (number-at identifier 13 2))))

  (define (free-identifier date taken?)
    (unless (date? date) (assertion-violation 'free-identifier "not a date" date))
    (unless (procedure? taken?) (assertion-violation 'free-identifier "not a procedure" taken?))
    (let ([start (time-second (date->time-utc date))])
      (let loop ([second start])
        (when (fx= (fx- second start) 10000)
          (error 'free-identifier "every identifier from this date on is taken" (date-identifier date)))
        (let ([identifier (date-identifier (time-utc->date (make-time 'time-utc 0 second)))])
          (if (taken? identifier) (loop (fx+ second 1)) identifier)))))

  (define (parse-date s now)
    (unless (string? s) (assertion-violation 'parse-date "not a string" s))
    (unless (date? now) (assertion-violation 'parse-date "not a date" now))
    (let ([n (string-length s)])
      (define (at? i c) (char=? (string-ref s i) c))
      (define (day hour minute second)
        (local-date (number-at s 0 4) (number-at s 5 2) (number-at s 8 2) hour minute second))
      (define (day-written?)
        (and (digits-at? s 0 4) (at? 4 #\-) (digits-at? s 5 2) (at? 7 #\-) (digits-at? s 8 2)))
      (define (minute-written?)
        (and (or (at? 10 #\space) (at? 10 #\T)) (digits-at? s 11 2) (at? 13 #\:) (digits-at? s 14 2)))
      (cond
        [(identifier-date s)]
        [(and (fx= n 10) (day-written?))
         (day (date-hour now) (date-minute now) (date-second now))]
        [(and (fx= n 16) (day-written?) (minute-written?))
         (day (number-at s 11 2) (number-at s 14 2) 0)]
        [(and (fx= n 19) (day-written?) (minute-written?) (at? 16 #\:) (digits-at? s 17 2))
         (day (number-at s 11 2) (number-at s 14 2) (number-at s 17 2))]
        [else #f]))))
