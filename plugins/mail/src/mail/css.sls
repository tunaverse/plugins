(library (mail css)
  (export component-values
          make-token token? token-kind token-text token-unit
          make-group group? group-kind group-name group-items
          delim? blank? without-blanks split-at
          values->text)
  (import (chezscheme))

  ;; The kinds are ident, at, hash, string, url, number, blank, delim and
  ;; bad. A number's text is its digits, and only it has a unit.
  (define-record-type token
    (sealed #t)
    (fields kind text unit))

  ;; The kinds are function, paren, square and curly, and only a function
  ;; has a name.
  (define-record-type group
    (sealed #t)
    (fields kind name items))

  (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
  (define (digit? c) (char<=? #\0 c #\9))
  (define (hex? c) (or (digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F)))
  (define (line-end? c) (memv c '(#\newline #\return #\page)))
  (define (white? c) (or (line-end? c) (memv c '(#\space #\tab))))
  (define (starts-name? c) (or (letter? c) (char=? c #\_) (char>=? c #\x80)))
  (define (in-name? c) (or (starts-name? c) (digit? c) (char=? c #\-)))

  (define (code-point n)
    (if (or (= n 0) (> n #x10ffff) (<= #xd800 n #xdfff)) #\xfffd (integer->char n)))

  ;; Reading a number costs the square of its digits.
  (define longest-number 40)

  ;; What CSS Syntax 3 calls component values, blocks inside blocks, so
  ;; nothing a sender leaves open or closes twice reaches past them. What
  ;; is written into the page is written from these alone.
  (define (component-values s)
    (define n (string-length s))
    (define i 0)
    (define (next k) (let ([j (fx+ i k)]) (and (fx< j n) (string-ref s j))))
    (define (next? k holds?) (let ([c (next k)]) (and c (holds? c) #t)))
    (define (next-is? k expected) (eqv? (next k) expected))
    (define (skip! k) (set! i (fx+ i k)))
    (define (skip-while! holds?) (when (next? 0 holds?) (skip! 1) (skip-while! holds?)))
    (define (escape? k) (and (next-is? k #\\) (next (fx+ k 1)) (not (next? (fx+ k 1) line-end?))))
    (define (name? k)
      (or (next? k starts-name?)
          (escape? k)
          (and (next-is? k #\-) (or (next? (fx+ k 1) starts-name?) (next-is? (fx+ k 1) #\-) (escape? (fx+ k 1))))))
    (define (number? k)
      (let ([k (if (memv (next k) '(#\+ #\-)) (fx+ k 1) k)])
        (or (next? k digit?) (and (next-is? k #\.) (next? (fx+ k 1) digit?)))))
    (define (escaped!)
      (skip! 1)
      (if (next? 0 hex?)
          (let loop ([k 0] [value 0])
            (cond
              [(and (fx< k 6) (next? 0 hex?))
               (let ([digit (string->number (string (next 0)) 16)]) (skip! 1) (loop (fx+ k 1) (+ (* 16 value) digit)))]
              [else
               (cond [(and (next-is? 0 #\return) (next-is? 1 #\newline)) (skip! 2)] [(next? 0 white?) (skip! 1)])
               (code-point value)]))
          (let ([c (next 0)]) (skip! 1) c)))
    (define (text-while! plain?)
      (let-values ([(out done) (open-string-output-port)])
        (let loop ()
          (cond
            [(next? 0 plain?) (put-char out (next 0)) (skip! 1) (loop)]
            [(escape? 0) (put-char out (escaped!)) (loop)]
            [else (done)]))))
    (define (name!) (text-while! in-name?))
    (define (number!)
      (let ([start i])
        (when (memv (next 0) '(#\+ #\-)) (skip! 1))
        (skip-while! digit?)
        (when (and (next-is? 0 #\.) (next? 1 digit?)) (skip! 1) (skip-while! digit?))
        (when (and (memv (next 0) '(#\e #\E)) (or (next? 1 digit?) (and (memv (next 1) '(#\+ #\-)) (next? 2 digit?))))
          (skip! 2)
          (skip-while! digit?))
        (let* ([end i] [unit (cond [(next-is? 0 #\%) (skip! 1) "%"] [(name? 0) (string-downcase (name!))] [else ""])])
          (if (fx> (fx- end start) longest-number) (make-token 'bad "" #f) (make-token 'number (substring s start end) unit)))))
    (define (string! mark)
      (skip! 1)
      (let-values ([(out done) (open-string-output-port)])
        (let loop ()
          (let ([c (next 0)])
            (cond
              [(or (not c) (char=? c mark)) (skip! 1) (make-token 'string (done) #f)]
              [(line-end? c) (make-token 'bad "" #f)]
              [(escape? 0) (put-char out (escaped!)) (loop)]
              [(char=? c #\\) (skip! (if (and (next-is? 1 #\return) (next-is? 2 #\newline)) 3 2)) (loop)]
              [else (put-char out c) (skip! 1) (loop)])))))
    (define (bare-url!)
      (skip-while! white?)
      (let ([text (text-while! (lambda (c) (not (or (white? c) (memv c '(#\) #\" #\' #\( #\\))))))])
        (skip-while! white?)
        (cond
          [(or (not (next 0)) (next-is? 0 #\))) (skip! 1) (make-token 'url text #f)]
          [else
           (let loop ()
             (cond [(escape? 0) (escaped!) (loop)] [(next? 0 (lambda (c) (not (char=? c #\))))) (skip! 1) (loop)] [else (skip! 1)]))
           (make-token 'bad "" #f)])))
    (define (function! name)
      (let ([items (items! #\))])
        (if (string=? name "url")
            (let ([address (without-blanks items)])
              (if (and (pair? address) (null? (cdr address)) (token? (car address)) (eq? (token-kind (car address)) 'string))
                  (make-token 'url (token-text (car address)) #f)
                  (make-token 'bad "" #f)))
            (make-group 'function name items))))
    (define (named!)
      (let ([name (name!)])
        (cond
          [(not (next-is? 0 #\()) (make-token 'ident name #f)]
          [else
           (skip! 1)
           (if (and (string-ci=? name "url")
                    (let quoted ([k 0]) (cond [(next? k white?) (quoted (fx+ k 1))] [else (not (memv (next k) '(#\" #\')))])))
               (bare-url!)
               (function! (string-downcase name)))])))
    (define (comment!)
      (skip! 2)
      (let loop ()
        (cond [(not (next 0)) (void)] [(and (next-is? 0 #\*) (next-is? 1 #\/)) (skip! 2)] [else (skip! 1) (loop)]))
      #f)
    (define (block! kind closer) (skip! 1) (make-group kind #f (items! closer)))
    (define (item! c)
      (cond
        [(and (char=? c #\/) (next-is? 1 #\*)) (comment!)]
        [(white? c) (skip-while! white?) (make-token 'blank " " #f)]
        [(memv c '(#\" #\')) (string! c)]
        [(char=? c #\() (block! 'paren #\))]
        [(char=? c #\[) (block! 'square #\])]
        [(char=? c #\{) (block! 'curly #\})]
        [(and (char=? c #\#) (or (next? 1 in-name?) (escape? 1))) (skip! 1) (make-token 'hash (name!) #f)]
        [(and (char=? c #\@) (name? 1)) (skip! 1) (make-token 'at (string-downcase (name!)) #f)]
        [(number? 0) (number!)]
        [(and (char=? c #\<) (next-is? 1 #\!) (next-is? 2 #\-) (next-is? 3 #\-)) (skip! 4) #f]
        [(and (char=? c #\-) (next-is? 1 #\-) (next-is? 2 #\>)) (skip! 3) #f]
        [(name? 0) (named!)]
        [else (skip! 1) (make-token 'delim (string c) #f)]))
    (define (items! closer)
      (let loop ([found '()])
        (let ([c (next 0)])
          (cond
            [(not c) (reverse found)]
            [(eqv? c closer) (skip! 1) (reverse found)]
            [else (let ([item (item! c)]) (loop (if item (cons item found) found)))]))))
    (items! #f))

  (define (delim? item . texts)
    (and (token? item) (eq? (token-kind item) 'delim) (or (null? texts) (member (token-text item) texts)) #t))

  (define (blank? item) (and (token? item) (eq? (token-kind item) 'blank)))

  (define (without-blanks items) (remp blank? items))

  (define (split-at items text)
    (let loop ([items items] [part '()] [parts '()])
      (cond
        [(null? items) (reverse (cons (reverse part) parts))]
        [(delim? (car items) text) (loop (cdr items) '() (cons (reverse part) parts))]
        [else (loop (cdr items) (cons (car items) part) parts)])))

  (define (escape out c) (put-char out #\\) (put-string out (number->string (char->integer c) 16)) (put-char out #\space))

  (define (put-name out s)
    (let loop ([i 0])
      (when (fx< i (string-length s))
        (let ([c (string-ref s i)])
          (if (or (letter? c) (char=? c #\_) (and (digit? c) (fx> i 0)) (and (char=? c #\-) (or (fx> i 0) (fx> (string-length s) 1))))
              (put-char out c)
              (escape out c)))
        (loop (fx+ i 1)))))

  ;; A style element ends at its end tag whatever the style sheet makes of
  ;; it, so no < is written as itself.
  (define (put-quoted out s)
    (put-char out #\")
    (string-for-each
      (lambda (c) (if (or (memv c '(#\" #\\ #\<)) (char<? c #\space) (char=? c #\delete)) (escape out c) (put-char out c)))
      s)
    (put-char out #\"))

  (define (put-items out items)
    (let loop ([items items] [first? #t])
      (unless (null? items)
        (unless (or first? (delim? (car items) ",")) (put-char out #\space))
        (put-value out (car items))
        (loop (cdr items) #f))))

  (define (put-value out item)
    (cond
      [(group? item)
       (case (group-kind item)
         [(function) (put-name out (group-name item)) (put-char out #\() (put-items out (group-items item)) (put-char out #\))]
         [(paren) (put-char out #\() (put-items out (group-items item)) (put-char out #\))]
         [else (assertion-violation 'values->text "no value" item)])]
      [else
       (case (token-kind item)
         [(ident) (put-name out (token-text item))]
         [(hash) (put-char out #\#) (put-string out (token-text item))]
         [(string) (put-quoted out (token-text item))]
         [(url) (put-string out "url(") (put-quoted out (token-text item)) (put-char out #\))]
         [(number) (put-string out (token-text item)) (if (string=? (token-unit item) "%") (put-char out #\%) (put-name out (token-unit item)))]
         [(delim) (put-string out (token-text item))]
         [else (assertion-violation 'values->text "no value" item)])]))

  ;; Blanks between all of them, since two set side by side could read as one.
  (define (values->text items) (call-with-string-output-port (lambda (out) (put-items out items)))))
