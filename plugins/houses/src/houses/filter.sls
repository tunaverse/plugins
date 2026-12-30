#!tuna
(plugin (houses filter))
(import (houses fields) (houses helpers) (houses store))

(define (%contains? text part)
  (contains? (string-downcase text) (string-downcase part)))

;; Splits TEXT at the characters SEPARATOR? takes, outside double quotes,
;; which the pieces keep.
(define (%pieces text separator?)
  (let loop ([chars (string->list text)] [quoted? #f] [piece '()] [pieces '()])
    (define (ended) (cons (list->string (reverse piece)) pieces))
    (cond
      [(null? chars) (reverse (ended))]
      [(and (not quoted?) (separator? (car chars))) (loop (cdr chars) #f '() (ended))]
      [else (loop (cdr chars) (if (char=? (car chars) #\") (not quoted?) quoted?) (cons (car chars) piece) pieces)])))

(define (%words text)
  (remp (lambda (word) (string=? word "")) (%pieces text char-whitespace?)))

(define (%bar? c) (char=? c #\|))

(define (unquoted text)
  "Returns TEXT without its double quotes."
  (list->string (remv #\" (string->list text))))

(define (quoted value)
  "Returns VALUE as a term holds it, in double quotes when a space or a bar would split it."
  (let ([value (unquoted value)])
    (if (exists (lambda (c) (or (char-whitespace? c) (%bar? c))) (string->list value))
        (string-append "\"" value "\"")
        value)))

(define (word-start text end)
  "Returns where the word of the filter TEXT that ends at END starts, END where a space ends it."
  (let loop ([i 0] [start 0] [quoted? #f])
    (cond
      [(= i end) start]
      [(and (not quoted?) (char-whitespace? (string-ref text i))) (loop (+ i 1) (+ i 1) #f)]
      [else (loop (+ i 1) start (if (char=? (string-ref text i) #\") (not quoted?) quoted?))])))

;; A term is words, or a column's name, an operator and a value, with ! before
;; either to mean the homes that do not match. In a column of text, : finds
;; the value within the home's and = takes the home's whole value.
(define %operators '("<=" ">=" "<" ">" "=" ":"))

(define (%invalid message . arguments)
  (apply errorf 'houses message arguments))

(define (%starts? prefix text)
  (and (>= (string-length text) (string-length prefix))
       (string=? prefix (substring text 0 (string-length prefix)))))

(define (%index text proc from)
  (let loop ([i from])
    (cond
      [(>= i (string-length text)) #f]
      [(proc i) i]
      [else (loop (+ i 1))])))

(define (%split text separator)
  (let ([n (string-length separator)])
    (let loop ([start 0] [parts '()])
      (cond
        [(%index text (lambda (i) (and (<= (+ i n) (string-length text)) (string=? separator (substring text i (+ i n)))))
           start)
         => (lambda (i) (loop (+ i n) (cons (substring text start i) parts)))]
        [else (reverse (cons (substring text start (string-length text)) parts))]))))

(define (term-parts word)
  "Returns WORD's parts: whether ! is before it, the column's name or #f for words, the operator or #f, and the value."
  (let* ([not? (and (> (string-length word) 1) (char=? (string-ref word 0) #\!))]
         [body (if not? (substring word 1 (string-length word)) word)]
         [at (%index body (lambda (i) (memv (string-ref body i) '(#\: #\< #\> #\=))) 0)])
    (if at
        (let* ([rest (substring body at (string-length body))]
               [operator (find (lambda (o) (%starts? o rest)) %operators)])
          (values not? (substring body 0 at) operator
            (substring body (+ at (string-length operator)) (string-length body))))
        (values not? #f #f body))))

(define (%named name fields)
  (find (lambda (f) (string-ci=? (symbol->string (houses/fields:field-name f)) name)) fields))

(define (column-of word fields)
  "Returns the field WORD is a term of, or #f."
  (let-values ([(not? name operator value) (term-parts word)])
    (and name (%named name fields))))

(define (%numeric? kind)
  (and (memq kind '(number money year percent)) #t))

(define (%number text)
  (let* ([text (list->string (remp (lambda (c) (memv c '(#\$ #\, #\%))) (string->list text)))]
         [n (string-length text)]
         [unit (and (> n 1) (case (char-downcase (string-ref text (- n 1))) [(#\k) 1000] [(#\m) 1000000] [else #f]))]
         [number (string->number (if unit (substring text 0 (- n 1)) text) 10)])
    (and number (real? number) (* number (or unit 1)))))

;; A home with a garage of each kind has a detached one and an attached one.
(define (%choice? value wanted)
  (or (eq? value wanted)
      (and (eq? value 'both) (memq wanted '(attached detached)) #t)))

(define (%alternative field name kind operator quoted-wanted)
  (define wanted (unquoted quoted-wanted))
  (define value (houses/fields:field-value field))
  (define (number text)
    (or (%number text) (%invalid "~a: ~a is not a number" name text)))
  (cond
    [(string=? wanted "") (%invalid "~a: needs a value after it" name)]
    [(vector? kind)
     (let ([choice (find (lambda (c) (string-ci=? (symbol->string c) wanted))
                     (cons* 'unknown 'none (vector->list kind)))])
       (unless choice (%invalid "~a is never ~a" name wanted))
       (lambda (home) (%choice? (value home) choice)))]
    [(member wanted '("unknown" "none"))
     (let ([choice (string->symbol wanted)])
       (lambda (home) (eq? (value home) choice)))]
    [(eq? kind 'text)
     (let ([matches? (if (string=? operator "=")
                         (lambda (it) (string-ci=? (unquoted it) wanted))
                         (lambda (it) (%contains? it wanted)))])
       (lambda (home)
         (let ([it (value home)])
           (and (string? it) (matches? it)))))]
    [(let ([ends (%split wanted "..")]) (and (= (length ends) 2) ends))
     => (lambda (ends)
          (let ([from (and (not (string=? (car ends) "")) (number (car ends)))]
                [to (and (not (string=? (cadr ends) "")) (number (cadr ends)))])
            (lambda (home)
              (let ([it (value home)])
                (and (real? it) (or (not from) (>= it from)) (or (not to) (<= it to)))))))]
    [else
     (let ([wanted (number wanted)])
       (lambda (home)
         (let ([it (value home)])
           (and (real? it) (= it wanted)))))]))

(define (%comparison field name kind operator wanted)
  (define value (houses/fields:field-value field))
  (unless (%numeric? kind) (%invalid "~a is not a number to compare" name))
  (when (string=? wanted "") (%invalid "~a: needs a value after it" name))
  (let ([number (or (%number wanted) (%invalid "~a: ~a is not a number" name wanted))]
        [compare (cond [(string=? operator "<") <] [(string=? operator "<=") <=] [(string=? operator ">") >] [else >=])])
    (lambda (home)
      (let ([it (value home)])
        (and (real? it) (compare it number))))))

(define (%word word)
  (lambda (home)
    (or (%contains? (houses/store:home-address home) word)
        (%contains? (houses/store:home-city home) word)
        (exists (lambda (note) (%contains? (cadr note) word)) (houses/store:home-notes home)))))

(define (term word fields)
  "Returns the procedure that says whether a home matches the term WORD, FIELDS those it may name. Raises on a term it cannot read."
  (let-values ([(not? name operator wanted) (term-parts word)])
    (let ([matches
           (if (not name)
               (%word (unquoted wanted))
               (let ([field (or (%named name fields) (%invalid "No column is named ~a" name))])
                 (let ([name (houses/fields:field-name field)] [kind (houses/fields:field-kind field)])
                   (if (member operator '(":" "="))
                       (let ([any (map (lambda (one) (%alternative field name kind operator one))
                                    (%pieces wanted %bar?))])
                         (lambda (home) (exists (lambda (matches) (matches home)) any)))
                       (%comparison field name kind operator (unquoted wanted))))))])
      (if not?
          (lambda (home) (not (matches home)))
          matches))))

(define (terms text)
  "Returns the terms of the filter TEXT."
  (%words text))

(define (matcher text fields)
  "Returns the procedure that says whether a home matches every term of TEXT. FIELDS are the fields a term may name. Raises on a term it cannot read."
  (let ([all (map (lambda (word) (term word fields)) (terms text))])
    (lambda (home) (for-all (lambda (matches) (matches home)) all))))

(define (%compact n)
  (cond
    [(and (>= (abs n) 1000000) (integer? (/ n 10000))) (format "~am" (%decimal (/ n 1000000)))]
    [(and (>= (abs n) 10000) (integer? (/ n 100))) (format "~ak" (%decimal (/ n 1000)))]
    [else (%decimal n)]))

(define (%decimal n)
  (if (integer? n) (number->string (exact n)) (number->string (inexact n))))

(define (%distinct values)
  (let ([seen (make-hashtable equal-hash equal?)] [out '()])
    (for-each (lambda (v) (unless (hashtable-contains? seen v) (hashtable-set! seen v #t) (set! out (cons v out))))
      values)
    (reverse out)))

(define (%steps numbers)
  (let* ([sorted (list->vector (list-sort < numbers))] [n (vector-length sorted)])
    (define (round-figures v)
      (let loop ([scale 1])
        (if (< (abs v) (* 100 scale))
            (* scale (exact (round (/ v scale))))
            (loop (* scale 10)))))
    (%distinct (map (lambda (i) (round-figures (vector-ref sorted (div (* i (- n 1)) 6)))) '(1 2 3 4 5)))))

;; The values there are most of, the commonest first.
(define (%commonest values)
  (let ([counts (make-hashtable string-hash string=?)])
    (for-each (lambda (value) (hashtable-update! counts value (lambda (n) (+ n 1)) 0)) values)
    (let-values ([(values ns) (hashtable-entries counts)])
      (let ([ranked (list-sort (lambda (a b) (> (cdr a) (cdr b)))
                      (map cons (vector->list values) (vector->list ns)))])
        (map car (if (> (length ranked) 12) (list-head ranked 12) ranked))))))

(define (%text-words texts)
  (%commonest
    (apply append
      (map (lambda (text)
             (%distinct (%words (list->string (map (lambda (c) (if (char=? c #\,) #\space (char-downcase c))) (string->list text))))))
        texts))))

(define (%offers field homes operator)
  (let* ([kind (houses/fields:field-kind field)]
         [values (map (houses/fields:field-value field) homes)]
         [special (filter (lambda (v) (memq v values)) '(none unknown))])
    (cond
      [(vector? kind)
       (map symbol->string (%distinct (append (vector->list kind) special)))]
      [(eq? kind 'text)
       (append
         (if (string=? operator "=")
             (map quoted (%commonest (filter string? values)))
             (%text-words (filter string? values)))
         (map symbol->string special))]
      [else
       (let* ([numbers (filter real? values)] [distinct (%distinct numbers)])
         (append
           (cond
             [(null? numbers) '()]
             [(<= (length distinct) 8) (map %compact (list-sort < distinct))]
             ;; One price is seldom wanted alone, so ranges are offered.
             [(member operator '(":" "="))
              (let ([steps (%steps numbers)])
                (append
                  (map (lambda (from to) (string-append (%compact from) ".." (%compact to)))
                    (list-head steps (- (length steps) 1)) (cdr steps))))]
             [else (map %compact (%steps numbers))])
           (if (member operator '(":" "=")) (map symbol->string special) '())))])))

(define (completions word fields homes others)
  "Returns where in WORD the part being typed starts, and what may stand there, each a text and a note on it: the columns, or a column's values with how many of HOMES that OTHERS matches each would leave."
  (let-values ([(not? name operator value) (term-parts word)])
    (let ([field (and name (%named name fields))])
      (cond
        [(not name)
         (values (if not? 1 0)
           (map (lambda (f) (cons (symbol->string (houses/fields:field-name f)) (houses/fields:field-label f))) fields))]
        [(not field) (values 0 '())]
        [else
         (let* ([at (- (string-length word) (string-length value))]
                [last (car (reverse (%pieces value %bar?)))]
                [start (+ at (- (string-length value) (string-length last)))]
                [rest (filter others homes)])
           (values start
             (filter values
               (map (lambda (offer)
                      (let* ([matches (term (string-append (substring word 0 start) offer) fields)]
                             [n (length (filter matches rest))])
                        (and (> n 0) (cons offer (number->string n)))))
                 (%offers field homes operator)))))]))))

(define (%less kind)
  (cond
    [(vector? kind)
     (let ([place (lambda (v) (let loop ([i 0]) (if (eq? v (vector-ref kind i)) i (loop (+ i 1)))))])
       (lambda (a b) (< (place a) (place b))))]
    [(eq? kind 'text) string-ci<?]
    [else <]))

;; A home without a value goes after those with one, whichever way the rest
;; run: there is nothing to compare.
(define (%ordered homes field descending?)
  (let* ([value (houses/fields:field-value field)]
         [less (%less (houses/fields:field-kind field))]
         [rank (lambda (v) (case v [(unknown) 2] [(none) 1] [else 0]))])
    (map car
      (list-sort
        (lambda (a b)
          (let ([a (cdr a)] [b (cdr b)])
            (cond
              [(not (= (rank a) (rank b))) (< (rank a) (rank b))]
              [(> (rank a) 0) #f]
              [descending? (less b a)]
              [else (less a b)])))
        (map (lambda (home) (cons home (value home))) homes)))))

(define (sorted homes field)
  "Returns HOMES from the least of FIELD's values to the greatest, those with none after them and those unknown last."
  (%ordered homes field #f))

(define (sorted-descending homes field)
  "Returns HOMES from the greatest of FIELD's values to the least, those with none after them and those unknown last."
  (%ordered homes field #t))
