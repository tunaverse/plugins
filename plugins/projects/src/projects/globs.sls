(library (projects globs)
  (export glob-tokens token-kind states-after glob-matches? find-pattern)
  (import (chezscheme) (projects text))

  ;; A class's items as fnmatch reads them: a ] first is one of its
  ;; characters, \ takes the next as it is, and [:name:] is a named set,
  ;; whose ] closes nothing.
  (define (class-items pattern open)
    (let* ([n (string-length pattern)]
           [negated? (and (fx< open n) (memv (string-ref pattern open) '(#\! #\^)))]
           [first (if negated? (fx+ open 1) open)])
      (define (named-end i)
        (and (fx< (fx+ i 1) n) (char=? (string-ref pattern i) #\[) (char=? (string-ref pattern (fx+ i 1)) #\:)
             (let loop ([j (fx+ i 2)])
               (cond
                 [(fx>= (fx+ j 1) n) #f]
                 [(and (char=? (string-ref pattern j) #\:) (char=? (string-ref pattern (fx+ j 1)) #\])) j]
                 [(char-alphabetic? (string-ref pattern j)) (loop (fx+ j 1))]
                 [else #f]))))
      (define (one-char i)
        (cond
          [(fx>= i n) (values #f i)]
          [(and (char=? (string-ref pattern i) #\\) (fx< (fx+ i 1) n)) (values (string-ref pattern (fx+ i 1)) (fx+ i 2))]
          [else (values (string-ref pattern i) (fx+ i 1))]))
      (let loop ([i first] [items '()])
        (cond
          [(fx>= i n) (values #f #f #f)]
          [(and (char=? (string-ref pattern i) #\]) (fx> i first)) (values i negated? (reverse items))]
          [(named-end i)
           => (lambda (end) (loop (fx+ end 2) (cons (named-set (substring pattern (fx+ i 2) end)) items)))]
          [else
           (let-values ([(c next) (one-char i)])
             (if (and (fx< (fx+ next 1) n) (char=? (string-ref pattern next) #\-) (not (char=? (string-ref pattern (fx+ next 1)) #\])))
                 (let-values ([(last after) (one-char (fx+ next 1))])
                   (loop after (cons (lambda (x) (char<=? c x last)) items)))
                 (loop next (cons (lambda (x) (char=? x c)) items))))]))))

  (define (named-set name)
    (cond
      [(assoc name `(("alpha" . ,char-alphabetic?) ("digit" . ,(lambda (c) (char<=? #\0 c #\9)))
                     ("alnum" . ,(lambda (c) (or (char-alphabetic? c) (char<=? #\0 c #\9))))
                     ("upper" . ,char-upper-case?) ("lower" . ,char-lower-case?) ("space" . ,char-whitespace?)
                     ("blank" . ,(lambda (c) (memv c '(#\space #\tab))))
                     ("xdigit" . ,(lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F))))
                     ("punct" . ,(lambda (c) (and (char<=? #\! c #\~) (not (char-alphabetic? c)) (not (char<=? #\0 c #\9)))))
                     ("cntrl" . ,(lambda (c) (char<? c #\space)))
                     ("graph" . ,(lambda (c) (char<? #\space c #\delete)))
                     ("print" . ,(lambda (c) (char<=? #\space c #\~)))))
       => cdr]
      [else (lambda (c) #f)]))

  ;; A [ that opens no class is itself to find and fnmatch, and no match
  ;; to git's wildmatch, so git is given \[.
  (define (glob-tokens pattern)
    (let ([n (string-length pattern)])
      (let loop ([i 0] [acc '()])
        (if (fx= i n)
            (list->vector (reverse acc))
            (let ([c (string-ref pattern i)])
              (cond
                [(char=? c #\*) (loop (fx+ i 1) (cons (list 'many "*" i) acc))]
                [(char=? c #\?) (loop (fx+ i 1) (cons (list 'any "?" i) acc))]
                [(char=? c #\[)
                 (let-values ([(close negated? items) (class-items pattern (fx+ i 1))])
                   (if close
                       (loop (fx+ close 1)
                             (cons (list (lambda (x) (let ([in? (exists (lambda (item) (item x)) items)]) (if negated? (not in?) in?)))
                                         (substring pattern i (fx+ close 1)) i)
                                   acc))
                       (loop (fx+ i 1) (cons (list #\[ "\\[" i) acc))))]
                [(and (char=? c #\\) (fx< (fx+ i 1) n))
                 (loop (fx+ i 2) (cons (list (string-ref pattern (fx+ i 1)) (substring pattern i (fx+ i 2)) i) acc))]
                [else (loop (fx+ i 1) (cons (list c (string c) i) acc))]))))))

  (define (token-kind tokens i) (car (vector-ref tokens i)))

  (define (many? tokens i) (and (fx< i (vector-length tokens)) (eq? (token-kind tokens i) 'many)))

  (define (closure tokens states)
    (let loop ([states states] [acc '()])
      (cond
        [(null? states) acc]
        [(memv (car states) acc) (loop (cdr states) acc)]
        [(many? tokens (car states)) (loop (cons (fx+ (car states) 1) (cdr states)) (cons (car states) acc))]
        [else (loop (cdr states) (cons (car states) acc))])))

  ;; A * matches any characters, / included, as find's -path and git's
  ;; pathspecs without glob magic match, so the two listers agree.
  (define (step tokens states c)
    (fold-left
      (lambda (acc i)
        (if (fx= i (vector-length tokens))
            acc
            (let ([kind (token-kind tokens i)])
              (cond
                [(eq? kind 'many) (if (memv i acc) acc (cons i acc))]
                [(or (eq? kind 'any) (if (char? kind) (char=? kind c) (and (procedure? kind) (kind c))))
                 (if (memv (fx+ i 1) acc) acc (cons (fx+ i 1) acc))]
                [else acc]))))
      '() (closure tokens states)))

  (define (states-after tokens text)
    (let loop ([i 0] [states '(0)])
      (if (or (null? states) (fx= i (string-length text)))
          states
          (loop (fx+ i 1) (step tokens states (string-ref text i))))))

  (define (glob-matches? tokens text)
    (and (memv (vector-length tokens) (closure tokens (states-after tokens text))) #t))

  (define (find-pattern ignore)
    (let ([pattern (if (char=? (string-ref ignore (fx- (string-length ignore) 1)) #\/) (string-append ignore "*") ignore)])
      (if (or (starts-with? pattern "./" 0) (starts-with? pattern "*" 0)) pattern (string-append "*/" pattern)))))
