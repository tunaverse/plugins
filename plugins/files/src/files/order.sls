(library (files order)
  (export ordered name<? numbered-name<?)
  (import (chezscheme) (files attributes) (files reading))

  (define (name<? a b)
    (or (string-ci<? a b) (and (string-ci=? a b) (string<? a b))))

  (define (digit? c) (char<=? #\0 c #\9))

  (define (skip s i skip?)
    (let loop ([i i]) (if (and (fx< i (string-length s)) (skip? (string-ref s i))) (loop (fx+ i 1)) i)))

  ;; The digits are compared as text once their leading zeros are passed,
  ;; the shorter run first, so a run of any length costs no more than its
  ;; characters. Names that differ in zeros or case alone go on to the
  ;; end as equal.
  (define (compare-numbered a b)
    (let ([na (string-length a)] [nb (string-length b)])
      (let loop ([i 0] [j 0])
        (cond
          [(or (fx= i na) (fx= j nb)) (fx- (fx- na i) (fx- nb j))]
          [(and (digit? (string-ref a i)) (digit? (string-ref b j)))
           (let* ([zero? (lambda (c) (char=? c #\0))] [i (skip a i zero?)] [j (skip b j zero?)]
                  [end-i (skip a i digit?)] [end-j (skip b j digit?)] [longer (fx- (fx- end-i i) (fx- end-j j))])
             (if (fx= longer 0)
                 (let digits ([i i] [j j])
                   (cond
                     [(fx= i end-i) (loop i j)]
                     [(char=? (string-ref a i) (string-ref b j)) (digits (fx+ i 1) (fx+ j 1))]
                     [(char<? (string-ref a i) (string-ref b j)) -1]
                     [else 1]))
                 longer))]
          [else
           (let ([ca (char-foldcase (string-ref a i))] [cb (char-foldcase (string-ref b j))])
             (cond
               [(char=? ca cb) (loop (fx+ i 1) (fx+ j 1))]
               [(char<? ca cb) -1]
               [else 1]))]))))

  (define (numbered-name<? a b)
    (let ([c (compare-numbered a b)])
      (cond
        [(fx< c 0) #t]
        [(fx> c 0) #f]
        [(fx= (string-length a) (string-length b)) (name<? a b)]
        [else (fx< (string-length a) (string-length b))])))

  ;; A name's leading dot starts no extension, as Emacs's
  ;; file-name-extension reads one.
  (define (extension name)
    (let loop ([i (fx- (string-length name) 1)])
      (cond
        [(fx<= i 0) ""]
        [(char=? (string-ref name i) #\.) (substring name (fx+ i 1) (string-length name))]
        [else (loop (fx- i 1))])))

  (define (ordered entries sorting reverse? folder? before?)
    (define (by key key-before?)
      (lambda (a b)
        (let ([ka (key a)] [kb (key b)])
          (cond
            [(key-before? ka kb) #t]
            [(key-before? kb ka) #f]
            [else (before? (listed-name a) (listed-name b))]))))
    (let* ([sorted (list-sort
                     (case sorting
                       [(time) (by (lambda (e) (modification-stamp (listed-attributes e))) >)]
                       [(size) (by (lambda (e) (file-attributes-size (listed-attributes e))) >)]
                       [(extension) (by (lambda (e) (extension (listed-name e))) before?)]
                       [else (by listed-name before?)])
                     entries)]
           [sorted (if reverse? (reverse sorted) sorted)])
      (if folder?
          (let-values ([(folders others) (partition folder? sorted)]) (append folders others))
          sorted))))
