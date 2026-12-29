(library (ion names)
  (export name-candidates name-at)
  (import (chezscheme))

  (define (ref v key) (let ([e (and (list? v) (assoc key v))]) (if e (cdr e) "")))

  (define (collapsed s)
    (let loop ([cs (string->list s)] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [(memv (car cs) '(#\newline #\return)) (list->string (reverse acc))]
        [(and (char=? (car cs) #\space) (or (null? acc) (char=? (car acc) #\space))) (loop (cdr cs) acc)]
        [else (loop (cdr cs) (cons (car cs) acc))])))

  (define (cut s) (if (fx> (string-length s) 100) (string-append (substring s 0 99) "…") s))

  ;; A command may also be a handle of the same name, listed twice by
  ;; `ion help --json`; its kinds share one candidate.
  (define (name-candidates entries)
    (let ([kinds (make-hashtable string-hash string=?)] [summaries (make-hashtable string-hash string=?)])
      (let loop ([es (vector->list entries)] [names '()])
        (if (null? es)
            (map (lambda (name)
                   (let ([kind (hashtable-ref kinds name "")])
                     (vector name (string-append kind (make-string (fxmax 1 (fx- 10 (string-length kind))) #\space)
                                                 (hashtable-ref summaries name "")))))
                 (reverse names))
            (let* ([name (ref (car es) "name")] [kind (ref (car es) "kind")] [seen (hashtable-ref kinds name #f)])
              (cond
                [seen (hashtable-set! kinds name (string-append seen ", " kind)) (loop (cdr es) names)]
                [else
                 (hashtable-set! kinds name kind)
                 (hashtable-set! summaries name (cut (collapsed (ref (car es) "summary"))))
                 (loop (cdr es) (cons name names))]))))))

  (define (separator? c)
    (or (char-whitespace? c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\; #\' #\"))))

  ;; ion help names $tools.limit as tools limit and #v3 as v3.
  (define (plain word)
    (let* ([n (string-length word)]
           [start (if (and (fx> n 0) (memv (string-ref word 0) '(#\$ #\#))) 1 0)])
      (list->string (map (lambda (c) (if (char=? c #\.) #\space c)) (string->list (substring word start n))))))

  ;; The longest name holding the word at COLUMN, so that the clamp of
  ;; math clamp is not taken for a name of its own.
  (define (name-at line column candidates)
    (let ([n (string-length line)] [names (make-hashtable string-hash string=?)])
      (for-each (lambda (c) (hashtable-set! names (vector-ref c 0) #t)) candidates)
      (let* ([words (let loop ([i 0] [start #f] [acc '()])
                      (cond
                        [(fx= i n) (reverse (if start (cons (cons start i) acc) acc))]
                        [(separator? (string-ref line i)) (loop (fx+ i 1) #f (if start (cons (cons start i) acc) acc))]
                        [else (loop (fx+ i 1) (or start i) acc)]))]
             [words (list->vector words)]
             [count (vector-length words)]
             [at (let loop ([k 0])
                   (cond
                     [(fx= k count) #f]
                     [(let ([w (vector-ref words k)]) (and (fx<= (car w) column) (fx<= column (cdr w)))) k]
                     [else (loop (fx+ k 1))]))])
        (and at
             (let ([normal (lambda (i) (let ([w (vector-ref words i)]) (plain (substring line (car w) (cdr w)))))])
               (let longest ([size 4])
                 (and (fx> size 0)
                      (or (let from ([i (fxmax 0 (fx- at (fx- size 1)))])
                            (and (fx<= i at) (fx<= (fx+ i size) count)
                                 (let ([name (apply string-append (normal i)
                                               (map (lambda (j) (string-append " " (normal (fx+ i j)))) (cdr (iota size))))])
                                   (if (hashtable-contains? names name) name (from (fx+ i 1))))))
                          (longest (fx- size 1)))))))))))
