(library (database held)
  (export make-held held? held-selection held-count held-size held-row held-value held-id held-index-of
          held-add-after! held-add-before! held-replace! held-first held-last held-more-before? held-more-after?)
  (import (chezscheme) (database pages))

  ;; A row stands for as long as its page is kept, and its id is never
  ;; given to another.
  (define-record-type entry (nongenerative) (sealed #t) (fields page row id key))

  ;; The rows read of a selection, in order, on the main thread only.
  ;; entries is used from start to end, so rows can be added at either end.
  (define-record-type (held new-held held?)
    (nongenerative)
    (sealed #t)
    (fields selection by-key
            (mutable entries) (mutable start) (mutable end) (mutable next-id) (mutable size)
            (mutable first) (mutable last) (mutable more-before?) (mutable more-after?)))

  (define (make-held selection)
    (unless (selection? selection) (assertion-violation 'make-held "not a selection" selection))
    (new-held selection (make-hashtable equal-hash equal?) (make-vector 64 #f) 32 32 0 0 #f #f #f #f))

  (define (held-count h) (fx- (held-end h) (held-start h)))

  (define (entry-at who h i)
    (unless (held? h) (assertion-violation who "not rows that are held" h))
    (unless (and (fixnum? i) (fx<= 0 i) (fx< i (held-count h))) (assertion-violation who "not a row" i))
    (vector-ref (held-entries h) (fx+ (held-start h) i)))

  (define (held-row h i) (let ([e (entry-at 'held-row h i)]) (values (entry-page e) (entry-row e))))

  (define (held-value h i index) (let ([e (entry-at 'held-value h i)]) (page-value (entry-page e) (entry-row e) index)))

  (define (held-id h i) (entry-id (entry-at 'held-id h i)))

  (define (position h e)
    (let loop ([i (held-start h)]) (if (eq? e (vector-ref (held-entries h) i)) i (loop (fx+ i 1)))))

  (define (held-index-of h key)
    (let ([e (hashtable-ref (held-by-key h) key #f)]) (and e (fx- (position h e) (held-start h)))))

  (define (make-room! h before after)
    (when (or (fx< (held-start h) before) (fx< (fx- (vector-length (held-entries h)) (held-end h)) after))
      (let* ([n (held-count h)] [new (make-vector (fx* 2 (fx+ n before after)) #f)] [start (fxmax before (fxdiv (fx+ n before after) 2))]
             [start (fxmin start (fx- (vector-length new) n after))])
        (do ([i 0 (fx+ i 1)]) ((fx= i n))
          (vector-set! new (fx+ start i) (vector-ref (held-entries h) (fx+ (held-start h) i))))
        (held-entries-set! h new)
        (held-start-set! h start)
        (held-end-set! h (fx+ start n)))))

  (define (drop! h e)
    (let ([entries (held-entries h)])
      (do ([i (position h e) (fx+ i 1)]) ((fx= i (fx- (held-end h) 1)))
        (vector-set! entries i (vector-ref entries (fx+ i 1))))
      (vector-set! entries (fx- (held-end h) 1) #f)
      (held-end-set! h (fx- (held-end h) 1))))

  ;; A row that was read before and has moved since is held once, where it
  ;; is now. Returns the ids of the older copies that went.
  (define (add! h page before?)
    (let* ([n (page-count page)]
           [first-id (held-next-id h)]
           [rows (map (lambda (row) (make-entry page row (fx+ first-id row) (page-key page row))) (iota n))]
           [older (filter values
                    (map (lambda (e) (and (pair? (entry-key e)) (hashtable-ref (held-by-key h) (entry-key e) #f))) rows))])
      (held-next-id-set! h (fx+ first-id n))
      (for-each (lambda (e) (drop! h e)) older)
      (for-each (lambda (e) (when (pair? (entry-key e)) (hashtable-set! (held-by-key h) (entry-key e) e))) rows)
      (make-room! h (if before? n 0) (if before? 0 n))
      (let ([at (if before? (fx- (held-start h) n) (held-end h))])
        (for-each (lambda (e i) (vector-set! (held-entries h) (fx+ at i) e)) rows (iota n))
        (if before? (held-start-set! h at) (held-end-set! h (fx+ at n))))
      (held-size-set! h (+ (held-size h) (page-size page)))
      (map entry-id older)))

  (define (check who h page)
    (unless (held? h) (assertion-violation who "not rows that are held" h))
    (unless (page? page) (assertion-violation who "not a page" page))
    (unless (eq? (page-selection page) (held-selection h)) (assertion-violation who "a page of another selection" page)))

  (define (held-add-after! h page)
    (check 'held-add-after! h page)
    (let ([empty? (not (held-last h))])
      (when (page-last page) (held-last-set! h (page-last page)))
      (when empty?
        (held-first-set! h (page-first page))
        (held-more-before?-set! h (page-more-before? page))))
    (held-more-after?-set! h (page-more-after? page))
    (add! h page #f))

  (define (held-add-before! h page)
    (check 'held-add-before! h page)
    (let ([empty? (not (held-first h))])
      (when (page-first page) (held-first-set! h (page-first page)))
      (when empty?
        (held-last-set! h (page-last page))
        (held-more-after?-set! h (page-more-after? page))))
    (held-more-before?-set! h (page-more-before? page))
    (add! h page #t))

  ;; Holds only the page's rows: for what is read whole again to read more
  ;; of it.
  (define (held-replace! h page)
    (check 'held-replace! h page)
    (hashtable-clear! (held-by-key h))
    (held-entries-set! h (make-vector 64 #f))
    (held-start-set! h 32)
    (held-end-set! h 32)
    (held-size-set! h 0)
    (held-first-set! h #f)
    (held-last-set! h #f)
    (held-add-after! h page)
    (void)))
