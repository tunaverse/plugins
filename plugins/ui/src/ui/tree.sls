(library (ui tree)
  (export make-row row? row-key row-label row-keymap row-value row-branch? row-rows

          for-each-row make-tree tree-shown tree-root tree-node above?

          node-row node-parent node-children live-children node-out-of-date? node-index node-depth node-place node-siblings node-expanded? sibling first-child

          node-open? node-in-sight? set-out-of-date! outdate-below!
          set-open! close-all!
          set-children! arrange! place-for forget-dropped!
          rename!

          node-mark set-mark! clear-marks! shown-marked)
  (import (chezscheme) (buffers key-hash))

  (define-record-type row
    (nongenerative)
    (sealed #t)
    (fields key label keymap value branch? open? rows))

  ;; children is #f until the rows below are first read. A child counts
  ;; only while its parent is this node: a row that moves is taken by its
  ;; new parent, and the old one's list is replaced at its next read. A
  ;; node that went and came back has the children it had, out of date, and
  ;; so has one whose row carried them and now says to read them, and one a
  ;; child was taken from. index is #f for a node the last arrange! did not
  ;; show.
  (define-record-type node
    (sealed #t)
    (fields (mutable row) (mutable parent) (mutable children) (mutable out-of-date?) (mutable index) (mutable depth) (mutable place)
            (mutable siblings) (mutable expanded?))
    (protocol (lambda (new) (lambda (row parent) (new row parent #f #t #f 0 0 0 #f)))))

  ;; opened and marks are by key, apart from the nodes, since a branch
  ;; that goes and comes back is open again.
  (define-record-type tree
    (sealed #t)
    (fields root nodes opened marks (mutable dropped) (mutable shown))
    (protocol
      (lambda (new)
        (lambda ()
          (new (make-node #f #f) (make-hashtable key-hash equal?) (make-hashtable key-hash equal?)
               (make-hashtable key-hash equal?) '() '#())))))

  ;; A node dropped stays known until the reads that follow are done, as
  ;; one of them may show its row again elsewhere.
  (define (known-node t key) (hashtable-ref (tree-nodes t) key #f))

  (define (tree-node t key)
    (if key
        (let ([n (known-node t key)]) (and n (above? (tree-root t) n) n))
        (tree-root t)))

  (define (node-key n) (row-key (node-row n)))

  (define (node-open? t n)
    (let ([r (node-row n)])
      (or (not r) (and (row-branch? r) (hashtable-ref (tree-opened t) (row-key r) (row-open? r))))))

  (define (above? above n)
    (let loop ([n n]) (and n (or (eq? n above) (loop (node-parent n))))))

  (define (node-in-sight? t n)
    (or (eq? n (tree-root t))
        (let ([p (node-parent n)]) (and p (node-open? t p) (node-in-sight? t p)))))

  (define (set-open! t n open?) (hashtable-set! (tree-opened t) (node-key n) open?))

  (define (close-all! t)
    (let ([opened (tree-opened t)])
      (vector-for-each (lambda (key) (hashtable-set! opened key #f)) (hashtable-keys opened))
      (vector-for-each
        (lambda (n) (when (node-open? t n) (set-open! t n #f)))
        (hashtable-values (tree-nodes t)))))

  (define (live-children n) (filter (lambda (c) (eq? (node-parent c) n)) (or (node-children n) '())))

  (define (set-out-of-date! n) (node-out-of-date?-set! n #t))

  ;; The rows a row carries came with it, so a refresh from above reaches
  ;; the branches below them that carry none.
  (define (outdate-below! n)
    (for-each (lambda (c) (if (row-rows (node-row c)) (outdate-below! c) (set-out-of-date! c))) (live-children n)))

  (define (sibling n place) (list-ref (live-children (node-parent n)) place))

  (define (first-child n)
    (let ([children (live-children n)]) (and (pair? children) (car children))))

  (define (drop! t n)
    (node-parent-set! n #f)
    (tree-dropped-set! t (cons n (tree-dropped t))))

  (define (for-each-row proc rows)
    (for-each (lambda (r) (proc r) (when (row-rows r) (for-each-row proc (row-rows r)))) rows))

  ;; A row found below another branch too has moved when that branch goes
  ;; with these rows, or when its rows are out of date: hidden, since
  ;; place-rows! has them read as they come into sight, or themselves or a
  ;; branch above them being read.
  ;; A row among these keeps the rows it had below it only as a branch
  ;; that carries none and stays below the branch it was below.
  (define (check-keys who t n rows out-of-date?)
    (define (wrong key) (assertion-violation who "two rows of one key" key))
    (let ([keys (make-hashtable key-hash equal?)])
      (define (keeps? r parent)
        (let ([old (known-node t (row-key r))])
          (and old parent (row-branch? r) (not (row-rows r)) (eq? (node-parent old) parent))))
      (define (replaced? p)
        (or (eq? p n) (and (node-row p) (eq? (hashtable-ref keys (node-key p) #f) 'replaced))))
      (define (goes? c)
        (let ([p (node-parent c)])
          (and p (if (replaced? p) (not (hashtable-contains? keys (node-key c))) (goes? p)))))
      (let note! ([rows rows] [parent n])
        (for-each
          (lambda (r)
            (when (hashtable-contains? keys (row-key r))
              (wrong (row-key r)))
            (hashtable-set! keys (row-key r) (if (keeps? r parent) 'kept 'replaced))
            (note! (or (row-rows r) '()) (known-node t (row-key r))))
          rows))
      (for-each-row
        (lambda (r)
          (let* ([other (known-node t (row-key r))] [parent (and other (node-parent other))])
            (when (and parent
                       (or (above? other n)
                           (and (not (replaced? parent)) (not (goes? parent)) (node-in-sight? t other)
                                (let stale ([p parent]) (or (not p) (and (not (out-of-date? p)) (stale (node-parent p))))))))
              (wrong (row-key r)))))
        rows)))

  (define (set-children! who t n rows out-of-date?)
    (check-keys who t n rows out-of-date?)
    (place-rows! t n rows))

  (define (place-rows! t n rows)
    (let* ([before (live-children n)]
           [children
            (map (lambda (r)
                   (let ([kept (known-node t (row-key r))])
                     (cond
                       [kept
                        (when (and (row-rows (node-row kept)) (not (row-rows r)))
                          (node-out-of-date?-set! kept #t))
                        (node-row-set! kept r)
                        (let ([parent (node-parent kept)])
                          (cond
                            [(not parent) (node-out-of-date?-set! kept #t)]
                            [(not (eq? parent n)) (node-out-of-date?-set! parent #t)]))
                        (node-parent-set! kept n)
                        (unless (row-branch? r)
                          (for-each (lambda (c) (drop! t c)) (live-children kept))
                          (node-out-of-date?-set! kept #t)
                          (node-children-set! kept #f))
                        kept]
                       [else
                        (let ([new (make-node r n)])
                          (hashtable-set! (tree-nodes t) (row-key r) new)
                          new)])))
                 rows)]
           [kept (make-eq-hashtable)])
      (for-each (lambda (c) (eq-hashtable-set! kept c #t)) children)
      (for-each (lambda (c) (unless (eq-hashtable-contains? kept c) (drop! t c))) before)
      (node-out-of-date?-set! n #f)
      (node-children-set! n children)
      (for-each (lambda (c r) (when (row-rows r) (place-rows! t c (row-rows r)))) children rows)))

  (define (forget! t n)
    (let ([key (node-key n)])
      (when (eq? (known-node t key) n)
        (hashtable-delete! (tree-nodes t) key)
        (hashtable-delete! (tree-marks t) key)))
    (for-each (lambda (c) (forget! t c)) (live-children n)))

  ;; A row that moves between two branches keeps its mark whichever is
  ;; read first, since it is forgotten only here, once both are.
  (define (forget-dropped! t)
    (let ([dropped (tree-dropped t)])
      (tree-dropped-set! t '())
      (for-each (lambda (n) (unless (node-parent n) (forget! t n))) dropped)))

  (define (arrange! t)
    (let ([before (tree-shown t)])
      (let ([was-expanded (vector-map node-expanded? before)])
        (vector-for-each (lambda (n) (node-index-set! n #f) (node-expanded?-set! n #f)) before)
        (let ([index 0] [shown '()])
          (let show-below ([n (tree-root t)] [depth 0])
            (let* ([children (live-children n)] [count (length children)])
              (let loop ([cs children] [place 0])
                (unless (null? cs)
                  (let ([c (car cs)])
                    (node-index-set! c index)
                    (node-depth-set! c depth)
                    (node-place-set! c place)
                    (node-siblings-set! c count)
                    (set! index (fx+ index 1))
                    (set! shown (cons c shown))
                    (when (node-open? t c)
                      (node-expanded?-set! c #t)
                      (show-below c (fx+ depth 1)))
                    (loop (cdr cs) (fx+ place 1)))))))
          (let ([shown (list->vector (reverse shown))])
            (tree-shown-set! t shown)
            (not (and (fx= (vector-length before) (vector-length shown))
                      (let loop ([i 0])
                        (or (fx= i (vector-length shown))
                            (and (eq? (vector-ref before i) (vector-ref shown i))
                                 (eq? (vector-ref was-expanded i) (node-expanded? (vector-ref shown i)))
                                 (loop (fx+ i 1))))))))))))

  ;; The row that took the place of one that went is found from the
  ;; nearest row before it that is still shown, since rows may have come
  ;; and gone above both.
  (define (place-for t before index)
    (let ([n (vector-ref before index)] [count (vector-length (tree-shown t))])
      (cond
        [(fx= count 0) #f]
        [(eq? (tree-node t (node-key n)) n)
         (let up ([n n]) (or (node-index n) (up (node-parent n))))]
        [else
         (let back ([i (fx- index 1)])
           (cond
             [(fx< i 0) 0]
             [(node-index (vector-ref before i)) => (lambda (k) (fxmin (fx+ k 1) (fx- count 1)))]
             [else (back (fx- i 1))]))])))

  ;; Keys may trade places, as two files' names may, so every old key
  ;; leaves the table before a new one enters.
  (define (rename-keys! table new-key)
    (let-values ([(keys values) (hashtable-entries table)])
      (let ([renamed (filter car (map (lambda (key value) (cons* (new-key key) key value)) (vector->list keys) (vector->list values)))])
        (for-each (lambda (r) (hashtable-delete! table (cadr r))) renamed)
        (map (lambda (r)
               (let ([replaced (hashtable-ref table (car r) #f)])
                 (hashtable-set! table (car r) (cddr r))
                 (cons* (car r) (cddr r) replaced)))
             renamed))))

  (define (rename! t new-key)
    (for-each
      (lambda (r)
        (let* ([key (car r)] [n (cadr r)] [replaced (cddr r)] [old (node-row n)])
          (when replaced
            (drop! t replaced)
            (hashtable-delete! (tree-opened t) key)
            (hashtable-delete! (tree-marks t) key))
          (node-row-set! n (make-row key (row-label old) (row-keymap old) (row-value old) (row-branch? old) (row-open? old) (row-rows old)))))
      (rename-keys! (tree-nodes t) new-key))
    (rename-keys! (tree-opened t) new-key)
    (rename-keys! (tree-marks t) new-key))

  (define (node-mark t n) (hashtable-ref (tree-marks t) (node-key n) #f))

  (define (set-mark! t n mark)
    (if mark
        (hashtable-set! (tree-marks t) (node-key n) mark)
        (hashtable-delete! (tree-marks t) (node-key n))))

  (define (clear-marks! t) (hashtable-clear! (tree-marks t)))

  (define (shown-marked t mark)
    (filter (lambda (n) (eqv? (node-mark t n) mark)) (vector->list (tree-shown t)))))
