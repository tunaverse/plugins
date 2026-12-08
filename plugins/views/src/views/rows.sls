;; views draws by frame-runs too, so what the index counts and what is
;; drawn cannot disagree.
(library (views rows)
  (export frame-runs make-frame-run frame-run-start frame-run-end frame-run-line? frame-run-children
          make-row-index row-index? row-index-version row-index-update row-index-rows row-index-starts-before
          row-index-row-start row-index-block-at row-index-kinds-changed?)
  (import (chezscheme) (document))

  (define gap 0)
  (define line 1)
  (define whole 2)
  (define text 3)
  (define atoms 4)
  (define last-line 5)

  (define (chars-in doc a b)
    (fx- (document:offset doc b (document:unit characters)) (document:offset doc a (document:unit characters))))

  (define (atoms-in doc a b)
    (fx- (document:offset doc b (document:unit atoms)) (document:offset doc a (document:unit atoms))))

  (define (newlines-in doc a b) (fx- (document:line doc b) (document:line doc a)))

  (define (text-rows doc a b)
    (if (fx= a b)
        0
        (fx+ (newlines-in doc a b) (if (eqv? (document:token doc (fx- b 1)) #\newline) 0 1))))

  (define-record-type frame-run
    (sealed #t)
    (fields start end line? children))

  ;; A newline is counted by the document's own line index, so a string
  ;; costs its newlines, not its characters, and a stretch that is all
  ;; text, as a plain file's is, is cut by the index without a walk.
  (define (frame-runs doc F from to)
    (if (and (fx< from to) (fx= (chars-in doc from to) (fx- to from)) (fx= (atoms-in doc from to) 0))
        (let ([l0 (document:line doc from)] [l1 (document:line doc to)])
          (let loop ([i l1] [end to] [runs '()])
            (if (fx= i l0)
                (if (fx< from end) (cons (make-frame-run from end #t '()) runs) runs)
                (let ([s (document:line-start doc i)])
                  (loop (fx- i 1) s (if (fx< s end) (cons (make-frame-run s end #t '()) runs) runs))))))
        (walked-runs doc F from to)))

  (define (walked-runs doc F from to)
    (let ([runs '()] [start from] [has-text? #f] [children '()])
      (define (end-run! at line?)
        (set! runs (cons (make-frame-run start at line? (reverse children)) runs))
        (set! start at)
        (set! has-text? #f)
        (set! children '()))
      (document:for-each-child F from to
        (lambda (child at)
          (if (string? child)
              (let* ([n (string-length child)] [l0 (document:line doc at)] [nls (fx- (document:line doc (fx+ at n)) l0)])
                (do ([i 1 (fx+ i 1)]) ((fx> i nls))
                  (end-run! (document:line-start doc (fx+ l0 i)) #t))
                (unless (fx= (fx+ at n) start) (set! has-text? #t)))
              (set! children (cons child children)))))
      (when (fx< start to) (end-run! to has-text?))
      (reverse runs)))

  (define (make-acc) (list '()))

  (define (emit! acc kind len rows)
    (when (fx> len 0)
      (let ([l (car acc)])
        (if (and (pair? l) (fx= (vector-ref (car l) 0) kind) (memv kind (list gap text atoms)))
            (let ([e (car l)])
              (vector-set! e 1 (fx+ (vector-ref e 1) len))
              (vector-set! e 2 (fx+ (vector-ref e 2) rows)))
            (set-car! acc (cons (vector kind len rows) l))))))

  (define (acc-entries acc) (reverse (car acc)))

  (define (split! acc doc F from to whole?)
    (let ([len (fx- to from)] [content-end (fx- (document:node-end F) 1)])
      (cond
        [(fx= len 0)]
        [(and (fx= to content-end) (fx= (atoms-in doc from to) len)) (emit! acc atoms len len)]
        [(and (fx= (chars-in doc from to) len) (fx= (atoms-in doc from to) 0)) (emit! acc text len (text-rows doc from to))]
        [else
         (for-each
           (lambda (r)
             (if (frame-run-line? r)
                 (emit! acc (if (null? (frame-run-children r)) text line) (fx- (frame-run-end r) (frame-run-start r)) 1)
                 (for-each (lambda (n) (emit-block! acc doc n whole?)) (frame-run-children r))))
           (frame-runs doc F from to))])))

  (define (emit-block! acc doc n whole?)
    (let ([s (document:node-start n)] [e (document:node-end n)])
      (cond
        [(document:atom? n) (emit! acc atoms 1 1)]
        [(whole? n) (emit! acc whole (fx- e s) 1)]
        [else
         (emit! acc gap 1 0)
         (split! acc doc n (fx+ s 1) (fx- e 1) whole?)
         (emit! acc gap 1 0)])))

  (define (root-last-empty? doc)
    (let ([ce (fx- (document:length doc) 1)])
      (or (fx= ce 1)
          (and (eqv? (document:token doc (fx- ce 1)) #\newline)
               (fx= (document:node-start (document:enclosing doc (fx- ce 1))) 0)))))

  (define (build-entries doc whole?)
    (let ([acc (make-acc)] [n (document:length doc)])
      (emit! acc gap 1 0)
      (split! acc doc (document:token doc 0) 1 (fx- n 1) whole?)
      (if (root-last-empty? doc) (emit! acc last-line 1 1) (emit! acc gap 1 0))
      (acc-entries acc)))

  ;; A leaf is a bytevector of kinds and two fxvectors of lengths and
  ;; rows, not a record per entry: a leaf of 64 entries is three objects,
  ;; and an index of a million whole nodes holds an entry for each.
  (define leaf-max 64)
  (define branch-max 32)

  (define (leaf? x) (bytevector? (vector-ref x 0)))
  (define (size-of x) (if (leaf? x) (bytevector-length (vector-ref x 0)) (vector-length (vector-ref x 0))))

  (define (fxv-sum v)
    (let loop ([i 0] [s 0]) (if (fx= i (fxvector-length v)) s (loop (fx+ i 1) (fx+ s (fxvector-ref v i))))))

  (define (len-of x) (fxv-sum (vector-ref x 1)))
  (define (rows-of x) (fxv-sum (vector-ref x 2)))

  (define (make-leaf entries)
    (let* ([n (length entries)] [k (make-bytevector n)] [l (make-fxvector n)] [r (make-fxvector n)])
      (let loop ([es entries] [i 0])
        (unless (null? es)
          (bytevector-u8-set! k i (vector-ref (car es) 0))
          (fxvector-set! l i (vector-ref (car es) 1))
          (fxvector-set! r i (vector-ref (car es) 2))
          (loop (cdr es) (fx+ i 1))))
      (vector k l r)))

  (define (make-branch children)
    (let ([v (list->vector children)])
      (vector v (apply fxvector (map len-of children)) (apply fxvector (map rows-of children)))))

  (define (chunks xs k)
    (if (null? xs)
        '()
        (let loop ([xs xs] [i 0] [cur '()] [acc '()])
          (cond
            [(null? xs) (reverse (cons (reverse cur) acc))]
            [(fx= i k) (loop xs 0 '() (cons (reverse cur) acc))]
            [else (loop (cdr xs) (fx+ i 1) (cons (car xs) cur) acc)]))))

  (define (raise-up nodes)
    (if (and (pair? nodes) (null? (cdr nodes)))
        (car nodes)
        (raise-up (map make-branch (chunks nodes branch-max)))))

  (define (tree-from-entries entries)
    (if (null? entries) (make-branch '()) (make-branch (list (raise-up (map make-leaf (chunks entries leaf-max)))))))

  ;; KINDS holds each kind the rule asked about with its answer, so a kind
  ;; redefined to be whole, or no longer, is noticed.
  (define-record-type (row-index new-row-index row-index?)
    (sealed #t)
    (fields tree version kinds))

  (define (asking whole? kinds)
    (lambda (n)
      (let ([answer (whole? n)])
        (hashtable-set! kinds (document:node-kind n) answer)
        answer)))

  (define (make-row-index doc version whole?)
    (let ([kinds (make-eq-hashtable)])
      (new-row-index (tree-from-entries (build-entries doc (asking whole? kinds))) version kinds)))

  (define (row-index-kinds-changed? idx kind-whole?)
    (let-values ([(ks vs) (hashtable-entries (row-index-kinds idx))])
      (exists (lambda (k v) (not (eq? v (kind-whole? k)))) (vector->list ks) (vector->list vs))))

  (define (row-index-rows idx) (rows-of (row-index-tree idx)))

  (define (starts-in doc kind start o)
    (cond
      [(fx= o 0) 0]
      [(fx= kind gap) 0]
      [(fx= kind atoms) o]
      [(fx= kind text) (fx+ 1 (newlines-in doc start (fx- (fx+ start o) 1)))]
      [else 1]))

  (define (starts-before t doc p)
    (let down ([x t] [p p] [off 0] [rows 0])
      (let ([lens (vector-ref x 1)] [rs (vector-ref x 2)] [n (size-of x)])
        (let loop ([i 0] [p p] [off off] [rows rows])
          (cond
            [(fx= i n) rows]
            [(fx>= p (fxvector-ref lens i))
             (loop (fx+ i 1) (fx- p (fxvector-ref lens i)) (fx+ off (fxvector-ref lens i)) (fx+ rows (fxvector-ref rs i)))]
            [(leaf? x) (fx+ rows (starts-in doc (bytevector-u8-ref (vector-ref x 0) i) off p))]
            [else (down (vector-ref (vector-ref x 0) i) p off rows)])))))

  (define (row-index-starts-before idx doc p) (starts-before (row-index-tree idx) doc p))

  (define (row-index-row-start idx doc n)
    (let down ([x (row-index-tree idx)] [n n] [off 0])
      (let ([lens (vector-ref x 1)] [rs (vector-ref x 2)] [k (size-of x)])
        (let loop ([i 0] [n n] [off off])
          (cond
            [(fx= i k) (assertion-violation 'views "past the last row" n)]
            [(fx>= n (fxvector-ref rs i)) (loop (fx+ i 1) (fx- n (fxvector-ref rs i)) (fx+ off (fxvector-ref lens i)))]
            [(leaf? x)
             (let ([kind (bytevector-u8-ref (vector-ref x 0) i)])
               (cond
                 [(fx= n 0) off]
                 [(fx= kind atoms) (fx+ off n)]
                 [else (document:line-start doc (fx+ (document:line doc off) n))]))]
            [else (down (vector-ref (vector-ref x 0) i) n off)])))))

  (define (entry-at t p)
    (let down ([x t] [p p] [off 0])
      (let ([lens (vector-ref x 1)] [k (size-of x)])
        (let loop ([i 0] [p p] [off off])
          (cond
            [(fx= i k) (values #f off 0)]
            [(fx>= p (fxvector-ref lens i)) (loop (fx+ i 1) (fx- p (fxvector-ref lens i)) (fx+ off (fxvector-ref lens i)))]
            [(leaf? x) (values (bytevector-u8-ref (vector-ref x 0) i) off (fxvector-ref lens i))]
            [else (down (vector-ref (vector-ref x 0) i) p off)])))))

  (define (row-index-block-at idx doc p)
    (let-values ([(kind start len) (entry-at (row-index-tree idx) p)])
      (cond
        [(not kind) (values 'none p p)]
        [(fx= kind gap) (values 'none start (fx+ start len))]
        [(fx= kind atoms) (values 'atom p (fx+ p 1))]
        [(fx= kind whole) (values 'whole start (fx+ start len))]
        [(fx= kind last-line) (values 'last-line start start)]
        [(fx= kind line) (values 'line start (fx+ start len))]
        [else
         (let* ([end (fx+ start len)] [l (document:line doc p)] [s (fxmax start (document:line-start doc l))]
                [next (if (fx= l (document:line doc (document:length doc))) end (document:line-start doc (fx+ l 1)))])
           (values 'line s (fxmin end next)))])))

  (define (piece doc kind start a b shift)
    (let ([len (fx- b a)])
      (cond
        [(fx= len 0) #f]
        [(fx= kind gap) (vector gap len 0)]
        [(fx= kind atoms) (vector atoms len len)]
        [(fx= kind text) (vector text len (text-rows doc (fx+ start a shift) (fx+ start b shift)))]
        [(fx= a 0) (vector kind len 1)]
        [else (assertion-violation 'views "a row cut inside" kind a b)])))

  (define (merge-entries es)
    (let loop ([es es] [acc '()])
      (cond
        [(null? es) (reverse acc)]
        [(and (pair? acc) (fx= (vector-ref (car acc) 0) (vector-ref (car es) 0)) (memv (vector-ref (car es) 0) (list gap text atoms)))
         (loop (cdr es) (cons (vector (vector-ref (car es) 0) (fx+ (vector-ref (car acc) 1) (vector-ref (car es) 1))
                                      (fx+ (vector-ref (car acc) 2) (vector-ref (car es) 2)))
                              (cdr acc)))]
        [else (loop (cdr es) (cons (car es) acc))])))

  (define (splice t doc a b new delta)
    (define pending new)
    (define (place out) (let ([o (append (reverse pending) out)]) (set! pending '()) o))
    (define (go x off)
      (let ([lens (vector-ref x 1)] [k (size-of x)])
        (if (leaf? x)
            (let loop ([i 0] [s off] [out '()])
              (if (fx= i k)
                  (let ([es (merge-entries (reverse (place out)))])
                    (if (null? es) '() (map make-leaf (chunks es leaf-max))))
                  (let* ([kind (bytevector-u8-ref (vector-ref x 0) i)] [len (fxvector-ref lens i)] [e (fx+ s len)]
                         [entry (vector kind len (fxvector-ref (vector-ref x 2) i))])
                    (cond
                      [(fx<= e a) (loop (fx+ i 1) e (cons entry out))]
                      [(fx>= s b) (loop (fx+ i 1) e (cons entry (place out)))]
                      [else
                       (let* ([head (and (fx< s a) (piece doc kind s 0 (fx- a s) 0))]
                              [tail (and (fx> e b) (piece doc kind s (fx- b s) len delta))]
                              [out (place (if head (cons head out) out))])
                         (loop (fx+ i 1) e (if tail (cons tail out) out)))]))))
            (let loop ([i 0] [s off] [acc '()])
              (if (fx= i k)
                  (let ([cs (reverse acc)])
                    (if (null? cs) '() (map make-branch (chunks cs branch-max))))
                  (let* ([len (fxvector-ref lens i)] [e (fx+ s len)] [c (vector-ref (vector-ref x 0) i)]
                         [touched? (if (fx= a b)
                                       (and (pair? pending) (fx<= s a e))
                                       (and (fx< s b) (fx> e a)))])
                    (loop (fx+ i 1) e (if touched? (append (reverse (go c s)) acc) (cons c acc)))))))))
    ;; The root holds one node, which the splice rebuilds; splicing the
    ;; root itself would wrap the tree in one more level at every edit.
    (let ([nodes (if (fx= (size-of t) 0) (map make-leaf (chunks (merge-entries new) leaf-max)) (go (vector-ref (vector-ref t 0) 0) 0))])
      (make-branch (if (null? nodes) '() (list (raise-up nodes))))))

  (define (child-of doc F x)
    (let ([fs (document:node-start F)])
      (let loop ([x x])
        (let ([parent (document:enclosing doc (document:node-start x))])
          (if (fx= (document:node-start parent) fs) x (loop parent))))))

  (define (own? doc F p)
    (let ([e (document:enclosing doc p)]) (and e (fx= (document:node-start e) (document:node-start F)))))

  (define (holding-run-start doc F p)
    (let ([cs (fx+ (document:node-start F) 1)])
      (let loop ([p p])
        (let* ([l (document:line doc p)] [nl (if (fx= l 1) -1 (fx- (document:line-start doc l) 1))])
          (cond
            [(fx< nl cs) cs]
            [(own? doc F nl) (fx+ nl 1)]
            [else (loop (document:node-start (child-of doc F (document:enclosing doc nl))))])))))

  (define (holding-run-end doc F p)
    (let ([ce (fx- (document:node-end F) 1)] [last (document:line doc (document:length doc))])
      (let loop ([p p])
        (if (fx>= p ce)
            ce
            (let* ([l (document:line doc p)] [nl (if (fx= l last) ce (fx- (document:line-start doc (fx+ l 1)) 1))])
              (cond
                [(fx>= nl ce) ce]
                [(own? doc F nl) (fx+ nl 1)]
                [else (loop (document:node-end (child-of doc F (document:enclosing doc nl))))]))))))

  ;; Whether the run of frame F that held old position S held none of F's
  ;; own text, read from the old index alone, without walking F: inside a
  ;; run with text every position lies in a line or text entry; a gap, a
  ;; whole node or standing atoms lie only in a last run without text.
  (define (old-run-textless? t doc F s old-ce)
    (define (kind-at p) (let-values ([(kind at len) (entry-at t p)]) kind))
    (if (fx< s old-ce)
        (and (memv (kind-at s) (list gap whole atoms)) #t)
        (let ([p (fx- s 1)])
          (or (fx= p (document:node-start F))
              (and (memv (kind-at p) (list gap whole atoms)) #t)
              (and (eqv? (document:token doc p) #\newline) (own? doc F p))))))

  ;; Positions before S are the same in the old document and DOC, so the
  ;; old index is read there in DOC.
  ;; The edit is redone in the innermost frame that holds it both before
  ;; and after: an edit that removes or inserts part of a node, as a
  ;; terminal moves the boundary between its scrollback and its screen,
  ;; can pair an opening before it with another closing after it, so the
  ;; frame holding it afterwards must also have held what it removed.
  ;; An edit that no frame holds, as one that replaces the root, makes the
  ;; index anew, and leaves no row unchanged.
  (define (row-index-update idx doc version s r k removed inserted whole?)
    (let* ([balanced? (fx= 0 (document:open-start removed) (document:open-end removed)
                           (document:open-start inserted) (document:open-end inserted))]
           [old (and (not balanced?) (document:replace doc s (fx+ s k) removed))]
           [F (let up ([x (document:enclosing doc s)])
                (and x
                     (let ([o (document:node-start x)])
                       (let-values ([(kind at len) (entry-at (row-index-tree idx) o)])
                         (if (and (fx< o s) (fx> (document:node-end x) (fx+ s k)) (eqv? kind gap)
                                  (or balanced?
                                      (let ([then (document:token old o)])
                                        (and (document:node? then) (fx> (document:node-end then) (fx+ s r))))))
                             x
                             (up (document:enclosing doc o)))))))])
      (if F
          (update-in idx doc version s r k whole? F)
          (values (make-row-index doc version whole?) 0 0))))

  (define (update-in idx doc version s r k whole? F)
    (let* ([t (row-index-tree idx)]
           [kinds (row-index-kinds idx)]
           [whole? (asking whole? kinds)]
           [delta (fx- k r)]
           [root? (fx= (document:node-start F) 0)]
           [ce (fx- (document:node-end F) 1)]
           [own-text? #f]
           [own-newline? #f])
      (when (fx> k 0)
        (document:for-each-child F s (fx+ s k)
          (lambda (child at)
            (when (string? child)
              (set! own-text? #t)
              (when (fx< (document:line doc at) (document:line doc (fx+ at (string-length child))))
                (set! own-newline? #t))))))
      ;; A last run without text stays without text unless the edit puts
      ;; text of F's own into it; then only the children it touched change.
      ;; Text put in a run without a newline leaves one run, so one row.
      (let ([textless? (and (not own-text?) (old-run-textless? t doc F s (fx- ce delta)))]
            [one-line? (and own-text? (not own-newline?))])
        (define (child-start p)
          (if (or (fx>= p ce) (own? doc F p)) p (document:node-start (child-of doc F (document:enclosing doc p)))))
        (define (child-end p)
          (cond
            [(fx>= p ce) ce]
            [(own? doc F p) (if (document:node? (document:token doc p)) (document:node-end (document:token doc p)) (fx+ p 1))]
            [else (document:node-end (child-of doc F (document:enclosing doc p)))]))
        (let-values ([(a b) (if textless?
                                (values (child-start s) (if (fx> k 0) (child-end (fx+ s k -1)) (if (own? doc F s) s (child-end s))))
                                (values (holding-run-start doc F s) (holding-run-end doc F (fx+ s k))))])
          (let ([acc (make-acc)])
            (cond
              [textless? (document:for-each-child F a b (lambda (c at) (emit-block! acc doc c whole?)))]
              [one-line? (emit! acc (if (and (fx= (chars-in doc a b) (fx- b a)) (fx= (atoms-in doc a b) 0)) text line) (fx- b a) 1)]
              [else (split! acc doc F a b whole?)])
            (let ([tail? (and root? (fx= b ce))])
              (when tail?
                (if (root-last-empty? doc) (emit! acc last-line 1 1) (emit! acc gap 1 0)))
              (let* ([b (if tail? (fx+ b 1) b)]
                     [before (starts-before t doc a)]
                     [t2 (splice t doc a (fx- b delta) (acc-entries acc) delta)]
                     [after (fx- (rows-of t2) (starts-before t2 doc b))])
                (values (new-row-index t2 version kinds) before after)))))))))
