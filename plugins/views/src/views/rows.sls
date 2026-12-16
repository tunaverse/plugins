;; views draws by for-each-frame-run too, so what the index counts and
;; what is drawn agree; a frame of one line of its own text it draws
;; without the walk, as the one run the walk would find there.
(library (views rows)
  (export for-each-frame-run
          make-row-index row-index? row-index-version row-index-update row-count row-index-rows
          row-index-starts-before row-index-row-start row-index-block-at row-index-long-lines
          row-index-kinds-changed? row-index-read row-index-read?
          row-index-line-length wrap-whole-length wrap-piece-length wrapped-pieces)
  (import (chezscheme) (document))

  (define gap 0)
  (define line 1)
  (define whole 2)
  ;; Text is not read for long lines until a draw asks for them, so making
  ;; an index reads none. Short text holds no line longer than the index's
  ;; limit: reading text for long lines makes each longer line a line entry
  ;; of its own.
  (define text 3)
  (define atoms 4)
  (define last-line 5)
  (define short 6)

  (define (text-kind? kind) (or (fx= kind text) (fx= kind short)))

  (define (joinable? kind) (or (fx= kind gap) (fx= kind atoms) (text-kind? kind)))

  (define (chars-in doc a b)
    (fx- (document:offset doc b (document:unit characters)) (document:offset doc a (document:unit characters))))

  (define (atoms-in doc a b)
    (fx- (document:offset doc b (document:unit atoms)) (document:offset doc a (document:unit atoms))))

  (define (newlines-in doc a b) (fx- (document:line doc b) (document:line doc a)))

  (define (text-rows doc a b)
    (if (fx= a b)
        0
        (fx+ (newlines-in doc a b) (if (eqv? (document:token doc (fx- b 1)) #\newline) 0 1))))

  ;; A lookup in the document's line index reads up to a run of its text,
  ;; so a line is read only this far before its end is looked up instead.
  (define line-read-limit 1024)

  ;; FROM to TO holds characters only, so each position is one character,
  ;; and its lines' ends are found from one walk of its bytes rather than
  ;; a lookup each. Each walk ends at most a read limit past the last line
  ;; start, as the chunk walk cannot stop early; a window with no line end
  ;; lies in a long line, which is skipped by a lookup, not read whole.
  (define (for-each-line-break doc from to proc)
    (let next ([start from] [p from])
      (when (fx< p to)
        (let* ([end (fxmin to (fx+ start line-read-limit 1))]
               [last (last-line-start doc p end start proc)])
          (cond
            [(fx> last start) (next last end)]
            [(fx= end to)]
            [else
             (let ([n (document:line doc start)])
               (unless (fx= n (document:line doc to))
                 (let ([b (document:line-start doc (fx+ n 1))])
                   (proc b)
                   (next b b))))])))))

  ;; PROC gets each line start after a newline in [FROM, TO); the last
  ;; one, or START if none, is returned.
  (define (last-line-start doc from to start proc)
    (let ([p from] [start start])
      (document:for-each-utf8-chunk doc from to
        (lambda (bv s e)
          (let loop ([j s] [q p] [st start])
            (if (fx= j e)
                (begin (set! p q) (set! start st))
                (let ([x (bytevector-u8-ref bv j)])
                  (cond
                    [(fx= (fxlogand x #xC0) #x80) (loop (fx+ j 1) q st)]
                    [(fx= x 10) (let ([q (fx+ q 1)]) (proc q) (loop (fx+ j 1) q q))]
                    [else (loop (fx+ j 1) (fx+ q 1) st)]))))))
      start))

  ;; Part of F's content may lie whole inside a child's text, where a view
  ;; starts or ends there, and that text is none of F's.
  (define (text-only? doc F from to)
    (and (fx< from to) (fx= (chars-in doc from to) (fx- to from)) (fx= (atoms-in doc from to) 0) (own? doc F from)))

  ;; Each run goes to PROC as it is found, with whether another follows,
  ;; so a draw makes no list of its runs. A line run whose end JOINS? is
  ;; one with the run after it, as a fold that hides a newline joins two.
  (define (for-each-frame-run doc F from to joins? proc)
    (define (pending-runs walk)
      (let ([ps #f] [pe #f] [pl #f] [pc '()])
        (walk
          (lambda (s e line? children)
            (cond
              [(not ps) (set! ps s) (set! pe e) (set! pl line?) (set! pc children)]
              [(and pl (joins? pe)) (set! pe e) (set! pc '())]
              [else (proc ps pe pl pc #t) (set! ps s) (set! pe e) (set! pl line?) (set! pc children)])))
        (when ps (proc ps pe pl pc #f))))
    (cond
      [(not (text-only? doc F from to)) (pending-runs (lambda (run!) (walk-runs doc F from to run!)))]
      [(fx= (text-rows doc from to) 1) (proc from to #t '() #f)]
      [else
       (pending-runs
         (lambda (run!)
           (let ([start from])
             (for-each-line-break doc from to
               (lambda (b)
                 (when (fx< b to)
                   (run! start b #t '())
                   (set! start b))))
             (run! start to #t '()))))]))

  (define (walk-runs doc F from to run!)
    (let ([start from] [has-text? #f] [children '()])
      (define (end-run! at line?)
        (run! start at line? (reverse children))
        (set! start at)
        (set! has-text? #f)
        (set! children '()))
      (document:for-each-child F from to
        (lambda (child at)
          (if (string? child)
              (let ([n (string-length child)])
                (do ([i 0 (fx+ i 1)]) ((fx= i n))
                  (when (char=? (string-ref child i) #\newline)
                    (end-run! (fx+ at i 1) #t)))
                (unless (fx= (fx+ at n) start) (set! has-text? #t)))
              (set! children (cons child children)))))
      (when (fx< start to) (end-run! to has-text?))))

  ;; An accumulator of an index whose text has been read for long lines
  ;; reads what it emits too, so the index stays read.
  (define (make-acc limit read?) (vector '() limit read?))

  (define (acc-limit acc) (vector-ref acc 1))

  (define (acc-read? acc) (vector-ref acc 2))

  (define (emit! acc kind len rows)
    (when (fx> len 0)
      (let ([l (vector-ref acc 0)])
        (if (and (pair? l) (fx= (vector-ref (car l) 0) kind) (joinable? kind))
            (let ([e (car l)])
              (vector-set! e 1 (fx+ (vector-ref e 1) len))
              (vector-set! e 2 (fx+ (vector-ref e 2) rows)))
            (vector-set! acc 0 (cons (vector kind len rows) l))))))

  (define (acc-entries acc) (reverse (vector-ref acc 0)))

  (define (emit-text! acc doc from to)
    (cond
      [(fx<= (fx- to from) (acc-limit acc)) (emit! acc short (fx- to from) (text-rows doc from to))]
      [(acc-read? acc) (emit-read-text! acc doc from to)]
      [else (emit! acc text (fx- to from) (text-rows doc from to))]))

  (define (emit-read-text! acc doc from to)
    (let ([limit (acc-limit acc)])
      (if (fx<= (fx- to from) limit)
          (emit! acc short (fx- to from) (text-rows doc from to))
          (let ([text-start from] [start from] [rows 0])
            (define (line! e)
              (if (fx> (fx- e start) limit)
                  (begin
                    (emit! acc short (fx- start text-start) rows)
                    (emit! acc line (fx- e start) 1)
                    (set! text-start e)
                    (set! rows 0))
                  (set! rows (fx+ rows 1)))
              (set! start e))
            (for-each-line-break doc from to line!)
            (when (fx< start to) (line! to))
            (emit! acc short (fx- to text-start) rows)))))

  (define (run-kind acc children start end)
    (if (and (null? children) (fx<= (fx- end start) (acc-limit acc))) short line))

  (define (split! acc doc F from to whole?)
    (let ([len (fx- to from)] [content-end (fx- (document:node-end F) 1)])
      (cond
        [(fx= len 0)]
        [(and (fx= to content-end) (fx= (atoms-in doc from to) len)) (emit! acc atoms len len)]
        [(and (fx= (chars-in doc from to) len) (fx= (atoms-in doc from to) 0)) (emit-text! acc doc from to)]
        [else
         (for-each-frame-run doc F from to (lambda (end) #f)
           (lambda (start end line? children more?)
             (if line?
                 (emit! acc (run-kind acc children start end) (fx- end start) 1)
                 (for-each (lambda (n) (emit-block! acc doc n whole?)) children))))])))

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

  (define (build-entries doc whole? limit read?)
    (let ([acc (make-acc limit read?)] [n (document:length doc)])
      (emit! acc gap 1 0)
      (split! acc doc (document:token doc 0) 1 (fx- n 1) whole?)
      (if (root-last-empty? doc) (emit! acc last-line 1 1) (emit! acc gap 1 0))
      (acc-entries acc)))

  ;; A leaf is a bytevector of kinds and three fxvectors of lengths, rows
  ;; and wrapped rows, not a record per entry: a leaf of 64 entries is four
  ;; objects, and an index of a million whole nodes holds an entry for
  ;; each. Where lines wrap, a line cut into pieces is drawn as them, each
  ;; a row of its own, so it counts one wrapped row a piece; text not
  ;; read for long lines counts its lines.
  (define leaf-max 64)
  (define branch-max 32)

  (define (leaf? x) (bytevector? (vector-ref x 0)))
  (define (size-of x) (if (leaf? x) (bytevector-length (vector-ref x 0)) (vector-length (vector-ref x 0))))

  (define (fxv-sum v)
    (let loop ([i 0] [s 0]) (if (fx= i (fxvector-length v)) s (loop (fx+ i 1) (fx+ s (fxvector-ref v i))))))

  (define (len-of x) (fxv-sum (vector-ref x 1)))
  (define (rows-of x) (fxv-sum (vector-ref x 2)))
  (define (wrapped-of x) (fxv-sum (vector-ref x 3)))

  ;; A long line is one of the rows counted as lines, and as many as its
  ;; pieces of those counted as pieces, which only an index read for long
  ;; lines counts exactly.
  (define-enumeration row-count (lines pieces) row-counts)

  (define (counted x count) (vector-ref x (if (eq? count 'pieces) 3 2)))

  (define (pieces-of len limit) (fxquotient (fx+ len (fx- limit 1)) limit))

  ;; A wrapped line too long to draw whole is cut every so many
  ;; positions, as one that does not wrap is.
  (define wrap-piece-length 512)

  ;; Where lines wrap, the pieces of a cut line each wrap from where the
  ;; first one drawn starts, so its rows of text depend on which pieces a
  ;; page holds. A line up to this long is drawn whole instead, one row
  ;; whose text every page lays out alike. A whole line is drawn past
  ;; the view at both ends, so the longer it may be, the more a screen
  ;; holds that no one sees: in densely coloured text, 4,096 drew, sent
  ;; and laid out a scroll, a jump and a key in the time pieces took,
  ;; 8,192 took 1.7 times as long to fill in a scroll where short lines
  ;; lead into long ones, and 16,384 took 3.9 times. A browser splits a
  ;; text node longer than 65,536 characters, so a whole line stays
  ;; under that.
  (define wrap-whole-length
    (let ([n 4096])
      (assert (fx<= wrap-piece-length n 65535))
      n))

  ;; The rows a line of LEN positions is where lines wrap. The index
  ;; counts by this and a draw cuts by it, so the two agree.
  (define (wrapped-pieces len)
    (if (fx> len wrap-whole-length) (pieces-of len wrap-piece-length) 1))

  (define (wrapped-rows kind len rows)
    (if (fx= kind line) (wrapped-pieces len) rows))

  (define (make-leaf entries)
    (let* ([n (length entries)] [k (make-bytevector n)] [l (make-fxvector n)] [r (make-fxvector n)] [w (make-fxvector n)])
      (let loop ([es entries] [i 0])
        (unless (null? es)
          (let ([kind (vector-ref (car es) 0)] [len (vector-ref (car es) 1)] [rows (vector-ref (car es) 2)])
            (bytevector-u8-set! k i kind)
            (fxvector-set! l i len)
            (fxvector-set! r i rows)
            (fxvector-set! w i (wrapped-rows kind len rows)))
          (loop (cdr es) (fx+ i 1))))
      (vector k l r w)))

  (define (make-branch children)
    (let ([v (list->vector children)])
      (vector v (apply fxvector (map len-of children)) (apply fxvector (map rows-of children))
              (apply fxvector (map wrapped-of children)))))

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
    (if (null? entries)
        (make-branch '())
        (make-branch (list (raise-up (map make-leaf (chunks entries leaf-max)))))))

  ;; KINDS holds each kind the rule asked about with its answer, so a kind
  ;; redefined to be whole, or no longer, is noticed. A line longer than
  ;; LIMIT positions is long. READ? says every line longer than LIMIT is
  ;; an entry of its own, so the wrapped rows are counted exactly.
  (define-record-type (row-index new-row-index row-index?)
    (sealed #t)
    (fields tree version kinds limit read?))

  (define (asking whole? kinds)
    (lambda (n)
      (let ([answer (whole? n)])
        (hashtable-set! kinds (document:node-kind n) answer)
        answer)))

  (define (make-row-index doc version whole? limit)
    (let ([kinds (make-eq-hashtable)])
      (new-row-index (tree-from-entries (build-entries doc (asking whole? kinds) limit #f)) version kinds limit #f)))

  (define (row-index-kinds-changed? idx kind-whole?)
    (let-values ([(ks vs) (hashtable-entries (row-index-kinds idx))])
      (exists (lambda (k v) (not (eq? v (kind-whole? k)))) (vector->list ks) (vector->list vs))))

  (define (row-index-rows idx count) (fxv-sum (counted (row-index-tree idx) count)))

  ;; A long line counted as its pieces counts all of them where it starts
  ;; before P: a piece's start is a draw's to place, past moved edges.
  (define (starts-in doc kind start o weight)
    (cond
      [(fx= o 0) 0]
      [(fx= kind gap) 0]
      [(fx= kind atoms) o]
      [(text-kind? kind) (fx+ 1 (newlines-in doc start (fx- (fx+ start o) 1)))]
      [else weight]))

  (define (starts-before t doc p count)
    (let down ([x t] [p p] [off 0] [rows 0])
      (let ([lens (vector-ref x 1)] [rs (counted x count)] [n (size-of x)])
        (let loop ([i 0] [p p] [off off] [rows rows])
          (cond
            [(fx= i n) rows]
            [(fx>= p (fxvector-ref lens i))
             (loop (fx+ i 1) (fx- p (fxvector-ref lens i)) (fx+ off (fxvector-ref lens i)) (fx+ rows (fxvector-ref rs i)))]
            [(leaf? x) (fx+ rows (starts-in doc (bytevector-u8-ref (vector-ref x 0) i) off p (fxvector-ref rs i)))]
            [else (down (vector-ref (vector-ref x 0) i) p off rows)])))))

  (define (row-index-starts-before idx doc p count) (starts-before (row-index-tree idx) doc p count))

  ;; The start of row N, and which piece of its line it is: always 0 but
  ;; in a long line counted as its pieces.
  (define (row-index-row-start idx doc n count)
    (let down ([x (row-index-tree idx)] [n n] [off 0])
      (let ([lens (vector-ref x 1)] [rs (counted x count)] [k (size-of x)])
        (let loop ([i 0] [n n] [off off])
          (cond
            [(fx= i k) (assertion-violation 'views "past the last row" n)]
            [(fx>= n (fxvector-ref rs i)) (loop (fx+ i 1) (fx- n (fxvector-ref rs i)) (fx+ off (fxvector-ref lens i)))]
            [(leaf? x)
             (let ([kind (bytevector-u8-ref (vector-ref x 0) i)])
               (cond
                 [(fx= n 0) (values off 0)]
                 [(fx= kind atoms) (values (fx+ off n) 0)]
                 [(text-kind? kind) (values (document:line-start doc (fx+ (document:line doc off) n)) 0)]
                 [else (values off n)]))]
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

  ;; How long the line holding P is, where the index keeps that line as
  ;; an entry of its own, as it does every long line once read; else #f.
  (define (row-index-line-length idx p)
    (let-values ([(kind start len) (entry-at (row-index-tree idx) p)])
      (and kind (fx= kind line) len)))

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

  (define (for-each-entry t a z proc)
    (let down ([x t] [off 0])
      (let ([lens (vector-ref x 1)] [k (size-of x)])
        (let loop ([i 0] [off off])
          (when (and (fx< i k) (fx< off z))
            (let ([e (fx+ off (fxvector-ref lens i))])
              (when (fx> e a)
                (if (leaf? x)
                    (proc (bytevector-u8-ref (vector-ref x 0) i) off (fxvector-ref lens i))
                    (down (vector-ref (vector-ref x 0) i) off)))
              (loop (fx+ i 1) e)))))))

  ;; The starts, in order, of the long lines in [A, Z), as
  ;; row-index-block-at gives them, and the index with the text it read
  ;; for them kept as read, so that no later draw reads it again.
  (define (row-index-long-lines idx doc a z)
    (if (fx>= a z)
        (values '() idx)
        (let ([limit (row-index-limit idx)] [found '()] [reads '()])
          (define (long! at len) (when (fx> len limit) (set! found (cons at found))))
          (for-each-entry (row-index-tree idx) a z
            (lambda (kind start len)
              (cond
                [(fx= kind line) (long! start len)]
                [(fx= kind text)
                 (let ([from (line-start-at idx doc (fxmax a start))]
                       [to (line-end-at idx doc (fx- (fxmin z (fx+ start len)) 1))]
                       [acc (make-acc limit #t)])
                   (emit-read-text! acc doc from to)
                   (let ([es (acc-entries acc)])
                     (let loop ([es es] [at from])
                       (unless (null? es)
                         (when (fx= (vector-ref (car es) 0) line) (long! at (vector-ref (car es) 1)))
                         (loop (cdr es) (fx+ at (vector-ref (car es) 1)))))
                     (set! reads (cons (vector from to es) reads))))])))
          (values (reverse found)
                  (if (null? reads)
                      idx
                      (new-row-index
                        (fold-left (lambda (t r) (splice t doc (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) 0)) (row-index-tree idx) reads)
                        (row-index-version idx) (row-index-kinds idx) limit (row-index-read? idx)))))))

  ;; Every text not yet read is read once, so the wrapped rows are exact
  ;; from then on; the index's updates read what they put in.
  (define (row-index-read idx doc)
    (if (row-index-read? idx)
        idx
        (let-values ([(starts read) (row-index-long-lines idx doc 0 (document:length doc))])
          (new-row-index (row-index-tree read) (row-index-version read) (row-index-kinds read) (row-index-limit read) #t))))

  (define (line-start-at idx doc p) (let-values ([(kind s e) (row-index-block-at idx doc p)]) s))

  (define (line-end-at idx doc p) (let-values ([(kind s e) (row-index-block-at idx doc p)]) e))

  (define (piece doc kind start a b shift)
    (let ([len (fx- b a)])
      (cond
        [(fx= len 0) #f]
        [(fx= kind gap) (vector gap len 0)]
        [(fx= kind atoms) (vector atoms len len)]
        [(text-kind? kind) (vector kind len (text-rows doc (fx+ start a shift) (fx+ start b shift)))]
        [(fx= a 0) (vector kind len 1)]
        [else (assertion-violation 'views "a row cut inside" kind a b)])))

  (define (merge-entries es)
    (let loop ([es es] [acc '()])
      (cond
        [(null? es) (reverse acc)]
        [(and (pair? acc) (fx= (vector-ref (car acc) 0) (vector-ref (car es) 0)) (joinable? (vector-ref (car es) 0)))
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
    (let ([nodes (if (fx= (size-of t) 0)
                     (map make-leaf (chunks (merge-entries new) leaf-max))
                     (go (vector-ref (vector-ref t 0) 0) 0))])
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
  ;; Returns the index and the stretch of DOC whose rows the edit made
  ;; anew: every row that ends at or before its start, or starts at or
  ;; after its end, is as it was.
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
          (let ([fresh (make-row-index doc version whole? (row-index-limit idx))])
            (values (if (row-index-read? idx) (row-index-read fresh doc) fresh) 0 (document:length doc))))))

  (define (update-in idx doc version s r k whole? F)
    (let* ([t (row-index-tree idx)]
           [kinds (row-index-kinds idx)]
           [whole? (asking whole? kinds)]
           [delta (fx- k r)]
           [root? (fx= (document:node-start F) 0)]
           [ce (fx- (document:node-end F) 1)]
           [own-text? #f]
           [own-newline? #f])
      ;; Only an insertion of text and nodes together walks its children,
      ;; so a list's rows set anew, all atoms, cost no walk of the rows.
      (when (fx> k 0)
        (let ([text-chars (fx- (chars-in doc s (fx+ s k)) (atoms-in doc s (fx+ s k)))])
          (cond
            [(fx= text-chars 0)]
            [(and (fx= text-chars k) (own? doc F s))
             (set! own-text? #t)
             (set! own-newline? (fx> (newlines-in doc s (fx+ s k)) 0))]
            [else
             (document:for-each-child F s (fx+ s k)
               (lambda (child at)
                 (when (string? child)
                   (set! own-text? #t)
                   (when (fx< (document:line doc at) (document:line doc (fx+ at (string-length child))))
                     (set! own-newline? #t)))))])))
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
          (let ([acc (make-acc (row-index-limit idx) (row-index-read? idx))])
            (cond
              [(and textless? (fx= (atoms-in doc a b) (fx- b a))) (emit! acc atoms (fx- b a) (fx- b a))]
              [textless? (document:for-each-child F a b (lambda (c at) (emit-block! acc doc c whole?)))]
              [one-line? (emit! acc (if (and (fx= (chars-in doc a b) (fx- b a)) (fx= (atoms-in doc a b) 0)) (run-kind acc '() a b) line) (fx- b a) 1)]
              [else (split! acc doc F a b whole?)])
            (let ([tail? (and root? (fx= b ce))])
              (when tail?
                (if (root-last-empty? doc) (emit! acc last-line 1 1) (emit! acc gap 1 0)))
              (let* ([b (if tail? (fx+ b 1) b)]
                     [t2 (splice t doc a (fx- b delta) (acc-entries acc) delta)])
                (values (new-row-index t2 version kinds (row-index-limit idx) (row-index-read? idx)) a b)))))))))
