#!tuna
(plugin (database grid))
(import (buffers) (document) (views) (layout) (editing) (keys) (commands) (modes) (mode-icons) (web) (haml) (hooks) (options) (tables)
        (header-line) (icons) (ui) (undo) (files) (saved)
        (database shown) (database catalogue) (database rows) (database definitions) (database connections) (database session)
        (database table) (database look) (database changes) (database waiting))

;; A row is a line of the buffer's text, a value and a tab for each column
;; shown. A span source marks the cells as each screen is drawn, and CSS
;; lays them out. columns are the shown columns' indexes in the table,
;; left to right; widths, those the user gave, and hidden go by a
;; column's name, so they stay with it when the table is changed. found is
;; the widths found from the values, which stay as they were found, so that
;; reading on moves no column. cells keeps what is said of the values in
;; the rows drawn lately. searched is what isearch looked for
;; last.
(define-record-type (%grid %make-grid grid?)
  (sealed #t)
  (fields (immutable buffer grid-buffer) (immutable table grid-table) (mutable columns) (mutable infos) widths found (mutable hidden)
          (mutable frozen) (mutable rows) (mutable searched) cells (mutable added) (mutable touched) (mutable edit) (mutable spread-width)))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %grid) (lambda (r port write) (fprintf port "#<database grid ~a>" (buffers:name (grid-buffer r)))))
    (values)))

(define-record-type (%column-info make-%info %info?) (sealed #t)
  (fields (immutable index %info-index) (immutable kind %info-kind) (immutable align %info-align) (immutable width %info-width) (immutable left %info-left)
          (immutable reference? %info-reference?)))

(define %grids (make-ephemeron-eq-hashtable))
(define (of buffer) (and buffer (eq-hashtable-ref %grids buffer #f)))
(define (in view) (and view (of (views:buffer view))))
(define (%every) (filter values (map of (buffers:all))))
;; Those of tables, which the results of statements are not.
(define (all) (remp (lambda (g) (database/table:result? (grid-table g))) (%every)))

(define (here who)
  (or (in (views:current)) (error who "Not in the rows of a table")))

(tables:define-table keymap "Keys in the rows of a table.")
(tables:define-table head-keymap "Clicks on a column's name.")
(tables:define-table result-head-keymap "Clicks on the name of a column of a statement's result.")
(tables:define-table handle-keymap "The edge of a column, which the page drags.")
(tables:define-table reference-keymap "Clicks on the arrow after a foreign key.")
(tables:define-table mark-keymap "Clicks before a row.")
(tables:define-table %cell-keymap)
(hooks:define-hook mode-hook "Called in the buffer of a table's rows when its mode is set.")

(hooks:define-hook feet
  "Called with a table's rows and a view at each draw; the first HTML an entry returns, and not #f, stands under the rows, or in their place where there are none.")

(modes:define-major-mode mode (parent modes:special) (lighter "Table") (keymap keymap) (hook mode-hook) (plugin-only #t))

;;; What is remembered of each table's look

(define (%look? v)
  (and (list? v) (= (length v) 5) (list? (car v)) (= (length (car v)) 4) (for-all (lambda (s) (or (not s) (string? s))) (car v))
       (list? (cadr v)) (for-all (lambda (w) (and (pair? w) (string? (car w)) (fixnum? (cdr w)) (fx<= narrowest (cdr w) widest))) (cadr v))
       (list? (caddr v)) (for-all string? (caddr v)) (or (not (cadddr v)) (and (fixnum? (cadddr v)) (fx>= (cadddr v) 0)))
       (let ([order (list-ref v 4)]) (and (list? order) (for-all (lambda (o) (and (pair? o) (string? (car o)) (boolean? (cdr o)))) order)))))

;; Lists of what names a table, the widths the user gave, the hidden
;; columns, how many are frozen or #f, and the order.
(saved:define-saved looks '() (lambda (v) (and (list? v) (for-all %look? v))))

(define %most-looks 500)

(define (%look-name t) (list (database/table:definition-name t) (database/table:database t) (database/table:schema t) (database/table:name t)))

(define (remember! g) (unless (database/table:result? (grid-table g)) (%remember! g)))

(define (%remember! g)
  (let* ([t (grid-table g)] [name (%look-name t)] [others (remp (lambda (l) (equal? name (car l))) (looks))]
         [look (list name (vector->list (hashtable-cells (%grid-widths g))) (%grid-hidden g) (%grid-frozen g) (database/table:order t))]
         [look (cons* name (map (lambda (c) (cons (car c) (cdr c))) (cadr look)) (cddr look))])
    (saved:set! looks
      (if (equal? (cdr look) '(() () #f ()))
          others
          (cons look (if (fx>= (length others) %most-looks) (list-head others (fx- %most-looks 1)) others))))))

(define (look-of t) (assoc (%look-name t) (looks)))
(define (remembered-order t) (let ([l (look-of t)]) (if l (list-ref l 4) '())))

;;; Columns

(define (relation g) (database/table:relation (grid-table g)))
(define (column-count g) (length (%grid-columns g)))
(define (%info g k) (vector-ref (%grid-infos g) k))
(define (column-index g k) (%info-index (%info g k)))
(define (column-kind g k) (%info-kind (%info g k)))
(define (column-width g k) (%info-width (%info g k)))
(define (field g k) (relation-column (relation g) (column-index g k)))
(define (columns g) (%grid-columns g))
(define (hidden g) (%grid-hidden g))

(define (place-of-column g index)
  (let loop ([columns (%grid-columns g)] [k 0]) (cond [(null? columns) #f] [(eqv? index (car columns)) k] [else (loop (cdr columns) (fx+ k 1))])))

;; The key's columns stay, when they are the first, as far as the user has
;; not said otherwise; a table of one column has nothing to scroll.
(define (frozen g)
  (let* ([t (grid-table g)] [n (column-count g)])
    (fxmin (fx- n 1)
      (or (%grid-frozen g)
          (let loop ([columns (%grid-columns g)] [k 0])
            (if (and (pair? columns) (fx< k 3) (%names-row? g t (car columns))) (loop (cdr columns) (fx+ k 1)) k))))))

(define (%names-row? g t index)
  (if (database/table:result? t) (%leads-on? t (relation-column (relation g) index) index) (database/table:key-column? t index)))

(define %sampled-rows 200)

;; Room for the arrow of the sort is kept whether or not it is there, so that
;; sorting moves no column.
(define (%texts g kind index from n)
  (let ([t (grid-table g)])
    (map (lambda (i)
           (let* ([i (fx+ from i)] [v (database/table:value t i index)] [cut (database/table:cut t i index)] [word (cell-word v cut)])
             (string-append (cell-text kind v cut) (if word (string-append " " word) ""))))
         (iota n))))

(define (%marks-room g index) (if (database/table:key-column? (grid-table g) index) 4 2))
(define (%after-room g index) (if (database/table:foreign-key-of (grid-table g) index) 2 0))

(define (%width-of-rows g index from n)
  (let* ([f (relation-column (relation g) index)] [kind (field-kind (database/table:dialect (grid-table g)) f)])
    (default-width kind f (%marks-room g index) (%after-room g index) (%texts g kind index from n))))

(define (content-width g index) (%width-of-rows g index 0 (fxmin %sampled-rows (database/table:count (grid-table g)))))

(hooks:define-hook room-taken
  "Called with a table's rows and the width of a view that shows them, in letters; each entry returns how much of it it takes from them.")

(define (%wanted g index)
  (let* ([f (relation-column (relation g) index)] [name (field-name f)])
    (if (or (not (eq? 'text (field-kind (database/table:dialect (grid-table g)) f))) (hashtable-ref (%grid-widths g) name #f))
        0
        (fxmax 0
          (fx- (natural-width f (%marks-room g index) (%after-room g index)
                 (%texts g 'text index 0 (fxmin %sampled-rows (database/table:count (grid-table g)))))
            (hashtable-ref (%grid-found g) name widest))))))

;; Columns only widen, and only as a view does, so that reading, sorting
;; and filtering move none.
(define (%spread! g width)
  (%grid-spread-width-set! g width)
  (let* ([spare (fx- width (total-width g) 4 (fold-left (lambda (n entry) (fx+ n (entry g width))) 0 (hooks:entries room-taken)))]
         [wanted (map (lambda (index) (cons index (%wanted g index))) (%grid-columns g))]
         [sum (fold-left (lambda (n w) (fx+ n (cdr w))) 0 wanted)])
    (when (and (fx> spare 0) (fx> sum 0))
      (for-each
        (lambda (w)
          (let ([name (field-name (relation-column (relation g) (car w)))] [more (if (fx<= sum spare) (cdr w) (fxquotient (fx* spare (cdr w)) sum))])
            (hashtable-set! (%grid-found g) name (fx+ (hashtable-ref (%grid-found g) name 0) more))))
        wanted)
      (%lay-out-columns! g))))

(define (%width-of! g f index)
  (let ([name (field-name f)])
    (or (hashtable-ref (%grid-widths g) name #f)
        (hashtable-ref (%grid-found g) name #f)
        (let ([w (content-width g index)])
          (hashtable-set! (%grid-found g) name w)
          w))))

;; Half a number is a wrong one, and a title's end is what tells it from the
;; next, so a column widens for longer values among the N rows read from
;; FROM on, unless the user set its width.
(define (%widen! g from n)
  (let ([wider? (fold-left
                  (lambda (wider? index)
                    (let* ([name (field-name (relation-column (relation g) index))] [found (hashtable-ref (%grid-found g) name #f)])
                      (if (or (not found) (hashtable-ref (%grid-widths g) name #f))
                          wider?
                          (let ([w (fxmax found (%width-of-rows g index from n))])
                            (hashtable-set! (%grid-found g) name w)
                            (or wider? (fx> w found))))))
                  #f (%grid-columns g))])
    (when wider? (%lay-out-columns! g))))

(define (%tell-covered! g)
  (buffers:with-buffer (grid-buffer g)
    (options:set-local! views:covered-columns
      (let ([k (frozen g)]) (if (fx> k 0) (%right-of (%info g (fx- k 1))) 0)))))

(define (%right-of info) (fx+ (%info-left info) (%info-width info)))

;; A result's key has one arrow, however many columns it is of.
(define (%leads-on? t f index)
  (let ([key (database/table:foreign-key-of t index)])
    (and key (or (not (database/table:result? t)) (string=? (field-name f) (car (foreign-key-columns key)))))))

(define (%lay-out-columns! g)
  (let* ([t (grid-table g)] [r (relation g)] [dialect (database/table:dialect t)]
         [shown (filter (lambda (i) (let ([f (relation-column r i)]) (and (field-readable? f) (not (member (field-name f) (%grid-hidden g))))))
                        (iota (vector-length (relation-columns r))))])
    (%grid-columns-set! g shown)
    (let loop ([columns shown] [left 0] [infos '()])
      (if (null? columns)
          (%grid-infos-set! g (list->vector (reverse infos)))
          (let* ([index (car columns)] [f (relation-column r index)] [kind (field-kind dialect f)] [w (%width-of! g f index)])
            (loop (cdr columns) (fx+ left w)
              (cons (make-%info index kind (and (eq? kind 'number) "end") w left (%leads-on? t f index)) infos)))))
    (%tell-covered! g)))

(define (total-width g)
  (let ([n (column-count g)]) (if (fx= n 0) 0 (%right-of (%info g (fx- n 1))))))

(define (set-width! g k w)
  (hashtable-set! (%grid-widths g) (field-name (field g k)) (fxmax narrowest (fxmin widest w)))
  (%lay-out-columns! g)
  (remember! g))

(define (freeze! g n)
  (%grid-frozen-set! g n)
  (%tell-covered! g)
  (remember! g))

(define (hide! g names)
  (let ([places (map (lambda (v) (let-values ([(i k) (cell-at g (views:point v))]) (list v i (and (fx> (%grid-rows g) 0) (column-index g k))))) (views:showing (grid-buffer g)))])
    (%grid-hidden-set! g names)
    (%lay-out-columns! g)
    (when (some-row? g) (%rewrite-around! g (if (pair? places) (cadar places) 0)))
    (for-each
      (lambda (p)
        (when (caddr p)
          (go! g (car p) (cadr p)
            (let next ([index (caddr p)])
              (cond [(place-of-column g index)] [(fx< index (vector-length (relation-columns (relation g)))) (next (fx+ index 1))] [else (column-count g)])))))
      places)
    (remember! g)))

;;; Text

(define-syntax %write!
  (syntax-rules () [(_ g body ...) (buffers:with-silent-edits (grid-buffer g) body ...)]))

(define (value g i k) (database/table:value (grid-table g) i (column-index g k)))
(define (cut g i k) (database/table:cut (grid-table g) i (column-index g k)))

(define (%row-text g i)
  (call-with-string-output-port
    (lambda (p)
      (vector-for-each
        (lambda (info)
          (let ([index (%info-index info)] [t (grid-table g)])
            (put-string p (cell-text (%info-kind info) (database/table:value t i index) (database/table:cut t i index)))
            (put-char p #\tab)))
        (%grid-infos g))
      (put-char p #\newline))))

(define (%row-datum g i) (%row '() (%row-text g i)))

(define (%data g from n) (apply document:from-datum (map (lambda (i) (%row-datum g (fx+ from i))) (iota n))))

(define (%doc g) (buffers:document (grid-buffer g)))

;; The text of row I starts past the openings of its node and, for the
;; first, of the root. After the rows stands what is said at their foot.
(define (%row-start doc i) (fx+ (if (fx= i 0) 0 (document:line-start doc (fx+ i 1))) 2))
(define (%row-opening doc i) (fx- (%row-start doc i) 1))
(define (%foot-start doc) (fx- (document:length doc) 2))

(define %rows-at-once 1000)

(define (%add-rows! g at from n)
  (let loop ([at at] [from from] [n n])
    (when (fx> n 0)
      (let* ([z (fxmin n %rows-at-once)] [before (document:length (%doc g))])
        (%write! g (buffers:splice! (grid-buffer g) at at (%data g from z)))
        (%grid-rows-set! g (fx+ (%grid-rows g) z))
        (loop (fx+ at (fx- (document:length (%doc g)) before)) (fx+ from z) (fx- n z))))))

(define (%added-ids g) (map change-id (database/table:added (grid-table g))))

(define (%changed-keys g)
  (let ([t (grid-table g)])
    (filter values (map change-key (database/waiting:table-changes (database/table:subject t) (database/table:schema t) (database/table:name t))))))

(define (%note-drawn! g)
  (%grid-added-set! g (%added-ids g))
  (%grid-touched-set! g (%changed-keys g))
  (%note-modified! g))

(define (%rewrite! g)
  (hashtable-clear! (%grid-cells g))
  (%grid-edit-set! g #f)
  (let ([doc (%doc g)])
    (%write! g (buffers:splice! (grid-buffer g) 1 (%foot-start doc) (document:from-datum)))
    (%grid-rows-set! g 0)
    (%add-rows! g 1 0 (database/table:count (grid-table g)))
    (%note-drawn! g)))

;; The rows with other columns than they had. Row I is changed only where
;; its text differs, so what stands at a cell of it, as a menu does, stays.
(define (%rewrite-around! g i)
  (hashtable-clear! (%grid-cells g))
  (let ([n (%grid-rows g)] [b (grid-buffer g)])
    (when (fx< (fx+ i 1) n) (%write! g (buffers:splice! b (%row-opening (%doc g) (fx+ i 1)) (%foot-start (%doc g)) (document:from-datum))))
    (when (fx> i 0) (%write! g (buffers:splice! b 1 (%row-opening (%doc g) i) (document:from-datum))))
    (let* ([doc (%doc g)] [start (%row-start doc 0)] [old (document:text doc start (fx- (document:line-start doc (fx+ (document:line doc start) 1)) 1))]
           [new (%row-text g i)] [new (substring new 0 (fx- (string-length new) 1))] [short (fxmin (string-length old) (string-length new))]
           [same (let loop ([k 0]) (if (and (fx< k short) (char=? (string-ref old k) (string-ref new k))) (loop (fx+ k 1)) k))]
           [tail (let loop ([k 0])
                   (if (and (fx< k (fx- short same)) (char=? (string-ref old (fx- (string-length old) k 1)) (string-ref new (fx- (string-length new) k 1)))) (loop (fx+ k 1)) k))])
      (%write! g
        (buffers:splice! b (fx+ start same) (fx- (fx+ start (string-length old)) tail) (document:from-datum (substring new same (fx- (string-length new) tail))))))
    (%grid-rows-set! g 1)
    (%add-rows! g (%foot-start (%doc g)) (fx+ i 1) (fx- n i 1))
    (%add-rows! g 1 0 i)))

(define (%remove-rows! g indexes)
  (for-each
    (lambda (i)
      (let ([doc (%doc g)])
        (%write! g
          (buffers:splice! (grid-buffer g) (%row-opening doc i) (if (fx= (fx+ i 1) (%grid-rows g)) (%foot-start doc) (%row-opening doc (fx+ i 1)))
            (document:from-datum)))
        (%grid-rows-set! g (fx- (%grid-rows g) 1))))
    (list-sort fx> indexes)))

;; A view at its first row has nothing above to stay on, and would show
;; the rows put in and ask for more: it is laid on the row it showed. That
;; is asked of the place views keeps, since what a page last told may be
;; from before a command took the view elsewhere.
(define (%add-rows-above! g n)
  (let* ([b (grid-buffer g)]
         [at-top (filter (lambda (v)
                           (fx= 0 (%row-of (%doc g) (views:edges-start (views:edges v #f)))))
                         (views:showing b))])
    (%add-rows! g 1 0 n)
    (for-each (lambda (v) (views:place! v (%row-start (%doc g) n) (views:edge start))) at-top)))

(define %leaving '())

(define (%follow-table! t what)
  (let ([g (find (lambda (g) (eq? t (grid-table g))) (%every))])
    (when g
      (cond
        [(eq? what 'replacing)
         (set! %leaving
           (if (some-row? g)
               (map (lambda (v) (let-values ([(i k) (point-cell g v)]) (list v (database/table:row-key t i) (column-index g k)))) (views:showing (grid-buffer g)))
               '()))]
        [(eq? what 'replaced)
         (let ([empty? (not (some-row? g))])
           (%lay-out-columns! g)
           (%widen! g 0 (database/table:count t))
           (%rewrite! g)
           ;; What stood here was the message at the foot, and a view
           ;; stays on what it shows as text is put in above it. The
           ;; place a view has from before a restart is at the foot too.
           (when (and empty? (some-row? g))
             (for-each (lambda (v) (go! g v 0 0) (views:place! v (views:point v) (views:edge start))) (views:showing (grid-buffer g)))))
         ;; The view the command runs in goes on from here by itself.
         (for-each (lambda (l) (go! g (car l) (or (database/table:row-index t (cadr l)) 0) (or (place-of-column g (caddr l)) 0))) %leaving)
         (set! %leaving '())
         (remember! g)]
        [(eq? what 'about) (void)]
        [(eq? what 'linked) (hashtable-clear! (%grid-cells g)) (hashtable-clear! (%grid-found g)) (%lay-out-columns! g)]
        [(eq? (car what) 'dropped)
         (let ([before (length (%grid-added g))]) (%remove-rows! g (map (lambda (i) (fx+ i before)) (cadr what))))]
        [(eq? (car what) 'after) (let ([n (cadr what)]) (%widen! g (fx- (database/table:count t) n) n) (%add-rows! g (%foot-start (%doc g)) (fx- (database/table:count t) n) n))]
        ;; Once the first row is held the new ones stand before it.
        [(eq? (car what) 'before)
         (let ([n (fx+ (cadr what) (fx- (length (%added-ids g)) (length (%grid-added g))))])
           (%widen! g 0 n)
           (%add-rows-above! g n)
           (%note-drawn! g))]
        [else (%again! g (cadr what) (caddr what))])
      (buffers:with-buffer (grid-buffer g) (options:set-local! views:holds-all? (and (database/table:all-read? t) #t))))))

;; The rows of a view were read once more to have more of them, from the
;; first or the last on, so each place moves by as many as came before it.
(define (%again! g before end)
  (let* ([by (if (eq? end 'last) (fx- (database/table:held-rows (grid-table g)) before) 0)]
         [places (map (lambda (v) (let-values ([(i k) (cell-at g (views:point v))]) (list v i k))) (views:showing (grid-buffer g)))]
         [tops (map (lambda (p) (exists (lambda (c) (views:edges-start (views:edges (car p) c))) (web:clients))) places)]
         [tops (map (lambda (at) (and at (%row-of (%doc g) at))) tops)])
    (%rewrite! g)
    (for-each
      (lambda (p top)
        (go! g (car p) (fx+ (cadr p) by) (caddr p))
        (when top (views:place! (car p) (%row-start (%doc g) (%clamp-row g (fx+ top by))) (views:edge start))))
      places tops)))

;; Writes what differs of row I, so that a view's place in it stays.
(define (%update-row! g i)
  (let* ([doc (%doc g)] [start (%row-start doc i)] [old (document:text doc start (fx- (document:line-start doc (fx+ (document:line doc start) 1)) 1))]
         [new (%row-text g i)] [new (substring new 0 (fx- (string-length new) 1))] [short (fxmin (string-length old) (string-length new))]
         [same (let loop ([k 0]) (if (and (fx< k short) (char=? (string-ref old k) (string-ref new k))) (loop (fx+ k 1)) k))]
         [tail (let loop ([k 0])
                 (if (and (fx< k (fx- short same)) (char=? (string-ref old (fx- (string-length old) k 1)) (string-ref new (fx- (string-length new) k 1)))) (loop (fx+ k 1)) k))])
    (unless (and (fx= same (string-length old)) (fx= same (string-length new)))
      (%write! g
        (buffers:splice! (grid-buffer g) (fx+ start same) (fx- (fx+ start (string-length old)) tail) (document:from-datum (substring new same (fx- (string-length new) tail))))))))

;; The row of the table that stands at row I of the grid, while the grid
;; still shows the new rows old and the table has count of them.
(define (%key-shown g i old count)
  (let ([n (length old)])
    (if (fx< i n) (list 'new (list-ref old i)) (database/table:row-key (grid-table g) (fx+ i (fx- count n))))))

(define (%shown-row g key old)
  (let ([t (grid-table g)])
    (if (eq? 'new (car key))
        (let loop ([ids old] [i 0]) (cond [(null? ids) #f] [(eq? (cadr key) (car ids)) i] [else (loop (cdr ids) (fx+ i 1))]))
        (let ([i (database/table:row-index t key)])
          (and i (fx+ i (fx- (length old) (length (database/table:added t)))))))))

(define (%sync! g)
  (let ([t (grid-table g)])
    (when (and (database/table:held t) (relation g) (fx> (column-count g) 0))
      (hashtable-clear! (%grid-cells g))
      (let ([added (%added-ids g)] [edited (editing-row g)])
        (unless edited (%grid-edit-set! g #f))
        (unless (equal? added (%grid-added g))
          ;; The new rows are written again, which would take what is
          ;; being typed in one of them.
          (let* ([old (%grid-added g)] [empty? (not (some-row? g))] [edit (%grid-edit g)]
                 [places (if empty?
                             '()
                             (map (lambda (v)
                                    (let-values ([(i k) (point-cell g v)])
                                      (list v (%key-shown g i old (length added)) (column-index g k) i)))
                               (views:showing (grid-buffer g))))]
                 [typed (and edit (let ([i (%shown-row g (car edit) old)] [k (place-of-column g (cdr edit))])
                                    (and i k (let ([range (cell-range g i k)]) (document:text (%doc g) (car range) (cdr range))))))])
            (%grid-edit-set! g #f)
            (%remove-rows! g (iota (length (%grid-added g))))
            (%add-rows! g 1 0 (length added))
            (%grid-added-set! g added)
            (for-each
              (lambda (p)
                (go! g (car p) (or (database/table:row-index t (cadr p)) (fxmin (cadddr p) (fx- (%grid-rows g) 1))) (or (place-of-column g (caddr p)) 0)))
              places)
            (when (and empty? (some-row? g))
              (for-each (lambda (v) (go! g v 0 0) (views:place! v (views:point v) (views:edge start))) (views:showing (grid-buffer g))))
            (let* ([i (and typed (database/table:row-index t (car edit)))] [k (and i (place-of-column g (cdr edit)))])
              (when k
                (begin-text! g i k typed)
                (set! edited i)))))
        (let ([keys (%changed-keys g)])
          (define (update! i) (when (and i (fx< i (%grid-rows g)) (not (eqv? i edited))) (%update-row! g i) (%widen! g i 1)))
          (for-each (lambda (key) (update! (database/table:row-index t key))) (append (remp (lambda (key) (member key keys)) (%grid-touched g)) keys))
          (do ([i 0 (fx+ i 1)]) ((fx= i (length added))) (update! i))
          (%grid-touched-set! g keys)
          (%note-modified! g))))))

(define (%note-modified! g)
  (buffers:set-modified! (grid-buffer g) (pair? (%changed-ids g))))

(define (%changed-ids g)
  (let ([t (grid-table g)]) (database/waiting:table-changes (database/table:subject t) (database/table:schema t) (database/table:name t))))

(define (%follow-waiting! subject)
  (for-each (lambda (g) (when (equal? subject (database/table:subject (grid-table g))) (%sync! g))) (all)))

;; The place is found by the row's key, so that rows read above it do not move
;; it.
(define (editing-row g)
  (let ([e (%grid-edit g)]) (and e (database/table:row-index (grid-table g) (car e)))))

(define (editing-cell g)
  (let* ([i (editing-row g)] [k (and i (place-of-column g (cdr (%grid-edit g))))]) (and k (cons i k))))

(define (typed-text g)
  (let ([cell (editing-cell g)])
    (and cell (let ([range (cell-range g (car cell) (cdr cell))]) (document:text (%doc g) (car range) (cdr range))))))

(define (begin-text! g i k text)
  (let ([range (cell-range g i k)])
    (%grid-edit-set! g (cons (database/table:row-key (grid-table g) i) (column-index g k)))
    (hashtable-clear! (%grid-cells g))
    (%write! g (buffers:splice! (grid-buffer g) (car range) (cdr range) (document:from-datum text)))
    (buffers:with-buffer (grid-buffer g) (options:unset-local! undo:limit))
    (undo:forget! (grid-buffer g))))

(define (end-text! g)
  (let ([i (editing-row g)])
    (%grid-edit-set! g #f)
    (hashtable-clear! (%grid-cells g))
    (buffers:with-buffer (grid-buffer g) (options:set-local! undo:limit 0))
    (undo:forget! (grid-buffer g))
    (when i (%update-row! g i))
    ;; Typing marked the buffer, whether or not it came to a change.
    (%note-modified! g)))

(define (%refuse-outside g edit)
  (let ([cell (and g (editing-cell g))])
    (cond
      [(not cell) "e edits a cell"]
      [(not (let ([range (cell-range g (car cell) (cdr cell))] [start (buffers:edit-start edit)])
              (fx<= (car range) start (fx+ start (buffers:piece-length (buffers:edit-removed edit))) (cdr range))))
       "Only this cell is being edited"]
      [(exists (lambda (ch) (memv ch '(#\tab #\newline #\return))) (string->list (document:text (buffers:piece-document (buffers:edit-inserted edit)))))
       "A value with a tab or a line break is edited in a buffer of its own: v"]
      [else #t])))

;;; Places

(define (rows g) (%grid-rows g))
(define (%row-of doc p) (fx- (document:line doc p) 1))
(define (%clamp-row g i) (fxmax 0 (fxmin i (fx- (%grid-rows g) 1))))

(define (%cells g doc i)
  (let* ([start (%row-start doc i)] [text (document:text doc start (fx- (document:line-start doc (fx+ (document:line doc start) 1)) 1))]
         [cells (make-vector (column-count g))])
    (let loop ([at 0] [from 0] [k 0])
      (cond
        [(fx= k (vector-length cells)) cells]
        [(char=? (string-ref text at) #\tab)
         (vector-set! cells k (cons (fx+ start from) (fx+ start at)))
         (loop (fx+ at 1) (fx+ at 1) (fx+ k 1))]
        [else (loop (fx+ at 1) from k)]))))

(define (%column-at cells p)
  (let loop ([k (fx- (vector-length cells) 1)])
    (if (or (fx<= k 0) (fx<= (car (vector-ref cells k)) p)) (fxmax k 0) (loop (fx- k 1)))))

(define (cell-at g p)
  (if (fx= (%grid-rows g) 0)
      (values 0 0)
      (let* ([doc (%doc g)] [i (%clamp-row g (%row-of doc p))]) (values i (%column-at (%cells g doc i) p)))))

(define (point-cell g view) (cell-at g (views:point view)))

(define (cell-range g i k)
  (vector-ref (%cells g (%doc g) (%clamp-row g i)) (fxmax 0 (fxmin k (fx- (column-count g) 1)))))

(define (go! g view i k) (when (fx> (%grid-rows g) 0) (views:set-point! view (car (cell-range g i k)))))

(define (leave-at! g i k) (when (fx> (%grid-rows g) 0) (views:set-last-point! (grid-buffer g) (car (cell-range g i k)))))

(define (some-row? g) (fx> (%grid-rows g) 0))

;; A cell of a frozen column is in view however far the others are
;; scrolled, so with point in one it is the first of those others that is
;; kept in view, beside it.
(define (%range view)
  (let ([g (in view)])
    (and g (some-row? g)
         (let*-values ([(i k) (point-cell g view)] [(cell) (values (cell-range g i (%column-kept g k)))]) (cons (car cell) (fx+ (cdr cell) 1))))))

(define (%column-kept g k) (fxmax k (frozen g)))

;;; The region, a rectangle of cells

(define (rectangle g view)
  (let* ([cursor (car (views:cursors view))] [m (views:cursor-mark cursor)] [p (views:cursor-point cursor)])
    (and m (some-row? g) (not (fx= m p))
         (let-values ([(i k) (cell-at g p)] [(j l) (cell-at g m)])
           (vector (fxmin i j) (fxmax i j) (fxmin k l) (fxmax k l))))))

(define (%describe-region view)
  (let* ([g (in view)] [r (and g (rectangle g view))])
    (and r (format "~a × ~a cells" (grouped (fx+ 1 (fx- (vector-ref r 1) (vector-ref r 0)))) (fx+ 1 (fx- (vector-ref r 3) (vector-ref r 2)))))))

(define (in-rectangle? r i k) (and r (fx<= (vector-ref r 0) i (vector-ref r 1)) (fx<= (vector-ref r 2) k (vector-ref r 3))))

;;; What a screen draws

;; A draw procedure is given no client, and the span source is called
;; first, so it leaves here what the rows of the same screen need. tracks
;; and places hold what every cell of a column draws alike, cells the places
;; of the cells in the rows asked about so far, and key what all of it
;; depends on, by which the second source finds what the first left.
(define-record-type %frame (sealed #t) (fields grid view key first last row column region tracks places id-start cells))
(define %frame-now #f)

;; Every column drawn keeps a fast sideways scroll from showing blank
;; cells, and costs at each key: of sixty, three times what those near the
;; view do.
(define %drawn-whole 30)

(define (%window g view client)
  (let ([n (column-count g)])
    (if (fx<= n %drawn-whole)
        (values 0 (fx- n 1))
        (let*-values ([(width height) (views:body-size view client)] [(x) (values (views:edges-across (views:edges view client)))]
                      [(width) (values (or width 160))] [(beyond) (values (fxquotient (fx* 2 width) 3))]
                      [(lo) (values (fx- (exact (floor x)) beyond))] [(hi) (values (fx+ (exact (floor x)) width beyond))])
          (let loop ([k 0] [first #f] [last 0])
            (if (fx= k n)
                (values (or first 0) last)
                (let ([info (%info g k)])
                  (loop (fx+ k 1) (or first (and (fx> (%right-of info) lo) k)) (if (fx< (%info-left info) hi) k last)))))))))

(define (%track g k)
  (string-append "--database-column:" (number->string (fx+ k 1))
    (if (fx< k (frozen g)) (string-append ";--database-before:" (number->string (%info-left (%info g k)))) "")))

(define (%note-frame! g view client)
  (let* ([cursor (car (views:cursors view))] [edges (views:edges view client)]
         [key (list view client (%grid-infos g) (frozen g) (buffers:version (grid-buffer g)) (views:cursor-point cursor) (views:cursor-mark cursor) (views:edges-across edges))])
    (unless (and %frame-now (equal? key (%frame-key %frame-now)))
      (let-values ([(first last) (%window g view client)] [(i k) (point-cell g view)])
        (let ([every (iota (column-count g))])
          (set! %frame-now
            (make-%frame g view key first last i k (rectangle g view)
              (list->vector (map (lambda (k) (%track g k)) every))
              (list->vector (map (lambda (k) (views:keymap-mark %cell-keymap (number->string k))) every))
              (string-append "database-" (number->string (views:id view)) "-") (make-eqv-hashtable))))))))

(define (%cells-drawn f g doc i)
  (or (hashtable-ref (%frame-cells f) i #f)
      (let ([cells (%cells g doc i)]) (hashtable-set! (%frame-cells f) i cells) cells)))

(define (%current? f i k) (and (fx= i (%frame-row f)) (fx= k (%frame-column f))))

(define (%frozen-attribute g k)
  (let ([n (frozen g)]) (cond [(fx>= k n) #f] [(fx= k (fx- n 1)) "last"] [else ""])))

;; With an id a cell keeps its element as the columns drawn change.
(define (%cell-attributes v)
  (let* ([f (vector-ref v 0)] [i (vector-ref v 1)] [k (vector-ref v 2)] [g (%frame-grid f)] [info (%info g k)] [frozen (%frozen-attribute g k)])
    (define (when-true test name value) (if test (list (cons name value)) '()))
    (append
      (list (cons "id" (string-append (%frame-id-start f) (number->string (vector-ref v 3)) "-" (number->string (%info-index info))))
            (cons "class" "database-cell")
            (cons "style" (vector-ref (%frame-tracks f) k))
            ;; A click's text position is the next cell's past this one's
            ;; text, so the cell clicked says its column itself.
            (cons "data-tuna-at" (vector-ref (%frame-places f) k)))
      (when-true (memq (%info-kind info) '(text json)) "data-kind" "text")
      (when-true (eq? 'time (%info-kind info)) "data-kind" "time")
      (when-true (%info-align info) "data-align" "end")
      (when-true frozen "data-frozen" (or frozen ""))
      (when-true (database/table:cut (grid-table g) i (%info-index info)) "data-cut" "")
      (when-true (database/table:changed? (grid-table g) i (%info-index info)) "data-change" "changed")
      (when-true (equal? (cons i k) (editing-cell g)) "data-editing" "")
      (when-true (in-rectangle? (%frame-region f) i k) "aria-selected" "true")
      (when-true (%current? f i k) "aria-current" "true"))))

;; What is kept in view has to be there for the page to scroll to.
(define (%column-drawn? g f i k) (or (fx< k (frozen g)) (fx<= (%frame-first f) k (%frame-last f)) (and (fx= i (%frame-row f)) (fx= k (%column-kept g (%frame-column f))))))

(define %most-cells 2000)

(define (%notes g i)
  (let* ([t (grid-table g)] [key (database/table:row-id t i)] [cells (%grid-cells g)])
    (or (hashtable-ref cells key #f)
        (let ([notes (vector-map
                       (lambda (info)
                         (let* ([index (%info-index info)] [v (database/table:value t i index)] [cut (database/table:cut t i index)]
                                [shown (cell-text (%info-kind info) v cut)])
                           (cons (cell-word v cut) (cell-breaks (%info-kind info) v shown))))
                       (%grid-infos g))])
          (when (fx> (hashtable-size cells) %most-cells) (hashtable-clear! cells))
          (hashtable-set! cells key notes)
          notes))))

(define (%arrow-title g info)
  (let ([t (grid-table g)])
    (if (database/table:result? t)
        (format "Go to this row in ~a  M-." (foreign-key-other-table (database/table:foreign-key-of t (%info-index info))))
        "Go to the referenced row  M-.")))

;; What stands in a cell after its text is drawn in place of the tab that
;; ends it: the element of the cell holds that tab, and would not hold
;; what is put after its text.
(define (%tail g info note cut?)
  (let ([arrow? (and (%info-reference? info) (not (member (car note) '("NULL" "empty" "default" "required"))))])
    (and (or (car note) arrow?) (%after (list (cons 'word (car note)) (cons 'arrow (and arrow? (%arrow-title g info))) (cons 'cut cut?))))))

(define (%cell-spans g f doc i)
  (let* ([cells (%cells-drawn f g doc i)] [n (vector-length cells)] [id (database/table:row-id (grid-table g) i)])
    (let loop ([k 0] [undrawn #f] [acc '()])
      (define (flush upto) (if undrawn (cons (list undrawn upto '((replace . ""))) acc) acc))
      (if (fx= k n)
          (flush (if (fx= n 0) 0 (fx+ (cdr (vector-ref cells (fx- n 1))) 1)))
          (let* ([cell (vector-ref cells k)] [a (car cell)])
            (if (%column-drawn? g f i k)
                (loop (fx+ k 1) #f (cons (list a (fx+ (cdr cell) 1) (list (cons 'database/grid-cell (vector f i k id)))) (flush a)))
                (loop (fx+ k 1) (or undrawn a) acc)))))))

(define (%inner-spans g f doc i)
  (let* ([cells (%cells-drawn f g doc i)] [notes (%notes g i)])
    (let loop ([k 0] [acc '()])
      (cond
        [(fx= k (vector-length cells)) acc]
        [(or (not (%column-drawn? g f i k)) (equal? (cons i k) (editing-cell g))) (loop (fx+ k 1) acc)]
        [else
         (let* ([cell (vector-ref cells k)] [note (vector-ref notes k)]
                [tail (%tail g (%info g k) note (and (database/table:cut (grid-table g) i (column-index g k)) #t))])
           (loop (fx+ k 1)
             (fold-left (lambda (acc r) (cons (list (fx+ (car cell) (car r)) (fx+ (car cell) (cdr r)) '((database/grid-break . #t))) acc))
               (if tail (cons (list (cdr cell) (fx+ (cdr cell) 1) (list (cons 'replace tail))) acc) acc)
               (cdr note))))]))))

(define (%spans-by spans-of)
  (lambda (view client start end)
    (let ([g (in view)])
      (if (or (not g) (not (some-row? g)))
          '()
          (let ([doc (%doc g)])
            (%note-frame! g view client)
            (let loop ([i (%clamp-row g (%row-of doc end))] [acc '()])
              (if (fx< i (%row-of doc start)) acc (loop (fx- i 1) (append (spans-of g %frame-now doc i) acc)))))))))

(define %spans (%spans-by %cell-spans))
(define %spans-within (%spans-by %inner-spans))

(define (marked? g i) (hashtable-contains? (database/table:marks (grid-table g)) (database/table:row-key (grid-table g) i)))

(define (%marks view client start end)
  (let ([g (in view)])
    (and g (some-row? g) (not (database/table:result? (grid-table g)))
         (let ([doc (%doc g)])
           (let loop ([i (%clamp-row g (%row-of doc end))] [acc '()])
             (if (fx< i (%row-of doc start))
                 acc
                 (loop (fx- i 1) (cons (list (%row-start doc i) (%mark (list (cons 'mark (%letter g i)) (cons 'kind (%row-change g i))))) acc))))))))

(define (%row-change g i)
  (let ([c (database/table:change-at (grid-table g) i)])
    (and c (case (change-kind c) [(add) "new"] [(edit) "changed"] [else "deleted"]))))

(define (%letter g i)
  (cond
    [(%row-change g i) => (lambda (kind) (cond [(string=? kind "new") "A"] [(string=? kind "changed") "M"] [else "D"]))]
    [(marked? g i) "*"]
    [else ""]))

;;; Kinds

(define (columns-style g n)
  (string-append "--database-size:" (number->string (total-width g)) ";--database-columns:"
    (apply string-append (map (lambda (k) (format "calc(~a*var(--database-ch)) " (column-width g k))) (iota n)))))

(define (%draw-rows node view)
  (let ([g (in view)])
    (haml (:div.database-grid ([style (and g (columns-style g (column-count g)))] [data-database-grid (and g (views:id view))])
            (views:draw-children view node)))))

(define (%draw-row node view)
  (let* ([f %frame-now] [i (%row-of (document:node-document node) (document:node-start node))] [g (and f (%frame-grid f))] [row? (and g (fx< i (%grid-rows g)))]
         [change (and row? (database/table:change-at (grid-table g) i))])
    (views:draw-element view node "div"
      (append (list '("role" . "row")
                (cons "class" (if (not change)
                                  "database-row"
                                  (string-append "database-row database-row-" (%row-change g i)
                                    (if (database/waiting:problem? (database/table:subject (grid-table g)) (change-id change)) " database-row-problem" "")))))
        (if (and f (fx= i (%frame-row f))) '(("aria-current" . "true")) '())
        (if (and row? (marked? g i)) '(("aria-selected" . "true")) '())))))

(define (%draw-after node view)
  (let ([text (document:node-attribute node 'word)])
    (haml
      (when text (:span.database-word ([class (and (string=? text "required") "database-required")]) (when (document:node-attribute node 'cut #f) "… ") text))
      (when (document:node-attribute node 'arrow)
        (:button.database-reference ([type "button"] [tabindex "-1"] [title (document:node-attribute node 'arrow)] [data-tuna-at (views:keymap-mark reference-keymap)])
          (icons:icon 'arrow-small-right "→"))))))

(define (%draw-mark node view)
  (let ([mark (document:node-attribute node 'mark)] [kind (document:node-attribute node 'kind #f)])
    (haml (:button.database-mark ([type "button"] [tabindex "-1"] [data-change kind]
                                  [title (cond [(equal? kind "new") "New row, not applied. u drops it"] [(equal? kind "changed") "Changed, not applied. u puts it back"]
                                               [(equal? kind "deleted") "Flagged for deletion, not applied. u takes the flag off"]
                                               [(string=? mark "") "Mark the row  m"] [else "Unmark the row  u"])]
                                  [data-tuna-at (views:keymap-mark mark-keymap)])
            mark))))

(define (%draw-foot node view)
  (let ([g (in view)]) (or (and g (exists (lambda (entry) (entry g view)) (hooks:entries feet))) '())))

(define (%refuse node edit) (%refuse-outside (of (buffers:edit-buffer edit)) edit))

(buffers:define-kind %rows (content nodes) (consent %refuse) (draw %draw-rows))
(buffers:define-kind %row (whole) (consent %refuse) (draw %draw-row))
(buffers:define-kind %foot (content atom) (stops none) (draw %draw-foot))
(buffers:define-kind %after (content atom) (inline) (draw %draw-after))
(buffers:define-kind %mark (content atom) (inline) (draw %draw-mark))

(define (%describe-row node view)
  (let ([g (in view)])
    (and g (some-row? g)
         (let-values ([(i k) (point-cell g view)])
           (let* ([n (database/table:row-number (grid-table g) i)] [w (column-count g)]
                  [row (cond [(not n) #f] [(> n 0) (string-append "Row " (grouped n))] [else (format "Row ~a from the end" (grouped (- n)))])]
                  [column (and (fx> w 30) (format "column ~a of ~a" (fx+ k 1) w))])
             (cond [(and row column) (string-append row ", " column)] [row] [column (string-append "Column" (substring column 6 (string-length column)))] [else #f]))))))

;;; The columns' names

(define (%order-place g name)
  (let loop ([order (database/table:shown-order (grid-table g))] [n 1])
    (cond [(null? order) #f] [(string=? name (caar order)) (cons n (cdar order))] [else (loop (cdr order) (fx+ n 1))])))

(define (%column-title g f index)
  (let ([key (database/table:foreign-key-of (grid-table g) index)])
    (string-append (field-name f) "  " (or (field-type f) "") (if (field-nullable? f) "" ", not null")
      (if (field-default f) (string-append ", default " (field-default f)) "") (if (database/table:key-column? (grid-table g) index) ", primary key" "")
      (if key (format (if (database/table:result? (grid-table g)) ", from ~a" ", references ~a") (foreign-key-other-table key)) "") (if (field-comment f) (string-append "\n" (field-comment f)) "")
      (if (database/table:result? (grid-table g)) "\nColumns  c" "\nSort  s"))))

(define (%head-cell g k)
  (let* ([info (%info g k)] [index (%info-index info)] [f (field g k)] [place (%order-place g (field-name f))]
         [several? (fx> (length (database/table:shown-order (grid-table g))) 1)] [part (number->string k)])
    (haml
      (:span.database-head-cell ([data-align (%info-align info)] [data-frozen (%frozen-attribute g k)] [style (%track g k)])
        (:button.database-head-name ([type "button"] [tabindex "-1"] [title (%column-title g f index)] [data-tuna-at (views:keymap-mark (if (database/table:result? (grid-table g)) result-head-keymap head-keymap) part)])
          (:span.database-head-label
            (when (database/table:key-column? (grid-table g) index) (icons:icon 'key "key"))
            (:span (one-line (field-name f)))
            (when place
              (:span.database-sort (if (cdr place) (icons:icon 'arrow-up "ascending") (icons:icon 'arrow-down "descending"))
                (when several? (number->string (car place))))))
          (:span.database-head-type (field-short-type f) (when (%info-reference? info) " " (icons:icon 'arrow-small-right "reference"))))
        (:span.database-head-handle ([data-column part] [title "Drag to resize  { }"] [data-tuna-at (views:keymap-mark handle-keymap part)]))))))

;; The view is drawn first, so what is drawn of its columns is known.
(define (%show-head g view from to)
  (let ([f (and %frame-now (eq? view (%frame-view %frame-now)) (eq? g (%frame-grid %frame-now)) %frame-now)])
    (haml (:span.database-head ([style (columns-style g to)] [data-database-grid (views:id view)])
            (map (lambda (k) (%head-cell g k))
                 (filter (lambda (k) (or (not f) (%column-drawn? g f (%frame-row f) k))) (map (lambda (i) (fx+ from i)) (iota (fx- to from)))))))))

(define (show-columns view)
  (let ([g (in view)]) (and g (relation g) (fx> (column-count g) 0) (%show-head g view (frozen g) (column-count g)))))

(define (show-frozen-columns view)
  (let ([g (in view)]) (and g (relation g) (fx> (column-count g) 0) (%show-head g view 0 (frozen g)))))

(ui:define-segment column-names (show show-columns))
(ui:define-segment frozen-column-names (show show-frozen-columns))

;; A row of names is 36 pixels high where a line of code is 20.
(define %head-height 9/5)

;;; Reading on, as a view nears an end of the rows

(define %spreadable '())

(define (%widest-view g)
  (fold-left
    (lambda (widest view)
      (fold-left (lambda (widest client) (let-values ([(w h) (views:body-size view client)]) (if w (fxmax w widest) widest)))
        widest (web:clients)))
    0 (views:showing (grid-buffer g))))

;; A page tells a view's size some time after it first drew it, and again
;; when it changes, so it is looked at as each batch ends.
(define (%spread-shown! ended)
  (unless (null? %spreadable)
    (set! %spreadable (filter (lambda (g) (buffers:live? (grid-buffer g))) %spreadable))
    (for-each
      (lambda (g)
        (when (and (relation g) (some-row? g))
          (let ([width (%widest-view g)])
            (when (fx> width (%grid-spread-width g)) (%spread! g width)))))
      %spreadable))
  (ended))

(define (%near-an-end view b)
  (let ([g (of b)])
    (when (and g (memq view (views:showing b)) (some-row? g) (not (database/table:full? (grid-table g))))
      (let* ([t (grid-table g)] [doc (%doc g)] [near (fxquotient (database/table:rows-at-a-time) 4)] [ranges (views:drawn-ranges view)])
        (cond
          [(and (database/table:more-before? t) (exists (lambda (r) (fx< (%row-of doc (car r)) near)) ranges)) (database/table:read-more! t 'above)]
          [(and (database/table:more-after? t) (exists (lambda (r) (fx> (%row-of doc (cdr r)) (fx- (%grid-rows g) near))) ranges)) (database/table:read-more! t 'below)])))))

;;; The buffer

(define (%new-grid b t)
  (let* ([look (and (not (database/table:result? t)) (look-of t))] [widths (make-hashtable string-hash string=?)])
    (for-each (lambda (w) (hashtable-set! widths (car w) (cdr w))) (if look (cadr look) '()))
    (let ([g (%make-grid b t '() (vector) widths (make-hashtable string-hash string=?) (if look (caddr look) '()) (and look (cadddr look)) 0 #f (make-eqv-hashtable) '() '() #f 0)])
      (set! %spreadable (cons g %spreadable))
      g)))

(define (%new-buffer name mode)
  (let ([b (buffers:make name (%rows '() (%foot '())))])
    (modes:set-major-mode mode b)
    (buffers:with-buffer b
      (options:set-local! views:wrap-lines #f views:drawn-screens 1 views:hand-scroll-moves-point #f views:cursor-visible #f
                          views:range-in-view %range views:sideways-margin 0 views:page-scroll-to-ends #t views:region-description %describe-region files:offer-save? #f undo:limit 0))
    b))

(define (make-buffer name t)
  (let* ([b (%new-buffer name mode)] [g (%new-grid b t)])
    (eq-hashtable-set! %grids b g)
    g))

(define (make-result-buffer name mode) (%new-buffer name mode))

(define (make-result b t) (%new-grid b t))

(define (show-result! g cell)
  (let ([b (grid-buffer g)])
    (eq-hashtable-set! %grids b g)
    (%lay-out-columns! g)
    (%rewrite! g)
    (for-each
      (lambda (v)
        (go! g v (if cell (%clamp-row g (car cell)) 0) (if cell (cdr cell) 0))
        (when (some-row? g) (views:place! v (views:point v) (if cell (views:edge center) (views:edge start)))))
      (views:showing b))))

(define (%width-item client item)
  (let* ([field (lambda (name) (cdr (or (assoc name item) '(#f . #f))))] [view (views:find (field "view"))] [g (in view)] [k (field "column")] [w (field "width")])
    (when (and g (fixnum? k) (fx< -1 k (column-count g)) (fixnum? w)) (set-width! g k w))))

(define (searched g) (%grid-searched g))
(define (set-searched! g text) (%grid-searched-set! g text))

(tables:set! web:scripts 'database "grid.js")
(tables:set! web:input-handlers "database-width" %width-item)
(tables:set! header-line:segments column-names (header-line:moving 50 database/look:head-line %head-height))
(tables:set! header-line:segments frozen-column-names (header-line:staying 50 database/look:head-line %head-height))
;; A cell's element holds every other span of its text, such as a match of
;; isearch, so it is drawn outermost: one that held several cells would
;; take their places in the grid.
(tables:set! views:span-sources %spans -inf.0)
(tables:set! views:span-sources %spans-within 0)
(tables:set! views:span-properties 'database/grid-cell %cell-attributes)
(tables:set! views:span-properties 'database/grid-break (lambda (v) '(("class" . "database-break"))))
(tables:set! views:gutter-sources %marks (views:gutter-column 10 "database-marks" 2))
(tables:set! views:position-describers %rows %describe-row)
(tables:set! mode-icons:icons mode '(interface table))
(hooks:add! views:drawn-ranges-changed %near-an-end)
(advice-add! batch-ended %spread-shown!)
(hooks:add! database/table:changed %follow-table!)
(hooks:add! database/waiting:changed %follow-waiting!)
;; What was drawn last would keep a killed table's rows.
(hooks:add! buffers:killed (lambda (b) (when (and %frame-now (eq? b (grid-buffer (%frame-grid %frame-now)))) (set! %frame-now #f))))
(keys:bind! handle-keymap "<mouse-1>" keys:ignore)
(for-each database/look:ignore-presses! (list head-keymap result-head-keymap handle-keymap reference-keymap mark-keymap))
