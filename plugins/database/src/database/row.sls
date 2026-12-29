#!tuna
(plugin (database row))
(import (buffers) (document) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (saved) (ask) (icons) (ui) (haml) (web) (undo) (files) (faces)
        (database shown) (database rows) (database driver) (database catalogue) (database terms) (database statement) (except (database pages) read-value) (database definitions) (database connections) (database session)
        (database table) (database grid) (database look) (database going) (database waiting) (only (database changes) column-refusal))

(define %self (current-owner))

(tables:define-table keymap "Keys in the view of one row. Any other key of the rows does there what it does in them.")
(tables:define-table edit-keymap "Clicks on the button that edits a field.")
(hooks:define-hook mode-hook "Called in the buffer of one row when its mode is set.")
(modes:define-major-mode mode (parent modes:special) (lighter "Row") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; Whether the user last showed or hid the row view, or #f before he did.
(saved:define-saved last-choice #f (lambda (v) (memq v '(#f open closed))))

;; One for each table whose row is shown. row is the number of the row
;; held and field the one point is on, the referrers coming after the
;; columns; shown is what was written, to tell what is new. found maps a
;; foreign key's name and the row's key to what the row it names holds,
;; and counts a referring key's and the row's to a number, both for the
;; rows as they were read at read-at. problem says why the tables that
;; reference this one are not known.
(define-record-type (%row %make-row row?)
  (sealed #t)
  (fields buffer grid (mutable view) (mutable row) (mutable shown) found counts (mutable asked) (mutable read-at) (mutable problem) (mutable edit)))

(define %rows '())
(define (of b) (find (lambda (r) (eq? b (%row-buffer r))) %rows))
(define (in view) (and view (of (views:buffer view))))
(define (row-grid r) (%row-grid r))
(define (row-at r) (%row-row r))
(define (row-buffer r) (%row-buffer r))

(define (%here who) (or (in (views:current)) (error who "Not in the view of a row")))

(define (%table r) (database/grid:grid-table (%row-grid r)))

;;; What it is made of

(define (%draw-page node view) (haml (:div.database-fields (views:draw-children view node))))

(define (%current? node view)
  (let ([p (views:point view)]) (and (fx<= (document:node-start node) p) (fx< p (document:node-end node)))))

(define (%draw-field node view)
  (haml (:div.database-field ([aria-current (and (%current? node view) "true")] [data-change (and (document:node-attribute node 'changed #f) "")] [title (document:node-attribute node 'title)])
          (views:draw-children view node))))

(define (%draw-was node view) (haml (:span.database-field-was ([title "Before"]) (document:node-attribute node 'text))))

(define (%draw-name node view) (haml (:span.database-field-name (document:node-attribute node 'text))))

(define (%draw-contents node view) (haml (:div.database-field-body (views:draw-children view node))))

(define (%draw-value node view)
  (let ([r (in view)])
    (haml (:span.database-field-value ([data-kind (document:node-attribute node 'kind)]
                                       [data-editing (and r (eqv? (%row-edit r) (document:node-attribute node 'column #f)) (%row-edit r) "")])
            (views:draw-children view node)))))

(define (%draw-edit node view)
  (haml (:button.ui-action.database-field-edit ([type "button"] [tabindex "-1"] [aria-label "Edit"] [title "Edit the value  e"] [data-tuna-at (views:keymap-mark edit-keymap)])
          (icons:icon 'edit "Edit"))))

(define (%draw-word node view)
  (haml (database/look:word (document:node-attribute node 'text))
        (when (document:node-attribute node 'whole?) (database/look:button read-value "Read all" "v" "Read the whole value  v"))))

(define (%draw-arrow node view)
  (haml (:button.database-reference ([type "button"] [tabindex "-1"] [title "Go to the referenced row  M-."] [data-tuna-at (database/look:press-mark follow)])
          (icons:icon 'arrow-small-right "→"))))

(define (%draw-referenced node view)
  (haml (:span.database-referenced
          (let ([word (document:node-attribute node 'word)])
            (if word
                (:div (database/look:word word))
                (map (lambda (line) (haml (:div (when (car line) (car line) " ") (:b (cdr line))))) (document:node-attribute node 'lines)))))))

(define (%draw-heading node view)
  (haml (:h2.database-heading "Referenced by")
        (let ([problem (document:node-attribute node 'problem)])
          (when problem (:p.database-muted "This could not be read. " problem)))))

(define (%draw-referrer node view)
  (let ([n (document:node-attribute node 'count)])
    (haml (:div.database-referrer ([aria-current (and (%current? node view) "true")])
            (views:draw-children view node)
            (:span.database-muted (document:node-attribute node 'columns))
            (cond [(eq? n 'asked) (haml (:span.database-muted "counting…"))] [n (haml (:span (plural n "row")))] [else (database/look:button count-here "Count" "#" "Count them  #")])))))

(define (%refuse node edit)
  (let* ([r (of (buffers:edit-buffer edit))] [range (and r (value-range r))])
    (cond
      [(not range) "e edits a field"]
      [(not (let ([start (buffers:edit-start edit)])
              (fx<= (car range) start (fx+ start (buffers:piece-length (buffers:edit-removed edit))) (cdr range))))
       "Only this field is being edited"]
      [(exists (lambda (ch) (memv ch '(#\tab #\newline #\return))) (string->list (document:text (buffers:piece-document (buffers:edit-inserted edit)))))
       "A value with a tab or a line break is edited in a buffer of its own: v"]
      [else #t])))

(buffers:define-kind %page (content nodes) (consent %refuse) (draw %draw-page))
(buffers:define-kind %field (whole) (consent %refuse) (draw %draw-field))
(buffers:define-kind %name (content atom) (inline) (stops none) (draw %draw-name))
(buffers:define-kind %contents (inline) (consent %refuse) (draw %draw-contents))
(buffers:define-kind %value (inline) (consent %refuse) (draw %draw-value))
(buffers:define-kind %was (content atom) (inline) (stops none) (draw %draw-was))
(buffers:define-kind %word (content atom) (inline) (stops none) (draw %draw-word))
(buffers:define-kind %arrow (content atom) (inline) (stops none) (draw %draw-arrow))
(buffers:define-kind %edit (content atom) (inline) (stops none) (draw %draw-edit))
(buffers:define-kind %referenced (content atom) (inline) (stops none) (draw %draw-referenced))
(buffers:define-kind %heading (content atom) (stops none) (draw %draw-heading))
(buffers:define-kind %referrer (whole) (consent %refuse) (draw %draw-referrer))

;;; Reading what the row references

(define %most-lines 5)
(define %most-letters 400)

(define (%row-key r) (let ([i (%row-row r)]) (and i (database/table:row-key (%table r) i))))

(define (%key-of-reference key) (or (foreign-key-name key) (foreign-key-columns key)))

(define (%values r names)
  (map (lambda (name) (database/table:value (%table r) (%row-row r) (relation-column-index (database/table:relation (%table r)) name))) names))

;; The rows that the row at point references, all in one request, which a
;; newer row's replaces.
(define (%ask-references! r)
  (let* ([t (%table r)] [relation (database/table:relation t)] [c (database/table:connection t)] [row-key (%row-key r)]
         [wanted (filter values
                   (map (lambda (key)
                          (let* ([found (%values r (foreign-key-columns key))] [name (cons (%key-of-reference key) found)] [had (hashtable-ref (%row-found r) name #f)])
                            ;; What failed once may not again.
                            (and (for-all values found) (for-all real-value? found) (or (not had) (eq? 'failed (car had))) (cons name key))))
                        (relation-foreign-keys relation)))])
    (when (and (pair? wanted) c (not (eq? 'lost (database/connections:state c))) (not (equal? row-key (%row-asked r))))
      (%row-asked-set! r row-key)
      (database/session:start! (database/connections:lookups c) 'row
        (lambda (link tell)
          (for-each
            (lambda (w)
              (tell (cons (car w)
                      (guard (x [(and (failure? x) (not (memq (failure-kind x) '(lost interrupted)))) (list 'failed (failure-message x))])
                        (%referenced-lines link (cdr w) (cdar w))))))
            wanted))
        (lambda (how detail) (when (equal? row-key (%row-asked r)) (%row-asked-set! r #f)))
        (lambda (found)
          (when (fx> (hashtable-size (%row-found r)) 1000) (hashtable-clear! (%row-found r)))
          (hashtable-set! (%row-found r) (car found) (cdr found))
          (%write! r))))))

;; Run on the session's thread: what the row holds, as (name . text).
(define (%referenced-lines link key found)
  (let* ([relation (read-relation link (foreign-key-other-schema key) (foreign-key-other-table key))] [dialect (dialect-name (link-dialect link))]
         [page (read-first link (make-selection relation '() (reference-terms key found) %most-letters) 1)])
    (if (fx= 0 (page-count page))
        (list 'word (format "no such row in ~a" (foreign-key-other-table key)))
        (let loop ([i 0] [lines '()])
          (if (or (fx= i (vector-length (relation-columns relation))) (fx= (length lines) %most-lines))
              (cons 'lines (reverse lines))
              (let* ([f (relation-column relation i)] [kind (field-kind dialect f)])
                (loop (fx+ i 1)
                  (if (or (not (field-readable? f)) (memq kind '(json binary)) (member (field-name f) (foreign-key-other-columns key)))
                      lines
                      (let ([v (page-value page 0 i)])
                        (if (or (not v) (equal? v "") (bytevector? v)) lines (cons (cons (field-name f) (cell-text kind v (page-cut page 0 i))) lines)))))))))))

(define (%ask-referrers! r)
  (let ([t (%table r)])
    (unless (database/going:referrers-known t)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (guard (c [(cancelled? c) (void)] [#t (%row-problem-set! r (database/look:failure-text c)) (%write! r)])
                (database/going:referrers t)
                (%row-problem-set! r #f)
                (%write! r)))))))))

;;; Writing

;; Of a value that is not all here only the start is worth its room.
(define %longest-value 10000)
(define %shown-of-cut 300)

(define (%field-text kind v cut)
  (let* ([text (whole-text kind v)] [text (if (and (eq? kind 'json) (not cut)) (json-layout text) text)] [most (if cut %shown-of-cut %longest-value)])
    (cond [(fx> (string-length text) most) (string-append (substring text 0 most) "…")] [cut (string-append text "…")] [else text])))

(define (%field-title f key)
  (string-append (field-name f) "  " (or (field-type f) "") (if (field-nullable? f) "" ", not null") (if key (string-append ", references " (foreign-key-other-table key)) "")))

(define (%was-text t i index kind)
  (let* ([v (database/table:stored t i index)] [word (cell-word v (database/table:stored-cut t i index))] [text (%field-text kind v (database/table:stored-cut t i index))])
    (cond [(not word) text] [(string=? text "") word] [else (string-append text " " word)])))

(define (%field-datum r f index i)
  (let* ([t (%table r)] [kind (field-kind (database/table:dialect t) f)] [v (database/table:value t i index)] [cut (database/table:cut t i index)] [word (cell-word v cut)]
         [text (%field-text kind v cut)] [key (database/table:foreign-key-of t index)] [found (and key v (real-value? v) (hashtable-ref (%row-found r) (cons (%key-of-reference key) (%values r (foreign-key-columns key))) #f))]
         [open? (eqv? index (%shown-column r))] [changed? (database/table:changed? t i index)])
    (%field (list (cons 'key index) (cons 'title (%field-title f key)) (cons 'changed changed?))
      (%name (list (cons 'text (field-name f))))
      (apply %contents '()
        (append
          (if changed? (list (%was (list (cons 'text (%was-text t i index kind))))) '())
          (list (%value (list (cons 'kind (case kind [(text time json) (symbol->string kind)] [else #f])) (cons 'column index)) text))
          (if word (list (%word (list (cons 'text (if (string=? text "") word (string-append " " word))) (cons 'whole? (and cut (not (bytevector? v))))))) '())
          (if (and key v (not (equal? v "")) (not (symbol? v))) (list (%arrow '())) '())
          ;; A tap on a value places a caret, as on any text, so a finger
          ;; edits by this button.
          (if (and (relation-key (database/table:relation t)) (not (column-refusal (database/table:relation t) index 'edit))) (list (%edit '())) '())
          (if (and found (equal? (field-name f) (car (foreign-key-columns key)))) (list (%referenced (%said-of found open?))) '())))
      "\n")))

(define (%said-of found open?)
  (cond
    [(memq (car found) '(word failed)) (list (cons 'word (cadr found)))]
    [else (list (cons 'word #f) (cons 'lines (cond [(null? (cdr found)) '()] [open? (cdr found)] [else (list (cons #f (cdadr found)))])))]))

(define (%referrer-datum r key)
  (let ([n (hashtable-ref (%row-counts r) (cons (%key-of-reference key) (cons (foreign-key-table key) (%row-key r))) #f)])
    (%referrer (list (cons 'key (list (foreign-key-schema key) (foreign-key-table key) (%key-of-reference key))) (cons 'columns (database/going:join-names (foreign-key-columns key))) (cons 'count n))
      (%referrer-name '() (database/going:object-text (foreign-key-schema key) (foreign-key-table key))) "\n")))

(define (%datums r)
  (let* ([t (%table r)] [relation (database/table:relation t)] [i (%row-row r)] [referrers (or (database/going:referrers-known t) '())])
    (append
      (let loop ([index 0])
        (cond
          [(fx= index (vector-length (relation-columns relation))) '()]
          [(field-readable? (relation-column relation index)) (cons (%field-datum r (relation-column relation index) index i) (loop (fx+ index 1)))]
          [else (loop (fx+ index 1))]))
      (if (and (null? referrers) (not (%row-problem r))) '() (cons (%heading (list (cons 'key 'heading) (cons 'problem (and (null? referrers) (%row-problem r))))) (map (lambda (key) (%referrer-datum r key)) referrers))))))

(define (%write! r)
  (let ([b (%row-buffer r)])
    (when (and (buffers:live? b) (not (%row-edit r)) (%row-row r) (fx< (%row-row r) (database/table:count (%table r))))
      (buffers:reconcile! b (document:token (buffers:document b) 0) (%datums r)))))

;;; Following point in the rows

;; The view of the rows this one stands beside, or #f while it stands in
;; their place.
(define (%rows-view r)
  (let ([v (%row-view r)] [b (database/grid:grid-buffer (%row-grid r))])
    (cond
      [(and v (memq v (views:showing b)) (layout:view-node v)) v]
      [else (find layout:view-node (views:showing b))])))

(define (%shown-column r) (let ([s (%row-shown r)]) (and s (car s))))

(define (%follow! r)
  (let* ([g (%row-grid r)] [t (%table r)] [v (%rows-view r)])
    (cond
      [(%row-edit r) (void)]
      [(or (not (database/grid:some-row? g)) (not (database/grid:relation g))) (%row-row-set! r #f)
       (unless (equal? '(#f) (%row-shown r))
         (%row-shown-set! r '(#f))
         (buffers:reconcile! (%row-buffer r) (document:token (buffers:document (%row-buffer r)) 0) '()))]
      [else
       (when v
         (let-values ([(i k) (database/grid:point-cell g v)])
           (%row-row-set! r i)
           (unless (exists (lambda (view) (eq? view (layout:selected-view))) (views:showing (%row-buffer r)))
             (%go-to-field! r (database/grid:column-index g k)))))
       (%row-row-set! r (fxmin (or (%row-row r) 0) (fx- (database/grid:rows g) 1)))
       (unless (eq? (database/table:read-at t) (%row-read-at r))
         (%row-read-at-set! r (database/table:read-at t))
         (%row-asked-set! r #f)
         (hashtable-clear! (%row-found r))
         (hashtable-clear! (%row-counts r)))
       (let ([now (list (%field-index r) (%row-key r) (database/table:read-at t) (database/table:version-of-waiting t))])
         (unless (equal? now (%row-shown r))
           (%row-shown-set! r now)
           (%write! r)
           (%ask-references! r)
           (%ask-referrers! r)))])))

;; The views of rows that have the row beside them, or had when they were
;; last on a table: a view that goes on to another table takes it along,
;; and one that comes back from another buffer has it again.
(define %beside (make-weak-eq-hashtable))

(define (%standing-by view) (find (lambda (r) (and (eq? view (%row-view r)) (%view-of r) #t)) %rows))

(define (%keep-beside! view)
  (let* ([r (%standing-by view)] [mine (and r (%view-of r))] [g (database/grid:in view)])
    (cond
      [(and r (eq? g (%row-grid r))) (void)]
      [(and g (not (database/grid:relation g)) (not (eq? 'failed (database/table:stage (database/grid:grid-table g))))) (void)]
      [(and r g)
       (let ([other (or (row-of g) (%make-buffer! g))])
         (%row-view-set! other view)
         (%row-shown-set! other #f)
         (views:set-buffer! mine (%row-buffer other)))]
      [r (layout:delete-part! (layout:view-node mine))]
      [(and g (not (shown? g)) (room-beside? view)) (%show! g view #f)])))

(define (%follow-all! ended)
  (vector-for-each
    (lambda (view)
      (when (memq view (layout:views))
        (guard (c [(not (cancelled? c)) (report c)]) (call-as-owner %self (lambda () (%keep-beside! view))))))
    (hashtable-keys %beside))
  (unless (null? %rows)
    (for-each
      (lambda (r)
        ;; One about to be drawn for the first time in a while has a row
        ;; that its table may hold no longer.
        (when (pair? (views:showing (%row-buffer r)))
          (guard (c [(not (cancelled? c)) (report c)]) (call-as-owner %self (lambda () (%follow! r))))))
      %rows))
  (ended))

;;; Fields

(define (%children r)
  (let* ([b (%row-buffer r)] [doc (buffers:document b)] [found '()])
    (document:for-each-child (document:token doc 0) 1 (fx- (document:length doc) 1)
      (lambda (child at) (when (and (document:node? child) (not (document:atom? child))) (set! found (cons child found)))))
    (reverse found)))

(define (%node-at r view)
  (let ([p (views:point view)]) (find (lambda (n) (and (fx<= (document:node-start n) p) (fx< p (document:node-end n)))) (%children r))))

(define (%view-of r) (find layout:view-node (views:showing (%row-buffer r))))

(define (%field-index r)
  (let* ([v (%view-of r)] [n (and v (%node-at r v))] [key (and n (document:node-attribute n 'key))]) (and (fixnum? key) key)))

(define (%value-start r node) (buffers:stop (%row-buffer r) (fx+ (document:node-start node) 1)))

(define (%go-to-field! r index)
  (let ([v (%view-of r)] [node (find (lambda (n) (eqv? index (document:node-attribute n 'key))) (%children r))])
    (when (and v node (not (eqv? index (%field-index r)))) (views:set-point! v (%value-start r node)))))

(define (%move-field! who n)
  (let* ([r (%here who)] [view (views:current)] [nodes (%children r)] [p (views:point view)]
         [here (fx- (length (filter (lambda (n) (fx<= (document:node-start n) p)) nodes)) 1)] [to (fxmax 0 (fxmin (fx+ here n) (fx- (length nodes) 1)))])
    (when (pair? nodes)
      (when (and (fx= to here) (not (fx= n 0))) (error who (if (fx> n 0) "No field after this one" "No field before this one")))
      (views:set-point! view (%value-start r (list-ref nodes to)))
      (%tell-rows! r))))

(define (%tell-rows! r)
  (let* ([v (%rows-view r)] [g (%row-grid r)] [index (%field-index r)] [k (and index (database/grid:place-of-column g index))])
    (when (and v k (database/grid:some-row? g)) (database/grid:go! g v (or (%row-row r) 0) k))))

(commands:define-command (next-field [n (commands:prefix-number)]) "Goes to the Nth field below, and past the last to the tables that reference the row." (%move-field! 'database/row:next-field n))
(commands:define-command (previous-field [n (commands:prefix-number)]) "Goes to the Nth field above." (%move-field! 'database/row:previous-field (fx- n)))

;;; The rows' own keys

(define (%in-rows! r thunk)
  (let* ([mine (layout:selected-view)] [beside (%rows-view r)] [g (%row-grid r)] [b (database/grid:grid-buffer g)] [view (or beside mine)] [index (%field-index r)] [left index])
    (define (column) (and (database/grid:some-row? g) (let-values ([(i k) (database/grid:point-cell g view)]) (database/grid:column-index g k))))
    (unless beside (views:set-buffer! mine b))
    (when (database/grid:some-row? g)
      (let-values ([(i k) (database/grid:point-cell g view)])
        (database/grid:go! g view (or (%row-row r) i) (or (and index (database/grid:place-of-column g index)) k))))
    (layout:select! view)
    (set! left (column))
    (let ([task (current-task)])
      (dynamic-wind
        void
        (lambda () (views:with-view view (thunk)))
        (lambda ()
          (unless (memq (task-state task) '(paused woken))
            (when (and (buffers:live? (%row-buffer r)) (eq? b (views:buffer view)))
              (when beside (let ([now (column)]) (when (and now (not (eqv? now left))) (%follow! r) (%go-to-field! r now))))
              (cond
                [beside (when (and (memq mine (layout:views)) (eq? view (layout:selected-view))) (layout:select! mine))]
                [(eq? view (layout:selected-view))
                 (let-values ([(i k) (database/grid:point-cell g view)]) (%row-row-set! r i))
                 (let ([now (column)])
                   (views:set-buffer! view (%row-buffer r))
                   (when (and now (not (eqv? now left))) (%follow! r) (%go-to-field! r now)))]))))))))

(commands:define-command (act-on-rows [keys (keys:command-keys)])
  "Does what the keys do in the rows, on the row shown here."
  (let* ([r (%here 'database/row:act-on-rows)] [command (keys:lookup-in (list database/grid:keymap) keys)])
    (unless (commands:command? command) (error 'database/row:act-on-rows (format "~a is undefined here" keys)))
    (%in-rows! r (lambda () (commands:run command)))))

(commands:define-command (follow)
  "Goes to the row that the foreign key at point references, or on a table that references this row, lists its rows."
  (let* ([r (%here 'database/row:follow)] [index (%field-index r)])
    (if index
        (%in-rows! r (lambda () (database/going:follow-key! 'database/row:follow index)))
        (list-here))))

(define (%referrer-here r)
  (let* ([n (%node-at r (views:current))] [key (and n (document:node-attribute n 'key))])
    (and (pair? key)
         (find (lambda (k) (equal? key (list (foreign-key-schema k) (foreign-key-table k) (%key-of-reference k)))) (or (database/going:referrers-known (%table r)) '())))))

(commands:define-command (list-here)
  "Lists the rows of the table at point that reference this row."
  (let* ([view (let ([e (keys:command-event)]) (if (keys:event? e) (database/look:turn-to! (keys:event-start e)) (views:current)))])
    (views:with-view view
      (let* ([r (%here 'database/row:list-here)] [key (%referrer-here r)])
        (unless key (error 'database/row:list-here "No table that references this row is here"))
        (%in-rows! r (lambda () (database/going:list-referrers! 'database/row:list-here key)))))))

(ui:define-link %referrer-name list-here)

(define (%count! r keys)
  (let* ([t (%table r)] [row-key (%row-key r)])
    (database/going:needs-connection! t)
    (for-each
      (lambda (key)
        (let ([name (cons (%key-of-reference key) (cons (foreign-key-table key) row-key))]
              [found (if (database/table:new-row t (%row-row r)) '(#f) (database/going:stored-values t (foreign-key-other-columns key) (%row-row r)))])
          (when (for-all values found)
            (hashtable-set! (%row-counts r) name 'asked)
            (%write! r)
            (guard (c [#t (hashtable-delete! (%row-counts r) name) (%write! r) (raise c)])
              (hashtable-set! (%row-counts r) name
                (database/session:call (database/connections:lookups (database/table:connection t)) #f (database/going:count-referrers key found))))
            (%write! r))))
      keys)))

(commands:define-command (count-here)
  "Counts the rows that reference this one, of the table at point, or on a field of every table that does."
  (let* ([r (%here 'database/row:count-here)] [key (%referrer-here r)] [keys (if key (list key) (or (database/going:referrers-known (%table r)) '()))])
    (when (null? keys) (error 'database/row:count-here (format "No table references ~a" (database/table:name (%table r)))))
    (%count! r keys)))

;; Given by the part that shows one value, which stands above this one.
(options:define-option value-reader (lambda (index) (void)) procedure?
  "Procedure called in the view of the rows with a column's number to show the whole of the value at point.")

(commands:define-command (read-value)
  "Shows the whole of the field at point in a buffer of its own."
  (let* ([r (%here 'database/row:read-value)] [index (%field-index r)])
    (unless index (error 'database/row:read-value "No field is here"))
    (%in-rows! r (lambda () ((value-reader) index)))))

;;; Showing and hiding

(define (%make-buffer! g)
  (call-as-owner %self
    (lambda ()
      (let* ([b (buffers:make (buffers:free-name (string-append (buffers:name (database/grid:grid-buffer g)) " row")) (%page '()))]
             [r (%make-row b g #f #f #f (make-hashtable equal-hash equal?) (make-hashtable equal-hash equal?) #f #f #f #f)])
        (modes:set-major-mode mode b)
        (buffers:set-silent! b #t)
        (buffers:with-buffer b (options:set-local! views:cursor-visible #f views:wrap-lines #t files:offer-save? #f undo:limit 0))
        (set! %rows (cons r %rows))
        (let ([t (database/grid:grid-table g)])
          (database/going:note-pane! b (database/table:definition-name t) (database/table:database t) (database/table:schema t) (database/table:name t)))
        r))))

(define (row-of g) (find (lambda (r) (eq? g (%row-grid r))) %rows))

(define (shown? g) (let ([r (row-of g)]) (and r (%view-of r) #t)))

;; In letters of code: the row's own width, the least a view needs to have
;; the row beside its rows, and the least in which it opens by itself.
(define %columns 52)
(define %columns-beside 90)
(define %columns-wide 190)

(define (%width view) (let ([client (or (web:current-client) (let ([cs (web:clients)]) (and (pair? cs) (car cs))))]) (or (and client (let-values ([(w h) (views:body-size view client)]) w)) 120)))

(define (room-beside? view) (fx>= (%width view) %columns-beside))

(define (%show! g view select?)
  (let* ([r (or (row-of g) (%make-buffer! g))] [b (%row-buffer r)])
    (%row-view-set! r view)
    (let-values ([(i k) (database/grid:point-cell g view)])
      (%row-row-set! r i)
      (cond
        [(%view-of r) => (lambda (v) (when select? (layout:select! v)))]
        [(not (room-beside? view))
         (%row-shown-set! r #f)
         (layout:switch-to-buffer b)]
        [else
         (let ([selected (layout:selected-view)])
           (layout:select! view)
           (let ([v (layout:display-buffer b layout-split:display-right)])
             (%size-view! v)
             (eq-hashtable-set! %beside view #t)
             (layout:select! (if select? v selected))))])
      (%follow! r)
      (%go-to-field! r (if (database/grid:some-row? g) (database/grid:column-index g k) 0)))))

(define (%size-view! v)
  (let ([node (layout:view-node v)])
    (when node (layout:set-part-attribute! node 'size (list 'columns %columns)))))

(define (%close! r)
  (let ([v (%view-of r)] [rows (%rows-view r)])
    (when v
      (cond
        [rows
         (eq-hashtable-delete! %beside rows)
         (let ([mine? (eq? v (layout:selected-view))])
           (layout:delete-part! (layout:view-node v))
           (when mine? (layout:select! rows)))]
        [else
         (let ([g (%row-grid r)] [index (%field-index r)] [i (%row-row r)])
           (layout:select! v)
           (layout:switch-to-buffer (database/grid:grid-buffer g))
           (when (database/grid:some-row? g)
             (let-values ([(j k) (database/grid:point-cell g v)]) (database/grid:go! g v (or i j) (or (and index (database/grid:place-of-column g index)) k)))))]))))

(define (hide! g) (let ([r (row-of g)]) (when r (%close! r))))

(commands:define-command (enter)
  "Goes into the view of the row at point, opening it."
  (let ([g (database/grid:here 'database/row:enter)])
    (unless (database/grid:some-row? g) (error 'database/row:enter "There is no row"))
    (%show! g (views:current) #t)))

(define (%grid-about)
  (let ([r (in (views:current))]) (if r (%row-grid r) (database/grid:here 'database/row:toggle))))

(commands:define-command (toggle)
  "Shows the view of one row beside the rows, or hides it."
  (let ([g (%grid-about)])
    (cond
      [(shown? g) (saved:set! last-choice 'closed) (hide! g)]
      [(not (database/grid:some-row? g)) (error 'database/row:toggle "There is no row to show")]
      [else (saved:set! last-choice 'open) (%show! g (views:current) (not (room-beside? (views:current))))])))

(commands:define-command (leave)
  "Hides the view of the row and goes back to the rows."
  (%close! (%here 'database/row:leave)))

(commands:define-command (select-field [event (keys:command-event)])
  "Selects the view clicked and goes to the field clicked."
  (let* ([view (database/look:turn-to! (keys:event-start event))] [r (in view)])
    (when r (%tell-rows! r))))

(define %seen (make-weak-eq-hashtable))

(define (%shown-first! t what)
  (when (eq? what 'replaced)
    (let* ([g (find (lambda (g) (eq? t (database/grid:grid-table g))) (database/grid:all))] [view (and g (layout:find-view (database/grid:grid-buffer g)))])
      (when (and view (not (eq-hashtable-ref %seen view #f)) (database/grid:some-row? g))
        (eq-hashtable-set! %seen view #t)
        (let ([w (%width view)])
          (when (and (fx>= w %columns-beside) (case (last-choice) [(open) #t] [(closed) #f] [else (fx>= w %columns-wide)]))
            (eq-hashtable-set! %beside view #t)))))))

(define (%forget-killed b)
  (let ([r (of b)] [g (database/grid:of b)])
    (when r (set! %rows (remq r %rows)))
    (when (and g (row-of g)) (let ([r (row-of g)]) (when (buffers:live? (%row-buffer r)) (buffers:kill! (%row-buffer r)))))))

(define (title-text r)
  (cond
    [(not (%row-row r)) "No row"]
    [(database/table:new-row (%table r) (%row-row r)) "New row"]
    [(database/going:key-text (%table r) (%row-key r))]
    [else (format "Row ~a" (let ([n (database/table:row-number (%table r) (%row-row r))]) (if (and n (> n 0)) (grouped n) "without a key")))]))

(define (%field-node r index) (find (lambda (n) (eqv? index (document:node-attribute n 'key))) (%children r)))

(define (%value-node node)
  (let walk ([node node])
    (let ([found #f])
      (document:for-each-child node (document:node-start node) (document:node-end node)
        (lambda (child at)
          (when (and (not found) (document:node? child) (not (document:atom? child)))
            (set! found (if (document:node-attribute child 'column #f) child (walk child))))))
      found)))

(define (value-range r)
  (let* ([index (%row-edit r)] [field (and index (%field-node r index))] [node (and field (%value-node field))])
    (and node (cons (fx+ (document:node-start node) 1) (fx- (document:node-end node) 1)))))

(define (editing-field r) (%row-edit r))

(define (typed-text r)
  (let ([range (value-range r)])
    (and range (document:text (buffers:document (%row-buffer r)) (car range) (cdr range)))))

(define (begin-text! r index text)
  (let ([b (%row-buffer r)])
    (%row-edit-set! r index)
    (let ([range (value-range r)])
      (buffers:with-silent-edits b (buffers:splice! b (car range) (cdr range) (document:from-datum text))))
    (buffers:with-buffer b (options:unset-local! undo:limit))
    (undo:forget! b)))

(define (end-text! r)
  (let ([b (%row-buffer r)])
    (%row-edit-set! r #f)
    (buffers:with-buffer b (options:set-local! undo:limit 0))
    (undo:forget! b)
    (%row-shown-set! r #f)
    (%follow! r)))

(define (field-here r) (%field-index r))

;;; JSON's colours

(define (%json-spans view client start end)
  (let ([r (in view)])
    (if (not r)
        '()
        (fold-left
          (lambda (acc node)
            (if (or (fx> (document:node-start node) end) (fx< (document:node-end node) start) (not (fixnum? (document:node-attribute node 'key))))
                acc
                (append (%node-spans view node) acc)))
          '() (%children r)))))

(define (json-spans text from)
  (map (lambda (c)
         (list (fx+ from (car c)) (fx+ from (cadr c))
           (list (cons 'face (case (caddr c) [(key) faces:property] [(string) faces:string] [(number) faces:number] [else faces:constant])))))
       (json-colours text)))

(define (%node-spans view node)
  (let walk ([node node])
    (let ([found '()])
      (document:for-each-child node (document:node-start node) (document:node-end node)
        (lambda (child at)
          (when (and (document:node? child) (not (document:atom? child)))
            (set! found
              (append
                (if (equal? "json" (document:node-attribute child 'kind #f))
                    (let ([from (fx+ (document:node-start child) 1)]) (json-spans (document:text (document:node-document child) from (fx- (document:node-end child) 1)) from))
                    (walk child))
                found)))))
      found)))

(define (%follow-waiting! subject)
  (for-each (lambda (r) (when (equal? subject (database/table:subject (%table r))) (%row-shown-set! r #f))) %rows))

(hooks:add! database/waiting:changed %follow-waiting!)
(advice-add! batch-ended %follow-all!)
(tables:set! mode-icons:icons mode '(interface list-flat))
(tables:set! views:position-describers %page (lambda (node view) #f))
(tables:set! views:span-sources %json-spans 0)
(hooks:add! database/table:changed %shown-first!)
(hooks:add! buffers:killed %forget-killed)
(hooks:add! database/grid:room-taken (lambda (g width) (if (and (not (eq? 'closed (last-choice))) (fx>= width %columns-wide) (not (shown? g))) %columns 0)))
