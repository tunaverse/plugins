#!tuna
(plugin syntax-tree-panel)
(import (syntax-tree) (ui) (buffers) (document) (views) (layout) (modes) (commands) (keys) (hooks) (options) (tables) (timers)
        (files) (jump-history) (kill-ring) (ask) (web) (haml))

(define %self (current-owner))

(tables:define-table keymap "Keys in the syntax tree panel.")

(tables:define-table node-keymap "Keys and clicks on a node's row in the syntax tree panel.")

(hooks:define-hook mode-hook "Called in the syntax tree panel's buffer as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Syntax Tree")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(options:define-option delay 0.2 (lambda (v) (and (real? v) (>= v 0) (finite? v)))
  "Seconds without an edit before the syntax tree panel asks for the tree of the edited text.")

;; A tree is about the text doc, the buffer's at version: a node's text
;; and place are read there, so the rows stay as they are while the user
;; types. start and end are the cursor or region its path leads to.
(define-record-type %tree
  (sealed #t)
  (fields buffer source doc version number form (mutable start) (mutable end) (mutable path)))

(define-record-type %item
  (sealed #t)
  (fields tree node))

(define-record-type %place
  (sealed #t)
  (fields view buffer mode version start end))

(define %panel #f)
(define %shown #f)
(define %message "No code at the cursor")
(define %minor-nodes? #f)
(define %numbers 0)

(define (%node-shown? n parent)
  (or %minor-nodes? (not (syntax-tree:node-minor? n)) (eq? (syntax-tree:node-problem parent) 'error)))

;; What shows below a node, kept with it: a move of the cursor needs it for
;; every node on the path, however many children one has. keyed is a
;; vector of pairs of a row's key and its node, for the node's own key.
(define-record-type %below
  (sealed #t)
  (fields minor? children count (mutable key) (mutable keyed)))

(define %belows (make-weak-eq-hashtable))

(define (%below-of n)
  (let ([kept (eq-hashtable-ref %belows n #f)])
    (if (and kept (eq? (%below-minor? kept) %minor-nodes?))
        kept
        (let* ([children (filter (lambda (c) (%node-shown? c n)) (syntax-tree:node-children n))]
               [new (make-%below %minor-nodes? children (length children) #f #f)])
          (eq-hashtable-set! %belows n new)
          new))))

(define (%shown-children n) (%below-children (%below-of n)))

(define (%shown-count n)
  (cond
    [(syntax-tree:node-children-read? n) (if (null? (syntax-tree:node-children n)) 0 (%below-count (%below-of n)))]
    [(syntax-tree:node-count n)
     => (lambda (count)
          (if (or %minor-nodes? (eq? (syntax-tree:node-problem n) 'error)) count (fx- count (syntax-tree:node-minor-count n))))]
    [else #f]))

;; An edit inside a statement leaves its kind and its place among those
;; of its kind as they were, so its row keeps its key.
(define (%keyed-children n key)
  (let ([below (%below-of n)])
    (unless (equal? key (%below-key below))
      (let ([places (make-hashtable string-hash string=?)])
        (%below-key-set! below key)
        (%below-keyed-set! below
          (list->vector
            (let loop ([children (syntax-tree:node-children n)])
              (if (null? children)
                  '()
                  (let* ([c (car children)] [kind (syntax-tree:node-kind c)] [place (hashtable-ref places kind 0)])
                    (hashtable-set! places kind (fx+ place 1))
                    (let ([rest (loop (cdr children))])
                      (if (%node-shown? c n) (cons (cons (cons (cons kind place) key) c) rest) rest)))))))))
    (%below-keyed below)))

(define %most-rows 1000)

;; The rows of a long branch around the one at INDEX. They move in steps
;; of half their number, so a step of the cursor seldom moves them.
(define (%first-row index count)
  (let ([half (fxquotient %most-rows 2)])
    (fxmax 0 (fxmin (fx- count %most-rows) (fx- (fx* half (fxquotient index half)) (fxquotient half 2))))))

(define (%index-of n keyed)
  (let loop ([i 0])
    (cond [(fx= i (vector-length keyed)) 0] [(eq? (cdr (vector-ref keyed i)) n) i] [else (loop (fx+ i 1))])))

(define (%rows-left n where key)
  (if (fx= n 0) '() (list (ui:tree-leaf (cons where key) (format "… ~:d ~a" n where) #f))))

;; PATH is what is left of the tree's path from N down, N first, or '();
;; OPEN? tells of a key and its node whether to give the rows below with
;; the row, as is done on the path, so that the panel changes at once.
(define (%rows-below t n key path open?)
  (let* ([keyed (%keyed-children n key)] [count (vector-length keyed)] [next (and (pair? path) (pair? (cdr path)) (cadr path))]
         [first (if (fx<= count %most-rows) 0 (%first-row (%index-of next keyed) count))] [end (fxmin count (fx+ first %most-rows))])
    (append
      (%rows-left first 'before key)
      (map (lambda (i)
             (let ([kc (vector-ref keyed (fx+ first i))])
               (%node-row t (cdr kc) (car kc) (if (eq? (cdr kc) next) (cdr path) '()) open?)))
           (iota (fx- end first)))
      (%rows-left (fx- count end) 'after key))))

(define (%node-row t n key path open?)
  (let ([kind (syntax-tree:node-kind n)] [item (make-%item t n)])
    (if (eqv? (%shown-count n) 0)
        (ui:tree-leaf key kind node-keymap item)
        ((if (pair? path) ui:tree-open-branch ui:tree-branch) key kind node-keymap item
         (and (or (pair? path) (open? key n)) (%rows-below t n key path open?))))))

(define (%form-row t open?) (%node-row t (%tree-form t) (list (%tree-number t)) (%tree-path t) open?))

(define (%message-row) (ui:tree-leaf "message" %message #f))

(define (%children row)
  (define (open? key n) #f)
  (cond
    [row (let ([item (ui:tree-row-value row)]) (%rows-below (%item-tree item) (%item-node item) (ui:tree-row-key row) '() open?))]
    [%shown (list (%form-row %shown open?))]
    [else (list (%message-row))]))

(define (%parent key) (and (pair? (cdr key)) (cdr key)))

(define (%open-rows)
  (let ([keys (make-hashtable equal-hash equal?)])
    (for-each (lambda (row) (hashtable-set! keys (ui:tree-row-key row) #t)) (ui:tree-expanded-rows %panel))
    (lambda (key n) (hashtable-contains? keys key))))

(define %most-text 80)

(define (%one-line doc start end)
  (let* ([text (document:text doc start (fxmin end (fx+ start (fx* 4 %most-text))))] [n (string-length text)] [out (open-output-string)])
    (let loop ([i 0] [written 0] [blank? #f])
      (cond
        [(fx= i n) (when (fx< (fx+ start n) end) (write-char #\… out))]
        [(fx>= written %most-text) (write-char #\… out)]
        [(char-whitespace? (string-ref text i)) (loop (fx+ i 1) written (fx> written 0))]
        [else
         (when blank? (write-char #\space out))
         (write-char (string-ref text i) out)
         (loop (fx+ i 1) (fx+ written (if blank? 2 1)) #f)]))
    (get-output-string out)))

(define (%code t n) (%one-line (%tree-doc t) (syntax-tree:node-start n) (syntax-tree:node-end n)))

(define (%line-and-column doc p)
  (define (offset p) (document:offset doc p (document:unit characters)))
  (let ([line (document:line doc p)]) (format "~a:~a" line (fx- (offset p) (offset (document:line-start doc line))))))

;; A token's kind is its own text, quoted.
(define (%kind-says? kind text) (or (string=? kind text) (string=? kind (format "~s" text))))

(define (%draw-row row view label open?)
  (let ([item (ui:tree-row-value row)])
    (list (if item (%draw-node item label open?) (haml (:span.syntax-tree-panel-message label))))))

(define (%on-path? n) (and %shown (memq n (%tree-path %shown)) #t))

(define (%draw-node item label open?)
  (let* ([n (%item-node item)] [doc (%tree-doc (%item-tree item))] [code (%code (%item-tree item) n)] [role (syntax-tree:node-role n)]
         [problem (syntax-tree:node-problem n)] [count (%shown-count n)])
    (haml
      (:span ([class (if (%on-path? n) "syntax-tree-panel-row on-path" "syntax-tree-panel-row")]
              [data-problem (and problem (not (and open? (eq? problem 'inside))) (symbol->string problem))]
              [title (string-append (%line-and-column doc (syntax-tree:node-start n)) "–" (%line-and-column doc (syntax-tree:node-end n)))])
        (when role (:span.syntax-tree-panel-role role))
        (:span.syntax-tree-panel-kind label)
        (when (eq? problem 'missing) (:span.syntax-tree-panel-problem "missing"))
        (unless (or open? (string=? code "") (%kind-says? (syntax-tree:node-kind n) code))
          (:span.syntax-tree-panel-text code))
        (unless (or open? (not count) (fx= count 0))
          (:span.syntax-tree-panel-count "+" count))))))

(define (buffer)
  (unless (and %panel (buffers:live? %panel))
    (set! %panel (or (buffers:find " *Syntax Tree*") (ui:make-tree " *Syntax Tree*" %children %draw-row %parent)))
    (set! %noticed #f)
    (modes:set-major-mode mode %panel))
  %panel)

(define (%panel-in-sight?)
  (and %panel (buffers:live? %panel)
       (exists (lambda (v) (let ([atom (layout:view-node v)]) (and atom (layout:shown? atom)))) (views:showing %panel))))

(define %followed #f)
(define %noticed #f)
(define %again? #f)
(define %wanted #f)
(define %asking? #f)

(define (%followable? v)
  (let ([atom (layout:view-node v)] [b (views:buffer v)])
    (and atom b (not (layout:locked? atom)) (not (layout:dedicated? (layout:region-of atom)))
         (not (buffers:internal-name? (buffers:name b))) (not (modes:derived? (modes:major-mode b) modes:special)))))

;; The view followed stays so while the user is where there is no code. It
;; may show such a buffer itself, and then nothing is followed.
(define (%view-to-follow)
  (let ([order (layout:selection-order)])
    (cond
      [(%followable? (car order)) (car order)]
      [(and %followed (memq %followed order)) (and (%followable? %followed) %followed)]
      [else (find %followable? order)])))

(define (%place-in v)
  (let* ([b (views:buffer v)] [p (views:point v)] [m (or (views:mark v) p)])
    (make-%place v b (modes:major-mode b) (buffers:version b) (fxmin p m) (fxmax p m))))

(define (%same-place? a b)
  (and a (eq? (%place-view a) (%place-view b)) (eq? (%place-buffer a) (%place-buffer b)) (eq? (%place-mode a) (%place-mode b))
       (eqv? (%place-version a) (%place-version b)) (fx= (%place-start a) (%place-start b)) (fx= (%place-end a) (%place-end b))))

(define (%notice!)
  (let* ([v (%view-to-follow)] [p (and v (%place-in v))] [last %noticed])
    (when (and p (not (%same-place? last p)))
      (set! %followed v)
      (set! %noticed p)
      (cond
        [(or (not last) (not (eq? (%place-buffer last) (%place-buffer p)))) (%follow-to! p)]
        [(not (eqv? (%place-version last) (%place-version p))) (%edited!)]
        [(not %edit-timer) (%follow-to! p)]))))

(define %edit-timer #f)
(define %edited-since? #f)

(define (%after-edits! seconds)
  (set! %edited-since? #f)
  (set! %edit-timer
    (call-as-owner %self
      (lambda ()
        (timers:run-after seconds
          (lambda ()
            (set! %edit-timer #f)
            (let* ([idle (timers:idle-seconds)] [left (cond [(not %edited-since?) 0] [idle (- (delay) idle)] [else (delay)])])
              (cond
                [(> left 0.001) (%after-edits! left)]
                [(and %noticed (%panel-in-sight?)) (%follow-to! %noticed)]))))))))

;; Each timer set is one more screen drawn, so a run of edits shares one,
;; which waits on from the last of them.
(define (%edited!)
  (if %edit-timer (set! %edited-since? #t) (%after-edits! (delay))))

(define (%follow-to! p)
  (when %edit-timer
    (timers:cancel! %edit-timer)
    (set! %edit-timer #f))
  (or (%move-within! p) (%want! p)))

(define %chosen (make-weak-eq-hashtable))

(define (%source-of b)
  (let* ([sources (syntax-tree:sources-of b)] [chosen (eq-hashtable-ref %chosen b #f)])
    (cond
      [(memq chosen sources) chosen]
      [(pair? sources) (car sources)]
      [else #f])))

;; The path within the form shown, when every node on it was read, or #f.
(define (%known-path form start end)
  (call/1cc
    (lambda (k)
      (syntax-tree:path form start end
        (lambda (n) (if (syntax-tree:node-children-read? n) (%shown-children n) (k #f)))))))

;; At the form's very end another may start, which the source knows.
(define (%move-within! p)
  (let ([t %shown] [b (%place-buffer p)] [start (%place-start p)] [end (%place-end p)])
    (and t (not %again?) (not %asking?) (eq? (%tree-buffer t) b) (eqv? (%tree-version t) (buffers:version b))
         (fx<= (syntax-tree:node-start (%tree-form t)) start) (fx< start (syntax-tree:node-end (%tree-form t)))
         (eq? (%tree-source t) (guard (c [(not (warning-only? c)) #f]) (%source-of b)))
         (let ([path (%known-path (%tree-form t) start end)])
           (and path
                (let ([open? (%open-rows)])
                  (%lead-to! t start end path)
                  (%show! t (lambda (key n) (and (syntax-tree:node-children-read? n) (open? key n))))
                  #t))))))

(define (%lead-to! t start end path)
  (%tree-start-set! t start)
  (%tree-end-set! t end)
  (%tree-path-set! t path))

(define (%want! p)
  (set! %wanted p)
  (set! %again? #f)
  (unless %asking?
    (set! %asking? #t)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%ask-wanted!)))))))

;; An answer about a buffer the user has left meanwhile is not shown.
(define (%left? b) (and %wanted (not (eq? (%place-buffer %wanted) b))))

(define %failed-source #f)

(define (%fail! p c)
  (let ([source (guard (c [(not (warning-only? c)) 'sources]) (%source-of (%place-buffer p)))])
    (unless (eq? %failed-source source)
      (set! %failed-source source)
      (report c))
    (unless (%left? (%place-buffer p))
      (%show-message! (string-append "The syntax tree failed: " (if (message-condition? c) (condition-message c) (format "~s" c)))))))

(define (%ask-wanted!)
  (let ([p %wanted])
    (set! %wanted #f)
    (cond
      [p
       (guard (c [(cancelled? c) (set! %asking? #f) (raise c)]
                 [(not (warning-only? c)) (when (buffers:live? (%place-buffer p)) (%fail! p c))])
         (when (buffers:live? (%place-buffer p)) (%answer! p)))
       (%ask-wanted!)]
      [else (set! %asking? #f)])))

(define (%answer! p)
  (let* ([b (%place-buffer p)] [source (%source-of b)] [version (buffers:version b)] [doc (buffers:document b)]
         [now (lambda (position) (buffers:map-position b position (%place-version p)))])
    (if source
        (let* ([start (or (now (%place-start p)) 0)] [end (fxmax start (or (now (%place-end p)) 0))]
               [form (syntax-tree:ask source b start)])
          (set! %failed-source #f)
          (unless (or (%left? b) (not (buffers:live? b)))
            (cond
              [form
               (let* ([path (syntax-tree:path form start end %shown-children)] [open? (%open-rows)]
                      [t (make-%tree b source doc version (%number-for b source form version) form start end path)])
                 (%show! t open?))]
              [(not (and %shown (eq? (%tree-buffer %shown) b) (eq? (%tree-source %shown) source)))
               (%show-message! "No code at the cursor")])))
        (%show-message! (or (syntax-tree:why-none b) (format "No syntax tree for ~a" (or (modes:lighter (%place-mode p)) (%place-mode p))))))))

;; A form keeps its number, and so the branches the user opened and
;; closed, while it is of the kind it was and starts where it did.
(define (%number-for b source form version)
  (let* ([t %shown] [old (and t (%tree-form t))])
    (if (and t (eq? (%tree-buffer t) b) (eq? (%tree-source t) source) (string=? (syntax-tree:node-kind old) (syntax-tree:node-kind form))
             (let ([start (buffers:map-position b (syntax-tree:node-start form) version)])
               (and start
                    (or (eqv? start (buffers:map-position b (syntax-tree:node-start old) (%tree-version t)))
                        (eqv? start (buffers:map-position-after b (syntax-tree:node-start old) (%tree-version t)))))))
        (%tree-number t)
        (begin (set! %numbers (fx+ %numbers 1)) %numbers))))

(define (%panel-selected?) (eq? (views:buffer (layout:selected-view)) %panel))

;; The rows are made before anything changes, since a source may pause. A
;; user at work in the panel keeps the row they are on.
(define (%show! t open?)
  (let* ([before %shown] [rows (list (%form-row t open?))]
         [stay? (and before (eqv? (%tree-number before) (%tree-number t)) (%panel-selected?))])
    (when (and (buffers:live? %panel) (buffers:live? (%tree-buffer t)))
      (set! %shown t)
      (ui:set-tree-rows! %panel #f rows)
      (unless stay? (%mark-path!)))))

(define (%show-message! text)
  (set! %shown #f)
  (set! %message text)
  (when (buffers:live? %panel)
    (ui:set-tree-rows! %panel #f (list (%message-row)))))

;; Rows below a branch the user closed do not show, so the last on the
;; path that does is that branch.
(define (%mark-path!)
  (let ([row (find (lambda (row) (let ([item (ui:tree-row-value row)]) (and item (%on-path? (%item-node item))))) (reverse (ui:tree-rows %panel)))])
    (for-each (lambda (v) (ui:reveal-tree-row! v (ui:tree-row-key row))) (views:showing %panel))))

;; Keyed by the view, so another view of the buffer shows nothing.
(buffers:define-layer %light (priority 1))

(define lit-node 'syntax-tree-panel.node)

(define %lit #f)

;; Where an item's node is in its buffer now, or #f and #f. Text typed at
;; either end is outside it.
(define (%range-now item)
  (let* ([t (%item-tree item)] [n (%item-node item)] [b (%tree-buffer t)] [version (%tree-version t)]
         [start (buffers:map-position-after b (syntax-tree:node-start n) version)] [end (buffers:map-position b (syntax-tree:node-end n) version)])
    (if (and start end) (values (fxmin start end) end) (values #f #f))))

;; The followed view and where the node of the panel's row at point is in
;; it now, or #f.
(define (%to-light)
  (and (%panel-selected?) %followed (memq %followed (layout:selection-order))
       (let* ([row (ui:tree-row-at (layout:selected-view))] [item (and row (ui:tree-row-value row))] [b (views:buffer %followed)])
         (and item (eq? b (%tree-buffer (%item-tree item)))
              (let-values ([(start end) (%range-now item)])
                (and start (list %followed b start end)))))))

(define (%put-out!)
  (when %lit
    (let-values ([(v b start end) (apply values %lit)])
      (when (buffers:live? b)
        (buffers:set-spans! (buffers:layer b %light v) 0 (document:length (buffers:document b)) '())))
    (set! %lit #f)))

(define (%light!)
  (let ([to-light (%to-light)])
    (unless (equal? to-light %lit)
      (%put-out!)
      (when to-light
        (let-values ([(v b start end) (apply values to-light)])
          (when (fx< start end)
            (buffers:add-span! (buffers:layer b %light v) start end (list (cons 'face lit-node))))
          (unless (%in-view? v start end) (views:place! v start (views:edge center)))))
      (set! %lit to-light))))

;; Pages of different sizes show different rows of one view; it is left
;; alone while one of them shows some of the node.
(define (%in-view? v start end)
  (let* ([doc (buffers:document (views:buffer v))] [line (document:line doc start)]
         [told (filter views:edges-first (map (lambda (c) (views:edges v c)) (web:clients)))])
    (or (null? told)
        (exists (lambda (e) (and (fx<= (views:edges-first e) (fxmax start (fx- end 1))) (fx<= line (document:line doc (views:edges-last e))))) told))))

(define (%follow!)
  (cond
    [(%panel-in-sight?) (%notice!)]
    [else
     (set! %noticed #f)
     (set! %followed #f)])
  (when (or %lit (%panel-selected?)) (%light!)))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (when %panel
    (guard (c [(not (cancelled? c)) (report c)]) (%follow!)))
  (ended))

(commands:define-command (show)
  "Shows the syntax tree of the code around the cursor in a side panel and selects it."
  (layout:select! (layout:display-buffer (buffer) layout:display-in-other-view)))

(define (%chosen-item who)
  (or (ui:tree-row-value (ui:chosen-tree-row)) (error who "No node here")))

(define (%view-of b)
  (if (and %followed (memq %followed (layout:selection-order)) (eq? (views:buffer %followed) b))
      %followed
      (layout:display-buffer b layout:display-in-other-view)))

;; The cursor is where the chosen node starts, and its first child may
;; too, so the place is taken as noticed: the row stays until the cursor
;; moves on. jump-history records in the selected view's history, so the
;; code's view is selected first, and the panel again after.
(define (%go! who select-text? stay?)
  (let* ([item (%chosen-item who)] [panel-view (layout:selected-view)] [b (%tree-buffer (%item-tree item))])
    (let-values ([(start end) (%range-now item)])
      (unless start (error who "The code changed too much since its tree was made; press g"))
      (let* ([v (%view-of b)] [left (views:point v)])
        (layout:select! v)
        (unless (%in-view? v start start) (views:place! v start (views:edge center)))
        (views:set-point! v start)
        (views:set-mark! v (and select-text? (fx< start end) end))
        (jump-history:push! b left v)
        (set! %followed v)
        (set! %noticed (%place-in v))
        (when stay? (layout:select! panel-view))))))

(commands:define-command (go-to-node)
  "Goes to the start of the node of the row at point, or clicked, in the view of its code, recording the place left in jump-history."
  (%go! 'syntax-tree-panel:go-to-node #f #f))

(commands:define-command (show-node)
  "Goes to the node as syntax-tree-panel:go-to-node does, leaving the panel selected."
  (%go! 'syntax-tree-panel:show-node #f #t))

(commands:define-command (select-node)
  "Goes to the node as syntax-tree-panel:go-to-node does, with its text as the region."
  (%go! 'syntax-tree-panel:select-node #t #f))

;; An indented tree-sitter query pattern, with each leaf's code as a
;; comment, which nothing on its line may follow, so the brackets of the
;; branches a leaf ends come before it.
(define (%pattern t n)
  (let ([out (open-output-string)])
    (let write-node ([n n] [indent ""] [closing ""])
      (let* ([kind (syntax-tree:node-kind n)] [token? (char=? (string-ref kind 0) #\")] [missing? (eq? (syntax-tree:node-problem n) 'missing)]
             [bare? (and token? (not missing?))] [closing (if bare? closing (string-append ")" closing))])
        (put-string out (string-append (cond [missing? "(MISSING "] [bare? ""] [else "("]) kind))
        (let loop ([children (%shown-children n)] [leaf? #t])
          (cond
            [(pair? children)
             (let* ([c (car children)] [rest (cdr children)] [role (syntax-tree:node-role c)] [indent (string-append indent "  ")])
               (put-string out (string-append "\n" indent (if role (string-append role ": ") "")))
               (write-node c indent (if (null? rest) closing ""))
               (loop rest #f))]
            [leaf?
             (let ([code (%code t n)])
               (put-string out closing)
               (unless (or (string=? code "") (%kind-says? kind code)) (put-string out (string-append " ; " code))))]))))
    (get-output-string out)))

(commands:define-command (copy-node)
  "Copies the node of the row at point and all below it as an indented tree-sitter query pattern; tokens hidden in the panel are left out."
  (let ([item (%chosen-item 'syntax-tree-panel:copy-node)])
    (kill-ring:push! (list (%pattern (%item-tree item) (%item-node item))))
    (ask:message (format "Copied ~a" (syntax-tree:node-kind (%item-node item))))))

(commands:define-command (toggle-minor-nodes)
  "Shows or hides the tokens most readers skip, such as brackets and commas."
  (set! %minor-nodes? (not %minor-nodes?))
  (let ([t %shown])
    (when t
      (let ([path (syntax-tree:path (%tree-form t) (%tree-start t) (%tree-end t) %shown-children)])
        (when (eq? t %shown)
          (%tree-path-set! t path)
          (%show! t (%open-rows)))))))

(define (%ask-again!)
  (set! %again? #t)
  (set! %noticed #f))

(commands:define-command (switch-source)
  "Shows the tree of the buffer's next source, such as its grammar's after its language server's, for as long as the buffer lives."
  (let* ([b (and %followed (views:buffer %followed))] [sources (if (and b (buffers:live? b)) (syntax-tree:sources-of b) '())])
    (when (or (null? sources) (null? (cdr sources)))
      (error 'syntax-tree-panel:switch-source "No other syntax tree for this buffer"))
    (let* ([after (cdr (memq (%source-of b) sources))] [next (if (pair? after) (car after) (car sources))])
      (eq-hashtable-set! %chosen b next)
      (%ask-again!)
      (ask:message (format "Syntax tree from ~a" (syntax-tree:source-title next))))))

(commands:define-command (refresh)
  "Asks for the syntax tree again."
  (%ask-again!))

;; The rows hold the tree, which holds the buffer and its text.
(define (%killed b)
  (when (and %noticed (eq? b (%place-buffer %noticed))) (set! %noticed #f))
  (when (and %shown (eq? b (%tree-buffer %shown))) (%show-message! "The buffer was killed")))

(define (%changed b)
  (when (and %noticed (eq? b (%place-buffer %noticed))) (%ask-again!)))

(define (%directory b)
  (and (eq? b %panel) %shown (files:directory (%tree-buffer %shown))))

(define (%set-up)
  (options:set-local! layout:view-title "Syntax tree" buffers:revert-function refresh))

(keys:bind! node-keymap "RET" go-to-node)
(keys:bind! node-keymap "<mouse-1>" go-to-node)
(keys:bind! keymap "SPC" show-node)
(keys:bind! keymap "v" select-node)
(keys:bind! keymap "w" copy-node)
(keys:bind! keymap "a" toggle-minor-nodes)
(keys:bind! keymap "s" switch-source)
(hooks:add! mode-hook %set-up)
(hooks:add! syntax-tree:changed %changed)
(hooks:add! buffers:killed %killed)
(hooks:add! files:directory-finders %directory)
(tables:set! web:stylesheets 'syntax-tree-panel "syntax-tree-panel/syntax-tree-panel.css")
(advice-add! batch-ended %end-batch)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list refresh go-to-node))
(tables:set! commands:command-modes show #t)
