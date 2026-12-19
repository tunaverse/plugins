#!tuna
(import (layout) (layout-split) (layout-tabs) (layout-float) (status-line) (icons) (ui) (views) (buffers) (document) (modes)
        (commands) (keys) (hooks) (options) (web) (haml) (tables))

(tables:define-table keymap "Keys in the layout tree.")

(tables:define-table row-keymap "Keys on a row of the layout tree, for clicks.")

(hooks:define-hook mode-hook "Called in the layout tree's buffer as its mode is set.")

(modes:define-major-mode mode
  (parent ui:section-mode)
  (lighter "Tree")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(options:define-option follow? #t boolean?
  "Whether point in the layout tree moves to the row of the view selected, when a view other than the tree's is selected.")

(tables:define-table view-segments
  "The columns of a view's row in the layout tree: each segment's order, a real number, smaller first.")

(tables:define-table kinds
  "Maps a container kind's constructor to a procedure of a node of the kind that returns two values: an icon name, a symbol or #f, and a label.")

(define (%view-atom? n) (and (document:atom? n) (eq? (document:node-kind n) 'views:view)))

(define (%kind-name constructor)
  (let ([kind (and (procedure? constructor) (buffers:constructor-kind constructor))])
    (and kind (buffers:kind-name kind))))

;; Descriptions are asked for at every rebuild, so a failing one or an
;; entry of the wrong shape is reported once rather than every batch.
(define %failed (make-weak-eq-hashtable))

(define (%report-once! key c)
  (unless (hashtable-ref %failed key #f)
    (hashtable-set! %failed key #t)
    (report c)))

(define (%kind-entry? e)
  (or (and (%kind-name (car e)) (procedure? (cdr e)))
      (begin
        (%report-once! (car e)
          (condition (make-assertion-violation) (make-who-condition (tables:name kinds))
                     (make-message-condition "not a container kind's constructor and a procedure")
                     (make-irritants-condition (list (car e) (cdr e)))))
        #f)))

(define (%kind-entry kind)
  (find (lambda (e) (eq? (%kind-name (car e)) kind)) (filter %kind-entry? (tables:entries kinds))))

(define (%describe node)
  (let* ([kind (document:node-kind node)] [entry (%kind-entry kind)]
         [fallback (lambda () (values #f (symbol->string kind)))])
    (if entry
        (guard (c [(not (cancelled? c)) (%report-once! (cdr entry) c) (fallback)])
          (let-values ([(icon label) ((cdr entry) node)])
            (unless (and (or (not icon) (symbol? icon)) (string? label))
              (assertion-violation 'layout-tree:kinds "a description is not an icon name or #f and a label" icon label))
            (values icon label)))
        (fallback))))

(define (%check-node who node)
  (unless (document:node? node)
    (assertion-violation who "not a node" node)))

(define (describe-region node)
  (%check-node 'layout-tree:describe-region node)
  (values 'region
          (cond
            [(not (layout:parent node)) "Screen"]
            [(and (document:node-attribute node 'other-view #f) (not (layout:locked? node))) "Your windows"]
            [else (layout:part-title node)])))

(define (describe-split node)
  (%check-node 'layout-tree:describe-split node)
  (if (eq? (document:node-attribute node 'direction 'row) 'column)
      (values 'split-vertical "Stacked")
      (values 'split-horizontal "Side by side")))

(define (describe-tabs node)
  (%check-node 'layout-tree:describe-tabs node)
  (values 'tabs "Tabs"))

(define (describe-float node)
  (%check-node 'layout-tree:describe-float node)
  (values 'floats "Floats"))

(define (%view-icon atom)
  (let ([icon (document:node-attribute atom 'icon #f)])
    (if (symbol? icon) icon (or (views:with-view (layout:part-view atom) (layout-tabs:icon)) 'file))))

;; Positions move with every edit, so a part is named by a view and a
;; height.
(define (%first-view n)
  (let loop ([n n] [height 0])
    (cond
      [(%view-atom? n) (values (document:node-attribute n 'view) height)]
      [else (let ([parts (layout:parts n)]) (if (null? parts) (values #f height) (loop (car parts) (fx+ height 1))))])))

(define (%row-datum type value icon text)
  (%row `((type . ,type) (value . ,value) (icon . ,icon)) text))

(define (%section-datum n identity rows)
  (if (%view-atom? n)
      (let* ([id (document:node-attribute n 'view)] [identity (cons (cons 'view id) identity)])
        (hashtable-set! rows (car identity) identity)
        (ui:section `((type . view) (value . ,id)) (list (%row-datum 'view id (%view-icon n) (layout:part-title n)))))
      (let-values ([(id height) (%first-view n)])
        (let-values ([(icon label) (%describe n)])
          (let ([identity (cons (cons 'part (cons id height)) identity)])
            (hashtable-set! rows (car identity) identity)
            (apply ui:section `((type . part) (value . ,(cons id height)))
                   (list (%row-datum 'part (cons id height) icon label))
                   (map (lambda (c) (%section-datum c identity rows)) (layout:parts n))))))))

(define (%root-datum which icon label root rows)
  (let ([identity (list (cons 'root which))])
    (hashtable-set! rows (car identity) identity)
    (apply ui:section `((type . root) (value . ,which))
           (list (%row-datum 'root which icon label))
           (map (lambda (c) (%section-datum c identity rows)) (layout:parts root)))))

(define (%root-of which)
  (document:token (buffers:document (if (eq? which 'layout) layout:buffer layout:popups-buffer)) 0))

(define (%datums chooser rows)
  (if chooser
      (let ([root (chooser)]) (if root (list (%section-datum root '() rows)) '()))
      (let ([screen (%root-of 'layout)] [popups (%root-of 'popups)])
        (cons (let-values ([(icon label) (%describe screen)]) (%root-datum 'layout icon label screen rows))
              (if (null? (layout:parts popups)) '() (list (%root-datum 'popups 'floats "Popups" popups rows)))))))

(define (%row-view-id type value)
  (case type
    [(view) value]
    [(part) (car value)]
    [else #f]))

(define (%part type value)
  (define (above id height)
    (let* ([v (views:find id)] [atom (and v (or (layout:view-node v) (layout:popup-node v)))])
      (let climb ([n atom] [k height])
        (if (or (not n) (fx= k 0)) n (climb (layout:parent n) (fx- k 1))))))
  (case type
    [(view part) (let ([id (%row-view-id type value)]) (and id (above id (if (eq? type 'part) (cdr value) 0))))]
    [(root) (%root-of value)]
    [else #f]))

(define-record-type %tree
  (sealed #t)
  (fields chooser name (mutable buffer) (mutable last-datums) (mutable rows)))

(define %trees '())

(define (%tree-of chooser)
  (or (find (lambda (t) (eq? (%tree-chooser t) chooser)) %trees)
      (let ([t (make-%tree chooser
                           (if chooser (format " *Layout*<~a>" (+ (length %trees) 1)) " *Layout*")
                           #f #f (make-hashtable equal-hash equal?))])
        (set! %trees (append %trees (list t)))
        t)))

(define buffer
  (case-lambda
    [() (buffer #f)]
    [(chooser)
     (unless (or (not chooser) (procedure? chooser))
       (assertion-violation 'layout-tree:buffer "not a procedure" chooser))
     (let ([t (%tree-of chooser)])
       (unless (and (%tree-buffer t) (buffers:live? (%tree-buffer t)))
         (let ([b (or (buffers:find (%tree-name t)) (buffers:make (%tree-name t) (%contents '())))])
           (modes:set-major-mode mode b)
           (%tree-buffer-set! t b)
           (%tree-last-datums-set! t #f)))
       (%tree-buffer t))]))

(define (windows) (layout-split:user-region))

(define (%live-trees) (filter (lambda (t) (and (%tree-buffer t) (buffers:live? (%tree-buffer t)))) %trees))

(define (%tree-of-buffer b) (find (lambda (t) (eq? (%tree-buffer t) b)) (%live-trees)))

(define (buffer? v) (and (%tree-of-buffer v) #t))

(define (%tree-views t) (filter (lambda (v) (eq? (views:buffer v) (%tree-buffer t))) (layout:views)))

(define (%row-key-at v)
  (let ([s (ui:section-at v)]) (and s (cons (ui:section-type s) (ui:section-value s)))))

(define (%point-to-row! tree-view key)
  (let* ([t (%tree-of-buffer (views:buffer tree-view))]
         [identity (and t (hashtable-ref (%tree-rows t) key #f))]
         [section (and identity (ui:find-section (%tree-buffer t) identity))])
    (when section (views:set-point! tree-view (ui:section-heading-start section)))))

;; A container added above a row, as a prompt's region wraps the screen's
;; part, changes the keys on the row's path, so reconcile replaces its
;; section and point would land on another row.
(define (%rebuild! t)
  (let* ([rows (make-hashtable equal-hash equal?)] [datums (%datums (%tree-chooser t) rows)] [b (%tree-buffer t)])
    (%tree-rows-set! t rows)
    (unless (equal? datums (%tree-last-datums t))
      (let ([before (map (lambda (v) (cons v (%row-key-at v))) (views:showing b))])
        (buffers:reconcile! b (document:token (buffers:document b) 0) datums)
        (%tree-last-datums-set! t datums)
        (for-each (lambda (vk)
                    (unless (or (not (cdr vk)) (equal? (cdr vk) (%row-key-at (car vk))))
                      (%point-to-row! (car vk) (cdr vk))))
                  before)))))

(define (%row-part who)
  (let* ([view (views:current)] [section (and (buffer? (views:buffer view)) (ui:section-at view))])
    (unless section (error who "Nothing at point"))
    (or (%part (ui:section-type section) (ui:section-value section)) (error who "The part is gone"))))

;; A locked part is its plugin's, as a prompt or the echo area is, so the
;; user's selection never lands there.
(define (%locked-view? v)
  (let ([atom (or (layout:view-node v) (layout:popup-node v))]) (and atom (layout:locked? atom))))

(define (%go! who stay?)
  (let* ([tree-view (views:current)] [target (layout:part-view (%row-part who))])
    (when (%locked-view? target) (error who "a locked part"))
    (layout:select! target)
    (when stay? (layout:select! tree-view))))

(commands:define-command (show)
  "Shows the layout tree in a view, the one already showing it if any, else as layout:display-buffer chooses, selects that view and moves point to the row of the view selected before."
  (let* ([selected (layout:selected-view)] [b (buffer)]
         [tree-view (or (layout:find-view b) (layout:display-buffer b layout:display-in-other-view))])
    (layout:select! tree-view)
    (%rebuild! (%tree-of #f))
    (%point-to-row! tree-view (cons 'view (views:id selected)))))

(commands:define-command (refresh)
  "Makes the layout tree again from the layout."
  (let ([t (%tree-of-buffer (buffers:current))])
    (unless t (error 'layout-tree:refresh "Not the layout tree"))
    (%tree-last-datums-set! t #f)
    (%rebuild! t)))

(commands:define-command (go-to-part)
  "Selects the view of the row at point, or the view of its part used most recently, showing it if its container hides it."
  (%go! 'layout-tree:go-to-part #f))

(commands:define-command (show-part)
  "Selects the row's view as layout-tree:go-to-part does, then selects the tree's view again."
  (%go! 'layout-tree:show-part #t))

(commands:define-command (mouse-go-to-part [event (keys:command-event)])
  "Moves point to the row clicked and selects its view, as layout-tree:go-to-part does."
  (unless (keys:event? event)
    (assertion-violation 'layout-tree:mouse-go-to-part "not a mouse event" event))
  (let* ([posn (keys:event-end event)] [view (views:posn-view posn)] [p (views:posn-point posn)])
    (unless (and view p (buffer? (views:buffer view)))
      (error 'layout-tree:mouse-go-to-part "Nothing at point"))
    (layout:select! view)
    (views:set-point! view p)
    (views:with-view view (%go! 'layout-tree:mouse-go-to-part #f))))

(define (%row-segments view)
  (map (lambda (seg) (ui:segment-element seg "layout-tree-column" (ui:segment-content seg view)))
       (map car (list-sort (lambda (a b) (< (cdr a) (cdr b))) (ui:placed-segments view-segments real?)))))

(define (%badge text) (haml (:span.layout-tree-badge text)))

(define (%badges type part)
  (append
    (if (eq? type 'view)
        '()
        (filter values
          (map (lambda (rule) (and (document:node-attribute part rule #f) (%badge (symbol->string rule))))
               '(unsplittable dedicated other-view))))
    (if (document:node-attribute part 'locked #f) (list (%badge "locked")) '())
    (if (and (eq? type 'view) (let ([z (layout:zoomed-view)]) (and z (eqv? (views:id z) (document:node-attribute part 'view #f)))))
        (list (%badge "zoomed"))
        '())
    (if (%collapsed? type part) (list (%badge "collapsed")) '())))

;; A zoom also leaves its region showing none of its parts, but that
;; region shows the zoomed view.
(define (%collapsed? type part)
  (let ([parts (layout:parts part)])
    (and (not (eq? type 'view)) (pair? parts) (layout:shown? part) (not (exists layout:shown? parts))
         (not (%shows-a-view? part)))))

(define (%shows-a-view? part)
  (if (%view-atom? part) (layout:shown? part) (exists %shows-a-view? (layout:parts part))))

(define (%same-part? a b)
  (and a b (fx= (document:node-start a) (document:node-start b)) (fx= (document:node-end a) (document:node-end b))))

;; The part mode selects only in the layout, whose parts can share a range
;; with a popup's.
(define (%in-layout? type value)
  (if (eq? type 'root)
      (eq? value 'layout)
      (let ([v (views:find (%row-view-id type value))]) (and v (layout:view-node v) #t))))

(define (%draw-row node view)
  (let* ([type (document:node-attribute node 'type)] [value (document:node-attribute node 'value)]
         [part (%part type value)] [icon (document:node-attribute node 'icon #f)]
         [selected? (and (eq? type 'view) (eqv? value (views:id (layout:selected-view))))]
         [part-selected? (and part (layout:part-mode?) (%in-layout? type value)
                              (%same-part? part (layout:selected-part)))])
    (haml (:span ([class (string-append "layout-tree-row" (if (and part (not (layout:shown? part))) " layout-tree-hidden" "")
                                        (if part-selected? " layout-tree-part-selected" ""))]
                  [data-row (symbol->string type)]
                  [aria-current (and selected? "true")]
                  [data-tuna-at (views:keymap-mark row-keymap)])
            (:span.layout-tree-icon ([aria-hidden "true"]) (if icon (icons:icon icon) ""))
            (:span.layout-tree-title (views:draw-children view node))
            (if part (%badges type part) (list))
            (if (and part (eq? type 'view))
                (list (haml (:span.layout-tree-columns (%row-segments (views:find value)))))
                (list))))))

(buffers:define-kind %contents (content nodes))

(buffers:define-kind %row (inline) (draw %draw-row))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)])
    (for-each (lambda (t) (when (pair? (%tree-views t)) (%rebuild! t))) (%live-trees)))
  (ended))

(define (%follow selected previous)
  (when (and (follow?) (not (buffer? (views:buffer selected))) (layout:view-node selected) (not (%locked-view? selected)))
    (for-each (lambda (t) (for-each (lambda (v) (%point-to-row! v (cons 'view (views:id selected)))) (%tree-views t)))
              (%live-trees))))

(define (%set-up)
  (options:set-local! layout:view-title "Layout" buffers:revert-function refresh))

(tables:set! kinds layout:region describe-region)
(tables:set! kinds layout-split:container describe-split)
(tables:set! kinds layout-tabs:container describe-tabs)
(tables:set! kinds layout-float:container describe-float)
(tables:set! view-segments status-line:modified 10)
(tables:set! view-segments status-line:major-mode 20)
(keys:bind! keymap "RET" go-to-part)
(keys:bind! keymap "SPC" show-part)
(keys:bind! row-keymap "<mouse-1>" mouse-go-to-part)
(keys:bind! row-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! row-keymap "<drag-mouse-1>" keys:ignore)
(hooks:add! mode-hook %set-up)
(hooks:add! layout:selection-changed %follow)
(tables:set! web:stylesheets 'layout-tree "layout-tree/layout-tree.css")
(advice-add! batch-ended %end-batch)
