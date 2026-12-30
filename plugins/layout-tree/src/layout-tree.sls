#!tuna
(plugin layout-tree)
(import (layout) (layout-split) (layout-tabs) (layout-float) (status-line) (icons) (ui) (views) (buffers) (document) (modes)
        (commands) (keys) (hooks) (options) (web) (haml) (tables))

(tables:define-table keymap "Keys in layout trees.")

(tables:define-table row-keymap "Clicks on a row of a layout tree, looked up before layout-tree:keymap.")

(hooks:define-hook mode-hook "Called in each layout tree as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Tree")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(options:define-option follow? #t boolean?
  "Whether point in a layout tree moves to the row of the view selected, when a view that shows no layout tree is selected.")

(options:define-option root #f (lambda (v) (or (not v) (procedure? v)))
  "What a layout tree shows: #f, the screen and the popups, or a procedure of no arguments that returns a part of the layout, or #f for an empty tree.")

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

(define (%root-of which)
  (document:token (buffers:document (if (eq? which 'layout) layout:buffer layout:popups-buffer)) 0))

(define (%popups-root? part) (eq? (document:node-kind part) (document:node-kind (%root-of 'popups))))

(define (%key part)
  (cond
    [(%view-atom? part) (cons 'view (document:node-attribute part 'view))]
    [(layout:parent part) (let-values ([(id height) (%first-view part)]) (cons* 'part id height))]
    [else (cons 'root (if (%popups-root? part) 'popups 'layout))]))

(define (%part key)
  (define (above id height)
    (let* ([v (views:find id)] [atom (and v (or (layout:view-node v) (layout:popup-node v)))])
      (let climb ([n atom] [k height])
        (if (or (not n) (fx= k 0)) n (climb (layout:parent n) (fx- k 1))))))
  (case (car key)
    [(view) (above (cdr key) 0)]
    [(part) (and (cadr key) (above (cadr key) (cddr key)))]
    [else (%root-of (cdr key))]))

(define (%key-above key)
  (let* ([part (%part key)] [above (and part (layout:parent part))]) (and above (%key above))))

(define (%one-line title)
  (list->string (map (lambda (c) (if (char=? c #\newline) #\space c)) (string->list title))))

;; A row cannot be compared with another, so the rows are made only when
;; what they are made of has changed: a key, an icon, a label and the same
;; of each part inside.
(define (%datum part)
  (let-values ([(icon label)
                (cond
                  [(%view-atom? part) (values (%view-icon part) (layout:part-title part))]
                  [(%popups-root? part) (values 'floats "Popups")]
                  [else (%describe part)])])
    (cons* (%key part) icon (%one-line label) (map %datum (layout:parts part)))))

(define (%chosen-part choose)
  (guard (c [(not (cancelled? c)) (%report-once! choose c) #f])
    (let ([part (choose)])
      (when part (%check-node 'layout-tree:root part))
      part)))

(define (%tops)
  (let ([choose (root)] [popups (%root-of 'popups)])
    (cond
      [choose (let ([part (%chosen-part choose)]) (if part (list part) '()))]
      [(null? (layout:parts popups)) (list (%root-of 'layout))]
      [else (list (%root-of 'layout) popups)])))

(define (%row datum)
  (let ([key (car datum)] [icon (cadr datum)] [label (caddr datum)])
    (if (eq? (car key) 'view)
        (ui:tree-leaf key label row-keymap icon)
        (ui:tree-open-branch key label row-keymap icon (map %row (cdddr datum))))))

(define (%rows row)
  (map %row (map %datum (if row (let ([part (%part (ui:tree-row-key row))]) (if part (layout:parts part) '())) (%tops)))))

(define-record-type %state
  (sealed #t)
  (fields (mutable datums) (mutable containers))
  (protocol (lambda (new) (lambda () (new #f '())))))

(define %states (make-weak-eq-hashtable))

(define (buffer? v) (and (eq-hashtable-contains? %states v) (buffers:live? v)))

(define buffer
  (case-lambda
    [() (buffer "Layout")]
    [(name)
     (unless (string? name)
       (assertion-violation 'layout-tree:buffer "not a string" name))
     (let* ([buffer-name (if (string=? name "Layout") " *Layout*" (string-append " *Layout: " name "*"))] [found (buffers:find buffer-name)])
       (if (buffer? found)
           found
           (let ([tree (ui:make-tree buffer-name %rows %draw-row %key-above)])
             (eq-hashtable-set! %states tree (make-%state))
             (modes:set-major-mode mode tree)
             (buffers:with-buffer tree (options:set-local! layout:view-title name buffers:revert-function refresh))
             tree)))]))

(define (windows) (layout-split:user-region))

(define (%live-trees) (filter buffers:live? (vector->list (hashtable-keys %states))))

(define (%views-of tree) (filter (lambda (v) (eq? (views:buffer v) tree)) (layout:views)))

;; An edit may change the first view of a container, or how deep that is,
;; and so its key, and may put it back whole, which leaves no anchor in
;; it. So a container is known again as the one of its kind that holds
;; most nearly the same views, and its row stays open or closed.
(define-record-type %container (sealed #t) (fields key kind views))

(define-record-type %match (sealed #t) (fields before after likeness))

(define (%view-ids part)
  (if (%view-atom? part) (list (document:node-attribute part 'view)) (apply append (map %view-ids (layout:parts part)))))

(define (%containers part)
  (if (%view-atom? part)
      '()
      (let ([inside (apply append (map %containers (layout:parts part)))])
        (if (layout:parent part)
            (cons (make-%container (%key part) (document:node-kind part) (%view-ids part)) inside)
            inside))))

(define (%match-containers before after)
  (let* ([views (%container-views after)] [shared (length (filter (lambda (id) (memv id views)) (%container-views before)))])
    (make-%match before after (/ shared (- (+ (length (%container-views before)) (length views)) shared)))))

(define (%same-key? m) (equal? (%container-key (%match-before m)) (%container-key (%match-after m))))

(define (%closer? a b)
  (or (> (%match-likeness a) (%match-likeness b))
      (and (= (%match-likeness a) (%match-likeness b)) (%same-key? a) (not (%same-key? b)))))

(define (%moved-keys before after)
  (define (matches c)
    (map (lambda (d) (%match-containers c d)) (filter (lambda (d) (eq? (%container-kind c) (%container-kind d))) after)))
  (let ([moved (make-hashtable equal-hash equal?)])
    (let take! ([ms (list-sort %closer? (remp (lambda (m) (= (%match-likeness m) 0)) (apply append (map matches before))))])
      (unless (null? ms)
        (let ([c (%match-before (car ms))] [d (%match-after (car ms))])
          (unless (%same-key? (car ms)) (hashtable-set! moved (%container-key c) (%container-key d)))
          (take! (remp (lambda (m) (or (eq? (%match-before m) c) (eq? (%match-after m) d))) (cdr ms))))))
    moved))

(define (%popup? part)
  (let ([above (layout:parent part)]) (if above (%popup? above) (%popups-root? part))))

(define (%update! tree)
  (let* ([s (eq-hashtable-ref %states tree #f)] [tops (buffers:with-buffer tree (%tops))] [datums (map %datum tops)])
    (unless (equal? datums (%state-datums s))
      (let* ([containers (apply append (map %containers tops))] [moved (%moved-keys (%state-containers s) containers)])
        (when (fx> (hashtable-size moved) 0)
          (ui:rekey-tree! tree (lambda (key) (hashtable-ref moved key #f))))
        (%state-containers-set! s containers))
      (%state-datums-set! s datums)
      (ui:set-tree-rows! tree #f (map %row datums)))))

(define (%reveal! tree-view v) (ui:reveal-tree-row! tree-view (cons 'view (views:id v))))

;; A locked part is its plugin's, as the prompts' is, so the user's
;; selection never lands there.
(define (%locked-view? v)
  (let ([atom (or (layout:view-node v) (layout:popup-node v))]) (and atom (layout:locked? atom))))

(define (%go! who tree-view stay?)
  (let ([row (and (buffer? (views:buffer tree-view)) (ui:tree-row-at tree-view))])
    (unless row (error who "Nothing at point"))
    (let* ([part (or (%part (ui:tree-row-key row)) (error who "The part is gone"))] [target (layout:part-view part)])
      (when (%locked-view? target) (error who "a locked part"))
      (layout:select! target)
      (when stay? (layout:select! tree-view)))))

(commands:define-command (show)
  "Shows the layout tree in a view, the one already showing it if any, else as layout:display-buffer chooses, selects that view and moves point to the row of the view selected before."
  (let* ([selected (layout:selected-view)] [tree (buffer)]
         [tree-view (or (layout:find-view tree) (layout:display-buffer tree layout:display-in-other-view))])
    (layout:select! tree-view)
    (%update! tree)
    (%reveal! tree-view selected)))

(commands:define-command (refresh [tree (buffers:current)])
  "Makes the rows of TREE again from the layout."
  (unless (buffer? tree) (error 'layout-tree:refresh "Not a layout tree"))
  (%state-datums-set! (eq-hashtable-ref %states tree #f) #f)
  (%update! tree))

(commands:define-command (go-to-part)
  "Selects the view of the row at point, or the view of its part used most recently, showing it if its container hides it."
  (%go! 'layout-tree:go-to-part (views:current) #f))

(commands:define-command (show-part)
  "Selects the row's view as layout-tree:go-to-part does, then selects the tree's view again."
  (%go! 'layout-tree:show-part (views:current) #t))

(commands:define-command (mouse-go-to-part [event (keys:command-event)])
  "Moves point to the row clicked and selects its view, as layout-tree:go-to-part does."
  (unless (keys:event? event)
    (assertion-violation 'layout-tree:mouse-go-to-part "not a mouse event" event))
  (let* ([posn (keys:event-end event)] [tree-view (views:posn-view posn)] [p (views:posn-point posn)])
    (unless (and tree-view p (buffer? (views:buffer tree-view)))
      (error 'layout-tree:mouse-go-to-part "Nothing at point"))
    (layout:select! tree-view)
    (views:set-point! tree-view p)
    (%go! 'layout-tree:mouse-go-to-part tree-view #f)))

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
(define (%selected-in-part-mode? part)
  (and (layout:part-mode?) (not (%popup? part)) (%same-part? part (layout:selected-part))))

(define (%draw-row row view label open?)
  (let* ([key (ui:tree-row-key row)] [type (car key)] [icon (ui:tree-row-value row)] [part (%part key)]
         [selected? (and (eq? type 'view) (eqv? (cdr key) (views:id (layout:selected-view))))])
    (list
      (haml (:div ([class (string-append "layout-tree-row" (if (and part (not (layout:shown? part))) " layout-tree-hidden" "")
                                         (if (and part (%selected-in-part-mode? part)) " layout-tree-part-selected" ""))]
                   [data-row (symbol->string type)]
                   [aria-current (and selected? "true")])
              (:span.layout-tree-icon ([aria-hidden "true"]) (if icon (icons:icon icon) ""))
              (:div.layout-tree-title label)
              (if part (%badges type part) (list))
              (if (and part (eq? type 'view))
                  (list (haml (:span.layout-tree-columns (%row-segments (views:find (cdr key))))))
                  (list)))))))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)])
    (for-each (lambda (tree) (when (pair? (%views-of tree)) (%update! tree))) (%live-trees)))
  (ended))

;; A prompt selects its own view and gives the selection back; the user
;; turned to nothing, and what they closed meanwhile stays closed.
(define %left-for-locked #f)

(define (%follow selected previous)
  (cond
    [(%locked-view? selected)
     (when (and previous (not (%locked-view? previous))) (set! %left-for-locked (views:id previous)))]
    [else
     (let ([back? (eqv? (views:id selected) %left-for-locked)])
       (set! %left-for-locked #f)
       (when (and (not back?) (layout:view-node selected) (not (buffer? (views:buffer selected))))
         (for-each
           (lambda (tree)
             (when (buffers:with-buffer tree (follow?))
               (for-each (lambda (tree-view) (%reveal! tree-view selected)) (%views-of tree))))
           (%live-trees))))]))

(tables:set! kinds layout:region describe-region)
(tables:set! kinds layout-split:container describe-split)
(tables:set! kinds layout-tabs:container describe-tabs)
(tables:set! kinds layout-float:container describe-float)
(tables:set! view-segments status-line:modified 10)
(tables:set! view-segments status-line:major-mode 20)
(keys:bind! keymap "RET" go-to-part)
(keys:bind! keymap "SPC" show-part)
(keys:bind! row-keymap "<mouse-1>" mouse-go-to-part)
(tables:set! commands:command-modes refresh (list mode))
(tables:set! commands:command-modes mouse-go-to-part '())
(hooks:add! layout:selection-changed %follow)
(tables:set! web:stylesheets 'layout-tree "layout-tree/layout-tree.css")
(advice-add! batch-ended %end-batch)

(tables:set! commands:command-modes show #t)
