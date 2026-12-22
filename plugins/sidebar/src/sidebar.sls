#!tuna
(import (layout) (layout-split) (layout-tabs) (status-line) (views) (buffers) (document) (commands) (keys) (options) (tables))

(options:define-option side (layout:direction left)
  (lambda (v) (and (symbol? v) (enum-set-member? v (enum-set-universe (layout:directions)))))
  "The side of the screen the sidebar is made at, a layout:direction.")

(options:define-option size '(columns 40) layout-tabs:side-size?
  "The sidebar's width or height when it is made, strip and panel together: (columns n), (lines n) or an exact fraction in (0, 1].")

(define %depth 50)

(define-record-type (%item %make-item %item?)
  (sealed #t)
  (fields title icon buffer-procedures))

(define %items '())

(define (%buffers item) (map (lambda (buffer) (buffer)) (%item-buffer-procedures item)))

(define %fixed '((unsplittable . #t) (dedicated . #t)))

(define (%tabs)
  (let ([bar (layout-tabs:side-tabs (side) %depth)])
    (if bar (layout-tabs:tabs bar) '())))

(define (%views-in part)
  (if (document:atom? part) (list (layout:part-view part)) (apply append (map %views-in (layout:parts part)))))

(define (%view-in parts b) (find (lambda (v) (eq? (views:buffer v) b)) (apply append (map %views-in parts))))

(define (%datum part)
  (car (document:datums (document:slice (buffers:document layout:buffer) (document:node-start part) (document:node-end part)))))

(define (%without datum keys)
  (let ([kept (lambda (attributes) (remp (lambda (a) (memq (car a) keys)) attributes))])
    (if (vector? datum)
        (vector (vector-ref datum 0) (kept (vector-ref datum 1)))
        (cons* (car datum) (kept (cadr datum)) (cddr datum)))))

;; A stack's tab is a region of its own, which keeps the item's title and
;; icon when the user closes all but one of its views and the split goes.
;; It names the buffers it was made for, so a view the user moved into
;; the stack is told from one whose buffer the item no longer has.
(define (%stacked-names tab) (document:node-attribute tab 'buffers '()))

(define (%stack-split tab)
  (let ([part (and (pair? (%stacked-names tab)) (car (layout:parts tab)))])
    (and part (not (document:atom? part)) (document:node-attribute part 'headers #f) part)))

(define (%stack-datums tab)
  (cond
    [(%stack-split tab) => (lambda (split) (map %datum (layout:parts split)))]
    [(pair? (%stacked-names tab)) (map %datum (layout:parts tab))]
    [else (list (%without (%datum tab) '(title icon)))]))

(define (%names item) (map buffers:name (%buffers item)))

(define (%claim item tab)
  (let* ([names (%names item)] [stacked (%stacked-names tab)] [shared (filter (lambda (name) (member name names)) stacked)])
    (cond
      [(null? shared) 0]
      [(equal? (document:node-attribute tab 'title #f) (%item-title item)) (+ (length stacked) 1)]
      [else (length shared)])))

;; The configuration may have moved a stack's buffers to several items.
;; The one of the stack's title keeps it, else the one with the most of
;; its buffers, so the views that stay keep their sizes whatever the
;; order the items are registered in.
(define (%owner tab)
  (let loop ([items %items] [owner #f] [most 0])
    (if (null? items)
        owner
        (let ([claim (%claim (car items) tab)])
          (if (> claim most) (loop (cdr items) (car items) claim) (loop (cdr items) owner most))))))

(define (%home item)
  (let ([tabs (%tabs)] [bs (%buffers item)])
    (or (find (lambda (tab) (eq? (%owner tab) item)) tabs)
        (find (lambda (tab) (and (null? (%stacked-names tab)) (exists (lambda (b) (%view-in (list tab) b)) bs))) tabs))))

;; A tab titled for itself is an item of one buffer, as the configuration
;; had it before; one the user moved out of a stack has no title.
(define (%remove-old-tabs! item)
  (for-each
    (lambda (b)
      (let ([tab (find (lambda (tab) (and (document:atom? tab) (document:node-attribute tab 'title #f) (%view-in (list tab) b))) (%tabs))]
            [home (%home item)])
        (when (and tab (not (fx= (document:node-start tab) (document:node-start home))))
          (layout:delete-part! tab))))
    (%buffers item)))

(define (%part-name datum) (and (vector? datum) (cdr (assq 'buffer (vector-ref datum 1)))))

(define (%insert parts datum before)
  (let ([kept (memp (lambda (p) (member (%part-name p) before)) (reverse parts))])
    (if kept
        (append (reverse kept) (list datum) (list-tail parts (length kept)))
        (cons datum parts))))

(define (%new-view-datum b) (views:view (list (cons 'view (views:id (views:make b))) (cons 'buffer (buffers:name b)))))

(define (%with-missing parts bs missing)
  (let loop ([bs bs] [before '()] [parts parts])
    (if (null? bs)
        parts
        (loop (cdr bs) (cons (buffers:name (car bs)) before)
              (if (memq (car bs) missing) (%insert parts (%new-view-datum (car bs)) before) parts)))))

(define (%gone-names item tab)
  (let ([names (%names item)])
    (remp (lambda (name) (member name names)) (%stacked-names tab))))

(define (%stack! item home missing)
  (let* ([bs (%buffers item)] [split (%stack-split home)] [gone (%gone-names item home)]
         [kept (remp (lambda (d) (member (%part-name d) gone)) (%stack-datums home))]
         [parts (%with-missing kept bs missing)])
    (if (null? parts)
        (layout:delete-part! home)
        (buffers:replace! layout:buffer (document:node-start home) (document:node-end home)
          (layout:region (cons* (cons 'title (%item-title item)) (cons 'icon (%item-icon item)) (cons 'buffers (%names item)) %fixed)
            (cond
              [(null? (cdr parts)) (%without (car parts) '(weight size collapsed))]
              [split (apply layout-split:container (cadr (%datum split)) parts)]
              [else (apply layout-split:container '((direction . column) (headers . #t)) (%with-taller-first parts))]))))))

(define (%with-taller-first parts)
  (let ([first (%without (car parts) '(weight))])
    (cons (if (vector? first)
              (vector (vector-ref first 0) (cons '(weight . 2) (vector-ref first 1)))
              (cons* (car first) (cons '(weight . 2) (cadr first)) (cddr first)))
          (cdr parts))))

(define (%display b)
  ((layout-tabs:display-in-side-tabs (side) %depth (size) %fixed
     `((strip . ,(side)) (labels . ,(layout-tabs:labels icon)) (collapsible . #t) (collapsed . #t)))
   b))

;; The user may have wrapped the sidebar's tabs in another part, where
;; they are found no more and the display makes no tab.
(define (%add-tab! item b)
  (let* ([before (length (%tabs))] [view (%display b)])
    (when (> (length (%tabs)) before)
      (layout:set-part-attribute! (layout:view-node view) 'title (%item-title item))
      (layout:set-part-attribute! (layout:view-node view) 'icon (%item-icon item)))))

(define (%missing bs) (remp (lambda (b) (%view-in (%tabs) b)) bs))

(define (%place! item wanted)
  (when (pair? (cdr (%item-buffer-procedures item)))
    (%remove-old-tabs! item))
  (let ([missing (%missing wanted)])
    (unless (or (null? missing) (%home item))
      (%add-tab! item (car missing))))
  (let ([home (%home item)] [missing (%missing wanted)])
    (when (and home (pair? missing))
      (%stack! item home missing))))

;; A view its item lost would count as there for the item that has its
;; buffer, so every stack lets go of such views before an item is placed.
(define (%drop-lost-views!)
  (for-each
    (lambda (item)
      (let ([home (%home item)])
        (when (and home (pair? (%gone-names item home)))
          (%stack! item home '()))))
    %items))

;; views saves only its own options with a view, so the status line is
;; hidden again at every show, a restart's included.
(define (%item-view b)
  (let ([view (%display b)])
    (views:set-option! view status-line:visible #f)
    view))

(define (%show item b)
  (%place! item (if (%home item) (list b) (%buffers item)))
  (let ([view (%item-view b)])
    (layout:bring-forward! view)
    view))

(define (%show-all item)
  (%place! item (%buffers item))
  (for-each %item-view (%buffers item)))

(define (%make-missing-sidebar!)
  (unless (layout-tabs:side-tabs (side) %depth)
    (for-each %show-all %items)))

(define (add! title icon . buffers)
  (unless (string? title)
    (assertion-violation 'sidebar:add! "not a string" title))
  (unless (symbol? icon)
    (assertion-violation 'sidebar:add! "not a symbol" icon))
  (when (null? buffers)
    (assertion-violation 'sidebar:add! "no procedure that returns a buffer" title))
  (for-each
    (lambda (buffer)
      (unless (procedure? buffer)
        (assertion-violation 'sidebar:add! "not a procedure" buffer)))
    buffers)
  (let ([item (%make-item title icon buffers)])
    (fold-left
      (lambda (registered buffer)
        (let ([b (buffer)])
          (unless (buffers:buffer? b)
            (assertion-violation 'sidebar:add! "not a procedure that returns a buffer" buffer))
          (when (memq b registered)
            (error 'sidebar:add! "already in the sidebar" (buffers:name b)))
          (cons b registered)))
      (apply append (map %buffers %items)) buffers)
    (tables:set! layout:display-rules (lambda (v) (and (memq v (%buffers item)) #t)) (lambda (v) (%show item v)))
    ;; The configuration's options reach a module after its body has run,
    ;; so the tab is placed in a task, which runs after them.
    (spawn-task (lambda (restore) (%drop-lost-views!) (%show-all item)))
    (set! %items (append %items (list item)))))

(commands:define-command (toggle)
  "Collapses the sidebar to its strip, or expands it, making it first with every item when it is not there."
  (%make-missing-sidebar!)
  (layout-tabs:toggle-side! (side) %depth))

(define (%item-shown-in? view)
  (and (exists (lambda (tab) (memq view (%views-in tab))) (%tabs))
       (exists (lambda (item) (memq (views:buffer view) (%buffers item))) %items)))

;; A view quit in a dedicated region goes, and an item's would stay away
;; until the next start.
(define (%quit-by-collapsing quit)
  (let ([view (layout:selected-view)])
    (if (%item-shown-in? view)
        (layout-tabs:toggle-side! (side) %depth)
        (quit))))

(commands:define-command (focus)
  "Selects the sidebar's open panel, expanding the sidebar, or, from inside it, the view selected before; makes the sidebar first with every item when it is not there."
  (%make-missing-sidebar!)
  (layout-tabs:focus-side! (side) %depth))

(advice-add! layout:quit-view %quit-by-collapsing)
(keys:bind! keys:global "C-x w s" toggle)
