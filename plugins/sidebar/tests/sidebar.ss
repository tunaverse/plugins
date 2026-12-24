#!tuna
(import (tuna) (test) (test-runner) (test-user) (sidebar) (layout) (layout-split) (layout-tabs) (layout-tree)
        (buffers) (document) (views) (keys) (modes) (options) (status-line) (timers) (codicons))

(buffers:make "*scratch*" "")

(define left (layout:direction left))

(define tree (layout-tree:buffer))

(define notes (lambda () (or (buffers:find " *Notes*") (buffers:make " *Notes*" "notes\n"))))

(define (sidebar) (layout-tabs:side-tabs left 50))

(define (collapsed?) (and (document:node-attribute (sidebar) 'collapsed #f) #t))

(define (tab-names) (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs (sidebar))))

(define (selected) (buffers:name (views:buffer (layout:selected-view))))

(define (attributes-of node keys) (map (lambda (k) (document:node-attribute node k #f)) keys))

(define (label title)
  (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label")))
        (test-user:elements (test-user:screen) "layout-tabs-label")))

(define (click! title)
  (test-user:settle)
  (test-user:click-element! (label title))
  (test-user:settle))

(sidebar:add! "Layout" 'layout layout-tree:buffer)

(keys:bind! keys:global "C-c s f" sidebar:focus)

;; A tab is placed in a task the registration spawns, which runs once
;; this file's task pauses.
(timers:sleep 0)

(test "a fresh start shows the sidebar at the left, 40 columns wide, collapsed to its strip, with the registered item's icon"
  (check-equal? '(" *Layout*") (tab-names))
  (check-equal? (list 50 '(columns 40) #t #t)
                (attributes-of (layout:region-of (layout:find-view tree)) '(depth size unsplittable dedicated)))
  (check-equal? '(left icon #t #t) (attributes-of (sidebar) '(strip labels collapsible collapsed)))
  (check-equal? '("Layout" layout) (attributes-of (layout:view-node (layout:find-view tree)) '(title icon)))
  (check-equal? "*scratch*" (selected))
  (test-user:settle)
  (let ([sxml (test-user:screen)])
    (check-equal? '(("layout" "Layout" "false"))
                  (map (lambda (e) (list (test-user:element-attribute (car (test-user:elements-with e "data-icon")) "data-icon")
                                         (test-user:element-attribute e "aria-label")
                                         (test-user:element-attribute e "aria-selected")))
                       (test-user:elements sxml "layout-tabs-label")))
    (check-equal? '() (test-user:elements sxml "tabs-panel"))))

(test "a click on an item's icon opens its panel, and a second click collapses the sidebar"
  (click! "Layout")
  (check-equal? '(" *Layout*" #f) (list (selected) (collapsed?)))
  (check-equal? 1 (length (test-user:elements (test-user:screen) "tabs-panel")))
  (click! "Layout")
  (check-equal? '("*scratch*" #t) (list (selected) (collapsed?))))

(test "an item's panel shows no status line, though its buffer's views elsewhere do"
  (click! "Layout")
  (check-equal? #f (views:with-view (layout:find-view tree) (status-line:visible)))
  (check-equal? '() (test-user:elements (car (test-user:elements (test-user:screen) "tabs-panel")) "status-line"))
  (check-equal? #t (buffers:with-buffer tree (status-line:visible)))
  (click! "Layout"))

(test "an item added later goes after the others, titled and pictured as registered, and its tab is collapsed with them"
  (check-equal? (void) (sidebar:add! "Notes" 'notebook notes))
  (timers:sleep 0)
  (check-equal? '(" *Layout*" " *Notes*") (tab-names))
  (check-equal? '("Notes" notebook) (attributes-of (layout:view-node (layout:find-view (notes))) '(title icon)))
  (check (collapsed?))
  (check-equal? "*scratch*" (selected)))

(test "a change of the item's major mode keeps its tab's title and icon"
  (modes:set-major-mode modes:special (notes))
  (test-user:settle)
  (check-equal? "Notes" (layout:part-title (layout:view-node (layout:find-view (notes)))))
  (check (label "Notes")))

(test "an item whose buffer a view outside the sidebar shows gets a tab all the same, titled and pictured, and that view stays as it was"
  (let ([todo (buffers:make " *Todo*" "todo\n")] [scratch (layout:find-view (buffers:find "*scratch*"))])
    (layout:select! scratch)
    (let ([elsewhere (layout:display-buffer todo)])
      (sidebar:add! "Todo" 'file (lambda () todo))
      (timers:sleep 0)
      (check-equal? '(" *Layout*" " *Notes*" " *Todo*") (tab-names))
      (let ([tab (car (reverse (layout-tabs:tabs (sidebar))))])
        (check-equal? '("Todo" file) (attributes-of tab '(title icon)))
        (check (not (eq? elsewhere (layout:part-view tab))))
        (layout:delete-part! tab))
      (check-equal? (list todo #f #f #t)
                    (cons (views:buffer elsewhere)
                          (append (attributes-of (layout:view-node elsewhere) '(title icon))
                                  (list (views:with-view elsewhere (status-line:visible))))))
      (layout:delete-part! (layout:view-node elsewhere)))
    (layout:select! scratch)))

(test "layout-tree:show lands in the tree's tab, expanding the sidebar"
  (layout-tree:show)
  (check-equal? '(" *Layout*" #f) (list (selected) (collapsed?)))
  (check-equal? '(" *Layout*" " *Notes*") (tab-names)))

(test "an item's tab the user closed comes back at its place in the sidebar when its buffer is shown"
  (layout:select! (layout:find-view tree))
  (test-user:press! "C-x t 0")
  (check-equal? '(" *Notes*") (tab-names))
  (layout-tree:show)
  (check-equal? '(" *Notes*" " *Layout*") (tab-names))
  (check-equal? '("Layout" layout) (attributes-of (layout:view-node (layout:find-view tree)) '(title icon)))
  (check-equal? " *Layout*" (selected)))

(test "C-x w s, sidebar:toggle, collapses the sidebar and expands it, and sidebar:focus moves to its open panel and back"
  (layout:select! (layout:find-view (buffers:find "*scratch*")))
  (test-user:press! "C-x w s")
  (check (collapsed?))
  (test-user:press! "C-x w s")
  (check (not (collapsed?)))
  (test-user:press! "C-x w s")
  (test-user:press! "C-c s f")
  (check-equal? '(" *Layout*" #f) (list (selected) (collapsed?)))
  (test-user:press! "C-c s f")
  (check-equal? "*scratch*" (selected)))

(define (right-bar) (layout-tabs:side-tabs (layout:direction right) 50))

(define (right-bar-names) (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs (right-bar))))

(test "toggle and focus follow sidebar:side, and with no sidebar there make it first, with every item in the order registered"
  (options:set! sidebar:side (layout:direction right))
  (test-user:press! "C-x w s")
  (check-equal? '(" *Layout*" " *Notes*" " *Todo*") (right-bar-names))
  (check-equal? '(#f "*scratch*") (list (document:node-attribute (right-bar) 'collapsed #f) (selected)))
  (check-equal? '(("Layout" layout) ("Notes" notebook) ("Todo" file))
                (map (lambda (c) (attributes-of c '(title icon))) (layout-tabs:tabs (right-bar))))
  (layout:delete-part! (layout:region-of (right-bar)))
  (test-user:press! "C-c s f")
  (check-equal? '(" *Layout*" " *Notes*" " *Todo*") (right-bar-names))
  (check-equal? '(#f " *Layout*") (list (document:node-attribute (right-bar) 'collapsed #f) (selected)))
  (layout:delete-part! (layout:region-of (right-bar)))
  (options:set! sidebar:side left)
  (check-equal? '(" *Notes*" " *Layout*") (tab-names))
  (layout:select! (layout:find-view (buffers:find "*scratch*"))))

(test "a second add! of one buffer raises, and add! and the options check their arguments"
  (check-raises (test-runner:raised-with 'sidebar:add! "already in the sidebar") (sidebar:add! "Tree" 'layout layout-tree:buffer))
  (check-raises (test-runner:raised-with 'sidebar:add! "already in the sidebar") (sidebar:add! "Notes" 'notebook (lambda () (notes))))
  (check-raises (test-runner:raised-with 'sidebar:add! "a section that is neither a procedure, a list of procedures nor sidebar:collapsed")
    (sidebar:add! "Notes" 'notebook (notes)))
  (check-raises (test-runner:raised-with 'sidebar:add! "not a string") (sidebar:add! 'notes 'notebook notes))
  (check-raises (test-runner:raised-with 'sidebar:add! "not a symbol") (sidebar:add! "Notes" "notebook" notes))
  (check-raises (test-runner:raised-with 'sidebar:add! "not a procedure that returns a buffer") (sidebar:add! "None" 'file (lambda () #f)))
  (check-raises assertion-violation? (options:set! sidebar:side 'west))
  (check-raises assertion-violation? (options:set! sidebar:size 'content))
  (check-equal? '(" *Notes*" " *Layout*") (tab-names)))
