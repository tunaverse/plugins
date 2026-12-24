#!tuna
(import (tuna) (test) (test-runner) (test-user) (sidebar) (layout) (layout-split) (layout-tabs) (buffers) (document) (views)
        (status-line) (keys) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(define user (layout:selected-view))
(views:set-buffer! user (buffers:make "*scratch*" ""))

(define (bar) (layout-tabs:side-tabs (layout:direction left) 50))

(define (collapsed?) (and (document:node-attribute (bar) 'collapsed #f) #t))

(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(define (selected) (buffers:name (views:buffer (layout:selected-view))))

(define (elements class)
  (test-user:settle)
  (test-user:elements (test-user:screen) class))

(define (header title)
  (find (lambda (e) (equal? title (test-user:element-text (car (test-user:elements e "split-header-title"))))) (elements "split-header")))

(define (icon title)
  (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (elements "layout-tabs-label")))

(define (click! element) (test-user:click-element! element))

(keys:bind! keys:global "C-c q" layout:quit-view)
(sidebar:add! "Explorer" 'files files outline)
(sidebar:add! "Notes" 'notebook notes)
(timers:sleep 0)

(define (reset!)
  (let ([b (bar)]) (when b (layout:delete-part! (layout:region-of b))))
  (sidebar:toggle)
  (sidebar:toggle)
  (layout:select! user))

(test "an item of two buffers is one tab, titled and pictured as registered, whose icon opens both, each under a header with its own title"
  (check-equal? '(("Explorer" files ("Files" "Symbols")) ("Notes" notebook ("Notes"))) (panels))
  (check-equal? '(#t "*scratch*") (list (collapsed?) (selected)))
  (click! (icon "Explorer"))
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown))
  (check-equal? '("true" "true") (map (lambda (e) (test-user:element-attribute e "aria-expanded")) (elements "split-header-button")))
  (check (and (header "Files") (header "Symbols")))
  (check-equal? 1 (length (elements "status-line")))
  (check-equal? '(#f #f) (map (lambda (b) (views:with-view (view b) (status-line:visible))) (list (files) (outline)))))

(test "the first view of a stack is twice as tall as each other when it is made"
  (check-equal? '(2 #f) (map (lambda (b) (sidebar-test/panels:attribute b 'weight)) (list (files) (outline)))))

(test "q in any view of an item collapses the sidebar and selects the user's view, and the panel comes back whole"
  (for-each
    (lambda (label b)
      (reset!)
      (click! (icon label))
      (layout:select! (view (b)))
      (test-user:press! "C-c q")
      (check-equal? '(#t "*scratch*") (list (collapsed?) (selected)))
      (click! (icon label))
      (check-equal? '(("Explorer" files ("Files" "Symbols")) ("Notes" notebook ("Notes"))) (panels)))
    '("Explorer" "Explorer" "Notes") (list files outline notes))
  (click! (icon "Explorer")))

(test "q elsewhere quits as before: in a user's window that shows an item's buffer, and in a tab of the sidebar that is no item's"
  (reset!)
  (views:set-buffer! user (notes))
  (test-user:press! "C-c q")
  (check-equal? "*scratch*" (selected))
  (let ([other ((layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 40) '((unsplittable . #t) (dedicated . #t))) (buffers:make "*other*" "other\n"))])
    (layout:select! other)
    (test-user:press! "C-c q")
    (check-equal? '(2 #f) (list (length (panels)) (layout:find-view (buffers:find "*other*")))))
  (reset!)
  (click! (icon "Explorer")))

(test "an item of one buffer has no header, and its tab is its view"
  (click! (icon "Notes"))
  (check-equal? '(" *Notes*" "*scratch*") (shown))
  (check-equal? '() (elements "split-header"))
  (check (document:atom? (cadr (sidebar-test/panels:tabs)))))

(test "C-x o in a stack goes to its other view, then to the user's windows, and collapsing it goes to the other"
  (click! (icon "Explorer"))
  (layout:select! (view (files)))
  (test-user:press! "C-x o")
  (check-equal? " *Symbols*" (selected))
  (layout-split:toggle-collapsed)
  (check-equal? " *Files*" (selected))
  (test-user:press! "C-x o")
  (check-equal? "*scratch*" (selected)))

(test "with every view of a panel collapsed the panel stays open, its headers in it"
  (reset!)
  (click! (icon "Explorer"))
  (click! (header "Files"))
  (click! (header "Symbols"))
  (check-equal? '("*scratch*") (shown))
  (check-equal? '(#f "*scratch*") (list (collapsed?) (selected)))
  (check-equal? '(1 2) (list (length (elements "tabs-panel")) (length (elements "split-header"))))
  (sidebar:focus)
  (check-equal? '(" *Symbols*" "*scratch*") (shown))
  (check-equal? " *Symbols*" (selected)))

(test "closing the panel and opening it again by its icon or sidebar:focus keeps a view the user collapsed collapsed"
  (reset!)
  (layout:select! (view (files)))
  (click! (header "Files"))
  (layout:select! user)
  (click! (icon "Explorer"))
  (check-equal? #t (collapsed?))
  (click! (icon "Explorer"))
  (check-equal? '(#f " *Symbols*") (list (collapsed?) (selected)))
  (check-equal? '("Explorer" files (("Files") "Symbols")) (car (panels)))
  (layout:select! user)
  (sidebar:toggle)
  (sidebar:focus)
  (check-equal? '(#f " *Symbols*") (list (collapsed?) (selected)))
  (check-equal? '("Explorer" files (("Files") "Symbols")) (car (panels))))

(test "showing either buffer from the user's window opens the panel and expands its view, and leaves a view of it elsewhere alone"
  (for-each
    (lambda (buffer)
      (reset!)
      (views:set-buffer! user (buffer))
      (let ([other (layout-split:split-view! user (layout-split:direction row) (buffers:find "*scratch*"))])
        (layout:select! (view (buffer)))
        (layout-split:toggle-collapsed)
        (layout:select! other)
        (sidebar:toggle)
        (check-equal? #t (collapsed?))
        (layout:select! (layout:display-buffer (buffer)))
        (check (eq? (view (buffer)) (layout:selected-view)))
        (check-equal? #f (collapsed?))
        (check-equal? '("Explorer" files ("Files" "Symbols")) (car (panels)))
        (check (eq? (buffer) (views:buffer user)))
        (check-equal? #t (views:with-view user (status-line:visible)))
        (views:set-buffer! user (buffers:find "*scratch*"))
        (layout:delete-part! (layout:view-node other))))
    (list files outline)))

(test "a display that selects nothing expands the view in an open panel"
  (reset!)
  (layout:select! (view (files)))
  (layout:select! user)
  (click! (header "Symbols"))
  (check (eq? (view (outline)) (layout:display-buffer (outline))))
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown))
  (check-equal? "*scratch*" (selected)))

(test "closing one view leaves the panel its title and icon; showing the closed one brings it back at its place, the other as it was"
  (reset!)
  (layout:select! (view (files)))
  (test-user:press! "C-x 0")
  (check-equal? '("Explorer" files ("Symbols")) (car (panels)))
  (check-equal? " *Symbols*" (selected))
  (check-equal? '() (elements "split-header"))
  (layout:select! (layout:display-buffer (files)))
  (check-equal? '("Explorer" files ("Files" "Symbols")) (car (panels)))
  (check-equal? #f (views:with-view (view (files)) (status-line:visible))))

(test "closing the whole panel and showing one of its buffers brings back both"
  (reset!)
  (layout:select! (view (files)))
  (test-user:press! "C-x t 0")
  (check-equal? '(("Notes" notebook ("Notes"))) (panels))
  (layout:select! (layout:display-buffer (outline)))
  (check-equal? '(("Notes" notebook ("Notes")) ("Explorer" files ("Files" "Symbols"))) (panels))
  (check-equal? " *Symbols*" (selected)))

(test "C-x 1 in a stacked view fills the panel with it and keeps the strip"
  (reset!)
  (layout:select! (view (files)))
  (test-user:press! "C-x 1")
  (check-equal? '(" *Files*" "*scratch*") (shown))
  (check (icon "Notes"))
  (test-user:press! "C-x 1")
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown)))

(test "add! raises for a title, an icon or a procedure of the wrong kind, for none, and for a buffer registered before, and registers nothing"
  (check-raises (test-runner:raised-with 'sidebar:add! "not a string") (sidebar:add! files "Files" 'files))
  (check-raises (test-runner:raised-with 'sidebar:add! "not a symbol") (sidebar:add! "Files" "files" files))
  (check-raises (test-runner:raised-with 'sidebar:add! "no procedure that returns a buffer") (sidebar:add! "Files" 'files))
  (check-raises (test-runner:raised-with 'sidebar:add! "a section that is neither a procedure, a list of procedures nor sidebar:collapsed") (sidebar:add! "Files" 'files (lambda () (buffers:make "x" "")) (notes)))
  (check-raises (test-runner:raised-with 'sidebar:add! "not a procedure that returns a buffer") (sidebar:add! "Files" 'files (lambda () 'x)))
  (check-raises (test-runner:raised-with 'sidebar:add! "already in the sidebar") (sidebar:add! "More" 'files (lambda () (outline))))
  (let ([twice (buffers:make "twice" "")])
    (check-raises (test-runner:raised-with 'sidebar:add! "already in the sidebar") (sidebar:add! "Twice" 'files (lambda () twice) (lambda () twice)))
    (timers:sleep 0)
    (check-equal? '("Explorer" "Notes") (sort string<? (map car (panels))))))
