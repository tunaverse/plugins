#!tuna
(import (tuna) (test) (test-runner) (test-user) (sidebar) (layout) (layout-split) (layout-tabs) (buffers) (document) (views) (timers)
        (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define sections sidebar-test/panels:sections)
(define view sidebar-test/panels:view)
(define attribute sidebar-test/panels:attribute)

(define (panel name) (lambda () (or (buffers:find name) (buffers:make name "text\n"))))
(define box (panel "box"))
(define graph (panel "graph"))
(define lone (panel "lone"))

(define first-box (panel "first-box"))
(define first-list (panel "first-list"))
(define after (panel "after"))
(define first-lone (panel "first-lone"))
(define last-box (panel "last-box"))
(define last-list (panel "last-list"))

(define user (layout:selected-view))
(views:set-buffer! user (buffers:make "*scratch*" ""))

(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(define (sizes . buffers) (map (lambda (b) (list (attribute (b) 'size) (attribute (b) 'weight))) buffers))

(sidebar:add! "Changes" 'source-control (list box files) (sidebar:collapsed graph))
(sidebar:add! "Together" 'files (list outline notes))
(sidebar:add! "Alone" 'file (sidebar:collapsed lone))
(sidebar:add! "List first" 'files (sidebar:collapsed (list first-box first-list)) after)
(sidebar:add! "View first" 'files (sidebar:collapsed first-lone) (list last-box last-list))
(timers:sleep 0)

(test "a list is one section, whose views but the last are as tall as their text, a collapsed section starts closed, and the first view that shares the panel's height starts twice as tall"
  (check-equal? '(("box" "Files") (collapsed "graph")) (sections "Changes"))
  (check-equal? '((content #f) (#f 2) (#f #f)) (sizes box files graph))
  (layout:select! (view (files)))
  (check-equal? '("box" " *Files*" "*scratch*") (shown)))

(test "a collapsed section that comes first starts closed too, of one view or of a list"
  (check-equal? '((collapsed "first-box" "first-list") ("after")) (sections "List first"))
  (check-equal? '((collapsed "first-lone") ("last-box" "last-list")) (sections "View first")))

(test "an item of one list has the list's header, and one collapsed view alone, which has none, is open"
  (check-equal? '(("Symbols" "Notes")) (sections "Together"))
  (layout:select! (view (notes)))
  (test-user:settle)
  (check-equal? '(" *Symbols*" " *Notes*" "*scratch*") (shown))
  (check-equal? 1 (length (test-user:elements (test-user:screen) "split-header")))
  (layout:select! (view (lone)))
  (test-user:settle)
  (check-equal? '("lone" "*scratch*") (shown))
  (check-equal? '() (test-user:elements (test-user:screen) "split-header")))

(test "showing a buffer of a collapsed section by any command opens the section, and selects nothing"
  (layout:select! (view (files)))
  (layout-split:toggle-collapsed)
  (check-equal? '((collapsed "box" "Files") (collapsed "graph")) (sections "Changes"))
  (layout:select! user)
  (layout:display-buffer (files))
  (check-equal? '(("box" "Files") (collapsed "graph")) (sections "Changes"))
  (layout:display-buffer (graph))
  (check-equal? '(("box" "Files") ("graph")) (sections "Changes"))
  (check (eq? user (layout:selected-view))))

(test "a view of a section closed with C-x 0 comes back into it when it is shown"
  (layout:select! (view (box)))
  (test-user:press! "C-x 0")
  (check-equal? '(("Files") ("graph")) (sections "Changes"))
  (layout:display-buffer (box))
  (check-equal? '(("box" "Files") ("graph")) (sections "Changes"))
  (check-equal? '((content #f) (#f 2)) (sizes box files))
  (layout:select! (view (files)))
  (test-user:press! "C-x 0")
  (layout:display-buffer (files))
  (check-equal? '(("box" "Files") ("graph")) (sections "Changes")))

(test "the first view of a section closed under a collapsed one leaves the rest of its section open"
  (layout:select! (view (last-box)))
  (test-user:press! "C-x 0")
  (check-equal? '((collapsed "first-lone") ("last-list")) (sections "View first"))
  (layout:display-buffer (last-box))
  (check-equal? '((collapsed "first-lone") ("last-box" "last-list")) (sections "View first")))

(test "errors name what is wrong with a section, and register nothing"
  (define (raises message . sections)
    (check-raises (test-runner:raised-with 'sidebar:add! message) (apply sidebar:add! "More" 'files sections)))
  (raises "a section that is neither a procedure, a list of procedures nor sidebar:collapsed" (lone))
  (raises "a section without a buffer" '())
  (raises "a section's list holds what is not a procedure" (list (panel "more") (sidebar:collapsed graph)))
  (raises "already in the sidebar" (list (panel "more") graph))
  (raises "not a procedure that returns a buffer" (list (panel "more") (lambda () "graph")))
  (check-raises (test-runner:raised-with 'sidebar:collapsed "a section without a buffer") (sidebar:collapsed '()))
  (timers:sleep 0)
  (check-equal? '("Alone" "Changes" "List first" "Together" "View first") (sort string<? (map car (panels)))))
