#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document)
        (options) (layout-split-test parts) (layout-test drags))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define set-parts! layout-split-test/parts:set-parts!)
(define attributes-of layout-split-test/parts:attributes-of)
(define outline layout-split-test/parts:outline)

(define (fresh name) (views:make (named name)))

(define reply (lambda (question) 'null))

(define page (test-user:open-client (layout-test/drags:answering (lambda (question) (reply question)))))

(define (stack . parts) (apply layout-split:container '((direction . column) (headers . #t)) parts))

(define (row . parts) (apply layout-split:container '((direction . row)) parts))

(define (elements class)
  (test-user:settle)
  (test-user:elements (test-user:screen page) class))

(define (attribute e name) (test-user:element-attribute e name))

(define (title-of header) (test-user:element-text (car (test-user:elements header "split-header-title"))))

(define (titles) (map title-of (elements "split-header")))

(define (expanded) (map (lambda (e) (attribute e "aria-expanded")) (elements "split-header-button")))

(define (header title) (find (lambda (e) (equal? title (title-of e))) (elements "split-header")))

(define (click! title)
  (test-user:click-element! page (header title) "<mouse-1>"))

(define (flexes) (map (lambda (e) (attribute e "style")) (elements "split-child")))

(define weighted "--layout-split-flex:1.0 1 0")
(define header-alone "--layout-split-flex:none")

(define (name-of view) (buffers:name (views:buffer view)))

(define (shown) (map name-of (layout:views)))

(define (selected) (name-of (layout:selected-view)))

(define (split-of view) (layout:parent (layout:view-node view)))

(define (collapsed? view) (layout-split:collapsed? (layout:view-node view)))

(define (refusals-during thunk) (map (lambda (r) (list (car r) (cadr r))) (test-runner:shown-reports-during thunk)))

(define (show-stack! proc)
  (let ([user (fresh "user")] [a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (set-parts! (row (atom user) (stack (atom a '(weight . 1)) (atom b '(weight . 2)) (atom c '(size lines 5)))))
    (layout:select! user)
    (proc user a b c)))

(define (divider-before part)
  (let ([at (number->string (document:node-start (if (views:view? part) (layout:view-node part) part)))])
    (find (lambda (e) (equal? at (attribute e "data-at"))) (elements "split-divider"))))

(define (inert? e)
  (let* ([mark (attribute e "data-tuna-at")] [n (string-length "inert")])
    (exists (lambda (i) (and (<= (+ i n) (string-length mark)) (string=? "inert" (substring mark i (+ i n))))) (iota (string-length mark)))))

(define (without-views node)
  (cond
    [(not (pair? node)) node]
    [(and (pair? (cdr node)) (pair? (cadr node)) (eq? (caadr node) '\x40;))
     (if (attribute node "id") 'view (cons* (car node) (cadr node) (map without-views (cddr node))))]
    [else (map without-views node)]))

(test "a split without headers draws as it did, a part's collapsed attribute included"
  (let ([a (fresh "a")] [b (fresh "b")])
    (set-parts! (row (atom a '(collapsed . #t)) (atom b)))
    (layout:select! b)
    (check-equal? '("a" "b") (shown))
    (check-equal?
      '(tuna-split (\x40; (class "split row focus-path") (data-on:tuna-drag "@tunaReport({type: 'drag', ...evt.detail})"))
         (div (\x40; (class "split-child") (style "--layout-split-flex:1.0 1 0"))
           view
           (div (\x40; (class "split-divider") (role "separator") (aria-orientation "vertical") (aria-label "Resize") (data-finger-drags "") (data-at "4") (data-to "5")
                       (data-tuna-at "k1 clickable n4"))))
         (div (\x40; (class "split-child") (style "--layout-split-flex:1.0 1 0")) view))
      (without-views (car (elements "split"))))))

(test "a split with headers draws one above each part, a button named by the part's title that says it is expanded; a title that changes shows"
  (show-stack!
    (lambda (user a b c)
      (check-equal? '("a" "b" "c") (titles))
      (check-equal? '("true" "true" "true") (expanded))
      (check-equal? '(button button button) (map car (elements "split-header-button")))
      (check-equal? '("true" "true" "true")
                    (map (lambda (e) (attribute e "aria-hidden")) (elements "split-header-chevron")))
      (check-equal? (map (lambda (v) (number->string (document:node-start (layout:view-node v)))) (list a b c))
                    (map (lambda (e) (attribute e "data-at")) (elements "split-header")))
      (buffers:with-buffer (views:buffer b) (options:set-local! layout:view-title "Bees"))
      (check-equal? '("a" "Bees" "c") (titles))
      (buffers:with-buffer (views:buffer b) (options:unset-local! layout:view-title))
      (layout:set-part-attribute! (layout:view-node b) 'title "Second")
      (check-equal? '("a" "Second" "c") (titles)))))

(test "a click on a header collapses its part to it and leaves the selection; a second click gives back the weight or the size it had"
  (show-stack!
    (lambda (user a b c)
      (let ([before (flexes)])
        (check-equal? (list weighted weighted weighted "--layout-split-flex:2.0 1 0" "--layout-split-flex:0 0 5lh") before)
        (click! "b")
        (click! "c")
        (check-equal? (list weighted weighted weighted header-alone header-alone) (flexes))
        (check-equal? '("true" "false" "false") (expanded))
        (check-equal? '("a" "b" "c") (titles))
        (check-equal? '("user" "a") (shown))
        (check-equal? "user" (selected))
        (check-equal? '(#f #t #t) (map collapsed? (list a b c)))
        (click! "c")
        (click! "b")
        (check-equal? before (flexes))
        (check-equal? '(((weight . 1)) ((weight . 2)) ((size lines 5))) (map attributes-of (list a b c)))
        (check-equal? '("user" "a" "b" "c") (shown))))))

(test "with every part collapsed only the headers show, and the split keeps its room beside a divider that moves"
  (show-stack!
    (lambda (user a b c)
      (for-each click! '("a" "b" "c"))
      (check-equal? '("false" "false" "false") (expanded))
      (check-equal? '("user") (shown))
      (check-equal? (list weighted weighted header-alone header-alone header-alone) (flexes))
      (check-equal? #f (inert? (divider-before (split-of a)))))))

(test "C-x o passes a collapsed part, and collapsing the selected view's part selects the view of the region used last"
  (show-stack!
    (lambda (user a b c)
      (click! "b")
      (let ([order (map (lambda (k) (test-user:press! "C-x o") (selected)) '(1 2 3))])
        (check-equal? '("a" "c" "user") order))
      (layout:select! c)
      (layout:select! a)
      (layout-split:toggle-collapsed)
      (check-equal? #t (collapsed? a))
      (check-equal? "c" (selected)))))

(test "toggle-collapsed collapses the innermost part under a header around the selected view, and refuses where there is none"
  (let ([user (fresh "user")] [a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (set-parts! (row (atom user) (stack (row (atom a) (atom b)) (atom c))))
    (layout:select! b)
    (layout-split:toggle-collapsed)
    (check-equal? '("user" "c") (shown))
    (check-equal? #t (layout-split:collapsed? (split-of b)))
    (layout:select! user)
    (check-raises (test-runner:raised-with 'layout-split:toggle-collapsed "the selected view is under no header")
      (layout-split:toggle-collapsed))))

(test "a header refuses to hide the last view that is not locked, and a locked part"
  (let ([a (fresh "a")] [b (fresh "b")])
    (set-parts! (stack (atom a) (atom b)))
    (layout:select! a)
    (click! "b")
    (check-equal? '((layout-split:mouse-toggle-collapsed "the last view that is not locked"))
                  (refusals-during (lambda () (click! "a"))))
    (check-equal? '("a") (shown))
    (layout:set-part-attribute! (layout:view-node b) 'locked #t)
    (check-equal? '((layout-split:mouse-toggle-collapsed "a locked part")) (refusals-during (lambda () (click! "b"))))
    (check-equal? #t (collapsed? b))))

(test "selecting a view in a collapsed part expands the part, in nested stacks each one around it"
  (let ([user (fresh "user")] [a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (set-parts! (row (atom user)
                  (stack (layout-split:container '((direction . column) (headers . #t) (collapsed . #t))
                           (atom a '(collapsed . #t)) (atom b '(collapsed . #t)))
                         (atom c))))
    (layout:select! user)
    (check-equal? '("user" "c") (shown))
    (layout:select! a)
    (check-equal? '("user" "a" "c") (shown))
    (check-equal? "a" (selected))
    (layout-split:expand! b)
    (check-equal? '("user" "a" "b" "c") (shown))
    (check-equal? "a" (selected))
    (check-raises assertion-violation? (layout-split:expand! 'view))
    (check-raises assertion-violation? (layout-split:collapsed? 'part))))

(test "displaying a buffer whose view is in a collapsed part expands the part and shows it there, by each of the kind's actions"
  (for-each
    (lambda (action)
      (show-stack!
        (lambda (user a b c)
          (click! "b")
          (check (eq? b (layout:display-buffer (views:buffer b) action)))
          (check-equal? #f (collapsed? b))
          (check-equal? '("user" "a" "b" "c") (shown))
          (check-equal? "user" (selected)))))
    (list layout-split:display-pop-up layout-split:display-below layout-split:display-right)))

(test "a view in a collapsed part behind another tab is none a display reuses"
  (let ([user (fresh "user")] [a (fresh "a")] [b (fresh "b")])
    (set-parts! (row (atom user) (layout-tabs:container '() (atom a) (stack (atom b '(collapsed . #t)) (atom (fresh "c"))))))
    (layout:select! a)
    (layout:select! user)
    (check (not (eq? b (layout:display-buffer (views:buffer b) layout-split:display-pop-up))))
    (check-equal? #t (collapsed? b))))

(test "the part mode's moves onto a collapsed part expand it"
  (show-stack!
    (lambda (user a b c)
      (click! "b")
      (layout:select! a)
      (test-user:press! "C-x w w l")
      (check-equal? '("b" #f) (list (selected) (collapsed? b)))
      (check (layout:part-mode?))
      (test-user:press! "L RET")
      (check-equal? '("user" "a" "c" "b") (shown))
      (check-equal? '("a" "c" "b") (titles)))))

(define (change index old new) (list (cons "index" index) (cons "old" old) (cons "new" new)))

(test "a divider beside a collapsed part is fixed; one between two expanded parts moves, and a double click shares the space"
  (show-stack!
    (lambda (user a b c)
      (check-equal? '(#f #f) (map (lambda (v) (inert? (divider-before v))) (list b c)))
      (set! reply (lambda (question) (vector (change 0 200 100) (change 1 400 500))))
      (test-user:click-element! page (divider-before b) "<mouse-1>")
      (check-equal? '(((weight . 1/2)) ((weight . 5/2))) (map attributes-of (list a b)))
      (test-user:click-element! page (divider-before b) "<double-mouse-1>")
      (check-equal? '(((weight . 1)) ((weight . 1)) ((size lines 5))) (map attributes-of (list a b c)))
      (click! "b")
      (check-equal? '(#t #t) (map (lambda (v) (inert? (divider-before v))) (list b c)))
      (set! reply (lambda (question) (error 'reply "a fixed divider asked")))
      (test-user:click-element! page (divider-before b) "<mouse-1>")
      (check-equal? '(((weight . 1)) ((weight . 1) (collapsed . #t)) ((size lines 5))) (map attributes-of (list a b c))))))

(test "a part left alone when its siblings go is collapsed no more"
  (show-stack!
    (lambda (user a b c)
      (click! "b")
      (layout:delete-part! (layout:view-node a))
      (layout:delete-part! (layout:view-node c))
      (check-equal? '(layout:region (layout:region (row "user" "b"))) (outline))
      (check-equal? '() (attributes-of b))
      (check-equal? '("user" "b") (shown)))))

(test "C-x 1 in a stack shows the view alone, without its header, and again brings the headers and what was collapsed back"
  (show-stack!
    (lambda (user a b c)
      (click! "b")
      (layout:select! a)
      (test-user:press! "C-x 1")
      (check-equal? '("a") (shown))
      (check-equal? '() (titles))
      (test-user:press! "C-x 1")
      (check-equal? '("user" "a" "c") (shown))
      (check-equal? '("true" "false" "true") (expanded)))))

(test "C-x 2 in a stacked view adds a part with a header of its own"
  (show-stack!
    (lambda (user a b c)
      (layout:select! a)
      (test-user:press! "C-x 2")
      (check-equal? '("a" "a" "b" "c") (titles)))))

(test "window history brings a collapsed part back as it was"
  (show-stack!
    (lambda (user a b c)
      (test-user:settle)
      (click! "b")
      (test-user:press! "C-c <left>")
      (check-equal? '("user" "a" "b" "c") (shown))
      (test-user:press! "C-c <right>")
      (check-equal? '("user" "a" "c") (shown)))))

(test "a row with headers draws one above each part too, and a collapsed part takes its header's width"
  (let ([a (fresh "a")] [b (fresh "b")])
    (set-parts! (layout-split:container '((direction . row) (headers . #t)) (atom a) (atom b)))
    (layout:select! a)
    (click! "b")
    (check-equal? '("a" "b") (titles))
    (check-equal? (list weighted header-alone) (flexes))))
