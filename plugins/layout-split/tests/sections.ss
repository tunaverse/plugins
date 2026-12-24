#!tuna
(import (tuna) (test) (test-runner) (test-user) (haml) (commands) (options) (keys) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (ui)
        (layout-split-test parts))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define set-parts! layout-split-test/parts:set-parts!)

(define (fresh name) (views:make (named name)))

(define (stack . parts) (apply layout-split:container '((direction . column) (headers . #t)) parts))

(define (row . parts) (apply layout-split:container '((direction . row)) parts))

(define (elements class)
  (test-user:settle)
  (test-user:elements (test-user:screen) class))

(define (attribute e name) (test-user:element-attribute e name))

(define (child e class) (let ([found (test-user:elements e class)]) (and (pair? found) (car found))))

(define (title-of header) (test-user:element-text (child header "split-header-title")))

(define (titles) (map title-of (elements "split-header")))

(define (header title) (find (lambda (e) (equal? title (title-of e))) (elements "split-header")))

(define (click! title) (test-user:click-element! (child (header title) "split-header-button")))

(define (click-action! title action)
  (test-user:click-element! (find (lambda (e) (equal? action (attribute e "aria-label"))) (test-user:elements (header title) "ui-action"))))

(define (name-of view) (buffers:name (views:buffer view)))

(define (shown) (map name-of (layout:views)))

(define (selected) (name-of (layout:selected-view)))

(define (collapsed? view) (layout-split:collapsed? (layout:view-node view)))

(define (set-in! view option value) (buffers:with-buffer (views:buffer view) (options:set-local! option value)))

(define (unset-in! view option) (buffers:with-buffer (views:buffer view) (options:unset-local! option)))

(define ran '())

(commands:define-command (fetch/now!?) "Notes the view it runs in." (set! ran (cons (name-of (views:current)) ran)))

(commands:define-command (push) "Notes that it ran." (set! ran (cons 'push ran)))

(ui:define-action fetch-action (title "Fetch") (icon 'sync "f") (command fetch/now!?))

(ui:define-action push-action (title "Push") (icon 'cloud-upload "p") (command push))

(keys:bind! keys:global "C-c f" fetch/now!?)

(define (show! proc)
  (let ([user (fresh "user")] [box (fresh "box")] [changes (fresh "changes")] [graph (fresh "graph")])
    (set-parts! (row (atom user) (stack (atom box '(size . content)) (atom changes '(header . #f)) (atom graph))))
    (layout:select! user)
    (proc user box changes graph)))

(define (without-marks e)
  (cond
    [(not (pair? e)) e]
    [(eq? (car e) '\x40;) (cons (car e) (remp (lambda (a) (memq (car a) '(data-at data-to data-tuna-at))) (cdr e)))]
    [else (map without-marks e)]))

(test "a header without actions is an element around the button it was, which says it is expanded and holds the chevron and the part's title"
  (show!
    (lambda (user box changes graph)
      (check-equal?
        '(div (\x40; (class "split-header"))
           (button (\x40; (class "split-header-button") (type "button") (tabindex "-1") (aria-expanded "true"))
             (span (\x40; (class "split-header-chevron") (aria-hidden "true")) "▾")
             (span (\x40; (class "split-header-title")) "graph")))
        (without-marks (header "graph"))))))

(test "a header's actions stand beside its button, each titled with the key its command has in the header's view, and its title may be HTML"
  (show!
    (lambda (user box changes graph)
      (set-in! box layout-split:header-actions (lambda (view) (list fetch-action push-action)))
      (set-in! box layout-split:header-title (lambda (view) (haml (:span (:b "shop") " " (name-of view)))))
      (check-equal? '("shop box" "graph") (titles))
      (check-equal? 1 (length (test-user:elements (header "graph") "split-header-title")))
      (check-equal? '(button span) (map car (filter (lambda (c) (and (pair? c) (not (eq? (car c) '\x40;)))) (cdr (header "shop box")))))
      (check-equal? '("Fetch  C-c f" "Push") (map (lambda (e) (attribute e "title")) (test-user:elements (header "shop box") "ui-action")))
      (check-equal? '() (test-user:elements (child (header "shop box") "split-header-button") "ui-action"))
      (set-in! box layout-split:header-title (lambda (view) #f))
      (check-equal? '("box" "graph") (titles)))))

(test "a header's action runs in the header's view while another is selected, collapses nothing, and runs from a collapsed section and on a double click too"
  (show!
    (lambda (user box changes graph)
      (set! ran '())
      (click-action! "box" "Fetch")
      (check-equal? '(("box") "user" #f) (list ran (selected) (collapsed? box)))
      (click! "box")
      (check-equal? '("user" "graph") (shown))
      (click-action! "box" "Fetch")
      (click-action! "box" "Push")
      (check-equal? '((push "box" "box") #t) (list ran (collapsed? box)))
      (test-user:click-element! (child (header "box") "ui-action") "<double-mouse-1>")
      (check-equal? '("box" push "box" "box") ran))))

(test "a click on an action the header has lost says so and runs nothing else"
  (show!
    (lambda (user box changes graph)
      (set! ran '())
      (let ([old (child (header "box") "ui-action")])
        (set-in! box layout-split:header-actions (lambda (view) (list push-action)))
        (check-equal? '((layout-split:mouse-run-action "the header has that action no more"))
                      (map (lambda (r) (list (car r) (cadr r))) (test-runner:shown-reports-during (lambda () (test-user:click-element! old)))))
        (check-equal? '() ran)))))

(test "a header's option that raises or gives the wrong kind is reported once, until it answers again, and the header is drawn without it"
  (show!
    (lambda (user box changes graph)
      (define (messages thunk) (map (lambda (c) (condition-message c)) (test-runner:reports-during thunk)))
      (set-in! box layout-split:header-actions (lambda (view) (error 'actions "no repository")))
      (set-in! box layout-split:header-title (lambda (view) "shop"))
      (check-equal? '("no repository" "the option's procedure returned the wrong kind of value")
                    (sort string<? (messages (lambda () (check-equal? '("box" "graph") (titles)) (titles)))))
      (check-equal? #f (child (header "box") "ui-action"))
      (set-in! box layout-split:header-actions (lambda (view) '()))
      (check-equal? '() (messages titles))
      (set-in! box layout-split:header-actions (lambda (view) (error 'actions "no repository")))
      (check-equal? '("no repository") (messages titles))
      (unset-in! box layout-split:header-actions)
      (unset-in! box layout-split:header-title))))

(define (current) (map title-of (filter (lambda (e) (let ([class (attribute e "class")]) (not (equal? class "split-header")))) (elements "split-header"))))

(test "a section of two views has one header, the first's, which is current while either is selected"
  (show!
    (lambda (user box changes graph)
      (check-equal? '(("box" "graph") ("user" "box" "changes" "graph") ()) (list (titles) (shown) (current)))
      (layout:select! box)
      (check-equal? '("box") (current))
      (layout:select! changes)
      (check-equal? '("box") (current))
      (layout:select! graph)
      (check-equal? '("graph") (current)))))

(test "a click on a section's header collapses all its views, and another shows them, their sizes as they were"
  (show!
    (lambda (user box changes graph)
      (define (flexes) (map (lambda (e) (attribute e "style")) (elements "split-child")))
      (let ([before (flexes)])
        (click! "box")
        (check-equal? '(("user" "graph") #t #t #f) (list (shown) (collapsed? box) (collapsed? changes) (collapsed? graph)))
        (check-equal? '("false" "true") (map (lambda (e) (attribute e "aria-expanded")) (elements "split-header-button")))
        (check-equal? '("--layout-split-flex:none" "--layout-split-flex:none") (list-head (cddr (flexes)) 2))
        (click! "box")
        (check-equal? before (flexes))
        (check-equal? '("user" "box" "changes" "graph") (shown))))))

(test "selecting either view of a collapsed section, or displaying its buffer, shows them all"
  (for-each
    (lambda (pick show-it!)
      (show!
        (lambda (user box changes graph)
          (let ([view (pick box changes)])
            (click! "box")
            (check-equal? '("user" "graph") (shown))
            (show-it! view)
            (check-equal? '("user" "box" "changes" "graph") (shown))))))
    (list (lambda (box changes) box) (lambda (box changes) changes) (lambda (box changes) changes) (lambda (box changes) changes))
    (list layout:select! layout:select! layout-split:expand!
          (lambda (view) (check (eq? view (layout:display-buffer (views:buffer view) layout-split:display-pop-up)))))))

(test "toggle-collapsed collapses the whole section of the selected view, and refuses the section that holds the last view"
  (show!
    (lambda (user box changes graph)
      (layout:select! changes)
      (layout-split:toggle-collapsed)
      (check-equal? '(("user" "graph") #t #t) (list (shown) (collapsed? box) (collapsed? changes)))))
  (let ([box (fresh "box")] [changes (fresh "changes")] [graph (fresh "graph")])
    (set-parts! (stack (atom box) (atom changes '(header . #f)) (atom graph)))
    (layout:select! box)
    (click! "graph")
    (check-raises (test-runner:raised-with 'layout-split:toggle-collapsed "the last view that is not locked") (layout-split:toggle-collapsed))))

(test "a section whose first view is closed keeps its header and stays as open as it was, whatever the section before it"
  (define (close-first! close! . attributes)
    (let ([user (fresh "user")] [graph (fresh "graph")] [box (fresh "box")] [changes (fresh "changes")])
      (set-parts! (row (atom user) (stack (atom graph '(collapsed . #t)) (apply atom box attributes) (atom changes '(header . #f)))))
      (layout:select! user)
      (close! box)
      (list (titles) (shown) (selected) (collapsed? graph) (collapsed? changes))))
  (check-equal? '(("graph" "changes") ("user" "changes") "user" #t #f)
                (close-first! (lambda (box) (layout:select! box) (test-user:press! "C-x 0"))))
  (check-equal? '(("graph" "changes") ("user") "user" #t #t)
                (close-first! (lambda (box) (layout:delete-part! (layout:view-node box))) '(collapsed . #t))))

(test "a part with no header of its own that comes first has one all the same, and one that leaves the split keeps nothing of its section"
  (let ([user (fresh "user")] [box (fresh "box")] [changes (fresh "changes")] [graph (fresh "graph")])
    (set-parts! (row (atom user) (stack (atom box '(header . #f)) (atom changes '(header . #f)) (atom graph))))
    (layout:select! user)
    (check-equal? '("box" "graph") (titles))
    (layout:delete-part! (layout:view-node box))
    (check-equal? '("changes" "graph") (titles))
    (layout:delete-part! (layout:view-node graph))
    (check-equal? '(() ()) (list (titles) (layout-split-test/parts:attributes-of changes)))))

(define (header-in-view title)
  (find (lambda (e) (exists (lambda (h) (equal? title (title-of h))) (test-user:elements e "split-header"))) (elements "layout-view")))

(test "with heading? a view under no header draws its own, with its title and actions but no button that folds it, and its action runs there"
  (let ([user (fresh "user")] [lone (fresh "lone")])
    (set-parts! (row (atom user) (layout-tabs:container '() (atom lone))))
    (layout:select! user)
    (check-equal? '() (titles))
    (set-in! lone layout-split:heading? #t)
    (set-in! lone layout-split:header-title (lambda (view) (haml (:b "Lone one"))))
    (set-in! lone layout-split:header-actions (lambda (view) (list fetch-action)))
    (check-equal? '("Lone one") (titles))
    (check (header-in-view "Lone one"))
    (check-equal? '() (elements "split-header-button"))
    (set! ran '())
    (click-action! "Lone one" "Fetch")
    (check-equal? '(("lone") "user") (list ran (selected)))
    (test-user:click-element! (header "Lone one"))
    (check-equal? "lone" (selected))))

(test "a view with heading? has one header only, whatever part of the split its header stands on"
  (let ([a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (for-each (lambda (view) (set-in! view layout-split:heading? #t)) (list a b c))
    (set-parts! (stack (atom a) (row (atom b) (atom c))))
    (layout:select! b)
    (check-equal? '("a" "b") (titles))
    (set-parts! (row (atom a) (atom b) (atom c)))
    (check-equal? '("a" "b" "c") (titles))))
