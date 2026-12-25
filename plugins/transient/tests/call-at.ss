#!tuna
(import (tuna) (test) (test-runner) (test-user) (commands) (keys) (layout) (layout-split) (views) (buffers) (document) (transient) (transient-test)
        (echo-area) (editing))

(define ran '())

(define (note! what) (set! ran (cons (cons what (views:current)) ran)))

(commands:define-command (stage) "Notes the view it runs in." (note! 'stage))

(transient:define-menu more "Another menu.")
(transient:define-menu inner "A menu in a menu.")
(transient:define-menu menu "A menu.")

(commands:define-command (show-more) "Shows another menu." (transient:show! more))

(transient:add! more "More" (transient:command "s" "Stage" stage))
(transient:add! inner "Inner" (transient:command "s" "Stage" stage))
(transient:add! menu "Actions" (transient:command "s" "Stage" stage) (transient:command "m" "More" show-more) (transient:switch "- v" "Verbose" "--verbose"))
(keys:bind! menu "i" inner)

(define user (test-user:show! "|one\ntwo\n"))

(define selected (layout:selected-view))

(define b (buffers:make "*list*" "alpha\nbeta\ngamma\n"))

(define v (layout-split:split-view! selected (layout-split:direction column) b))

(test-user:settle)

(define (open!) (transient:call-at v 8 (lambda () (transient:show! menu))) (test-user:settle))

;; A popup at a position is drawn at its anchor, and one in the middle at
;; its place in the page.
(define (place)
  (let ([popup (find (lambda (e) (pair? (test-user:elements e "transient-menu"))) (test-user:elements (test-user:screen) "float-child"))])
    (and popup (if (memq popup (test-user:elements (test-user:screen) "anchored")) 'at-position 'middle))))

(define (last-run) (let ([last (and (pair? ran) (car ran))]) (set! ran '()) (and last (cons (car last) (cond [(eq? (cdr last) v) 'list] [(eq? (cdr last) selected) 'selected] [else 'other])))))

(test "a menu shown in call-at opens at the position, and its command runs in the view given, by key and by a click, while another view is selected"
  (open!)
  (check-equal? 'at-position (place))
  (check (eq? selected (layout:selected-view)))
  (test-user:press! "s")
  (check-equal? '((stage . list) #f) (list (last-run) (place)))
  (open!)
  (transient-test:click-entry! "s")
  (check-equal? '((stage . list) #f) (list (last-run) (place))))

(define (anchors) (length (test-user:elements (test-user:screen) "view-anchor")))

(test "a menu that closes leaves no anchor at its position, however it closes"
  (open!)
  (check-equal? 1 (anchors))
  (test-user:press! "s")
  (check-equal? 0 (anchors))
  (open!)
  (test-user:press! "C-g")
  (check-equal? 0 (anchors))
  (open!)
  (test-user:press! "m")
  (check-equal? 1 (anchors))
  (test-user:press! "s")
  (check-equal? 0 (anchors))
  (set! ran '()))

(test "a menu shown from it, by a command or as the keymap a key is bound to, opens there too, for the same view"
  (for-each
    (lambda (choose! key)
      (open!)
      (choose! key)
      (check-equal? 'at-position (place))
      (test-user:press! "s")
      (check-equal? '((stage . list) #f) (list (last-run) (place))))
    (list test-user:press! transient-test:click-entry! transient-test:click-entry!) '("m" "m" "i")))

(test "C-g goes back to the menu before, at the position, then closes it; a switch keeps it open; a key it does not bind closes it"
  (open!)
  (transient-test:click-entry! "i")
  (check-equal? '("Inner") (map car (transient-test:menu)))
  (test-user:press! "C-g")
  (check-equal? '(at-position "Actions") (list (place) (caar (transient-test:menu))))
  (test-user:press! "- v")
  (check-equal? 'at-position (place))
  (test-user:press! "C-g")
  (check-equal? #f (place))
  (open!)
  (test-user:press! "C-n")
  (check-equal? #f (place)))

(test "a menu shown elsewhere opens in the middle and runs in the selected view, also after one at a position"
  (transient:show! menu)
  (test-user:settle)
  (check-equal? 'middle (place))
  (test-user:press! "s")
  (check-equal? '(stage . selected) (last-run)))

(test "a menu for a position in a view that is not on the screen opens in the middle, for its view all the same, and stays there when the view comes"
  (test-user:press! "C-x 1")
  (check (not (memq v (layout:views))))
  (transient:call-at v 1 (lambda () (transient:show! menu)))
  (test-user:settle)
  (check-equal? 'middle (place))
  (layout:select! v)
  (layout:select! selected)
  (test-user:settle)
  (test-user:settle)
  (check-equal? '(#t middle) (list (and (memq v (layout:views)) #t) (place)))
  (test-user:press! "s")
  (check-equal? '(stage . list) (last-run)))

(test "a menu whose text goes while it is open moves to the middle"
  (open!)
  (views:set-buffer! v (views:buffer selected))
  (test-user:settle)
  (test-user:settle)
  (check-equal? 'middle (place))
  (test-user:press! "C-g")
  (check-equal? #f (place))
  (views:set-buffer! v b)
  (test-user:settle))

(test "an entry chosen once the menu's view is gone runs nothing and says so"
  (open!)
  (layout:delete-part! (layout:view-node v))
  (views:with-view selected (commands:run transient:press))
  (check-equal? #f (last-run))
  (check-equal? "The view this menu was shown for is gone" (echo-area:current-message))
  (test-user:settle)
  (echo-area:message! "cleared")
  (check-equal? #f (place)))

(commands:define-command (close-and-show) "Closes the view it runs in and shows another menu."
  (layout:delete-part! (layout:view-node (views:current)))
  (transient:show! more))

(test "a menu whose view is gone when a command shows it is not shown, and says so"
  (let ([gone (layout-split:split-view! selected (layout-split:direction column) b)])
    (transient:add! menu "Actions" (transient:command "x" "Close" close-and-show))
    (test-user:settle)
    (transient:call-at gone 1 (lambda () (transient:show! menu)))
    (test-user:settle)
    (test-user:press! "x")
    (check-equal? '(#f "The view this menu was shown for is gone") (list (place) (echo-area:current-message)))))

(test "call-at checks its arguments"
  (define (raises message . arguments)
    (check-raises (test-runner:raised-with 'transient:call-at message) (apply transient:call-at arguments)))
  (raises "not a view" b 1 void)
  (raises "not a position in the view's buffer" selected 1000 void)
  (raises "not a position in the view's buffer" selected 'start void)
  (raises "not a procedure" selected 1 menu))
