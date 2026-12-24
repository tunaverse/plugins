#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp) (cdp page) (design-tokens) (editing) (commands) (options) (layout) (layout-split) (views) (buffers)
        (document) (ui) (layout-split-test parts) (views-test settled))

(define atom layout-split-test/parts:atom)

(define page (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define ran 0)

(commands:define-command (fetch) "Counts." (set! ran (+ ran 1)))

(ui:define-action fetch-action (title "Fetch") (icon 'sync "f") (command fetch))

(define (panel name)
  (let ([b (buffers:make name (string-append name "\n"))])
    (buffers:with-buffer b (options:set-local! layout-split:header-actions (lambda (view) (list fetch-action))))
    b))

;; A view no part shows goes at the end of its batch, so all are placed
;; as they are made.
(define-values (user box changes graph)
  (let ([user (views:make (buffers:make "user" "text\n"))] [box (views:make (panel "box"))] [changes (views:make (panel "changes"))]
        [graph (views:make (panel "graph"))])
    (layout-split-test/parts:set-parts!
      (layout-split:container '((direction . row)) (atom user)
        (layout-split:container '((direction . column) (headers . #t))
          (atom box '(size . content)) (atom changes '(header . #f)) (atom graph))))
    (layout:select! user)
    (values user box changes graph)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id user)))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (box-of e) (test-browser:call (lambda () (element-box e))))
(define (style e property) (test-browser:call (lambda () (element-style e property))))
(define (hover! e) (test-browser:call (lambda () (element-hover! e))))
(define (view-element v) (car (query (format "#view-~a" (views:id v)))))
(define (height v) (rectangle-height (box-of (view-element v))))
;; Below its text a view's element is covered by the box that scrolls in
;; its shadow root, so the pointer goes to a line.
(define (line-of v) (car (query (format "#view-~a .line" (views:id v)))))
(define (headers) (query ".split-header"))
(define (shown) (map (lambda (e) (not (equal? "none" (style e "display")))) (query ".split-header .ui-action")))

(test "a header's actions show while the pointer is over any part of its section, or a view of it is selected, and at no other time"
  (settle!)
  (hover! (line-of user))
  (check-equal? '(#f #f) (shown))
  (for-each
    (lambda (e want) (hover! e) (check-equal? want (shown)))
    (append (map line-of (list box changes graph)) (headers))
    '((#t #f) (#t #f) (#f #t) (#t #f) (#f #t)))
  (hover! (line-of user))
  (for-each
    (lambda (v want) (layout:select! v) (settle!) (check-equal? want (shown)))
    (list box changes graph user)
    '((#t #f) (#t #f) (#f #t) (#f #f))))

(test "a click on a header's action runs it and collapses nothing, and one on the header beside its title collapses the section to it"
  (hover! (car (headers)))
  (test-browser:click! page (car (query ".split-header .ui-action")))
  (settle!)
  (check-equal? '(1 #f) (list ran (layout-split:collapsed? (layout:view-node box))))
  (let ([bottom (box-of (cadr (headers)))])
    (test-browser:click! page (car (query ".split-header-button")))
    (settle!)
    (check-equal? '(#t ()) (list (layout-split:collapsed? (layout:view-node box)) (query (format "#view-~a" (views:id changes)))))
    (let ([first (box-of (car (headers)))] [second (box-of (cadr (headers)))])
      (check (< (abs (- (rectangle-y second) (+ (rectangle-y first) (rectangle-height first)))) 1.5)))
    (test-browser:click! page (car (query ".split-header-button")))
    (settle!)
    (check-equal? (rectangle-y bottom) (rectangle-y (box-of (cadr (headers)))))))

(test "the first view of a section is as tall as its text, takes room from the parts that share it as the text grows, and gives it back; no rule stands between them"
  (settle!)
  (let ([one (height box)] [rest (+ (height changes) (height graph))] [b (views:buffer box)])
    (buffers:insert! b 1 "a\nb\nc\n")
    (settle!)
    (check-equal? (* 3 20) (exact (round (- (height box) one))))
    (check-equal? (* 3 20) (exact (round (- rest (height changes) (height graph)))))
    (buffers:replace! b 1 7 "")
    (settle!)
    (check-equal? (list one rest) (list (height box) (+ (height changes) (height graph)))))
  (check-equal? '("0px" "0px" "1px")
                (map (lambda (e) (style e "border-block-start-width")) (query ".split.headers > .split-child"))))

(test "a view's own header starts at its part's top, and shows its actions under the pointer or while the view is selected"
  (let ([lone (views:make (panel "lone"))])
    (buffers:with-buffer (views:buffer lone) (options:set-local! layout-split:heading? #t))
    (layout:add-beside! user (atom lone) (layout:direction right) layout-split:container)
    (settle!)
    (let* ([part (car (query (format "#layout-view-~a" (views:id lone))))] [header (car (query ".layout-view > .split-header"))] [box (box-of header)])
      (define (shown?) (not (equal? "none" (style (car (query ".layout-view > .split-header .ui-action")) "display"))))
      (check-equal? (rectangle-y (box-of part)) (rectangle-y box))
      (check (> (rectangle-y (box-of (view-element lone))) (+ (rectangle-y box) (rectangle-height box) -0.5)))
      (hover! (line-of user))
      (check (not (shown?)))
      (hover! (line-of lone))
      (check (shown?))
      (hover! (line-of user))
      (layout:select! lone)
      (settle!)
      (check (shown?)))
    (layout:select! user)
    (layout:delete-part! (layout:view-node lone))))

(define (touch! on?)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" 800) (cons "height" 600) (cons "deviceScaleFactor" 1) (cons "mobile" on?)))
      (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" on?))))))

;; Hover stays on what was tapped last, but the browser drops it at some
;; redraws, so a pointer holds it here.
(test "on a touch screen a header's actions show while a view of its section is selected, and not for hover resting on it"
  (touch! #t)
  (layout:select! changes)
  (settle!)
  (hover! (line-of changes))
  (check-equal? '(#t #f) (shown))
  (layout:select! user)
  (settle!)
  (check-equal? '(#f #f) (shown))
  (touch! #f))

(test "under forced colours a header's action stands out from its title"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "forced-colors") (cons "value" "active"))))))))
  (check (not (equal? (style (car (query ".split-header-title")) "color") (style (car (query ".split-header .ui-action")) "color")))))
