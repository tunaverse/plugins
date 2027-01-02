#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (commands) (keys) (layout) (views) (buffers) (document) (editing) (transient)
        (views-test box) (views-test settled))

(define chosen 0)

(commands:define-command (choose) "Counts." (set! chosen (+ chosen 1)))

(transient:define-menu menu "A menu." (title "A menu with a title"))

(for-each
  (lambda (group keys)
    (apply transient:add! menu group (map (lambda (key) (transient:command key (string-append group " number " key) choose)) keys)))
  '("Commit" "Branch" "Remote" "Stash") '(("a" "b" "c") ("d" "e") ("f" "g" "h") ("i" "j")))

(transient:define-menu inner "A menu shown from the menu.")

(for-each
  (lambda (key) (transient:add! inner (string-append "A group with a long heading " key) (transient:command key "An entry" choose)))
  '("a" "b" "c"))

(commands:define-command (show-inner) "Shows the inner menu." (transient:show! inner))

(transient:add! menu "Stash" (transient:staying-command "m" "More" show-inner))

(define page (test-browser:open (page-options [width 1280] [height 800] [color-scheme (color-scheme light)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (buffers:make "*rows*" (apply string-append (map (lambda (i) (string-append (apply string-append (map (lambda (i) "word ") (iota 28))) "\n")) (iota 200)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(views:set-point! v 1)

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(settle!)

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (box e) (test-browser:call (lambda () (element-box e))))
(define (right r) (+ (rectangle-x r) (rectangle-width r)))
(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))
(define (popup) (let ([found (query ".float-child")]) (and (pair? found) (box (car found)))))
(define (popups) (length (query ".float-child")))

;; Point goes to the position, so its caret says where the page drew it.
(define (open-at! row column)
  (let ([p (+ (document:line-start (buffers:document b) row) column)])
    (views:set-point! v p)
    (transient:call-at v p (lambda () (transient:show! menu)))
    (settle!)
    (test-browser:call (lambda () (views-test/box:caret page (views:id v))))))

(define (near? a b) (< (abs (- a b)) 8))

(define (inside? r width height)
  (and (>= (rectangle-x r) 0) (>= (rectangle-y r) 0) (<= (right r) (+ width 0.5)) (<= (bottom r) (+ height 0.5))))

(define (group-tops) (map (lambda (e) (rectangle-y (box e))) (query ".transient-group")))

(define (close!)
  (test-browser:press! page "C-g")
  (settle!)
  (check-equal? 0 (popups)))

(test "a menu opens under its position, as wide as its groups side by side, or above it near the window's foot, and to its left near the window's right edge"
  (let* ([caret (open-at! 3 10)] [r (popup)])
    (check-compare near? (bottom caret) (rectangle-y r))
    (check-compare near? (rectangle-x caret) (rectangle-x r))
    (check (inside? r 1280 800))
    (check (apply = (group-tops)))
    (check (< (rectangle-width r) 900))
    (close!)
    (let* ([caret (open-at! 36 10)] [low (popup)])
      (check-compare near? (rectangle-y caret) (bottom low))
      (check (inside? low 1280 800))
      (close!))
    (let* ([caret (open-at! 3 135)] [far (popup)])
      (check-compare near? (rectangle-x caret) (right far))
      (check-equal? (rectangle-width r) (rectangle-width far))
      (check (inside? far 1280 800))
      (close!))))

(define (resize! width height)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (settle!))

(test "at 390 px a menu is inside the window, its groups wrapped, and a click on an entry runs it"
  (resize! 390 844)
  (let* ([caret (open-at! 2 20)] [r (popup)])
    (check (inside? r 390 844))
    (check-compare near? (bottom caret) (rectangle-y r))
    (check (not (apply = (group-tops))))
    (check (for-all (lambda (e) (<= (right (box e)) (right r))) (query ".transient-entry")))
    (test-browser:click! page (car (query ".transient-entry")))
    (settle!)
    (check-equal? '(1 0) (list chosen (popups)))))

(test "a menu shown from a menu opens where that one was, inside the window at 1,280 and at 390 px, and C-g brings that one back there"
  (for-each
    (lambda (width height column)
      (resize! width height)
      (let* ([caret (open-at! 2 column)] [outer (popup)])
        (test-browser:press! page "m")
        (settle!)
        (check-equal? 3 (length (query ".transient-heading")))
        (check-equal? (list width #t) (list width (inside? (popup) width height)))
        (check-compare near? (bottom caret) (rectangle-y (popup)))
        (test-browser:press! page "C-g")
        (settle!)
        (check-equal? (list (rectangle-x outer) (rectangle-y outer)) (list (rectangle-x (popup)) (rectangle-y (popup))))
        (close!)))
    '(1280 1280 390) '(800 800 844) '(10 135 20)))

(define (entry-of text)
  (find (lambda (e) (equal? text (test-browser:call (lambda () (element-text e))))) (query ".transient-entry .ui-label")))

(transient:define-menu long "More entries than a small window holds.")

(for-each
  (lambda (group)
    (apply transient:add! long (format "Group ~a with a heading of some length" group)
      (map (lambda (i) (transient:command (format "~a ~a" group i) (format "entry ~a~a" group i) choose)) (iota 8))))
  '("a" "b" "c" "d"))

(define (last-entry) (box (entry-of "entry d7")))

(test "a menu larger than the window fills it, at any position, and the wheel brings its last entry in, which stays there"
  (resize! 390 420)
  (for-each
    (lambda (row column)
      (views:set-point! v (+ (document:line-start (buffers:document b) row) column))
      (transient:call-at v (views:point v) (lambda () (transient:show! long)))
      (settle!)
      (let ([r (popup)])
        (check-equal? (list row #t) (list row (inside? r 390 420)))
        (check (> (bottom (last-entry)) (bottom r)))
        (test-browser:call (lambda () (page-wheel! page (make-point 100 200) 0 3000)))
        (test-runner:wait-until (lambda () (<= (bottom (last-entry)) (bottom r))))
        (settle!)
        (settle!)
        (check-equal? (list row #t) (list row (<= (rectangle-y r) (rectangle-y (last-entry)) (bottom (last-entry)) (bottom r))))
        (close!)))
    '(2 14) '(4 36)))

(test "a click elsewhere closes a menu, as one in the middle"
  (resize! 1280 800)
  (open-at! 3 10)
  (check-equal? 1 (popups))
  ;; The press posts no pointer item, which test-browser:click! waits for.
  (let ([point (views:point v)])
    (test-browser:call (lambda () (element-click! (list-ref (query ".line") 25))))
    (test-runner:wait-until (lambda () (settle!) (= 0 (popups))))
    (check-equal? point (views:point v))))

(commands:define-command (show-at-start) "Shows the menu at the start of the text." (transient:call-at v 1 (lambda () (transient:show! menu))))

(keys:bind! keys:global "C-c m" show-at-start)

(define (in-the-middle? r) (and (near? 256 (rectangle-x r)) (near? 768 (rectangle-width r))))

(define (wheel! rows) (test-browser:call (lambda () (page-wheel! page (make-point 1000 600) 0 (* 20 rows)))))

(test "a menu whose position is scrolled off the screen while it is open goes to the middle, and stays there when the position comes back"
  (views:set-point! v 1)
  (settle!)
  (test-browser:press! page "C-c m")
  (settle!)
  (check (not (in-the-middle? (popup))))
  (wheel! 15)
  (test-runner:wait-until (lambda () (settle!) (in-the-middle? (popup))))
  (wheel! -30)
  (settle!)
  (settle!)
  (check (in-the-middle? (popup)))
  (close!))

(test "a menu for a position whose rows are drawn past the view's edge is in the window, and one for a position whose rows are not opens in the middle"
  (wheel! 15)
  (settle!)
  (test-browser:press! page "C-c m")
  (settle!)
  (check-equal? '(#t #f) (list (inside? (popup) 1280 800) (in-the-middle? (popup))))
  (close!)
  (wheel! 180)
  (settle!)
  (test-browser:press! page "C-c m")
  (settle!)
  (check (in-the-middle? (popup)))
  (close!))

(test "a command moves the menu that is open to where it says, once the one it was at is gone"
  (wheel! -400)
  (settle!)
  (open-at! 3 10)
  (let ([before (popup)])
    (transient:move-to! v (+ (document:line-start (buffers:document b) 8) 30))
    (test-browser:wait-for-applied page)
    (settle!)
    (let ([after (popup)])
      (check-equal? 1 (popups))
      (check (> (rectangle-x after) (rectangle-x before)))
      (check (> (rectangle-y after) (rectangle-y before)))))
  (close!)
  (transient:move-to! v 1)
  (settle!)
  (check-equal? 0 (popups)))
