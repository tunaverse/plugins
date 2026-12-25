#!tuna
(import (ui) (views-test text) (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (haml) (layout) (layout-split) (views)
        (buffers) (document) (keys) (commands) (options) (tables) (header-line))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define long-line (string-append "pid  " (make-string 400 #\x) "\n"))

(define listing
  (buffers:make (buffers:free-name "listing")
    (apply string-append long-line (map (lambda (i) (format "~4a x\n" (+ i 1))) (iota 200)))))

(buffers:with-buffer listing (options:set-local! views:wrap-lines #f))

(define clicked #f)

(commands:define-command (note-header-click [event (keys:command-event)])
  "Notes the part a click on the header line named and the view it belongs to."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (views:posn-part posn) (layout:part-view (views:posn-node posn))))))

(tables:define-table name-keys "Clicks on a column name.")

(keys:bind! name-keys "<mouse-1>" note-header-click)
(keys:bind! name-keys "<down-mouse-1>" keys:ignore)

(define (show-columns v)
  (and (eq? (views:buffer v) listing)
       (haml (:span ([data-tuna-at (views:keymap-mark name-keys "pid")]) "PID") "  Args")))

(ui:define-segment columns (show show-columns))

(tables:set! header-line:segments columns (header-line:moving 10))

(layout:switch-to-buffer listing)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (view-element) (car (query (format "#view-~a" (views:id v)))))

(define (line-element) (car (query (format ".layout-view:has(> #view-~a) > .header-line" (views:id v)))))

(define (name-of view)
  (car (query (format ".layout-view:has(> #view-~a) > .header-line [data-tuna-at*=\"part:pid\"]" (views:id view)))))

(define (name-element) (name-of v))

;; A page asks for the rows a placement brings into view once it has
;; applied the placement's screen, so they come with a later one.
(define (first-row-x)
  (let ([selector (format "#view-~a .line[data-tuna-at=\"t~a\"]" (views:id v) (views-test/text:row-start v 1))])
    (test-runner:wait-until (lambda () (pair? (query selector))))
    (rectangle-x (box (car (query selector))))))

(define (resize! width)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        `(("width" . ,width) ("height" . 600) ("deviceScaleFactor" . 1) ("mobile" . #f))))))

(define (line-shown?) (pair? (query (format ".layout-view:has(> #view-~a) > .header-line" (views:id v)))))

(test "a view with room for fewer columns than header-line:least-columns has no line, and one with room has it again"
  (buffers:with-buffer listing (options:set-local! header-line:least-columns 60))
  (test-browser:wait-for-applied page)
  (check (line-shown?))
  (resize! 400)
  (test-runner:wait-until (lambda () (not (line-shown?))))
  (resize! 1000)
  (test-runner:wait-until line-shown?)
  (buffers:with-buffer listing (options:set-local! header-line:least-columns 0)))

(test "the line is drawn above the view and stays put while the view scrolls down"
  (let ([before (rectangle-y (box (line-element)))])
    (check (< before (rectangle-y (box (view-element)))))
    (views:place! v (document:line-start (buffers:document listing) 150) (views:edge start))
    (test-browser:wait-for-applied page)
    (check-equal? before (rectangle-y (box (line-element))))))

(test "the line's first name stands over the rows' first characters"
  (views:place! v 1 (views:edge start))
  (test-browser:wait-for-applied page)
  (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5)))

(test "with a gutter of 3 characters the name still stands over the rows' first characters, at each text scale"
  (let ([numbers (lambda (view c start end) (and (eq? view v) (list (list 1 "1"))))])
    (tables:set! views:gutter-sources numbers (views:gutter-column 1 "numbers" 3))
    (test-browser:wait-for-applied page)
    (for-each
      (lambda (scale)
        (views:set-text-scale! listing scale)
        (test-browser:wait-for-applied page)
        (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5)))
      '(0 3 -2 #f))
    (tables:remove! views:gutter-sources numbers)
    (test-browser:wait-for-applied page)))

(test "the line moves sideways with the view, and back"
  (let ([before (rectangle-x (box (name-element)))] [view (box (view-element))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x view) 200) (+ (rectangle-y view) 40)) 300 0)))
    (test-runner:wait-until (lambda () (< (rectangle-x (box (name-element))) (- before 100))))
    (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5))
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x view) 200) (+ (rectangle-y view) 40)) -3000 0)))
    (test-runner:wait-until (lambda () (< (abs (- (rectangle-x (box (name-element))) before)) 0.5)))))

(test "a line that comes while its view is scrolled down has its names in it, where a click reaches them, and keeps them there as the view scrolls"
  (define (in-line?)
    (let ([line (box (line-element))] [name (box (name-element))])
      (<= (rectangle-y line) (rectangle-y name) (+ (rectangle-y name) (rectangle-height name)) (+ (rectangle-y line) (rectangle-height line) 0.5))))
  (tables:remove! header-line:segments columns)
  (views:place! v (document:line-start (buffers:document listing) 150) (views:edge start))
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (> (document:line (buffers:document listing) (views:edges-start (views:edges v (test-browser:client page)))) 100)))
  (tables:set! header-line:segments columns (header-line:moving 10))
  (test-browser:wait-for-applied page)
  (check (in-line?))
  (set! clicked #f)
  (test-browser:click! page (name-element))
  (check-equal? (list "pid" v) clicked)
  (views:place! v 1 (views:edge start))
  (test-browser:wait-for-applied page)
  (check (in-line?)))

(test "a click on a name names its part and the view whose line it is, and leaves point"
  (let ([point (views:point v)])
    (test-browser:click! page (name-element))
    (check-equal? (list "pid" v) clicked)
    (check-equal? point (views:point v))))

(test "the line is as high as the names it shows, which take no room in it themselves"
  (let ([line (box (line-element))] [name (box (name-element))])
    (check (<= (rectangle-y line) (rectangle-y name)))
    (check (<= (+ (rectangle-y name) (rectangle-height name)) (+ (rectangle-y line) (rectangle-height line))))))

(define (wheel-across! view by)
  (let ([r (box (car (query (format "#view-~a" (views:id view)))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x r) 200) (+ (rectangle-y r) 40)) by 0)))))

(test "scrolled down and then sideways, the line follows sideways and stays where it was vertically"
  (let ([x (rectangle-x (box (name-element)))] [y (rectangle-y (box (line-element)))])
    (views:place! v (document:line-start (buffers:document listing) 150) (views:edge start))
    (test-browser:wait-for-applied page)
    (check-equal? (list x y) (list (rectangle-x (box (name-element))) (rectangle-y (box (line-element)))))
    (views:place! v 1 (views:edge start))
    (test-browser:wait-for-applied page)
    (wheel-across! v 300)
    (test-runner:wait-until (lambda () (< (rectangle-x (box (name-element))) (- x 100))))
    (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5))
    (check-equal? y (rectangle-y (box (line-element))))
    (check-equal? y (rectangle-y (box (name-element))))
    (wheel-across! v -3000)
    (test-runner:wait-until (lambda () (< (abs (- (rectangle-x (box (name-element))) x)) 0.5)))))

(define key-ran #f)

(commands:define-command (note-key) "Notes that its key ran." (set! key-ran #t))

(keys:bind! keys:global "C-c k" note-key)

(define (part-box class) (box (car (query (format ".layout-view:has(> #view-~a) > .header-line ~a" (views:id v) class)))))

(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))
(define (right r) (+ (rectangle-x r) (rectangle-width r)))

(define (show-bar v) (and (eq? (views:buffer v) listing) (haml (:span.test-bar "bar"))))
(define (show-first v) (and (eq? (views:buffer v) listing) (haml (:span.test-first "PID"))))

(ui:define-segment bar (show show-bar))
(ui:define-segment first-name (show show-first))

(test "a line of what stays is over the line of names, spans the view, and neither it nor a name that stays moves with a sideways scroll, while the names go under the one that stays"
  (tables:set! header-line:segments bar (header-line:staying 10 -1 1.5))
  (tables:set! header-line:segments first-name (header-line:staying 10 0 2))
  (test-browser:wait-for-applied page)
  (let ([bar (part-box ".test-bar")] [first (part-box ".test-first")] [name (box (name-element))] [line (box (line-element))] [view (box (view-element))])
    (check (<= (bottom line) (rectangle-y name)))
    (check (<= (bottom name) (rectangle-y view)))
    (check (< (abs (- (rectangle-width line) (rectangle-width (part-box ".header-line-staying")))) 20))
    (check (< (abs (- (rectangle-x first) (rectangle-x name))) 0.5))
    ;; Two lines of names, less the border at its foot.
    (check (>= (- (rectangle-y view) (bottom line)) (* 1.3 (rectangle-height line))))
    (wheel-across! v 300)
    (test-runner:wait-until (lambda () (< (rectangle-x (box (name-element))) (- (rectangle-x name) 100))))
    (check-equal? (list (rectangle-x bar) (rectangle-x first)) (list (rectangle-x (part-box ".test-bar")) (rectangle-x (part-box ".test-first"))))
    (check-equal? "test-first"
      (test-browser:call
        (lambda ()
          (let ([answer (cdp-call (page-session page) "Runtime.evaluate"
                          (list (cons "expression" (format "document.elementFromPoint(~a, ~a).className" (+ (rectangle-x first) 2) (+ (rectangle-y first) 4)))
                                (cons "returnByValue" #t)))])
            (cdr (assoc "value" (cdr (assoc "result" answer))))))))
    (wheel-across! v -3000)
    (test-runner:wait-until (lambda () (< (abs (- (rectangle-x (box (name-element))) (rectangle-x name))) 0.5))))
  (tables:remove! header-line:segments bar)
  (tables:remove! header-line:segments first-name)
  (test-browser:wait-for-applied page))

;; The click is sent with no wait for what Tuna makes of it, and input
;; runs in the order sent, so the key that follows it is the wait.
(test "of two views side by side, one's sideways scroll moves its own line alone, and a click where its name has gone, over the other view, is the other view's"
  ;; A split copies how far across Tuna has been told the view is
  ;; scrolled, and the page may not have told it of the scroll back yet.
  (test-runner:wait-until (lambda () (= 0 (views:edges-across (views:edges v (test-browser:client page))))))
  (layout-split:split-view! v (layout-split:direction row))
  (test-browser:wait-for-applied page)
  (let* ([left (car (layout:views))] [right (cadr (layout:views))]
         [left-x (rectangle-x (box (name-of left)))] [right-x (rectangle-x (box (name-of right)))]
         [right-part (rectangle-x (box (car (query (format ".layout-view:has(> #view-~a)" (views:id right))))))])
    (layout:select! right)
    (wheel-across! right 300)
    (test-runner:wait-until (lambda () (< (rectangle-x (box (name-of right))) (- right-x 100))))
    (check-equal? left-x (rectangle-x (box (name-of left))))
    (let* ([name (box (name-of right))]
           [at (make-point (+ (rectangle-x name) (/ (rectangle-width name) 2)) (+ (rectangle-y name) (/ (rectangle-height name) 2)))])
      (check (< (+ (rectangle-x name) (rectangle-width name)) right-part))
      (set! clicked #f)
      (test-browser:call
        (lambda ()
          (for-each
            (lambda (type buttons)
              (cdp-call (page-session page) "Input.dispatchMouseEvent"
                (list (cons "type" type) (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at)))
                      (cons "button" (if (string=? type "mouseMoved") "none" "left")) (cons "buttons" buttons)
                      (cons "clickCount" (if (string=? type "mouseMoved") 0 1)))))
            '("mouseMoved" "mousePressed" "mouseReleased") '(0 1 0))))
      (test-runner:wait-until (lambda () (eq? left (layout:selected-view))))
      (test-browser:press! page "C-c k")
      (check-equal? (list #t #f) (list key-ran clicked)))))
