#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (design-tokens) (web) (layout) (layout-split) (views) (buffers)
        (files) (editing) (keys) (commands) (ui) (tables) (native) (title-bar) (projects))

(define app
  "window.tunaApp = Object.assign(new EventTarget(), {
     heard: [],
     postMessage(text) {
       const { type } = JSON.parse(text);
       if (type === 'hello') this.put({ left: 78, right: 0, height: 32 });
       else this.heard.push(type);
     },
     put(buttons) {
       const data = JSON.stringify({ type: 'app', system: 'macos', abilities: [], buttons });
       this.dispatchEvent(new MessageEvent('message', { data }));
     },
   });")

(define (home path) (string-append (getenv "HOME") "/" path))

(for-each (lambda (folder) (mkdir (home folder))) '("a-project" "a-project/.git"))
(call-with-output-file (home "a-project/meeting-notes-december.org") (lambda (p) (put-string p "one two\n")))
(layout:switch-to-buffer (files:visit (home "a-project/meeting-notes-december.org")))

(define user-view (layout:selected-view))

(define pressed '())

(commands:define-command (note-press [event (keys:command-event)])
  "Notes the button pressed on a segment and the view it is of."
  (set! pressed (cons (layout:part-view (views:posn-node (keys:event-end event))) pressed)))

(tables:define-table press-keys "Clicks on the pressable segment.")

(keys:bind! press-keys "<mouse-1>" note-press)

(ui:define-segment pressable (show (lambda (view) "press")) (keymap press-keys))
(ui:define-segment branch (show (lambda (view) "a-branch-of-the-project")))
(ui:define-segment clock (show (lambda (view) "12:40")))

(tables:set! title-bar:segments pressable (title-bar:left 10))
(tables:set! title-bar:segments branch (title-bar:left 20))
(tables:set! title-bar:segments clock (title-bar:right 10))

(define (open-app width)
  (let ([page (test-browser:open (page-options [width width] [height 500] [color-scheme (color-scheme light)]) app)])
    (test-runner:wait-until (lambda () (native:buttons (test-browser:client page))))
    (test-browser:wait-for-applied page)
    page))

(test-runner:wait-until (lambda () (projects:found (home "a-project/"))))

(define page (open-app 1200))

(define (first-of page selector) (test-browser:call (lambda () (car (page-query page selector)))))

(define (box page selector)
  (let ([element (first-of page selector)])
    (test-browser:call (lambda () (element-box element)))))

(define (segment name) (format ".title-bar-segment[data-segment=\"~a\"]" name))

(define (start box) (rectangle-x box))

(define (end box) (+ (rectangle-x box) (rectangle-width box)))

(define (near? a b) (< (abs (- a b)) 1))

(define (evaluate expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (test-browser:call
                  (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))))
                "result")
         "value"))

(define (heard!) (evaluate "window.tunaApp.heard.splice(0).join(' ')"))

(define (put-buttons! left right height)
  (evaluate (format "window.tunaApp.put({ left: ~a, right: ~a, height: ~a }), 0" left right height))
  (test-runner:wait-until (lambda () (eqv? left (native:buttons-left (native:buttons (test-browser:client page))))))
  (test-browser:wait-for-applied page))

(test "the row is as high as the buttons' strip, above the screen, its centre in the window's middle and its sides clear of the buttons"
  (let ([row (box page ".title-bar")] [screen (box page ".layout-page-screen")] [centre (box page ".title-bar-center")])
    (check-equal? '(0 0 1200 32) (list (rectangle-x row) (rectangle-y row) (rectangle-width row) (rectangle-height row)))
    (check-equal? '(32 468) (list (rectangle-y screen) (rectangle-height screen)))
    (check (near? 600 (/ (+ (start centre) (end centre)) 2)))
    (check (>= (start (box page (segment pressable))) 78))
    (check (<= (end (box page (segment clock))) 1200)))
  (put-buttons! 0 138 40)
  (check-equal? 40 (rectangle-height (box page ".title-bar")))
  (check (<= (end (box page (segment clock))) (- 1200 138))))

(test "a strip lower than a line of the row's text leaves the row a line high"
  (put-buttons! 52 0 5)
  (let ([row (box page ".title-bar")] [name (box page (segment title-bar:buffer-name))])
    (check (< 5 (rectangle-height name) (+ (rectangle-height row) 1)))
    (check (< (rectangle-height row) (+ (rectangle-height name) 2))))
  (put-buttons! 78 0 32))

(define (narrow width)
  (let* ([page (open-app width)]
         [found (map (lambda (name)
                       (let ([element (first-of page (segment name))])
                         (test-browser:call
                           (lambda () (cons (rectangle-width (element-box element)) (element-style element "text-overflow"))))))
                     (list branch title-bar:project title-bar:buffer-name))]
         [row (box page ".title-bar")])
    (test-browser:close! page)
    (check-equal? 32 (rectangle-height row))
    (check-equal? '("ellipsis" "ellipsis" "ellipsis") (map cdr found))
    (map car found)))

(define (same? a b) (< (abs (- a b)) 0.1))

(test "as the window narrows the sides are cut first, then the project, then the buffer's name"
  (let ([whole (narrow 1200)] [sides (narrow 420)] [project (narrow 300)] [name (narrow 200)])
    (check (< (car sides) (car whole)))
    (check (for-all same? (cdr whole) (cdr sides)))
    (check (< 0 (cadr project) (cadr whole)))
    (check (same? (caddr whole) (caddr project)))
    (check (< (cadr name) 1))
    (check (< 0 (caddr name) (caddr whole)))))

(define (mouse! type at button clicks)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" (inexact (car at))) (cons "y" (inexact (cadr at)))
              (cons "button" button) (cons "clickCount" clicks))))))

(define (click! at button clicks)
  (mouse! "mousePressed" at button clicks)
  (mouse! "mouseReleased" at button clicks))

(commands:define-command (do-nothing) "Does nothing." (void))

(keys:bind! keys:global "C-c n" do-nothing)

(define empty-spot '(900 16))

(define (middle selector)
  (let ([b (box page selector)])
    (list (/ (+ (start b) (end b)) 2) (+ (rectangle-y b) (/ (rectangle-height b) 2)))))

(define presses-posted 0)

(define (count-presses pointer-handler client item)
  (when (eq? client (test-browser:client page)) (set! presses-posted (+ presses-posted 1)))
  (pointer-handler client item))

(let ([handler (tables:ref web:input-handlers "pointer" #f)])
  (tables:set! web:input-handlers "pointer" (lambda (client item) (count-presses handler client item))))

(define side ((layout-split:display-at-side 'left 0 '(columns 20)) (buffers:make "side" "side\n")))

(layout:select! side)
(views:set-point! user-view 3)
(views:set-mark! user-view 5)
(test-browser:wait-for-applied page)

(test "a left press on an empty part or plain text moves the window, once, and changes nothing in Tuna; the other buttons do nothing"
  (heard!)
  (click! empty-spot "left" 1)
  (click! (middle (segment title-bar:buffer-name)) "left" 1)
  (check-equal? "drag-window drag-window" (heard!))
  (click! empty-spot "middle" 1)
  (click! empty-spot "right" 1)
  (check-equal? "" (heard!))
  (test-browser:press! page "C-c n")
  (check-equal? 0 presses-posted)
  (check-equal? (list side 3 5) (list (layout:selected-view) (views:point user-view) (views:mark user-view))))

(test "the release of a second press there is a double click, unless the pointer moved"
  (click! empty-spot "left" 1)
  (heard!)
  (mouse! "mousePressed" empty-spot "left" 2)
  (check-equal? "" (heard!))
  (mouse! "mouseReleased" empty-spot "left" 2)
  (check-equal? "title-bar-double-click" (heard!))
  (mouse! "mousePressed" empty-spot "left" 2)
  (mouse! "mouseReleased" '(903 16) "left" 2)
  (check-equal? "" (heard!)))

(test "a press on a segment with a keymap tells the app nothing and runs its command on the view the row speaks for"
  (test-browser:click! page (first-of page (segment pressable)))
  (check-equal? (list user-view) pressed)
  (check-equal? "" (heard!))
  (check (eq? side (layout:selected-view))))
