#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (commands) (keys) (layout) (views)
        (buffers) (haml) (tables) (transient))

(define chosen '())

(define clicks 0)

(define pressed #f)

(commands:define-command (choose) "Keeps that it was chosen." (set! chosen (cons 'choose chosen)))

(commands:define-command (remove-it) "Keeps that it was removed." (set! chosen (cons 'remove chosen)))

(transient:define-menu point-menu "A menu." (title (lambda () "Royal Arch")) (subtitle (lambda () "1.7 mi from the start")))

(transient:add! point-menu #f
  (transient:dangerous (transient:command "d" "Delete" remove-it))
  (transient:command "n" "Name and note" choose)
  (transient:command "s" "Straight to the next point" choose))

(transient:define-menu other-menu "Another menu." (title "Another"))

(transient:add! other-menu #f (transient:command "a" "Add" choose))

(define (show!) (transient:show! point-menu))

(commands:define-command (menu-here [event (keys:command-event)])
  "Shows the menu where the button was pressed."
  (set! pressed (keys:event-start event))
  (transient:call-at pressed show!))

(commands:define-command (menu-at-place) "Shows the menu at the start of the view's buffer."
  (transient:call-at (layout:selected-view) 0 show!))

(commands:define-command (pick) "Counts a click." (set! clicks (+ clicks 1)))

(commands:define-command (menu-at-point) "Shows the menu with no pointer to open it at." (show!))

(tables:define-table presses)

(keys:bind! presses "<down-mouse-3>" keys:ignore)
(keys:bind! presses "<mouse-3>" menu-here)
(keys:bind! presses "<down-mouse-1>" keys:ignore)
(keys:bind! presses "<mouse-1>" pick)
(keys:bind! keys:global "<contextmenu>" menu-at-point)
(keys:bind! keys:global "S-<f10>" menu-at-point)
(keys:bind! keys:global "C-c C-m" menu-at-place)

(buffers:define-kind ground (content atom)
  (draw (lambda (node view)
          (haml (:div ([data-tuna-at (views:keymap-mark presses)] [style "inline-size: 100%; block-size: 900px"]) "ground")))))

;; The screen starts below it, not at the window's corner.
(tables:set! layout:above-screen 'above (lambda (client) (haml (:div ([style "block-size: 60px"]) "above"))))

(define b (buffers:make (buffers:free-name "ground") "a\n\n"))

(buffers:insert! b 2 (ground '()))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (cdp method parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (mouse! type x y button buttons)
  (cdp "Input.dispatchMouseEvent"
    (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" button) (cons "buttons" buttons) (cons "clickCount" 1))))

(define (click! x y button mask)
  (mouse! "mouseMoved" x y "none" 0)
  (mouse! "mousePressed" x y button mask)
  (mouse! "mouseReleased" x y button 0))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box element)
  (let ([r (test-browser:call (lambda () (element-box element)))])
    (map (lambda (side) (exact (round (side r)))) (list rectangle-x rectangle-y rectangle-width rectangle-height))))

(define (menus) (query ".float-child"))

(define (menu) (box (car (menus))))

(define (text element) (test-browser:call (lambda () (element-text element))))

(define (titles) (map text (query ".transient-title h1, h1.transient-title")))

(define (settle!) (test-browser:wait-for-applied page))

(define (evaluate expression)
  (let ([field (lambda (name alist) (cdr (assoc name alist)))])
    (field "value" (field "result" (cdp "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))))))

(define (await n)
  (test-runner:wait-until (lambda () (settle!) (= n (length (menus))))))

(define (open-at! x y)
  (click! x y "right" 2)
  (await 1))

(define (close!)
  (test-browser:press! page "C-g")
  (await 0))

;; Which side of the pointer the menu is on, across and down.
(define (corner x y)
  (apply (lambda (left top width height)
           (list (cond [(<= (abs (- left x)) 1) 'right-of] [(<= (abs (- (+ left width) x)) 1) 'left-of] [else left])
                 (cond [(<= (abs (- top y)) 1) 'below] [(<= (abs (- (+ top height) y)) 1) 'above] [else top])))
    (menu)))

(define (inside? width height)
  (apply (lambda (left top w h) (and (>= left 0) (>= top 0) (<= (+ left w) width) (<= (+ top h) height)))
    (menu)))

(test "a menu's corner is at the pointer, and it flips to stay in the window at its right and bottom edges"
  (for-each
    (lambda (x y expected)
      (open-at! x y)
      (check-equal? expected (corner x y))
      (check (inside? 1000 700))
      (close!))
    '(300 960 300 960)
    '(200 200 660 660)
    '((right-of below) (left-of below) (right-of above) (left-of above))))

(test "its heading is a name and a quiet line, and a dangerous entry is last, below a rule, in the colour of errors"
  (open-at! 300 200)
  (check-equal? '("Royal Arch") (titles))
  (check-equal? '("1.7 mi from the start") (map text (query ".transient-subtitle")))
  (check-equal? '("Name and note" "Straight to the next point" "Delete") (map text (query ".transient-entry .ui-label")))
  (let ([entry (car (query ".transient-entry[data-dangerous]"))])
    (define (style element property) (test-browser:call (lambda () (element-style element property))))
    (check-equal? "solid" (evaluate "getComputedStyle(document.querySelector('.transient-group[data-dangerous]'), '::before').borderTopStyle"))
    (check (not (equal? (style entry "color") (style (car (query ".transient-entry")) "color"))))
    (test-browser:click! page entry))
  (await 0)
  (check-equal? '(remove) chosen))

(define (touch! type points)
  (cdp "Input.dispatchTouchEvent"
    (list (cons "type" type) (cons "touchPoints" (apply vector (map (lambda (p) (list (cons "x" (car p)) (cons "y" (cdr p)))) points))))))

(test "a left click or a tap elsewhere only closes the menu, and the next one acts"
  (for-each
    (lambda (press!)
      (open-at! 300 200)
      (let ([had clicks])
        (press!)
        (await 0)
        (check-equal? had clicks)
        (press!)
        (test-runner:wait-until (lambda () (settle!) (= (+ had 1) clicks)))))
    (list (lambda () (click! 800 500 "left" 1))
          (lambda () (touch! "touchStart" '((800 . 500))) (touch! "touchEnd" '())))))

(test "a menu at a position in a view is closed by a click elsewhere, which does no more"
  (test-browser:press! page "C-c C-m")
  (await 1)
  (let ([had clicks])
    (click! 800 500 "left" 1)
    (await 0)
    (check-equal? had clicks)))

(test "a menu in the middle is left by a click elsewhere, which acts"
  (test-browser:press! page "S-<f10>")
  (await 1)
  (let ([had clicks])
    (click! 800 500 "left" 1)
    (await 0)
    (test-runner:wait-until (lambda () (settle!) (= (+ had 1) clicks)))))

(test "a right press elsewhere leaves one menu, there"
  (open-at! 300 200)
  (click! 600 400 "right" 2)
  (test-runner:wait-until (lambda () (settle!) (and (= 1 (length (menus))) (equal? '(right-of below) (corner 600 400)))))
  (close!))

(test "a menu shown at a posn again, by no command, takes the place of the one open"
  (open-at! 300 200)
  (transient:call-at pressed (lambda () (transient:show! other-menu)))
  (test-runner:wait-until (lambda () (settle!) (equal? '("Another") (titles))))
  (close!))

(test "Escape closes the menu"
  (open-at! 300 200)
  (test-browser:press! page "ESC")
  (await 0))

(test "the menu key and S-<f10> open a menu in the upper middle"
  (for-each
    (lambda (key!)
      (key!)
      (await 1)
      (apply (lambda (left top width height)
               (check (< (abs (- (+ left (/ width 2)) 500)) 2))
               (check (< 60 top 350)))
        (menu))
      (close!))
    (list
      ;; test-browser names no menu key.
      (lambda ()
        (for-each (lambda (type) (cdp "Input.dispatchKeyEvent" (list (cons "type" type) (cons "key" "ContextMenu") (cons "code" "ContextMenu"))))
          '("keyDown" "keyUp")))
      (lambda () (test-browser:press! page "S-<f10>")))))

(test "at 390 px a menu is a sheet at the foot of the window, wherever the pointer is"
  (cdp "Emulation.setDeviceMetricsOverride"
    (list (cons "width" 390) (cons "height" 700) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))
  (settle!)
  (for-each
    (lambda (x y)
      (open-at! x y)
      (check (inside? 390 700))
      (apply (lambda (left top width height)
               (check (< (abs (- (+ left (/ width 2)) 195)) 2))
               (check (< 660 (+ top height))))
        (menu))
      (close!))
    '(20 340 195 195 340)
    '(200 200 200 650 650)))

(test "at 390 px a press on the darkened page closes the menu and does nothing else"
  (open-at! 195 200)
  (let ([had clicks])
    (click! 100 100 "left" 1)
    (await 0)
    (check-equal? had clicks)))
