#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (buffers) (commands) (keys) (layout) (tables)
        (timers) (views))

(define page (test-browser:open (page-options [width 400] [height 700])))

(test-browser:emulate-touch! page)

(define heard '())

(commands:define-command (note [event (keys:command-event)])
  "Keeps the key pressed and where the pointer was."
  (set! heard (append heard (list (list (keys:command-keys) (views:posn-window (keys:event-start event)))))))

(tables:define-table presses)

(for-each (lambda (key) (keys:bind! presses key note)) '("<down-mouse-1>" "<mouse-1>" "<down-mouse-3>" "<mouse-3>"))

(define (draw-target id mark holds?)
  (haml (:div ([id id] [data-tuna-at mark] [data-finger-holds holds?] [style "inline-size: 300px; block-size: 60px"]) id)))

(buffers:define-kind marked (content atom) (draw (lambda (node view) (draw-target "marked" (views:keymap-mark presses) #t))))

;; Its keys are its kind's, so its element names no keymap.
(buffers:define-kind unmarked (content atom) (keymap presses) (draw (lambda (node view) (draw-target "unmarked" #f #t))))

(buffers:define-kind unheld (content atom) (draw (lambda (node view) (draw-target "unheld" (views:keymap-mark presses) #f))))

(define b (buffers:make (buffers:free-name "holds") "a\n\nb\n\nc\n\nd\n"))

(buffers:insert! b 6 (unheld '()))
(buffers:insert! b 4 (unmarked '()))
(buffers:insert! b 2 (marked '()))
(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (centre id)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (string-append "#" id))))))])
    (make-point (exact (round (+ (rectangle-x box) (/ (rectangle-width box) 2))))
                (exact (round (+ (rectangle-y box) (/ (rectangle-height box) 2)))))))

(define (keys) (map car heard))

;; Well past the time a held finger takes to be a press.
(define (pause)
  (timers:sleep 0.8)
  (test-browser:wait-for-applied page))

(define (hold! id)
  (set! heard '())
  (test-browser:touch-down! page 1 (centre id))
  (pause))

(define (lift!)
  (test-browser:touch-up! page 1)
  (pause))

(for-each
  (lambda (id)
    (test (string-append "a finger held still on the " id " element is a right press where it is, and lifting it does nothing more")
      (hold! id)
      (let ([at (centre id)])
        (check-equal? (list (list "<down-mouse-3>" (cons (point-x at) (point-y at)))
                            (list "<mouse-3>" (cons (point-x at) (point-y at))))
          heard))
      (lift!)
      (check-equal? '("<down-mouse-3>" "<mouse-3>") (keys))))
  '("marked" "unmarked"))

(test "a tap there is a left click"
  (set! heard '())
  (test-browser:tap! page (car (test-browser:call (lambda () (page-query page "#marked")))))
  (test-runner:wait-until (lambda () (equal? '("<down-mouse-1>" "<mouse-1>") (keys))))
  (pause)
  (check-equal? '("<down-mouse-1>" "<mouse-1>") (keys)))

(test "a finger that moves is no right press"
  (set! heard '())
  (let ([at (centre "marked")])
    (test-browser:touch-down! page 1 at)
    (test-browser:touch-move! page 1 (make-point (point-x at) (+ (point-y at) 30)))
    (pause)
    (lift!))
  (check (not (member "<mouse-3>" (keys)))))

(test "a finger held where nothing is marked to hold is no press while it is held"
  (hold! "unheld")
  (check-equal? '() heard)
  (lift!)
  (check (not (member "<mouse-3>" (keys)))))

(test "a mouse's click after a held finger is a click"
  (hold! "marked")
  (lift!)
  (set! heard '())
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page "#marked")))))
  (check-equal? '("<down-mouse-1>" "<mouse-1>") (keys)))
