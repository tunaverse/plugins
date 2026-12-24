#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (web) (haml) (tables) (layout) (views) (buffers) (keys)
        (commands))

(define parts '())

(define (note! part) (set! parts (cons part parts)))

(commands:define-command (note-press [event (keys:command-event)])
  "Notes the part a press names."
  (note! (list 'press (views:posn-part (keys:event-start event)))))

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the part a click names."
  (note! (list 'click (views:posn-part (keys:event-start event)))))

(commands:define-command (note-drag [event (keys:command-event)])
  "Notes the parts a drag names at its start and end."
  (note! (list 'drag (views:posn-part (keys:event-start event)) (views:posn-part (keys:event-end event)))))

(tables:define-table probe-keys "Presses on the probe.")

(keys:bind! probe-keys "<down-mouse-1>" note-press)
(keys:bind! probe-keys "<mouse-1>" note-click)
(keys:bind! probe-keys "<drag-mouse-1>" note-drag)

(define (draw-probe node view)
  (haml (:div.views-part-probe ([data-tuna-at (views:keymap-mark probe-keys "named")]
                                [style "inline-size: 200px; block-size: 100px"]))))

(buffers:define-kind probe (content atom) (draw draw-probe))

(define b (buffers:make (buffers:free-name "parts") ""))

(buffers:insert! b 1 (probe '()))

(layout:switch-to-buffer b)

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (probe-element) (car (test-browser:call (lambda () (page-query page ".views-part-probe")))))

(test "a part a mark names is the press's and the click's"
  (set! parts '())
  (test-browser:click! page (probe-element))
  (check-equal? '((press "named") (click "named")) (reverse parts)))

(test "the release of a drag outside the element names the press's part at its start and none at its end, over no part"
  (set! parts '())
  (let* ([box (test-browser:call (lambda () (element-box (probe-element))))]
         [to (make-point (+ (rectangle-x box) 350) (+ (rectangle-y box) 50))])
    (test-browser:drag! page (probe-element) to)
    (check-equal? '(drag "named" #f) (assq 'drag parts))))
