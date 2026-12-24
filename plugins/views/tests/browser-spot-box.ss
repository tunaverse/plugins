#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (keys) (views) (layout) (buffers) (web-test relay))

(keys:bind! keys:global "<drag-mouse-1>" keys:ignore)

(define page (test-browser:open (page-options [width 800] [height 500]) web-test/relay:script))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

;; The kind's element carries no mark, so the innermost mark of a point
;; on it is its node's element, which lays out no box of its own.
(define (draw-block node view)
  (haml (:div.spot-box-block ([style "inline-size: 200px; block-size: 100px"]))))

(buffers:define-kind block (content atom) (draw draw-block))

(define b (buffers:make (buffers:free-name "boxes") "above\n\nbelow\n"))

(buffers:insert! b 7 (block '()))

(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (block-box) (test-browser:call (lambda () (element-box (car (page-query page ".spot-box-block"))))))

(define (mouse! type x y buttons)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))
              (cons "button" (if (and (fx= buttons 0) (string=? type "mouseMoved")) "none" "left"))
              (cons "buttons" buttons) (cons "clickCount" (if (string=? type "mouseMoved") 0 1)))))))

(define (posts) (evaluate "window.__relay.log.length"))

;; A field of the first pointer event of ACTION posted since FROM, as
;; JSON text, "undefined" for a field it lacks, and #f while none is
;; posted.
(define (posted from action field)
  (evaluate
    (format (string-append "(() => { const e = window.__relay.log.slice(~a).map((b) => JSON.parse(b).event)"
                           ".find((e) => e && e.type === 'pointer' && e.action === '~a');"
                           " return e === undefined ? false : String(JSON.stringify(e.~a)); })()")
            from action field)))

(define (wait-posted from action field)
  (test-runner:wait-until (lambda () (posted from action field)))
  (posted from action field))

(test "a press on an element whose innermost mark lays out no box of its own tells its share of what the mark holds, and a move inside it is past no edge"
  (let* ([r (block-box)] [from (posts)]
         [x (+ (rectangle-x r) 50)] [y (+ (rectangle-y r) 75)])
    (mouse! "mouseMoved" x y 0)
    (mouse! "mousePressed" x y 1)
    (check-equal? "[0.25,0.75]" (wait-posted from "down" "in"))
    (check (char=? #\n (string-ref (wait-posted from "down" "at") 2)))
    (mouse! "mouseMoved" (+ x 30) y 1)
    (check-equal? "undefined" (wait-posted from "move" "out"))
    (mouse! "mouseMoved" (+ x 30) (+ (rectangle-y r) (rectangle-height r) 30) 1)
    (mouse! "mouseReleased" (+ x 30) (+ (rectangle-y r) (rectangle-height r) 30) 0)
    (wait-posted from "up" "at")
    (test-browser:wait-for-applied page)))
