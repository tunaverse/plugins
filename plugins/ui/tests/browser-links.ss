#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (hooks) (commands) (options) (buffers) (views) (layout) (editing) (ui))

(define ended '())

(hooks:add! commands:after-command (lambda (command) (set! ended (cons command ended))))

(commands:define-command (follow) "Follows a link." (void))

(ui:define-link link follow)

(options:set! views:wrap-lines #t)

(define page (test-browser:open (page-options [width 390] [height 700])))

(define words (string-append (make-string 26 #\a) " " (make-string 26 #\b)))

(define b (buffers:make "*links*" (buffers:text '() "Go " (link '() words) "\n\n" (link '() "short") "\n" (link '() "last"))))

(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" js) (cons "returnByValue" #t)))))])
    (vector->list (cdr (assoc "value" (cdr (assoc "result" answer)))))))

;; A space the browser hangs at a row's end has a box of its own, which
;; is not a row.
(define (rows index)
  (map vector->list
       (evaluate (format (string-append "(() => { const rows = [];"
                                        " for (const r of document.querySelectorAll('.ui-link')[~a].getClientRects()) {"
                                        "   const last = rows.at(-1);"
                                        "   if (last && r.top < last[3]) last[2] = Math.max(last[2], r.right); else rows.push([r.left, r.top, r.right, r.bottom]); }"
                                        " return rows; })()")
                         index))))

(define (middle row) (make-point (/ (+ (car row) (caddr row)) 2) (/ (+ (cadr row) (cadddr row)) 2)))

(define (right-of row) (make-point (+ (caddr row) 25) (point-y (middle row))))

(define (text-top)
  (car (evaluate (string-append "(() => { const r = document.createRange(); r.selectNodeContents(document.querySelector('.view-lines .line'));"
                                " return [r.getBoundingClientRect().top]; })()"))))

(define (click-at! at)
  (define (mouse! type buttons)
    (cdp-call (page-session page) "Input.dispatchMouseEvent"
      (list (cons "type" type) (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at))) (cons "button" "left")
            (cons "buttons" buttons) (cons "clickCount" 1))))
  (test-browser:call (lambda () (mouse! "mousePressed" 1) (mouse! "mouseReleased" 0))))

(define (tap-at! at)
  (define (touch! type points) (cdp-call (page-session page) "Input.dispatchTouchEvent" (list (cons "type" type) (cons "touchPoints" points))))
  (test-browser:call
    (lambda ()
      (touch! "touchStart" (vector (list (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at))))))
      (touch! "touchEnd" (vector)))))

;; The command of the release says what the click ran; a press on a link
;; runs none.
(define (ran press! ended? at)
  (views:set-point! (layout:selected-view) 1)
  (test-browser:wait-for-applied page)
  (set! ended '())
  (press! at)
  (test-runner:wait-until (lambda () (or (memq follow ended) (ended?))))
  (test-browser:wait-for-applied page)
  (list (and (memq follow ended) #t) (> (views:point (layout:selected-view)) 1)))

(define (clicked at) (ran click-at! (lambda () (memq editing:mouse-set-point ended)) at))

;; A tap on plain text is the browser's, which places its own caret.
(define (tapped at) (ran tap-at! (lambda () (> (views:point (layout:selected-view)) 1)) at))

(define followed '(#t #f))
(define point-set '(#f #t))

(test "a long link starts on the row of the text before it and breaks between its words"
  (let ([rs (rows 0)])
    (check-equal? 2 (length rs))
    (check (< (cadr (car rs)) (+ (text-top) 10)))
    (check (> (car (car rs)) (car (cadr rs))))))

(test "a click on each row of a link follows it; one on the blank past a row of it, past a link that ends its line, or past one that is all of its line, sets point"
  (check-equal? (list followed followed followed followed) (map (lambda (row) (clicked (middle row))) (apply append (map rows '(0 1 2)))))
  (check-equal? (list point-set point-set point-set point-set)
    (map (lambda (row) (clicked (right-of row))) (apply append (map rows '(0 1 2))))))

(test "a finger does as a click does"
  (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" '(("enabled" . #t)))))
  (check-equal? (list followed followed followed) (map (lambda (row) (tapped (middle row))) (append (rows 0) (rows 1))))
  ;; Two taps as near each other as the rows of a link are one double tap.
  (check-equal? (list point-set point-set point-set)
    (map (lambda (row) (tapped (right-of row))) (list (car (rows 0)) (car (rows 1)) (cadr (rows 0))))))
