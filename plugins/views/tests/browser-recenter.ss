(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (tables) (editing) (echo-area)
        (status-line) (minibuffer) (web))

(define page (test-browser:open (page-options [width 1200] [height 900] [color-scheme (color-scheme light)])))

(define b (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (px text) (string->number (substring text 0 (- (string-length text) 2))))

(define (rows-around-point)
  (test-browser:call
    (lambda ()
      (let* ([view (car (page-query page (format "#view-~a" (views:id v))))]
             [cursor (car (page-query page (format "#view-~a .primary" (views:id v))))]
             [line (px (element-style view "--views-line-height"))]
             [box (element-box view)]
             [top (+ (rectangle-y box) (px (element-style view "padding-top")))]
             [bottom (- (+ (rectangle-y box) (rectangle-height box)) (px (element-style view "padding-bottom")))]
             [c (element-box cursor)])
        (list (exact (round (/ (- (rectangle-y c) top) line)))
              (exact (round (/ (- bottom (+ (rectangle-y c) (rectangle-height c))) line))))))))

(views:set-point! v (document:line-start (buffers:document b) 150))
(test-browser:wait-for-applied page)

(test "with a number C-l puts point on that row from the top, or from the bottom when negative, as the page lays the view out"
  (test-browser:press! page "C-u 2 C-l")
  (check-equal? 2 (car (rows-around-point)))
  (test-browser:press! page "C-u - 2 C-l")
  (check-equal? 1 (cadr (rows-around-point)))
  (test-browser:press! page "C-u 0 C-l")
  (check-equal? 0 (car (rows-around-point))))

(test "a row asked for inside the scroll margin is the first row outside it"
  (options:set! views:scroll-margin 3)
  (test-browser:press! page "C-u 1 C-l")
  (check-equal? 3 (car (rows-around-point)))
  (test-browser:press! page "M-- C-l")
  (check-equal? 3 (cadr (rows-around-point))))

(test "C-l's cycle keeps point's place outside the scroll margin at the top and the bottom, as a number does"
  (test-browser:press! page "C-g C-l C-l")
  (check-equal? 3 (car (rows-around-point)))
  (test-browser:press! page "C-l")
  (check-equal? 3 (cadr (rows-around-point))))

(buffers:define-layer tall-rows)

(tables:set! views:span-properties 'tall (lambda (v) '(("style" . "font-size: 250%"))))

(test "C-u N C-l counts the rows M-r counts, where a row is taller than the others"
  (let ([doc (buffers:document b)])
    (buffers:set-spans! (buffers:layer b tall-rows) 0 (document:length doc)
      (map (lambda (line) (list (document:line-start doc line) (- (document:line-start doc (+ line 1)) 1) '((tall . #t)))) '(143 155)))
    (test-browser:press! page "C-u 1 2 C-l")
    (let ([p (views:point v)])
      (test-browser:press! page "C-u 1 2 M-r")
      (check-equal? p (views:point v))
      (test-browser:press! page "C-u - 4 C-l")
      (test-browser:press! page "C-u - 4 M-r")
      (check-equal? p (views:point v)))))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

;; The scrolling box is the page's own, in the shadow root of the view's
;; element, so a length set there stays through the screens that follow.
(define (set-line-length! value)
  (evaluate (format "(() => { const s = document.getElementById('view-~a').shadowRoot.getElementById('scroller').style; ~a; return true })()" (views:id v)
                    (if value (format "s.setProperty('--views-line-height', '~a')" value) "s.removeProperty('--views-line-height')"))))

(define (line-length)
  (evaluate (format "getComputedStyle(document.getElementById('view-~a').shadowRoot.getElementById('scroller')).getPropertyValue('--views-line-height')" (views:id v))))

(define probed '())

;; A key's screen can be applied before the page's answer has moved
;; point, so point is read only once the answer has come. A wait that
;; fails gives no answer, which is not an answer that names no place.
(define (note-probe next client who ask)
  (let ([answer (guard (e [(error? e) (set! probed (cons 'failed probed)) (raise e)])
                  (next client who ask))])
    (set! probed (cons (if (assoc "at" answer) 'place 'none) probed))
    answer))

(define (move-to-row! row)
  (let ([before (length probed)])
    (test-browser:press! page (format "C-u ~a M-r" row))
    (test-runner:wait-until (lambda () (> (length probed) before)))
    (test-browser:wait-for-applied page)
    (list (views:point v) (car probed))))

(test "M-r counts in the length of the view's lines, and where the view gives none the page answers with no place and point stays"
  (advice-add! web:await note-probe)
  (let* ([fourth (move-to-row! 4)] [ninth (move-to-row! 9)])
    (check-equal? '(place place) (list (cadr fourth) (cadr ninth)))
    (check (not (= (car fourth) (car ninth))))
    (set-line-length! "0px")
    (check-equal? (list (list (car ninth) 'none) "0px") (list (move-to-row! 4) (line-length)))
    (set-line-length! #f)
    (check-equal? fourth (move-to-row! 4)))
  (advice-remove! web:await note-probe))

(define (probe-answer unit)
  (let* ([id (format "view-~a" (views:id v))] [c (test-browser:client page)]
         [answer (web:await c 'probe-answer
                   (lambda (q)
                     (web:call-page! c "tunaProbe"
                       `(("q" . ,q) ("from" . ,id) ("in" . ,id) ("at" . "start") ("off" . 4) ("unit" . ,unit)))))])
    (if (assoc "at" answer) 'place 'none)))

(test "a probe told a length that is not a number of pixels names no place"
  (evaluate (format "(() => { document.getElementById('view-~a').shadowRoot.getElementById('scroller').style.setProperty('--recenter-test-line', '1lh'); return true })()" (views:id v)))
  (check-equal? '(place none) (map probe-answer '("--views-line-height" "--recenter-test-line"))))
