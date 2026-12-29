#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document)
        (editing) (views-test settled))

(define page (test-browser:open (page-options [width 400] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "labels") "top line\nset add {\n  body\n} {\nbottom line\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define doc (buffers:document b))

(define (place needle)
  (let ([text (buffers:text-between doc 0 (document:length doc))])
    (let loop ([i 0])
      (if (string=? needle (substring text i (+ i (string-length needle))))
          (document:position doc i (document:unit characters))
          (loop (+ i 1))))))

(define opening (+ (place "{") 1))
(define closing (place "} {"))
(define after-fold (+ closing 1))
(define bottom (place "bottom"))

(define label
  (apply string-append
    (map (lambda (i) (string-append "word" (number->string i) " ")) (iota 40))))

(views:fold! v opening closing label)
(views:set-point! v 1)
(test-browser:wait-for-applied page)
(settle!)

(define (key! k)
  (test-browser:press! page k)
  (settle!)
  (views:point v))

(define (box selector)
  (evaluate (string-append "(() => { const e = document.querySelector('" selector "'); const r = e.getClientRects();"
                           " return [r.length, e.closest('.view-lines').scrollWidth, e.closest('.view-lines').clientWidth,"
                           " r[0].x + 3, r[0].y + r[0].height / 2]; })()")))

(test "a long label wraps with its line, which runs no wider than the view"
  (let ([at (box ".view-fold-label")])
    (check (> (vector-ref at 0) 2))
    (check (<= (vector-ref at 1) (+ (vector-ref at 2) 1)))))

(test "C-n and C-p move row by row past a label's rows to the text around it, and C-f steps over the fold at once"
  (views:set-point! v 1)
  (settle!)
  (let down ([seen (list 1)] [n 0])
    (let ([p (key! "C-n")])
      (if (and (< n 8) (< p bottom) (> p (car seen)))
          (down (cons p seen) (+ n 1))
          (begin
            (check-equal? bottom p)
            (check (for-all (lambda (q) (not (< opening q closing))) seen))))))
  (let up ([last bottom] [n 0])
    (let ([p (key! "C-p")])
      (if (and (< n 8) (< p last) (> p 1))
          (up p (+ n 1))
          (check-equal? 1 p))))
  (views:set-point! v opening)
  (settle!)
  (check-equal? closing (key! "C-f"))
  (check-equal? opening (key! "C-b")))

(test "a press on the label opens the fold"
  (views:set-point! v 1)
  (settle!)
  (let ([at (box ".view-fold-label")])
    (for-each
      (lambda (type)
        (test-browser:call
          (lambda ()
            (cdp-call (page-session page) "Input.dispatchMouseEvent"
              (list (cons "type" type) (cons "x" (inexact (vector-ref at 3))) (cons "y" (inexact (vector-ref at 4)))
                    (cons "button" (if (string=? type "mouseMoved") "none" "left"))
                    (cons "clickCount" (if (string=? type "mouseMoved") 0 1)))))))
      '("mouseMoved" "mousePressed" "mouseReleased")))
  (test-runner:wait-until (lambda () (not (views:folded? v (+ opening 1)))))
  (check-equal? opening (views:point v)))

;; The events of a finger's taps as WebKit sends them, each a first
;; click. CDP's touches go through Chromium, which counts them itself.
;; One script sends them, so that they come within the time of a double tap.
(define (webkit-taps! y . xs)
  (evaluate
    (format
      "(() => { for (const x of [~{~a,~}]) { const e = document.elementFromPoint(x, ~a); const at = { bubbles: true, cancelable: true, clientX: x, clientY: ~a, button: 0 };
         const touch = { ...at, pointerType: 'touch', isPrimary: true, pointerId: 2 };
         e.dispatchEvent(new PointerEvent('pointerdown', touch)); e.dispatchEvent(new PointerEvent('pointerup', touch));
         e.dispatchEvent(new MouseEvent('mousedown', { ...at, buttons: 1, detail: 1 })); e.dispatchEvent(new MouseEvent('mouseup', { ...at, detail: 1 })); } return true; })()"
      xs y y)))

(define (folded-again!)
  (views:fold! v opening closing label)
  (views:set-point! v 1)
  (settle!)
  ;; A tap soon after one near it counts as a second click.
  (evaluate "new Promise((done) => setTimeout(() => done(true), 600))"))

(define (label-spot)
  (let ([at (box ".view-fold-label")])
    (values (vector-ref at 3) (vector-ref at 4))))

(define (opened!)
  (test-runner:wait-until (lambda () (not (views:folded? v (+ opening 1)))))
  (test-browser:press! page "C-g")
  (settle!))

(test "a finger's tap on the label opens the fold"
  (folded-again!)
  (let-values ([(x y) (label-spot)])
    (webkit-taps! y x))
  (opened!)
  (check-equal? opening (views:point v)))

(test "a double tap on the label leaves the fold open"
  (folded-again!)
  (let-values ([(x y) (label-spot)])
    (webkit-taps! y x)
    (opened!)
    (webkit-taps! y x))
  (test-browser:press! page "C-g")
  (settle!)
  (check (not (views:folded? v (+ opening 1)))))

(test "where the page edits no text, a tap on the label counted as a second click, after one beside it, opens the fold"
  (advice-add! views:input-state (lambda (next view client) 'off))
  (folded-again!)
  (let-values ([(x y) (label-spot)])
    (webkit-taps! y (- x 14) x))
  (opened!)
  (check (not (views:folded? v (+ opening 1)))))
