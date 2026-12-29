#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (haml) (buffers) (commands) (keys) (layout) (tables) (views) (views-test settled))

(define page (test-browser:open (page-options [width 400] [height 700])))

(define doubles 0)
(commands:define-command (count-double) "Counts a double click." (set! doubles (+ doubles 1)))
(tables:define-table taps)
(keys:bind! taps "<double-mouse-1>" count-double)
(for-each (lambda (key) (keys:bind! taps key keys:ignore)) '("<down-mouse-1>" "<mouse-1>" "<double-down-mouse-1>"))

(define (draw-target node view)
  (haml (:div ([id "target"] [data-tuna-at (views:keymap-mark taps)] [style "inline-size: 300px; block-size: 60px"]) "tap here")))

(buffers:define-kind target (content atom) (draw draw-target))

(define b (buffers:make (buffers:free-name "target") "a\n\nb\n"))
(buffers:insert! b 2 (target '()))
(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (evaluate js) (views-test/settled:evaluate page js))

;; The events of a finger's tap as WebKit sends them, each a first click.
;; CDP's touches go through Chromium, which counts them itself.
(define (webkit-tap! dx)
  (evaluate
    (format
      "(() => { const e = document.getElementById('target'); const r = e.getBoundingClientRect(); const at = { bubbles: true, cancelable: true, clientX: r.left + ~a, clientY: r.top + 10, button: 0 };
         const touch = { ...at, pointerType: 'touch', isPrimary: true, pointerId: 2 };
         e.dispatchEvent(new PointerEvent('pointerdown', touch)); e.dispatchEvent(new PointerEvent('pointerup', touch));
         e.dispatchEvent(new MouseEvent('mousedown', { ...at, buttons: 1, detail: 1 })); e.dispatchEvent(new MouseEvent('mouseup', { ...at, detail: 1 })); return true; })()"
      dx)))

(test "two taps of a finger at one place, counted by WebKit as two first clicks, are a double click"
  (webkit-tap! 20)
  (webkit-tap! 22)
  (test-browser:press! page "C-g")
  (check-equal? 1 doubles))

(test "two taps apart are two clicks"
  (let ([had doubles])
    (webkit-tap! 200)
    (webkit-tap! 20)
    (webkit-tap! 200)
    (test-browser:press! page "C-g")
    (check-equal? had doubles)))
