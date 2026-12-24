#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (options) (layout) (views) (buffers) (document) (terminal))

(define page (test-browser:open (page-options [width 800] [height 500])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(options:set! terminal:shell '("bash" "--norc" "--noprofile"))
(options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))

(define t (terminal:start #f))
(layout:switch-to-buffer t)

(define (text) (buffers:text-between (buffers:document t) 0 (document:length (buffers:document t))))

(define (holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

;; Whether the browser was left the wheel, as a listener on the window
;; sees it after every listener on the way.
(evaluate "(() => { window.__wheels = []; window.addEventListener('wheel', (e) => window.__wheels.push(e.defaultPrevented)); return true })()")

(define (wheel! shift?)
  (let ([at (evaluate "(() => { const r = document.querySelector('.terminal-screen').getBoundingClientRect(); return [Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)] })()")])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (list (cons "type" "mouseWheel") (cons "x" (vector-ref at 0)) (cons "y" (vector-ref at 1))
                (cons "deltaX" 0) (cons "deltaY" 120) (cons "modifiers" (if shift? 8 0))))))))

(test "on an alternate screen the wheel turns reach the program as arrow keys, and with Shift the wheel is the browser's"
  (terminal:send! t "printf '\\e[?1049h'; stty -icanon; cat -v\r")
  (test-runner:wait-until (lambda () (test-browser:call (lambda () (pair? (page-query page ".terminal-screen[data-on\\:wheel]"))))))
  (wheel! #f)
  (test-runner:wait-until (lambda () (holds? (text) "^[[B")))
  (wheel! #t)
  (test-runner:wait-until (lambda () (= 2 (vector-length (evaluate "window.__wheels")))))
  (check-equal? '#(#t #f) (evaluate "window.__wheels")))
