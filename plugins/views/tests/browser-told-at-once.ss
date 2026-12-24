#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (editing) (options) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000)))))

(layout:switch-to-buffer b)

(define id (number->string (views:id (layout:selected-view))))

(evaluate views-test/settled:install-js)

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

(evaluate
  (string-append
    "(() => { window.__frames = 0; window.__marks = [];"
    " const tick = () => { window.__frames++; requestAnimationFrame(tick); }; requestAnimationFrame(tick);"
    " document.addEventListener('datastar-fetch', (e) => {"
    "   if (e.detail?.type === 'datastar-patch-elements') window.__marks.push(['screen', window.__frames]); });"
    " const plain = window.fetch;"
    " window.fetch = (url, options) => {"
    "   try { const event = JSON.parse(options?.body ?? 'null')?.report;"
    "     if (event?.type === 'view' && event.id === " id ") window.__marks.push(['facts', window.__frames]); } catch (e) {}"
    "   return plain(url, options); };"
    " return true; })()"))

(define (frames-before-facts key)
  (settle!)
  (evaluate "(() => { window.__marks = []; return true; })()")
  (test-browser:press! page key)
  (settle!)
  (let loop ([marks (vector->list (evaluate "window.__marks"))] [screen #f] [acc '()])
    (cond
      [(null? marks) (reverse acc)]
      [(equal? "screen" (vector-ref (car marks) 0)) (loop (cdr marks) (vector-ref (car marks) 1) acc)]
      [else (loop (cdr marks) screen (cons (- (vector-ref (car marks) 1) screen) acc))])))

(test "the page tells its facts in the task that carried out a step, with no frame between"
  (check-equal? '(0) (frames-before-facts "C-v")))

(test "the page tells its facts in the task that laid a place, with no frame between"
  (check-equal? '(0) (frames-before-facts "C-l")))

(define (scroll-top) (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" id)))

;; A page that shows a move before Tuna runs it keeps that cursor in view
;; a frame after the key, before any screen: this holds the page that
;; follows screens alone. A key alone says where its move lands, so the
;; page is asked of one with a count.
(test "the page tells where a move by rows lands, and its facts once it kept the cursor in view, each in the task that brought its screen"
  (options:set! views:show-previews? #f)
  (test-browser:press! page "M-<")
  (settle!)
  (let loop ([k 0])
    (test-browser:press! page "C-n")
    (settle!)
    (when (and (< k 100) (zero? (scroll-top))) (loop (+ k 1))))
  (check-equal? '(0 0) (frames-before-facts "M-1 C-n"))
  (check-equal? '(0) (frames-before-facts "C-n")))
