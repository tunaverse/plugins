(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing)
        (faces) (design-tokens) (web-test relay) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "dim") "mmmm\nmmmm\nmmmm\nmmmm\n"))
(buffers:define-layer dim-faces (priority 0))
(layout:switch-to-buffer b)
(define v (layout:selected-view))

(for-each
  (lambda (start face) (buffers:add-span! (buffers:layer b dim-faces) start (+ start 4) (list (cons 'face face))))
  '(6 11 16) (list faces:keyword faces:string faces:comment))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (letter-js line)
  (format "(() => { const t = document.createTreeWalker(document.querySelectorAll('#view-~a .line')[~a], NodeFilter.SHOW_TEXT); let k = 2; for (let n = t.nextNode(); n !== null; n = t.nextNode()) { if (k < n.data.length) { const r = document.createRange(); r.setStart(n, k); r.setEnd(n, k + 1); const b = r.getBoundingClientRect(); return [b.left, b.top, b.width, b.height]; } k -= n.data.length; } })()"
          (views:id v) line))

;; The colour painted in the third letter of LINE that is furthest from
;; the colour behind it, and that one, read back from a picture of the
;; page, less the letter's two edges, where a caret may stand.
(define (letter-colours line)
  (let* ([box (evaluate (letter-js line))]
         [picture (cdp! "Page.captureScreenshot"
                    (cons "clip" (list (cons "x" (+ (vector-ref box 0) (* 0.3 (vector-ref box 2)))) (cons "y" (vector-ref box 1)) (cons "width" (* 0.4 (vector-ref box 2)))
                                       (cons "height" (vector-ref box 3)) (cons "scale" 4))))])
    (map vector->list
      (vector->list
        (evaluate
         (format
          (string-append
            "(async () => { const i = new Image(); i.src = 'data:image/png;base64,~a'; await i.decode();"
            " const c = document.createElement('canvas'); c.width = i.width; c.height = i.height; const x = c.getContext('2d'); x.drawImage(i, 0, 0);"
            " const d = x.getImageData(0, 0, c.width, c.height).data; const back = [d[0], d[1], d[2]]; let found = back; let most = -1;"
            " for (let k = 0; k < d.length; k += 4) { const far = Math.abs(d[k] - back[0]) + Math.abs(d[k + 1] - back[1]) + Math.abs(d[k + 2] - back[2]);"
            "   if (far > most) { most = far; found = [d[k], d[k + 1], d[k + 2]]; } } return [found, back]; })()")
          (cdr (assoc "data" picture))))))))

(define (apart a b) (apply + (map (lambda (x y) (abs (- x y))) a b)))

(define (scheme! scheme)
  (cdp! "Emulation.setEmulatedMedia" (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" scheme))))))

;; The colours of a letter typed in LINE, before Tuna confirms it and
;; after, with SELECT? once Shift and Left have put it in the region.
(define (pending-and-confirmed line select?)
  (let ([at (+ 3 (* 5 line))])
    (views:set-cursor! (car (views:cursors v)) at #f)
    (settle!)
    (evaluate "window.__relay.hold('\"event\"')")
    (test-browser:call
      (lambda ()
        (page-press! page "m")
        (when select? (page-press! page "ArrowLeft" (modifiers shift)))))
    ;; The page takes its text out and back whenever it tells what it shows.
    (evaluate "import('views-layer').then((m) => m.confirmed(() => true))")
    (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
    (let ([pending (letter-colours line)])
      (evaluate "(async () => { const r = window.__relay; r.hold(null); while (r.held.length > 0) await r.send(0); return true; })()")
      (test-runner:wait-until (lambda () (evaluate "(CSS.highlights.get('views-provisional') ?? null) === null")))
      (settle!)
      (let ([confirmed (letter-colours line)])
        (views:set-mark! v #f)
        (buffers:replace! b at (+ at 1) "")
        (settle!)
        (list pending confirmed)))))

;; A comment is the weakest: its own colour is a grey.
(define (check-dimmed scheme select?)
  (scheme! scheme)
  (for-each
    (lambda (line)
      (let* ([found (pending-and-confirmed line select?)] [pending (car found)] [confirmed (cadr found)])
        (check-equal? (list scheme line #t (cadr confirmed))
          (list scheme line (>= (apart (car pending) (car confirmed)) 40) (cadr pending)))))
    '(0 1 2 3)))

(test "a letter Tuna has not confirmed is painted in another colour than when it has, in plain text and in a keyword, a string and a comment, light and dark"
  (check-dimmed "light" #f)
  (check-dimmed "dark" #f))

(test "a letter Tuna has not confirmed that the region holds shows both the region behind it and its own dimmer colour"
  (check-dimmed "light" #t)
  (check-dimmed "dark" #t)
  (check (not (equal? (cadar (pending-and-confirmed 0 #t)) (cadar (pending-and-confirmed 0 #f))))))
