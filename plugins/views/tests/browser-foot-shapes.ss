#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (editing) (ask) (tables) (design-tokens)
        (views-test settled) (views-test box) (views-test previews) (views-test text))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)]) views-test/previews:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(options:set! ask:message-writer (lambda (message) (void)))

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view); const foot = view.shadowRoot.getElementById('foot'); return ~a; })()"
                    (views:id v) expression)))

(define first-line 1)

;; LINES lines and the lines of TYPED, which the foot is.
(define (show! lines typed . wrap)
  (let ([b (buffers:make (buffers:free-name "shape") (string-append (views-test/text:lines lines) typed))])
    (set! first-line (+ lines 1))
    (buffers:with-buffer b
      (options:set-local! views:wrap-lines (null? wrap) views:foot-start
        (lambda (view) (document:line-start (buffers:document (views:buffer view)) (+ lines 1)))))
    (layout:switch-to-buffer b)
    (set-point! (end))
    b))

(define (end) (document:length (buffers:document (views:buffer v))))
(define (start) (views-test/text:line-start v first-line))
(define (set-point! p) (views:set-point! v p) (settle!))
(define (press! . keys) (for-each (lambda (k) (test-browser:press! page k)) keys) (settle!))
(define (caret-shown?) (let ([c (views-test/previews:caret page v)]) (and c (vector-ref c 2))))
(define (offset) (view-js "box.scrollTop"))
(define (at-end?) (view-js "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))
(define (scroll-to! js) (view-js (format "(box.scrollTop = ~a, true)" js)) (settle!))

(define (resize! width height)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
  (settle!))

(test "a window too low for both parts keeps the part with the cursor in sight"
  (show! 100 "one\ntwo\nthree\nfour")
  (for-each
    (lambda (height)
      (resize! 1000 height)
      (set-point! (end))
      (check (caret-shown?))
      (check-equal? (list height #t) (list height (view-js "caretOf(view).getBoundingClientRect().bottom <= view.getBoundingClientRect().bottom + 1")))
      (set-point! (views-test/text:line-start v 50))
      (check (caret-shown?))
      (check-equal? (list height #t) (list height (view-js "caretOf(view).getBoundingClientRect().bottom <= foot.getBoundingClientRect().top + 1"))))
    '(120 60 40 24))
  (resize! 1000 600))

(test "a window that changes size, as when a keyboard opens, leaves a view at its end where the foot changes with it"
  (show! 100 (views-test/text:lines 40))
  (scroll-to! "box.scrollHeight")
  (check (at-end?))
  (resize! 1000 300)
  (check (at-end?))
  (check (caret-shown?))
  (resize! 1000 600)
  (check (at-end?))
  (check (caret-shown?)))

(test "a long line of the foot that does not wrap scrolls sideways in the foot alone, with nothing of it left of where text starts"
  (show! 100 (make-string 3000 #\x) 'nowrap)
  (check (caret-shown?))
  (check-equal? #t (view-js "foot.scrollLeft > 1000 && box.scrollLeft === 0"))
  (check-equal? #t (view-js "(() => { const c = caretOf(view).getBoundingClientRect(); const f = foot.getBoundingClientRect(); return c.left >= f.left && c.right <= f.right; })()"))
  (check-equal? "foot-strip" (view-js "(() => { const f = foot.getBoundingClientRect(); return view.shadowRoot.elementFromPoint(f.left + 3, f.top + 5).id; })()"))
  (press! "C-a")
  (check-equal? 0 (view-js "foot.scrollLeft"))
  (check-equal? (start) (views:point v)))

(test "wrapped text of the foot is as wide as the text above"
  (show! 100 (apply string-append (make-list 60 "some words ")))
  (check-equal? #t (view-js "view.children[1].getBoundingClientRect().width === view.children[3].getBoundingClientRect().width"))
  (check (> (view-js "foot.clientHeight") 30))
  (check (caret-shown?)))

(test "larger text scales the foot with the rest"
  (let ([b (show! 100 "one\ntwo")])
    (let ([before (view-js "foot.offsetHeight")])
      (views:set-text-scale! b 4)
      (settle!)
      (check (> (view-js "foot.offsetHeight") (* 1.8 before)))
      (check (caret-shown?)))))

(define (click! x-js y-js)
  (let ([at (view-js (format "[~a, ~a]" x-js y-js))])
    (test-browser:call
      (lambda ()
        (let ([p (make-point (vector-ref at 0) (vector-ref at 1))])
          (page-drag! page p p)))))
  (test-browser:wait-for-applied page)
  (settle!))

(define (line-of-point) (document:line (buffers:document (views:buffer v)) (views:point v)))

(test "a click goes where it lands in either part, beside the text too, though rows of the part above lie under the foot"
  (show! 100 "one\ntwo")
  (scroll-to! "900")
  (click! "box.getBoundingClientRect().left + 30" "box.getBoundingClientRect().bottom - 5")
  (check-equal? (line-of-point) (view-js "(() => { const b = box.getBoundingClientRect(); return +[...view.children[1].querySelectorAll('.line')].find((l) => l.getBoundingClientRect().bottom > b.bottom - 5).textContent.slice(5); })()"))
  (click! "view.children[3].children[0].getBoundingClientRect().left + 15" "view.children[3].children[0].getBoundingClientRect().top + 5")
  (check-equal? 101 (line-of-point))
  (click! "foot.getBoundingClientRect().left + 2" "view.children[3].children[1].getBoundingClientRect().top + 5")
  (check-equal? (list 102 0) (list (line-of-point) (- (views:point v) (views-test/text:line-start v 102))))
  (set-point! (views-test/text:line-start v 60))
  (click! "foot.getBoundingClientRect().left + 2" "view.children[3].children[1].getBoundingClientRect().top + 5")
  (check-equal? 102 (line-of-point)))

(test "a click under the last row of a short part above goes to that row, whichever part is edited"
  (show! 3 "one\ntwo")
  (click! "box.getBoundingClientRect().left + 200" "box.getBoundingClientRect().bottom - 20")
  (check-equal? 3 (- (line-of-point) 0))
  (click! "box.getBoundingClientRect().left + 200" "box.getBoundingClientRect().bottom - 20")
  (check-equal? 3 (line-of-point)))

(define (output! b text) (buffers:insert! b (start) text) (set! first-line (+ first-line 1)))

(test "a view that tails, typed in at the foot, keeps its end as output comes in, and not once a hand has scrolled it back"
  (let* ([b (show! 200 "")] [lines 200])
    (define (write-lines! n)
      (do ([k 0 (+ k 1)]) ((= k n))
        (set! lines (+ lines 1))
        (buffers:with-buffer b
          (options:set-local! views:foot-start
            (let ([n lines]) (lambda (view) (document:line-start (buffers:document (views:buffer view)) (+ n 1))))))
        (output! b "more\n")
        (set-point! (end))))
    (buffers:with-buffer b (options:set-local! views:tail #t))
    (press! "C-l")
    (check (at-end?))
    (write-lines! 5)
    (check (at-end?))
    (press! "h" "i")
    (write-lines! 2)
    (check (at-end?))
    (press! "M-v")
    (check (not (at-end?)))
    (let ([top (offset)])
      (write-lines! 2)
      (press! "x")
      (check-equal? top (offset)))
    (scroll-to! "box.scrollHeight")
    (write-lines! 2)
    (check (at-end?))
    (scroll-to! "500")
    (write-lines! 2)
    (press! "y")
    (check-equal? 500 (offset))
    (press! "C-l")
    (check (at-end?))
    (write-lines! 2)
    (check (at-end?))))

(test "the foot that grows while a hand holds the scroll bar above takes no room from it until it lets go"
  (let ([b (show! 300 "one")])
    (scroll-to! "1000")
    (view-js "(() => { const r = box.getBoundingClientRect(); box.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, composed: true, clientX: r.right - 2, clientY: r.top + 5 })); window.__held = box.offsetHeight; return true; })()")
    (buffers:insert! b (views:point v) "\ntwo\nthree\nfour")
    (set-point! (end))
    (check-equal? #t (view-js "box.offsetHeight === window.__held && box.scrollTop === 1000"))
    (check (caret-shown?))
    (view-js "window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true }))")
    (settle!)
    (check-equal? '(#t 1000) (list (view-js "box.offsetHeight < window.__held && Math.abs(foot.getBoundingClientRect().bottom - view.getBoundingClientRect().bottom) < 1") (offset)))))

(define (numbers view client start end)
  (let ([doc (buffers:document (views:buffer view))])
    (map (lambda (line) (list (document:line-start doc line) (number->string line)))
         (let loop ([line (document:line doc start)])
           (if (> line (document:line doc (- end 1))) '() (cons line (loop (+ line 1))))))))

(test "gutter cells stand beside their lines in both parts"
  (show! 100 "one\ntwo")
  (tables:set! views:gutter-sources numbers (views:gutter-column 1 "numbers" 4))
  (settle!)
  (check-equal? '#("101" "102")
    (view-js "[...view.children[3].querySelectorAll('.line')].filter((l) => { const c = l.querySelector('.view-gutter-cell').getBoundingClientRect(); const r = l.getBoundingClientRect(); return Math.abs(c.top - r.top) < 2 && c.right <= r.left + 1; }).map((l) => l.querySelector('.view-gutter-cell').textContent)"))
  (check-equal? #t (view-js "view.children[1].getBoundingClientRect().left === view.children[3].getBoundingClientRect().left"))
  (tables:remove! views:gutter-sources numbers)
  (check-equal? '#() (views-test/previews:errors page)))
