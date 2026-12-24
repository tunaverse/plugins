#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (options) (views rows) (web-test relay) (views-test settled) (views-test box) (views-test reader)
        (views-test one-line))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (show! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (settle! v)
    v))

(define (view-js v expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

;; Whether any stand-in for rows not drawn shows inside the view's box.
(define (blank? v)
  (view-js v (string-append "(() => { const box = scrollBox(view).getBoundingClientRect();"
                            " return [view.children[0], view.children[2]].some((s) => { const r = s.getBoundingClientRect();"
                            "   return +s.dataset.tunaCount > 0 && r.height > 0 && r.bottom > box.top + 1 && r.top < box.bottom - 1; }); })()")))

(define (html-size v) (view-js v "view.outerHTML.length"))

(define (asks v) (view-js v "Number(view.getAttribute('asks'))"))

(define (long-rows v) (view-js v "[...view.querySelectorAll('.line')].filter((l) => l.textContent.length > 1000).length"))

(define (wheel! v dy)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id v)))))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 200)) 0 dy)))))

(define (rest! v)
  (view-js v (string-append "(async () => { for (let last = -1; scrollBox(view).scrollTop !== last;) { last = scrollBox(view).scrollTop;"
                            "   for (let i = 0; i < 5; i++) await new Promise((done) => requestAnimationFrame(done)); } return true; })()"))
  (settle! v))

(define (frames! n)
  (evaluate (format "(async () => { for (let i = 0; i < ~a; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()" n)))

(define (long-lines text-of count)
  (apply string-append (map (lambda (i) (string-append (text-of (- wrap-whole-length 100)) "\n")) (iota count))))

(define (short-lines n)
  (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota n))))

;; The most lines drawn whole the view held, and the most its HTML came
;; to, after any change to what the page holds since WATCH! was called:
;; every screen is counted, not only the one the page rests with.
(define (watch! v)
  (evaluate (format (string-append
                      "(() => { window.__most = { rows: 0, size: 0 };"
                      " window.__watch?.disconnect();"
                      " window.__watch = new MutationObserver(() => { const view = document.getElementById('view-~a'); if (view === null) return;"
                      "   const rows = [...view.querySelectorAll('.line')].filter((l) => l.textContent.length > 1000).length;"
                      "   window.__most = { rows: Math.max(window.__most.rows, rows), size: Math.max(window.__most.size, view.outerHTML.length) }; });"
                      " window.__watch.observe(document.body, { childList: true, subtree: true }); return true; })()")
                    (views:id v))))

(define (most-watched name) (cdr (assoc name (evaluate "window.__most"))))

;; Each line here is a row of the view some fifty rows of text tall. The
;; page asks for rows by the mean height of those it has measured, which
;; at the buffer's start are the short ones.
(test "a page that scrolls from short lines into many lines drawn whole is never drawn more than a screen may hold, shows no gap at rest, and asks no more once it rests"
  (let* ([b (buffers:make (buffers:free-name "long after short") (string-append (short-lines 100) (long-lines views-test/one-line:text 200)))]
         [v (show! b)] [largest (html-size v)] [most 0])
    (check (not (blank? v)))
    (watch! v)
    (do ([k 0 (+ k 1)]) ((= k 12))
      (do ([j 0 (+ j 1)]) ((= j 5)) (wheel! v 300))
      (rest! v)
      (set! largest (max largest (html-size v)))
      (set! most (max most (long-rows v)))
      (check (not (blank? v))))
    (check (< 0 most 20))
    (check (< largest (* 1024 1024)))
    (check (< (most-watched "rows") 20))
    (check (< (most-watched "size") (* 1024 1024)))
    (evaluate "window.__watch.disconnect()")
    (let ([asked (asks v)] [told (evaluate (format "window.__reportsSent(~a)" (views:id v)))])
      (frames! 30)
      (test-browser:wait-for-applied page)
      (check-equal? (list asked told) (list (asks v) (evaluate (format "window.__reportsSent(~a)" (views:id v))))))
    (buffers:kill! b)))

;; Three positions a cell: a view's length of such text holds three
;; times the positions its cells would, more than one ask adds.
(define (marked n)
  (let ([p (open-output-string)])
    (do ([i 0 (+ i 3)]) ((>= i n)) (put-string p "a\x301;\x302;"))
    (substring (get-output-string p) 0 n)))

(test "a page whose text holds more positions a view length than one ask adds asks until what it needs is drawn, and then no more"
  (let* ([b (buffers:make (buffers:free-name "marked") (long-lines marked 60))] [v (show! b)])
    (check (not (blank? v)))
    (do ([j 0 (+ j 1)]) ((= j 6)) (wheel! v 300))
    (rest! v)
    (check (not (blank? v)))
    (check (< (asks v) 20))
    (let ([asked (asks v)])
      (frames! 30)
      (test-browser:wait-for-applied page)
      (check-equal? asked (asks v)))
    (buffers:kill! b)))

;; Four hundred short lines are more than the page asks for at the
;; buffer's start, so its first asks meet no long line, and the ask
;; that first does comes from a page that has been let all it asked.
;; An ask adds two of these lines each side of what its page holds.
(test "a page whose first asks met only short lines is drawn, on no screen of a scroll into lines drawn whole, more of them than it rests with and one ask adds"
  (let* ([b (buffers:make (buffers:free-name "long far after short") (string-append (short-lines 400) (long-lines views-test/one-line:text 200)))]
         [v (show! b)] [resting 0])
    (check-equal? 0 (long-rows v))
    (watch! v)
    (do ([k 0 (+ k 1)]) ((= k 30))
      (do ([j 0 (+ j 1)]) ((= j 5)) (wheel! v 300))
      (rest! v)
      (set! resting (max resting (long-rows v)))
      (check (not (blank? v))))
    (check (< 0 resting 20))
    (check (<= (most-watched "rows") (+ resting 4)))
    (check (< (most-watched "size") (* 1024 1024)))
    (evaluate "window.__watch.disconnect()")
    (buffers:kill! b)))

;; The page has scrolled, so it has asked for the rows around line 60,
;; and the lines are put among the rows that ask holds.
(test "a hundred lines drawn whole put by one edit among the rows a page asked for are drawn it, on every screen, no more of them than it rests with and one ask adds, and it rests with no gap"
  (let* ([b (buffers:make (buffers:free-name "pasted into an ask") (short-lines 400))] [v (show! b)])
    (do ([j 0 (+ j 1)]) ((= j 4)) (wheel! v 300))
    (rest! v)
    (check (< 0 (asks v)))
    (watch! v)
    (buffers:insert! b (document:line-start (buffers:document b) 70) (long-lines views-test/one-line:text 100))
    (test-browser:wait-for-applied page)
    (rest! v)
    (check (not (blank? v)))
    (check (< 0 (long-rows v) 20))
    (check (<= (most-watched "rows") (+ (long-rows v) 4)))
    (check (< (most-watched "size") (* 1024 1024)))
    (evaluate "window.__watch.disconnect()")
    (buffers:kill! b)))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
