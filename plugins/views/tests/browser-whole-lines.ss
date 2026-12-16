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

;; Each line here is a row of the view some fifty rows of text tall. The
;; page asks for rows by the mean height of those it has measured, which
;; at the buffer's start are the short ones.
(test "a page that scrolls from short lines into many lines drawn whole is never drawn more than a screen may hold, shows no gap at rest, and asks no more once it rests"
  (let* ([b (buffers:make (buffers:free-name "long after short") (string-append (short-lines 100) (long-lines views-test/one-line:text 200)))]
         [v (show! b)] [largest (html-size v)] [most 0])
    (check (not (blank? v)))
    (do ([k 0 (+ k 1)]) ((= k 12))
      (do ([j 0 (+ j 1)]) ((= j 5)) (wheel! v 300))
      (rest! v)
      (set! largest (max largest (html-size v)))
      (set! most (max most (long-rows v)))
      (check (not (blank? v))))
    (check (< 0 most 20))
    (check (< largest (* 1024 1024)))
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

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
