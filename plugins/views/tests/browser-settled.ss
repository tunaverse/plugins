#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (views-test settled))

;; Run before the page's own scripts: while __slow is set, the facts the
;; page posts of a view leave that many frames late, as over a slow
;; network.
(define slow-posts
  (string-append
    "(() => { const plain = window.fetch; window.__slow = 0; window.__late = 0;"
    " const frame = () => new Promise((done) => requestAnimationFrame(done));"
    " window.fetch = (url, options) => {"
    "   if (window.__slow === 0 || !String(url).endsWith('/input') || !String(options?.body).includes('\"type\":\"view\"')) return plain(url, options);"
    "   return (async () => { for (let i = 0; i < window.__slow; i++) await frame(); window.__late++; return plain(url, options); })(); };"
    " })()"))

(define page (test-browser:open (page-options [width 1000] [height 700]) slow-posts))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define v (layout:selected-view))

(define (lines name n) (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota n))))

(views-test/settled:settle! page (views:id v))

;; The facts a page tells of a view it has just been shown may bring it
;; another screen. On their way for more frames than the page takes to
;; go quiet, they are the case a count of quiet frames gets wrong.
(test "settle! does not return while facts the page told are on their way, nor before what they bring is applied; after it nothing more is told or drawn"
  (layout:switch-to-buffer (buffers:make (buffers:free-name "first") (lines "first" 2000)))
  (views-test/settled:settle! page (views:id v))
  (evaluate "window.__slow = 5; window.__late = 0; true")
  (layout:switch-to-buffer (buffers:make (buffers:free-name "second") (lines "second" 2000)))
  (views-test/settled:settle! page (views:id v))
  (check (> (evaluate "window.__late") 0))
  (evaluate "window.__slow = 0; true")
  (let ([after (evaluate "window.__activity()")])
    (evaluate "(async () => { for (let i = 0; i < 10; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()")
    (test-runner:wait-for-batch)
    (test-browser:wait-for-applied page)
    (check-equal? after (evaluate "window.__activity()"))))
