#!tuna
(plugin (views-test settled))
(import (tuna) (test-browser) (cdp) (cdp page))

;; A check made while the page's facts are on their way would see a
;; screen not yet drawn for them, and a check after a time would pass or
;; fail by how fast the screen came. Every ask brings the page a screen
;; whose scroller counts it, and the scroller tells within a frame of a
;; screen, so the page is quiet once two frames passed in which no facts
;; went, no screen came and no post was unanswered, and the screen after
;; its last ask is applied. A post a test's relay holds is the test's to
;; send, and is not waited for. Facts that ask nothing may bring a
;; screen too, which only Tuna knows is coming: settle! asks it.
(define install-js
  (string-append
    "(() => { if (window.__settled) return true;"
    " const counts = new Map(); const asked = new Map(); const plain = window.fetch;"
    " let screens = 0; let flying = 0;"
    " const asks = (view) => document.getElementById('view-' + view)?.getAttribute('asks');"
    " window.fetch = (url, options) => {"
    "   if (!String(url).endsWith('/input') || !options?.body) return plain(url, options);"
    "   try { const event = JSON.parse(options.body).report;"
    "     if (event?.type === 'view') {"
    "       counts.set(event.id, (counts.get(event.id) ?? 0) + 1);"
    "       if (event.ask) asked.set(event.id, asks(event.id)); } }"
    "   catch (e) {}"
    "   flying++; const sent = plain(url, options); const landed = () => { flying--; }; sent.then(landed, landed); return sent; };"
    " const frame = () => new Promise((done) => requestAnimationFrame(done));"
    " const screen = () => new Promise((done) => document.addEventListener('datastar-fetch', function f(e) {"
    "   if (e.detail?.type === 'datastar-patch-elements') { document.removeEventListener('datastar-fetch', f); done(); } }));"
    " document.addEventListener('datastar-fetch', (e) => { if (e.detail?.type === 'datastar-patch-elements') screens++; });"
    " window.__reportsSent = (view) => counts.get(view) ?? 0;"
    " window.__activity = () => screens + [...counts.values()].reduce((a, n) => a + n, 0);"
    " window.__settled = async (view) => {"
    "   for (let i = 0; i < 1000; i++) {"
    "     const before = window.__activity();"
    "     await frame(); await frame();"
    "     if (flying > (window.__relay?.held.length ?? 0) || window.__activity() !== before) continue;"
    "     const want = asked.get(view);"
    "     if (want === undefined || asks(view) !== want) return true;"
    "     await screen(); }"
    "   throw new Error('the asks were never answered'); };"
    " return true; })()"))

(define (evaluate page js)
  (unless (string? js)
    (assertion-violation 'views-test/settled:evaluate "not a string" js))
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer)
       => (lambda (details) (assertion-violation 'views-test/settled:evaluate "the page's script raised" js (cdr details)))]
      [else (let ([value (assoc "value" (cdr (assoc "result" answer)))]) (and value (cdr value)))])))

(define %passes 100)

;; One pass: Tuna has run what the page posted and the page has applied
;; what Tuna drew; then the page is quiet; then Tuna again, for facts the
;; page told meanwhile. The page is settled when that last wait brought
;; it nothing.
(define (settle! page view)
  (unless (and (fixnum? view) (fx>= view 0))
    (assertion-violation 'views-test/settled:settle! "not a view's number" view))
  (let loop ([pass 0])
    (when (fx= pass %passes)
      (assertion-violation 'views-test/settled:settle! "the page did not settle" view %passes))
    (test-browser:wait-for-applied page)
    (let ([quiet (evaluate page (format "window.__settled(~a).then(() => window.__activity())" view))])
      (test-browser:wait-for-applied page)
      (unless (eqv? quiet (evaluate page "window.__activity()"))
        (loop (fx+ pass 1))))))
