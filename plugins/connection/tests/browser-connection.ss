#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables) (design-tokens) (codicons)
        (layout) (echo-area) (ui) (status-bar) (connection) (processes) (runs))

;; The network a test cannot reach: this script, run before the page's
;; own, stands between the page and its fetches. A refused link fails
;; every request, as a Tuna that stopped does once the test has cut the
;; stream; a silent one answers nothing and closes nothing; at a gateway
;; one a proxy answers for a Tuna it cannot reach.
(define network
  (string-append
    "(() => {"
    " const plain = window.fetch;"
    " const link = window.__link = { state: 'up', probes: 0, answered: 0, hidden: false, screens: 0, stream: null };"
    " window.fetch = (url, options) => {"
    "   const probe = String(url).endsWith('/upload/connection');"
    "   link.plain = (...request) => plain(...request);"
    "   if (probe) link.probes++;"
    "   if (link.state === 'gateway') return Promise.resolve(new Response('', { status: 502 }));"
    "   if (link.state === 'refused') return Promise.reject(new TypeError('refused'));"
    "   if (link.state === 'silent') return new Promise((resolve, reject) =>"
    "     options.signal?.addEventListener('abort', () => reject(new DOMException('aborted', 'AbortError'))));"
    "   const sent = plain(url, options);"
    "   if (probe) sent.then(() => link.answered++, () => {});"
    "   if (!String(url).includes('/screen')) return sent;"
    "   return sent.then((response) => {"
    "     const reader = response.body.getReader();"
    "     const body = new ReadableStream({"
    "       start(controller) {"
    "         link.stream = { cut: () => { reader.cancel(); controller.error(new TypeError('cut')); } };"
    "         const pump = () => reader.read().then(({ done, value }) => {"
    "           if (done) { try { controller.close(); } catch {} return; }"
    "           controller.enqueue(value); return pump(); }, (e) => { try { controller.error(e); } catch {} });"
    "         pump(); },"
    "       cancel(reason) { return reader.cancel(reason); } });"
    "     return new Response(body, { status: response.status, headers: response.headers }); }); };"
    " const clock = performance.now.bind(performance);"
    " link.ahead = 0; performance.now = () => clock() + link.ahead;"
    " const every = setInterval.bind(window), stop = clearInterval.bind(window);"
    " link.intervals = new Set();"
    " window.setInterval = (...timer) => { const id = every(...timer); link.intervals.add(id); return id; };"
    " window.clearInterval = (id) => { link.intervals.delete(id); stop(id); };"
    " Object.defineProperty(Document.prototype, 'hidden', { get: () => link.hidden });"
    " document.addEventListener('datastar-fetch', (e) => { if (e.detail.type === 'datastar-patch-elements') link.screens++; });"
    " })()"))

(tables:set! status-bar:segments connection:status (status-bar:right 30))

(define (open-page width)
  (test-browser:open (page-options [width width] [height 800] [color-scheme (color-scheme light)]) network))

(define near (open-page 1000))

(define far (open-page 1000))

;; A probe is answered once this handler returns, on a server thread, so
;; a sleep here is time added to the trip of the page that sent it.
(define added (make-eq-hashtable))

(define (add! page milliseconds)
  (hashtable-set! added (test-browser:client page) milliseconds))

(tables:set! web:upload-handlers "connection"
  (lambda (client bytes)
    (let ([ms (hashtable-ref added client 0)])
      (sleep (make-time 'time-duration (* ms 1000000) 0)))))

(define (evaluate page js)
  (let* ([answer (test-browser:call
                   (lambda ()
                     (cdp-call (page-session page) "Runtime.evaluate"
                       (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))]
         [thrown (assoc "exceptionDetails" answer)])
    (when thrown
      (error 'evaluate "the page's script threw" js (cdr thrown)))
    (let ([value (assoc "value" (cdr (assoc "result" answer)))])
      (and value (cdr value)))))

(define (state page) (evaluate page "document.querySelector('.connection').dataset.state"))

(define (number page)
  (string->number (evaluate page "document.querySelector('.connection-value').textContent")))

(define (seen page)
  (evaluate page
    "[...document.querySelectorAll('.connection > span:not(.connection-hidden)')]
       .filter((e) => getComputedStyle(e).display !== 'none' && getComputedStyle(e).visibility !== 'hidden')
       .map((e) => e.className.includes('icon') ? e.firstChild.dataset.icon : e.innerText.replace(/\\s+/g, ' ').replace('Trip to Tuna: ', '').trim())
       .join(' ')"))

(define (announced page) (evaluate page "document.querySelector('.connection-announcement').textContent"))

(define (colour page) (evaluate page "getComputedStyle(document.querySelector('.connection')).color"))

(define (title page)
  (evaluate page
    "(() => { document.querySelector('tuna-connection').dispatchEvent(new PointerEvent('pointerenter'));
              return document.querySelector('.connection').title; })()"))

;; A page shown again from the back button asks at once, so a test need not
;; wait out the page's period. The browser's online event would do so too,
;; but it opens the stream again, whose posts are trips with nothing added.
(define (probe! page)
  (evaluate page
    "(async () => { const n = __link.answered; dispatchEvent(new PageTransitionEvent('pageshow', {persisted: true}));
       while (__link.answered === n) await new Promise((r) => setTimeout(r, 5)); return true; })()"))

(define (probes! page count)
  (do ([i 0 (+ i 1)]) ((= i count)) (probe! page)))

(define (link! page state) (evaluate page (format "__link.state = '~a'; true" state)))

(define (between low high) (lambda (v) (and v (<= low v high))))

(define (wait-number page low high)
  (test-runner:wait-until (lambda () ((between low high) (number page))) (lambda () (number page))))

(define (icon-off-centre page)
  (evaluate page
    "(() => { const row = document.querySelector('[data-segment$=\"status\"]').getBoundingClientRect();
              const icon = [...document.querySelectorAll('.connection-icon')]
                .find((e) => getComputedStyle(e).display !== 'none' && getComputedStyle(e).visibility !== 'hidden')
                .firstChild.getBoundingClientRect();
              return Math.abs((icon.top + icon.bottom) / 2 - (row.top + row.bottom) / 2) + Math.max(0, icon.height - 18); })()"))

(define (segment-width page)
  (evaluate page "document.querySelector('[data-segment$=\"status\"]').getBoundingClientRect().width"))

(test "a connected page shows an icon and its trip, and each page its own"
  (add! near 40)
  (add! far 150)
  (probes! near 5)
  (probes! far 5)
  (wait-number near 39 60)
  (wait-number far 149 170)
  (check-equal? '("ok" "slow") (list (state near) (state far)))
  (check-equal? (format "pulse ~a ms" (number near)) (seen near))
  (check-equal? (format "warning ~a ms" (number far)) (seen far))
  (check (not (equal? (colour near) (colour far))))
  (check (< (icon-off-centre near) 2))
  (check (< (icon-off-centre far) 2))
  ;; Two digits and three.
  (check (< (abs (- (segment-width near) (segment-width far))) .5)))

(test "a delay added to the trip is shown within a few milliseconds, and one slow trip among five does not move the number"
  (add! near 60)
  (probes! near 5)
  (wait-number near 59 72)
  (add! near 400)
  (probes! near 1)
  (add! near 60)
  (check (<= 59 (number near) 72)))

(test "the number turns to the warning above 100 ms and stays until 80, and each change is announced once"
  (add! near 130)
  (probes! near 3)
  (test-runner:wait-until (lambda () (equal? "slow" (state near))))
  (check-equal? "Connection to Tuna is slow" (announced near))
  (add! near 90)
  (probes! near 5)
  (wait-number near 89 99)
  (check-equal? "slow" (state near))
  (add! near 50)
  (probes! near 5)
  (wait-number near 49 70)
  (check-equal? "ok" (state near))
  (check-equal? "Connection to Tuna is no longer slow" (announced near)))

(test "the tooltip says in one sentence what the number is, with the usual and the slowest"
  (let ([said (title near)])
    (check-equal? (format "A trip from this page to Tuna and back takes ~a ms; in the last 5 minutes it was usually " (number near))
                  (substring said 0 (string-length (format "A trip from this page to Tuna and back takes ~a ms; in the last 5 minutes it was usually " (number near)))))
    (check (evaluate near (format "/usually \\d+ ms and at worst 4\\d\\d ms\\.$/.test(~s)" said)))))

(test "measuring draws no screen"
  (test-browser:wait-for-applied near)
  (let ([count "document.querySelector('main#screen').dataset.count + '/' + __link.screens"])
    (let ([before (evaluate near count)])
      (probes! near 10)
      (test-runner:wait-for-batch)
      (check-equal? before (evaluate near count)))))

;; What the page draws anew with each trip would hide a morph that put the
;; host back as drawn, so the test looks at what is written once: the
;; tooltip and the last announcement.
(define (written-once page)
  (list (evaluate page "document.querySelector('.connection').title") (announced page)))

(test "a morph of the bar leaves the segment as the page has it"
  (evaluate near "document.querySelector('.connection').__kept = true")
  (title near)
  (let ([once (written-once near)])
    (ui:define-segment other (show (lambda (client) "another")))
    (tables:set! status-bar:segments other (status-bar:right 40))
    (echo-area:message! "The bar is drawn again")
    (test-browser:wait-for-applied near)
    (test-runner:wait-until (lambda () (evaluate near "document.querySelectorAll('.status-bar-segment').length === 2")))
    (check-equal? #t (evaluate near "document.querySelector('.connection').__kept === true"))
    (check-equal? 1 (evaluate near "document.querySelectorAll('.connection').length"))
    (check-equal? once (written-once near))
    (check-equal? "ok" (state near))
    (tables:remove! status-bar:segments other)))

(test "a page whose requests fail and whose stream ends says at once that it is reconnecting, counts, and returns once a screen comes"
  (link! near 'refused)
  (evaluate near "__link.stream.cut(); true")
  (test-runner:wait-until (lambda () (equal? "lost" (state near))))
  (check-equal? "debug-disconnect Reconnecting 0:00" (seen near))
  (check (< (icon-off-centre near) 2))
  (check-equal? "Connection to Tuna lost" (announced near))
  (test-runner:wait-until (lambda () (equal? "debug-disconnect Reconnecting 0:02" (seen near))) (lambda () (seen near)))
  (check-equal? "Connection to Tuna lost" (announced near))
  (check (evaluate near (format "/^This page has had no connection to Tuna for 0:0\\d, and what you type now may be lost\\.$/.test(~s)" (title near))))
  (check-equal? "ok" (state far))
  (link! near 'up)
  (test-runner:wait-until (lambda () (equal? "ok" (state near))) (lambda () (seen near)))
  (check-equal? "Connected to Tuna again" (announced near)))

(test "a proxy that answers for a Tuna it cannot reach is not taken for Tuna"
  (link! near 'gateway)
  (evaluate near "dispatchEvent(new PageTransitionEvent('pageshow', {persisted: true})); true")
  (test-runner:wait-until (lambda () (equal? "lost" (state near))))
  (link! near 'up)
  (test-runner:wait-until (lambda () (equal? "ok" (state near)))))

;; A Tuna that restarted knows none of its old pages, as this one knows
;; no page that has said goodbye: it answers the next stream with the
;; script that reloads the page.
(test "a page Tuna no longer knows stays lost until it has reloaded, and then returns by itself"
  (let ([page (open-page 1000)])
    (test-runner:wait-until (lambda () (equal? "ok" (state page))))
    (evaluate page
      "(() => { const c = document.querySelector('.connection');
                new MutationObserver(() => sessionStorage.seen = (sessionStorage.seen ?? '') + c.dataset.state + ' ')
                  .observe(c, { attributes: true, attributeFilter: ['data-state'] });
                __link.kept = true; return true; })()")
    (link! page 'refused)
    (evaluate page "__link.stream.cut(); true")
    (test-runner:wait-until (lambda () (equal? "lost" (state page))))
    (evaluate page
      "__link.plain('/goodbye', { method: 'POST', body: JSON.stringify({ client: document.body.getAttribute('data-tuna-client') }) }).then(() => true)")
    (link! page 'up)
    (test-runner:wait-until
      (lambda () (evaluate page "window.__link?.kept !== true && document.querySelector('.connection')?.dataset.state === 'ok'")))
    (check-equal? "lost " (evaluate page "sessionStorage.seen"))))

;; Three fast trips and two slow ones show the fast; once the fast are past
;; the window, what is left is slow, with no new trip. The clock moves and
;; the screen arrives in one turn, so nothing looks at the trips between.
(test "a link that returns slow says that it is connected again, and nothing over it"
  (let ([page (open-page 1000)])
    (add! page 40)
    (probes! page 3)
    (evaluate page "__link.ahead += 70000; true")
    (add! page 150)
    (probes! page 2)
    (wait-number page 39 60)
    (check-equal? "ok" (state page))
    (evaluate page
      "(() => { window.__said = [];
                new MutationObserver((records) => records.forEach((r) => r.addedNodes.forEach((n) => __said.push(n.textContent))))
                  .observe(document.querySelector('.connection-announcement'), { childList: true });
                return true; })()")
    (link! page 'refused)
    (evaluate page "__link.stream.cut(); true")
    (test-runner:wait-until (lambda () (equal? "lost" (state page))))
    (evaluate page
      "(() => { __link.ahead += 10000; __link.state = 'up';
                const elements = document.getElementById('tuna-title').outerHTML;
                document.dispatchEvent(new CustomEvent('datastar-fetch',
                  { detail: { type: 'datastar-patch-elements', el: document.body, argsRaw: { elements } } }));
                return true; })()")
    (check-equal? "slow" (state page))
    (check-equal? "Connection to Tuna lost / Connected to Tuna again" (evaluate page "__said.join(' / ')"))))

(test "a segment taken off the page while lost stops counting"
  (let ([page (open-page 1000)])
    (test-runner:wait-until (lambda () (equal? "ok" (state page))))
    (check-equal? 0 (evaluate page "__link.intervals.size"))
    (link! page 'refused)
    (evaluate page "__link.stream.cut(); true")
    (test-runner:wait-until (lambda () (equal? "lost" (state page))))
    (check-equal? 1 (evaluate page "__link.intervals.size"))
    (evaluate page "document.querySelector('tuna-connection').remove(); true")
    (check-equal? 0 (evaluate page "__link.intervals.size"))))

(test "the icons of the slow and the lost states are fetched before either has been shown"
  (let ([page (open-page 1000)])
    (test-runner:wait-until (lambda () (equal? "ok" (state page))))
    (test-runner:wait-until
      (lambda ()
        (evaluate page
          "['/warning.svg', '/debug-disconnect.svg'].every((file) =>
             performance.getEntriesByType('resource').some((e) => e.name.endsWith(file)))")))))

(test "a link that goes silent is found within the patience, and its return within seconds"
  (probe! near)
  (link! near 'silent)
  (evaluate near "dispatchEvent(new PageTransitionEvent('pageshow', {persisted: true})); true")
  (check-equal? "ok" (state near))
  (test-runner:wait-until (lambda () (equal? "lost" (state near))))
  (link! near 'up)
  (test-runner:wait-until (lambda () (equal? "ok" (state near)))))

(test "a hidden page sends nothing, and asks again as soon as it is shown"
  (probe! near)
  (evaluate near "__link.hidden = true; document.dispatchEvent(new Event('visibilitychange')); true")
  ;; Longer than the period after which a shown page asks.
  (let ([before (evaluate near "__link.probes")])
    (evaluate near "new Promise((r) => setTimeout(r, 17000)).then(() => true)")
    (check-equal? before (evaluate near "__link.probes"))
    (evaluate near "__link.hidden = false; document.dispatchEvent(new Event('visibilitychange')); true")
    (test-runner:wait-until (lambda () (= (+ before 1) (evaluate near "__link.probes"))))))

(test "an idle page asks once in each period, whatever else it fetches"
  (let ([before (evaluate far "__link.probes")])
    (evaluate far
      "new Promise((r) => { const other = setInterval(() => fetch('/web/tuna.js'), 4000);
                            setTimeout(() => { clearInterval(other); r(true); }, 16000); })")
    (check (<= 1 (- (evaluate far "__link.probes") before) 2))))

(test "a request left from a loss that is over does not tell of another"
  (let ([page (open-page 1000)])
    (test-runner:wait-until (lambda () (equal? "ok" (state page))))
    (evaluate page "(() => { window.__said = []; new MutationObserver((rs) => rs.forEach((r) => r.addedNodes.forEach((n) => __said.push(n.textContent)))).observe(document.querySelector('.connection-announcement'), {childList: true}); return true; })()")
    (link! page 'silent)
    (evaluate page "dispatchEvent(new PageTransitionEvent('pageshow', {persisted: true})); true")
    (evaluate page "__link.stream.cut(); __link.state = 'up'; true")
    (evaluate page "new Promise((r) => setTimeout(r, 9000)).then(() => true)")
    (check-equal? "Connection to Tuna lost / Connected to Tuna again" (evaluate page "__said.join(' / ')"))))

(test "a page whose first stream fails once is connected by the next, with nothing new on its screen"
  (let ([page (test-browser:open (page-options [width 1000] [height 800])
                (string-append network ";(() => { const f = window.fetch; let once = true; window.fetch = (u, o) => { if (once && String(u).includes('/screen')) { once = false; return new Promise((_, no) => setTimeout(() => no(new TypeError('once')), 1500)); } return f(u, o); }; })()"))])
    (test-runner:wait-until (lambda () (equal? "lost" (state page))))
    (test-runner:wait-until (lambda () (equal? "ok" (state page))))))

;; The browser of an app whose pages have an address of its own may time none.
(test "where the browser times no request there is no icon, and what is typed sends none of its own"
  (let ([page (test-browser:open (page-options [width 1000] [height 800])
                (string-append "window.PerformanceObserver = class { observe() {} disconnect() {} };" network))])
    (evaluate page "new Promise((r) => { const f = () => __link.answered ? r(true) : setTimeout(f, 20); f(); })")
    (check-equal? "unknown" (state page))
    (check-equal? "" (seen page))
    (let ([before (evaluate page "__link.answered")])
      (do ([i 0 (+ i 1)]) ((= i 12))
        (evaluate page "document.dispatchEvent(new CustomEvent('datastar-fetch', {detail: {type: 'started', el: document.body, argsRaw: {}}})); new Promise((r) => setTimeout(r, 400)).then(() => true)"))
      (check-equal? before (evaluate page "__link.answered")))
    (check-equal? "unknown" (state page))))

(define (within-bar? page selector)
  (evaluate page
    (format "(() => { const bar = document.querySelector('.status-bar').getBoundingClientRect();
                      const e = document.querySelector('~a').getBoundingClientRect();
                      return e.width > 0 && e.bottom <= bar.bottom + 1 && e.right <= bar.right + 1; })()" selector)))

(define (cut? page selector)
  (evaluate page (format "(() => { const e = document.querySelector('~a'); return e.scrollWidth > e.clientWidth; })()" selector)))

(tables:set! status-bar:segments runs:going (status-bar:right 10))

(define run (runs:start "*a-long-compilation*" "sleep 600" (processes:options [query-on-exit #f])))

(define phone (open-page 390))

(test "on a narrow page with a run going, the connection is seen, connected and lost"
  (probe! phone)
  (test-runner:wait-until (lambda () (equal? "ok" (state phone))))
  (test-runner:wait-until (lambda () (evaluate phone "document.querySelector('[data-segment$=\"going\"]') !== null")))
  (check-equal? #t (within-bar? phone ".connection-value"))
  (check-equal? #f (within-bar? phone "[data-segment$=\"going\"]"))
  (link! phone 'refused)
  (evaluate phone "__link.stream.cut(); true")
  (test-runner:wait-until (lambda () (equal? "lost" (state phone))))
  (check-equal? #t (within-bar? phone ".connection-clock"))
  (check-equal? #f (cut? phone ".connection-word"))
  (link! phone 'up)
  (test-runner:wait-until (lambda () (equal? "ok" (state phone)))))

(test "where the bar's side is narrower than the words, the word is cut and the icon and the time are seen"
  (ui:define-segment leftmost (show (lambda (client) "a left segment")))
  (tables:set! status-bar:segments leftmost (status-bar:left 10))
  (link! phone 'refused)
  (evaluate phone "__link.stream.cut(); true")
  (test-runner:wait-until (lambda () (equal? "lost" (state phone))))
  (evaluate phone "document.querySelector('.status-bar').classList.add('status-bar-two-sided')")
  (check-equal? #t (cut? phone ".connection-word"))
  (check-equal? #t (within-bar? phone ".connection-lost-icon"))
  (check-equal? #t (within-bar? phone ".connection-clock"))
  (link! phone 'up)
  (runs:stop run))
