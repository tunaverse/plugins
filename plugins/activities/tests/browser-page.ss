#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (activities) (activities store) (activities list) (activities page) (activities-test files) (activities-test shown)
        (map) (map-test page) (design-tokens) (ui) (codicons) (buffers) (views) (layout) (options) (tables) (minibuffer) (completion) (command-picker))

(putenv "TZ" "UTC")
(activities-test/files:register! 1)

(define run (activities-test/shown:import! "run.lst" (activities-test/shown:run (activities-test/shown:at 8) 4000)))
(define other (activities-test/shown:import! "other.lst" (cons '(name . "A name far longer than the column that the list has for it to stand in") (activities-test/shown:run (activities-test/shown:at 600) 1000))))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (wait-for expression) (test-runner:wait-until (lambda () (eq? #t (js expression))) (lambda () (js "document.querySelector('.activities-page, .activities-list')?.innerText ?? null"))))

(define (applied!) (test-user:settle) (test-browser:wait-for-applied page))

(define (resize! width height)
  (map-test/page:cdp page "Emulation.setDeviceMetricsOverride"
    `(("width" . ,width) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))

(define (move! x y) (map-test/page:cdp page "Input.dispatchMouseEvent" `(("type" . "mouseMoved") ("x" . ,x) ("y" . ,y))))

(define (middle selector share)
  (let ([v (js (format "(() => { const b = document.querySelector('~a').getBoundingClientRect(); return [b.x + b.width * ~a, b.y + b.height / 2]; })()" selector (inexact share)))])
    (values (vector-ref v 0) (vector-ref v 1))))

(define (point-at! selector share) (let-values ([(x y) (middle selector share)]) (move! x y)))

(test-browser:press! page "M-x")
(test-browser:type! page "activities:show")
(test-browser:press! page "RET")
(wait-for "document.querySelectorAll('.activities-row').length === 2")
(wait-for "document.querySelectorAll('.activities-route path').length === 2")

(define (edges part)
  (js (format "['date', 'sport', 'name', 'distance', 'time', 'pace'].every((name) => {
                 const of = (e) => { const b = e.getBoundingClientRect(); return b.~a; };
                 const heading = of(document.querySelector('.activities-columns .activities-' + name));
                 return [...document.querySelectorAll('.activities-row .activities-' + name)].every((cell) => Math.abs(of(cell) - heading) < 1); })" part)))

(test "every row's cells stand under their headings, however long its name"
  (check-equal? #t (edges "left"))
  (check-equal? #t (edges "right"))
  (check-equal? #t (js "[...document.querySelectorAll('.activities-row')].every((row) => row.getBoundingClientRect().height === 28)")))

(test "a narrow view has rows of two lines and no headings, and nothing wider than itself"
  (resize! 390 800)
  (wait-for "document.querySelector('.activities-columns') === null")
  (check-equal? #t
    (js "[...document.querySelectorAll('.activities-row')].every((row) => {
           const of = (name) => row.querySelector('.activities-' + name).getBoundingClientRect();
           return of('distance').top >= of('name').bottom - 1 && of('date').right <= 390 && of('pace').right <= 390; })"))
  (check-equal? #t (js "document.querySelector('.view:has(.activities-list)').shadowRoot.querySelector('#scroller').scrollWidth <= 390"))
  (resize! 1000 800)
  (wait-for "document.querySelector('.activities-columns') !== null"))

(test "a click on a row shows its page, with the map beside the graphs as high as the view"
  (test-browser:click! page (car (reverse (test-browser:call (lambda () (page-query page ".activities-row"))))))
  (wait-for "document.querySelector('.activities-head h1')?.textContent === 'Morning run'")
  (map-test/page:wait page "document.querySelector('tuna-map .map-point') !== null && document.querySelector('tuna-map .maplibregl-ctrl-attrib') !== null")
  (check-equal? #t
    (js "(() => { const of = (s) => document.querySelector(s).getBoundingClientRect(), map = of('tuna-map'), view = of('.view:has(.activities-page)');
                  return map.left >= of('.activities-main').right - 2 && Math.abs(map.height - view.height) < 2; })()")))

(define (shown-value series)
  (js (format "(() => { const graph = document.querySelector('[data-series=\"~a\"]'), rest = graph.querySelector('.activities-resting'), at = graph.querySelector('.activities-at-cursor');
                 return getComputedStyle(at).display === 'none' ? rest.textContent : JSON.parse(getComputedStyle(at, '::before').content); })()" series)))

(define (marker) (js "(() => { const b = document.querySelector('.map-marker')?.getBoundingClientRect(); return b ? [b.x + b.width / 2, b.y + b.height / 2] : null; })()"))

(define graph "[data-series=\"speed\"] .activities-plot")

(define (place-text) (js "(() => { const e = document.querySelector('.activities-place'); return getComputedStyle(e).display === 'none' ? null : JSON.parse(getComputedStyle(e, '::before').content); })()"))

(test "pointing at a graph shows the values there in every graph and the place on the map, and leaving it the figures at rest"
  (check-equal? "150" (shown-value "heart-rate"))
  (check-equal? 'null (marker))
  (point-at! graph 1/2)
  (wait-for "document.querySelector('.map-marker') !== null")
  (check-equal? "6.00 km   38:20" (place-text))
  ;; The 200th sample, whose heart rate is 140 and the rest of 200 by 20.
  (check-equal? "140" (shown-value "heart-rate"))
  (let ([before (marker)])
    (point-at! graph 1/4)
    (test-runner:wait-until (lambda () (not (equal? before (marker))))))
  (point-at! ".activities-head h1" 1/2)
  (wait-for "document.querySelector('.map-marker') === null")
  (check-equal? "150" (shown-value "heart-rate"))
  (check-equal? 'null (place-text)))

(test "a screen that comes while the pointer rests on a graph leaves its values"
  (point-at! graph 1/2)
  (wait-for "document.querySelector('.map-marker') !== null")
  (activities/page:set-axis! (activities-test/shown:page) 'time)
  (applied!)
  (wait-for "document.querySelector('tuna-activity').getAttribute('axis') === 'time'")
  (check (string? (place-text)))
  (activities/page:set-axis! (activities-test/shown:page) 'distance)
  (applied!)
  (check-equal? "140" (shown-value "heart-rate"))
  (point-at! ".activities-head h1" 1/2))

(test "pointing at the track on the map moves the cursor of the graphs"
  (test-browser:press! page "<right> <right> <right> <right>")
  (wait-for "document.querySelector('.map-marker') !== null")
  (let ([at (marker)] [text (place-text)])
    (test-browser:press! page "C-g")
    (wait-for "document.querySelector('.map-marker') === null")
    (move! (vector-ref at 0) (vector-ref at 1))
    (wait-for "document.querySelector('.map-marker') !== null")
    (check (string? (place-text)))
    (point-at! ".activities-head h1" 1/2)))

(define (lap-colours) (js "[...document.querySelectorAll('tr[data-lap]')].map((r) => getComputedStyle(r).backgroundColor)"))

(define (bar-colours) (js "[...document.querySelectorAll('.activities-laps-plot > i')].map((r) => getComputedStyle(r, '::before').backgroundColor)"))

(test "pointing at a lap in the table marks it in the strip too, and n marks it as pointing does"
  (let ([rows (lap-colours)] [bars (bar-colours)])
    (js "document.querySelector('.activities-laps').scrollIntoView(), true")
    (point-at! "tr[data-lap=\"1\"]" 1/2)
    (test-runner:wait-until (lambda () (not (equal? bars (bar-colours)))))
    (let ([pointed (bar-colours)])
      (check-equal? (vector-ref bars 0) (vector-ref pointed 0))
      (check (not (equal? (vector-ref rows 1) (vector-ref (lap-colours) 1))))
      (point-at! ".activities-notes" 1/2)
      (test-runner:wait-until (lambda () (equal? bars (bar-colours))))
      (test-browser:press! page "n n")
      (test-runner:wait-until (lambda () (equal? pointed (bar-colours))))
      (test-browser:press! page "C-g"))))

(test "in a narrow view the map stands between the figures and the graphs, and nothing is wider than the view"
  (resize! 390 800)
  (test-runner:wait-until
    (lambda ()
      (eq? #t (js "(() => { const of = (s) => document.querySelector(s).getBoundingClientRect(), map = of('.activities-map');
                            return of('.activities-figures').bottom <= map.top && map.bottom <= of('.activities-graphs').top; })()"))))
  (check-equal? #t (js "[...document.querySelectorAll('.activities-page *')].every((e) => e.closest('tuna-map, svg') || e.getBoundingClientRect().right <= 391)"))
  (check-equal? '#("none" "inline") (js "['many', 'few'].map((name) => getComputedStyle(document.querySelector('.activities-axis span.activities-' + name)).display.replace('block', 'inline'))"))
  (resize! 1000 800))

(test "the notes are written where they stand, by a click"
  (js "document.querySelector('.activities-none').scrollIntoView(), true")
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".activities-none button")))))
  (test-browser:type! page "Cold & wet")
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".activities-note-keys button")))))
  (wait-for "document.querySelector('.activities-note-keys') === null")
  (check-equal? "Cold & wet" (activities/store:activity-notes (activities/store:activity (activities/store:activity-id run)))))

(define scroller "document.querySelector('.view:has(.activities-page)').shadowRoot.querySelector('#scroller')")

(test "M-> scrolls the page to its end, and M-< to its start"
  (test-browser:press! page "M-<")
  (wait-for (format "~a.scrollTop === 0" scroller))
  (test-browser:press! page "M->")
  (wait-for (format "~a.scrollTop > 0 && ~a.scrollTop >= ~a.scrollHeight - ~a.clientHeight - 1" scroller scroller scroller scroller))
  (test-browser:press! page "M-<")
  (wait-for (format "~a.scrollTop === 0" scroller)))

(define hike (activities-test/shown:import! "hike.lst" (cons '(name . "Hike") (activities-test/shown:run (activities-test/shown:at 900) 10400))))

(test "times along the axis stand apart at every width"
  (test-browser:press! page "q")
  (wait-for "document.querySelector('.activities-title')?.textContent.trim() === 'Hike'")
  (test-browser:press! page "M-< RET")
  (wait-for "document.querySelector('.activities-head h1')?.textContent === 'Hike'")
  (test-browser:press! page "t")
  (wait-for "document.querySelector('tuna-activity').getAttribute('axis') === 'time'")
  (check-equal? '()
    (filter values
      (map (lambda (width)
             (resize! width 800)
             (wait-for (format "document.documentElement.clientWidth === ~a" width))
             (and (not (eq? #t (js "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => {
                                      const marks = [...document.querySelectorAll('.activities-axis .activities-plot > span')]
                                        .filter((e) => getComputedStyle(e).display !== 'none').map((e) => e.getBoundingClientRect());
                                      done(marks.length > 1 && marks.every((b, i) => i === 0 || b.left > marks[i - 1].right + 3)); })))")))
                  width))
        '(390 485 505 525 700 820 870 925 1000 1600))))
  (resize! 1000 800))

(test "on a phone the status line keeps the list's name whole and the menu's button"
  (test-browser:press! page "q")
  (wait-for "document.querySelector('.activities-list') !== null")
  (resize! 390 800)
  (test-runner:wait-until (lambda () (eq? #t (js "document.querySelector('.activities-columns') === null"))))
  (check-equal? '#(#t 1)
    (js "(() => { const name = document.querySelector('.layout-view.selected [data-segment=\"status-line:buffer-name\"]');
                  return [name.scrollWidth <= name.clientWidth, [...document.querySelectorAll('.activities-buttons button')].filter((e) => e.checkVisibility()).length]; })()"))
  (resize! 1000 800))

(test "the filter's icon stands whole, in the middle of its row"
  (test-browser:press! page "/")
  (wait-for "document.querySelector('.activities-filter') !== null")
  (check-equal? #t
    (js "(() => { const row = document.querySelector('.activities-filter').getBoundingClientRect(),
                        icon = document.querySelector('.activities-filter-field > [data-icon-set]').getBoundingClientRect();
                  return icon.height <= row.height && Math.abs(icon.y + icon.height / 2 - row.y - row.height / 2) < 1; })()"))
  (test-browser:press! page "C-g"))
