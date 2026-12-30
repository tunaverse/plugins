#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (houses) (houses list) (houses store) (houses zillow) (houses-test shown)
        (map) (map-test page) (design-tokens) (ui) (codicons) (buffers) (views) (layout) (options) (minibuffer)
        (completion) (command-picker))

(houses-test/shown:homes!)

(define page (houses-test/shown:browser))

(define (js expression) (houses-test/shown:js page expression))

(define (wait-for expression) (houses-test/shown:wait-for page expression))

(define (labels) (js "[...document.querySelectorAll('.map-point')].map((p) => p.textContent).sort().join(' ')"))

(define (current-label)
  (js "document.querySelector('.map-point[data-current]')?.textContent ?? ''"))

(define (addresses)
  (js "[...document.querySelectorAll('.houses-row [data-column=\"address\"]')].map((a) => a.textContent.trim()).join('; ')"))

(define within-view
  "[...document.querySelectorAll('.houses-list, .houses-list *')].every((e) => e.getBoundingClientRect().right <= document.documentElement.clientWidth + 1)")

(override-set! houses/zillow:send
  (lambda (body) (values 200 "{\"result\":{\"structuredContent\":{\"result\":\"An account\"}}}")))

(houses-test/shown:resize! page 1400 800)
(houses-test/shown:open-list! page)

(test "the page stands beside the list and the map under it, with a point a home labelled with its price"
  (wait-for "document.querySelectorAll('.map-point').length === 3 && document.querySelector('.map-point[data-current]') !== null")
  (check-equal? "$200k $300k $400k" (labels))
  (check-equal? #t
    (js "(() => { const box = (s) => document.querySelector(s).getBoundingClientRect();
           const list = box('.houses-list').left, page = box('.view:has(.houses-page)'), map = box('tuna-map');
           return page.left > list && map.left >= page.left - 1 && map.top >= page.bottom - 1; })()"))
  (check-equal? #t (js within-view)))

(test "the page and the map's current point follow point in the list"
  (check-equal? "$200k" (current-label))
  (test-browser:press! page "<down>")
  (wait-for "document.querySelector('.houses-page .houses-address').textContent.trim() === '20 N Alder Ct'")
  (wait-for "document.querySelector('.map-point[data-current]')?.textContent === '$300k'")
  (test-browser:press! page "<up>")
  (wait-for "document.querySelector('.map-point[data-current]')?.textContent === '$200k'"))

(test "with the map beside it, a row still says what is not known with ?"
  (check-equal? #t
    (js "(() => { const marks = [...document.querySelectorAll('.houses-cell[data-unknown]')];
           return marks.some((c) => c.textContent.trim() === '?') && marks.every((c) => c.getBoundingClientRect().width > 0); })()")))

(test "x takes the home from the list and the map at once, and u puts it back"
  (test-browser:press! page "x")
  (wait-for "document.querySelectorAll('.houses-row').length === 2 && document.querySelectorAll('.map-point').length === 2")
  (check-equal? "$300k $400k" (labels))
  (test-browser:press! page "u")
  (wait-for "document.querySelectorAll('.houses-row').length === 3 && document.querySelectorAll('.map-point').length === 3"))

(test "a click on a heading sorts by it, and again the other way around"
  (houses-test/shown:click! page ".houses-heading[data-column=\"price\"]")
  (wait-for "document.querySelector('.houses-heading[aria-sort=\"descending\"]') !== null")
  (wait-for "document.querySelector('.houses-heading[aria-sort] [data-icon-set]').getBoundingClientRect().width > 0")
  (check-equal? "31 E Cedar Rd; 20 N Alder Ct; 12 N Birch Ln" (addresses))
  (houses-test/shown:click! page ".houses-heading[data-column=\"price\"]")
  (wait-for "document.querySelector('.houses-heading[aria-sort=\"ascending\"]') !== null")
  (check-equal? "12 N Birch Ln; 20 N Alder Ct; 31 E Cedar Rd" (addresses)))

(test "in a wide view every row's cells stand under their headings"
  (houses-test/shown:resize! page 2200 800)
  (wait-for "getComputedStyle(document.querySelector('.houses-columns')).display === 'grid'")
  (check-equal? #t
    (js "['price', 'beds', 'sqft', 'garage', 'address'].every((column) => {
           const left = (e) => e.getBoundingClientRect().left;
           const heading = left(document.querySelector(`.houses-heading[data-column=\"${column}\"]`));
           return [...document.querySelectorAll(`.houses-cell[data-column=\"${column}\"]`)].every((c) => Math.abs(left(c) - heading) < 1); })")))

(test "on a phone the list stands alone, and no part of a row is wider than the screen"
  (test-browser:press! page "q")
  (wait-for "document.querySelector('.houses-list') === null")
  (houses-test/shown:resize! page 390 800)
  (houses-test/shown:open-list! page)
  (wait-for "document.documentElement.clientWidth === 390")
  (check-equal? 0 (js "document.querySelectorAll('tuna-map, .houses-page').length"))
  (check-equal? #t (js within-view))
  (check-equal? #t (js "[...document.querySelectorAll('.houses-heading')].every((h) => h.scrollWidth <= h.clientWidth)")))

(test "a filter that names no column is reported as a problem, which wraps"
  (test-browser:press! page "/")
  (wait-for "document.querySelector('.houses-terms[data-editing]') !== null")
  (test-browser:type! page "garge:1")
  (wait-for "document.querySelector('.houses-filter-field').textContent.includes('garge:1')")
  (wait-for "document.querySelector('.houses-note[data-problem]') !== null")
  (check-equal? #t
    (js "(() => { const note = getComputedStyle(document.querySelector('.houses-note[data-problem]'));
           return note.whiteSpace === 'normal' && note.color !== getComputedStyle(document.querySelector('.houses-list')).color; })()")))
