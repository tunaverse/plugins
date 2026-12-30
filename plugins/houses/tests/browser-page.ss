#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (houses) (houses list) (houses store) (houses zillow) (houses-test shown)
        (map) (map-test page) (design-tokens) (ui) (codicons) (buffers) (views) (layout) (options) (minibuffer)
        (completion) (command-picker))

(houses-test/shown:homes!)
(houses/store:note! 1 "A note far longer than a phone is wide, about the roof, the gutters, the drive and the fence behind it")

(define page (houses-test/shown:browser))

(define (js expression) (houses-test/shown:js page expression))

(define (wait-for expression) (houses-test/shown:wait-for page expression))

(define (shows address)
  (format "document.querySelector('.houses-header .houses-address')?.textContent.trim() === '~a'" address))

(define (click-address! i)
  (test-browser:click! page (list-ref (test-browser:call (lambda () (page-query page ".houses-row [data-column=\"address\"]"))) i)))

(override-set! houses/zillow:send
  (lambda (body) (values 200 "{\"result\":{\"structuredContent\":{\"result\":\"An account\"}}}")))

(houses-test/shown:resize! page 1400 800)
(houses-test/shown:open-list! page)

(test "a click on a row shows its home on the page beside the list, over the one map"
  (wait-for (shows "12 N Birch Ln"))
  (click-address! 1)
  (wait-for (shows "20 N Alder Ct"))
  (wait-for "document.querySelectorAll('tuna-map .map-point').length === 3")
  (check-equal? 0 (js "document.querySelectorAll('.houses-page tuna-map').length"))
  (check-equal? #t
    (js "document.querySelector('.houses-page').getBoundingClientRect().left >= document.querySelector('.houses-list').closest('.view').getBoundingClientRect().right - 1")))

(test "a photo that does not load takes no more than its place and shows no text"
  (check-equal? #t (js "(() => { const p = document.querySelector('img.houses-photo'); return p.alt === '' && p.naturalWidth === 0; })()")))

(test "the two photos, of the listing and from above, stand side by side and hold the home in the middle"
  (check-equal? #t
    (js "(() => { const [a, b] = [...document.querySelectorAll('.houses-photos figure')].map((f) => f.getBoundingClientRect());
           return Math.abs(a.top - b.top) < 1 && Math.abs(a.height - b.height) < 1 && b.left > a.right; })()"))
  (check-equal? #t
    (js "(() => { const box = document.querySelector('.houses-aerial').getBoundingClientRect();
           const x = box.left + box.width / 2, y = box.top + box.height / 2;
           return [...document.querySelectorAll('.houses-aerial img')].some((i) => {
             const r = i.getBoundingClientRect(); return r.left <= x && x <= r.right && r.top <= y && y <= r.bottom; }); })()")))

(test "the page's buttons work by a click"
  (houses-test/shown:click! page ".houses-actions button[title^=\"Reject\"]")
  (wait-for (shows "31 E Cedar Rd"))
  (check-equal? 'rejected (houses/store:home-decision (houses/store:find-home 2)))
  (test-browser:press! page "u")
  (wait-for (shows "20 N Alder Ct"))
  (check-equal? 'new (houses/store:home-decision (houses/store:find-home 2))))

(test "RET goes into the page, and q there goes back to the list"
  (click-address! 0)
  (wait-for (shows "12 N Birch Ln"))
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (not (eq? (houses/list:buffer) (views:buffer (layout:selected-view))))))
  (test-browser:press! page "q")
  (test-runner:wait-until (lambda () (eq? (houses/list:buffer) (views:buffer (layout:selected-view))))))

(test "M-x houses from the page goes to the list beside it"
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (not (eq? (houses/list:buffer) (views:buffer (layout:selected-view))))))
  (houses-test/shown:open-list! page)
  (test-runner:wait-until (lambda () (eq? (houses/list:buffer) (views:buffer (layout:selected-view)))))
  (check-equal? 1 (js "document.querySelectorAll('.houses-list').length"))
  (check-equal? 1 (js "document.querySelectorAll('.houses-page').length")))

(test "on a phone a tap opens a home with its map, and nothing on it is wider than the screen"
  (test-browser:press! page "q")
  (wait-for "document.querySelector('.houses-list, .houses-page') === null")
  (houses-test/shown:resize! page 390 800)
  (houses-test/shown:open-list! page)
  (wait-for "document.documentElement.clientWidth === 390")
  (click-address! 0)
  (wait-for (shows "12 N Birch Ln"))
  (wait-for "document.querySelectorAll('.houses-page tuna-map .map-point').length === 1")
  (houses-test/shown:click! page ".houses-actions button[title^=\"Back to the list\"]")
  (wait-for "document.querySelector('.houses-page') === null && document.querySelector('.houses-list') !== null")
  (click-address! 0)
  (wait-for (shows "12 N Birch Ln"))
  (test-runner:wait-until
    (lambda ()
      (eq? #t (js "[...document.querySelectorAll('.houses-page, .houses-page *')]
                     .every((e) => e.closest('tuna-map, .houses-photos figure') || e.getBoundingClientRect().right <= 391)")))))
