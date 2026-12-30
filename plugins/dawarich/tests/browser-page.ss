#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (dawarich) (dawarich account) (dawarich-test server) (processes)
        (map) (map-test page) (design-tokens) (ui) (buffers) (views) (layout) (command-picker) (completion) (minibuffer) (echo-area))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (dawarich-test/server:start!))
(dawarich/account:save! (dawarich-test/server:address server) dawarich-test/server:key)

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (wait-for expression)
  (test-runner:wait-until (lambda () (eq? #t (js expression)))
    (lambda () (js "document.querySelector('.dawarich-page')?.innerText ?? document.body.innerText"))))

(define (resize! width height)
  (map-test/page:cdp page "Emulation.setDeviceMetricsOverride"
    `(("width" . ,width) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))

(define (click! selector index)
  (test-browser:click! page (list-ref (test-browser:call (lambda () (page-query page selector))) index)))

(define (date-is day) (format "document.querySelector('.dawarich-date')?.textContent === '~a'" day))

(define (points n) (format "document.querySelectorAll('tuna-map .map-point').length === ~a" n))

(test-browser:press! page "M-x")
(test-browser:type! page "dawarich:dawarich")
(test-browser:press! page "RET")

(test "the day's map stands above its rows, with a dot at each stop"
  (wait-for (date-is "Thursday 18 June 2026"))
  (wait-for "document.querySelectorAll('.dawarich-row').length === 9")
  (wait-for (points 5))
  (wait-for "document.querySelector('tuna-map .maplibregl-ctrl-attrib') !== null")
  (check-equal? #t
    (js "document.querySelector('tuna-map').getBoundingClientRect().bottom <= document.querySelector('.dawarich-row').getBoundingClientRect().top")))

(test "a click on a row shows it alone, and RET the row at point"
  (click! ".dawarich-row" 2)
  (wait-for (points 1))
  (check-equal? #t
    (js "(() => { const b = document.querySelector('tuna-map .map-point').getBoundingClientRect(); return b.width === b.height && b.height >= 12; })()"))
  (test-browser:press! page "0")
  (wait-for (points 5))
  (test-browser:press! page "n RET")
  (wait-for "document.querySelectorAll('tuna-map .map-point').length === 0 && document.querySelector('tuna-map') !== null"))

(test "on a phone nothing is wider than the view, and each button and row is high enough to tap"
  (resize! 390 844)
  (wait-for "document.documentElement.clientWidth === 390")
  (check-equal? #t
    (js "[...document.querySelectorAll('.dawarich-page *')].every((e) => e.closest('tuna-map') || e.getBoundingClientRect().right <= 391)"))
  (check-equal? #t
    (js "[...document.querySelectorAll('.dawarich-bar button, .dawarich-row')].every((e) => e.getBoundingClientRect().height >= 32)"))
  (click! ".dawarich-bar button" 0)
  (wait-for (date-is "Wednesday 17 June 2026"))
  (click! ".dawarich-bar button" 1)
  (wait-for (date-is "Thursday 18 June 2026"))
  (wait-for (points 5))
  (resize! 1000 800))

(test "a day with nothing has no map"
  (click! ".dawarich-bar button" 1)
  (wait-for (date-is "Friday 19 June 2026"))
  (click! ".dawarich-bar button" 1)
  (wait-for (date-is "Saturday 20 June 2026"))
  (wait-for "document.querySelector('.dawarich-note').textContent === 'Nothing recorded on this day'")
  (check-equal? #t (js "document.querySelector('tuna-map') === null")))
