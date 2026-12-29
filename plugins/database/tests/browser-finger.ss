#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (database)
        (database-test server) (database-test shop) (views-test settled))

(database-test/shop:make!)

;; No mouse event is sent to this page: Chromium answers no touch after
;; a wheel made through the same session.
(define page (test-browser:open (page-options [width 390] [height 844])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)

(define v (layout:selected-view))
(database-test/shop:open! "pg" "orders")
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id (layout:selected-view))))
(settle!)

(define (call method parameters) (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(call "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))

(define (tap! selector count)
  (let* ([at (vector->list (js (format "(() => { const r = (~a).getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()" selector)))])
    (do ([i 0 (+ i 1)]) ((= i count))
      (call "Input.dispatchTouchEvent"
        (list (cons "type" "touchStart") (cons "touchPoints" (vector (list (cons "x" (car at)) (cons "y" (cadr at)) (cons "id" 1))))))
      (call "Input.dispatchTouchEvent" (list (cons "type" "touchEnd") (cons "touchPoints" (vector)))))
    (settle!)))

(define (press! keys) (test-browser:press! page keys) (settle!))

(define (shown selector) (format "[...document.querySelectorAll('~a')].filter((e) => e.getBoundingClientRect().height)" selector))

(test "in the row view a double tap on a value edits it, and its bar has the menu"
  (press! "V")
  (tap! (string-append (shown ".database-field-value") ".at(-2)") 2)
  (check (js "!!document.querySelector('.database-field-value[data-editing]')"))
  (press! "C-g")
  (tap! "[...document.querySelectorAll('.database-bar')].find((b) => b.querySelector('button[title^=\"Previous row\"]')).querySelector('button[title^=Menu]')" 1)
  (check (js "document.body.textContent.includes('Sort by this column')")))

(test "a finger sees the buttons of every change"
  (press! "C-g")
  (press! "q")
  (for-each
    (lambda (row)
      (tap! (format "~a.at(~a)" (shown ".database-cell[data-tuna-at$=\"part:3\"]") row) 2)
      (test-browser:type! page "5")
      (settle!)
      (press! "RET"))
    '(0 1))
  (press! "x")
  (check-equal? 2 (js "document.querySelectorAll('.database-change-actions').length"))
  (check (js "[...document.querySelectorAll('.database-change-actions')].every((e) => getComputedStyle(e).display !== 'none' && getComputedStyle(e).visibility === 'visible')")))

(test "in the row view one tap on a field's button edits it, and a list's values are buttons, which WebKit gives a tap to"
  (database-test/shop:open! "pg" "orders")
  (settle!)
  (press! "V")
  (tap! (string-append (shown ".database-field-edit") ".at(1)") 1)
  (check (js "!!document.querySelector('.database-field-value[data-editing]')"))
  (check (js "[...document.querySelectorAll('.database-pick')].length > 0 && [...document.querySelectorAll('.database-pick')].every((e) => e.tagName === 'BUTTON')"))
  (press! "C-g"))
