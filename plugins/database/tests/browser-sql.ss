#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (document) (buffers) (views) (layout) (options) (completion-popup) (design-tokens)
        (database) (database definitions) (database editor) (database runs) (database results) (database plan) (database names) (database-test server) (database-test shop) (views-test settled))

(database-test/shop:make!)
(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id (layout:selected-view))))
(define (press! keys) (test-browser:press! page keys) (settle!))
(define (type! text) (test-browser:type! page text) (settle!))
(define (sql! c text) (database-test/shop:sql! c "a.sql" text) (settle!))

(define (mouse! x y)
  (for-each
    (lambda (type buttons)
      (test-browser:call
        (lambda ()
          (cdp-call (page-session page) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))))
    '("mousePressed" "mouseReleased") '(1 0))
  (settle!))
(define (click! selector)
  (let ([at (vector->list (js (format "(() => { const r = [...document.querySelectorAll('~a')].find((e) => e.getBoundingClientRect().height)?.getBoundingClientRect(); return r ? [r.left + r.width / 2, r.top + r.height / 2] : [-1, -1]; })()" selector)))])
    (check (>= (car at) 0))
    (mouse! (car at) (cadr at))))

(js (string-append
      "(() => { window.boxes = (q) => [...document.querySelectorAll(q)].map((e) => e.getBoundingClientRect()).filter((r) => r.height).map((r) => [r.left, r.right, r.top, r.bottom].map(Math.round));"
      " window.fits = () => [...document.querySelectorAll('.database-bar')].filter((b) => b.getBoundingClientRect().height).every((b) => { const r = b.getBoundingClientRect(); return [...b.querySelectorAll('button, .database-environment')].filter((e) => e.getBoundingClientRect().height).every((e) => { const x = e.getBoundingClientRect(); return x.right <= r.right + 1 && x.bottom <= r.bottom + 1 }) });"
      " return true; })()"))
(define (boxes selector) (map vector->list (vector->list (js (format "boxes('~a')" selector)))))

(test "the line stands along the statement at point and its button beside its first line, which runs it"
  (sql! "pg" "select 1;\n\nselect 2\n  as two;⌁\n")
  (let ([lines (boxes "span.database-gutter")] [button (boxes "button.database-gutter")] [text (boxes ".view .line")])
    (check-equal? 2 (length lines))
    (check-equal? 1 (length button))
    (check (<= (abs (- (caddr (car button)) (caddr (list-ref text 2)))) 2))
    (check (<= (cadr (car button)) (car (list-ref text 2)))))
  (click! "button.database-gutter")
  (check-equal? '(("2")) (database-test/shop:result-rows 1)))

(test "Run, a statement's name over its results, Commit and Roll back are pressed"
  (sql! "pg" "begin;\nupdate customers set name = 'x' where id = 1;\nselect 5;")
  (press! "C-c C-b")
  (check-equal? 3 (length (boxes ".database-run")))
  (click! ".database-run:nth-child(2)")
  (check-equal? "update customers" (database/runs:entry-summary (database/results:entry (database/results:in (database-test/shop:results-view)))))
  (click! ".database-pending .ui-button + .ui-button")
  (check-equal? #f (database/editor:transaction (database/editor:of (buffers:find "a.sql"))))
  (check-equal? 4 (length (boxes ".database-run"))))

(test "a result of one row is drawn in a window of any height"
  (define (window! height) (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" `(("width" . 1000) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))))
  (for-each
    (lambda (height)
      (window! height)
      (sql! "pg" "select count(*) from orders")
      (press! "C-c C-c")
      (check-equal? 1 (length (boxes ".database-row"))))
    '(700 500 900))
  (window! 700)
  (settle!)
  (check-equal? 1 (length (boxes ".database-row"))))

(test "Go to it, under an error, goes to it"
  (sql! "pg" "select id\nfrom orders\nwhere nothing = 1")
  (press! "M-< C-c C-c")
  (click! ".database-notice .ui-button")
  (check-equal? "a.sql" (buffers:name (views:buffer (layout:selected-view))))
  (check-equal? "nothing" (let* ([b (buffers:find "a.sql")] [at (views:point (layout:selected-view))]) (document:text (buffers:document b) at (+ at 7)))))

(test "the names of a result's columns stand over them, and the arrow in a cell leads to its table"
  (sql! "pg" "select id, status, total, note from orders order by id")
  (press! "C-c C-c")
  (check (js (string-append "(() => { const names = boxes('.header-line .database-head-cell').sort((a, b) => a[0] - b[0]), cells = [...document.querySelector('.database-row').querySelectorAll('.database-cell')].map((e) => Math.round(e.getBoundingClientRect().left));"
                " return names.length === 4 && names.every((n, i) => Math.abs(n[0] - cells[i]) <= 1); })()")))
  (click! ".database-row .database-reference")
  (check-equal? "pg:orders" (buffers:name (views:buffer (layout:selected-view)))))

(test "completion opens under what is typed, with types and what they reference"
  (sql! "pg" "select 1")
  (press! "C-c C-c")
  (test-runner:wait-until (lambda () (database/names:catalogue (database/editor:of (buffers:find "a.sql")))))
  (sql! "pg" "select o.⌁ from orders o")
  (press! "C-M-i")
  (let ([rows (boxes ".completion-row")])
    (check (>= (length rows) 5))
    (check (js "boxes('.completion-row').every((r) => r[0] >= 0 && r[1] <= innerWidth && r[3] <= innerHeight)")))
  (check (js "[...document.querySelectorAll('.completion-row')].some((r) => /customer_id\\s*int4\\s*references customers.id/.test(r.textContent))"))
  (press! "C-g"))

(test "in a window as narrow as a phone's the bars hold all their buttons, and a plan its figures"
  (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" '(("width" . 390) ("height" . 844) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (sql! "pg" "begin;\nupdate customers set name = 'x' where id = 1;")
  (press! "C-c C-b")
  (check (js "fits()"))
  (press! "C-c C-t k")
  (sql! "pg" "select status, count(*) from orders group by status order by 2")
  (press! "C-c C-p m")
  (check (js "fits()"))
  (check (js "boxes('.database-plan .database-fact > .line span').every((r) => r[1] <= innerWidth)"))
  (check (js "(() => { const row = [...document.querySelectorAll('.database-plan .database-fact:not(.database-fact-head)')][0]; const name = row.querySelector('.database-step').getBoundingClientRect(), figure = row.querySelector('[data-label]').getBoundingClientRect(); return figure.top >= name.bottom - 1; })()")))
