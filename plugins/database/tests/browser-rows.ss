#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (document) (buffers) (views) (layout) (options) (kill-ring) (design-tokens)
        (database) (database definitions) (database table) (database grid) (database row) (database going)
        (database-test server) (database-test shop) (views-test settled))

(define path (string-append (getenv "HOME") "/wide.db"))
(database-test/server:make-sqlite! path
  "create table customers (id integer primary key, name text)"
  "insert into customers values (1, 'Ada'), (2, 'Brook')"
  "create table wide (id integer primary key, customer_id int references customers (id), a text, b text, c text, d text, e text, f text, g text, h text, i text, j text, k text, l text)"
  "with recursive n(i) as (select 1 union all select i + 1 from n where i < 3000)
   insert into wide select i, i % 2 + 1, 'a' || i, case when i % 3 then null else 'some words' end, 'c' || i, 'd' || i, '', 'f' || i, 'g' || i, 'h' || i, 'i' || i, 'j' || i, 'k' || i, 'the last ' || i from n")
(database/definitions:put! (database/definitions:make "wide" 'sqlite (list (cons "path" path)) 'direct #f 'ask))

(define page (test-browser:open (page-options [width 900] [height 600] [color-scheme (color-scheme light)])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)

(define v (layout:selected-view))
(database-test/shop:open! "wide" "wide")
(define g (database-test/shop:grid))
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id v)))
(settle!)

(js (string-append
      "(() => { window.shown = () => [...document.querySelectorAll('.database-row')].filter((r) => r.getBoundingClientRect().height);"
      " window.cellAt = (id, k) => shown().find((r) => r.querySelector('.database-cell').textContent.trim() === String(id))?.querySelector(`.database-cell[data-tuna-at$=\"part:${k}\"]`);"
      " window.boxOf = (e) => { const r = e.getBoundingClientRect(); return [r.left, r.right, r.top, r.bottom].map((x) => Math.round(x * 10) / 10); };"
      " return true; })()"))

(define (cell-box id k) (vector->list (js (format "boxOf(cellAt(~a, ~a))" id k))))
(define (point-cell) (let-values ([(i k) (database/grid:point-cell g v)]) (cons i k)))

(define (mouse! type x y buttons)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" (if (string=? type "mouseMoved") "none" "left")) (cons "buttons" buttons) (cons "clickCount" 1))))))
(define (click-at! x y) (mouse! "mousePressed" x y 1) (mouse! "mouseReleased" x y 0) (settle!))

(define (press! keys) (test-browser:press! page keys) (settle!))

(test "a click selects the cell it is in, at both its edges"
  (for-each
    (lambda (id)
      (for-each
        (lambda (k)
          (let* ([box (cell-box id k)] [y (/ (+ (caddr box) (cadddr box)) 2)])
            (for-each
              (lambda (x)
                (click-at! x y)
                (check-equal? (cons (- id 1) k) (point-cell)))
              (list (+ (car box) 3) (- (cadr box) 6)))))
        '(0 2 3 4)))
    '(3 9)))

(test "the column names stand over their columns and the key's stays in place, however far the rows are moved sideways"
  (define (offsets)
    (vector->list
      (js (string-append
            "(() => { const row = shown()[3], names = [...document.querySelectorAll('.header-line-staying .database-head-cell, .header-line-content .database-head-cell')].sort((a, b) => a.querySelector('.database-head-handle').dataset.column - b.querySelector('.database-head-handle').dataset.column);"
            " const cells = [...row.querySelectorAll('.database-cell')];"
            " return names.map((n, i) => cells[i] ? Math.round(n.getBoundingClientRect().left - cells[i].getBoundingClientRect().left) : 0); })()"))))
  (define key-left (car (cell-box 5 0)))
  (check (for-all zero? (offsets)))
  (press! "C-e")
  (check-equal? 13 (cdr (point-cell)))
  (check (for-all zero? (offsets)))
  (check-equal? key-left (car (cell-box 5 0)))
  (let ([box (cell-box 9 13)]) (check (<= (cadr box) 900)))
  (press! "C-a")
  (check (for-all zero? (offsets))))

(test "keys keep the cell point is in within the view, down and up"
  (define (shown?) (js "(() => { const c = document.querySelector('.database-cell[aria-current=\"true\"]')?.getBoundingClientRect(); return !!c && c.top >= document.querySelector('.header-line-content').getBoundingClientRect().bottom - 1 && c.bottom <= innerHeight; })()"))
  (press! "C-v C-v C-v")
  (check (shown?))
  (check (> (car (point-cell)) 40))
  (press! "M-v p p p")
  (check (shown?))
  (press! "M-<")
  (check-equal? 0 (car (point-cell)))
  (check (shown?)))

;; By a turn of the wheel, as scrolling is not point's.
(define (wheel! by)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent" (list (cons "type" "mouseWheel") (cons "x" 400) (cons "y" 300) (cons "deltaX" 0) (cons "deltaY" by)))))
  (settle!))

(test "scrolling reads on at the foot, and what is in view stays"
  (let ([before (database/grid:rows g)])
    (check-equal? 200 before)
    (do ([i 0 (+ i 1)]) ((or (= i 20) (> (database/grid:rows g) 400))) (wheel! 1200))
    (check (> (database/grid:rows g) 400)))
  (check (js "(() => { const ids = shown().map((r) => +r.querySelector('.database-cell').textContent); return ids.every((n, i) => i === 0 || n === ids[i - 1] + 1); })()")))

(test "from the last rows, scrolling up reads the ones before, and the rows in view do not move"
  (press! "M->")
  (check-equal? "3000" (car (database-test/shop:row (car (point-cell)))))
  (let ([first (js "+shown()[0].querySelector('.database-cell').textContent")])
    (do ([i 0 (+ i 1)]) ((= i 12)) (wheel! -900))
    (check (< (js "+shown()[0].querySelector('.database-cell').textContent") first))
    (check (js "(() => { const ids = shown().map((r) => +r.querySelector('.database-cell').textContent); return ids.every((n, i) => i === 0 || n === ids[i - 1] + 1); })()")))
  (press! "M-<")
  (check-equal? 0 (car (point-cell))))

(define (selected-cells) (js "document.querySelectorAll('.database-cell[aria-selected=\"true\"]').length"))

(test "a drag over cells takes a region of them, and copies it"
  (let ([from (cell-box 3 2)] [to (cell-box 5 4)])
    (define (middle b) (values (/ (+ (car b) (cadr b)) 2) (/ (+ (caddr b) (cadddr b)) 2)))
    (let-values ([(x y) (middle from)] [(x2 y2) (middle to)])
      (mouse! "mousePressed" x y 1)
      (mouse! "mouseMoved" (/ (+ x x2) 2) (/ (+ y y2) 2) 1)
      (mouse! "mouseMoved" x2 y2 1)
      ;; Shown while the button is still held.
      (test-runner:wait-for-value 9 selected-cells)
      (mouse! "mouseReleased" x2 y2 0)
      (settle!)))
  (check-equal? 9 (selected-cells))
  (press! "w")
  (check-equal? "a3\tsome words\tc3\na4\tNULL\tc4\na5\tNULL\tc5\n" (kill-ring:text (kill-ring:current))))

(test "a drag of a column's edge gives it a width, and the names go along"
  (let* ([box (vector->list (js "boxOf(document.querySelector('.database-head-handle[data-column=\"2\"]'))"))] [x (/ (+ (car box) (cadr box)) 2)] [y (+ (caddr box) 8)] [before (cell-box 3 2)])
    (mouse! "mouseMoved" x y 0)
    (mouse! "mousePressed" x y 1)
    (mouse! "mouseMoved" (+ x 40) y 1)
    (mouse! "mouseMoved" (+ x 80) y 1)
    (mouse! "mouseReleased" (+ x 80) y 0)
    (settle!)
    (let ([after (cell-box 3 2)])
      (check (<= 70 (- (- (cadr after) (car after)) (- (cadr before) (car before))) 90)))
    (check-equal? (car (cell-box 3 3)) (js "Math.round(document.querySelector('.database-head-handle[data-column=\"3\"]').parentElement.getBoundingClientRect().left * 10) / 10"))))

(test "a click on a name sorts by it, and one on a key's arrow goes to the row named"
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".header-line-content .database-head-cell:nth-child(2) .database-head-name")))))
  (settle!)
  (check-equal? "a1" (caddr (database-test/shop:row 0)))
  (check-equal? "a10" (caddr (database-test/shop:row 1)))
  (press! "M-,")
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".database-row .database-reference")))))
  (settle!)
  (check-equal? "wide:customers" (buffers:name (views:buffer v)))
  (press! "M-,")
  (check-equal? "wide:wide" (buffers:name (views:buffer v))))

(test "menus open at the cell point is in, within the window, at the last column too"
  (for-each
    (lambda (go)
      (press! go)
      (press! "f")
      (let ([box (vector->list (js "boxOf(document.querySelector('.float-child'))"))] [cell (vector->list (js "boxOf(document.querySelector('.database-cell[aria-current=\"true\"]'))"))])
        (check (<= 0 (car box) (cadr box) 900))
        (check (<= 0 (caddr box) (cadddr box) 600))
        (check (< (car box) (cadr cell)))
        (check (> (cadr box) (car cell))))
      (press! "C-g"))
    '("C-a" "C-e")))

(define go? #f)
(define (once-told read . args) (test-runner:wait-until (lambda () go?)) (apply read args))

(test "a view that stands at the end of a table not yet read, as one from before a restart does, shows the first rows as they come"
  (database-test/shop:forget-tables!)
  (advice-add! database/table:read! once-told)
  (layout:switch-to-buffer (database/grid:grid-buffer (database/going:table-grid "wide" #f "main" "wide")))
  (test-browser:wait-for-applied page)
  (let ([end (- (document:length (buffers:document (views:buffer v))) 1)])
    (views:set-point! v end)
    (views:place! v end (views:edge start)))
  (test-browser:wait-for-applied page)
  (set! go? #t)
  (test-runner:wait-until (lambda () (eq? 'ready (database/table:stage (database-test/shop:table)))))
  (settle!)
  (advice-remove! database/table:read! once-told)
  (check-equal? 0 (car (let-values ([(i k) (database/grid:point-cell (database-test/shop:grid) v)]) (list i k))))
  ;; More are read once the end of them is drawn.
  (check-equal? 200 (database/grid:rows (database-test/shop:grid)))
  (check-equal? "1" (js "shown()[0].querySelector('.database-cell').textContent.trim()")))

(define (float-box) (vector->list (js "(() => { const f = document.querySelector('.float-child'); return f ? boxOf(f) : [-1, -1, -1, -1]; })()")))
(define (current-box) (vector->list (js "boxOf(document.querySelector('.database-cell[aria-current=\"true\"]'))")))
(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(test "the columns menu stays at the cell as columns are hidden, and a click in the list of them turns one on or off"
  (database-test/shop:open! "wide" "wide")
  (settle!)
  (press! "C-a <right> <right> <right>")
  (press! "c")
  (press! "h")
  (let ([menu (float-box)] [cell (current-box)])
    (check (<= (- (car cell) 12) (car menu) (cadr cell)))
    (check (<= (cadddr cell) (+ (caddr menu) 4) (+ (cadddr cell) 12))))
  (check-equal? 13 (length (database-test/shop:columns)))
  ;; The last column too, after which nothing stands.
  (press! "C-g C-e c h")
  (let ([menu (float-box)] [cell (current-box)] [heights (js "[...new Set(shown().map((r) => Math.round(r.getBoundingClientRect().height)))].length")])
    (check-equal? 1 heights)
    (check (< (car menu) (cadr cell)))
    (check (> (cadr menu) (car cell))))
  (press! "a C-g C-a <right> <right> <right> c h")
  (press! "o")
  (test-browser:click! page (list-ref (query ".database-choice-row") 4))
  (settle!)
  (check-equal? 12 (length (database-test/shop:columns)))
  (check (positive? (cadr (float-box))))
  (test-browser:click! page (list-ref (query ".database-choice-row") 4))
  (settle!)
  (press! "a RET")
  (check-equal? 14 (length (database-test/shop:columns))))

(test "a right click on a name opens the menu under it, and leaves the rows where they were scrolled to"
  (press! "M-<")
  (wheel! 1500)
  (let* ([first "shown().find((r) => r.getBoundingClientRect().top > 90).querySelector('.database-cell').textContent.trim()"] [before (js first)]
         [name (vector->list (js "boxOf(document.querySelector('.database-head-handle[data-column=\"4\"]').parentElement)"))] [x (/ (+ (car name) (cadr name)) 2)] [y (+ (caddr name) 10)])
    (test-browser:call
      (lambda ()
        (for-each (lambda (type buttons) (cdp-call (page-session page) "Input.dispatchMouseEvent" (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "right") (cons "buttons" buttons) (cons "clickCount" 1))))
          '("mousePressed" "mouseReleased") '(2 0))))
    (settle!)
    (check-equal? before (js first))
    (check-equal? 4 (cdr (point-cell)))
    (let ([menu (float-box)]) (check (<= (- (car name) 12) (car menu) (cadr name))) (check (<= (caddr menu) (+ (cadddr name) 60)))))
  (press! "C-g"))

(database-test/server:make-sqlite! (string-append (getenv "HOME") "/broad.db")
  (string-append "create table broad (id integer primary key" (apply string-append (map (lambda (i) (format ", c~a text" i)) (iota 300))) ")")
  "insert into broad (id, c0) select value, replace(hex(zeroblob(20000)), '00', 'long ') from (with recursive n(value) as (select 1 union all select value + 1 from n where value < 5) select value from n)")
(database/definitions:put! (database/definitions:make "broad" 'sqlite (list (cons "path" (string-append (getenv "HOME") "/broad.db"))) 'direct #f 'ask))

(test "of a table of many columns only the names near the view are drawn, and those stand over their columns to the end"
  (database-test/shop:open! "broad" "broad")
  (settle!)
  (check (< (length (query ".database-head-cell")) 60))
  (press! "C-e")
  (check-equal? 0 (js "(() => { const c = document.querySelector('.database-cell[aria-current=\"true\"]').getBoundingClientRect(), h = document.querySelector('.database-head-handle[data-column=\"300\"]').parentElement.getBoundingClientRect(); return Math.round(Math.abs(c.left - h.left)); })()"))
  (press! "C-a")
  (check-equal? #t (js "(() => { const c = shown()[0].querySelector('.database-cell[data-tuna-at$=\"part:1\"]').getBoundingClientRect(); return c.left >= 0 && c.right <= innerWidth; })()")))

(test "a value that is not all here says how long it is, inside its cell"
  (let ([boxes (js "(() => { const w = document.querySelector('.database-cell[data-cut] .database-word'), c = w.closest('.database-cell'); return [w.textContent, ...boxOf(w), ...boxOf(c)].map(String); })()")])
    (check-equal? "… 98 kB" (vector-ref boxes 0))
    (let ([n (lambda (i) (string->number (vector-ref boxes i)))]) (check (<= (n 5) (n 1) (n 2) (n 6))))))

(test "M-> shows the last row in its view, though another view stands at the first"
  (database-test/shop:forget-tables!)
  (layout:reset-layout)
  (database-test/shop:open! "wide" "wide")
  (press! "C-x 2")
  (let* ([both (filter (lambda (v) (eq? (views:buffer v) (views:buffer (layout:selected-view)))) (layout:views))] [client (test-browser:client page)]
         [row (lambda (v p) (let-values ([(i k) (database/grid:cell-at (database/grid:in v) p)]) (car (database-test/shop:row i))))])
    (check-equal? 2 (length both))
    (do ([i 0 (+ i 1)]) ((= i 4))
      (test-browser:press! page "M->")
      (database-test/shop:rest!)
      (for-each (lambda (v) (views-test/settled:settle! page (views:id v))) both)
      (database-test/shop:rest!)
      (let ([v (layout:selected-view)])
        (test-runner:wait-for-value "3000" (lambda () (row v (views:edges-last (views:edges v client))))))
      (test-browser:press! page "M-<")
      (database-test/shop:rest!)))
  (layout:reset-layout))

(test "a window too narrow for the rows and the row beside them shows the one that is selected, and the wide one goes on showing both"
  (database-test/shop:open! "wide" "wide")
  (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" (list (cons "width" 1440) (cons "height" 800) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (settle!)
  (test-browser:press! page "M-<")
  (settle!)
  (unless (database/row:shown? (database-test/shop:grid)) (press! "V"))
  (let* ([phone (test-browser:open (page-options [width 390] [height 800]))]
         [seen "JSON.stringify(['.database-grid', '.database-fields', '[title^=\"Back to the rows\"]'].map((s) => [...document.querySelectorAll(s)].some((e) => { const r = e.closest('.layout-view').getBoundingClientRect(), b = e.getBoundingClientRect(); return getComputedStyle(e).visibility === 'visible' && r.width > 300 && r.right <= innerWidth && b.width > 0 && b.left < innerWidth && (e.tagName !== 'BUTTON' || b.right <= innerWidth); })))"]
         [shown (lambda (p) (views-test/settled:evaluate p seen))]
         [both-shown (lambda (wide narrow) (test-runner:wait-for-value (list wide narrow) (lambda () (test-browser:wait-for-applied page) (test-browser:wait-for-applied phone) (list (shown page) (shown phone)))))])
    (both-shown "[true,true,true]" "[true,false,false]")
    (test-browser:press! phone "C-v RET")
    (both-shown "[true,true,true]" "[false,true,true]")
    (let ([held (database/table:count (database/grid:grid-table (database/grid:of (buffers:find "wide:wide"))))] [top "document.querySelector('.database-grid').closest('.view').shadowRoot.querySelector('[part~=scroller]').scrollTop"])
      (let ([before (views-test/settled:evaluate phone top)])
        (check (< 0 before))
        (test-browser:press! phone "<down>")
        (test-browser:wait-for-applied phone)
        (check-equal? (list held before) (list (database/table:count (database/grid:grid-table (database/grid:of (buffers:find "wide:wide")))) (views-test/settled:evaluate phone top)))))
    (test-browser:click! phone (car (test-browser:call (lambda () (page-query phone "[title^='Back to the rows']")))))
    (both-shown "[true,false,false]" "[true,false,false]")))
