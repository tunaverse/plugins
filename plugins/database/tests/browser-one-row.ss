#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (document) (buffers) (views) (layout)
        (database) (database definitions) (database-test server) (database-test shop) (views-test settled))

(define path (string-append (getenv "HOME") "/many.db"))
(database-test/server:make-sqlite! path "create table many (id integer primary key, name text)"
  "with recursive n(i) as (select 1 union all select i + 1 from n where i < 3000) insert into many select i, 'name ' || i from n")
(database/definitions:put! (database/definitions:make "many" 'sqlite (list (cons "path" path)) 'direct #f 'ask))

(define page (test-browser:open (page-options [width 900] [height 700])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id (layout:selected-view))))
(define (press! keys) (test-browser:press! page keys) (settle!))

(define (window! width height)
  (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (settle!))

(test "the one row a filter leaves shows in a view of any height, and after the window is another"
  (for-each
    (lambda (height ids)
      (database-test/shop:forget-tables!)
      (layout:reset-layout)
      (window! 900 height)
      (database-test/shop:open! "many" "many")
      (settle!)
      (for-each
        (lambda (id)
          (press! "/")
          (test-browser:type! page (format "id = ~a" id))
          (press! "RET")
          (let ([seen (lambda () (js "(() => { const v = document.querySelector('.layout-view.selected .view'), o = v.getBoundingClientRect(); return JSON.stringify([...v.querySelectorAll('.database-row')].map((e) => { const r = e.getBoundingClientRect(); return [e.querySelector('.database-cell').textContent.trim(), Math.round(r.top - o.top)]; })); })()"))])
            (check-equal? (list height (format "[[\"~a\",0]]" id)) (list height (seen)))
            (window! 900 (+ height 150))
            (check-equal? (list height (format "[[\"~a\",0]]" id)) (list height (seen)))
            (window! 900 height))
          (press! "f K")
          (unless (eqv? id (car (reverse ids))) (press! "C-x 2 C-x o")))
        ids))
    '(700 500 330 200) '((1500 7 2999) (1500 7) (1500 7) (1500))))
