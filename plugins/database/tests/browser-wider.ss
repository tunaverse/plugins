#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (database)
        (database-test server) (database-test shop) (views-test settled))

(database-test/shop:make!)
(database-test/server:psql "shop" "create table notes (id int primary key, subject text not null)"
  "insert into notes select i, 'A note with a subject that is longer than what a column is cut to, number ' || i from generate_series(1, 30) i")

(define page (test-browser:open (page-options [width 500] [height 700] [color-scheme (color-scheme light)])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)

(database-test/shop:open! "pg" "notes")
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id (layout:selected-view))))
(settle!)

(define (cut-cells) (js "[...document.querySelectorAll('.database-row .database-cell[data-kind=text]')].filter((c) => c.getBoundingClientRect().width && c.scrollWidth > c.clientWidth + 1).length"))

(test "a view made wider gives its columns the room it then has"
  (check (> (cut-cells) 0))
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" 1400) (cons "height" 700) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (test-runner:wait-until (lambda () (= 0 (cut-cells))) (lambda () (cut-cells))))
