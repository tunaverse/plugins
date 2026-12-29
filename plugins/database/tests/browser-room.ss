#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (database)
        (database-test server) (database-test shop) (views-test settled))

(database-test/shop:make!)
(database-test/server:psql "shop" "create table letters (id int primary key, subject text not null, n int)"
  "insert into letters select i, 'A letter with a subject that is longer than what a column is cut to, number ' || i, i from generate_series(1, 30) i")

(define page (test-browser:open (page-options [width 1400] [height 700] [color-scheme (color-scheme light)])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)

(database-test/shop:open! "pg" "letters")
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id (layout:selected-view))))
(settle!)

(define (cut-cells) (js "[...document.querySelectorAll('.database-row .database-cell[data-kind=text]')].filter((c) => c.getBoundingClientRect().width && c.scrollWidth > c.clientWidth + 1).length"))

(define (apart) (js "(() => { const c = [...document.querySelectorAll('.database-row .database-cell[data-tuna-at$=\"part:2\"]')].find((e) => e.getBoundingClientRect().width); const h = [...document.querySelectorAll('.header-line-content .database-head-cell')].find((e) => e.getBoundingClientRect().width && e.textContent.startsWith('n')); return Math.abs(c.getBoundingClientRect().left - h.getBoundingClientRect().left); })()"))

(test "a text column takes the room that is left, and its name stays over it"
  (test-runner:wait-until (lambda () (= 0 (cut-cells))) (lambda () (cut-cells)))
  (check (< (apart) 2)))
