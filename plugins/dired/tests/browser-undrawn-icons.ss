#!tuna
(import (tuna) (test) (test-browser) (cdp page) (icons) (material-icons) (layout) (views) (dired) (dired-test) (views-test settled))

(dired-test:touch! "d/plain" "x\n")
(dired-test:folder! "d/src")

(define page (test-browser:open (page-options [width 900] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(layout:switch-to-buffer (dired:visit (dired-test:home-path "d")))

(dired:open (dired-test:home-path "d"))

(views-test/settled:settle! page (views:id (layout:selected-view)))

(test "a file whose icon no loaded set draws keeps the icon's place, so its name starts where the others do"
  (check (not (icons:has? 'file)))
  (check-equal? '#(("plain" #f #t) ("src" #t #t))
    (vector-map vector->list
      (evaluate
        (string-append
          "(() => { const rows = [...document.querySelectorAll('.dired-entry')];"
          " const left = (row) => row.querySelector('.dired-name .line').getBoundingClientRect().left;"
          " return rows.slice(-2).map((row) => [row.querySelector('.dired-name').textContent.trim(),"
          " row.querySelector('[data-icon]') !== null, left(row) === left(rows[0])]); })()")))))
