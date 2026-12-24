#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp page) (web) (tables) (haml) (views) (buffers) (layout) (flash) (flash-test) (views-test settled))

(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/columns.css")
  (lambda (p) (put-string p ".columns-row > .line { display: flex; }\n.columns-cell { flex: none; inline-size: 200px; overflow: hidden; }\n"))
  'replace)

(tables:set! web:stylesheets 'columns "columns.css")
(test-runner:wait-for-batch)

(define (draw-row node view) (haml (:div.columns-row (views:draw-children view node))))
(define (draw-cell node view) (haml (:span.columns-cell (views:draw-children view node))))

(buffers:define-kind row (draw draw-row))
(buffers:define-kind cell (inline) (draw draw-cell))

(define page (test-browser:open (page-options [width 1000] [height 600])))

(layout:switch-to-buffer
  (buffers:make "*columns*"
    (flash-test:page '() (row '() (cell '() "a fox") (cell '() "one") "\n") (row '() (cell '() "bar") (cell '() "a fob and a fox") "\n"))))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)
(views-test/settled:settle! page (views:id (layout:selected-view)))

(define (cells part)
  (vector->list
    (evaluate
      (string-append "[...document.querySelectorAll('.columns-cell')].map((cell) => { const box = cell.getBoundingClientRect(); return " part "; })"))))

(define opacities-js
  (string-append
    "(() => { const all = new Set(); const walk = document.createTreeWalker(document.querySelector('.view:has(.columns-row)'), NodeFilter.SHOW_TEXT);"
    " for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {"
    "   if (t.data.trim() === '' || t.parentElement.closest('[data-flash-label]')) continue;"
    "   let opacity = 1; for (let e = t.parentElement; e !== null; e = e.parentElement) opacity *= Number(getComputedStyle(e).opacity);"
    "   all.add(opacity.toFixed(2)); }"
    " return [...all]; })()"))

(test "a jump over text laid out in columns moves no column, dims all the text once, and labels every match"
  (let ([before (cells "[box.left, box.top, box.width]")])
    (check-equal? 4 (length before))
    (test-browser:press! page "C-c ; f o")
    (test-runner:wait-until (lambda () (string=? "Flash [fo] (3): " (or (flash-test:prompt (test-browser:client page)) "")))
                            (lambda () (flash-test:prompt (test-browser:client page))))
    (views-test/settled:settle! page (views:id (layout:selected-view)))
    (check-equal? before (cells "[box.left, box.top, box.width]"))
    (check-equal? '#("0.45") (evaluate opacities-js))
    (check-equal? '(1 0 0 2) (cells "cell.querySelectorAll('[data-flash-label]').length"))
    (test-browser:press! page "C-g")))
