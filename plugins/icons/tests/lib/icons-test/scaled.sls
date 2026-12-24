#!tuna
(plugin (icons-test scaled))
(import (tuna) (test-browser) (cdp page) (views) (views-test settled))

(define (open!) (test-browser:open (page-options [width 1200] [height 1000])))

;; For each row of the view, in the order drawn, what is wrong with it,
;; and the height of its icons over the size of its text.
(define %measure-js
  (string-append
    "((view, row, text) => {"
    " const middle = (r) => (r.top + r.bottom) / 2;"
    " return [...document.querySelectorAll(`#view-${view} ${row}`)].map((e) => {"
    "   const icons = [...e.querySelectorAll('[data-icon]')].filter((i) => !i.closest('.ui-actions')).map((i) => i.getBoundingClientRect());"
    "   const label = e.querySelector(text); const range = document.createRange(); range.selectNodeContents(label);"
    "   const name = range.getBoundingClientRect(); const box = e.getBoundingClientRect(); const wrong = [];"
    "   const size = parseFloat(getComputedStyle(label).fontSize);"
    "   icons.forEach((r, i) => {"
    "     const next = icons[i + 1] ?? name;"
    "     if (r.width !== r.height) wrong.push('not square');"
    "     if (r.right > next.left + 0.1) wrong.push('overlaps what follows');"
    "     if (Math.abs(middle(r) - middle(name)) > 1 + size / 10) wrong.push(`off its name by ${middle(r) - middle(name)}`);"
    "     if (r.top < box.top - 0.1 || r.bottom > box.bottom + 0.1) wrong.push('out of its row'); });"
    "   return [icons.map((r) => Math.round(100 * r.height / size)), wrong]; }); })"))

(define (rows page view row text)
  (views-test/settled:settle! page (views:id view))
  (map vector->list
       (vector->list (views-test/settled:evaluate page (format "~a(~a, ~s, ~s)" %measure-js (views:id view) row text)))))

(define (at-scales page view row text)
  (let ([b (views:buffer view)])
    (views-test/settled:evaluate page views-test/settled:install-js)
    (let ([measured (map (lambda (steps) (views:set-text-scale! b steps) (rows page view row text)) '(-2 0 4))])
      (views:set-text-scale! b #f)
      measured)))

(define (sizes measured) (map (lambda (rows) (map (lambda (row) (vector->list (car row))) rows)) measured))

(define (wrong measured) (map (lambda (rows) (apply append (map (lambda (row) (vector->list (cadr row))) rows))) measured))
