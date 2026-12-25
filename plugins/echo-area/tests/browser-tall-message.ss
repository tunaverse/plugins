#!tuna
(import (tuna) (test) (test-browser) (cdp page) (layout) (layout-split) (echo-area) (status-line) (views-test settled))

(define page (test-browser:open (page-options [width 700] [height 860])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (lines n)
  (let loop ([i n] [acc '()])
    (if (= i 0)
        (apply string-append "[" acc)
        (loop (- i 1) (cons (string-append "{<!unsealed>\n  name 'House " (number->string i) "'}\n") acc)))))

(define (posts-and-screens-in ms)
  (evaluate (string-append "(async () => { const a = window.__activity(); await new Promise((r) => setTimeout(r, "
                           (number->string ms) ")); return window.__activity() - a; })()")))

(define (area-height)
  (evaluate "Math.round(document.querySelector('.echo-area').getBoundingClientRect().height)"))

(define (first-line-shown?)
  (evaluate
    (string-append
      "(() => { const part = document.querySelector('.echo-area').getBoundingClientRect();"
      " const line = document.querySelector('.echo-area-message .line').getBoundingClientRect();"
      " return line.height > 0 && line.top >= part.top && line.bottom <= part.bottom; })()")))

(test "a message of 73 lines takes one row, showing its first line, and the page settles"
  (echo-area:message! "{entities {_house #link 264}\n matched 1\n tx 265}")
  (test-browser:wait-for-applied page)
  (posts-and-screens-in 300)
  (let ([height (area-height)])
    (echo-area:message! (lines 36))
    (test-browser:wait-for-applied page)
    (posts-and-screens-in 1000)
    (check-equal? 0 (posts-and-screens-in 1000))
    (check-equal? height (area-height)))
  (check (first-line-shown?)))
