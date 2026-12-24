#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (editing) (dired) (dired-test) (views-test settled) (views-test previews) (views-test stops))

(for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("alpha.txt" "beta.txt" "gamma.txt" "delta.txt"))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (dired:visit (dired-test:home-path "d")))

(layout:switch-to-buffer b)

(define (view) (layout:selected-view))

(define (reset!)
  (dired-test:goto! "alpha.txt")
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(test "n, p, Down and Up go from name to name at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) reset!
    '(("n" . "n") ("ArrowDown" . "<down>") ("p" . "p") ("ArrowUp" . "<up>") ("ArrowUp" . "<up>") ("ArrowDown" . "<down>"))))

(test "a move from a name's middle goes to the next name's start"
  (views-test/previews:check-keys! page (view)
    (lambda () (reset!) (views:set-point! (view) (+ (views:point (view)) 3)) (test-browser:wait-for-applied page) (views-test/settled:settle! page (views:id (view))))
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>"))))

(define (click-column! name column)
  (let ([at (views-test/settled:evaluate page
              (format (string-append "(() => { const row = [...document.querySelectorAll('.dired-entry')].find((r) => r.querySelector('.dired-name').textContent === '~a');"
                                     " const r = row.querySelector('.dired-~a').getBoundingClientRect(); return [(r.left + r.right) / 2, (r.top + r.bottom) / 2]; })()")
                      name column))])
    (for-each
      (lambda (type buttons)
        (test-browser:call
          (lambda ()
            (cdp-call (page-session page) "Input.dispatchMouseEvent"
              (list (cons "type" type) (cons "x" (inexact (vector-ref at 0))) (cons "y" (inexact (vector-ref at 1)))
                    (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))))
      '("mousePressed" "mouseReleased") '(1 0))))

(test "a click on a column beside a name puts the cursor at the name at once, and Down goes on from there"
  (for-each
    (lambda (column)
      (views-test/previews:check-cursors! page (view) reset! (lambda () (click-column! "beta.txt" column)) '("<down>" "<down>" "<up>" "<right>" "<right>" "<end>" "<home>" "<left>")))
    '("mode" "size")))

(test "the page puts a cursor where Tuna does at every place in the lines of a listing"
  (reset!)
  (views-test/stops:check-stops! page))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
