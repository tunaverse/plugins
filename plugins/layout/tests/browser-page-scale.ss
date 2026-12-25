#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (buffers) (faces) (views) (layout) (status-line))

(define page (test-browser:open (page-options [width 1200] [height 800])))

(define (evaluate page expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" expression) (cons "returnByValue" #t)))))
           "result")
    "value"))

(define (root-size page) (evaluate page "parseFloat(getComputedStyle(document.documentElement).fontSize)"))

(define (view-size) (evaluate page "parseFloat(getComputedStyle(document.querySelector('.view')).fontSize)"))

(define (status-line-size) (evaluate page "document.querySelector('.status-line').getBoundingClientRect().height"))

(define (near? a b) (< (abs (- a b)) (* 0.03 b)))

(define (wait-for-size page size) (test-runner:wait-until (lambda () (near? (root-size page) size))))

(buffers:define-layer test-faces)

(define b (buffers:make (buffers:free-name "scaled") "one two three\nfour five six\n"))

(buffers:add-span! (buffers:layer b test-faces) 19 23 (list (cons 'face faces:keyword)))
(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(test "s-= scales the page's text and chrome by a tenth, s-- takes the step back and s-0 every step, and the page still fills the window"
  (let ([text (view-size)] [line (status-line-size)])
    (check-equal? 16 (root-size page))
    (test-browser:press! page "s-=")
    (check (near? (root-size page) 17.6))
    (test-browser:press! page "s-=")
    (check (near? (view-size) (* 1.21 text)))
    (check (near? (status-line-size) (* 1.21 line)))
    (check (evaluate page "document.querySelector('body > main').getBoundingClientRect().height === innerHeight"))
    (test-browser:press! page "s--")
    (check (near? (root-size page) 17.6))
    (test-browser:press! page "s-= s-= s-0")
    (check-equal? 16 (root-size page))))

(test "Emacs's keys for the whole program's text scale the page, by the prefix argument's steps"
  (test-browser:press! page "C-u 3 C-x C-M-=")
  (check (near? (root-size page) (* 16 1.331)))
  (test-browser:press! page "C-x C-M--")
  (check (near? (root-size page) (* 16 1.21)))
  (test-browser:press! page "C-x C-M-0")
  (check-equal? 16 (root-size page)))

(test "the scale stops at half and at about three times the usual size, and one step back from there shows"
  (test-browser:press! page "C-u 9 9 s-=")
  (check (near? (root-size page) (* 16 (expt 1.1 11))))
  (test-browser:press! page "s--")
  (check (near? (root-size page) (* 16 (expt 1.1 10))))
  (test-browser:press! page "C-u 9 9 s--")
  (check (near? (root-size page) (* 16 (expt 1.1 -7))))
  (test-browser:press! page "s-0"))

(test "a click on scaled text puts point where it was clicked"
  (test-browser:press! page "C-u 5 s-=")
  (test-browser:click! page (test-browser:call (lambda () (car (page-query page "[data-face=\"keyword\"]")))))
  (check-equal? 21 (views:point (layout:selected-view)))
  (test-browser:press! page "s-0"))

(test "the size is the browser's: it stays through a reload"
  (test-browser:press! page "s-= s-=")
  (evaluate page "location.reload(), 0")
  (test-runner:wait-until (lambda () (equal? #t (evaluate page "performance.getEntriesByType('navigation')[0].type === 'reload' && document.readyState === 'complete'"))))
  (wait-for-size page (* 16 1.21))
  (evaluate page "localStorage.clear(), 0"))

(test "a size chosen on one page is told to no other client but its browser's own pages"
  (let ([other (test-browser:open (page-options [width 390] [height 800]))])
    (check-equal? 16 (root-size other))
    (test-browser:press! other "s-=")
    (check (near? (root-size other) 17.6))
    (check (near? (root-size page) (* 16 1.21)))
    ;; As the browser does in this page when another of its pages stores one.
    (evaluate page "dispatchEvent(new StorageEvent('storage', { key: 'layout-page-scale', newValue: '-2' })), 0")
    (wait-for-size page (/ 16 1.21))
    (evaluate page "dispatchEvent(new StorageEvent('storage', { key: 'another', newValue: '5' })), 0")
    (wait-for-size page (/ 16 1.21))))

(test "a command no page ran, or a number of steps that is not whole, raises"
  (check-raises (test-runner:raised-with 'layout:page-scale-increase "no page ran this command") (layout:page-scale-increase 1))
  (check-raises (test-runner:raised-with 'layout:page-scale-decrease "not a whole number of steps") (layout:page-scale-decrease 0.5)))
