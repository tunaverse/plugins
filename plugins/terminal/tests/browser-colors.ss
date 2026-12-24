#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables) (design-tokens) (terminal))

;; A terminal's colours differ between light and dark only through
;; design-tokens' colours.
(define seen '())

(tables:set! web:input-handlers "terminal-colors" (lambda (client item) (set! seen (cons item seen))))

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (scheme! name)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" name)))))))))

(define (field item name) (cdr (assoc name item)))

(test "a page tells the colours its theme gives a terminal when it opens, and again when its light or dark setting changes them"
  (test-runner:wait-until (lambda () (= 1 (length seen))) (lambda () seen))
  (check-equal? 16 (vector-length (field (car seen) "palette")))
  (scheme! "dark")
  (test-runner:wait-until (lambda () (= 2 (length seen))) (lambda () seen))
    (check (not (equal? (field (car seen) "background") (field (cadr seen) "background"))))
  (scheme! "light")
  (test-runner:wait-until (lambda () (= 3 (length seen))) (lambda () seen))
  (check-equal? (field (caddr seen) "background") (field (car seen) "background")))

(test "the elements whose colours are read stand beside the media element, not in it, where its component would take them for its own"
  (let ([query (lambda (selector) (test-browser:call (lambda () (page-query page selector))))])
    (check-equal? '(0 1) (list (length (query "tuna-media *")) (length (query ".terminal-colors > tuna-media + .terminal"))))))
