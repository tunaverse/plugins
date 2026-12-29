#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (layout-split) (buffers) (document) (options) (web) (haml)
        (views-test settled) (views-test box) (views-test text))

(define page #f)

(define (evaluate js) (views-test/settled:evaluate page js))

(define (open! height)
  (set! page (test-browser:open (page-options [width 1000] [height height] [color-scheme (color-scheme light)])))
  (views-test/box:install! page)
  (evaluate views-test/settled:install-js))

(open! 600)

(buffers:define-kind talk (content nodes))
(buffers:define-kind talk-log)
(buffers:define-kind talk-prompt (draw (lambda (node view) (haml (:div (views:draw-children view node))))))

(define v (layout:selected-view))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(define (box-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'), box = scrollBox(view); return ~a; })()" (views:id v) expression)))

(define (at-end?) (box-js "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))

(define (top-line)
  (box-js "(() => { const top = view.getBoundingClientRect().top; return [...view.querySelectorAll('.line')].find((l) => l.getBoundingClientRect().bottom > top + 1).textContent; })()"))

(define (log-end b) (- (document:node-end (document:token (buffers:document b) 1)) 1))
(define (prompt-start view) (+ 1 (log-end (views:buffer view))))
(define (prompt b) (+ 2 (log-end b)))

(define (make-talk foot?)
  (let ([b (buffers:make (buffers:free-name "talk") (talk '() (talk-log '() (views-test/text:lines 200)) (talk-prompt '() "prompt\n")))])
    (buffers:with-buffer b
      (options:set-local! views:tail #t)
      (when foot? (options:set-local! views:foot-start prompt-start)))
    b))

(define plain (buffers:make (buffers:free-name "plain") (views-test/text:lines 200)))

(define (show! b) (layout:switch-to-buffer b) (set! v (layout:selected-view)) (settle!))

(define said 0)

(define (say! b n)
  (do ([k 0 (+ k 1)]) ((= k n))
    (set! said (+ said 1))
    (let ([at (log-end b)]) (buffers:splice! b at at (document:from-datum (format "said ~a\n" said))))))

(define (say-shown! b) (do ([k 0 (+ k 1)]) ((= k 3)) (say! b 1) (settle!)))

(define (press! . keys) (for-each (lambda (k) (test-browser:press! page k)) keys) (settle!))

(define (by-hand! dy)
  (let ([at (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left + 60, r.top + 60]; })()" (views:id v)))])
    (test-browser:call (lambda () (page-wheel! page (make-point (vector-ref at 0) (vector-ref at 1)) 0 dy)))
    (settle!)))

(define (to-end-by-hand!) (by-hand! 100000))
(define (to-end-by-place!) (views:place! v (prompt (views:buffer v)) (views:edge end)) (settle!))
(define (to-end-by-steps!) (do ([k 0 (+ k 1)]) ((or (at-end?) (= k 40))) (press! "C-v")))

(define (begin! b to-end!)
  (show! b)
  (views:set-point! v (prompt b))
  (settle!)
  (by-hand! -100000)
  (to-end!)
  (check (at-end?)))

(define (reload! b)
  (let ([n (length (web:clients))])
    (test-browser:close! page)
    (test-runner:wait-until (lambda () (< (length (web:clients)) n))))
  (say! b 40)
  (open! 600)
  (settle!))
(define (through! other) (lambda (b) (show! other) (say! b 40) (show! b)))
(define (reload-elsewhere! b) (show! plain) (reload! b) (show! b))

(define ways-to-end (list (cons "a hand" to-end-by-hand!) (cons "a command's place" to-end-by-place!) (cons "page steps" to-end-by-steps!)))
(define ways-back (list (cons "a page loaded again" reload!) (cons "a buffer that does not tail" (through! plain))))
(define more-ways-back
  (list (cons "a buffer that tails" (lambda (b) ((through! (make-talk #t)) b)))
        (cons "a page loaded again on another buffer" reload-elsewhere!)
        (cons "a command that shows it and puts point in its foot"
          (lambda (b)
            (show! plain)
            (say! b 40)
            (layout:switch-to-buffer b)
            (views:set-point! v (prompt b))
            (settle!)))))

(for-each
  (lambda (foot?)
    (for-each
      (lambda (to)
        (for-each
          (lambda (back)
            (test (format "a view ~a foot that ~a took to its end is there after ~a, and follows what comes" (if foot? "with a" "with no") (car to) (car back))
              (let ([b (make-talk foot?)])
                (begin! b (cdr to))
                (say-shown! b)
                (check (at-end?))
                ((cdr back) b)
                (check (at-end?))
                (say-shown! b)
                (check (at-end?)))))
          (if foot? (append ways-back more-ways-back) (cdr ways-back))))
      ways-to-end))
  '(#t #f))

(define ways-off
  (list (cons "a hand" (lambda () (by-hand! -900)))
        (cons "a page's step" (lambda () (press! "M-v" "M-v")))
        (cons "point" (lambda () (views:set-point! v (views-test/text:line-start v 100)) (settle!)))
        (cons "a command's place" (lambda () (views:place! v (views-test/text:line-start v 100) (views:edge start)) (settle!)))))

(for-each
  (lambda (off)
    (for-each
      (lambda (back)
        (test (format "a view ~a took from its end shows the same lines after ~a, and as more comes" (car off) (car back))
          (let ([b (make-talk #t)])
            (begin! b to-end-by-place!)
            ((cdr off))
            (check (not (at-end?)))
            (let ([line (top-line)])
              (say-shown! b)
              (check-equal? line (top-line))
              ((cdr back) b)
              (check-equal? line (top-line))
              (say-shown! b)
              (check-equal? line (top-line))))))
      ways-back))
  ways-off)

(test "a window split from one at its end is at the end too, and both follow what comes"
  (let ([b (make-talk #t)] [first v])
    (begin! b to-end-by-place!)
    (press! "C-x 2")
    (say-shown! b)
    (check (at-end?))
    (press! "C-x o")
    (set! v (layout:selected-view))
    (check (not (eq? v first)))
    (settle!)
    (check (at-end?))
    (press! "C-x 1")
    (say-shown! b)
    (check (at-end?))))

(test "a window that never showed a buffer shows it at the end where the window that did was left there, and not where it was not"
  (let ([there (make-talk #t)] [elsewhere (make-talk #t)] [line #f])
    (begin! there to-end-by-place!)
    (begin! elsewhere to-end-by-place!)
    (by-hand! -900)
    (set! line (top-line))
    (show! plain)
    (press! "C-x 2" "C-x o")
    (say! there 40)
    (say! elsewhere 40)
    (show! there)
    (check (at-end?))
    (say-shown! there)
    (check (at-end?))
    (show! elsewhere)
    (check-equal? line (top-line))
    (press! "C-x 1")))

(define (on other thunk) (let ([own page]) (set! page other) (settle!) (let ([x (thunk)]) (set! page own) x)))

(test "two pages of different heights both follow what comes, however one of them came back to the end"
  (let ([b (make-talk #f)] [tall page] [short #f])
    (begin! b to-end-by-hand!)
    (open! 400)
    (set! short page)
    (settle!)
    (for-each
      (lambda (leading other)
        (set! page leading)
        (for-each
          (lambda (move!)
            (test-runner:reports-during move!)
            (say-shown! b)
            (check (at-end?))
            (check (on other at-end?)))
          (list (lambda () (press! "C-v"))
                (lambda () (press! "M-v" "C-v" "C-v"))
                (lambda () (by-hand! -400) (by-hand! 100000)))))
      (list short tall) (list tall short))
    (do ([k 0 (+ k 1)]) ((= k 6))
      (by-hand! 100000)
      (check (and (at-end?) (on short at-end?)))
      (views:place! v (views-test/text:line-start v 100) (views:edge start))
      (settle!)
      (on short void)
      (settle!)
      (check (not (or (at-end?) (on short at-end?)))))
    (let ([line (top-line)])
      (say-shown! b)
      (check-equal? line (top-line))
      (check (not (on short at-end?))))
    (test-browser:close! short)))

(test "a view at its end is there when a preview in it ends and a command puts point in its foot"
  (let ([b (make-talk #t)])
    (begin! b to-end-by-place!)
    (views:preview-buffer! v plain)
    (settle!)
    (say! b 40)
    (views:end-preview! v)
    (views:set-point! v (prompt b))
    (settle!)
    (check (at-end?))
    (say-shown! b)
    (check (at-end?))))
