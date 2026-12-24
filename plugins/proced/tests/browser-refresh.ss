#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (proced) (proced-test) (system-processes) (processes)
        (views) (layout) (options) (web-test relay) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define busy (proced-test:start-busy!))
(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 2)))
(define long (processes:start "sleep" (list (make-string 300 #\9)) proced-test:ignore-output))

;; A program's pid is known once its spawn has ended, and the filter
;; keeps its row only from then.
(test-runner:wait-until (lambda () (processes:pid long)))

(proced-test:only-ours!)
(options:set! proced:filter (lambda (row) (or (memv (system-processes:row-pid row) (proced-test:ours))
                                              (eqv? (system-processes:row-pid row) (processes:pid long)))))
(options:set! proced:format (list proced:pid proced:cpu proced:memory proced:args))

(layout:select! (car (layout:views)))
(views:with-view (layout:selected-view) (proced:show))
(test-runner:wait-until (lambda () (and (proced-test:buffer) (memv (processes:pid long) (proced-test:pids)))))
(proced-test:wait-for-rewrite)
(test-browser:wait-for-applied page)
(evaluate "document.fonts.ready.then(() => true)")

(define (view) (proced-test:view))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id (view)) expression)))

(define (offset) (view-js "scrollBox(view).scrollLeft"))

(define (caret-in)
  (view-js "caretOf(view).getBoundingClientRect().left - scrollBox(view).getBoundingClientRect().left - scrollBox(view).clientLeft"))

(define (margin) (view-js "parseFloat(getComputedStyle(scrollBox(view)).scrollPaddingLeft)"))

(define (cell) (view-js "parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize)"))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (rests-from from)
  (filter (lambda (item) (and item (equal? "view" (field item "type")) (eqv? (views:id (view)) (field item "id")) (field item "rest")))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

;; A hand's scroll makes the list's place only once Tuna has taken its
;; rest, so a wheel is awaited until then.
(define (wheel! dx dy)
  (let ([from (evaluate "window.__relay.log.length")]
        [at (vector->list (view-js "(() => { const r = view.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()"))])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (list (cons "type" "mouseWheel") (cons "x" (inexact (car at))) (cons "y" (inexact (cadr at)))
                (cons "deltaX" dx) (cons "deltaY" dy)))))
    (test-runner:wait-until (lambda () (pair? (rests-from from))))
    (settle!)))

(define (rewritten!)
  (proced-test:wait-for-rewrite)
  (settle!))

(settle!)

;; The busy row's readings change at every refresh, so each one rewrites
;; the list and puts its cursors back.
(test "the list a hand left scrolled sideways, with the cursor still in view inside the sideways margin, stays there through three refreshes"
  (let ([cell (cell)])
    (wheel! (exact (round (- (caret-in) (* 2.5 cell)))) 0)
    (let ([hand (offset)])
      (check (> hand 0))
      (check (< cell (caret-in) (- (margin) cell)))
      (let loop ([k 0] [seen '()])
        (cond
          [(< k 3) (rewritten!) (loop (+ k 1) (cons (offset) seen))]
          [else (check-equal? (list hand hand hand) seen)])))))

(test "a refresh that puts the cursor back left of where a hand left the list brings the list to the cursor by the least move, the sideways margin inside the left edge, and not to its start"
  (wheel! 600 0)
  (let ([hand (offset)] [lo (margin)] [cell (cell)])
    (check (< (caret-in) 0))
    (rewritten!)
    (check (< 0 (offset) hand))
    (check (< (- lo cell 0.5) (caret-in) (+ lo cell 1.5)))))

(define (refresh!)
  (let ([before (proced-test:rewrites)])
    (test-browser:press! page "g")
    (test-runner:wait-until (lambda () (> (proced-test:rewrites) before)))
    (settle!)))

(define (state-in page)
  (vector->list
    (views-test/settled:evaluate page
      (format (string-append
                "(() => { const view = document.getElementById('view-~a'); const s = scrollBox(view);"
                " const c = caretOf(view).getBoundingClientRect(); const r = s.getBoundingClientRect();"
                " return [s.scrollLeft, s.scrollTop, Math.round(c.left - r.left), Math.round(c.top - r.top)]; })()")
              (views:id (view))))))

;; The list is refreshed by its key alone here, so no refresh falls
;; between the two pages' readings, and its rows are in the order of
;; their pids: by their share of the processor, programs just started
;; change places from one reading to the next, and the cursor's row
;; with them.
(test "a page opened after a refresh of a list a hand left scrolled down and across shows what the page already there shows: both offsets, and the caret where it stands"
  (for-each (lambda (i) (proced-test:start-sleep!)) (iota 50))
  (test-runner:wait-until (lambda () (>= (length (proced-test:pids)) 54)))
  (proced-test:set-local! proced:auto-update? #f)
  (proced-test:set-local! proced:sort (list proced:pid))
  (proced-test:set-local! proced:descending? #f)
  (refresh!)
  (views:set-point! (view) (proced-test:cell-position 30 'proced:args))
  (settle!)
  (wheel! (exact (round (- (caret-in) (* 2.5 (cell))))) 100)
  (refresh!)
  (let ([first (state-in page)] [second (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)]))])
    (views-test/box:install! second)
    (views-test/settled:evaluate second views-test/settled:install-js)
    (views-test/settled:evaluate second "document.fonts.ready.then(() => true)")
    (views-test/settled:settle! second (views:id (view)))
    (check (> (car first) 0))
    (check (> (cadr first) 0))
    (check-equal? first (state-in second))
    (check-equal? first (state-in page))
    (test-browser:close! second)))

(processes:stop! long)
