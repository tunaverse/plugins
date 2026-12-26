#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (tables) (keys) (commands) (haml)
        (views-test settled) (views-test text))

(define page (test-browser:open (page-options [width 390] [height 500] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(buffers:define-kind floats-page (content nodes))
(buffers:define-kind floats-log)

;; Rows that ask to lie over everything.
(buffers:define-kind floats-raised
  (draw (lambda (node view) (haml (:div ([style "position: relative; z-index: 1000; background: white"]) (views:draw-children view node))))))

(tables:define-table press-keys)

(define pressed 0)

(commands:define-command (press-float) "Counts a press." (set! pressed (+ pressed 1)))

(keys:bind! press-keys "<mouse-1>" press-float)
(keys:bind! press-keys "<down-mouse-1>" keys:ignore)

(define floating? #f)

(define (float-at-start view client)
  (and floating? (haml (:button ([type "button"] [id "float-start"] [style "display: block; inline-size: 100%; block-size: 30px"] [data-tuna-at (views:keymap-mark press-keys)]) "above"))))

(define (float-at-end view client)
  (and floating? (haml (:div ([id "float-end"] [style "block-size: 40px"]) "below"))))

(tables:set! views:floats float-at-start (views:edge start))
(tables:set! views:floats float-at-end (views:edge end))

(define v (layout:selected-view))

(define (settle!) (test-browser:wait-for-applied page) (views-test/settled:settle! page (views:id v)))

(define (float! on?)
  (set! floating? on?)
  (views:set-point! v (views:point v))
  (settle!))

(define b
  (buffers:make "log"
    (floats-page '() (floats-log '() (views-test/text:lines 50)) (floats-raised '() (views-test/text:lines 200)) (floats-raised '() "typed\n"))))

(define (foot-start view)
  (let ([doc (buffers:document (views:buffer view))])
    (document:node-start (document:enclosing doc (- (document:length doc) 2)))))

(buffers:with-buffer b (options:set-local! views:foot-start foot-start))
(layout:switch-to-buffer b)
(views:set-point! v (- (document:length (buffers:document b)) 3))
(settle!)

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); const root = view.shadowRoot; const box = root.getElementById('scroller'); const foot = root.getElementById('foot'); return ~a; })()"
              (views:id v) expression)))

(define (wheel! x y dy)
  (test-browser:call (lambda () (page-wheel! page (make-point x y) 0 dy)))
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
  (settle!))

(define (at selector where)
  (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return document.elementFromPoint(r.left + 20, ~a)?.id; })()" selector where)))

(test "what floats lies over the text, whatever the text's own order, at the edges of the part that scrolls and over nothing of the foot, and makes no room"
  (wheel! 100 200 1500)
  (let ([places (lambda () (view-js "[box.clientHeight, box.scrollHeight, box.scrollTop, foot.getBoundingClientRect().top]"))])
    (let ([before (places)])
      (float! #t)
      (check-equal? before (places))))
  (check-equal? '#(0 0)
    (view-js "[document.getElementById('float-start').getBoundingClientRect().top - box.getBoundingClientRect().top, document.getElementById('float-end').getBoundingClientRect().bottom - box.getBoundingClientRect().bottom]"))
  (check-equal? #t (view-js "box.getBoundingClientRect().bottom <= foot.getBoundingClientRect().top"))
  (check-equal? "float-start" (at "#float-start" "r.top + 15"))
  (check-equal? #t (view-js "document.elementFromPoint(foot.getBoundingClientRect().left + 30, foot.getBoundingClientRect().top + 5).closest('[slot]')?.slot === 'foot'")))

(test "only what carries a mark takes a press, which runs its keymap's command and moves no point, and a wheel over it scrolls the text"
  (check (not (equal? "float-end" (at "#float-end" "r.top + 15"))))
  (let ([point (views:point v)] [before (view-js "box.scrollTop")])
    (test-browser:click! page (car (test-browser:call (lambda () (page-query page "#float-start")))))
    (settle!)
    (check-equal? '(1) (list pressed))
    (check-equal? point (views:point v))
    (wheel! 100 (+ 15 (evaluate "document.getElementById('float-start').getBoundingClientRect().top")) 300)
    (check-equal? (+ before 300) (view-js "box.scrollTop"))))

(test "a float that raises, or returns what is no HTML, is reported and left out, and the others show"
  (define (wrong view client) "text")
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (tables:set! views:floats wrong (views:edge start))
                     (settle!)
                     (tables:remove! views:floats wrong)))])
    (check (pair? reports))
    (check-equal? "a procedure returned neither HTML nor #f" (condition-message (car reports))))
  (check-equal? 1 (evaluate "document.querySelectorAll('#float-start').length"))
  (float! #f)
  (check-equal? 0 (evaluate "document.querySelectorAll('.view-floats').length")))
