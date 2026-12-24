#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (views) (layout) (design-tokens) (modus) (keys) (editing) (ui)
        (syntax-tree-panel) (syntax-tree-panel-test toy) (syntax-tree-panel-test panel) (views-test settled))

(define toy syntax-tree-panel-test/toy:buffer)
(define user syntax-tree-panel-test/panel:user)
(define move! syntax-tree-panel-test/panel:move!)
(define panel (syntax-tree-panel-test/panel:view))

(define page (test-browser:open (page-options [width 1000] [height 500] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)

(define (settle!) (views-test/settled:settle! page (views:id user)))

(define (style selector property)
  (test-browser:call (lambda () (element-style (car (page-query page selector)) property))))

(define (media! . features)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (list->vector (map (lambda (f) (list (cons "name" (car f)) (cons "value" (cdr f)))) features))))))))

(define broken (toy "broken.toy" "(sum (inc a) (dec (neg b))\n(tail x)\n"))

(define row ".syntax-tree-panel-row")

(define (show-broken!)
  (layout:select! user)
  (views:set-buffer! user broken)
  (move! user "a) (dec")
  (test-runner:wait-until (lambda () (test-user:settle) (string=? " - ERROR" (car (syntax-tree-panel-test/panel:rows)))) syntax-tree-panel-test/panel:rows)
  (settle!))

(test "an error is told by its colour and its word, a closed branch that holds one by a wavy line, and the path by its weight, in both schemes"
  (show-broken!)
  (for-each
    (lambda (scheme)
      (media! (cons "prefers-color-scheme" scheme))
      (settle!)
      (check (not (equal? (style (string-append row "[data-problem=\"error\"] .syntax-tree-panel-kind") "color")
                          (style (string-append row ":not([data-problem]) .syntax-tree-panel-kind") "color"))))
      (check (not (equal? (style ".on-path > .syntax-tree-panel-kind" "font-weight")
                          (style (string-append row ":not(.on-path) > .syntax-tree-panel-kind") "font-weight")))))
    '("light" "dark"))
  (views:set-buffer! user (toy "inside.toy" "(sum (inc !a) b)\n"))
  (move! user "b)")
  (test-runner:wait-until (lambda () (test-user:settle) (= 4 (length (syntax-tree-panel-test/panel:rows)))) syntax-tree-panel-test/panel:rows)
  (settle!)
  (check-equal? "wavy" (style (string-append row "[data-problem=\"inside\"] > .syntax-tree-panel-kind") "text-decoration-style")))

(test "under forced colours the marked row has an outline and the lit node keeps a mark of its own"
  (show-broken!)
  (media! (cons "forced-colors" "active"))
  (settle!)
  (check-equal? "dashed" (style ".ui-tree-row[aria-current=\"true\"]" "outline-style"))
  (layout:select! panel)
  (settle!)
  (check-equal? "solid" (style ".ui-tree-row[aria-current=\"true\"]" "outline-style"))
  (check (not (equal? "none" (style "[data-face=\"syntax-tree-panel.node\"]" "outline-style"))))
  (media! (cons "forced-colors" "none")))

(define long
  (toy "long.toy" (string-append "(long\n" (apply string-append (map (lambda (i) (format "  (line w~a)\n" i)) (iota 200))) ")\n")))

(define lit-js
  "(() => { const e = document.querySelector('[data-face=\"syntax-tree-panel.node\"]'); if (!e) return 'dark'; const r = e.getBoundingClientRect(); const v = e.closest('[data-view]').getBoundingClientRect(); return r.top >= v.top && r.bottom <= v.bottom ? 'seen' : 'unseen'; })()")

(test "a node out of view scrolls into it as its row is reached, and the cursor stays where it was; one in view scrolls nothing"
  (layout:select! user)
  (views:set-buffer! user long)
  (move! user "w0")
  (test-runner:wait-until (lambda () (test-user:settle) (= 204 (length (ui:tree-rows (syntax-tree-panel:buffer))))))
  (settle!)
  (let ([at (views:point user)] [top (lambda () (views:edges-first (views:edges user (test-browser:client page))))])
    (define before (top))
    (layout:select! panel)
    (test-browser:press! page "n n")
    (settle!)
    (check-equal? (list "seen" before) (list (evaluate lit-js) (top)))
    (test-browser:press! page "C-u 1 5 0 n")
    (settle!)
    (check-equal? (list "seen" at #t) (list (evaluate lit-js) (views:point user) (> (top) before)))
    (layout:select! user)
    (settle!)
    (check-equal? (list "dark" at) (list (evaluate lit-js) (views:point user)))))

(test "in a page 390 px wide no row is wider than the panel, and the code is cut before the kind"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        '(("width" . 390) ("height" . 700) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (layout:select! user)
  (views:set-buffer! user (toy "narrow.toy" "(sum (a-word-that-takes-more-room-than-the-panel-has b) c)\n"))
  (move! user "c)")
  (test-runner:wait-until (lambda () (test-user:settle) (= 4 (length (syntax-tree-panel-test/panel:rows)))))
  (settle!)
  (check-equal? '(#t #t #t)
    (vector->list
      (evaluate
        (string-append
          "(() => { const all = (s) => [...document.querySelectorAll(s)]; return ["
          " all('.ui-tree-row').every((r) => r.scrollWidth <= r.clientWidth),"
          " all('.syntax-tree-panel-kind .line').every((k) => k.scrollWidth <= k.clientWidth),"
          " all('.syntax-tree-panel-text').some((t) => t.scrollWidth > t.clientWidth)]; })()")))))
