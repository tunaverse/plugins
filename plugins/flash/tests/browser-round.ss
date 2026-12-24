#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp) (cdp page) (keys) (views) (layout) (layout-split) (buffers)
        (document) (web) (flash) (flash-test) (web-test relay) (views-test page) (views-test settled) (views-test box))

(keys:bind! keys:global "C-c ;" flash:jump)

(define page (test-browser:open (page-options [width 1000] [height 900]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (text name) (apply string-append (map (lambda (i) (format "~a ~a fox\n" name (+ i 1))) (iota 5))))

(define (show! view name)
  (views:set-buffer! view (buffers:make (buffers:free-name name) (text name))))

(define first (layout:selected-view))
(show! first "one")

(define (split! name)
  (let ([before (layout:views)])
    (test-browser:press! page "C-x 2")
    (let ([new (find (lambda (v) (not (memq v before))) (layout:views))])
      (show! new name)
      new)))

(define second (split! "two"))
(define third (split! "three"))
(layout:select! first)

(define all (list first second third))

(define (settle!) (for-each (lambda (v) (views-test/settled:settle! page (views:id v))) all))

(settle!)

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (held-views) (map (lambda (body) (field (field (views-test/page:read-json body) "report") "id")) (held)))

;; The lines of a view's text that hold a label, as the page shows them.
(define (labelled view)
  (vector->list
    (evaluate
      (format (string-append "[...document.getElementById('view-~a').querySelectorAll('.line')]"
                             ".filter((l) => l.querySelector('[data-flash-label]') !== null).map((l) => l.textContent.trim())")
              (views:id view)))))

(define (screen-number) (evaluate "Number(document.querySelector('main#screen').dataset.count)"))

(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(define (send-view! view)
  (let loop ([i 0] [ids (held-views)])
    (if (eqv? (car ids) (views:id view))
        (relay (format "send(~a)" i))
        (loop (+ i 1) (cdr ids)))))

(define (quit!)
  (relay "hold(null)")
  (test-browser:press! page "C-g")
  (settle!))

(test "a jump over three views asks all of them in one screen, and no view is labelled until the slowest has answered"
  (test-browser:press! page "C-c ;")
  (relay "hold('\"q\":')")
  (let ([screen (screen-number)])
    (key! "f" "KeyF")
    (wait-held 3)
    (check-equal? (list-sort < (map views:id all)) (list-sort < (held-views)))
    ;; The key's own outcome comes in a screen before the command reads
    ;; it and asks.
    (check-equal? (+ screen 2) (screen-number))
    (send-view! first)
    (send-view! third)
    (test-runner:wait-for-batch)
    (test-browser:wait-for-applied page)
    (check-equal? '(() () ()) (map labelled all))
    (send-view! second)
    (test-runner:wait-until (lambda () (pair? (labelled second))))
    (settle!)
    (check-equal? '(5 5 5) (map (lambda (v) (length (labelled v))) all)))
  (quit!))

(test "an edit that lands in a view before its answer leaves one answer for the view, and its matches are labelled where they now stand"
  (test-browser:press! page "C-c ;")
  (relay "hold('\"q\":')")
  (key! "f" "KeyF")
  (wait-held 3)
  (buffers:replace! (views:buffer second) 1 1 "new fox\n")
  (test-browser:wait-for-applied page)
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
  (check-equal? 3 (length (held)))
  (relay "hold(null)")
  (for-each (lambda (i) (relay "send(0)")) '(1 2 3))
  (test-runner:wait-until (lambda () (pair? (labelled second))))
  (settle!)
  (check-equal? '("two 1 fox" "two 2 fox" "two 3 fox" "two 4 fox" "two 5 fox") (map (lambda (line) (substring line (- (string-length line) 9) (string-length line))) (labelled second)))
  (quit!))
