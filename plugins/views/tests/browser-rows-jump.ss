#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (echo-area) (options) (web-test relay) (views-test settled) (views-test box) (views-test reader))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

;; A view this tall shows more rows than are first drawn around a place:
;; after a jump, until the page has asked for more, part of the view is
;; a stand-in.
(define page (test-browser:open (page-options [width 700] [height 2000]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

;; Each line is one word, which wraps inside it into two rows.
(define b
  (buffers:make (buffers:free-name "two rows a line")
    (apply string-append (map (lambda (i) (format "~a~a\n" (+ i 1) (make-string 100 #\h))) (iota 400)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(settle!)

(test "a jump to the buffer's end and Up, typed before the jump's screen has come back, are answered while a stand-in still shows in the view: Up lands on the row above the last, which is not the line above"
  (let* ([doc (buffers:document b)] [last (- (document:length doc) 1)])
    (evaluate (format (string-append "(() => { window.__standing = []; const view = document.getElementById('view-~a');"
                                     " view.addEventListener('tuna-facts', (e) => { if (e.detail.q === undefined) return;"
                                     "   const lead = view.children[0].getBoundingClientRect(); const box = scrollBox(view).getBoundingClientRect();"
                                     "   window.__standing.push([e.detail.state, lead.height > 0 && lead.bottom > box.top + 1 && lead.top < box.bottom - 1]); }, true);"
                                     " return true; })()")
                      id))
    (relay "holdStream()")
    (key! ">" "Period" "alt" "shift")
    (key! "ArrowUp" "ArrowUp")
    (test-runner:wait-for-batch)
    (relay "sendStream()")
    (test-runner:wait-until (lambda () (< (document:line-start doc 399) (views:point v) last)))
    (settle!)
    (check-equal? '#(#("ok" #t)) (evaluate "window.__standing"))
    (let ([want (evaluate (views-test/reader:call "move" id (views-test/reader:plain b) last 1 'null -1))])
      (check-equal? (list (field want "pos") (field want "side")) (list (views:point v) (views:cursor-side (car (views:cursors v))))))
    (check (> (views:point v) (document:line-start doc 400)))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
