#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing) (options) (tables)
        (views-test settled))

(define options (page-options [width 1000] [height 700]))

(define first-page (test-browser:open options))

(define (evaluate page js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define long-line
  (let ([p (open-output-string)])
    (let loop ([i 0])
      (when (< i 750000)
        (put-char p (if (= (mod i 7) 6) #\space (integer->char (+ 97 (mod i 26)))))
        (loop (+ i 1))))
    (get-output-string p)))

(define b (buffers:make (buffers:free-name "one line") (string-append long-line "\nafter\n")))

(buffers:with-buffer b (options:set-local! views:wrap-lines #f))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (number->string (views:id v)))

(define (settle! page)
  (evaluate page views-test/settled:install-js)
  (test-browser:wait-for-applied page)
  (evaluate page (format "window.__settled(~a)" id)))

(define (starts page)
  (evaluate page
    (string-append
      "(() => { const v = document.getElementById('view-" id "');"
      " const rows = v.querySelectorAll('[data-tuna-row]');"
      " const piece = rows[0].querySelector('[data-tuna-piece=\"0\"]');"
      " const w = document.createTreeWalker(rows[1], NodeFilter.SHOW_TEXT); let text = w.nextNode();"
      " while (text && (text.textContent.trim() === '' || text.parentElement.closest('.view-gutter'))) text = w.nextNode();"
      " const range = document.createRange(); range.selectNodeContents(text);"
      " const lead = rows[0].firstElementChild;"
      " return [piece.getBoundingClientRect().left - range.getBoundingClientRect().left,"
      "         lead.getBoundingClientRect().width, parseFloat(getComputedStyle(lead).marginInlineEnd)]; })()")))

(define lined-up '#(0 0 0))

(test "with wrapping off, a cut line's first piece starts where the line below it does, in the page that moved the cursor and in a page opened after"
  (settle! first-page)
  (test-browser:press! first-page "C-f")
  (settle! first-page)
  (check-equal? lined-up (starts first-page))
  (let ([second-page (test-browser:open options)])
    (settle! second-page)
    (check-equal? lined-up (starts second-page))
    (test-browser:close! second-page)))

(define (marks view c start end)
  (and (eq? (views:buffer view) b)
       (let ([doc (buffers:document b)])
         (map (lambda (line) (list (document:line-start doc line) "|")) '(1 2)))))

(test "with the gutter drawn, a cut line's first piece starts where the line below it does, in both pages"
  (tables:set! views:gutter-sources marks (views:gutter-column 10 "marks" 0.5))
  (settle! first-page)
  (test-browser:press! first-page "C-f")
  (settle! first-page)
  (check-equal? lined-up (starts first-page))
  (let ([second-page (test-browser:open options)])
    (settle! second-page)
    (check-equal? lined-up (starts second-page))
    (test-browser:close! second-page))
  (tables:remove! views:gutter-sources marks))

(define (resize! page width height)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        `(("width" . ,width) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))))

(test "a cut line's first piece stays where the line below it starts when the text scale and the window's size change"
  (settle! first-page)
  (views:set-text-scale! b 2)
  (settle! first-page)
  (check-equal? lined-up (starts first-page))
  (views:set-text-scale! b #f)
  (settle! first-page)
  (check-equal? lined-up (starts first-page))
  (resize! first-page 800 600)
  (settle! first-page)
  (check-equal? lined-up (starts first-page))
  (resize! first-page 1000 700)
  (settle! first-page)
  (check-equal? lined-up (starts first-page)))
