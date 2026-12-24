#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (buffers) (document) (editing)
        (views-test settled) (views-test own))

(define of views-test/own:of)
(define boxes views-test/own:boxes)
(define grid views-test/own:grid)
(define text views-test/own:text)
(define run views-test/own:run)
(define atom views-test/own:atom)

(define page (test-browser:open (page-options [width 900] [height 800])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (press! keys) (test-browser:press! page keys) (settle!))

(define (show! . content)
  (layout:switch-to-buffer (buffers:make (buffers:free-name "rows") (apply views-test/own:page '() content)))
  (settle!))

(define (styled kind tag style . content) (apply of kind tag (list (cons "style" style)) content))

(define (walk key start end)
  (let loop ([passed (list (views:point v))])
    (press! key)
    (let ([p (views:point v)])
      (if (and (<= start p) (< p end) (not (= p (car passed))))
          (loop (cons p passed))
          (reverse passed)))))

;; The rows a line breaks into do not depend on how high they are set, so
;; the same text set wide, where no two rows touch, tells where a move by
;; rows must land in it set close.
(define (landings line-height content column)
  (show! (views-test/own:plain '() "before\n")
         (apply styled text "p" (format "margin: 0; inline-size: 300px; font: 16px/~a sans-serif" line-height) (append content '("\n")))
         (views-test/own:plain '() "after\n"))
  (let* ([doc (buffers:document (views:buffer v))] [start 11] [end (document:node-end (document:token doc 10))])
    (views:set-point! v (+ start column))
    (settle!)
    (let ([down (walk "C-n" start end)])
      (press! "C-p")
      (list down (walk "C-p" start end)))))

(define words "Every word of this line stands in one of its rows, and a row is as wide as the box round it lets the row be. ")

(define (rows-high)
  (views-test/settled:evaluate page
    (format "Math.round(document.querySelector('#view-~a p').getBoundingClientRect().height / 32)" (views:id v))))

(define (check-close content close-heights rows-of-one-height?)
  (for-each
    (lambda (column)
      (let ([wide (landings 2 content column)])
        (if rows-of-one-height?
            (check-equal? (rows-high) (length (car wide)))
            (check (> (length (car wide)) 3)))
        (for-each
          (lambda (close) (check-equal? (cons close wide) (cons close (landings close content column))))
          close-heights)))
    '(3 20)))

(test "a move by rows lands where it does in the same text set wide, however close the rows are set"
  (check-close (list words words) '(0.9 0.5) #t))

(test "a move by rows in close rows of text that runs both ways lands where it does in the same text set wide"
  (check-close (list "Some words and \x5e9;\x5dc;\x5d5;\x5dd; \x5e2;\x5d5;\x5dc;\x5dd; among them, then \x5d8;\x5d5;\x5d1; and more words that run on to \x5e9;\x5dc;\x5d5;\x5dd; the end of the line, which is a few rows long \x5e2;\x5d5;\x5dc;\x5dd; here")
    '(0.9 0.7) #t))

(define (raised s) (styled run "sup" "font-size: 6px; vertical-align: top" s))

(test "a raised letter is on the row of the text beside it, however close the row above is"
  (check-close
    (list "First words" (raised "1") " of a long line " (raised "2") "that holds" (raised "3") " raised" (raised "4") " letters" (raised "5")
          " in" (raised "6") " every" (raised "7") " one of its rows" (raised "8") " and" (raised "9") " at" (raised "10") " the end of some "
          (raised "11") "of them" (raised "12") " as a page's notes" (raised "13") " are")
    '(0.9 0.5) #t))

(define (badge s) (styled run "b" "display: inline-block; padding: 1px 6px; border: 1px solid; font-size: 11px; line-height: 1" s))

(test "a badge is on the row of the text beside it"
  (check-close
    (list "Some words " (badge "new") " and a badge among them, then many more " (badge "beta") " words before " (badge "old") " another, and "
          (badge "x") " so on " (badge "y") " to the end of the line of words")
    '(0.9 0.5) #t))

(define (picture style) (of atom "img" (list (cons "style" style) '("alt" . "") '("src" . "data:image/gif;base64,R0lGODlhAQABAAAAACw="))))

(test "an icon and a picture as tall as many rows are each on the row of the text beside them"
  (check-close
    (list "Some words " (picture "inline-size: 24px; block-size: 24px; vertical-align: middle") " and an icon among them, then many more "
          (picture "inline-size: 40px; block-size: 90px") " words beside a picture " (picture "inline-size: 40px; block-size: 90px; vertical-align: top")
          " and one " (picture "inline-size: 40px; block-size: 90px; vertical-align: middle") " more to the end of the line of words")
    '(0.9 0.5) #f))

(test "letters of several sizes on a row are on one row"
  (check-close
    (list "Some words " (styled run "span" "font-size: 30px" "and large ones") " among them, then many more "
          (styled run "span" "font-size: 9px" "small words that go on for a while and reach past the end of a row")
          " words " (styled run "span" "font-size: 30px" "beside") " others and so on to the end of the line")
    '(0.9 0.5) #f))

(define (rows-of content)
  (show! (views-test/own:plain '() "before\n")
         (apply styled text "p" "margin: 0; inline-size: 300px; font: 16px/24px sans-serif" (append content '("\n")))
         (views-test/own:plain '() "after\n"))
  (let* ([doc (buffers:document (views:buffer v))] [start 11] [end (document:node-end (document:token doc 10))])
    (views:set-point! v 5)
    (settle!)
    (press! "C-n")
    (let ([down (walk "C-n" start end)])
      (press! "C-p")
      (values down (walk "C-p" start end)
              (views-test/settled:evaluate page
                (format "Math.round(document.querySelector('#view-~a p').getBoundingClientRect().height / 24)" (views:id v)))))))

(define (check-every-row content)
  (let-values ([(down up high) (rows-of content)])
    (check-equal? high (length down))
    (check-equal? down (list-sort < down))
    (check-equal? (reverse down) up)))

(test "a picture that floats at either side of the text, short, tall, or taller than the text, keeps no row from a move by rows"
  (for-each
    (lambda (style)
      (check-every-row (list (picture style) words words))
      (check-every-row (list "A few words " (picture style) words words)))
    '("float: left; inline-size: 80px; block-size: 100px" "float: right; inline-size: 80px; block-size: 100px"
      "float: left; inline-size: 60px; block-size: 400px" "float: right; inline-size: 60px; block-size: 400px"
      "float: left; inline-size: 10px; block-size: 6px" "float: right; inline-size: 10px; block-size: 6px")))

(test "a small picture at the top of a high row is on the row of the text beside it"
  (for-each
    (lambda (size)
      (let ([small (picture (format "inline-size: ~apx; block-size: ~apx; vertical-align: top" size size))])
        (check-every-row (list small words words))
        (check-every-row (list small (raised "1") words (raised "2") small words small))))
    '(1 6 10)))

(define (column s) (styled text "td" "inline-size: 200px; padding: 0; vertical-align: top" s "\n"))

(define (in-columns)
  (list (styled grid "table" "font: 16px/0.7 sans-serif; border-collapse: collapse" (of boxes "tr" '() (column words) (column words)))
        (styled grid "div" "display: flex; inline-size: 400px; font: 16px/0.7 sans-serif" (column words) (column words))))

(test "in columns beside each other whose rows are set close, a move by rows stays in its column to its end, and then leaves both"
  (for-each
    (lambda (columns)
      (show! columns (views-test/own:plain '() "after\n"))
      (let* ([doc (buffers:document (views:buffer v))]
             [starts (let loop ([p 0] [found '()])
                       (cond [(= p (document:length doc)) (reverse found)]
                             [(eqv? (document:token doc p) #\E) (loop (+ p 1) (cons p found))]
                             [else (loop (+ p 1) found)]))]
             [after (- (document:length doc) 8)])
        (for-each
          (lambda (start)
            (let ([end (+ start (string-length words))])
              (views:set-point! v (+ start 2))
              (settle!)
              (let down ([p (views:point v)] [rows 1])
                (press! "C-n")
                (let ([q (views:point v)])
                  (cond
                    [(< p q (+ end 1)) (down q (+ rows 1))]
                    [else (check (>= rows 4)) (check (> q after))])))))
          starts)))
    (in-columns)))

(test "at a row's end between two elements, the cursor is painted on the row the move went to, however close the rows are"
  (for-each
    (lambda (line-height)
      (show! (views-test/own:plain '() "a line longer than the one below it\n")
             (styled text "p" (format "margin: 0; inline-size: 14ch; line-height: ~a" line-height)
               (styled run "b" "" "one two three ") (styled run "i" "" "four five six") "\n"))
      (views:set-point! v 30)
      (settle!)
      (press! "C-n")
      (check-equal? -1 (views:cursor-side (car (views:cursors v))))
      (check
        (views-test/settled:evaluate page
          (format
            (string-append
              "(() => { const view = document.getElementById('view-~a'); const mid = (r) => (r.top + r.bottom) / 2; const c = mid(view.shadowRoot.querySelector('#carets > :not([hidden])').getBoundingClientRect());"
              " return Math.abs(c - mid(view.querySelector('p b').getClientRects()[0])) < Math.abs(c - mid(view.querySelector('p i').getClientRects()[0])); })()")
            (views:id v)))))
    '(2 0.8 0.5)))
