(import (tuna) (test) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (editing) (options)
        (views-test settled) (views-test previews) (views-test stops))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define (evaluate js) (views-test/settled:evaluate page js))

(buffers:define-kind lines-page (content nodes))
(buffers:define-kind lines-heading)
(buffers:define-kind lines-text)
(buffers:define-kind lines-label (inline))
(buffers:define-kind lines-count (inline) (draw (lambda (node view) (haml (:span ([aria-hidden "true"]) "+5")))))
(buffers:define-kind lines-icon (content atom) (inline) (draw (lambda (node view) (haml (:span "*")))))
(buffers:define-kind lines-card (content atom) (draw (lambda (node view) (haml (:div "a card")))))

(define (make name . nodes) (buffers:make (buffers:free-name name) (apply lines-page '() nodes)))

(define (view) (layout:selected-view))

(define (doc b) (buffers:document b))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

;; The place K characters after where TEXT stands in B.
(define (at b text k)
  (let ([d (doc b)] [n (string-length text)])
    (let loop ([p 0])
      (if (and (<= (+ p n) (document:length d)) (equal? text (document:text d p (+ p n))))
          (+ p k)
          (loop (+ p 1))))))

(define (show! b p)
  (layout:switch-to-buffer b)
  (views:set-mark! (view) #f)
  (views:set-point! (view) p)
  (settle!))

(define (check! b p keys)
  (show! b p)
  (views-test/previews:check-cursors! page (view) (lambda () (show! b p)) keys))

(define (shown b p keys)
  (show! b p)
  (views-test/previews:delay! page 800)
  (let ([seen (cdr (views-test/previews:cursors-shown page (view) keys))])
    (views-test/previews:wait-for-inputs! page (view))
    (views-test/previews:delay! page 0)
    (map vector? seen)))

(define nodes
  (make "nodes" (lines-heading '() "Heading one\n") (lines-text '() "first line\nsecond\n") (lines-heading '() "\n")
        (lines-heading '() (lines-icon '()) "Head: " (lines-label '() "main") (lines-count '()) " some words\n")
        (lines-heading '() "Merge: " (lines-label '() "origin/main") " other words\n") (lines-text '() "last\n")))

(define (each-wrapping thunk)
  (for-each (lambda (wrap?) (buffers:with-buffer nodes (options:set-local! views:wrap-lines wrap?)) (thunk)) '(#t #f)))

(test "Left, Right, Home and End go within and between the lines of nodes at once, where Tuna puts the cursor"
  (check! nodes (at nodes "Heading one" 9) '("<right>" "<right>" "<right>" "<right>" "<home>" "<left>" "<home>" "<right>" "<end>" "<right>"))
  (check! nodes (at nodes "second" 0) '("<end>" "<right>" "<home>" "<end>" "<left>" "<left>" "<home>")))

(test "Shift with them sets the region at once"
  (check! nodes (at nodes "Heading one" 9) '("S-<right>" "S-<right>" "S-<right>" "S-<end>" "S-<home>" "S-<left>" "S-<left>" "<left>"))
  (each-wrapping (lambda () (check! nodes (at nodes "first" 2) '("S-<down>" "S-<down>" "S-<up>" "S-<up>" "S-<up>" "<right>")))))

(test "Up and Down through lines with nodes in them, by rows and by columns, where a node with nothing in it is in no column"
  (each-wrapping (lambda () (check! nodes (at nodes " some words" 4) '("<down>" "<up>" "<down>" "<down>" "<up>" "<up>"))))
  (buffers:with-buffer nodes (options:set-local! views:wrap-lines #f))
  (check! nodes (at nodes " other words" 12) '("<up>" "<down>")))

(test "the column a run of Downs began at outlives the screens between them"
  (show! nodes (at nodes "Heading one" 9))
  (test-browser:press! page "<down>")
  (test-browser:press! page "<down>")
  (settle!)
  (check-equal? (at nodes "second" 6) (views:point (view)))
  (views-test/previews:delay! page 800)
  (let ([seen (views-test/previews:cursors-shown page (view) '("<up>"))])
    (views-test/previews:wait-for-inputs! page (view))
    (views-test/previews:delay! page 0)
    (check-equal? (vector (at nodes "first line" 9) #f) (cadr seen))
    (check-equal? (at nodes "first line" 9) (views:point (view)))))

(define tabs (buffers:make (buffers:free-name "tabs") "all:\n\tcc -o x\n\t\tdeep  tab\nx\ty\tz\n12345678901234567890\n"))

(test "a tab is as wide as its stop in the column Up and Down keep"
  (for-each
    (lambda (width)
      (buffers:with-buffer tabs (options:set-local! views:wrap-lines #f views:tab-width width))
      (for-each (lambda (k) (check! tabs (+ (at tabs "12345" 0) k) '("<up>" "<up>" "<up>" "<up>" "<down>" "<down>" "<down>" "<down>"))) '(1 4 9 17)))
    '(8 3)))

(define cards
  (make "cards" (lines-text '() "above\n") (lines-card '()) (lines-text '() "after the card\nnext\n")))

(test "Home on the line after a card waits: a card holds no newline, so Tuna goes before it"
  (check-equal? '(#f) (shown cards (at cards "after" 3) '("<home>")))
  (check-equal? (- (at cards "after" 0) 2) (views:point (view)))
  (check! cards (at cards "after" 3) '("<end>" "<right>" "<home>")))

(define folded (buffers:make (buffers:free-name "folded") "one line\nhidden\nafter it\nlast\n"))

(test "End in a line with a fold in it waits, and lines beside it show theirs"
  (show! folded 1)
  (views:fold! (view) (at folded "\nhidden" 0) (at folded "hidden" 6))
  (check-equal? '(#f) (shown folded 3 '("<end>")))
  (check! folded (at folded "after" 2) '("<end>" "<home>" "<right>")))

(define (text-shown) (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]').textContent"))

(define (keys! names) (evaluate (format "window.__keys(~a, ~a, 1)" (views:id (view)) names)))

(test "at a node's edge, where several positions are one place, a character typed after an arrow shows at once where Tuna puts it"
  (for-each
    (lambda (p arrow)
      (show! nodes p)
      (views-test/previews:delay! page 800)
      (let ([before (text-shown)])
        (keys! (format "['~a', 'z']" arrow))
        (let ([shown (text-shown)])
          (views-test/previews:wait-for-inputs! page (view))
          (views-test/previews:delay! page 0)
          (check (not (equal? before shown)))
          (check-equal? (text-shown) shown)
          (check-equal? "z" (let ([q (views:point (view))]) (document:text (doc nodes) (- q 1) q)))))
      (test-browser:press! page "DEL"))
    (list (at nodes "Head: " 5) (at nodes "origin/main" 10) (at nodes " other words" 1))
    '("ArrowRight" "ArrowRight" "ArrowLeft")))

(buffers:define-kind lines-barred (inline) (stops none))

;; A control character and a node no cursor may stand in, in lines drawn
;; whole and in one cut into pieces.
(define others
  (let ([text (lambda (n) (list (string-append "ab\x1;cd" (make-string n #\x)) (lines-barred '() "barred") (lines-label '() "in") (lines-label '() "side") " end\n"))])
    (make "others" (apply lines-text '() (text 3)) (apply lines-text '() (text 5000)) (lines-text '() (lines-barred '() "all") "\n"))))

(test "the page puts a cursor where Tuna does at every place it offers one, in lines where nodes start, end and meet, with cards, folds, control characters and cuts"
  (for-each (lambda (b) (show! b 4) (views-test/stops:check-stops! page)) (list nodes cards tabs folded others)))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
