#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (views) (layout) (buffers) (document) (files) (auto-mode) (options) (commands) (ask)
        (markdown) (markdown-test source) (views-test settled))

(options:set! ask:message-writer (lambda (text) (void)))

(define page (test-browser:open (page-options [width 1200] [height 700] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle!)
  (markdown-test/source:settled (views:buffer (layout:selected-view)))
  (views-test/settled:settle! page (views:id (layout:selected-view))))

(define (visit! name text)
  (let ([path (string-append (getenv "HOME") "/" name)])
    (call-with-output-file path (lambda (p) (put-string p text)) 'replace)
    (layout:switch-to-buffer (files:visit path))
    (settle!)))

;; What JS gives for each line as EL.
(define (each-line js)
  (vector->list (evaluate (format "[...document.querySelectorAll('.view-lines[contenteditable=\"true\"] .line')].map((el) => ~a)" js))))

(define (style property) (each-line (format "getComputedStyle(el).getPropertyValue('~a')" property)))

(define long (apply string-append (map (lambda (i) "sixteen letters ") (iota 30))))

(test "prose is in the reading font and at most 80 columns wide, code in the code font, headings in sizes by level; raw, one font and one size"
  (visit! "look.md" (string-append long "\n# One\n## Two\n### Three\n#### Four\n```\ncode\n```\n"))
  (let ([sizes (map (lambda (s) (string->number (substring s 0 (- (string-length s) 2)))) (style "font-size"))] [fonts (style "font-family")])
    (check-equal? '(1 3/2 5/4 9/8 1) (map (lambda (s) (/ (round (* 8 (/ s (car sizes)))) 8)) (list-head (map inexact->exact sizes) 5)))
    (check (not (string=? (car fonts) (list-ref fonts 6))))
    (check-equal? (car fonts) (list-ref fonts 1)))
  (let ([width (evaluate "(() => { const c = document.createElement('span'); c.style.cssText = 'position:absolute;width:1ch'; document.querySelector('.view').append(c); const w = c.getBoundingClientRect().width; c.remove(); return w; })()")])
    (check (<= (abs (- (car (each-line "el.getBoundingClientRect().width")) (* 80 width))) 1)))
  (views:with-view (layout:selected-view) (commands:run markdown:toggle-rich-view))
  (settle!)
  (check-equal? 1 (length (let loop ([l (append (style "font-size") '())] [seen '()]) (cond [(null? l) seen] [(member (car l) seen) (loop (cdr l) seen)] [else (loop (cdr l) (cons (car l) seen))]))))
  (check (> (car (each-line "el.getBoundingClientRect().width")) 1000)))

(define (rects) (each-line "(({ top, height }) => [Math.round(top * 10) / 10, Math.round(height * 10) / 10])(el.getBoundingClientRect())"))

(define (top-of rects k) (vector-ref (list-ref rects k) 0))

(define (at! text)
  (let* ([b (views:buffer (layout:selected-view))] [all (document:text (buffers:document b))] [n (string-length text)])
    (views:set-point! (layout:selected-view) (+ 1 (let loop ([i 0]) (if (string=? text (substring all i (+ i n))) i (loop (+ i 1))))))
    (settle!)))

(test "no line moves up or down as a cursor goes into a code block, a quote, a callout, a rule or a heading"
  (visit! "still.md" "a\n\n# Head\n\n```scheme\n(x)\n\n```\n\n> q\n>\n> r\n\n> [!NOTE]\n> n\n\n---\n\nz\n")
  (let ([before (rects)])
    (for-each (lambda (text) (at! text) (check-equal? (cons text before) (cons text (rects)))) '("Head" "(x)" "```\n\n>" "q" ">\n> r" "[!NOTE]" "---\n\nz" "z"))))

(test "a wrapped list line's rows start under its text"
  (visit! "wrapped.md" (string-append "- " long "\n  1. [ ] " long "\n     " long "\n"))
  (for-each
    (lambda (starts) (check (< 100 (vector-ref starts 0))) (check (< (abs (- (vector-ref starts 0) (vector-ref starts 1))) 1/2)))
    (list-head
      (each-line "(() => { const w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT); let t = null; let k = -1; for (let n = w.nextNode(); n !== null; n = w.nextNode()) { const i = n.data.indexOf('sixteen'); if (i >= 0) { t = n; k = i; break; } } if (t === null) return null; const r = document.createRange(); r.setStart(t, k); r.setEnd(t, t.data.length); const rows = [...r.getClientRects()]; return [rows[0].left, rows[rows.length - 1].left]; })()")
      3)))

(define caret-js
  "((id) => { const c = document.getElementById('view-' + id).shadowRoot.querySelector('#carets > [part~=\"primary\"]:not([hidden])'); if (c === null) return null; const y = c.getBoundingClientRect(); const m = (y.top + y.bottom) / 2; return [...document.querySelectorAll('.view-lines[contenteditable=\"true\"] .line')].findIndex((l) => { const r = l.getBoundingClientRect(); return r.top <= m && m <= r.bottom; }); })")

(define (caret-line) (evaluate (format "~a(~a)" caret-js (views:id (layout:selected-view)))))

(define (press! . keys)
  (if (null? keys)
      '()
      (begin
        (test-browser:press! page (car keys))
        (settle!)
        (let ([line (caret-line)]) (cons line (apply press! (cdr keys)))))))

(test "Down and Up go line by line through a code block, a quote and a rule, the caret painted on each"
  (visit! "through.md" "a\n```\nx\n```\n> q\n>\n---\nz\n")
  (check-equal? '(1 2 3 4 5 6 7) (apply press! (make-list 7 "<down>")))
  (check-equal? '(6 5 4 3 2 1 0) (apply press! (make-list 7 "<up>"))))

;; Where the text WORD of line K starts across.
(define (left-of k word)
  (evaluate (format "(() => { const el = document.querySelectorAll('.view-lines[contenteditable=\"true\"] .line')[~a]; const w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT); for (let n = w.nextNode(); n !== null; n = w.nextNode()) { const i = n.data.indexOf(~s); if (i >= 0) { const r = document.createRange(); r.setStart(n, i); r.setEnd(n, i + 1); return Math.round(r.getBoundingClientRect().left * 4) / 4; } } return null; })()" k word)))

(test "a list line's text stands still as its bullet turns into the text it stands for"
  (visit! "bullets.md" "- one\n  * two\n\nz\n")
  (at! "z\n")
  (let ([before (map left-of '(0 1) '("one" "two"))])
    (at! "- one")
    (check-equal? before (map left-of '(0 1) '("one" "two")))
    (at! "* two")
    (check-equal? before (map left-of '(0 1) '("one" "two")))))

(test "a task's text starts where a bullet's does, at each level"
  (visit! "levels.md" "- one\n  - two\n- [ ] three\n  - [x] four\n\nz\n")
  (at! "z\n")
  (check-equal? (map left-of '(0 1) '("one" "two")) (map left-of '(2 3) '("three" "four"))))

(test "a callout's bar has the colour of its name"
  (visit! "bars.md" "> q\n\n> [!TIP]\n> t\n\nz\n")
  (at! "z\n")
  (let ([bars (style "border-inline-start-color")])
    (check-equal? (evaluate "getComputedStyle(document.querySelector('[data-face=\"markdown.callout.tip\"]')).color") (list-ref bars 3))
    (check (not (equal? (car bars) (list-ref bars 3))))))

(test "a click on a task's box checks it, and its text stands still"
  (visit! "tasks.md" "- [ ] one\n- [x] two\n\nz\n")
  (at! "z\n")
  (let ([before (left-of 0 "one")])
    (test-browser:click! page (test-browser:call (lambda () (car (page-query page ".markdown-box")))))
    (settle!)
    (check-equal? "- [x] one\n- [x] two\n\nz\n" (document:text (buffers:document (views:buffer (layout:selected-view)))))
    (check-equal? '(#t #t) (vector->list (evaluate "[...document.querySelectorAll('.markdown-box > input')].map((b) => b.checked)")))
    (check-equal? before (left-of 0 "one"))))

;; A white PNG of 2000 by 500.
(define white
  #vu8(137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 7 208 0 0 1 244 1 0 0 0 0 77 174 139 206 0 0 2 0 73 68 65 84 120 218
      237 207 49 1 0 0 12 2 32 251 151 214 24 59 6 13 72 223 138 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186
      186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 186 250 141 1 74 85 124 51 10 189 138 104 0 0 0
      0 73 69 78 68 174 66 96 130))

(test "a picture is no wider than the text, and keeps its room before it has loaded"
  (call-with-port (open-file-output-port (string-append (getenv "HOME") "/p.png") (file-options no-fail)) (lambda (p) (put-bytevector p white)))
  (visit! "picture.md" "a\n\n![p](p.png)\n\nb\n")
  (test-runner:wait-until (lambda () (settle!) (eqv? 1 (evaluate "document.querySelectorAll('.rich-text-image').length"))))
  (let ([box (evaluate "(() => { const i = document.querySelector('.rich-text-image').getBoundingClientRect(); const l = document.querySelector('.view-lines .line').getBoundingClientRect(); return [i.width, i.height, l.width]; })()")])
    (check (< (abs (- (vector-ref box 0) (vector-ref box 2))) 1))
    (check (< (abs (- (vector-ref box 1) (/ (vector-ref box 0) 4))) 1)))
  (at! "b")
  (let ([before (rects)])
    (at! "![p]")
    (let ([row (vector-ref (car before) 1)] [after (rects)])
      (check (< (abs (- (top-of after 4) (top-of before 4) row)) 1))
      (check-equal? (top-of before 2) (top-of after 2))))
  (at! "a\n")
  (check-equal? '(1 2 3 4) (apply press! (make-list 4 "<down>"))))

(define (state) (list (views:point (layout:selected-view)) (evaluate "document.querySelectorAll('.markdown-table').length")))

(define (after! key) (test-browser:press! page key) (settle!) (state))

(test "Down and Up go into a table from outside, at the cell across from the cursor, and out at its other side"
  (visit! "table.md" "aaa bbb ccc\n\n| one | two |\n|-----|-----|\n| three | four |\n\nxxx yyy zzz\n")
  (at! "aaa")
  (check-equal? '(1 1) (state))
  (check-equal? '(13 1) (after! "<down>"))
  (check-equal? '(16 0) (after! "<down>"))
  (at! "xxx")
  (after! "<up>")
  (check-equal? 0 (cadr (after! "<up>")))
  (check-equal? 5 (document:line (buffers:document (views:buffer (layout:selected-view))) (views:point (layout:selected-view)))))

(define (mouse! type x y)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        `(("type" . ,type) ("x" . ,(inexact x)) ("y" . ,(inexact y)) ("button" . "left") ("buttons" . ,(if (string=? type "mouseReleased") 0 1)) ("clickCount" . 1))))))

;; Presses, and then lets go, just past the left edge of character K of the
;; first text in a table that holds WORD, and gives what THUNK does between.
(define (press-in-table! word k thunk)
  (let ([at (evaluate (format "(() => { const w = document.createTreeWalker(document.querySelector('.markdown-table'), NodeFilter.SHOW_TEXT); for (let n = w.nextNode(); n !== null; n = w.nextNode()) { const i = n.data.indexOf(~s); if (i >= 0) { const r = document.createRange(); r.setStart(n, i + ~a); r.setEnd(n, i + ~a + 1); const b = r.getBoundingClientRect(); return [b.left + 1, (b.top + b.bottom) / 2]; } } return null; })()" word k k))])
    (mouse! "mousePressed" (vector-ref at 0) (vector-ref at 1))
    (settle!)
    (let ([between (thunk at)])
      (mouse! "mouseReleased" (vector-ref at 0) (vector-ref at 1))
      (settle!)
      between)))

(define (caret-box)
  (evaluate (format "(() => { const c = document.getElementById('view-~a').shadowRoot.querySelector('#carets > [part~~=\"primary\"]:not([hidden])'); if (c === null) return null; const r = c.getBoundingClientRect(); return [r.left, r.top, r.bottom]; })()" (views:id (layout:selected-view)))))

(define (text-from-point n)
  (let ([p (views:point (layout:selected-view))]) (document:text (buffers:document (views:buffer (layout:selected-view))) p (+ p n))))

(test "a press in a cell moves nothing and paints the caret where it was pressed, in styled text too; the release shows the table's text with the cursor on that character"
  (for-each
    (lambda (word k found)
      (visit! "chars.md" "a\n\n| one | t **bold** x\\*y |\n|-----|-----|\n| three | `code` |\n\nz\n")
      (at! "z")
      (let ([before (rects)])
        (press-in-table! word k
          (lambda (at)
            (check-equal? before (rects))
            (let ([c (caret-box)])
              (check (<= (abs (- (vector-ref c 0) (vector-ref at 0))) 3))
              (check (<= (vector-ref c 1) (vector-ref at 1) (vector-ref c 2)))))))
      (check-equal? 0 (evaluate "document.querySelectorAll('.markdown-table').length"))
      (check-equal? found (text-from-point (string-length found))))
    '("one" "bold" "y" "three" "code") '(2 1 0 0 3) '("e |" "old**" "y |" "three" "e`")))

(define (wheel! dy)
  (test-browser:call (lambda () (page-wheel! page (make-point 500 300) 0 dy)))
  (evaluate
    (format "(async () => { const box = document.getElementById('view-~a').shadowRoot.querySelector('#scroller'); for (let last = -1; box.scrollTop !== last;) { last = box.scrollTop; for (let i = 0; i < 12; i++) await new Promise((done) => requestAnimationFrame(done)); } return true; })()"
      (views:id (layout:selected-view))))
  (settle!))

;; Where the line that holds WORD is down the page.
(define (top-of-word word)
  (evaluate (format "[...document.querySelectorAll('.view-lines[contenteditable=\"true\"] .line')].find((l) => l.textContent.includes(~s))?.getBoundingClientRect().top ?? null" word)))

(test "the wheel moves the text as far as it turns and no further, though the cursor it carries comes to a table"
  (define (words from) (apply string-append (map (lambda (i) (format "word~a.\n" (+ from i))) (iota 60))))
  (define table (string-append "| c | d |\n|---|---|\n" (apply string-append (map (lambda (i) "| e | f |\n") (iota 12))) "\n"))
  (visit! "wheel.md" (string-append (words 100) "\n" table (words 200)))
  (at! "word150.")
  ;; The table's top comes a little under the view's.
  (let* ([turn (- (evaluate "document.querySelector('.markdown-table').getBoundingClientRect().top") 10)] [y (- (top-of-word "word205.") turn)])
    (wheel! turn)
    (check (< (abs (- (top-of-word "word205.") y)) 2))
    (check-equal? "\nword200" (text-from-point 8))))

(define (line-of-point) (document:line (buffers:document (views:buffer (layout:selected-view))) (views:point (layout:selected-view))))

;; A page finds a position's place by halving, so whether a table among the
;; rows leads it astray depends on how many come before it.
(test "Down goes to the next line below a drawn table, however many lines are above it"
  (define table "| a | b |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n\n")
  (define (words from n) (apply string-append (map (lambda (i) (format "w~a\n" (+ from i))) (iota n))))
  (for-each
    (lambda (n)
      (visit! (format "above-~a.md" n) (string-append (words 60 n) "\n" table (words 30 3) "end\n"))
      (at! "w30\n")
      (let ([line (line-of-point)])
        (press! "<down>")
        (check-equal? (list n (+ line 1)) (list n (line-of-point)))))
    '(4 8 10 11 12 13 16)))
