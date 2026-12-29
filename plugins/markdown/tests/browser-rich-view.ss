#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (views) (layout) (buffers) (document) (editing) (keys)
        (kill-ring) (options) (ask) (markdown) (markdown-test source) (views-test previews) (views-test settled))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (view) (layout:selected-view))
(define (b) (views:buffer (view)))

(define (settle!)
  (markdown-test/source:settled (b))
  (views-test/settled:settle! page (views:id (view))))

(define (show! text)
  (let* ([i (let loop ([i 0]) (if (char=? (string-ref text i) #\|) i (loop (+ i 1))))]
         [b (markdown-test/source:markdown-buffer "rich.md" (string-append (substring text 0 i) (substring text (+ i 1) (string-length text))))])
    (layout:switch-to-buffer b)
    (views:set-option! (view) views:hide-markup? #t)
    (views:set-point! (view) (+ i 1))
    (settle!)))

;; The primary cursor's line as the page shows it, with | where its caret
;; is painted: at the edge of a character whose box is nearest across, on
;; the caret's row.
(define shown-js
  (string-append
    "((id) => { const c = document.getElementById('view-' + id).shadowRoot.querySelector('#carets > [part~=\"primary\"]:not([hidden])');"
    " if (c === null) return 'no caret'; const box = c.getBoundingClientRect(); const y = (box.top + box.bottom) / 2;"
    " const line = [...document.querySelectorAll('.view-lines[contenteditable=\"true\"] .line')].find((l) => { const r = l.getBoundingClientRect(); return r.top <= y && y <= r.bottom; });"
    " if (line === undefined) return 'no line'; let text = ''; let best = [Infinity, 0]; const r = document.createRange();"
    " const at = (x, top, bottom, k) => { if (top <= y && y <= bottom && Math.abs(x - box.left) < best[0]) best = [Math.abs(x - box.left), k]; };"
    " const w = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);"
    " for (let t = w.nextNode(); t !== null; t = w.nextNode()) for (let i = 0; i < t.data.length; i++) {"
    "   r.setStart(t, i); r.setEnd(t, i + 1); const q = r.getBoundingClientRect(); at(q.left, q.top, q.bottom, text.length); text += t.data[i]; at(q.right, q.top, q.bottom, text.length); }"
    " return text.slice(0, best[1]) + '|' + text.slice(best[1]) + (best[0] > 2 ? ' off by ' + best[0] : ''); })"))

(define (shown) (evaluate (format "~a(~a)" shown-js (views:id (view)))))

(define (steps text keys)
  (show! text)
  (cons (shown)
    (let loop ([keys keys])
      (if (null? keys)
          '()
          (begin
            (test-browser:press! page (car keys))
            (settle!)
            (let ([line (shown)]) (cons line (loop (cdr keys)))))))))

(test "the caret is painted where the cursor is as symbols show and go: Right and Left through strong text"
  (check-equal? '("a| b c" "a |**b** c" "a *|*b** c" "a **|b** c" "a **b|** c" "a **b*|* c" "a **b**| c" "a b |c" "a **b**| c")
    (steps "a| **b** c\n" '("<right>" "<right>" "<right>" "<right>" "<right>" "<right>" "<right>" "<left>"))))

(test "beside a link's hidden symbols too, at the line's start and end, and with Home and End"
  (check-equal? '("|t c" "t| c" "|t c" "t c|" "|t c") (steps "|[t](x) c\n" '("<right>" "<left>" "<end>" "<home>")))
  (check-equal? '("a t|" "a |t" "a t|" "a t|" "a |t") (steps "a [t](x)|\n" '("<left>" "<right>" "<end>" "<left>"))))

(test "each Right through a link moves the caret, and each Left back"
  (check-equal? '("x| ab y" "x |ab y" "x a|b y" "x ab| y" "x ab |y" "x ab| y" "x a|b y" "x |ab y" "x| ab y")
    (steps "x| [ab](u) y\n" '("<right>" "<right>" "<right>" "<right>" "<left>" "<left>" "<left>" "<left>"))))

(test "Down and Up land where the page showed the text and keep their goal, whatever symbols then show"
  (check-equal? '("one|" "**bol|d** c" "one|" "|one" "|**bold** c") (steps "one|\n**bold** c\n" '("<down>" "<up>" "<home>" "<down>")))
  (check-equal? '("ab|" "# H|ead" "ab|") (steps "ab|\n# Head\nx\n" '("<down>" "<up>"))))

(define (faces selector property)
  (test-browser:call (lambda () (map (lambda (e) (element-style e property)) (page-query page selector)))))

(test "symbols shown again keep the element's look: a heading's # its size, strong text its weight"
  (show! "## He|ad **b** c\n")
  (let ([size (car (faces "[data-face=\"markup.heading.2\"]" "font-size"))])
    (check-equal? "|" (substring (shown) 5 6))
    (check-equal? (list size) (faces "[data-face=\"markdown.markup.heading\"]" "font-size"))
    (views:set-point! (view) 11)
    (settle!)
    (check-equal? "## Head **|b** c" (shown))
    (check-equal? "700" (car (faces "[data-face=\"markup.strong\"]" "font-weight")))))

;; The centre of the character at K of the first line as shown.
(define (character-at k)
  (let ([at (evaluate (format "((k) => { const line = document.querySelector('.view-lines[contenteditable=\"true\"] .line'); const w = document.createTreeWalker(line, NodeFilter.SHOW_TEXT); for (let t = w.nextNode(); t !== null; t = w.nextNode()) { if (k < t.data.length) { const r = document.createRange(); r.setStart(t, k); r.setEnd(t, k + 1); const q = r.getBoundingClientRect(); return [q.left + q.width * 0.3, (q.top + q.bottom) / 2]; } k -= t.data.length; } return null; })(~a)" k))])
    (cons (vector-ref at 0) (vector-ref at 1))))

(define (mouse! type at buttons clicks)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" (car at)) (cons "y" (cdr at)) (cons "button" (if (string=? type "mouseMoved") "none" "left"))
              (cons "buttons" buttons) (cons "clickCount" clicks))))))

(define (click! k clicks)
  (let ([at (character-at k)])
    (do ([i 1 (+ i 1)]) ((> i clicks))
      (mouse! "mousePressed" at 1 i)
      (settle!)
      (mouse! "mouseReleased" at 0 i)
      (settle!))))

;; What the view shows and the text it has selected, #f where none.
(define (selected)
  (let ([p (views:point (view))] [m (views:mark (view))])
    (list (shown) (and m (document:text (buffers:document (b)) (min p m) (max p m))))))

(define (clicked k clicks) (click! k clicks) (selected))

(options:set! ask:message-writer (lambda (text) (void)))

(test "C-c C-x C-m switches the view"
  (show! "|x **b**\n")
  (test-browser:press! page "C-c C-x C-m")
  (settle!)
  (check-equal? "|x **b**" (shown))
  (test-browser:press! page "C-c C-x C-m")
  (settle!)
  (check-equal? "|x b" (shown)))

(test "a click shows the symbols where it puts the cursor and hides those it leaves, as a key does"
  (show! "|x aa **bold** cc _d_\n")
  (check-equal? '("x aa **bo|ld** cc d" #f) (clicked 7 1))
  (test-browser:press! page "<right>")
  (settle!)
  (check-equal? "x aa **bol|d** cc d" (shown))
  (check-equal? '("x aa bold |cc d" #f) (clicked 14 1))
  (check-equal? '("x aa bold cc _|d_" #f) (clicked 13 1)))

(define (line-text) (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"] .line').textContent"))

(test "while a button is held and drags, no symbol shows or goes; at the release they are where the cursor is"
  (show! "x **a|a** _bb_ [cc](u) `dd` e\n")
  (let ([was (line-text)] [a (character-at 3)] [z (character-at 15)])
    (check-equal? "x **aa** bb cc dd e" was)
    (mouse! "mousePressed" (character-at 10) 1 1)
    (settle!)
    (check-equal? was (line-text))
    (for-each
      (lambda (k)
        (mouse! "mouseMoved" (character-at k) 1 0)
        (settle!)
        (check-equal? was (line-text)))
      '(12 16 5 3 16))
    (mouse! "mouseReleased" (character-at 16) 0 1)
    (settle!)
    (check-equal? "x aa bb cc `dd` e" (line-text))))

(define (clicked-at-once k clicks)
  (let ([at (character-at k)])
    (do ([i 1 (+ i 1)]) ((> i clicks))
      (mouse! "mousePressed" at 1 i)
      (mouse! "mouseReleased" at 0 i))
    (settle!)
    (selected)))

(test "a double and a triple click take the word and the line that were under the pointer, however short the word, however late Tuna's screens"
  (define (all click!)
    (for-each
      (lambda (case)
        (show! (car case))
        (check-equal? (caddr case) (click! (cadr case) 2))
        (show! (car case))
        (check-equal? (cadddr case) (cadr (click! (cadr case) 3))))
      '(("|x **a** cc\n" 2 ("x **a|** cc" "a") "x **a** cc\n") ("|x **one** cc\n" 2 ("x **one|** cc" "one") "x **one** cc\n")
        ("|x **one** cc\n" 4 ("x **one|** cc" "one") "x **one** cc\n") ("|x `a` ~~b~~ cc\n" 4 ("x a ~~b|~~ cc" "b") "x `a` ~~b~~ cc\n")
        ("|# He **is** ##\n" 5 ("# He **is|** ##" "is") "# He **is** ##\n") ("**b|** _c_ d\n" 6 ("b _c|_ d" "c") "**b** _c_ d\n"))))
  (all clicked)
  (all clicked-at-once)
  (evaluate "(window.__delay = 300, true)")
  (all clicked-at-once)
  (evaluate "(window.__delay = 0, true)"))

(test "a drag takes the text that was under it, into a link, out of strong text, and markup of what it takes whole or the release shows"
  (define (dragged text from to)
    (show! text)
    (let ([a (character-at from)] [z (character-at to)])
      (mouse! "mousePressed" a 1 1)
      (settle!)
      (do ([i 1 (+ i 1)]) ((> i 8))
        (mouse! "mouseMoved" (cons (+ (car a) (* i 1/8 (- (car z) (car a)))) (cdr a)) 1 0)
        (settle!))
      (mouse! "mouseReleased" z 0 1)
      (settle!)
      (test-browser:press! page "M-w")
      (list (shown) (kill-ring:text (car (kill-ring:entries))))))
  (check-equal? '("x ab. See the tide| y" "ab. See the [tide](u)") (dragged "|x ab. See the [tide](u) y\n" 2 18))
  (check-equal? '("x **bold**| y" "old**") (dragged "|x **bold** y\n" 3 6))
  (check-equal? '("x bold and link e|nd" "old and [link](u) e") (dragged "|x **bold** and [link](u) end\n" 3 17)))

(test "an address longer than a piece of a line hides, and the keys go around it"
  (check-equal? '("a |t c" "a t c|" "a t |c" "a t| c")
    (steps (string-append "a |[t](" (make-string 9000 #\x) ") c\n") '("<end>" "<left>" "<left>"))))
