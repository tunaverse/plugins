#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (buffers) (document) (files) (layout) (layout-split) (views) (options) (editing)
        (diff-gutter) (diff-gutter-test) (views-test box) (views-test settled) (views-test pixels))

(define page (test-browser:open (page-options [width 900] [height 700] [color-scheme (color-scheme light)])))

(views-test/box:install! page)
(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)

(define (lines . texts) (apply string-append (map (lambda (t) (string-append t "\n")) texts)))

;; Blocks leave no pixel of a row bare, so whatever of a row shows where
;; none should is seen.
(define blocks (make-string 300 #\x2588))

;; Line 1 follows a deletion; 2 and 3 are staged; 5, 6 and 7 are added,
;; 6 long; 9 is changed; 11 follows a deletion, and so does the end.
(define committed (lines "top" "one" "two" "three" "four" "eight" (string-append "old " blocks) "ten" "gone" "eleven" "bottom"))
(define staged (lines "top" "one" "2" "3" "four" "eight" (string-append "old " blocks) "ten" "gone" "eleven" "bottom"))
(define worktree (lines "one" "2" "3" "four" "five" (string-append "six " blocks) "seven" "eight" "new" "ten" "eleven"))

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

(define (line-box line)
  (vector->list (view-js (format "(() => { const r = view.querySelectorAll('.line')[~a].getBoundingClientRect(); return [r.left, r.top, r.bottom]; })()" (- line 1)))))

(define (left) (view-js "scrollBox(view).getBoundingClientRect().left"))

(define (scroll-to! x)
  (view-js (format "(scrollBox(view).scrollLeft = ~a, true)" x))
  (settle!))

(define b #f)

;; The buffer is shown before it has a base, as before git answers.
(test "a file's text stays where it is when its marks come, whole lines or none"
  (call-with-output-file (diff-gutter-test:path "marks.txt") (lambda (p) (put-string p worktree)) 'replace)
  (set! b (files:visit (diff-gutter-test:path "marks.txt")))
  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
  (layout:switch-to-buffer b)
  (settle!)
  (check-equal? 0 (view-js "view.querySelectorAll('.diff-gutter-mark').length"))
  (let ([before (map line-box '(1 2 5 11))])
    (diff-gutter-test:visit! "marks.txt" worktree committed staged)
    (diff-gutter:refresh-base! b)
    (diff-gutter:current-hunks b)
    (settle!)
    (check-equal? 9 (view-js "view.querySelectorAll('.diff-gutter-mark').length"))
    (check-equal? before (map line-box '(1 2 5 11)))
    (check-equal? 8 (- (car (car before)) (left)))))

(define (ground) (car (views-test/pixels:colours page (left) (cadr (line-box 4)) (+ (left) 8) (caddr (line-box 4)))))

;; Where lines wrap a block's edge may show in the gap's last pixel.
(define (marks-beside from to)
  (let ([ground (ground)] [x (left)])
    (remp (lambda (c) (equal? c ground)) (views-test/pixels:colours page x (cadr (line-box from)) (+ x 7) (caddr (line-box to))))))

(define (check-bar from to wide)
  (let* ([colours (marks-beside from to)] [x (left)] [ground (ground)] [top (cadr (line-box from))] [bottom (caddr (line-box to))]
         [rows (- bottom top)])
    (check-equal? 1 (length colours))
    (check (< (abs (- (* wide rows) (views-test/pixels:other-pixels page x top (+ x 7) bottom ground))) (* 2 wide)))
    (car colours)))

(define (check-bars)
  (views-test/pixels:take! page)
  (let ([staged (check-bar 2 3 3)] [added (check-bar 5 7 3)] [changed (check-bar 9 9 3)] [ground (ground)])
    (check-equal? '() (marks-beside 4 4))
    (check-equal? 3 (length (list staged added changed)))
    (check (not (equal? added changed)))
    (check (< 3 (views-test/pixels:wcag-contrast staged ground) (views-test/pixels:wcag-contrast changed ground)))
    (check (< 1.5 (views-test/pixels:wcag-contrast staged changed)))))

(test "a bar 3 px wide stands beside changed lines with no seam between two of them, staged lines' paler and still plain against the ground, in the light and in the dark, at every text scale and sideways scroll"
  (check-bars)
  (scroll-to! 60)
  (check-bars)
  (views-test/pixels:emulate! page 'dark #f)
  (settle!)
  (check-bars)
  (views-test/pixels:emulate! page 'light #f)
  (for-each
    (lambda (scale)
      (views:set-text-scale! b scale)
      (settle!)
      (check-bars))
    '(1 2 -1 #f))
  (scroll-to! 0))

(test "where lines wrap the bar runs beside all the rows of a line"
  (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
  (settle!)
  (let ([r (line-box 6)]) (check (> (- (caddr r) (cadr r)) 60)))
  (check-bars)
  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
  (settle!))

(test "a deletion's mark is whole: half above and half below where the lines around it meet, and below the edge before the first line"
  (views-test/pixels:take! page)
  (let* ([x (left)] [ground (ground)]
         [size (lambda (top bottom) (views-test/pixels:other-pixels page x top (+ x 8) bottom ground))]
         [first (cadr (line-box 1))] [middle (cadr (line-box 11))] [last (caddr (line-box 11))]
         [whole (size first (+ first 8))])
    (check (> whole 15))
    (check-equal? 0 (size (+ first 8) (caddr (line-box 1))))
    (for-each
      (lambda (y)
        (check-equal? whole (size (- y 4) (+ y 4)))
        (check-equal? (size (- y 4) y) (size y (+ y 4)))
        (check-equal? whole (size (- y 9) (+ y 9))))
      (list middle last))))

(define (mouse! x y . types)
  (test-browser:call
    (lambda ()
      (for-each
        (lambda (type)
          (cdp-call (page-session page) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))
                  (cons "button" (if (string=? type "mouseMoved") "none" "left")) (cons "buttons" (if (string=? type "mousePressed") 1 0))
                  (cons "clickCount" (if (string=? type "mouseMoved") 0 1)))))
        types)))
  (settle!))

(test "a mark shows the pointer in the whole gap, and looks and stands as it did under it"
  (let ([before (map line-box '(8 9 10))])
    (mouse! (+ (left) 7) (+ (cadr (line-box 9)) 2) "mouseMoved")
    (check-equal? "pointer" (view-js "(() => { const r = scrollBox(view).getBoundingClientRect(); const l = view.querySelectorAll('.line')[8].getBoundingClientRect(); return getComputedStyle(document.elementFromPoint(r.left + 7, l.top + 2)).cursor; })()"))
    (views-test/pixels:take! page)
    (check-bar 9 9 3)
    (check-equal? before (map line-box '(8 9 10)))))

(define (old) (view-js "view.querySelectorAll('.diff-gutter-old').length"))

(test "a click in the gap's far edge opens a mark's change, the upper half of a deletion's too"
  (mouse! (+ (left) 7) (- (caddr (line-box 9)) 2) "mousePressed" "mouseReleased")
  (check-equal? 1 (old))
  (scroll-to! 0)
  (mouse! (+ (left) 3) (- (cadr (line-box 11)) 2) "mousePressed" "mouseReleased")
  (check-equal? 2 (old))
  (mouse! (+ (left) 3) (+ (cadr (line-box 11)) 2) "mousePressed" "mouseReleased")
  (check-equal? 1 (old)))

(define (old-js expression)
  (view-js (format "(() => { const old = view.querySelector('.diff-gutter-old'); const start = scrollBox(view).getBoundingClientRect().left + 8; return ~a; })()" expression)))

(test "an opened change's old lines scroll with the text, its buttons stay where the text starts however far it scrolls, and neither shows left of there"
  (for-each
    (lambda (x)
      (scroll-to! x)
      (check-equal? (list (- x) 0)
        (vector->list (old-js "[old.querySelector('.diff-gutter-old-lines'), old.querySelector('.ui-button-row')].map((e) => Math.round(e.getBoundingClientRect().left - start))")))
      (views-test/pixels:take! page)
      (check-bar 9 9 3)
      ;; The lines' colour goes on to the view's edge past their box.
      (let ([edges (vector->list (old-js "(() => { const r = old.querySelector('.diff-gutter-old-lines').getBoundingClientRect(); return [r.top, scrollBox(view).getBoundingClientRect().right]; })()"))])
        (check (not (exists (lambda (c) (equal? c (ground)))
                            (views-test/pixels:colours page (- (cadr edges) 40) (car edges) (- (cadr edges) 20) (+ (car edges) 1)))))))
    '(0 30 60 1600)))

(test "opening a change makes the view scroll no further sideways than its text"
  (let ([opened (view-js "scrollBox(view).scrollWidth")])
    (scroll-to! 0)
    (mouse! (+ (left) 3) (- (caddr (line-box 9)) 2) "mousePressed" "mouseReleased")
    (check-equal? 0 (old))
    (check-equal? (view-js "scrollBox(view).scrollWidth") opened)))

(test "under forced colours a staged bar is told from an unstaged one by its shape"
  (views-test/pixels:emulate! page 'light #t)
  (settle!)
  ;; The outline of the selected view would cover part of the gap.
  (evaluate "(document.querySelector('.layout-view.selected').style.setProperty('--tuna-focus-width', '0px'), true)")
  (views-test/pixels:take! page)
  (let ([staged (marks-beside 2 3)] [changed (marks-beside 9 9)])
    (check-equal? '((0 0 0)) changed)
    (check-equal? changed staged)
    (let ([x (left)] [ground (ground)])
      (define (share line) (views-test/pixels:other-pixels page x (cadr (line-box line)) (+ x 8) (caddr (line-box line)) ground))
      (check-equal? (* 2 (share 9)) (* 3 (share 2)))))
  (views-test/pixels:emulate! page 'light #f))

(test "a page goes on drawing when a view with marks and an opened change is split and then fills the layout again"
  (scroll-to! 0)
  (mouse! (+ (left) 3) (- (caddr (line-box 9)) 2) "mousePressed" "mouseReleased")
  (test-browser:press! page "C-x 3")
  (settle!)
  (views-test/pixels:take! page)
  (check-equal? 2 (evaluate "document.querySelectorAll('.view:has(.diff-gutter-mark)').length"))
  (test-browser:press! page "C-x 1")
  (settle!)
  (views-test/pixels:take! page)
  (scroll-to! 60)
  (views-test/pixels:take! page)
  (check-equal? 9 (evaluate "document.querySelectorAll('.diff-gutter-mark').length")))

(test "under forced colours a staged deletion is a triangle in outline: as tall as an unstaged one, in one piece, its middle bare"
  (views-test/pixels:resize! page 900 700 4)
  (diff-gutter-test:visit! "cut.txt" (lines "one" "two" "three" "four" "five") (lines "one" "two" "a" "three" "four" "b" "five") (lines "one" "two" "three" "four" "b" "five"))
  (views-test/pixels:emulate! page 'light #t)
  (settle!)
  (evaluate "(document.querySelector('.layout-view.selected').style.setProperty('--tuna-focus-width', '0px'), true)")
  (let* ([shape (view-js "[...view.querySelectorAll('.diff-gutter-mark')].map((m) => [m.hasAttribute('data-pale'), m.dataset.kind].join(' '))")]
         [start (view-js "(() => { const m = view.querySelector('.diff-gutter-mark'); return m.getBoundingClientRect().left + parseFloat(getComputedStyle(m, '::before').insetInlineStart); })()")]
         [ink (lambda (line x0 x1 y0 y1)
                (let ([y (cadr (line-box line))])
                  (views-test/pixels:other-pixels page (+ start x0) (+ y y0) (+ start x1) (+ y y1) '(255 255 255))))])
    (check-equal? '#("true deleted" "false deleted") shape)
    (views-test/pixels:take! page)
    (for-each
      (lambda (line)
        (check (> (ink line 0 1 -4 -3) 0))
        (check (> (ink line 0 1 3 4) 0))
        (check (> (ink line 4 6 -1 1) 0)))
      '(3 5))
    (check (> (ink 3 2 3 -3 -1) 0))
    (check (> (ink 3 2 3 1 3) 0))
    (check-equal? 0 (ink 3 1.5 2.5 -1/2 1/2))
    (check (> (ink 5 1.5 2.5 -1/2 1/2) 0)))
  (views-test/pixels:emulate! page 'light #f)
  (views-test/pixels:resize! page 900 700 1))
