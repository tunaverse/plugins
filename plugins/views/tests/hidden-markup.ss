#!tuna
(import (tuna) (test) (views) (buffers) (document) (options) (commands) (keys) (layout) (editing) (test-user) (web) (views-test page))

(options:set! views:wrap-lines #f)

;; An element is written between ( and ), [ and ], or { and }, whose
;; cursors show it touching, none or line; each bracket is markup, and so
;; is what follows a ; up to the element's end.
(define (marked text)
  (let ([b (buffers:make (buffers:free-name "marked") text)])
    (define (add! start end value) (buffers:add-span! (buffers:layer b views:markup) start end value))
    (let loop ([i 0] [open '()] [tail #f])
      (when (< i (string-length text))
        (let ([p (+ i 1)] [c (string-ref text i)])
          (case c
            [(#\( #\[ #\{) (add! p (+ p 1) 'hidden) (loop (+ i 1) (cons p open) #f)]
            [(#\;) (loop (+ i 1) open p)]
            [(#\) #\] #\})
             (add! (or tail p) (+ p 1) 'hidden)
             (add! (car open) (+ p 1) (case c [(#\)) 'touching] [(#\]) 'none] [else 'line]))
             (loop (+ i 1) (cdr open) #f)]
            [else (loop (+ i 1) open tail)]))))
    b))

(define (rich b)
  (let ([v (views:make b)])
    (views:set-option! v views:hide-markup? #t)
    (views:set-point! v (- (document:length (buffers:document b)) 1))
    v))

(define (lines v)
  (map test-user:element-text
       (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
               (test-user:elements (views-test/page:element-for-no-client v) "line"))))

(define (line-at v p)
  (views:set-point! v p)
  (car (lines v)))

(define (stops v from next)
  (let loop ([p from] [acc '()])
    (let ([q (next v p)]) (if q (loop q (cons q acc)) (reverse acc)))))

(test "a view hides markup only while views:hide-markup? is on in it, and a view with it off draws the same whether text is marked or not"
  (let* ([b (marked "a (b) c\n")] [plain (buffers:make (buffers:free-name "plain") "a (b) c\n")]
         [raw (views:make b)] [v (rich b)]
         [html (lambda (view) (map (lambda (l) (cddr l)) (test-user:elements (views-test/page:element-for-no-client view) "line")))])
    (check-equal? '("a (b) c" "") (lines raw))
    (check-equal? '("a b c" "") (lines v))
    (check-equal? (html (views:make plain)) (html raw))
    (check-equal? '() (views:hidden-ranges raw 1 8))
    (check-equal? '((3 . 4) (5 . 6)) (views:hidden-ranges v 1 8))
    (check-equal? '((5 . 6)) (views:hidden-ranges v 4 8))))

(test "a buffer's own value of views:hide-markup?, as a mode sets, holds in each of its views that has none"
  (let* ([b (marked "a (b) c\n")] [v (views:make b)] [raw (views:make b)])
    (buffers:with-buffer b (options:set-local! views:hide-markup? #t))
    (views:set-option! raw views:hide-markup? #f)
    (check-equal? '("a b c" "a (b) c") (list (car (lines v)) (car (lines raw))))
    (check-equal? '((3 . 4) (5 . 6)) (views:hidden-ranges v 1 8))))

(test "a touching element shows its markup with a cursor in it or at either end; a line one with a cursor on its line; a none one with no cursor put in it"
  (let ([touching (rich (marked "a (b) c\n\n"))] [none (rich (marked "a [b;xy] c\n\n"))] [line (rich (marked "a {b} c\nd\n"))])
    (check-equal? '("a b c" "a (b) c" "a (b) c" "a (b) c" "a (b) c" "a b c") (map (lambda (p) (line-at touching p)) '(2 3 4 5 6 7)))
    (check-equal? (make-list 7 "a b c") (map (lambda (p) (line-at none p)) '(3 4 5 6 7 8 9)))
    (check-equal? '("a {b} c" "a {b} c" "a b c") (map (lambda (p) (line-at line p)) '(1 8 9)))))

(test "of elements in one another each that holds the cursor shows its own markup"
  (let ([v (rich (marked "(a [b;x] c) d\n"))])
    (check-equal? '("a b c d" "(a b c) d" "(a b c) d") (map (lambda (p) (line-at v p)) '(13 1 5)))
    (let ([v (rich (marked "(a (b;x) c) d\n"))])
      (check-equal? '("(a b c) d" "(a (b;x) c) d" "(a b c) d") (map (lambda (p) (line-at v p)) '(1 6 11))))))

(test "each cursor of a view shows its element's markup, and another view of the buffer none of it"
  (let* ([b (marked "(a) (b) (c)\n")] [v (rich b)] [w (rich b)] [raw (views:make b)])
    (views:set-point! v 2)
    (views:add-cursor! v 10)
    (views:set-point! w 6)
    (check-equal? '("(a) b (c)" "a (b) c" "(a) (b) (c)") (map car (map lines (list v w raw))))))

(test "motion stops once at hidden markup, at the end it meets, and steps through what shows"
  (let ([v (rich (marked "a [b;xy] c\n"))])
    (views:set-point! v 1)
    (check-equal? '(2 3 5 10 11 12) (stops v 1 views:next-stop))
    (check-equal? '(11 10 9 4 2 1) (stops v 12 views:previous-stop))
    (check-equal? '(5 10 2) (list (views:next-stop v 4) (views:next-stop v 5) (views:previous-stop v 4))))
  (let ([v (rich (marked "a (b) c\n"))])
    (views:set-point! v 4)
    (check-equal? '(5 6 7 8 9) (stops v 4 views:next-stop))))

(test "hidden markup of two elements side by side is one stop"
  (let ([v (rich (marked "c[a;x][b;y]d\n"))])
    (check-equal? '(2 4 9 13 14) (stops v 1 views:next-stop))
    (check-equal? '(12 8 3 1) (stops v 13 views:previous-stop))))

(test "where the text ends with hidden markup motion goes past it at once, so no step is without a move seen"
  (let ([v (rich (marked "[a;x] [b;y]"))])
    (check-equal? '(3 7 12) (stops v 2 views:next-stop))
    (check-equal? '(8 6 1) (stops v 12 views:previous-stop)))
  (let ([v (rich (marked "a [b;xy] c\n"))])
    (views:narrow! v 1 9)
    (check-equal? '(2 3 9) (stops v 1 views:next-stop))))

(test "a cursor put in hidden markup goes to the end of it that it meets, or past it from there"
  (define (put from to)
    (let ([v (rich (marked "a [b;xyz] c\n"))])
      (views:set-point! v from)
      (views:set-point! v to)
      (list (views:point v) (car (lines v)))))
  (check-equal? '((5 "a b c") (10 "a b c") (10 "a b c") (5 "a b c")) (map (lambda (from) (put from 7)) '(1 12 5 10))))

(test "a cursor that markup is made around stays, and the element shows until the cursor leaves the markup"
  (let* ([b (buffers:make (buffers:free-name "typed") "a [b;xy] c\n")] [v (rich b)] [layer (buffers:layer b views:markup)])
    (views:set-point! v 7)
    (buffers:set-spans! layer 1 12 '((3 9 none) (3 4 hidden) (5 9 hidden)))
    (check-equal? '(7 "a [b;xy] c") (list (views:point v) (car (lines v))))
    (buffers:insert! b 7 "z")
    (views:set-point! v 8)
    (check-equal? '(8 "a [b;xzy] c") (list (views:point v) (car (lines v))))
    (check-equal? "a b c" (line-at v 5))))

(test "text typed at an element's edges stays out of it and out of its markup, and text typed in it moves its end"
  (define (after p text)
    (let* ([b (marked "a (b) c\n")] [v (rich b)])
      (buffers:insert! b p text)
      (car (lines v))))
  (check-equal? '("a xb c" "a xb c" "a bx c" "a bx c") (map (lambda (p) (after p "x")) '(3 4 5 6)))
  (check-equal? '("a b" "a b") (map (lambda (p) (substring (after p "\n") 0 3)) '(6 7))))

(test "an element's markup goes with it, and markup an edit breaks across lines is shown"
  (let* ([b (marked "a (b) [c;xy]\n")] [v (rich b)])
    (buffers:replace! b 3 6 "")
    (check-equal? '("a  c" "") (lines v))
    (buffers:insert! b 7 "\n")
    (check-equal? '("a  c;" "xy]" "") (lines v))))

(test "markup in a fold is left to the fold, which draws nothing for it"
  (let ([v (rich (marked "a (b)\n(c)\nd\n"))])
    (views:fold! v 6 10)
    (check-equal? '("a b…" "d" "") (lines v))
    (check-equal? '("4" "6") (map (lambda (e) (test-user:element-attribute e "data-to"))
                                  (test-user:elements (views-test/page:element-for-no-client v) "datum")))))

(test "the ranges a deletion may take leave out hidden markup, but that of elements it takes whole"
  (let ([v (rich (marked "a (b) [c;xy] d\n"))])
    (check-equal? '((1 . 3) (4 . 5)) (views:shown-ranges v 1 5))
    (check-equal? '((1 . 6)) (views:shown-ranges v 1 6))
    (check-equal? '((1 . 7) (8 . 9)) (views:shown-ranges v 1 10))
    (check-equal? '((1 . 16)) (views:shown-ranges v 1 16))
    (check-equal? '() (views:shown-ranges v 10 12))
    (check-equal? '() (views:shown-ranges v 2 2))))

(test "a range whose markup a view is told to show shows it until the view is told otherwise or shows another buffer"
  (let* ([b (marked "a [b;xy] c\n")] [v (rich b)])
    (views:set-shown-markup! v 8 9)
    (check-equal? "a [b;xy] c" (car (lines v)))
    (buffers:insert! b 1 "zz")
    (check-equal? "zza [b;xy] c" (car (lines v)))
    (views:set-shown-markup! v 11 12)
    (check-equal? "zza b c" (car (lines v)))
    (views:set-shown-markup! v 8 9)
    (views:set-shown-markup! v)
    (check-equal? "zza b c" (car (lines v)))
    (views:set-shown-markup! v 8 9)
    (views:set-buffer! v (marked "[a;x]\n"))
    (views:set-buffer! v b)
    (check-equal? "zza b c" (car (lines v)))))

(test "a line cut in pieces leaves out markup longer than a piece"
  (options:set! views:wrap-lines #t)
  (let ([v (rich (marked (string-append "a [b;" (make-string 9000 #\x) "] c\n")))])
    (check-equal? '("a b c" "") (lines v)))
  (options:set! views:wrap-lines #f))

(define (stand-in-buffer)
  (let ([b (buffers:make (buffers:free-name "stand-in") "a [x] b\n---\nc\n")])
    (buffers:set-spans! (buffers:layer b views:markup) 0 15
      '((3 6 none) (3 6 ((hidden . "BOX"))) (9 12 line) (9 12 ((hidden . "RULE")))))
    b))

(test "markup marked with a datum is drawn as it where it is hidden, and motion and deletion take it as one thing seen"
  (let ([v (rich (stand-in-buffer))])
    (check-equal? '("a BOX b" "RULE" "c" "") (lines v))
    (check-equal? '(2 3 6 7 8 9) (list-head (stops v 1 views:next-stop) 6))
    (check-equal? '(9 8 7 6 3 2) (list-head (stops v 12 views:previous-stop) 6))
    (check-equal? '(() ((3 . 6))) (list (views:unseen-ranges v 1 8) (views:hidden-ranges v 1 8)))
    (check-equal? '((5 . 7)) (views:shown-ranges v 5 7))
    (check-equal? '("a BOX b" "---" "c" "") (begin (views:set-point! v 9) (lines v)))))

(define (line-breaks v)
  (map (lambda (l) (pair? (filter (lambda (x) (and (pair? x) (eq? (car x) 'br))) (cdr l))))
       (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
               (test-user:elements (views-test/page:element-for-no-client v) "line"))))

(test "a line whose text is all hidden is drawn as an empty line, with a line's height"
  (let ([v (rich (marked "a\n{;xy}\nb\n"))])
    (check-equal? '("a" "" "b" "") (lines v))
    (check-equal? '(#f #t #f #t) (line-breaks v))))

(define layout-view (layout:selected-view))

(define (show-selected! text point)
  (let ([b (marked text)])
    (views:set-buffer! layout-view b)
    (views:set-option! layout-view views:hide-markup? #t)
    (views:set-point! layout-view point)
    (test-user:press! "C-l")
    b))

(define (first-line) (car (lines layout-view)))

(define (state) (list (views:point layout-view) (first-line)))

(test "a click and a key that put the cursor in one place show the same, and a held button changes nothing until it is released"
  (show-selected! "a (b) (cd) e\n" 1)
  (test-user:click! layout-view 9)
  (check-equal? '(9 "a b (cd) e") (state))
  (test-user:press-button! layout-view 4)
  (check-equal? '(4 "a b (cd) e") (state))
  (test-user:move-pointer! 1)
  (check-equal? '(1 "a b (cd) e") (state))
  (test-user:release-button! 1)
  (check-equal? '(1 4 "a b cd e") (list (views:point layout-view) (views:mark layout-view) (first-line)))
  (test-user:drag! layout-view 1 5)
  (check-equal? '(5 1 "a (b) cd e") (list (views:point layout-view) (views:mark layout-view) (first-line)))
  (test-user:click! layout-view 12)
  (check-equal? '(12 "a b cd e") (state)))

(test "a click that drops cursors hides what they showed"
  (show-selected! "(a) (b) c\n" 2)
  (views:add-cursor! layout-view 6)
  (test-user:click! layout-view 10)
  (check-equal? '((10) "a b c") (list (map views:cursor-point (views:cursors layout-view)) (first-line))))

(test "under a held button an edit moves what shows with its text, in every view of the buffer"
  (let ([b (show-selected! "a (b) (cd) e\n" 4)] [other #f])
    (set! other (views:make b))
    (views:set-option! other views:hide-markup? #t)
    (views:set-point! other 9)
    (test-user:press-button! layout-view 12)
    (buffers:insert! b 1 "zz")
    (views:set-point! other 1)
    (test-user:settle)
    (check-equal? '("zza (b) cd e" "zza b (cd) e") (list (first-line) (car (lines other))))
    (views:set-point! layout-view 14)
    (test-user:settle)
    (test-user:release-button! 14)
    (check-equal? '("zza b cd e" "zza b cd e") (list (first-line) (car (lines other))))))

(define (selection) (list (views:mark layout-view) (views:point layout-view)))

(test "a second and a third press act where the first landed, though what shows has moved the text under the pointer; with an edit between, where they land"
  (define (clicked! first second key between!)
    (let ([b (show-selected! "a (b) cd\n" 1)])
      (test-user:click! layout-view first)
      (between! b)
      (test-user:click! layout-view second key)
      (selection)))
  (check-equal? '(4 5) (clicked! 4 3 "<double-mouse-1>" (lambda (b) #f)))
  (check-equal? '(1 10) (clicked! 4 3 "<triple-mouse-1>" (lambda (b) #f)))
  (check-equal? '(9 11) (clicked! 4 10 "<double-mouse-1>" (lambda (b) (buffers:insert! b 1 "zz") (test-user:settle))))
  (check-equal? '(7 9) (begin (clicked! 4 3 "<double-mouse-1>" (lambda (b) #f)) (test-user:click! layout-view 8) (test-user:click! layout-view 7 "<double-mouse-1>") (selection))))

(test "the hand's scroll takes the cursor to the nearest row where nothing that shows changes, or to the nearest row where there is none"
  (define (scrolled text)
    (let* ([page (views-test/page:open 400)] [v (rich (marked text))])
      (views:set-point! v 1)
      (test-user:press! "C-l")
      (views-test/page:report! page v 30 0 #f)
      (views-test/page:report! page v 30 0 #t)
      (document:line (buffers:document (views:buffer v)) (views:point v))))
  (define (rows plain) (apply string-append (map (lambda (i) (format (if (memv i plain) "l~a\n" "{l~a}\n") (+ i 10))) (iota 80))))
  (check-equal? '(34 31 30) (map scrolled (list (rows '(33 40)) (rows '(30 33)) (rows '())))))

(test "C-v and M-v put the cursor on the row they put it on in a view that hides nothing"
  (let ([page (views-test/page:open 400)] [text (apply string-append (map (lambda (i) (format (if (= i 35) "l~a\n" "{l~a}\n") (+ i 100))) (iota 200)))])
    (define (landed hide? keys from top)
      (let ([b (show-selected! text 1)])
        (views:set-option! layout-view views:hide-markup? hide?)
        (views:set-point! layout-view (document:line-start (buffers:document b) from))
        (test-user:settle)
        (views-test/page:set-answer! page (views-test/page:report-answer page layout-view top))
        (test-user:press! (views-test/page:client page) keys)
        (document:line (buffers:document b) (views:point layout-view))))
    (check-equal? '(19 19) (map (lambda (hide?) (landed hide? "C-v" 1 19)) '(#f #t)))
    (check-equal? '(59 59) (map (lambda (hide?) (landed hide? "M-v" 100 40)) '(#f #t)))
    (views-test/page:set-answer! page (lambda (name value) 'null))))

(test "the hand's scroll leaves the cursor in view where the first row in view is in the middle of a wrapped line"
  (options:set! views:wrap-lines #t)
  (let* ([page (views-test/page:open 400)] [b (marked (string-append (make-string 300 #\x) "\n" (apply string-append (map (lambda (i) "{ab}\n") (iota 40)))))] [v (rich b)])
    (define (pin) (cons "pin" (list (cons "n" 1) (cons "at" (test-user:element-attribute (views-test/page:view-element page v) "data-tuna-at"))
                                    (cons "rows" (vector 201 325 329)))))
    (views-test/page:report! page v 1 0 #f)
    (views-test/page:report! page v 1 0 #t (cons "top" '#(0 0.6)) (cons "bottom" '#(6 1)) (pin))
    (check-equal? #t (<= 201 (views:point v) 330)))
  (options:set! views:wrap-lines #f))

(test "a kill in a narrowed view leaves the markup outside the narrowing"
  (define (killed lo hi)
    (let ([b (show-selected! "pre [word] post\n" 6)])
      (views:narrow! layout-view lo hi)
      (views:set-point! layout-view 6)
      (test-user:press! "C-k")
      (document:text (buffers:document b))))
  (check-equal? '("pre [] post\n" "pre \n") (list (killed 6 10) (killed 1 17))))

(test "one page's click leaves what shows under a button another page holds, until that page lets go or is gone"
  (let ([page (views-test/page:open 400)] [other #f])
    (define client (views-test/page:client page))
    (show-selected! "a (b) c\n" 1)
    (test-user:press-button! layout-view 4)
    (check-equal? '(4 "a b c") (state))
    (test-user:click! client layout-view 4 "<mouse-1>")
    (check-equal? '(4 "a b c") (state))
    (test-user:release-button! 4)
    (check-equal? '(4 "a (b) c") (state))
    (show-selected! "a (b) c\n" 1)
    (test-user:press-button! client layout-view 4 "<down-mouse-1>")
    (check-equal? '(4 "a b c") (state))
    (web:close-client! client)
    (test-user:settle)
    (check-equal? '(4 "a (b) c") (state))))

;; A buffer of the lines a, | t1, | t2, | t3, b and c, whose three in the
;; middle are drawn as TABLE.
(define (tabled)
  (let ([b (buffers:make (buffers:free-name "tabled") "a\n|t1\n|t2\n|t3\nb\nc\n")])
    (buffers:add-span! (buffers:layer b views:markup-lines) 3 14 '((hidden . "TABLE")))
    b))

(test "whole lines are drawn as one thing, until a cursor is on one of them"
  (let ([v (rich (tabled))])
    (check-equal? '("a" "TABLE" "b" "c" "") (lines v))
    (for-each (lambda (p) (views:set-point! v p) (check-equal? '("a" "|t1" "|t2" "|t3" "b" "c" "") (lines v))) '(3 8 14))
    (views:set-point! v 15)
    (check-equal? '("a" "TABLE" "b" "c" "") (lines v))
    (check-equal? '("a" "|t1" "|t2" "|t3" "b" "c" "") (lines (views:make (views:buffer v))))))

(test "motion goes into them from outside at the end it meets"
  (let ([v (rich (tabled))])
    (check-equal? '(3 14 15) (map (lambda (p) (views:next-stop v p)) '(2 3 14)))
    (check-equal? '(14 3 2) (map (lambda (p) (views:previous-stop v p)) '(15 14 3)))))

(define (counted page v)
  (let ([e (views-test/page:view-element page v)])
    (list (views-test/page:total-rows e) (map test-user:element-text (test-user:elements-with e "data-tuna-row")))))

(test "they are one row, and the rows are counted anew as they show and hide, with the view's place kept"
  (let* ([page (views-test/page:open 400)] [text (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 300)))]
         [b (buffers:make (buffers:free-name "long") text)] [doc (buffers:document b)] [v (views:make b)]
         [from (document:line-start doc 11)] [to (- (document:line-start doc 21) 1)])
    (views:set-option! v views:hide-markup? #t)
    (views:set-point! v 1)
    (buffers:add-span! (buffers:layer b views:markup-lines) from to '((hidden . "TABLE")))
    (views-test/page:report! page v 101 0 #f)
    (views-test/page:report! page v 101 0 #t)
    (check-equal? 292 (car (counted page v)))
    (check-equal? '(position 101) (cdr (views-test/page:placement page v)))
    (commands:run keys:ignore)
    (views:set-cursor! (car (views:cursors v)) (+ from 3) #f)
    (check-equal? 301 (car (counted page v)))))

(test "an edit before them moves them, one that takes a part of them leaves the rest, and a fold over them hides them"
  (let* ([b (tabled)] [v (rich b)])
    (buffers:insert! b 1 "zz")
    (check-equal? '("zza" "TABLE" "b" "c" "") (lines v))
    (buffers:replace! b 12 16 "")
    (check-equal? '("zza" "TABLE" "b" "c" "") (lines v))
    (views:fold! v 2 12)
    (check-equal? '("z…" "b" "c" "") (lines v))))

(test "of lines whose datum shows some of their text, what it does not show is hidden and unseen"
  (let* ([b (buffers:make (buffers:free-name "places") "a\n|t1\n|t2\nb\n")] [v (rich b)] [c (car (views:cursors v))])
    (buffers:add-span! (buffers:layer b views:markup-lines) 3 10 '((hidden . "TABLE") (seen ((1 . 2) (2 . 3)) ((5 . 7)))))
    (check-equal? '(((3 . 4) (6 . 8)) ((3 . 4) (6 . 8))) (list (views:hidden-ranges v 1 12) (views:unseen-ranges v 1 12)))
    (check-equal? '(((1 . 12)) ((2 . 3) (4 . 6) (8 . 9)) ((8 . 10))) (map (lambda (r) (views:shown-ranges v (car r) (cdr r))) '((1 . 12) (2 . 9) (7 . 10))))
    (views:set-cursor! c 5 #f)
    (check-equal? '(() ((2 . 9))) (list (views:hidden-ranges v 1 12) (views:shown-ranges v 2 9)))))

(test "markup with something below is drawn as it, and shows with it under its line"
  (let* ([b (buffers:make (buffers:free-name "below") "a\n<pic>\nb\n")] [v (rich b)])
    (define (drawn) (map test-user:element-text (append (test-user:elements (views-test/page:element-for-no-client v) "line-text")
                                                        (test-user:elements (views-test/page:element-for-no-client v) "line-below"))))
    (buffers:set-spans! (buffers:layer b views:markup) 1 12 '((3 8 line) (3 8 ((hidden . "PIC") (below . #t)))))
    (check-equal? '("a" "PIC" "b" "") (lines v))
    (check-equal? '() (drawn))
    (views:set-point! v 4)
    (check-equal? '("<pic>" "PIC") (drawn))
    (check-equal? '() (let ([w (views:make b)]) (test-user:elements (views-test/page:element-for-no-client w) "line-below")))))

(test "a region that holds hidden text drawn as something whole marks it"
  (let* ([b (buffers:make (buffers:free-name "held") "a [x] b\n")] [v (rich b)] [c (car (views:cursors v))])
    (define (marks) (map (lambda (e) (and (test-user:element-attribute e "data-region") #t)) (test-user:elements (views-test/page:element-for-no-client v) "datum")))
    (buffers:set-spans! (buffers:layer b views:markup) 1 8 '((3 6 none) (3 6 ((hidden . "BOX")))))
    (check-equal? '((#f) (#t) (#f)) (map (lambda (r) (views:set-cursor! c (car r) (cdr r)) (marks)) '((1 . #f) (8 . 2) (8 . 6))))))

(test "a deletion takes an element all of whose text it takes, however deep, and one of part of it does not"
  (let ([v (rich (marked "a [(bc);x] [d] e f\n"))])
    (define (taken start end) (views:taken-ranges v start end))
    (check-equal? '(((3 . 11)) ((5 . 6)) ((1 . 11)) ((3 . 12))) (list (taken 5 7) (taken 5 6) (taken 1 7) (begin (views:set-point! v 1) (taken 5 13))))
    (check-equal? '((5 . 7)) (views:shown-ranges v 5 7))
    (views:set-option! v views:hide-markup? #f)
    (check-equal? '((5 . 7)) (taken 5 7))))

(test "of lines whose datum shows some of their text, a deletion takes each element all of whose text it takes, and the text of two places is parted"
  (let* ([b (buffers:make (buffers:free-name "elements") "a\n|*t*|u\n|v||w\nb\n")] [v (rich b)])
    (buffers:add-span! (buffers:layer b views:markup-lines) 3 15
      '((hidden . "TABLE") (seen ((1 . 1) (2 . 3)) ((5 . 6)) ((8 . 9)) ((10 . 10)) ((11 . 12))) (elements (1 . 4))))
    (check-equal? '(((4 . 7)) ((4 . 7) (8 . 9)) ((8 . 9) (11 . 12) (14 . 15)))
      (map (lambda (r) (views:taken-ranges v (car r) (cdr r))) '((5 . 6) (5 . 9) (8 . 15))))
    (check-equal? '(("\t") ("\n" "\t\t") () ("")) (map (lambda (ranges) (views:range-breaks v ranges)) '(((4 . 7) (8 . 9)) ((8 . 9) (11 . 12) (14 . 15)) () ((1 . 3) (4 . 7)))))))

(test "drawing, moving in and editing a buffer with no markup give it none of the layers that hold it"
  (let ([b (show-selected! "abc def\n" 2)])
    (test-user:press! "C-f C-b M-f C-k C-y C-n DEL M-DEL")
    (check-equal? '() (buffers:layers b))))
