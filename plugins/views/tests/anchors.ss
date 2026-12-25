#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (test-user) (tables) (views-test page) (views-test text) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))

(define b (buffers:make (buffers:free-name "anchored") (views-test/text:lines 300)))
(define v (views:make b))
(define a (views:add-anchor! v 7))

(test "an anchor follows edits and is found by its number"
  (check (views:anchor? a))
  (check-equal? v (views:anchor-view a))
  (check-equal? 7 (views:anchor-position a))
  (check-equal? a (views:find-anchor (views:anchor-id a)))
  (buffers:replace! b 1 1 "ab")
  (check-equal? 9 (views:anchor-position a))
  (views:move-anchor! a 12)
  (check-equal? 12 (views:anchor-position a))
  (views:move-anchor! a 9))

(test "an anchor is drawn as an empty element named by its number, the only element in its line though a cursor is at the same position"
  (views:set-point! v 9)
  (let* ([e (views-test/page:view-element desktop v)]
         [anchor (car (test-user:elements e "view-anchor"))]
         [line (find (lambda (l) (pair? (test-user:elements l "view-anchor"))) (test-user:elements e "line"))])
    (check-equal? (format "--views-anchor-name:--view-anchor-~a" (views:anchor-id a)) (test-user:element-attribute anchor "style"))
    (check-equal? "" (test-user:element-text anchor))
    (check-equal? '("view-anchor")
      (remove "line" (map (lambda (x) (test-user:element-attribute x "class")) (test-user:elements-with line "class"))))
    (check-equal? '#(#(9 1 #t)) (views-test/page:prop e "carets"))))

(test "an anchor where a span starts, or inside it, is drawn in the span's element, before the text there; one where the span ends is drawn after the element"
  (buffers:define-layer cells)
  (views:remove-anchor! a)
  (let ([text (buffers:make (buffers:free-name "spanned") "alpha beta gamma\n")])
    (buffers:add-span! (buffers:layer text cells) 7 11 '((face . match)))
    (for-each
      (lambda (position inside before)
        (let* ([w (views:make text)] [anchor (views:add-anchor! w position)] [e (views-test/page:view-element desktop w)]
               [span (car (test-user:elements-with e "data-face"))])
          (check-equal? (list position inside) (list position (length (test-user:elements span "view-anchor"))))
          (check-equal? before
            (let loop ([xs (cddr (if (= inside 1) span (car (test-user:elements e "line"))))] [text ""])
              (if (or (null? xs) (and (pair? (car xs)) (equal? "view-anchor" (test-user:element-attribute (car xs) "class"))))
                  text
                  (loop (cdr xs) (string-append text (if (string? (car xs)) (car xs) (if (eq? (caar xs) '@) "" (test-user:element-text (car xs)))))))))))
      '(7 9 11) '(1 1 0) '("" "be" "alpha beta")))
  (set! a (views:add-anchor! v 9)))

(test "an anchor where a span starts with no text of the line after it, before a node, a fold or the line's end, adds no element of the span's"
  (let* ([text (buffers:make (buffers:free-name "noded")
                 (views-test/md:doc '() (views-test/md:para '() "one " (views-test/md:link '((href . "x")) "two") " three\n")))]
         [w (views:make text)] [here 0]
         [cover (lambda (view client start end) (if (eq? view w) (list (list here (+ here 3) '((face . match)))) '()))])
    (define (faced-around at)
      (set! here at)
      (let* ([anchor (views:add-anchor! w at)] [e (views-test/page:view-element desktop w)])
        (views:remove-anchor! anchor)
        (check-equal? 1 (length (test-user:elements e "view-anchor")))
        (map test-user:element-text (test-user:elements-with e "data-face"))))
    (tables:set! views:span-sources cover 10)
    (let ([node (document:node-start (document:enclosing (buffers:document text) 8))])
      (check-equal? '("tw") (faced-around node))
      (check-equal? '("two") (faced-around (+ node 1)))
      (check-equal? '() (faced-around (- (document:length (buffers:document text)) 3)))
      (views:fold! w (- node 3) (- node 1))
      (check-equal? '(" ") (faced-around (- node 3))))
    (tables:remove! views:span-sources cover)))

(test "an anchor is drawn for a client when its view was drawn for it in this batch and the lines drawn hold the anchor"
  (test-user:settle)
  (check (not (views:anchor-drawn? a c)))
  (views-test/page:view-element desktop v)
  (check (views:anchor-drawn? a c))
  (let ([far (views:add-anchor! v (views-test/text:line-start v 280))])
    (views-test/page:view-element desktop v)
    (check (not (views:anchor-drawn? far c)))
    (views:place! v (views-test/text:line-start v 250) (views:edge start))
    (test-user:settle)
    (check (not (views:anchor-drawn? far c)))
    (views-test/page:view-element desktop v)
    (check (views:anchor-drawn? far c))
    (views:remove-anchor! far)))

(test "an anchor goes when removed, removing it again does nothing, and it goes with its view's buffer"
  (let* ([far (views:add-anchor! v 20)] [far-id (views:anchor-id far)] [a-id (views:anchor-id a)])
    (views:remove-anchor! far)
    (views:remove-anchor! far)
    (check-equal? #f (views:find-anchor far-id))
    (check-raises (test-runner:raised-with 'views:anchor-position "a removed anchor") (views:anchor-position far))
    (views:set-buffer! v (buffers:make (buffers:free-name "other") "x\n"))
    (check-equal? #f (views:find-anchor a-id))
    (check-raises (test-runner:raised-with 'views:add-anchor! "not a position in the view's buffer") (views:add-anchor! v 99))))
