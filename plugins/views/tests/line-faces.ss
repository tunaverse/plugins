#!tuna
(import (tuna) (test) (views) (buffers) (options) (test-user) (views-test page))

(buffers:define-layer blocks)

(define (attribute e name) (test-user:element-attribute e name))

(define (drawn v) (views-test/page:element-for-no-client v))

(define (classed e class)
  (filter (lambda (d) (equal? class (attribute d "class"))) (test-user:elements e class)))

(define (lines e) (classed e "line"))

(define (decorations e)
  (map (lambda (l) (list (test-user:element-text l) (attribute l "data-face") (attribute l "data-line-face")))
       (lines e)))

(define (indents e) (map (lambda (l) (list (attribute l "data-wrap-indent") (attribute l "style"))) (lines e)))

(define (view-of text)
  (let ([b (buffers:make (buffers:free-name "line faces") text)])
    (values b (views:make b))))

(define (position b text)
  (let loop ([p 0])
    (if (equal? text (buffers:text-between (buffers:document b) p (+ p (string-length text)))) p (loop (+ p 1)))))

;; A span over the first TEXT in the buffer.
(define (span! b text . value)
  (let ([p (position b text)])
    (buffers:add-span! (buffers:layer b blocks) p (+ p (string-length text)) value)))

(define (view-lines e)
  (map (lambda (l) (list (attribute l "data-face") (attribute l "data-text-width") (attribute l "style")))
       (classed e "view-lines")))

(test "a view with no text face, text width or line span is drawn with none of their attributes"
  (let-values ([(b v) (view-of "one\ntwo\n")])
    (let ([e (drawn v)])
      (check-equal? '((#f #f #f)) (view-lines e))
      (check-equal? '(("one" #f #f) ("two" #f #f) ("" #f #f)) (decorations e))
      (check-equal? '((#f #f) (#f #f) (#f #f)) (indents e)))))

(test "a span's line face is on every line it covers, an empty line too, and on no line it only meets at an end"
  (let-values ([(b v) (view-of "before\ncode\n\nmore\nafter\n")])
    (span! b "code\n\nmore\n" '(line-face . markup.raw.block))
    (let ([e (drawn v)])
      (check-equal? '(("before" #f #f)
                      ("code" "markup.raw.block" "markup.raw.block")
                      ("" "markup.raw.block" "markup.raw.block")
                      ("more" "markup.raw.block" "markup.raw.block")
                      ("after" #f #f)
                      ("" #f #f))
        (decorations e))
      (check-equal? '() (apply append (map (lambda (l) (test-user:elements l "span")) (lines e)))))))

(test "a line two spans cover has the face of the one inside, and both in data-line-face, the outer first; the span's own face stays on its text"
  (let-values ([(b v) (view-of "quoted\ncode\nquoted\n")])
    (span! b "code\n" '(face . keyword) '(line-face . markup.raw.block))
    (span! b "quoted\ncode\nquoted\n" '(line-face . markup.quote))
    (let ([e (drawn v)])
      (check-equal? '(("quoted" "markup.quote" "markup.quote")
                      ("code" "markup.raw.block" "markup.quote markup.raw.block")
                      ("quoted" "markup.quote" "markup.quote")
                      ("" #f #f))
        (decorations e))
      (check-equal? '(("keyword" "code"))
        (map (lambda (s) (list (attribute s "data-face") (test-user:element-text s))) (cdr (test-user:elements-with (cadr (lines e)) "data-face")))))))

(test "a span's wrap-indent is on its lines in a view that wraps, the inner span's where two give one, and nowhere where lines do not wrap"
  (let-values ([(b v) (view-of "- one\n  - two\n- three\n")])
    (span! b "- one\n  - two\n" '(wrap-indent . 2))
    (span! b "- two\n" '(wrap-indent . 4))
    (check-equal? '(("2" "--views-wrap-indent: 2") ("4" "--views-wrap-indent: 4") (#f #f) (#f #f)) (indents (drawn v)))
    (views:set-option! v views:wrap-lines #f)
    (check-equal? '((#f #f) (#f #f) (#f #f) (#f #f)) (indents (drawn v)))))

(test "a view's text face and width, set for one view, are on that view's lines alone; a buffer's reach every view of it"
  (let-values ([(b v) (view-of "text\n")])
    (let ([other (views:make b)])
      (views:set-option! v views:text-face 'variable-pitch)
      (views:set-option! v views:text-width 72)
      (check-equal? '(("variable-pitch" "72" "--views-text-width: 72")) (view-lines (drawn v)))
      (check-equal? '((#f #f #f)) (view-lines (drawn other)))
      (buffers:with-buffer b (options:set-local! views:text-width 40))
      (check-equal? '((#f "40" "--views-text-width: 40")) (view-lines (drawn other)))
      (views:set-option! other views:wrap-lines #f)
      (check-equal? '((#f #f #f)) (view-lines (drawn other))))))

(test "lines with a face in a view that does not wrap are marked, so that they can reach the end of the longest line"
  (let-values ([(b v) (view-of "a\nb\n")])
    (define (marked?) (map (lambda (l) (and (attribute l "data-line-faces") #t)) (classed (drawn v) "view-lines")))
    (span! b "a" '(line-face . markup.raw.block))
    (check-equal? '(#f) (marked?))
    (views:set-option! v views:wrap-lines #f)
    (check-equal? '(#t) (marked?))))
