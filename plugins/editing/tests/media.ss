#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (buffers) (views) (layout) (keys) (undo) (layout-split) (echo-area) (editing)
        (editing-test scene))

(define (view) (layout:selected-view))

(define fetches 0)

(define (media type name text)
  (let ([bytes (string->utf8 text)])
    (editing:make-media type name (bytevector-length bytes) (lambda () (set! fetches (+ fetches 1)) bytes))))

(define calls '())

(define (putter tag)
  (lambda (media)
    (set! calls (cons (cons tag (map editing:media-name media)) calls))
    (let* ([v (view)] [b (views:buffer v)])
      (for-each
        (lambda (m)
          (let ([text (string-append "<" tag ":" (editing:media-name m) "=" (utf8->string (editing:media-bytes m)) ">")]
                [p (views:point v)])
            (buffers:replace! b p p text)
            (views:set-point! v (+ p (string-length text)))))
        media))))

(define images (putter "image"))
(define others (putter "other"))

(define (image-entry type) (and (> (string-length type) 6) (string=? "image/" (substring type 0 6)) images))
(define (any-entry type) others)

(define (paste! media)
  (set! calls '())
  (set! fetches 0)
  (let ([reports (editing-test/scene:reports-during
                   (lambda () (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste-media media))))])
    (test-user:settle)
    reports))

(test "a type no entry takes raises before any handler runs and fetches nothing"
  (editing-test/scene:show-marked! "a|b")
  (hooks:add! editing:media-handlers image-entry)
  (check-equal? '((editing:paste-media "No handler in this buffer for application/pdf"))
    (paste! (list (media "image/png" "a.png" "A") (media "application/pdf" "r.pdf" "R"))))
  (check-equal? '(() 0 "a|b") (list calls fetches (test-user:text)))
  (check-equal? '((editing:paste-media "No handler in this buffer for a file of no type"))
    (paste! (list (media "" "Makefile" "M"))))
  (hooks:remove! editing:media-handlers image-entry))

(test "the first entry that answers takes a type, and each run of files with one handler goes in one call, in order"
  (editing-test/scene:show-marked! "|")
  (hooks:add! editing:media-handlers any-entry)
  (hooks:add! editing:media-handlers image-entry -10)
  (check-equal? '() (paste! (list (media "image/png" "a.png" "A") (media "image/gif" "b.gif" "B")
                                  (media "text/plain" "c.txt" "C") (media "image/png" "d.png" "D"))))
  (check-equal? '(("image" "a.png" "b.gif") ("other" "c.txt") ("image" "d.png")) (reverse calls))
  (check-equal? "<image:a.png=A><image:b.gif=B><other:c.txt=C><image:d.png=D>|" (test-user:text))
  (hooks:remove! editing:media-handlers any-entry)
  (hooks:remove! editing:media-handlers image-entry))

(test "a paste of files is one undo step"
  (editing-test/scene:show-marked! "x|y")
  (hooks:add! editing:media-handlers any-entry)
  (paste! (list (media "text/plain" "a" "1") (media "text/plain" "b" "2")))
  (check-equal? "x<other:a=1><other:b=2>|y" (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "x|y" (test-user:text))
  (hooks:remove! editing:media-handlers any-entry))

(test "a local entry acts in its buffer alone"
  (begin
    (editing-test/scene:show-marked! "|")
    (buffers:with-buffer (views:buffer (view)) (hooks:add-local! editing:media-handlers any-entry))
    (check-equal? '() (paste! (list (media "text/plain" "a" "1"))))
    (check-equal? "<other:a=1>|" (test-user:text))
    (editing-test/scene:show-marked! "|")
    (check-equal? '((editing:paste-media "No handler in this buffer for text/plain")) (paste! (list (media "text/plain" "a" "1"))))))

(test "a buffer that refuses text at point asks no handler and fetches nothing"
  (editing-test/scene:show-marked! "ab|cd")
  (editing-test/scene:lock! 0 4)
  (hooks:add! editing:media-handlers any-entry)
  (let ([reports (paste! (list (media "text/plain" "a" "1")))])
    (check-equal? 1 (length reports))
    (check-equal? '(() 0 "ab|cd") (list calls fetches (test-user:text))))
  (hooks:remove! editing:media-handlers any-entry))

(test "media-bytes fetches once, and bytes of another length than the size raise"
  (set! fetches 0)
  (let ([m (media "image/png" "a.png" "abc")])
    (check-equal? (list (string->utf8 "abc") (string->utf8 "abc") 1)
      (list (editing:media-bytes m) (editing:media-bytes m) fetches)))
  (let ([short (editing:make-media "image/png" "a.png" 4 (lambda () #vu8(1 2)))])
    (check-equal? '((editing:media-bytes "a.png came as 2 bytes, not 4"))
      (guard (c [(error? c) (list (list (condition-who c) (apply format (condition-message c) (condition-irritants c))))])
        (editing:media-bytes short)))))

(test "make-media takes the empty type or a lowercase type and subtype, and checks its other arguments"
  (for-each
    (lambda (type) (check (editing:media? (editing:make-media type "f" 0 (lambda () #vu8())))))
    '("" "image/png" "image/svg+xml" "application/vnd.ms-excel" "text/x-c"))
  (for-each
    (lambda (type)
      (check-raises (lambda (c) (and (assertion-violation? c) (string=? "not a MIME type" (condition-message c))))
        (editing:make-media type "f" 0 (lambda () #vu8()))))
    '("png" "image/" "/png" "Image/PNG" "image/png/x" "image/p ng"))
  (check-raises assertion-violation? (editing:make-media 'image "f" 0 (lambda () #vu8())))
  (check-raises assertion-violation? (editing:make-media "image/png" 'f 0 (lambda () #vu8())))
  (check-raises assertion-violation? (editing:make-media "image/png" "f" -1 (lambda () #vu8())))
  (check-raises assertion-violation? (editing:make-media "image/png" "f" 0 #vu8()))
  (check-raises assertion-violation? (editing:paste-media '())))

(test "what a handler put in before a later file failed stays, as one undo step, and the failure is reported"
  (editing-test/scene:show-marked! "x|y")
  (hooks:add! editing:media-handlers any-entry)
  (check-equal? '((test "the page did not send it"))
    (paste! (list (media "text/plain" "a" "1")
                  (editing:make-media "text/plain" "b" 1 (lambda () (error 'test "the page did not send it"))))))
  (check-equal? "x<other:a=1>|y" (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "x|y" (test-user:text))
  (hooks:remove! editing:media-handlers any-entry))

(define (place-mark v position)
  (format "t~a v~a.~a.~a" position (views:id v) (views:shown-count v) (buffers:version (views:buffer v))))

(define (drop! posn media)
  (editing-test/scene:reports-during
    (lambda () (keys:run-as-input (test-user:client) editing:drop-media posn media) (test-user:settle))))

(test "drop-media selects the posn's view, keeps one cursor and no mark, and puts the files at the posn, or at point with no position"
  (hooks:add! editing:media-handlers any-entry)
  (editing-test/scene:show-marked! "|one two")
  (let* ([first (view)] [second (layout-split:split-view! first (layout-split:direction row))])
    (layout:select! first)
    (views:set-point! second 6)
    (views:add-cursor! second 2)
    (views:set-mark! second 3)
    (check-equal? '() (drop! (views:item-posn (list (cons "at" (vector (place-mark second 4))))) (list (media "text/plain" "a" "1"))))
    (check (eq? second (layout:selected-view)))
    (check-equal? '(#f 1) (list (views:mark second) (length (views:cursors second))))
    (check-equal? "one<other:a=1>| two" (test-user:text))
    (views:set-point! second 1)
    (check-equal? '()
      (drop! (views:item-posn (list (cons "at" (vector (format "v~a.~a.~a" (views:id second) (views:shown-count second)
                                                               (buffers:version (views:buffer second)))))))
             (list (media "text/plain" "b" "2"))))
    (check-equal? "<other:b=2>|one<other:a=1> two" (test-user:text)))
  (hooks:remove! editing:media-handlers any-entry))

(test "drop-media in a locked view does nothing and fetches nothing"
  (hooks:add! editing:media-handlers any-entry)
  (editing-test/scene:show-marked! "x|")
  (set! fetches 0)
  (let ([locked ((layout-split:display-at-side (layout:direction down) 90 'content '((locked . #t))) (buffers:make "locked" "one"))])
    (check-equal? '() (drop! (views:item-posn (list (cons "at" (vector (place-mark locked 1))))) (list (media "text/plain" "a" "1"))))
    (check-equal? '("x|" 0) (list (test-user:text) fetches)))
  (hooks:remove! editing:media-handlers any-entry))
