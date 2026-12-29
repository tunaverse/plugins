#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (layout) (commands) (keys) (files) (auto-mode) (web) (ask) (options)
        (markdown) (markdown-test source) (views-test page))

(options:set! ask:message-writer (lambda (text) (void)))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (write-file! name bytes)
  (call-with-port (open-file-output-port (home-file name) (file-options no-fail)) (lambda (p) (put-bytevector p bytes))))

;; What a PNG file starts with, which says how large it is, and SIZE bytes in all.
(define (png width height size)
  (let ([b (make-bytevector size 0)])
    (bytevector-copy! #vu8(#x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a 0 0 0 13 #x49 #x48 #x44 #x52) 0 b 0 16)
    (bytevector-u32-set! b 16 width (endianness big))
    (bytevector-u32-set! b 20 height (endianness big))
    b))

(define v (layout:selected-view))

(define (settle! b)
  (markdown-test/source:settled b)
  (test-user:settle))

(define (visit! name text)
  (write-file! name (string->utf8 text))
  (let ([b (files:visit (home-file name))])
    (layout:switch-to-buffer b)
    (settle! b)
    (test-user:press! "M->")
    b))

(define (elements class) (test-user:elements (test-user:screen (test-user:client)) class))

(define (attributes e . names) (map (lambda (name) (test-user:element-attribute e name)) names))

(define (labels) (map test-user:element-text (elements "rich-text-image-label")))

(define (sources) (map (lambda (e) (test-user:element-attribute e "src")) (elements "rich-text-image")))

(define (wait-for-pictures! n) (test-runner:wait-for-value n (lambda () (test-user:settle) (length (sources)))))

(write-file! "a.png" (png 120 60 200))
(write-file! "b c.png" (png 10 20 200))

(test "a picture on a line of its own is drawn at a published path, with its room and its description"
  (visit! "one.md" "![An a](a.png \"T\")\n\n> ![](b%20c.png)\n\nend\n")
  (wait-for-pictures! 2)
  (check-equal? '(("An a" "120" "60") ("" "10" "20")) (map (lambda (e) (attributes e "alt" "width" "height")) (elements "rich-text-image")))
  (check-equal? '(#t #t) (map web:published? (sources))))

(define (first-line) (test-user:element-text (car (elements "line"))))

(test "with the cursor on its line its text shows and the picture stays under it, and raw it is not published"
  (visit! "two.md" "![An a](a.png)\n\nend\n")
  (wait-for-pictures! 1)
  (let ([path (car (sources))])
    (check-equal? '("" 0) (list (first-line) (length (elements "line-below"))))
    (test-user:press! "M-<")
    (check-equal? '("![An a](a.png)" 1) (list (first-line) (length (elements "line-below"))))
    (check-equal? (list path) (sources))
    (check (web:published? path))
    (test-user:press! "M->")
    (check-equal? '("" 0) (list (first-line) (length (elements "line-below"))))
    (check-equal? (list path) (sources))
    (test-user:press! "C-c C-x C-m")
    (test-user:settle)
    (check (not (web:published? path)))
    (test-user:press! "C-c C-x C-m")
    (wait-for-pictures! 1)))

(test "a picture is let go when the text names it no more, when no view shows the buffer, and when the buffer is killed"
  (define (shown) (let ([b (visit! "three.md" "![An a](a.png)\n\nend\n")]) (wait-for-pictures! 1) (values b (car (sources)))))
  (let-values ([(b path) (shown)])
    (buffers:replace! b 1 3 "")
    (settle! b)
    (check (not (web:published? path)))
    (buffers:insert! b 1 "![")
    (settle! b)
    (test-user:press! "M->")
    (wait-for-pictures! 1)
    (let ([path (car (sources))])
      (layout:switch-to-buffer (buffers:make (buffers:free-name "other") ""))
      (test-user:settle)
      (check (not (web:published? path))))
    (layout:switch-to-buffer b)
    (wait-for-pictures! 1)
    (let ([path (car (sources))])
      (buffers:kill! b)
      (test-user:settle)
      (check (not (web:published? path))))))

(test "a file that is no picture, too large, a folder, a pipe or not there shows its description and why"
  (write-file! "fake.png" (string->utf8 "no picture"))
  (write-file! "large.png" (png 10 10 10000001))
  (write-file! "points.png" (png 10000 10000 200))
  (system (format "mkfifo ~a" (home-file "pipe.png")))
  (mkdir (home-file "folder.png"))
  (write-file! "locked.png" (png 10 10 200))
  (chmod (home-file "locked.png") 0)
  (visit! "why.md" "![f](fake.png)\n\n![l](large.png)\n\n![p](points.png)\n\n![pipe](pipe.png)\n\n![](folder.png)\n\n![n](none.png)\n\n![k](locked.png)\n\nend\n")
  (test-runner:wait-for-value
    '("f (not a PNG, JPEG, GIF or WebP picture)" "l (larger than 10,000,000 bytes)" "p (too many pixels)" "pipe (no such file)" "no such file" "n (no such file)" "k (cannot be read)")
    (lambda () (test-user:settle) (labels))))

(test "a picture among other text is its description, which the cursor turns into text, and one in a drawn table its description"
  (visit! "among.md" "a ![b](a.png) c\n\n| ![d](a.png) |\n|---|\n\nend\n")
  (check-equal? '("b" "d") (labels))
  (check-equal? '() (sources))
  (test-user:press! "M-< C-f C-f")
  (check-equal? '("d") (labels)))

(test "a picture on the network is its description and a button that loads that one, and no request is made before"
  (visit! "net.md" "![x](https://x.example/a.png)\n\n![y](https://x.example/b.png)\n\nend\n")
  (check-equal? '("x" "y") (labels))
  (check-equal? '() (sources))
  (test-user:click-element! (cadr (elements "ui-button")))
  (check-equal? '(("x") ("https://x.example/b.png")) (list (labels) (sources))))

(test "a press on a picture, or on the description of one among text, in a link or in a table, puts the cursor there and opens nothing"
  (let ([b (visit! "press.md" "![An a](a.png)\n\nc ![b](a.png) d [![e](a.png)](a.png)\n\n| ![d](a.png) |\n|---|\n\nend\n")])
    (wait-for-pictures! 1)
    (for-each
      (lambda (class k line)
        (test-user:press! "M->")
        (test-user:click-element! (list-ref (elements class) k))
        (check-equal? (list b line) (list (views:buffer (layout:selected-view)) (document:line (buffers:document b) (views:point (layout:selected-view))))))
      '("rich-text-image" "rich-text-image-label" "rich-text-image-label" "markdown-cell") '(0 0 1 0) '(1 3 3 5))
    (test-user:press! "M-< C-c C-o")
    (test-user:settle)
    (check (not (eq? b (views:buffer (layout:selected-view)))))))

(test "a click on a picture shows its text over it, with the cursor at its start"
  (visit! "keys.md" "![An a](a.png)\n\nend\n")
  (wait-for-pictures! 1)
  (test-user:click-element! (car (elements "rich-text-image")))
  (check-equal? '("![An a](a.png)" 1 1) (list (first-line) (length (elements "line-below")) (views:point (layout:selected-view)))))
