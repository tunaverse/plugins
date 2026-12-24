#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (options) (buffers) (document) (views)
        (layout) (files) (auto-mode) (markdown) (markdown-test source) (files-test) (clipboard))

(define page (test-browser:open (page-options [width 800] [height 500])))

(define (evaluate expression)
  (let ([answer (test-browser:call
                  (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression)))))])
    (cdr (or (assoc "value" (cdr (assoc "result" answer))) '(#f . #f)))))

(define (view) (layout:selected-view))

(define (visit! path text point)
  (files-test:write-text! path text)
  (let ([b (files:visit (string-append (getenv "HOME") "/" path))])
    (views:set-buffer! (view) b)
    (views:set-point! (view) (document:position (buffers:document b) point (document:unit characters)))
    (markdown-test/source:settled b)
    (test-browser:wait-for-applied page)
    b))

(define png-file "new File([new Uint8Array([137, 80, 78, 71, 13, 10, 26, 10])], 'image.png', { type: 'image/png' })")

(files-test:folder! "~/b")
(options:set! markdown:ask-media-name? #f)

(test "a paste of a PNG with no text writes the file beside the Markdown file and links it at point"
  (visit! "b/a.md" "See " 4)
  (evaluate (string-append "(() => { const data = new DataTransfer(); data.items.add(" png-file "); "
                           "document.body.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true })); })()"))
  (test-runner:wait-until (lambda () (equal? "See ![](image.png)|" (test-user:text))) test-user:text)
  (check-equal? #vu8(137 80 78 71 13 10 26 10) (files-test:read-bytes "~/b/image.png")))

(test "a paste holding text and a PNG pastes the text and sends no file"
  (visit! "b/c.md" "" 0)
  (evaluate (string-append "(() => { const data = new DataTransfer(); data.setData('text/plain', 'words'); data.items.add(" png-file "); "
                           "document.body.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true })); })()"))
  (test-runner:wait-until (lambda () (equal? "words|" (test-user:text))) test-user:text)
  (check-equal? '("a.md" "c.md" "image.png") (files-test:folder-files "~/b")))

(test "a drop of a PNG on a character of a Markdown view puts the link there"
  (visit! "b/d.md" "one two" 0)
  (check-equal? #f
    (evaluate
      (string-append
        "(() => { const walk = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);"
        " for (let t = walk.nextNode(); t; t = walk.nextNode()) { const i = t.data.indexOf('two'); if (i < 0) continue;"
        " const r = document.createRange(); r.setStart(t, i); r.setEnd(t, i + 1); const box = r.getBoundingClientRect();"
        " const x = box.left + 1, y = box.top + box.height / 2; const data = new DataTransfer(); data.items.add(" png-file ");"
        " return document.elementFromPoint(x, y).dispatchEvent(new DragEvent('drop', { dataTransfer: data, clientX: x, clientY: y, bubbles: true, cancelable: true })); } })()")))
  (test-runner:wait-until (lambda () (equal? "one ![](image-1.png)|two" (test-user:text))) test-user:text))

(test "a drag of files over the page is taken; a drag of text alone is left to the browser"
  (check-equal? '(#f #t)
    (map (lambda (fill)
           (evaluate (string-append "(() => { const data = new DataTransfer(); " fill
                                    " return document.body.dispatchEvent(new DragEvent('dragover', { dataTransfer: data, bubbles: true, cancelable: true })); })()")))
         (list (string-append "data.items.add(" png-file ");") "data.setData('text/plain', 'x');"))))
