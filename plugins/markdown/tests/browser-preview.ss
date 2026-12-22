(import (tuna) (test) (test-browser) (test-runner) (cdp page) (views) (layout) (buffers) (document) (options) (modes) (markdown) (markdown-test page)
        (views-test settled) (views-test previews) (views-test stops))

(define page (test-browser:open (page-options [width 800] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (markdown-test/page:make "*table*" "Intro.\n\n| a | bb |\n|---|---|\n| one | two |\n| three | four |\n\nAfter.\n"))

(layout:switch-to-buffer b)

(define (view) (layout:selected-view))

;; The cell "a" starts at 13 and "three" at 38.
(define (reset-to! at)
  (lambda ()
    (views:set-point! (view) at)
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id (view)))))

(test "Down and Up in a table go to the cell in the same column at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) (reset-to! 13)
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowUp" . "<up>"))))

(test "from inside a cell, they go as far into the cell beside"
  (views-test/previews:check-keys! page (view) (reset-to! 40)
    '(("ArrowUp" . "<up>") ("ArrowUp" . "<up>") ("ArrowDown" . "<down>"))))

;; The text starts at 1, "indented" at 17 and "last" at 31.
(define source-text "Intro text.\n    indented line\nlast")
(define source (buffers:make "notes.md" source-text))

(modes:set-major-mode markdown:mode source)

(define (lines)
  (views-test/settled:evaluate page
    (format "[...document.getElementById('view-~a').querySelectorAll('.line')].map((l) => l.textContent).join('|')" (views:id (view)))))

(define (show-source! at)
  (lambda ()
    (layout:switch-to-buffer source)
    (buffers:replace! source 1 (- (document:length (buffers:document source)) 1) source-text)
    ((reset-to! at))))

(test "DEL in a Markdown file erases at once inside a line and joins at a line's start, where Tuna does"
  (views-test/previews:check-keys! page (view) (show-source! 9)
    '(("Backspace" . "DEL") ("Backspace" . "DEL")))
  (views-test/previews:check-keys! page (view) (show-source! 31)
    '(("Backspace" . "DEL"))))

;; DEL pressed at AT, its input late: the page shows the text as it was,
;; and Tuna then makes it AFTER.
(define (check-waits! at after)
  ((show-source! at))
  (views-test/previews:delay! page 800)
  (let ([shown (lines)])
    (views-test/settled:evaluate page "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'Backspace', code: 'Backspace', bubbles: true, cancelable: true })), true)")
    (check-equal? shown (lines)))
  (views-test/previews:wait-for-inputs! page (view))
  (views-test/previews:delay! page 0)
  (let ([doc (buffers:document source)])
    (check-equal? after (document:text doc 1 (- (document:length doc) 1)))))

(test "DEL at the end of a line's indentation shows nothing until Tuna moves the line"
  (check-waits! 17 "Intro text.\nindented line\nlast"))

(test "while markdown:delete-markup-backward is on, DEL after bare list markup shows nothing until Tuna takes the markup out"
  (options:set! markdown:delete-markup-backward #t)
  (set! source-text "- one\n- [x] two\n")
  (check-waits! 13 "- one\n- two\n")
  (check-waits! 3 "  one\n- [x] two\n")
  (views-test/previews:check-keys! page (view) (show-source! 6)
    '(("Backspace" . "DEL")))
  (options:set! markdown:delete-markup-backward #f))

(test "the page puts a cursor where Tuna does at every place in the lines of rendered Markdown and a table in it"
  (layout:switch-to-buffer
    (markdown-test/page:make "*rendered*"
      "# A *title*\n\nSome **bold *both*** and `code`, a [link](https://example.org) **at the end**\n\n- one\n- **two**\n  1. three\n\n> a quote\n\n| a | bb |\n|---|---|\n| *one* | two **x** |\n| | four |\n\n```scheme\n(f x)\n```\n\n![pic](x.png) after\n"))
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view)))
  (views-test/stops:check-stops! page))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
