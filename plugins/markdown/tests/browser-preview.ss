#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp page) (views) (layout) (buffers) (document) (options) (modes) (markdown) (markdown-test page)
        (views-test settled) (views-test previews) (views-test stops))

(define page (test-browser:open (page-options [width 800] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (markdown-test/page:make "*table*" "Intro.\n\n| a | bb |\n|---|---|\n| one | two |\n| three | four |\n\nAfter.\n"))

(layout:switch-to-buffer b)

(define (view) (layout:selected-view))

;; The cell "a" starts at 13, "one" at 24 and "three" at 38.
(define (reset-to! at)
  (lambda ()
    (views:set-point! (view) at)
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id (view)))))

(define (key! name)
  (views-test/settled:evaluate page (format "window.__keys(~a, [~s], 0).then(() => true)" (views:id (view)) name)))

(test "Down and Up in a table move the cursor at once, and once Tuna has run them it is in the cell in the same column"
  (for-each
    (lambda (from name to)
      ((reset-to! from))
      (views-test/previews:delay! page 800)
      (let ([was (views-test/previews:caret page (view))])
        (key! name)
        (check (not (equal? was (views-test/previews:caret page (view)))))
        (views-test/previews:wait-for-inputs! page (view))
        (views-test/previews:delay! page 0)
        (check-equal? to (views:point (view)))))
    '(13 24 40) '("ArrowDown" "ArrowDown" "ArrowUp") '(24 38 26)))

(define (typed-into-table delay press!)
  (let ([edited (markdown-test/page:make (buffers:free-name "*typed*") "Intro words here.\n\n| a | bbbbbbbb |\n|---|---|\n| one | two |\n\nAfter.\n")])
    (layout:switch-to-buffer edited)
    ((reset-to! 4))
    (views-test/previews:delay! page delay)
    (for-each press! '("ArrowDown" "ArrowDown" "Z"))
    (views-test/previews:wait-for-inputs! page (view))
    (views-test/previews:delay! page 0)
    (list (document:text (buffers:document edited)) (views:point (view)) (views-test/previews:caret page (view))
          (views-test/settled:evaluate page "[...document.querySelectorAll('.rich-text-table-cell')].map((c) => c.textContent).join('|')"))))

(test "a letter typed after Downs from above a table into it, before any screen, goes in the cell at Tuna's cursor, and shows there"
  (let ([one-by-one (typed-into-table 0 (lambda (k) (key! k) (views-test/previews:wait-for-inputs! page (view))))])
    (check-equal? "a|bbbbbbbb|oZne|two" (cadddr one-by-one))
    (check-equal? one-by-one (typed-into-table 800 key!)))
  (layout:switch-to-buffer b))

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

(define (check-corrected! at shown after)
  ((show-source! at))
  (views-test/previews:delay! page 800)
  (views-test/settled:evaluate page "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'Backspace', code: 'Backspace', bubbles: true, cancelable: true })), true)")
  (check-equal? shown (lines))
  (views-test/previews:wait-for-inputs! page (view))
  (views-test/previews:delay! page 0)
  (check-equal? after (lines)))

(test "DEL at the end of a line's indentation takes one blank at once, and the rest once Tuna has moved the line"
  (check-corrected! 17 "Intro text.|   indented line|last" "Intro text.|indented line|last"))

(test "while markdown:delete-markup-backward is on, DEL after bare list markup takes the blank at once, and the markup once Tuna has"
  (options:set! markdown:delete-markup-backward #t)
  (set! source-text "- one\n- [x] two\n")
  (check-corrected! 13 "- one|- [x]two|" "- one|- two|")
  (check-corrected! 3 "-one|- [x] two|" "  one|- [x] two|")
  (views-test/previews:check-keys! page (view) (show-source! 6)
    '(("Backspace" . "DEL")))
  (options:set! markdown:delete-markup-backward #f))

(test "RET breaks the line at once, and Tuna's screen brings the next item of a list"
  (options:set! markdown:indent-on-enter 'indent-and-new-item)
  (set! source-text "- one\nlast")
  ((show-source! 6))
  (views-test/previews:delay! page 800)
  (key! "Enter")
  (check-equal? "- one||last" (lines))
  (views-test/previews:wait-for-inputs! page (view))
  (views-test/previews:delay! page 0)
  (check-equal? "- one|- |last" (lines))
  (options:set! markdown:indent-on-enter #t))

(test "the page puts a cursor where Tuna does at every place in the lines of rendered Markdown and a table in it"
  (layout:switch-to-buffer
    (markdown-test/page:make "*rendered*"
      "# A *title*\n\nSome **bold *both*** and `code`, a [link](https://example.org) **at the end**\n\n- one\n- **two**\n  1. three\n\n> a quote\n\n| a | bb |\n|---|---|\n| *one* | two **x** |\n| | four |\n\n```scheme\n(f x)\n```\n\n![pic](x.png) after\n"))
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view)))
  (views-test/stops:check-stops! page))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
