#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (minibuffer)
        (kill-ring) (echo-area) (files) (auto-mode) (markdown) (markdown-test commands) (markdown-test source))

(define (view) (layout:selected-view))

(define (wiki-on) (list (cons markdown:dialect (cons 'wiki-links (markdown:dialect)))))

(define (footnotes-off) (list (cons markdown:dialect (remq 'footnotes (markdown:dialect)))))

(define (buffer-text b)
  (let ([doc (buffers:document b)]) (buffers:text-between doc 0 (document:length doc))))

(define (position-of text)
  (let* ([all (buffer-text (views:buffer (view)))]
         [i (let loop ([i 0]) (if (string=? text (substring all i (+ i (string-length text)))) i (loop (+ i 1))))])
    (document:position (buffers:document (views:buffer (view))) i (document:unit characters))))

;; A wiki link's bar is the test helpers' point mark, so these show the
;; text with @ as point. Wiki links have spans only once the parse has read
;; the dialect set here.
(define (wiki-show! text alias-first?)
  (test-user:show! text #\@)
  (let ([b (views:buffer (view))])
    (modes:set-major-mode markdown:mode b)
    (buffers:with-buffer b
      (options:set-local! markdown:dialect (cons 'wiki-links (markdown:dialect)))
      (options:set-local! markdown:wiki-link-alias-first alias-first?))
    (test-runner:wait-until (lambda () (pair? (markdown-test/source:spans b markdown:source-links))))
    (markdown-test/source:settled b)
    (test-user:settle)
    b))

(test "C-c C-l on a shortcut reference edits it and keeps its form, where markdown-mode nests a link inside it"
  (check-equal? '("See [a]| now.\n\n[a]: https://x.example\n" ("[]" "a") none #f)
    (markdown-test/commands:run "See [a|] now.\n\n[a]: https://x.example\n" "C-c C-l" '(keep keep) '())))

(test "C-c C-k on a shortcut reference or a bare URL kills it, where markdown-mode kills the list item"
  (check-equal? '("- See | now.\n\n[a]: https://x.example\n" () "a" #f)
    (markdown-test/commands:run "- See [a|] now.\n\n[a]: https://x.example\n" "C-c C-k" '() '()))
  (check-equal? '("- See | now.\n" () "https://x.example" #f)
    (markdown-test/commands:run "- See https://x.exa|mple now.\n" "C-c C-k" '() '())))

(test "C-c C-d on a shortcut reference goes to its definition, where markdown-mode adds a task box"
  (check-equal? '("See [a] now.\n\n[a]: |https://x.example\n" () none #f)
    (markdown-test/commands:run "See [a|] now.\n\n[a]: https://x.example\n" "C-c C-d" '() '())))

(test "C-c C-d on a definition finds a shortcut reference that uses it, where markdown-mode finds none"
  (check-equal? '("See |[r] now.\n\n[r]: https://x.example\n" () none #f)
    (markdown-test/commands:run "See [r] now.\n\n[r]: https://x|.example\n" "C-c C-d" '() '())))

(test "C-c C-l on an email autolink offers its address as written, so kept answers keep it, where markdown-mode nests a link inside it"
  (check-equal? '("See <a@b.example>| now.\n" ("a@b.example" "") none #f)
    (markdown-test/commands:run "See <a@b.exa|mple> now.\n" "C-c C-l" '(keep keep keep) '())))

(test "C-c C-l on a wiki link or a footnote marker changes nothing, where markdown-mode nests a link inside it"
  (check-equal? '("See [[Pa|ge]] now.\n" () none "Point is in a wiki link")
    (markdown-test/commands:run "See [[Pa|ge]] now.\n" "C-c C-l" '() (wiki-on)))
  (check-equal? '("See [^1|] now.\n\n[^1]: x\n" () none "Point is in a footnote marker")
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: x\n" "C-c C-l" '() '())))

(test "a label wrapped across lines matches its definition, as CommonMark folds white space, where markdown-mode compares it as written"
  (check-equal? '("See [the long\nname] here.\n\n[the long name]: |http://x.example\n" () none #f)
    (markdown-test/commands:run "See [the long\nname|] here.\n\n[the long name]: http://x.example\n" "C-c C-d" '() '()))
  (check-equal? '("See [the long\nname]| here.\n\n[the long name]: http://x.example\n" ("[]" "the long\nname") none #f)
    (markdown-test/commands:run "See [the long\nname|] here.\n\n[the long name]: http://x.example\n" "C-c C-l" '(keep keep "" "") '()))
  (check-equal? '("See [t][the long\nname] here.\n\n[the long name]: |http://x.example\n" () none #f)
    (markdown-test/commands:run "See [t|][the long\nname] here.\n\n[the long name]: http://x.example\n" "C-c C-d" '() '()))
  (check-equal? '("See |[the long\nname] here.\n\n[the long name]: http://x.example\n" () none #f)
    (markdown-test/commands:run "See [the long\nname] here.\n\n[the long name]: http://x|.example\n" "C-c C-d" '() '()))
  (check-equal? '("See [t][The Long\nName] here.\n\n[the long name]: |\n" () none #f)
    (markdown-test/commands:run "See [t|][The Long\nName] here.\n" "C-c C-d" '() '())))

(test "C-c C-l offers the address as written, so kept answers keep the link, where markdown-mode decodes it and writes a broken link"
  (check-equal? '("See [a](<b c.md>)| now.\n" ("<b c.md>" "a" "") none #f)
    (markdown-test/commands:run "See [a](<b c.md>|) now.\n" "C-c C-l" '(keep keep keep) '()))
  (check-equal? '("See [a](b%20c.md)| now.\n" ("b%20c.md" "a" "") none #f)
    (markdown-test/commands:run "See [a](b%20c.md|) now.\n" "C-c C-l" '(keep keep keep) '())))

(test "a link with an empty label has no place in the parse, so C-c C-l inserts a link inside it"
  (check-equal? '("See [](https://x.example[c](v)|) now.\n" ("" "" "") none #f)
    (markdown-test/commands:run "See [](https://x.example|) now.\n" "C-c C-l" '("v" "c" "") '())))

(test "C-c C-k on a footnote marker with no text changes nothing, where markdown-mode deletes the marker, then raises"
  (check-equal? '("See [^1|] now.\n" () none "No text for footnote ‘^1’")
    (markdown-test/commands:run-unmarked "See [^1|] now.\n" "C-c C-k" '() '())))

(test "C-c C-k from a marker after its footnote's text leaves point where the marker was, where markdown-mode leaves it at the marker's old offset"
  (check-equal? '("\nSee | now.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "[^1]: The note.\n\nSee [^1|] now.\n" "C-c C-k" '() '())))

(test "C-c C-k on an image in a link kills the image, where markdown-mode kills part of both"
  (check-equal? '("See [|](u) now.\n" () "b" #f)
    (markdown-test/commands:run "See [![b](i.png)|](u) now.\n" "C-c C-k" '() '())))

(test "M-n stops at a link right after the one at point, and skips links in inline code, where markdown-mode does neither"
  (check-equal? '("[a](u)|[b](v) [c](w).\n" () none #f)
    (markdown-test/commands:run "|[a](u)[b](v) [c](w).\n" "M-n" '() '()))
  (check-equal? '("A `[a](u)` b |[c](u).\n" () none #f)
    (markdown-test/commands:run "|A `[a](u)` b [c](u).\n" "M-n" '() '())))

(test "M-n moves each cursor; with none after the main cursor nothing moves and nothing is said"
  (let ([b (markdown-test/commands:show! "|A [a](u) b\nC [c](v) d\n")])
    (views:add-cursor! (view) (position-of "C [c]"))
    (test-user:press! "M-n")
    (check-equal? (list (position-of "[a]") (position-of "[c]"))
                  (list-sort < (map views:cursor-point (views:cursors (view)))))
    (check-equal? '() (test-runner:reports-during (lambda () (test-user:press! "M-n M-n"))))
    (check-equal? (position-of "[c]") (views:point (view)))))

(test "with footnotes out of markdown:dialect, [^1] is still a footnote marker, as markdown-mode reads it"
  (check-equal? '("See [^1] now.\n\n[^1]: |The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: The note.\n" "C-c C-d" '() (footnotes-off)))
  (check-equal? '("See | now.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: The note.\n" "C-c C-k" '() (footnotes-off)))
  (check-equal? '("A [^1] b |[c](u).\n\n[^1]: x\n" () none #f)
    (markdown-test/commands:run-unmarked "|A [^1] b [c](u).\n\n[^1]: x\n" "M-n" '() (footnotes-off)))
  (check-equal? '("See [^1]| now.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note.\n" "C-c C-d" '() (footnotes-off)))
  (check-equal? '("See  now.\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note.\n" "C-c C-k" '() (footnotes-off)))
  (check-equal? '("See.\n\n|After.\n" () "The  note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1] |note.\n\nAfter.\n" "C-c C-k" '() (footnotes-off)))
  (check-equal? '("See.\n\n|After.\n" () "The  note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1|] note.\n\nAfter.\n" "C-c C-k" '() (footnotes-off))))

(test "C-c C-s f reads a footnote's number as digits, where markdown-mode reads [^1e5] as 100000.0"
  (check-equal? '("See[^2] now.\n\n[^1e5]: x\n\n[^2]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n\n[^1e5]: x\n" "C-c C-s f" '() '())))

(test "a wiki link's alias is killed and kept by C-c C-s w as markdown:wiki-link-alias-first chooses, as markdown-mode does"
  (wiki-show! "See [[Pa@ge|alias]] now.\n" #t)
  (test-user:press! "C-c C-k")
  (check-equal? "See @ now.\n" (test-user:text #\@))
  (check-equal? "Page" (kill-ring:text (kill-ring:current)))
  (wiki-show! "See [[Pa@ge|alias]] now.\n" #f)
  (test-user:press! "C-c C-k")
  (check-equal? "alias" (kill-ring:text (kill-ring:current)))
  (wiki-show! "See [[Pa@ge|alias]] now.\n" #t)
  (test-user:press! "C-c C-s w")
  (check-equal? "See Pa@ge now.\n" (test-user:text #\@))
  (wiki-show! "See [[Pa@ge|alias]] now.\n" #f)
  (test-user:press! "C-c C-s w")
  (check-equal? "See @alias now.\n" (test-user:text #\@)))

(test "C-c C-d on a definition several links use asks which, and M-, returns from the one chosen"
  (markdown-test/commands:show! "See [a][r] and [b][r].\n\n[r]: https://x|.example\n")
  (test-user:press! "C-c C-d")
  (let ([p (minibuffer:current-prompt)])
    (check p)
    (minibuffer:set-input! p "b (line 1)")
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt))))))
  (check-equal? "See [a][r] and |[b][r].\n\n[r]: https://x.example\n" (test-user:text))
  (test-user:press! "M-,")
  (check-equal? "See [a][r] and [b][r].\n\n[r]: https://x|.example\n" (test-user:text)))

(test "M-, after C-c C-s f returns to the marker, as C-u C-SPC does after markdown-mode's push-mark"
  (markdown-test/commands:show! "See| now.\n")
  (test-user:press! "C-c C-s f")
  (check-equal? "See[^1] now.\n\n[^1]: |" (test-user:text))
  (test-user:press! "M-,")
  (check-equal? "See[^1]| now.\n\n[^1]: " (test-user:text)))

(test "inserting a link with an undefined reference says where C-c C-d goes, as markdown-mode does"
  (markdown-test/commands:run "See | now.\n" "C-c C-l" '("[r]" "Site" "https://x.example" "") '())
  (check-equal? "Reference [r] was defined, press C-c C-d to jump there" (echo-area:current-message)))

(define sample
  (string-append
    "# Title\n\nIntro [one](https://1.example \"T\") and [two][r] and <https://3.example> and [four][].\n\n"
    "- item [^n] here\n\n> quoted [c](u) here\n\n```\n[not](a link)\n```\n\n"
    "[r]: https://2.example\n[four]: https://4.example\n\n[^n]: Note.\n"))

(define (at text offset)
  (let loop ([i 0]) (if (string=? text (substring sample i (+ i (string-length text)))) (+ i offset) (loop (+ i 1)))))

(define (with-point i) (string-append (substring sample 0 i) "|" (substring sample i (string-length sample))))

(define (without s e) (string-append (substring sample 0 s) (substring sample e (string-length sample))))

(test "C-c C-l with every answer kept leaves a document byte-identical, on each kind of link"
  (for-each
    (lambda (link answers)
      (let ([r (markdown-test/commands:run-unmarked (with-point (at link 1)) "C-c C-l" answers '())])
        (check-equal? sample (list->string (remv #\| (string->list (car r)))))))
    '("[one]" "[two]" "<https://3" "[four]" "[c]")
    '((keep keep keep) (keep keep) (keep keep) (keep keep) (keep keep keep))))

(test "C-c C-k changes only the link it kills"
  (let ([s (at "[one]" 0)] [e (at " and [two]" 0)])
    (check-equal? (without s e)
                  (list->string (remv #\| (string->list (car (markdown-test/commands:run-unmarked (with-point (+ s 2)) "C-c C-k" '() '())))))))
  (let ([s (at "<https://3" 0)] [e (at " and [four]" 0)])
    (check-equal? (without s e)
                  (list->string (remv #\| (string->list (car (markdown-test/commands:run-unmarked (with-point (+ s 3)) "C-c C-k" '() '()))))))))

(define (home-file path) (string-append (getenv "HOME") "/" path))

(test "C-c C-l with every answer kept leaves a visited file with no final line break unmodified, and saving it keeps its bytes"
  (let ([path (home-file "kept-link.md")])
    (call-with-output-file path (lambda (p) (put-string p "[a](u)")) 'replace)
    (let ([b (files:visit path)])
      (layout:switch-to-buffer b)
      (views:set-point! (view) 2)
      (markdown-test/source:settled b)
      (test-user:settle)
      (let ([version (buffers:version b)])
        (test-user:press! "C-c C-l")
        (for-each
          (lambda (k)
            (let ([p (minibuffer:current-prompt)])
              (test-user:press! "RET")
              (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt)))))))
          '(url text title))
        (check-equal? (list version #f) (list (buffers:version b) (buffers:modified? b)))
        (test-user:press! "C-x C-s")
        (check-equal? (string->utf8 "[a](u)") (call-with-port (open-file-input-port path) get-bytevector-all))))))
