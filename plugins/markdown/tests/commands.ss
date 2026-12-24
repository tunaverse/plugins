#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (keys) (tables) (minibuffer)
        (editing) (commands) (faces) (syntax-highlighting) (markdown) (markdown-test commands) (markdown-test source))

(define (view) (layout:selected-view))

(define (position-of text)
  (let* ([shown (test-user:text)]
         [i (let loop ([i 0]) (if (string=? text (substring shown i (+ i (string-length text)))) i (loop (+ i 1))))]
         [bar (let loop ([j 0]) (if (char=? (string-ref shown j) #\|) j (loop (+ j 1))))])
    (if (< bar i) i (+ i 1))))

(test "every markdown-mode key built is bound to its command"
  (for-each
    (lambda (binding)
      (check-equal? (cons (car binding) (cdr binding)) (cons (car binding) (tables:ref markdown:keymap (car binding) #f))))
    (list (cons "C-c C-l" markdown:insert-link) (cons "C-c C-i" markdown:insert-image) (cons "C-c C-k" markdown:kill-thing-at-point)
          (cons "C-c C--" markdown:promote) (cons "C-c C-=" markdown:demote) (cons "C-c C-o" markdown:follow-link-at-point)
          (cons "C-c C-d" markdown:do) (cons "RET" markdown:enter-key) (cons "DEL" markdown:outdent-or-delete)
          (cons "C-c >" markdown:indent-region) (cons "C-c <" markdown:outdent-region) (cons "TAB" markdown:cycle)
          (cons "C-c C-n" markdown:outline-next) (cons "C-c C-p" markdown:outline-previous)
          (cons "C-c C-f" markdown:outline-next-same-level) (cons "C-c C-b" markdown:outline-previous-same-level)
          (cons "C-c C-u" markdown:outline-up) (cons "C-c <up>" markdown:move-up) (cons "C-c <down>" markdown:move-down)
          (cons "C-c <left>" markdown:promote) (cons "C-c <right>" markdown:demote) (cons "C-c C-M-h" markdown:mark-subtree)
          (cons "M-RET" markdown:insert-list-item) (cons "C-c C-j" markdown:insert-list-item)
          (cons "C-c C-x u" markdown:move-up) (cons "C-c C-x d" markdown:move-down) (cons "C-c C-x l" markdown:promote)
          (cons "C-c C-x r" markdown:demote) (cons "C-c C-s" markdown:style-keymap) (cons "C-c C-c" markdown:command-keymap)
          (cons "M-n" markdown:next-link) (cons "M-p" markdown:previous-link) (cons "S-TAB" markdown:shifttab)
          (cons "C-c -" markdown:item-dwim) (cons "`" markdown:electric-backquote) (cons "C-c C-t a" markdown:table-align-column)))
  (check (eq? markdown:insert-footnote (tables:ref markdown:style-keymap "f" #f)))
  (check (eq? markdown:insert-wiki-link (tables:ref markdown:style-keymap "w" #f)))
  (check (eq? markdown:cleanup-list-numbers (tables:ref markdown:command-keymap "n" #f)))
  (check-equal? 27 (length (tables:entries markdown:style-keymap)))
  (check (eq? markdown:indent-lines (tables:ref markdown:keymap editing:indent-region #f)))
  (check (eq? markdown:paste (tables:ref markdown:keymap editing:paste #f))))

(test "renumbering changes the numbers of the list at point and no other text"
  (check-equal? '("1. a\n2. b|\n\ntext\n\n3. x\n3. y\n" () none #f)
    (markdown-test/commands:run "1. a\n1. b|\n\ntext\n\n3. x\n3. y\n" "C-c C-c n" '() '()))
  (check-equal? '("text|\n\n1. a\n1. b\n" () none "Point is not in a list")
    (markdown-test/commands:run "text|\n\n1. a\n1. b\n" "C-c C-c n" '() '())))

(test "keys typed while a command waits for the parse of the text before it run after it, in order"
  (markdown-test/commands:show! "- one|\n")
  (test-user:press-together! "x M-RET y")
  (test-runner:wait-until (lambda () (equal? "- onex\n- y|\n" (test-user:text)))))

(test "a command waiting for the parse acts on the buffer as it is once the parse has read it"
  (let ([b (markdown-test/commands:show! "a |b c\n")])
    (test-user:press-together! "x C-c C-s b")
    (test-runner:wait-until (lambda () (equal? "a **x|b** c\n" (test-user:text))))))

(test "one undo takes back a command's edits"
  (markdown-test/commands:show! "# A|\n\n## B\n\n### C\n")
  (test-user:press! "C-c C-=")
  (check-equal? "|## A\n\n### B\n\n#### C\n\n" (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "# A\n\n## B\n\n### C\n" (list->string (remv #\| (string->list (test-user:text))))))

(test "a style command acts at each cursor"
  (let ([b (markdown-test/commands:show! "one fo|o two\nbar\n")])
    (views:add-cursor! (view) (position-of "ar"))
    (test-user:press! "C-c C-s b")
    (check-equal? "one **foo** two\n**bar**\n" (document:text (buffers:document b) 1 25))))

(test "with markdown:mouse-follow-link off, a click on a link only moves point there"
  (let ([b (markdown-test/commands:show! "|See [the site](https://x.example) now.\n")])
    (buffers:with-buffer b (options:set-local! markdown:mouse-follow-link #f))
    (test-user:take-page-calls!)
    (let ([at (position-of "site")])
      (test-user:click! (view) at)
      (check-equal? '() (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!)))
      (check-equal? at (views:point (view))))
    (buffers:with-buffer b (options:unset-local! markdown:mouse-follow-link))
    (test-user:click! (view) (position-of "the"))
    (check-equal? '(("tunaOpen" . "https://x.example"))
                  (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!)))))

(test "with markdown:make-gfm-checkboxes-buttons off, a click on a task box only moves point there"
  (let ([b (markdown-test/commands:show! "|- [ ] one\n")])
    (buffers:with-buffer b (options:set-local! markdown:make-gfm-checkboxes-buttons #f))
    (let ([at (position-of " ] one")])
      (test-user:click! (view) at)
      (check-equal? "- [ ] one\n" (document:text (buffers:document b) 1 11))
      (check-equal? at (views:point (view)))
      (buffers:with-buffer b (options:unset-local! markdown:make-gfm-checkboxes-buttons))
      (test-user:click! (view) at)
      (check-equal? "- [x] one\n" (document:text (buffers:document b) 1 11)))))

(test "pasting a URL over a region makes a link while markdown:paste-url-as-link is on; otherwise, or for other text, it pastes"
  (let ([b (markdown-test/commands:show! "See ^the site| now.\n")])
    (buffers:with-buffer b (options:set-local! markdown:paste-url-as-link #f))
    (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste "https://x.example"))
    (test-user:settle)
    (check-equal? "See the sitehttps://x.example| now.\n" (test-user:text)))
  (let ([b (markdown-test/commands:show! "See ^the site| now.\n")])
    (buffers:with-buffer b (options:set-local! markdown:paste-url-as-link #t))
    (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste "https://x.example"))
    (test-user:settle)
    (check-equal? "See [the site](https://x.example)| now.\n" (test-user:text)))
  (let ([b (markdown-test/commands:show! "See ^the site| now.\n")])
    (buffers:with-buffer b (options:set-local! markdown:paste-url-as-link #t))
    (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste "a word"))
    (test-user:settle)
    (check-equal? "See the sitea word| now.\n" (test-user:text))))

(test "C-u TAB with no heading leaves the text, and TAB where editing:tab-always-indent is not #t is editing:indent-for-tab-command"
  (check-equal? '("  - a\n  b|\n" () none #f) (markdown-test/commands:run "  - a\n  b|\n" "C-u TAB" '() '()))
  (check-equal? '("  - a\n    b|\n" () none #f) (markdown-test/commands:run "  - a\n  b|\n" "TAB" '() '()))
  (let ([b (markdown-test/commands:show! "- a\nb|\n")])
    (buffers:with-buffer b (options:set-local! editing:tab-always-indent #f))
    (test-user:press! "TAB")
    (check-equal? "- a\nb   |\n" (test-user:text))))

(define (headings-in datum)
  (cond
    [(and (pair? datum) (eq? (car datum) 'rich-text:heading)) 1]
    [(pair? datum) (+ (headings-in (car datum)) (headings-in (cdr datum)))]
    [else 0]))

(define (heading-faced? text)
  (let ([b (markdown-test/source:settled (markdown-test/source:markdown-buffer "faces.md" text))])
    (exists (lambda (run)
              (let ([faces (cadr run)]) (memq faces:markup.heading.2 (if (pair? faces) faces (list faces)))))
            (markdown-test/source:faces b))))

(test "a lone - and blanks under an item's text is an empty item, coloured and edited as one, where the rendered view keeps CommonMark's heading"
  (check (not (heading-faced? "- a\n    - \n")))
  (check (not (heading-faced? "- a\n  - \n")))
  (check-equal? 1 (headings-in (markdown:blocks "- a\n    - \n")))
  (check (heading-faced? "a\n- \n"))
  (check (heading-faced? "- a\n    ---\n"))
  (check (heading-faced? "- a\n    -\n")))

(test "M-RET continues the list md4c reads, where markdown-mode's line rule starts a new one: after a continuation paragraph, after indented text, in a quoted list; in a fenced block it starts a list"
  (check-equal? '("* a\n\n  b\n* |\n" () none #f) (markdown-test/commands:run "* a\n\n  b|\n" "M-RET" '() '()))
  (check-equal? '("- a\n\n    code\n- |\n" () none #f) (markdown-test/commands:run "- a\n\n    code|\n" "M-RET" '() '()))
  (check-equal? '("> - a\n> - |\n" () none #f) (markdown-test/commands:run "> - a|\n" "M-RET" '() '()))
  (check-equal? '("```\n- x\n  * |\n```\n" () none #f) (markdown-test/commands:run "```\n- x|\n```\n" "M-RET" '() '())))

(test "C-c <up> swaps the last item with the one before when the text has no final line break, where markdown-mode does nothing"
  (check-equal? '("- b|\n- a" () none #f) (markdown-test/commands:run "- a\n- b|" "C-c <up>" '() '())))

(test "a heading indented one to three spaces is promoted and demoted, where markdown-mode does not see it"
  (check-equal? '("x\n\nA|\n" () none #f) (markdown-test/commands:run "x\n\n # A|\n" "C-c C--" '() '()))
  (check-equal? '("x\n\n|## A\n\n" () none #f) (markdown-test/commands:run "x\n\n # A|\n" "C-c C-=" '() '())))

(test "DEL outdents each cursor at the end of its indentation and deletes backward at the others"
  (let ([b (markdown-test/commands:show! "- a\n    |b\n- cd\n")])
    (views:add-cursor! (view) (position-of "d\n"))
    (test-user:press! "DEL")
    (check-equal? "- a\n  b\n- d\n" (document:text (buffers:document b) 1 14))))

(test "pasting a URL with paste-url-as-link on links each region and pastes at each cursor without one"
  (let ([b (markdown-test/commands:show! "See ^the site| now.\nAt here.\n")])
    (buffers:with-buffer b (options:set-local! markdown:paste-url-as-link #t))
    (views:add-cursor! (view) (position-of " here"))
    (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste "https://x.example"))
    (test-user:settle)
    (check-equal? "See [the site](https://x.example) now.\nAthttps://x.example here.\n"
                  (list->string (remv #\| (string->list (test-user:text)))))))

(test "a command that waited for the parse reads it again when a task queued before it edits the buffer"
  (let* ([b (markdown-test/commands:show! "a **b|c** d\n")] [typed (buffers:version b)] [armed #t]
         [edit-first (lambda (ended)
                       (when (and armed (> (buffers:version b) typed)
                                  (eqv? (syntax-highlighting:data-version b) (buffers:version b)))
                         (set! armed #f)
                         (spawn-task (lambda (restore) (buffers:replace! b 1 1 "ZZZ "))))
                       (ended))])
    (advice-add! batch-ended edit-first)
    (test-user:press-together! "x C-c C-s b")
    (test-runner:wait-until (lambda () (not armed)))
    (markdown-test/source:settled b)
    (test-user:settle)
    (markdown-test/source:settled b)
    (advice-remove! batch-ended edit-first)
    (check-equal? "ZZZ a |bxc d\n" (test-user:text))))

(test "where markdown-mode's line rule differs from md4c's reading: a half-typed number, a lone hash, a quoted list"
  (check-equal? '("1.\n2. |\n" () none #f) (markdown-test/commands:run "1.|\n" "M-RET" '() '()))
  (check-equal? '("|\n" () none #f) (markdown-test/commands:run "#|\n" "C-c C--" '() '()))
  (check-equal? '("> - b|\n> - a\n" () none #f) (markdown-test/commands:run "> - a\n> - b|\n" "C-c <up>" '() '())))

(test "a setext underline is as long as its text's display width, as markdown-mode"
  (check-equal? '("日本|\n====\n\n" () none #f) (markdown-test/commands:run "日本|\n" "C-c C-s !" '() '()))
  (check-equal? '("cafe\x301;|\n----\n\n" () none #f) (markdown-test/commands:run "cafe\x301;|\n" "C-c C-s @" '() '()))
  (check-equal? '("\x1F1EF;\x1F1F5; x|\n====\n\n" () none #f) (markdown-test/commands:run "\x1F1EF;\x1F1F5; x|\n" "C-c C-s !" '() '()))
  (check-equal? '("日本|\n====\n\n" () none #f) (markdown-test/commands:run "日本|\n---\n" "C-c C--" '() '()))
  (check-equal? '("日本|\n----\n\n" () none #f) (markdown-test/commands:run "日本|\n===\n" "C-c C-=" '() '())))

(test "C-c C-] writes a setext underline by display width but finds it complete by code points, as markdown-mode"
  (check-equal? '("日本 語|\n=======\n\n" () none #f) (markdown-test/commands:run "日本  語|\n===\n" "C-c C-]" '() '()))
  (check-equal? '("日本|\n====\n\n" () none #f) (markdown-test/commands:run "日本|\n====\n" "C-c C-]" '() '()))
  (check-equal? '("日本|\n==\n" () none "Markup at point is complete") (markdown-test/commands:run "日本|\n==\n" "C-c C-]" '() '())))

(test "an emoji ZWJ sequence underlines as one cluster of two columns, where markdown-mode under emacs --batch, which composes no emoji, counts two columns for each emoji in it"
  (check-equal? '("\x1F468;\x200D;\x1F469;\x200D;\x1F467;|\n==\n\n" () none #f)
    (markdown-test/commands:run "\x1F468;\x200D;\x1F469;\x200D;\x1F467;|\n" "C-c C-s !" '() '())))

(test "C-c C-u from a section's text goes to its heading, without markdown-mode's message that it is at the top"
  (check-equal? '("|# A\n\npara\n" () none #f) (markdown-test/commands:run "# A\n\npa|ra\n" "C-c C-u" '() '()))
  (check-equal? '("|# A\n\npara\n" () none "Already at top level of the outline")
    (markdown-test/commands:run "|# A\n\npara\n" "C-c C-u" '() '())))

(test "DEL with a negative count deletes forward at a cursor that does not outdent"
  (let ([b (markdown-test/commands:show! "- a\n    |b\n- cd\n")])
    (views:add-cursor! (view) (position-of "cd"))
    (test-user:press! "C-u - 1 DEL")
    (check-equal? "- a\n  b\n- d\n" (list->string (remv #\| (string->list (test-user:text)))))))

(test "a command at several cursors reads lines of the text the parse read, whichever cursor first needs them"
  (let ([b (markdown-test/commands:show! "- a\n  |b\nxxxxxxxxxxxx\n- c\n")])
    (views:add-cursor! (view) (+ (position-of "c\n") 1))
    (check-equal? '() (test-runner:reports-during (lambda () (test-user:press! "C-u C-u DEL"))))
    (check-equal? "- a\nb\n\n" (list->string (remv #\| (string->list (test-user:text)))))))

(test "C-c C-d pressed with the keys that finish a link follows it, as the parse reads the text"
  (markdown-test/commands:show! "see [x](https://a.example|\n")
  (test-user:take-page-calls!)
  (test-user:press-together! ") C-c C-d")
  (test-runner:wait-until
    (lambda () (pair? (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!)))))
  (check-equal? "see [x](https://a.example)|\n" (test-user:text)))

(test "a setext heading moves down with its subtree, where markdown-mode moves only ATX subtrees down"
  (check-equal? '("c\n===\n|b\n===\n\nx\n\n" () none #f)
    (markdown-test/commands:run "b|\n===\n\nx\n\nc\n===\n" "C-c <down>" '() '())))

(test "a setext heading whose underline is indented up to three spaces is a heading, as CommonMark reads it, where markdown-mode sees text"
  (check-equal? '("# a|\n\n" () none #f) (markdown-test/commands:run "a|\n  ===\n" "C-c C-s 1" '() '()))
  (check-equal? '("x\n\n|\n" () "a" #f) (markdown-test/commands:run "x\n\na|\n  ===\n" "C-c C-k" '() '()))
  (check-equal? '("### a|\n\n" () none #f) (markdown-test/commands:run "a|\n  ---\n" "C-c C-=" '() '()))
  (check-equal? '("###### a|\n\n" () none #f) (markdown-test/commands:run "a|\n  ===\n" "C-c C--" '() '())))

(test "C-c C-d on a reference goes to its definition when the labels match with their case folded, as CommonMark's example 540 has it"
  (check-equal? '("[x][ẞ]\n\n[SS]: |/url\n" () none #f)
    (markdown-test/commands:run "[x][|ẞ]\n\n[SS]: /url\n" "C-c C-d" '() '())))

(test "C-c C-o pressed with the keys that change a link's address follows the address the parse reads"
  (markdown-test/commands:show! "see [x](https://a.example|)\n")
  (test-user:take-page-calls!)
  (test-user:press-together! "y C-c C-o")
  (let ([opened '()])
    (test-runner:wait-until
      (lambda ()
        (set! opened (append opened (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!))))
        (pair? opened)))
    (check-equal? '(("tunaOpen" . "https://a.exampley")) opened)))

(test "a third backquote at a line's start asks for a language and inserts a fenced block, as markdown-mode's markdown-electric-backquote in gfm-mode"
  (check-equal? '("Before.\n\n``` python\n|\n```\n\nAfter.\n" ("") none #f)
    (markdown-test/commands:run "Before.\n\n|\n\nAfter.\n" "` ` `" '("python") '()))
  (check-equal? '("Before ```|\n" () none #f) (markdown-test/commands:run "Before |\n" "` ` `" '() '()))
  (check-equal? '("``|\n" () none #f) (markdown-test/commands:run "|\n" "` `" '() '()))
  (check-equal? '("```|\n" () none #f)
    (markdown-test/commands:run "|\n" "` ` `" '() (list (cons markdown:gfm-use-electric-backquote #f)))))

(define (pasted text url)
  (let ([b (markdown-test/commands:show! text)])
    (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste url))
    (markdown-test/source:settled b)
    (test-user:settle)
    (test-user:text)))

;; VS Code's markdown.editor.pasteUrlAsFormattedLink.enabled defaults to
;; smartWithSelection; markdown-mode has no such paste.
(test "markdown:paste-url-as-link is on: a pasted URL, trimmed, links the selected text"
  (check-equal? "See [the site](https://x.example)| now.\n" (pasted "See ^the site| now.\n" "https://x.example"))
  (check-equal? "See [the site](https://x.example)| now.\n" (pasted "See ^the site| now.\n" " https://x.example\n")))

(test "a destination with unbalanced parentheses goes in <>, and unbalanced brackets in the text are escaped, as CommonMark needs"
  (check-equal? "See [the site](<https://x.example/a)b>)| now.\n" (pasted "See ^the site| now.\n" "https://x.example/a)b"))
  (check-equal? "See [a\\]b](https://x.example)| now.\n" (pasted "See ^a]b| now.\n" "https://x.example"))
  (check-equal? "See [w(1)](https://x.example/w_(1))| now.\n" (pasted "See ^w(1)| now.\n" "https://x.example/w_(1)")))

(test "a URL pastes as editing:paste pastes over more than one line, code, a link, a definition or a URL, and so does text that is no http, https, mailto or file URL, as VS Code's checks give"
  (check-equal? "a\nbhttps://x.example| c\n" (pasted "^a\nb| c\n" "https://x.example"))
  (check-equal? "`cmdhttps://x.example|` c\n" (pasted "`^cmd|` c\n" "https://x.example"))
  (check-equal? "[thehttps://x.example| site](https://y.example)\n" (pasted "[^the| site](https://y.example)\n" "https://x.example"))
  (check-equal? "[r]: https://r.examplehttps://x.example|\n" (pasted "[r]: ^https://r.example|\n" "https://x.example"))
  (check-equal? "See https://a.examplehttps://x.example| now.\n" (pasted "See ^https://a.example| now.\n" "https://x.example"))
  (check-equal? "See the siteftp://x.example| now.\n" (pasted "See ^the site| now.\n" "ftp://x.example"))
  (check-equal? "See the sitehttps://x.example/a b| now.\n" (pasted "See ^the site| now.\n" "https://x.example/a b")))

(test "C-c C-] completes a heading's or a rule's markup, as markdown-mode's markdown-complete does"
  (check-equal? '("# Title| #\n" () none #f) (markdown-test/commands:run "#   Title|\n" "C-c C-]" '() '()))
  (check-equal? '("## Title| ##\n" () none #f) (markdown-test/commands:run "## Title   ###|\n" "C-c C-]" '() '()))
  (check-equal? '("# Title #|\n" () none "Markup at point is complete") (markdown-test/commands:run "# Title #|\n" "C-c C-]" '() '()))
  (check-equal? '("Title text|\n==========\n\n" () none #f) (markdown-test/commands:run "Title  text|\n===\n" "C-c C-]" '() '()))
  (check-equal? (list (string-append (make-string 79 #\-) "|\n") '() 'none #f) (markdown-test/commands:run "* * *|\n" "C-c C-]" '() '()))
  (check-equal? '("plain|\n" () none "Nothing to complete at point") (markdown-test/commands:run "plain|\n" "C-c C-]" '() '())))

;; markdown-mode's markdown-complete-buffer leaves point at the buffer's
;; end; here a rewritten line takes point to its start.
(test "C-c C-c ] completes every heading and rule of the buffer, as markdown-mode's markdown-complete-buffer does"
  (check-equal? (list (string-append "|# A #\n\nB\n=\n\n" (make-string 79 #\-) "\n\n## C ##\n") '() 'none #f)
    (markdown-test/commands:run "# A|\n\nB\n=\n\n- - -\n\n## C ##\n" "C-c C-c ]" '() '())))

(test "C-c C-x C-e turns math on and off in the buffer's markdown:dialect, as markdown-mode's markdown-toggle-math does"
  (let ([b (markdown-test/commands:show! "a $x$ b|\n")])
    (test-user:press! "C-c C-x C-e")
    (check (memq 'latex-math (buffers:with-buffer b (markdown:dialect))))
    (test-user:press! "C-c C-x C-e")
    (check (not (memq 'latex-math (buffers:with-buffer b (markdown:dialect)))))))

(define (buffer-text name)
  (let ([b (buffers:find name)]) (and b (let ([doc (buffers:document b)]) (buffers:text-between doc 0 (document:length doc))))))

(test "C-c C-c c lists undefined references and C-c C-c u unused definitions, as markdown-mode does, a shortcut reference counting as a use"
  (let ([b (markdown-test/commands:show! "See [a][x] and [b][y], [c][x].|\n\n[y]: https://y.example\n[z]: https://z.example\n")])
    (test-user:press! "C-c C-c c")
    (check-equal? "The following references are undefined:\n\nx (1 1)\n" (buffer-text (string-append "*Undefined references for " (buffers:name b) "*"))))
  (let ([b (markdown-test/commands:show! "See [a][x] and [b][y], [r].|\n\n[y]: https://y.example\n[z]: https://z.example\n[r]: https://r.example\n")])
    (test-user:press! "C-c C-c u")
    (check-equal? "The following references are unused:\n\nz (4) [X]\n" (buffer-text (string-append "*Unused references for " (buffers:name b) "*"))))
  (let ([b (markdown-test/commands:show! "See [a][y].|\n\n[y]: https://y.example\n")])
    (test-user:press! "C-c C-c c")
    (check-equal? #f (buffer-text (string-append "*Undefined references for " (buffers:name b) "*")))))

(define (button-place list-buffer action)
  (let* ([doc (buffers:document list-buffer)] [n (document:length doc)])
    (let loop ([i 0])
      (let ([t (document:token doc i)])
        (if (and (document:node? t) (eq? (document:node-kind t) 'markdown:reference-button)
                 (eq? (document:node-attribute t 'action) action))
            (+ i 1)
            (loop (+ i 1)))))))

(test "an undefined reference's button adds its definition and the list is made again; X kills an unused definition"
  (let* ([b (markdown-test/commands:show! "See [a][x].|\n")] [name (string-append "*Undefined references for " (buffers:name b) "*")])
    (test-user:press! "C-c C-c c")
    (let ([list-buffer (buffers:find name)])
      (layout:switch-to-buffer list-buffer)
      (views:set-point! (view) (button-place list-buffer 'define))
      (test-user:press! "RET")
      (markdown-test/commands:quiet b)
      (check-equal? "See [a][x].\n\n[x]: \n" (buffer-text (buffers:name b)))
      (check-equal? #f (buffers:find name))))
  (let* ([b (markdown-test/commands:show! "See [a][y].|\n\n[y]: https://y.example\n[z]: https://z.example\n")]
         [name (string-append "*Unused references for " (buffers:name b) "*")])
    (test-user:press! "C-c C-c u")
    (layout:switch-to-buffer (buffers:find name))
    (views:set-point! (view) (button-place (buffers:find name) 'kill))
    (test-user:press! "RET")
    (markdown-test/commands:quiet b)
    (check-equal? "See [a][y].\n\n[y]: https://y.example\n" (buffer-text (buffers:name b)))))

(test "with several cursors, each that types a third backquote at a line's start gets a fenced block, the language asked once"
  (let ([b (markdown-test/commands:show! "a\n|\n\nb\n\n\nc\n")])
    (views:add-cursor! (view) (position-of "\n\nc"))
    (test-user:press! "`")
    (test-user:press! "`")
    (test-user:press! "`")
    (let ([p (minibuffer:current-prompt)])
      (minibuffer:set-input! p "sh")
      (test-user:press! "RET"))
    (markdown-test/commands:quiet b)
    (check-equal? "a\n\n``` sh\n\n```\n\nb\n\n``` sh\n\n```\n\nc\n" (buffer-text (buffers:name b)))))

(test "C-c C-] and C-c C-c ] keep a quote's marks and an item's indentation before a heading or rule, where markdown-mode's line-start patterns leave them"
  (check-equal? (list (string-append "> quote\n>\n> " (make-string 79 #\-) "|\n") '() 'none #f)
    (markdown-test/commands:run "> quote\n>\n> * * *|\n" "C-c C-]" '() '()))
  (check-equal? (list (string-append "- a\n\n  " (make-string 79 #\-) "|\n") '() 'none #f)
    (markdown-test/commands:run "- a\n\n  * * *|\n" "C-c C-]" '() '()))
  (check-equal? (list (string-append "|> quote\n>\n> " (make-string 79 #\-) "\n") '() 'none #f)
    (markdown-test/commands:run "|> quote\n>\n> * * *\n" "C-c C-c ]" '() '())))
