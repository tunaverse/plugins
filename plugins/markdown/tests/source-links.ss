#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (layout-split) (files)
        (jump-history) (auto-mode) (commands) (echo-area) (undo) (projects) (buffers-test) (markdown) (markdown anchors) (markdown-test source))

;; These put point in addresses, where the rich view lets no cursor be put.
(options:set! markdown:rich-view? #f)

(define settled markdown-test/source:settled)

(define (view) (layout:selected-view))

(define (shown-markdown! text)
  (test-user:show! text)
  (modes:set-major-mode markdown:mode (views:buffer (view)))
  (settled (views:buffer (view)))
  (test-user:settle))

(define (position-of text)
  (let* ([doc (buffers:document (views:buffer (view)))] [all (buffers:text-between doc 0 (document:length doc))])
    (+ 1 (let loop ([i 0]) (if (string=? text (substring all i (+ i (string-length text)))) i (loop (+ i 1)))))))

(define (home-file path) (string-append (getenv "HOME") "/" path))

(define (write-file! path text)
  (mkdir-p (path-parent (home-file path)))
  (call-with-output-file (home-file path) (lambda (p) (put-string p text)) 'replace))

(define (mkdir-p folder)
  (unless (file-exists? folder)
    (mkdir-p (path-parent folder))
    (mkdir folder)))

(define (follow address)
  (views:call-with-view (view) (lambda () (markdown:follow-link-at-point address #f))))

(define (place)
  (let* ([b (views:buffer (view))] [doc (buffers:document b)] [p (views:point (view))])
    (list (buffers:name b) (document:line doc p) (document:column doc p 8))))

(test "a click on a link opens its address in the browser that clicked, after the press puts point there"
  (shown-markdown! "|See [the site](https://x.example \"Site\") now.\n")
  (test-user:take-page-calls!)
  (let ([at (position-of "site")])
    (test-user:click! (view) at)
    (check-equal? '(("tunaOpen" . "https://x.example"))
                  (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!)))
    (check-equal? at (views:point (view)))))

(test "a click on an image inside a link, such as a badge, follows the link"
  (shown-markdown! "|[![badge](https://i.example/b.png)](https://l.example)\n")
  (test-user:take-page-calls!)
  (test-user:click! (view) (position-of "badge"))
  (check-equal? '(("tunaOpen" . "https://l.example"))
                (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!))))

(test "a link's span holds its title and address, which the drawing shows on hover"
  (shown-markdown! "|[a](https://x.example \"Site\") <https://y.example>\n")
  (check-equal? '(((title . "Site\nhttps://x.example") (address . "https://x.example"))
                  ((title . "https://y.example") (address . "https://y.example")))
                (map caddr (markdown-test/source:spans (views:buffer (view)) markdown:source-links))))

(test "follow-link-at-point with a file's path and #name visits the file, a file not yet open, at the heading of that anchor; M-, returns"
  (write-file! "links/notes.md" "# Notes\ntext\n## The b part\nmore\n")
  (write-file! "links/a.md" "# A\n[b](notes.md#the-b-part)\n")
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (settled a)
    (views:set-point! (view) 5)
    (check-equal? #f (files:buffer-visiting (home-file "links/notes.md")))
    (follow "notes.md#the-b-part")
    (check-equal? '("notes.md" 3 0) (place))
    (test-user:press! "M-,")
    (check-equal? '("a.md" 2 0) (place))))

(test "a path alone visits the file; a path is percent-decoded"
  (write-file! "links/my notes.md" "# Mine\n")
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (follow "my%20notes.md")
    (check-equal? "my notes.md" (buffers:name (views:buffer (view))))))

(test "#name goes to the heading of that anchor in the same buffer; a repeated heading's anchor takes -1"
  (shown-markdown! "|# Intro\n## Usage\ntext\n# Intro\n")
  (follow "#usage")
  (check-equal? 2 (cadr (place)))
  (follow "#intro-1")
  (check-equal? 4 (cadr (place)))
  (follow "#intro")
  (check-equal? 1 (cadr (place))))

;; github-slugger 2.0.0 gives these slugs for these texts, in this order.
(test "anchors are GitHub's: lower case, punctuation dropped, spaces as -, repeats numbered"
  (check-equal? '("hello-world" "hello-world-1" "hello-world-1-1" "c--rust" "--two--spaces-" "ünïcödé-日本-test_x"
                  "emoji--here" "ab" "foo-bar" "ⅳ-roman")
                (github-slugs
                  '("Hello World" "Hello World" "Hello World-1" "C++ & Rust!" "  two  spaces " "Ünïcödé 日本 test_x"
                    "emoji \x1F604; here" "a\xA0;b" "foo-bar" "Ⅳ roman"))))

(test "an anchor no heading has, and an address of a scheme Tuna does not open, raise"
  (shown-markdown! "|# Intro\n")
  (check-raises (buffers-test:raised? 'markdown:follow-link-at-point "No heading has this anchor") (follow "#nope"))
  (check-raises (buffers-test:raised? 'browse-url:open "Tuna does not open this kind of address") (follow "javascript:alert(1)")))

(test "follow-link-at-point with point off a link says so"
  (shown-markdown! "|plain\n")
  (check-equal? '((markdown:follow-link-at-point "Point is not at a Markdown link"))
                (map (lambda (c) (list (condition-who c) (condition-message c)))
                     (test-runner:reports-during
                       (lambda () (views:call-with-view (view) (lambda () (commands:run markdown:follow-link-at-point))))))))

(test "a click on a task box checks it and a second clears it, point at the click; undo takes a toggle back"
  (shown-markdown! "|- [ ] one\n- [x] two\n")
  (let ([at (position-of " ] one")])
    (test-user:click! (view) at)
    (check-equal? "- [x] one\n- [x] two\n" (document:text (buffers:document (views:buffer (view))) 1 21))
    (check-equal? at (views:point (view)))
    (settled (views:buffer (view)))
    (test-user:settle)
    (test-user:click! (view) at)
    (check-equal? "- [ ] one\n- [x] two\n" (document:text (buffers:document (views:buffer (view))) 1 21))
    (test-user:press! "C-/")
    (check-equal? "- [x] one\n- [x] two\n" (document:text (buffers:document (views:buffer (view))) 1 21))))

(test "a box checked with X clears; with markdown:gfm-uppercase-checkbox on, checking writes X"
  (shown-markdown! "|- [X] one\n- [ ] two\n")
  (views:call-with-view (view) (lambda () (markdown:toggle-gfm-checkbox-button (position-of "X] one"))))
  (options:set! markdown:gfm-uppercase-checkbox #t)
  (views:call-with-view (view) (lambda () (markdown:toggle-gfm-checkbox-button (position-of " ] two"))))
  (options:set! markdown:gfm-uppercase-checkbox #f)
  (check-equal? "- [ ] one\n- [X] two\n" (document:text (buffers:document (views:buffer (view))) 1 21)))

(test "toggling where there is no box raises"
  (shown-markdown! "|- one\n")
  (check-raises (buffers-test:raised? 'markdown:toggle-gfm-checkbox-button "No task box here")
                (views:call-with-view (view) (lambda () (markdown:toggle-gfm-checkbox-button 2)))))

(test "a box span an edit moved before the parse read it toggles nothing where the parse then reads no box"
  (shown-markdown! "|- [ ] one\n")
  (let ([b (views:buffer (view))])
    (buffers:replace! b 3 5 "")
    (check-raises (buffers-test:raised? 'markdown:toggle-gfm-checkbox-button "No task box here")
                  (views:call-with-view (view) (lambda () (markdown:toggle-gfm-checkbox-button 3))))
    (check-equal? "- ] one\n" (document:text (buffers:document b) 1 9)))
  (shown-markdown! "|- [ ] one\n")
  (let ([b (views:buffer (view))])
    (buffers:replace! b 1 3 "")
    (check-raises (buffers-test:raised? 'markdown:toggle-gfm-checkbox-button "No task box here")
                  (views:call-with-view (view) (lambda () (markdown:toggle-gfm-checkbox-button 1))))
    (check-equal? "[ ] one\n" (document:text (buffers:document b) 1 9))))

(test "a click on a link to a heading of a file not yet open visits it there; M-, returns to the click"
  (write-file! "clicks/target.md" "# Notes\ntext\n## The b part\nmore\n")
  (write-file! "clicks/from.md" "# A\n[b](target.md#the-b-part)\n")
  (let ([from (files:visit (home-file "clicks/from.md"))])
    (layout:switch-to-buffer from)
    (settled from)
    (test-user:settle)
    (check-equal? #f (files:buffer-visiting (home-file "clicks/target.md")))
    (test-user:click! (view) (position-of "b](target"))
    ;; Following waits for the new buffer's highlighting job to read it.
    (test-runner:wait-until (lambda () (string=? "target.md" (car (place)))))
    (check-equal? '("target.md" 3 0) (place))
    (test-user:press! "M-,")
    (check-equal? '("from.md" 2 1) (place))))

(test "a click on a #name link goes to that heading in the same buffer"
  (shown-markdown! "|# Intro\n## Usage\n[u](#usage)\n")
  (test-user:click! (view) (position-of "u](#"))
  (check-equal? 2 (cadr (place))))

(test "a click on a link to an address Tuna does not open says so and opens nothing"
  (shown-markdown! "|[js](javascript:alert(1))\n")
  (test-user:take-page-calls!)
  (check-equal? '((browse-url:open "Tuna does not open this kind of address"))
                (map (lambda (c) (list (condition-who c) (condition-message c)))
                     (test-runner:reports-during (lambda () (test-user:click! (view) (position-of "js"))))))
  (check-equal? '() (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!))))

(define (wiki-buffer! name text)
  (write-file! (string-append "wiki/" name) text)
  (let ([b (files:visit (home-file (string-append "wiki/" name)))])
    (buffers:with-buffer b (options:set-local! markdown:dialect (cons 'wiki-links (markdown:dialect))))
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (pair? (markdown-test/source:spans b markdown:source-links))))
    (test-user:settle)
    b))

(define (click-wiki! b text)
  (layout:switch-to-buffer b)
  (test-user:settle)
  (test-user:click! (view) (position-of text))
  (test-runner:wait-until (lambda () (not (eq? b (views:buffer (view))))))
  (buffers:name (views:buffer (view))))

(test "a click on a wiki link visits the page's file beside the buffer's, spaces as _, with the buffer's extension; the page is the part after |, as markdown-mode's default reads it"
  (write-file! "wiki/Target_Page.md" "# T\n")
  (write-file! "wiki/Other_Page.md" "# O\n")
  (let ([b (wiki-buffer! "from.md" "[[Target Page]] and [[see|Other Page]]\n")])
    (check-equal? '("Target Page" "Other Page")
                  (map (lambda (s) (cdr (assq 'title (caddr s)))) (markdown-test/source:spans b markdown:source-links)))
    (check-equal? "Target_Page.md" (click-wiki! b "Target"))
    (check-equal? "Other_Page.md" (click-wiki! b "see"))))

(test "with markdown:wiki-link-alias-first off, the page is the part before |; markdown:link-space-sub-char replaces spaces"
  (write-file! "wiki/see.md" "# S\n")
  (write-file! "wiki/Target-Page.md" "# T\n")
  (let ([b (wiki-buffer! "off.md" "[[Target Page]] and [[see|Other Page]]\n")])
    (buffers:with-buffer b (options:set-local! markdown:wiki-link-alias-first #f))
    (test-runner:wait-until
      (lambda () (equal? "see" (cdr (assq 'title (caddr (cadr (markdown-test/source:spans b markdown:source-links))))))))
    (check-equal? "see.md" (click-wiki! b "Other"))
    (buffers:with-buffer b (options:set-local! markdown:link-space-sub-char "-"))
    (check-equal? "Target-Page.md" (click-wiki! b "Target"))))

(test "C-c C-d on a wiki link visits its page's file, as a click does"
  (write-file! "wiki/Do_Page.md" "# D\n")
  (let ([b (wiki-buffer! "do.md" "[[Do Page]]\n")])
    (views:set-point! (view) (position-of "Page"))
    (test-user:press! "C-c C-d")
    (test-runner:wait-until (lambda () (not (eq? b (views:buffer (view))))))
    (check-equal? "Do_Page.md" (buffers:name (views:buffer (view))))))

(test "a wiki link in a buffer that visits no file cannot be followed"
  (shown-markdown! "|[[Page]]\n")
  (buffers:with-buffer (views:buffer (view)) (options:set-local! markdown:dialect (cons 'wiki-links (markdown:dialect))))
  (test-runner:wait-until (lambda () (pair? (markdown-test/source:spans (views:buffer (view)) markdown:source-links))))
  (check-equal? '((markdown:follow-link-at-point "Must be visiting a file"))
                (map (lambda (c) (list (condition-who c) (condition-message c)))
                     (test-runner:reports-during (lambda () (test-user:click! (view) (position-of "Page")))))))

(test "a wiki page's address names its file whole, whatever characters the page holds, and a # in it a heading, as Obsidian reads it"
  (check-equal? '(file "a%b_?_.md" "c é?")
                (call-with-values (lambda () (address-parts (wiki-page-address "a%b ? #c é?" "_" "md"))) list))
  (check-equal? "Page" (wiki-page-address "Page" "_" "")))

(test "#L2 goes to line 2, in the buffer or in a file of any kind, and #L2-L3 to line 2, as on GitHub"
  (shown-markdown! "|# Intro\ntwo\nthree\n")
  (follow "#L2")
  (check-equal? 2 (cadr (place)))
  (write-file! "links/code.ss" "(a)\n(b)\n(c)\n")
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (follow "code.ss#L3")
    (check-equal? '("code.ss" 3 0) (place))
    (layout:switch-to-buffer a)
    (follow "code.ss#L2-L3")
    (check-equal? '("code.ss" 2 0) (place))))

(test "a path with no extension that names no file is tried with .md, as VS Code tries it; with markdown:guess-link-extension #f it is not"
  (write-file! "links/setup.md" "# Setup\n")
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (follow "setup")
    (check-equal? "setup.md" (buffers:name (views:buffer (view))))
    (layout:switch-to-buffer a)
    (buffers:with-buffer a (options:set-local! markdown:guess-link-extension #f))
    (follow "setup")
    (check-equal? "setup" (buffers:name (views:buffer (view))))))

(test "a path starting with / starts at the project's root, as on GitHub; with markdown:project-root-links #f at the file system's"
  (write-file! "proj/.project" "")
  (write-file! "proj/top.md" "# Top\n")
  (write-file! "proj/docs/a.md" "[t](/top.md)\n")
  (options:with ([projects:extra-root-markers (list ".project")])
    (let ([a (files:visit (home-file "proj/docs/a.md"))])
      (layout:switch-to-buffer a)
      (follow "/top.md")
      (check-equal? (home-file "proj/top.md") (files:path (views:buffer (view))))
      (layout:switch-to-buffer a)
      (buffers:with-buffer a (options:set-local! markdown:project-root-links #f))
      (follow "/top.md")
      (check-equal? "/top.md" (files:path (views:buffer (view)))))))

(test "a file: address naming this machine is visited, as VS Code opens it"
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (follow (string-append "file://" (home-file "links/notes.md") "#the-b-part"))
    (check-equal? '("notes.md" 3 0) (place))
    (layout:switch-to-buffer a)
    (follow (string-append "file:" (home-file "links/setup.md")))
    (check-equal? "setup.md" (buffers:name (views:buffer (view))))))

(test "a wiki link to Page#Heading visits the page at that heading"
  (write-file! "wiki/Notes.md" "# Notes\ntext\n## The Plan\n")
  (wiki-buffer! "plan.md" "[[Notes#The Plan]]\n")
  (test-user:click! (view) (position-of "Notes"))
  (test-runner:wait-until (lambda () (equal? "Notes.md" (buffers:name (views:buffer (view))))))
  (check-equal? '("Notes.md" 3 0) (place)))

(test "C-u C-c C-d follows a link in the selected view, as markdown-mode's markdown-do passes no prefix on"
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (settled a)
    (views:set-point! (view) (position-of "notes.md"))
    (test-user:press! "C-u C-c C-d")
    ;; Visiting a file already open compares it with the disk in a job first.
    (test-runner:wait-until (lambda () (not (eq? a (views:buffer (view))))))
    (check-equal? "notes.md" (buffers:name (views:buffer (view))))
    (check-equal? #f (layout:find-view a))))

(test "C-u C-c C-o opens a file link in another view, as markdown-mode's C-u opens a wiki link"
  (let ([a (files:visit (home-file "links/a.md"))])
    (layout:switch-to-buffer a)
    (settled a)
    (views:set-point! (view) (position-of "notes.md"))
    (test-user:press! "C-u C-c C-o")
    ;; Visiting a file already open compares it with the disk in a job first.
    (test-runner:wait-until (lambda () (not (eq? a (views:buffer (view))))))
    (check-equal? "notes.md" (buffers:name (views:buffer (view))))
    (check (layout:find-view a))))

(test "a file: address is the path it names, though the buffer's file is in a project"
  (write-file! "proj/.project" "")
  (write-file! "outside/real.md" "# Real\n")
  (write-file! "proj/docs/a.md" "x\n")
  (options:with ([projects:extra-root-markers (list ".project")])
    (let ([a (files:visit (home-file "proj/docs/a.md"))])
      (layout:switch-to-buffer a)
      (follow (string-append "file://" (home-file "outside/real.md")))
      (check-equal? (home-file "outside/real.md") (files:path (views:buffer (view)))))))

(test "a wiki link [[#Heading]] goes to that heading in its own buffer, as Obsidian reads it"
  (wiki-buffer! "same.md" "# Top\n\n## The Plan\n\n[[#The Plan]]\n")
  (test-user:click! (view) (position-of "The Plan]]"))
  (test-runner:wait-until (lambda () (equal? 3 (cadr (place)))))
  (check-equal? '("same.md" 3 0) (place)))

(test "C-u C-c C-o on #name shows the buffer in another view at the heading, leaving the first view where it was"
  (write-file! "links/self.md" "# Self\ntext\n## The b part\nmore\n[go](#the-b-part)\n")
  (let ([a (files:visit (home-file "links/self.md"))])
    (layout:switch-to-buffer a)
    (settled a)
    (let ([first (view)] [at (position-of "go]")])
      (views:set-point! first at)
      (test-user:press! "C-u C-c C-o")
      (check (not (eq? first (view))))
      (check-equal? '("self.md" 3 0) (place))
      (check-equal? at (views:point first)))))
