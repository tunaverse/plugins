#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (timers) (modes) (buffers) (document) (views) (layout)
        (files) (auto-mode) (projects) (completion) (completion-popup) (markdown) (markdown-completion) (completion-test picking)
        (markdown-test source) (projects-test trees))

;; These put point in addresses, where the rich view lets no cursor be put.
(options:set! markdown:rich-view? #f)

(define (view) (layout:selected-view))

(define (home-file path) (string-append (getenv "HOME") "/" path))

(define (mkdir-p folder)
  (unless (file-exists? folder)
    (mkdir-p (path-parent folder))
    (mkdir folder)))

(define (write-file! path text)
  (mkdir-p (path-parent (home-file path)))
  (call-with-output-file (home-file path) (lambda (p) (put-string p text)) 'replace))

(define folders 0)

;; Each test lists a folder of its own, so no test's files show in
;; another's listing.
(define (folder! . files)
  (set! folders (+ folders 1))
  (let ([folder (string-append "links-" (number->string folders) "/")])
    (for-each (lambda (f) (if (char=? (string-ref f (- (string-length f) 1)) #\/)
                              (mkdir-p (home-file (string-append folder (substring f 0 (- (string-length f) 1)))))
                              (write-file! (string-append folder f) "")))
              files)
    folder))

(define (bar-split text)
  (let ([k (let loop ([i 0]) (if (char=? (string-ref text i) #\|) i (loop (+ i 1))))])
    (values (string-append (substring text 0 k) (substring text (+ k 1) (string-length text))) k)))

;; The page is written to disk and visited, so its folder is the one
;; the links name; | marks point. A page visited before is killed first,
;; since visiting it again would show its old text.
(define (page! folder name text)
  (let-values ([(plain k) (bar-split text)])
    (let* ([path (home-file (string-append folder name))] [old (files:buffer-visiting path)])
      (when old (buffers:kill! old))
      (write-file! (string-append folder name) plain)
      (let ([b (files:visit path)])
        (layout:switch-to-buffer b)
        (markdown-test/source:settled b)
        (test-user:settle)
        (views:set-point! (view) (document:position (buffers:document b) k (document:unit characters)))
        b))))

(define (sorted texts) (list-sort string<? texts))

(define (zeds)
  (let* ([v (views:current)] [doc (buffers:document (views:buffer v))] [p (views:point v)]
         [start (let loop ([q p]) (if (and (> q 0) (char? (document:token doc (- q 1))) (char-alphabetic? (document:token doc (- q 1))))
                                      (loop (- q 1))
                                      q))])
    (completion:region start p (list (completion:source (candidates (vector "zeta" "zero")))))))

;; zeds stands for lsp's entry, which answers anywhere in the buffer.
(define (completed)
  (hooks:add! completion:find-region zeds)
  (test-user:press! "C-M-i")
  (test-runner:wait-until
    (lambda ()
      (let ([s (completion-test/picking:session)])
        (and s (not (completion:session-busy? s))))))
  (let ([choices (completion-test/picking:choices)])
    (test-user:press! "C-g")
    (hooks:remove! completion:find-region zeds)
    choices))

(define (region-at folder text)
  (page! folder "page.md" text)
  (let ([r (views:call-with-view (view) markdown-completion:link-region)])
    (and r (let ([doc (buffers:document (views:buffer (view)))])
             (document:text doc (completion:region-start r) (views:point (view)))))))

(test "after ]( the buffer's anchors come first, then its folder's files and folders, without hidden names or node_modules"
  (let ([f (folder! "b.md" "sub/" ".github/" "node_modules/" "Thumbs.db")])
    (page! f "page.md" "# Intro\n\n## Setup\n\nSee [a](|)\n")
    (check-equal? '("#intro" "#setup" "Thumbs.db" "b.md" "page.md" "sub/") (completed))))

(test "after a folder's slash its names; typing narrows them; TAB on a folder lists it; text after point stays"
  (let ([f (folder! "sub/a.md" "sub/b.txt" "sub/deep/c.md" "docs.md")])
    (page! f "page.md" "[a](./|)\n")
    (check-equal? '("docs.md" "page.md" "sub/") (completed))
    (page! f "two.md" "[a](sub/|)\n")
    (check-equal? '("a.md" "b.txt" "deep/") (completed))
    (page! f "three.md" "[a](sub/d|)\n")
    (test-user:press! "C-M-i")
    (test-runner:wait-until (lambda () (equal? "[a](sub/deep/|)\n" (test-user:text))))
    (test-runner:wait-until (lambda () (equal? '("c.md") (completion-test/picking:choices))))
    (test-user:press! "C-g")
    (page! f "four.md" "[a](./s|ocs.md)\n")
    (test-user:press! "C-M-i")
    (test-runner:wait-until (lambda () (equal? "[a](./sub/|ocs.md)\n" (test-user:text))))
    (test-user:press! "C-g")))

(test "a leading / lists the project's root, or the file system's when markdown:project-root-links is #f"
  (let ([f (folder! ".project" "top.md" "docs/")])
    (options:set! projects:extra-root-markers (list ".project"))
    (page! (string-append f "docs/") "page.md" "[a](/|)\n")
    (check-equal? '("docs/" "top.md") (completed))
    (buffers:with-buffer (views:buffer (view)) (options:set-local! markdown:project-root-links #f))
    (check-equal? #t (and (member "tmp/" (completed)) #t))
    (options:unset! projects:extra-root-markers)))

(test "an answer for the folder typed before counts no more once the next is typed"
  (let ([f (folder! ".project" "top.md" "docs/inner.md")])
    (options:set! projects:extra-root-markers (list ".project"))
    (page! (string-append f "docs/") "page.md" "[a](/|)\n")
    (projects-test/trees:finding-slowly
      (lambda ()
        (test-user:press-together! "C-M-i d o c s /")
        (test-runner:wait-until (lambda () (string=? "[a](/docs/|)\n" (test-user:text))))
        (timers:sleep 1)
        (test-runner:wait-until (lambda () (let ([s (completion-test/picking:session)]) (and s (not (completion:session-busy? s))))))
        (check-equal? '("inner.md" "page.md") (completion-test/picking:choices))))
    (test-user:press! "C-g")
    (options:unset! projects:extra-root-markers)))

(test "after # the buffer's GitHub anchors, numbered when repeated"
  (let ([f (folder! "b.md")])
    (page! f "page.md" "# A\n\n# A\n\n# A-1\n\n# Café\n\n[x](#|)\n")
    (check-equal? '("a" "a-1" "a-1-1" "café") (completed))))

(test "after file# that file's anchors: read from disk, by the .md guess, or from a visiting buffer's unsaved text"
  (let ([f (folder! "x.md/")])
    (write-file! (string-append f "notes.md") "# One\n\n## Two\n")
    (page! f "page.md" "[x](notes.md#|)\n")
    (check-equal? '("one" "two") (completed))
    (write-file! (string-append f "other.md") "- foo\n  -  \n\n# Next\n\n# Last\n")
    (page! f "page.md" "[x](other.md#|)\n")
    (check-equal? '("next" "last") (completed))
    (page! f "two.md" "[x](notes#|)\n")
    (check-equal? '("one" "two") (completed))
    (let ([notes (files:visit (home-file (string-append f "notes.md")))])
      (buffers:insert! notes (- (document:length (buffers:document notes)) 1) "\n## Three\n")
      (markdown-test/source:settled notes))
    (page! f "three.md" "[x](notes.md#|)\n")
    (check-equal? '("one" "two" "three") (completed))))

(test "a target with no anchors to read gives way to the next entry: a missing file, a folder, a file that is not Markdown, ~user"
  (let ([f (folder! "x.md/" "code.ss")])
    (write-file! (string-append f "code.ss") "# not a heading\n")
    (for-each
      (lambda (text) (page! f "page.md" text) (check-equal? '("zero" "zeta") (completed)))
      '("[x](missing.md#|)\n" "[x](x.md#|)\n" "[x](code.ss#|)\n" "[x](~nobody/|)\n"))))

(test "an image's destination offers files only; a link around an image is a link"
  (let ([f (folder! "i.png")])
    (page! f "page.md" "# Top\n\n![i](|)\n")
    (check-equal? '("i.png" "page.md") (completed))
    (page! f "two.md" "# Top\n\n![i](#|)\n")
    (check-equal? '("zero" "zeta") (completed))
    (page! f "three.md" "# Top\n\n## Next\n\n[![i](i.png)](#|)\n")
    (check-equal? '("top" "next") (completed))))

(test "the region is the destination before point, in links, images and definitions, and nowhere else"
  (let ([f (folder! "b.md")])
    (check-equal? '("./s" "" "s" "my do" "./" "" #f #f #f #f #f #f)
                  (map (lambda (text) (region-at f text))
                       '("[a](./s|" "[a]( |" "![i](s|" "[a](<my do|" "[a]: ./|" "  [b]:|" "a](x|" "[^1]: x|" "[a](a b|"
                         "[a](x)|" "[a](https:|" "[a](file:/|")))))

(test "no region in a code span, a code block or front matter, after ## or with markdown-completion:link-destinations #f"
  (let ([f (folder! "b.md")])
    (check-equal? '(#f #f #f #f #f "x")
                  (map (lambda (text) (region-at f text))
                       '("`[a](x|`" "```\n[a](x|\n```" "    [a](x|" "---\nk: [a](x|\n---\n" "[a](##|" "[a](x|`k`")))
    (buffers:with-buffer (views:buffer (view)) (options:set-local! markdown-completion:link-destinations #f))
    (check-equal? #f (views:call-with-view (view) markdown-completion:link-region))))

(test "names are written so the link leads to them, bare or in <...>"
  (let* ([names '("50%.md" "a#b.md" "a(b.md" "a?b.md" "a:b.md" "notes: ideas.md" "my docs/")]
         [f (apply folder! names)])
    (write-file! (string-append f "my docs/f.md") "")
    (page! f "page.md" "[x](|)\n")
    (check-equal? (sorted '("50%25.md" "a%23b.md" "a%3Fb.md" "a\\(b.md" "a%3Ab.md" "notes%3A%20ideas.md" "my%20docs/" "page.md"))
                  (sorted (completed)))
    (page! f "page.md" "[x](<|>)\n")
    (check-equal? (sorted '("50%25.md" "a%23b.md" "a%3Fb.md" "a(b.md" "a%3Ab.md" "notes%3A ideas.md" "my docs/" "page.md"))
                  (sorted (completed)))
    (for-each
      (lambda (written name)
        (page! f "link.md" (string-append "[x](" written ")|\n"))
        (views:set-point! (view) (+ (document:line-start (buffers:document (views:buffer (view))) 1) 1))
        (test-user:press! "C-c C-o")
        (test-runner:wait-until (lambda () (equal? (home-file (string-append f name)) (files:path (views:buffer (view)))))))
      '("50%25.md" "a%23b.md" "a%3Fb.md" "a\\(b.md" "<a(b.md>" "a%3Ab.md" "notes%3A%20ideas.md" "<notes%3A ideas.md>"
        "my%20docs/f.md" "<my docs/f.md>")
      '("50%.md" "a#b.md" "a?b.md" "a(b.md" "a(b.md" "a:b.md" "notes: ideas.md" "notes: ideas.md" "my docs/f.md" "my docs/f.md"))))

(test "one session lists a folder, then a file's anchors, as the destination grows"
  (let ([f (folder! "sub/")])
    (write-file! (string-append f "sub/a.md") "# Alpha\n")
    (page! f "page.md" "[x](|)\n")
    (hooks:add! completion:find-region zeds)
    (test-user:press! "C-M-i")
    (check-equal? '("page.md" "sub/") (completion-test/picking:choices))
    (let ([s (completion-test/picking:session)])
      (test-user:type! "sub/")
      (test-runner:wait-until (lambda () (equal? '("a.md") (completion-test/picking:choices))))
      (test-user:type! "a.md#")
      (test-runner:wait-until (lambda () (equal? '("alpha") (completion-test/picking:choices))))
      (check-equal? #t (eq? s (completion-test/picking:session))))
    (test-user:press! "C-g")
    (hooks:remove! completion:find-region zeds)))

(define (past-delay) (timers:sleep 0.2) (test-user:settle))

(test "with completion-popup:auto-delay set, / and # start completion in a destination however little is typed; . and x do not"
  (let ([f (folder! "sub/")])
    (options:set! completion-popup:auto-delay 0)
    (for-each
      (lambda (keys)
        (page! f "page.md" "# Top\n\n[x](|)\n")
        (test-user:type! keys)
        (test-runner:wait-until (lambda () (completion-test/picking:session)))
        (check-equal? #t (pair? (completion-test/picking:choices)))
        (test-user:press! "C-g"))
      '("/" "#"))
    (for-each
      (lambda (keys)
        (page! f "page.md" "[x](|)\n")
        (test-user:type! keys)
        (past-delay)
        (check-equal? #f (completion-test/picking:session)))
      '("." "x"))
    (options:set! markdown-completion:trigger-characters '())
    (page! f "page.md" "[x](|)\n")
    (test-user:type! "/")
    (past-delay)
    (check-equal? #f (completion-test/picking:session))
    (options:unset! markdown-completion:trigger-characters completion-popup:auto-delay)))

(test "RET on a folder starts completion in it, unless markdown-completion:complete-in-folder is #f"
  (let ([f (folder! "sub/" "zz.md")])
    (write-file! (string-append f "sub/a.md") "")
    (page! f "page.md" "[x](|)\n")
    (test-user:press! "C-M-i")
    (check-equal? '("page.md" "sub/" "zz.md") (completion-test/picking:choices))
    (test-user:type! "su")
    (test-runner:wait-until (lambda () (equal? '("sub/") (completion-test/picking:choices))))
    (test-user:press! "M-n")
    (test-user:press! "RET")
    (check-equal? "[x](sub/|)\n" (test-user:text))
    (test-runner:wait-until (lambda () (equal? '("a.md") (completion-test/picking:choices))))
    (test-user:press! "C-g")
    (options:set! markdown-completion:complete-in-folder #f)
    (page! f "page.md" "[x](|)\n")
    (test-user:press! "C-M-i")
    (check-equal? '("page.md" "sub/" "zz.md") (completion-test/picking:choices))
    (test-user:type! "su")
    (test-runner:wait-until (lambda () (equal? '("sub/") (completion-test/picking:choices))))
    (test-user:press! "M-n")
    (test-user:press! "RET")
    (check-equal? "[x](sub/|)\n" (test-user:text))
    (check-equal? #f (completion-test/picking:session))
    (options:unset! markdown-completion:complete-in-folder)))

(test "an entry after it, as lsp's, answers outside destinations"
  (let ([f (folder! "b.md")])
    (page! f "page.md" "text |\n")
    (check-equal? '("zero" "zeta") (completed))))
