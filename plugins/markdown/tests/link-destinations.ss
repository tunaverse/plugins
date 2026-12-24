#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (files)
        (projects) (markdown) (markdown highlight) (markdown-test source))

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)

(define (view) (layout:selected-view))

(define (offset-of text part)
  (let loop ([i 0]) (if (string=? part (substring text i (+ i (string-length part)))) i (loop (+ i 1)))))

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (home-file path) (string-append (getenv "HOME") "/" path))

(define (mkdir-p folder)
  (unless (file-exists? folder)
    (mkdir-p (path-parent folder))
    (mkdir folder)))

(define (write-file! path text)
  (mkdir-p (path-parent (home-file path)))
  (call-with-output-file (home-file path) (lambda (p) (put-string p text)) 'replace))

(define headings
  (string-append
    "---\ntitle: x\n---\n\n# A\n\n# A\n\nA-1\n---\n\n> ## Quoted\n\n- ### Listed\n\n> [!NOTE]\n> # Noted\n\n"
    "# Has <b>bold</b> and `code`\n\n# See [[Wiki Page]]\n\n# Café\n\n#Tight\n\n- Item\n  -  \n"))

;; A change of a reading option sends the job new input without a new
;; version, so the test waits for the anchors the options give.
(define (read-with b front-matter? flags)
  (buffers:with-buffer b
    (options:set-local! markdown:front-matter front-matter?)
    (options:set-local! markdown:dialect flags))
  (let ([expected (heading-anchors headings (markdown:reading b))])
    (test-runner:wait-until (lambda () (equal? expected (markdown:anchors b))))
    expected))

(test "markdown:anchors gives the GitHub anchors of every heading of the parse, in order, and #f before the first parse"
  (let ([b (markdown-buffer "anchors.md" headings)])
    (check-equal? #f (markdown:anchors b))
    (settled b)
    (check-equal? '("a" "a-1" "a-1-1" "quoted" "listed" "noted" "has-bold-and-code" "see-wiki-page" "café")
                  (markdown:anchors b))
    (check-raises assertion-violation? (markdown:anchors 'b))))

;; The last item's - line is an empty item to the buffer, where md4c
;; reads a setext heading.
(test "heading-anchors reads a text's anchors as markdown:anchors reads a buffer's, with the buffer's markdown:reading"
  (let ([b (markdown-buffer "anchors.md" headings)])
    (settled b)
    (let ([flags '(permissive-url-autolinks permissive-atx-headers tables strikethrough tasklists footnotes admonitions wiki-links)])
      (check-equal? '("a" "a-1" "a-1-1" "quoted" "listed" "noted" "has-bold-and-code" "see-wiki-page" "café" "tight")
                    (read-with b #t flags))
      (check-equal? '("title-x" "a" "a-1" "a-1-1" "quoted" "listed" "noted" "has-bold-and-code" "see-wiki-page" "café" "tight")
                    (read-with b #f flags))
      (check-equal? '("a" "a-1" "a-1-1" "quoted" "listed" "noted" "has-bold-and-code" "see-wiki-page" "café")
                    (read-with b #t (markdown:dialect))))
    (check-raises assertion-violation? (markdown:reading 'b))
    (check-raises assertion-violation? (heading-anchors headings '()))))

(test "each anchor markdown:anchors gives leads markdown:follow-link-at-point to its heading's line"
  (test-user:show! (string-append "|" headings))
  (let ([b (views:buffer (view))])
    (modes:set-major-mode markdown:mode b)
    (settled b)
    (test-user:settle)
    (check-equal? '(5 7 9 12 14 17 19 21 23)
                  (map (lambda (a)
                         (views:set-point! (view) 1)
                         (views:call-with-view (view) (lambda () (markdown:follow-link-at-point (string-append "#" a) #f)))
                         (document:line (buffers:document b) (views:point (view))))
                       (markdown:anchors b)))))

(define literal-text "a `[x](y)` b\n\n```\n[c](d\n```\n\n    [e](f\n\n[g](h) `k`\n\n```\nopen\n")

(test "markdown:literal-at? holds inside code spans, code blocks and front matter, up to the end of an unclosed fence's last line, not at a span's ends"
  (let* ([text (string-append "---\nk: [a](b)\n---\n\n" literal-text)] [b (settled (markdown-buffer "literal.md" text))]
         [at (lambda (part k) (markdown:literal-at? b (position b (+ (offset-of text part) k))))])
    (check-equal? '(#t #t #f #f #t #t #t #f #f #t)
                  (list (at "[a](b)" 4) (at "[x](y)" 4) (at "`[x]" 0) (at "` b" 1) (at "[c](d" 4) (at "[e](f" 4)
                        (at "open" 4) (at "[g](h)" 4) (at "`k`" 0) (at "`k`" 1)))
    (check-raises assertion-violation? (markdown:literal-at? b -1))
    (check-raises assertion-violation? (markdown:literal-at? 'b 0))))

(test "markdown:literal-at? reads spans the edits since the parse have moved"
  (let* ([b (settled (markdown-buffer "literal.md" literal-text))] [k (offset-of literal-text "[x](y)")])
    (buffers:replace! b (position b 0) (position b 0) "zzz ")
    (check-equal? '(#t #f) (list (markdown:literal-at? b (position b (+ k 4 4))) (markdown:literal-at? b (position b (+ k 4 -2)))))))

(test "markdown:link-path names the file a link's path leads to, from the buffer's folder or the project's root"
  (write-file! "paths/.project" "")
  (write-file! "paths/top.md" "# Top\n")
  (write-file! "paths/docs/setup.md" "# Setup\n")
  (write-file! "paths/docs/a.md" "[t](/top.md)\n")
  (options:with ([projects:extra-root-markers (list ".project")])
    (let ([a (files:visit (home-file "paths/docs/a.md"))])
      (check-equal? (list (home-file "paths/docs/setup.md") (home-file "paths/docs/setup.md") (home-file "paths/docs/")
                          (home-file "paths/top.md") (home-file "paths/docs/sub/"))
                    (map (lambda (p) (markdown:link-path a p)) '("setup.md" "setup" "" "/top.md" "./sub/")))
      (buffers:with-buffer a (options:set-local! markdown:project-root-links #f))
      (check-equal? "/top.md" (markdown:link-path a "/top.md"))
      (check-raises assertion-violation? (markdown:link-path a 'p))
      (check-raises assertion-violation? (markdown:link-path 'a "p")))))
