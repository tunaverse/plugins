#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (outline)
        (syntax-highlighting) (md4c) (markdown) (markdown highlight) (markdown-test source))

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)
(define spans markdown-test/source:spans)

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (sorted faces) (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) faces))

(define (faces-at b offset)
  (let* ([p (position b offset)]
         [span (find (lambda (s) (and (<= (car s) p) (< p (cadr s)))) (spans b syntax-highlighting:faces))])
    (if span
        (let ([f (cdr (assq 'face (caddr span)))]) (sorted (if (symbol? f) (list f) f)))
        '())))

;; A delimiter keeps its element's face beneath markdown.markup, whose
;; upright normal weight hides it, as markdown-markup-face does; a
;; heading's markers keep its face beneath for its size.
(define (compared faces)
  (cond
    [(memq 'markdown.markup faces)
     (filter (lambda (f) (not (memq f '(markup.italic markup.strong markup.strikethrough markup.raw markup.link)))) faces)]
    [(memq 'markdown.markup.heading faces) '(markdown.markup.heading)]
    [else faces]))

(define (expected-faces text runs)
  (let loop ([i 0] [acc '()])
    (if (= i (string-length text))
        (reverse acc)
        (loop (+ i 1)
              (if (memv (string-ref text i) '(#\space #\tab #\newline #\return))
                  acc
                  (cons (list i (let ([run (find (lambda (r) (and (<= (car r) i) (< i (cadr r)))) runs)])
                                  (if run (sorted (caddr run)) '())))
                        acc))))))

(define (actual-faces b text)
  (map (lambda (e) (list (car e) (compared (faces-at b (car e))))) (expected-faces text '())))

(define sample
  "A <b class=\"x\" id=y>bold</b> and <br/> here, <!-- inline --> after.\nx <!DOCTYPE html> <?php y ?> z\n\n<!-- block\ncomment -->\n\nH~2~O x^2^ ~one~ ~~two~~\n\nNote[^1] and more.\n\n[^1]: The *note*.\n")

;; markdown-mode's faces on the sample, from font-lock-ensure in Emacs,
;; each mapped to Tuna's face, its marker faces of each kind to
;; markdown.markup.KIND, but for the footnote's text, which the
;; next test asserts.
(define markdown-mode-faces
  '((2 3 (markdown.markup.tag)) (3 4 (type)) (5 10 (variable)) (10 11 (markdown.markup.tag)) (11 14 (string)) (15 17 (variable))
    (17 18 (markdown.markup.tag)) (18 19 (string)) (19 20 (markdown.markup.tag)) (24 26 (markdown.markup.tag)) (26 27 (type))
    (27 28 (markdown.markup.tag)) (33 34 (markdown.markup.tag)) (34 36 (type)) (36 38 (markdown.markup.tag)) (45 60 (comment))
    (100 122 (comment)) (125 126 (markdown.markup)) (127 128 (markdown.markup)) (131 132 (markdown.markup))
    (133 134 (markdown.markup)) (135 136 (markdown.markup)) (139 140 (markdown.markup)) (141 143 (markdown.markup))
    (143 146 (markup.strikethrough)) (146 148 (markdown.markup)) (154 156 (markdown.markup))
    (156 157 (markdown.markup.footnote)) (157 158 (markdown.markup)) (170 172 (markdown.markup)) (172 173 (markdown.markup.footnote))
    (173 175 (markdown.markup))))

(define (in-range from to faces) (filter (lambda (e) (and (<= from (car e)) (< (car e) to))) faces))

(test "the default dialect's HTML, comments, footnotes and sub- and superscripts take markdown-mode's faces"
  (let ([b (settled (markdown-buffer "dialect.md" sample))])
    (check-equal? (filter (lambda (e) (< (car e) 176)) (expected-faces sample markdown-mode-faces))
                  (filter (lambda (e) (< (car e) 176)) (actual-faces b sample)))))

(test "a footnote definition's text is read as Markdown, where markdown-mode's reference pattern gives it the URL face"
  (let ([b (settled (markdown-buffer "footnote.md" sample))])
    (check-equal? '((176 ()) (177 ()) (178 ()) (180 (markdown.markup)) (181 (markup.italic)) (182 (markup.italic))
                    (183 (markup.italic)) (184 (markup.italic)) (185 (markdown.markup)) (186 ()))
                  (in-range 176 187 (actual-faces b sample)))))

(define (with-dialect b flags thunk)
  (buffers:with-buffer b (options:set-local! markdown:dialect flags))
  (thunk))

(define math-and-wiki "a $x+1$ b $$y$$ c [[Page]] d [[alias|Target]] e\n")

(define math-and-wiki-faces
  '((2 3 (markdown.markup)) (3 6 (string)) (6 7 (markdown.markup)) (10 12 (markdown.markup)) (12 13 (string))
    (13 15 (markdown.markup)) (18 20 (markdown.markup)) (20 24 (markup.link)) (24 26 (markdown.markup)) (29 31 (markdown.markup))
    (31 36 (markup.link)) (36 37 (markdown.markup)) (37 43 (markup.link.url)) (43 45 (markdown.markup))))

;; markdown-mode's faces, from font-lock-ensure in Emacs, but for a
;; footnote's text, to which its reference pattern gives the address face.
(test "markers, definitions and reference links md4c reads as text or drops take markdown-mode's faces, over md4c's superscript"
  (let* ([text "See [^1] now.\n[^1]: The note.\n\nAn [x][y] and\n\n[r]: https://r.example\n"]
         [b (settled (markdown-buffer "patterns.md" text))])
    (check-equal? (expected-faces text '((4 6 (markdown.markup)) (6 7 (markdown.markup.footnote)) (7 8 (markdown.markup))
                                         (14 16 (markdown.markup)) (16 17 (markdown.markup.footnote)) (17 19 (markdown.markup))
                                         (34 35 (markdown.markup)) (35 36 (markup.link)) (36 38 (markdown.markup))
                                         (38 39 (markdown.markup.reference)) (39 40 (markdown.markup)) (46 47 (markdown.markup))
                                         (47 48 (markdown.markup.reference)) (48 50 (markdown.markup)) (51 68 (markup.link.url))))
                  (actual-faces b text)))
  (let* ([text "See.\n\n[^2]: Has [^1] in it.\n\n[^1]: The note.\n"]
         [b (settled (markdown-buffer "dropped.md" text))])
    (check-equal? (expected-faces text '((6 8 (markdown.markup)) (8 9 (markdown.markup.footnote)) (9 11 (markdown.markup))
                                         (16 18 (markdown.markup)) (18 19 (markdown.markup.footnote)) (19 20 (markdown.markup))
                                         (29 31 (markdown.markup)) (31 32 (markdown.markup.footnote)) (32 34 (markdown.markup))))
                  (actual-faces b text))))

(test "with latex-math and wiki-links added, math and wiki links take markdown-mode's faces with both enabled"
  (let ([b (settled (markdown-buffer "math.md" math-and-wiki))])
    (with-dialect b (append '(latex-math wiki-links) (markdown:dialect))
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '(string) (faces-at b 3))))
        (check-equal? (expected-faces math-and-wiki math-and-wiki-faces) (actual-faces b math-and-wiki))))))

;; markdown-mode with markdown-wiki-link-alias-first nil.
(test "with markdown:wiki-link-alias-first off, a wiki link's first part is the page, with the URL face, and its second the link text"
  (let ([b (settled (markdown-buffer "wiki.md" math-and-wiki))])
    (buffers:with-buffer b (options:set-local! markdown:wiki-link-alias-first #f))
    (with-dialect b (append '(latex-math wiki-links) (markdown:dialect))
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '(markup.link.url) (faces-at b 31))))
        (check-equal? (expected-faces math-and-wiki
                        (append (list-head math-and-wiki-faces 10)
                                '((31 36 (markup.link.url)) (36 37 (markdown.markup)) (37 43 (markup.link)) (43 45 (markdown.markup)))))
                      (actual-faces b math-and-wiki))))))

(define (wiki-pages b) (map (lambda (s) (cdr (assq 'wiki (caddr s)))) (spans b markdown:source-links)))

;; markdown-mode reads no wiki link in [[a|]], which is what [[a|b]] is
;; while it is typed; md4c's target is a, and so is the page.
(test "a wiki link whose bar has nothing after it links to the part before the bar, which is markup"
  (let* ([text "[[a|]] [[a\\|]] [[x|y]]\n"] [b (settled (markdown-buffer "bar.md" text))])
    (with-dialect b '(wiki-links)
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '("a" "a\\|" "y") (wiki-pages b))))
        (check-equal? (filter (lambda (e) (< (car e) 14)) (expected-faces text '((0 2 (markdown.markup)) (2 3 (markup.link)) (3 6 (markdown.markup))
                                             (7 9 (markdown.markup)) (9 10 (markup.link)) (10 11 (markdown.markup))
                                             (11 12 (markup.link)) (12 14 (markdown.markup)))))
                      (filter (lambda (e) (< (car e) 14)) (actual-faces b text)))
        (buffers:with-buffer b (options:set-local! markdown:wiki-link-alias-first #f))
        (test-runner:wait-until (lambda () (equal? '("a" "a\\|" "x") (wiki-pages b))))))))

(test "an admonition is a quote whose [!KIND] is markup"
  (let ([b (settled (markdown-buffer "note.md" "> [!NOTE]\n> body\n"))])
    (with-dialect b '(admonitions)
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '(markdown.markup markup.quote) (faces-at b 2))))
        (check-equal? '((0 (markdown.markup.quote markup.quote)) (2 (markdown.markup markup.quote)) (8 (markdown.markup markup.quote))
                        (10 (markdown.markup.quote markup.quote)) (12 (markup.quote)))
                      (filter (lambda (e) (memv (car e) '(0 2 8 10 12))) (map (lambda (e) (list (car e) (faces-at b (car e)))) (expected-faces "> [!NOTE]\n> body\n" '()))))))))

;; markdown-mode has none of these but highlighting, whose yellow
;; background is Emacs's match face.
(test "the other spans' delimiters are markup; underline and highlight contents take their faces"
  (let* ([text "_u_ ||s|| ==h== ++i++ ^p^ ~b~\n"] [b (settled (markdown-buffer "spans.md" text))])
    (with-dialect b '(underline spoilers highlight insert superscripts subscripts)
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '(markup.underline) (faces-at b 1))))
        (check-equal? (expected-faces text
                        '((0 1 (markdown.markup)) (1 2 (markup.underline)) (2 3 (markdown.markup)) (4 6 (markdown.markup))
                          (7 9 (markdown.markup)) (10 12 (markdown.markup)) (12 13 (match)) (13 15 (markdown.markup))
                          (16 18 (markdown.markup)) (19 21 (markdown.markup)) (22 23 (markdown.markup)) (24 25 (markdown.markup))
                          (26 27 (markdown.markup)) (28 29 (markdown.markup))))
                      (map (lambda (e) (list (car e) (faces-at b (car e)))) (expected-faces text '())))))))

(define (check-markdown-mode text runs)
  (let ([b (settled (markdown-buffer "check.md" text))])
    (check-equal? (expected-faces text runs) (actual-faces b text))))

(test "each comment in an HTML block takes the comment face, as markdown-mode's syntactic comments do, and its tags their faces, as its tag pattern does"
  (check-markdown-mode "<!-- a --> <!-- b -->\n" '((0 10 (comment)) (11 21 (comment))))
  (check-markdown-mode "<div>\n<!-- c -->\n</div>\n"
                       '((0 1 (markdown.markup.tag)) (1 4 (type)) (4 5 (markdown.markup.tag)) (6 16 (comment))
                         (17 19 (markdown.markup.tag)) (19 22 (type)) (22 23 (markdown.markup.tag)))))

;; markdown-mode's heading face is laid over the line, and its tag,
;; comment and footnote patterns do not override a face already there.
(test "a heading's HTML tags, comments and footnote references take its face alone"
  (let* ([text "# A <em>b</em> <!-- c --> d[^1]\n\n[^1]: n\n"] [b (settled (markdown-buffer "heading.md" text))])
    (check-equal? (filter (lambda (e) (< (car e) 32)) (expected-faces text '((0 1 (markdown.markup.heading)) (2 31 (markup.heading.1)))))
                  (filter (lambda (e) (< (car e) 32)) (actual-faces b text)))))

(test "a tag splits as markdown-mode's pattern splits it: an unquoted value takes the slash before >"
  (check-markdown-mode "<a href=x/> <br/> <img src=\"y\"/>\n"
                       '((0 1 (markdown.markup.tag)) (1 2 (type)) (3 7 (variable)) (7 8 (markdown.markup.tag)) (8 10 (string))
                         (10 11 (markdown.markup.tag)) (12 13 (markdown.markup.tag)) (13 15 (type)) (15 17 (markdown.markup.tag))
                         (18 19 (markdown.markup.tag)) (19 22 (type)) (23 26 (variable)) (26 27 (markdown.markup.tag)) (27 30 (string))
                         (30 32 (markdown.markup.tag)))))

(test "markdown:dialect is markdown-mode's: footnotes, HTML, GitHub's tables, strikethrough, task lists and URL autolinks, sub- and superscripts"
  (check-equal? '(permissive-url-autolinks tables strikethrough tasklists superscripts subscripts footnotes) (markdown:dialect)))

(test "markdown:dialect takes only a list of md4c's flag names, and not collapse-whitespace"
  (let ([refused? (lambda (c) (and (who-condition? c) (eq? 'options:set! (condition-who c))))])
    (check-raises refused? (options:set! markdown:dialect '(tables nonsense)))
    (check-raises refused? (options:set! markdown:dialect 'tables))
    (check-raises refused? (options:set! markdown:dialect '(collapse-whitespace)))
    (check-equal? '(permissive-url-autolinks tables strikethrough tasklists superscripts subscripts footnotes) (markdown:dialect))))

(test "setting markdown:dialect reads an open buffer again"
  (let ([b (settled (markdown-buffer "again.md" "a <b>c</b>\n"))])
    (check-equal? '(markdown.markup.tag) (faces-at b 2))
    (with-dialect b '(no-html-spans)
      (lambda ()
        (test-runner:wait-until (lambda () (equal? '() (faces-at b 2))))))))

(test "a box spans md4c's [ ], [x] or [X] of each task item, after other text, nested and quoted, and toggles"
  (let ([b (settled (markdown-buffer "boxes.md" "é\n\n- [ ]\n  x\n- [x] é\n  - [X] n\n> - [ ] q\n"))])
    (check-equal? (map (lambda (o) (list (position b o) (position b (+ o 3)))) '(5 15 25 35))
                  (map (lambda (s) (list (car s) (cadr s))) (spans b markdown:task-boxes)))
    (check-equal? '((constant.builtin) (constant.builtin markup.quote)) (map (lambda (o) (faces-at b o)) '(5 35)))
    (layout:switch-to-buffer b)
    (views:call-with-view (layout:selected-view) (lambda () (markdown:toggle-gfm-checkbox-button (position b 35))))
    (check-equal? "> - [x] q" (document:text (buffers:document b) (position b 31) (position b 40)))))

(test "only the last two spaces of a hard break take the break face; a backslash break takes none"
  (let ([b (settled (markdown-buffer "breaks.md" "a   \nb\\\nc  \r\nd\n> e  \n> f\n"))])
    (check-equal? '(() (constant markup.underline) (constant markup.underline) () () (constant markup.underline)
                    (constant markup.underline) () (constant markup.quote markup.underline) (constant markup.quote markup.underline))
                  (map (lambda (o) (faces-at b o)) '(1 2 3 6 7 9 10 11 18 19)))))

(test "a heading's HTML tags are not part of its name, so its GitHub anchor is found"
  (let ([b (settled (markdown-buffer "tags.md" "# A <em>b</em>\n\ntext\n"))])
    (check-equal? '("A b") (map outline:entry-name (outline:roots (outline:get b))))
    (layout:switch-to-buffer b)
    (views:call-with-view (layout:selected-view) (lambda () (markdown:follow-link-at-point "#a-b" #f)))
    (check-equal? (position b 0) (views:point (layout:selected-view)))))

;; md4c's own test files, as the manifest fetches them with chez-md4c.
(define test-folder
  (find file-exists?
        (map (lambda (d) (string-append (path-parent (if (pair? d) (car d) d)) "/vendor/md4c/test"))
             (library-directories))))

(define fence "````````````````````````````````")

(define (examples-of path)
  (let loop ([lines (let ([text (call-with-input-file path get-string-all)])
                      (let split ([i 0] [start 0] [acc '()])
                        (cond
                          [(= i (string-length text)) (reverse (if (< start i) (cons (substring text start i) acc) acc))]
                          [(char=? (string-ref text i) #\newline) (split (+ i 1) (+ i 1) (cons (substring text start i) acc))]
                          [else (split (+ i 1) start acc)])))]
             [acc '()])
    (cond
      [(null? lines) (reverse acc)]
      [(and (>= (string-length (car lines)) (+ (string-length fence) 8))
            (string=? (substring (car lines) 0 (+ (string-length fence) 8)) (string-append fence " example")))
       (let take ([lines (cdr lines)] [part '()])
         (if (string=? (car lines) ".")
             (let skip ([lines (cdr lines)])
               (if (string=? (car lines) fence)
                   (loop (cdr lines)
                         (cons (list->string (map (lambda (c) (if (char=? c #\x2192) #\tab c))
                                                  (string->list (apply string-append (reverse part)))))
                               acc))
                   (skip (cdr lines))))
             (take (cdr lines) (cons (string-append (car lines) "\n") part))))]
      [else (loop (cdr lines) acc)])))


(define (text-ranges records)
  (define (inlines xs acc)
    (fold-left
      (lambda (acc x)
        (cond
          [(markdown-text? x) (if (markdown-inline-start x) (cons (cons (markdown-inline-start x) (markdown-inline-end x)) acc) acc)]
          [(markdown-span? x) (inlines (markdown-span-inlines x) acc)]
          [(markdown-link? x) (inlines (markdown-link-inlines x) acc)]
          [(markdown-image? x) (inlines (markdown-image-inlines x) acc)]
          [(markdown-wiki-link? x) (inlines (markdown-wiki-link-inlines x) acc)]
          [else acc]))
      acc xs))
  (define (block b acc)
    (cond
      [(markdown-footnote-definition? b) (inlines (markdown-footnote-definition-inlines b) acc)]
      [(markdown-paragraph? b) (inlines (markdown-paragraph-inlines b) acc)]
      [(markdown-heading? b) (inlines (markdown-heading-inlines b) acc)]
      [(markdown-quote? b) (fold-left (lambda (acc c) (block c acc)) acc (markdown-quote-blocks b))]
      [(markdown-admonition? b) (fold-left (lambda (acc c) (block c acc)) acc (markdown-admonition-blocks b))]
      [(markdown-list? b) (fold-left (lambda (acc c) (block c acc)) acc (markdown-list-items b))]
      [(markdown-item? b) (fold-left (lambda (acc c) (block c acc)) acc (markdown-item-blocks b))]
      [(markdown-table? b) (fold-left (lambda (acc cell) (inlines cell acc)) acc (apply append (markdown-table-header b) (markdown-table-rows b)))]
      [else acc]))
  (fold-left (lambda (acc b) (block b acc)) '() records))

;; Wrong only for the example and the dialect named, so a failure says which.
(define (check-highlight file k text flags)
  (let* ([n (string-length text)]
         [dialect ((enum-set-constructor markdown-default-flags) flags)])
    (let-values ([(layers data) (markdown-test/source:highlight text flags)])
      (let ([runs (vector->list (car layers))] [patterns (markdown-test/source:pattern-ranges layers data)])
        (for-each
          (lambda (layer)
            (vector-for-each (lambda (s) (unless (and (<= 0 (car s)) (< (car s) (cadr s)) (<= (cadr s) n)) (check-equal? (list file k flags 'inside) (list file k flags s))))
                             layer))
          layers)
        (for-each
          (lambda (range)
            (for-each
              (lambda (r)
                (let ([f (cdr (assq 'face (caddr r)))])
                  (when (and (< (car r) (cdr range)) (< (car range) (cadr r)) (memq 'markup (if (symbol? f) (list f) f))
                             (not (markdown-test/source:within-patterns? patterns (max (car r) (car range)) (min (cadr r) (cdr range)))))
                    (check-equal? (list file k flags 'markup-over-text) (list file k flags range r)))))
              runs))
          (text-ranges (markdown-parse text dialect)))))))

(define every-flag
  (remq 'collapse-whitespace (enum-set->list (enum-set-universe markdown-default-flags))))

(test "for every example of md4c's test files, under the default dialect, with each flag added and with every flag, the job does not raise, as its runs do on faces out of order, its spans lie in the text and are not empty, and no markup covers md4c's text but where markdown-mode's patterns read a definition, a reference link or a footnote marker in it"
  (let ([files (filter (lambda (f) (and (string? f) (> (string-length f) 4) (string=? ".txt" (substring f (- (string-length f) 4) (string-length f)))))
                       (directory-list test-folder))])
    (check-equal? 19 (length files))
    (check-equal? 1053 (apply + (map (lambda (file) (length (examples-of (string-append test-folder "/" file)))) files)))
    (let ([dialects (cons* (markdown:dialect) every-flag
                           (map (lambda (flag) (cons flag (markdown:dialect)))
                                (filter (lambda (flag) (not (memq flag (markdown:dialect)))) every-flag)))])
      (for-each
        (lambda (file)
          (let loop ([examples (examples-of (string-append test-folder "/" file))] [k 1])
            (unless (null? examples)
              (for-each (lambda (flags) (check-highlight file k (car examples) flags)) dialects)
              (loop (cdr examples) (+ k 1)))))
        files))))

(test "an entity takes the variable face, as markdown-mode's markdown-html-entity-face, but in code; an unknown name too"
  (check-markdown-mode "a &amp; &foo; &#169; `&amp;`\n"
                       '((2 7 (variable)) (8 13 (variable)) (14 20 (variable)) (21 22 (markdown.markup)) (22 27 (markup.raw))
                         (27 28 (markdown.markup)))))

(test "an HTML block's entities take the variable face and its tags their faces, as markdown-mode's patterns give them"
  (check-markdown-mode "<div>&copy; <b>x</b></div>\n"
                       '((0 1 (markdown.markup.tag)) (1 4 (type)) (4 5 (markdown.markup.tag)) (5 11 (variable))
                         (12 13 (markdown.markup.tag)) (13 14 (type)) (14 15 (markdown.markup.tag)) (16 18 (markdown.markup.tag))
                         (18 19 (type)) (19 22 (markdown.markup.tag)) (22 25 (type)) (25 26 (markdown.markup.tag)))))

(define bare-addresses "Text.\n\ncall tel:+1-555 or file:///a/b; done <tel:x> `tel:y`\n")

(test "a bare address of one of markdown:uri-types is a link, as markdown-mode's markdown-regex-uri reads it; not in code"
  (check-markdown-mode bare-addresses
                       '((12 22 (markup.link)) (26 37 (markup.link)) (44 45 (markdown.markup)) (45 50 (markup.link))
                         (50 51 (markdown.markup)) (52 53 (markdown.markup)) (53 58 (markup.raw)) (58 59 (markdown.markup))))
  (let ([b (settled (markdown-buffer "uri.md" bare-addresses))])
    (check-equal? '("tel:+1-555" "file:///a/b" "tel:x")
                  (map (lambda (s) (cdr (assq 'address (caddr s)))) (spans b markdown:source-links)))))

(test "with markdown:uri-types empty, a bare address is text"
  (let ([b (settled (markdown-buffer "uri-off.md" bare-addresses))])
    (buffers:with-buffer b (options:set-local! markdown:uri-types '()))
    (test-runner:wait-until (lambda () (equal? '() (faces-at b 12))))
    (check-equal? '("tel:x") (map (lambda (s) (cdr (assq 'address (caddr s)))) (spans b markdown:source-links)))))

;; A face drawn around another's element decorates it, so a strike or a
;; link's underline would run through the markers inside them.
(test "strikethrough's markers are not struck, as markdown-mode strikes the text alone"
  (let ([b (settled (markdown-buffer "strike.md" "a ~~b~~ c\n"))])
    (check-equal? '((markdown.markup) (markdown.markup) (markup.strikethrough) (markdown.markup) (markdown.markup))
                  (map (lambda (i) (faces-at b i)) '(2 3 4 5 6)))))

(test "the markers and address of an image inside a link, and the markers of its text, take no link face"
  (let ([b (settled (markdown-buffer "badge.md" "[![B](https://i.example/b.png)](https://ci.example) [*a*](https://e.example)\n"))])
    (check-equal? '((markdown.markup) (markdown.markup) (markup.link) (markdown.markup) (markup.link.url) (markdown.markup)
                    (markup.link.url))
                  (map (lambda (i) (faces-at b i)) '(0 1 3 4 6 29 32)))
    (check-equal? '((markdown.markup markup.italic) (markup.italic markup.link) (markdown.markup markup.italic))
                  (map (lambda (i) (faces-at b i)) '(53 54 55)))))

(test "a tag left open in an HTML block does not keep the tags after it from their faces, as markdown-mode's pattern gives them"
  (check-markdown-mode "<div>\n<a x\n<b>y</b>\n</div>\n"
                       '((0 1 (markdown.markup.tag)) (1 4 (type)) (4 5 (markdown.markup.tag)) (11 12 (markdown.markup.tag)) (12 13 (type))
                         (13 14 (markdown.markup.tag)) (15 17 (markdown.markup.tag)) (17 18 (type)) (18 19 (markdown.markup.tag))
                         (20 22 (markdown.markup.tag)) (22 25 (type)) (25 26 (markdown.markup.tag)))))
