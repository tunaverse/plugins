#!tuna
(import (tuna) (test) (test-runner) (test-user) (modes) (markdown) (buffers) (document) (syntax-highlighting) (options))

(define sample
  "---\ntitle: Sample\ntags: [a, b]\n---\n\n# Title one #\n\nSetext one\n==========\n\nSetext two\n----------\n\n## Level *two*\n\nA *b* _c_ **d** __e__ ~~f~~ `g` ``h`i`` and \\* escaped.\nHard break here  \nand backslash\\\nend.\n\n[link](https://x.org \"Title\") <https://auto.org> https://bare.org ![img](https://i.org/a.png)\n[ref][r] and [r]\n\n[r]: https://r.org \"R title\"\n\n```scheme extra\n(define x 1)\n```\n\n    indented code\n\n> quote *em*\n> > nested\n\n- item one\n- [ ] box\n- [x] done\n1. first\n2) second\n\n***\n\n| a | b |\n|:--|--:|\n| 1 | 2 |\n\n<!-- comment -->\n")

;; markdown-mode's faces on the sample's characters that are not blank,
;; from font-lock-ensure and the overlays of its task boxes, each mapped
;; to Tuna's face, its marker faces of each kind to markdown.markup.KIND,
;; but where Tuna differs, as the second test lists.
(define markdown-mode-faces
  '(
    (0 3 (markdown.markup)) (4 9 (variable)) (9 10 (markdown.markup)) (11 17 (string)) (18 22 (variable))
    (22 23 (markdown.markup)) (24 27 (string)) (28 30 (string)) (31 34 (markdown.markup)) (36 37 (markdown.markup.heading))
    (38 43 (markup.heading.1)) (44 47 (markup.heading.1)) (48 49 (markdown.markup.heading)) (51 57 (markup.heading.1))
    (58 61 (markup.heading.1)) (62 72 (markdown.markup.heading)) (74 80 (markup.heading.2)) (81 84 (markup.heading.2))
    (85 95 (markdown.markup.heading)) (97 99 (markdown.markup.heading)) (100 105 (markup.heading.2))
    (106 107 (markdown.markup markup.heading.2)) (107 110 (markup.heading.2 markup.italic))
    (110 111 (markdown.markup markup.heading.2)) (113 114 ()) (115 116 (markdown.markup)) (116 117 (markup.italic))
    (117 118 (markdown.markup)) (119 120 (markdown.markup)) (120 121 (markup.italic)) (121 122 (markdown.markup))
    (123 125 (markdown.markup)) (125 126 (markup.strong)) (126 128 (markdown.markup)) (129 131 (markdown.markup))
    (131 132 (markup.strong)) (132 134 (markdown.markup)) (135 137 (markdown.markup))
    (137 138 (markup.strikethrough)) (138 140 (markdown.markup)) (141 142 (markdown.markup)) (142 143 (markup.raw))
    (143 144 (markdown.markup)) (145 147 (markdown.markup)) (147 150 (markup.raw)) (150 152 (markdown.markup))
    (153 156 ()) (157 158 (markdown.markup)) (158 159 ()) (160 168 ()) (169 173 ()) (174 179 ()) (180 184 ())
    (187 190 ()) (191 201 ()) (202 206 ()) (208 209 (markdown.markup)) (209 213 (markup.link))
    (213 215 (markdown.markup)) (215 228 (markup.link.url)) (229 236 (comment)) (236 237 (markdown.markup))
    (238 239 (markdown.markup)) (239 255 (markup.link)) (255 256 (markdown.markup)) (257 273 (markup.link))
    (274 276 (markdown.markup)) (276 279 (markup.link)) (279 281 (markdown.markup)) (281 300 (markup.link.url))
    (300 301 (markdown.markup)) (302 303 (markdown.markup)) (303 306 (markup.link)) (306 308 (markdown.markup))
    (308 309 (markdown.markup.reference)) (309 310 (markdown.markup))
    (311 314 ()) (320 321 (markdown.markup)) (321 322 (markdown.markup.reference)) (322 324 (markdown.markup)) (325 338 (markup.link.url))
    (339 341 (comment)) (342 348 (comment)) (350 353 (markdown.markup markup.raw.block)) (353 359 (markup.raw.block type))
    (360 365 (markup.raw.block string)) (366 373 (markup.raw.block)) (374 375 (markup.raw.block))
    (376 378 (markup.raw.block)) (379 382 (markdown.markup markup.raw.block)) (388 396 (markup.raw.block))
    (397 401 (markup.raw.block)) (405 410 (markup.quote))
    (411 412 (markdown.markup markup.quote)) (412 414 (markup.italic markup.quote))
    (414 415 (markdown.markup markup.quote)) (420 426 (markup.quote))
    (428 429 (markdown.markup.list)) (430 434 ()) (435 438 ()) (439 440 (markdown.markup.list)) (441 442 (constant.builtin))
    (443 444 (constant.builtin)) (445 448 ()) (449 450 (markdown.markup.list)) (451 454 (constant.builtin)) (455 459 ())
    (460 462 (markdown.markup.list)) (463 468 ()) (472 478 ()) (480 483 (markdown.markup.rule)) (516 532 (comment))))

(define (markdown-buffer text)
  (let ([b (buffers:make (buffers:free-name "sample.md") text)])
    (modes:set-major-mode markdown:mode b)
    b))

(define (settled b)
  (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
  b)

(define (spans b layer)
  (buffers:spans (buffers:layer b layer) 0 (document:length (buffers:document b))))

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (faces-at b offset)
  (let* ([p (position b offset)]
         [span (find (lambda (s) (and (<= (car s) p) (< p (cadr s)))) (spans b syntax-highlighting:faces))])
    (if span
        (let ([f (cdr (assq 'face (caddr span)))]) (if (symbol? f) (list f) f))
        '())))

;; A delimiter keeps its element's face beneath markdown.markup, whose
;; upright normal weight hides it, as markdown-markup-face does; a
;; heading's own markers keep its face beneath for its size, which the
;; second test checks.
(define (compared faces)
  (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
    (cond
      [(and (pair? faces) (eq? (car faces) 'markdown.markup))
       (cons 'markdown.markup
             (filter (lambda (f) (not (memq f '(markup.italic markup.strong markup.strikethrough markup.raw markup.link))))
                     (cdr faces)))]
      [(and (pair? faces) (eq? (car faces) 'markdown.markup.heading)) '(markdown.markup.heading)]
      [else faces])))

(define (blank? c) (memv c '(#\space #\tab #\newline)))

(define b (settled (markdown-buffer sample)))

(test "each character that is not blank takes markdown-mode's faces"
  (for-each
    (lambda (run)
      (do ([i (car run) (+ i 1)]) ((= i (cadr run)))
        (unless (blank? (string-ref sample i))
          (check-equal? (list i (caddr run)) (list i (compared (faces-at b i)))))))
    markdown-mode-faces))

(define (faces-between from to)
  (let loop ([i from] [acc '()])
    (if (= i to)
        (reverse acc)
        (loop (+ i 1) (if (blank? (string-ref sample i)) acc (cons (faces-at b i) acc))))))

(test "where md4c reads more than markdown-mode's patterns, or Tuna draws what Emacs fixes in pitch or leaves plain, the faces differ"
  ;; Each > of a quote is a quote marker, those of a nested quote too;
  ;; markdown-mode gives the first its markup face alone.
  (check-equal? '((markdown.markup.quote markup.quote)) (faces-between 403 404))
  (check-equal? '((markdown.markup.quote markup.quote) (markdown.markup.quote markup.quote)) (faces-between 416 419))
  ;; A heading's markers lie on its face, so they take its size, where
  ;; markdown-mode's header delimiter face does not.
  (check-equal? '((markdown.markup.heading markup.heading.1)) (faces-between 36 37))
  (check-equal? '((markdown.markup.heading markup.heading.2) (markdown.markup.heading markup.heading.2)) (faces-between 97 99))
  ;; 2) after a list of 1. starts a list, as CommonMark says.
  (check-equal? '((markdown.markup.list) (markdown.markup.list)) (faces-between 469 471))
  ;; markdown-table-face only fixes the pitch, which Tuna's text has; a
  ;; table's pipes and delimiter row are markers, as Zed and Neovim draw
  ;; them, and its cells keep no face.
  (check-equal? (append '((markdown.markup.table) () (markdown.markup.table) () (markdown.markup.table))
                        (make-list 9 '(markdown.markup.table))
                        '((markdown.markup.table) () (markdown.markup.table) () (markdown.markup.table)))
                (faces-between 485 515))
  ;; A shortcut reference, [r], is a link, which markdown-mode's patterns
  ;; do not find.
  (check-equal? '((markdown.markup) (markup.link) (markdown.markup)) (faces-between 315 318)))

(test "the sample's spans lie in its text, are not empty, and its face runs do not overlap"
  (let ([n (document:length (buffers:document b))])
    (for-each
      (lambda (layer)
        (for-each (lambda (s) (check (< 0 (car s) (cadr s) n))) (spans b layer)))
      (list syntax-highlighting:faces markdown:source-links markdown:task-boxes))
    (let loop ([runs (spans b syntax-highlighting:faces)])
      (when (and (pair? runs) (pair? (cdr runs)))
        (check (<= (cadar runs) (caadr runs)))
        (loop (cdr runs))))))

(test "a buffer has no spans in the batch its text is set; they come with the job's answer"
  (let ([c (markdown-buffer sample)])
    (check-equal? '(() () ()) (map (lambda (layer) (spans c layer)) (list syntax-highlighting:faces markdown:source-links markdown:task-boxes)))
    (settled c)
    (check (for-all pair? (map (lambda (layer) (spans c layer)) (list syntax-highlighting:faces markdown:source-links markdown:task-boxes))))))

(test "with syntax-highlighting:mode off a buffer has no faces, and its links and boxes stay"
  (let ([c (settled (markdown-buffer sample))])
    (buffers:with-buffer c (options:set-local! syntax-highlighting:mode #f))
    (test-user:settle)
    (check-equal? '() (spans c syntax-highlighting:faces))
    (check-equal? '(6 2) (map (lambda (layer) (length (spans c layer))) (list markdown:source-links markdown:task-boxes)))))

(define (texts-with-faces text)
  (let ([c (settled (markdown-buffer text))])
    (map (lambda (s) (list (document:text (buffers:document c) (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
         (spans c syntax-highlighting:faces))))

(test "a quote in a list item takes its face from its marker, so the list marker is markup alone"
  (check-equal? '(("-" markdown.markup.list) (">" (markdown.markup.quote markup.quote)) (" a" markup.quote))
                (texts-with-faces "- > a\n")))

(test "a quoted list whose first item is itself a list has each marker's face"
  (check-equal? '((">" (markdown.markup.quote markup.quote)) (" " markup.quote) ("-" (markdown.markup.list markup.quote))
                  (" " markup.quote) ("*" (markdown.markup.list markup.quote)) (" x" markup.quote))
                (texts-with-faces "> - * x\n")))
