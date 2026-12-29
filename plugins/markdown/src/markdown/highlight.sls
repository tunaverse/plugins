(library (markdown highlight)
  (export make-highlight heading-anchors)
  (import (chezscheme) (md4c) (document) (only (syntax-highlighting job) position-mapping) (only (markdown anchors) github-slugs))

  (define-record-type interval
    (sealed #t)
    (fields start end faces depth))

  ;; Markers sit inside the element they belong to, so they draw over it.
  (define marker-depth (most-positive-fixnum))

  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))

  (define (label-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-)))

  (define (mailto? address)
    (and (fx>= (string-length address) 7) (string=? (substring address 0 7) "mailto:")))

  (define (line-break? c) (or (char=? c #\newline) (char=? c #\return)))

  (define (line-start text i)
    (let loop ([i i])
      (if (and (fx> i 0) (not (line-break? (string-ref text (fx- i 1)))))
          (loop (fx- i 1))
          i)))

  (define (line-end text i n)
    (let loop ([i i])
      (if (and (fx< i n) (not (line-break? (string-ref text i))))
          (loop (fx+ i 1))
          i)))

  (define (next-line text i n)
    (let ([e (line-end text i n)])
      (cond
        [(fx= e n) n]
        [(and (char=? (string-ref text e) #\return) (fx< (fx+ e 1) n) (char=? (string-ref text (fx+ e 1)) #\newline))
         (fx+ e 2)]
        [else (fx+ e 1)])))

  (define (skip-blanks text i end)
    (if (and (fx< i end) (blank? (string-ref text i))) (skip-blanks text (fx+ i 1) end) i))

  (define (trim-end text start end)
    (if (and (fx> end start) (blank? (string-ref text (fx- end 1)))) (trim-end text start (fx- end 1)) end))

  (define (run-end text i end c)
    (if (and (fx< i end) (char=? (string-ref text i) c)) (run-end text (fx+ i 1) end c) i))

  (define (ascii-punctuation? c)
    (and (char<=? #\! c #\~) (not (char-alphabetic? c)) (not (char-numeric? c))))

  (define (front-matter text n)
    (let* ([first-end (line-end text 0 n)] [delimiter (substring text 0 first-end)])
      (and (member delimiter '("---" "+++"))
           (let loop ([s (next-line text 0 n)])
             (and (fx< s n)
                  (let ([e (line-end text s n)])
                    (if (and (fx= (fx- e s) 3) (string=? (substring text s e) delimiter))
                        (values 0 first-end s e)
                        (loop (next-line text s n)))))))))

  ;; Front matter is metadata, so md4c reads it as blank lines, which keep
  ;; every offset.
  (define (blanked text end)
    (let ([copy (string-copy text)])
      (do ([i 0 (fx+ i 1)]) ((fx= i end) copy)
        (unless (line-break? (string-ref copy i))
          (string-set! copy i #\space)))))

  ;; As markdown-mode's markdown-regex-declarative-metadata.
  (define (metadata-line text s e)
    (let* ([i (skip-blanks text s e)]
           [i (if (and (fx< i e) (char=? (string-ref text i) #\-)) (skip-blanks text (fx+ i 1) e) i)])
      (and (fx< i e) (char-alphabetic? (string-ref text i))
           (let loop ([j (fx+ i 1)])
             (and (fx< j e)
                  (let ([c (string-ref text j)])
                    (cond
                      [(memv c '(#\: #\=))
                       (let ([k (skip-blanks text (fx+ j 1) e)])
                         (list i j k (if (and (fx> e k) (char=? (string-ref text (fx- e 1)) #\return)) (fx- e 1) e)))]
                      [(or (char-alphabetic? c) (memv c '(#\space #\tab #\_ #\-))) (loop (fx+ j 1))]
                      [else #f])))))))

  (define (list-marker-end text i end)
    (let ([c (string-ref text i)])
      (cond
        [(memv c '(#\- #\+ #\*)) (fx+ i 1)]
        [(char-numeric? c)
         (let ([j (let digits ([j i]) (if (and (fx< j end) (fx< (fx- j i) 9) (char-numeric? (string-ref text j))) (digits (fx+ j 1)) j))])
           (and (fx< j end) (memv (string-ref text j) '(#\. #\))) (fx+ j 1)))]
        [else #f])))

  (define (last-end inlines)
    (fold-left (lambda (acc x) (or (markdown-inline-end x) acc)) #f inlines))

  (define (first-start inlines)
    (exists markdown-inline-start inlines))

  (define (block-children b)
    (cond
      [(markdown-quote? b) (markdown-quote-blocks b)]
      [(markdown-admonition? b) (markdown-admonition-blocks b)]
      [(markdown-list? b) (markdown-list-items b)]
      [(markdown-item? b) (markdown-item-blocks b)]
      [else '()]))

  (define (newlines s)
    (let loop ([i 0] [k 0])
      (if (fx= i (string-length s)) k (loop (fx+ i 1) (if (char=? (string-ref s i) #\newline) (fx+ k 1) k)))))

  (define flag-set (enum-set-constructor markdown-default-flags))

  ;; GitHub's rule for a | in a cell's code, which md4c gives as written.
  (define (bars-unescaped code)
    (let loop ([cs (string->list code)] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [(and (char=? (car cs) #\\) (pair? (cdr cs)) (char=? (cadr cs) #\|)) (loop (cdr cs) acc)]
        [else (loop (cdr cs) (cons (car cs) acc))])))

  ;; A table is drawn whole, however little of it is in view.
  (define most-table-rows 200)
  (define most-table-text 50000)

  ;; GitHub's five; Obsidian's many others take the look of none.
  (define callout-roles
    '(("note" . callout-note) ("tip" . callout-tip) ("important" . callout-important) ("warning" . callout-warning)
      ("caution" . callout-caution)))

  (define span-delimiters
    '((underline #\_ 1 . underline) (math #\$ 1 . math) (display-math #\$ 2 . math) (spoiler #\| 2 . #f)
      (superscript #\^ 1 . #f) (subscript #\~ 1 . #f) (highlight #\= 2 . highlight) (insert #\+ 2 . #f)))

  ;; Heading names drop HTML tags as they drop delimiters, since a GitHub
  ;; anchor is the slug of the heading's rendered text.
  (define (heading-text inlines)
    (let-values ([(port text) (open-string-output-port)])
      (let write-inlines ([xs inlines])
        (for-each
          (lambda (x)
            (cond
              [(markdown-text? x) (put-string port (markdown-text-string x))]
              [(markdown-line-break? x) (put-char port (if (markdown-line-break-hard? x) #\newline #\space))]
              [(markdown-span? x) (write-inlines (markdown-span-inlines x))]
              [(markdown-link? x) (write-inlines (markdown-link-inlines x))]
              [(markdown-image? x) (write-inlines (markdown-image-inlines x))]
              [(markdown-wiki-link? x) (write-inlines (markdown-wiki-link-inlines x))]))
          xs))
      (text)))

  (define marker-roles
    '(markup markup-heading markup-list markup-quote markup-rule markup-table markup-reference markup-footnote markup-tag))

  ;; Read as markdown-mode reads it, so a fence names one language in
  ;; both.
  (define (fence-language text start end)
    (let* ([i (skip-blanks text start end)]
           [i (if (and (fx< i end) (char=? (string-ref text i) #\{)) (skip-blanks text (fx+ i 1) end) i)]
           [i (if (and (fx< i end) (char=? (string-ref text i) #\.)) (fx+ i 1) i)]
           [e (let loop ([j i])
                (if (and (fx< j end) (not (blank? (string-ref text j))) (not (char=? (string-ref text j) #\})))
                    (loop (fx+ j 1))
                    j))])
      (substring text i e)))

  (define (read-text text n faces front-matter? flags alias-first? uri-types natively? front-matter-natively? default-language
                     start-of end-of)
    (define (face role) (cdr (assq role faces)))
    ;; One list per role, shared by its intervals: a large document has
    ;; hundreds of thousands of them.
    (define role-faces (map (lambda (entry) (cons (car entry) (list (cdr entry)))) faces))
    (define (faces-of-role role) (cdr (assq role role-faces)))
    (define markup (faces-of-role 'markup))
    (define marker-faces (map face marker-roles))
    (define hard-break-faces (list (face 'underline) (face 'constant)))
    (define tree '())
    (define scanned '())
    (define table-lines '())
    (define texts '())
    (define links '())
    (define boxes '())
    (define headings '())
    (define quotes '())
    (define items '())
    (define item-count 0)
    (define empties '())
    (define current-item #f)
    (define lists '())
    (define list-count 0)
    (define current-list #f)
    (define codes '())
    (define rules '())
    (define spans '())
    (define parts '())
    (define markers '())
    (define html-ranges '())
    (define heading-ranges '())
    (define tables '())
    (define embedded '())
    (define hidings '())
    (define looks '())
    (define images '())
    (define table-records '())
    (define drawn-tables '())
    (define bare-images '())

    (define (look! s e value) (when (fx< s e) (set! looks (cons (list s e value) looks))))
    (define fixed `((line-face . ,(face 'fixed-pitch))))

    ;; An element that draws nothing without its markup keeps it, or the
    ;; user could not see that it is there. So does a link with no address,
    ;; or the user could not go back between its parentheses to give one.
    ;; A table's columns line up only with all of their text.
    (define in-table? #f)

    (define (hide! s e shown-where . runs)
      (define (add! a z value) (set! hidings (cons (list a z value) hidings)))
      (unless in-table?
        (add! s e shown-where)
        (for-each (lambda (r) (when (fx< (car r) (cdr r)) (add! (car r) (cdr r) 'hidden))) runs)))

    (define (draw-as! s e shown-where datum . more)
      (unless in-table?
        (set! hidings (cons* (list s e (cons (cons 'hidden datum) more)) (list s e shown-where) hidings))))

    (define (all-blank? s e)
      (or (fx>= s e) (and (memv (string-ref text s) '(#\space #\tab #\newline #\return)) (all-blank? (fx+ s 1) e))))

    (define (emit! s e faces depth)
      (when (fx< s e)
        (set! tree (cons (make-interval s e faces depth) tree))))

    (define (mark! s e) (emit! s e markup marker-depth))

    (define (mark-as! role s e) (emit! s e (faces-of-role role) marker-depth))

    ;; markdown-mode lays a heading's face over its line, and its patterns
    ;; for tags, comments and footnote references do not override a face
    ;; already there.
    (define in-heading? #f)

    (define (char-at? i c) (and (fx<= 0 i) (fx< i n) (char=? (string-ref text i) c)))

    (define (string-at? i s)
      (let ([k (string-length s)])
        (and (fx<= (fx+ i k) n) (let loop ([j 0]) (or (fx= j k) (and (char=? (string-ref text (fx+ i j)) (string-ref s j)) (loop (fx+ j 1))))))))

    (define (escape-start i)
      (if (and (char-at? (fx- i 1) #\\) (fx< i n) (ascii-punctuation? (string-ref text i))) (fx- i 1) i))

    (define (walk-inlines inlines depth)
      (let loop ([xs inlines] [previous #f])
        (unless (null? xs)
          (let ([x (car xs)])
            (cond
              [(markdown-text? x)
               (let ([s (markdown-inline-start x)])
                 (when s
                   (when (and (not (fx= (escape-start s) s)) (not (and previous (fx> previous (fx- s 1)))))
                     (hide! (fx- s 1) (fx+ s 1) 'touching (cons (fx- s 1) s))
                     (mark! (fx- s 1) s))
                   (set! texts (cons (cons s (markdown-inline-end x)) texts)))
                 (loop (cdr xs) (or (markdown-inline-end x) previous)))]
              [(markdown-line-break? x)
               (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)])
                 (when (and s (markdown-line-break-hard? x))
                   (let ([ending (let find ([i s]) (if (and (fx< i e) (not (line-break? (string-ref text i)))) (find (fx+ i 1)) i))])
                     (when (and (fx<= s (fx- ending 2)) (char-at? (fx- ending 1) #\space) (char-at? (fx- ending 2) #\space))
                       (emit! (fx- ending 2) ending hard-break-faces marker-depth)))))
               (loop (cdr xs) previous)]
              [(markdown-span? x) (span! x depth) (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [(markdown-link? x)
               (link! x (markdown-link-inlines x) (markdown-link-href x) (markdown-link-title x) 1 depth)
               (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [(markdown-image? x)
               (link! x (markdown-image-inlines x) (markdown-image-src x) (markdown-image-title x) 2 depth)
               (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [(markdown-html? x)
               (when (markdown-inline-start x)
                 (set! html-ranges (cons (cons (markdown-inline-start x) (markdown-inline-end x)) html-ranges)))
               (unless in-heading? (html! x depth))
               (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [(markdown-wiki-link? x) (wiki-link! x depth) (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [(markdown-footnote-reference? x)
               (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)])
                 (when s
                   ;; markdown-mode's commands take a marker only of
                   ;; markdown-footnote-chars, though its colours take any.
                   (when (let label ([i (fx+ s 2)]) (or (fx>= i (fx- e 1)) (and (label-char? (string-ref text i)) (label (fx+ i 1)))))
                     (set! markers (cons (vector s e) markers)))
                   (unless in-heading? (labelled! 'markup-footnote s (fx+ s 2) (fx- e 1) e))))
               (loop (cdr xs) (or (markdown-inline-end x) previous))]
              [else (loop (cdr xs) previous)])))))

    (define (span! x depth)
      (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)] [inlines (markdown-span-inlines x)])
        (cond
          [(not s) (walk-inlines inlines (fx+ depth 1))]
          [(assq (markdown-span-kind x) span-delimiters)
           => (lambda (entry)
                (let* ([delimiter (cadr entry)] [width (caddr entry)] [role (cdddr entry)]
                       [opener (if (char-at? s delimiter) (fx+ s width) s)]
                       [closer (if (char-at? (fx- e 1) delimiter) (fx- e width) e)])
                  (when role (emit! opener closer (faces-of-role role) depth))
                  (mark! s opener)
                  (walk-inlines inlines (fx+ depth 1))
                  (mark! closer e)))]
          [else
            (let-values ([(opener closer role)
                          (case (markdown-span-kind x)
                            [(emphasis strong)
                             (let ([w (if (eq? (markdown-span-kind x) 'emphasis) 1 2)])
                               (if (memv (string-ref text s) '(#\* #\_))
                                   (values (fx+ s w) (fx- e w) (if (fx= w 1) 'italic 'strong))
                                   (values s e (if (fx= w 1) 'italic 'strong))))]
                            [(strikethrough)
                             (let ([w (fx- (run-end text s e #\~) s)])
                               (values (fx+ s w) (fx- e w) 'strikethrough))]
                            [else
                             (let ([opener (run-end text s e #\`)])
                               (values opener
                                       (let back ([i e]) (if (and (fx> i opener) (char-at? (fx- i 1) #\`)) (back (fx- i 1)) i))
                                       'raw))])])
              ;; A struck line would run through its markers too, since a
              ;; face drawn around another's element decorates it.
              (if (eq? role 'strikethrough)
                  (emit! opener closer (faces-of-role role) depth)
                  (emit! s e (faces-of-role role) depth))
              (set! spans (cons (vector (markdown-span-kind x) s e opener closer) spans))
              (unless (all-blank? opener closer)
                (hide! s e 'touching (cons s opener) (cons closer e)))
              (mark! s opener)
              (walk-inlines inlines (fx+ depth 1))
              (mark! closer e))])))

    (define (html! x depth)
      (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)])
        (when s
          (cond
            [(string-at? s "<!--") (emit! s e (faces-of-role 'comment) depth)]
            [(let ([c (if (char-at? (fx+ s 1) #\/) (fx+ s 2) (fx+ s 1))]) (and (fx< c e) (char-alphabetic? (string-ref text c))))
             (tag! s e depth)]))))

    ;; md4c has found where the tag starts and ends; within it, the split
    ;; is markdown-mode's markdown-regex-html-tag and -attr, but names may
    ;; hold any character a tag's name or an attribute's may, where those
    ;; patterns leave a tag such as <x-y> or <a data-x1=2> plain.
    (define (tag! s e depth)
      (define last (fx- e 1))
      (define (name-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-)))
      (define (attribute-char? c) (not (or (blank? c) (line-break? c) (memv c '(#\= #\> #\/ #\" #\' #\<)))))
      (define (run-of ok? i end) (if (and (fx< i end) (ok? (string-ref text i))) (run-of ok? (fx+ i 1) end) i))
      ;; A tag can go on into lines of a quote, where the > before the text is
      ;; the quote's.
      (define (space-end i)
        (let loop ([i i] [line-start? #f])
          (if (fx< i last)
              (let ([c (string-ref text i)])
                (cond
                  [(line-break? c) (loop (fx+ i 1) #t)]
                  [(blank? c) (loop (fx+ i 1) line-start?)]
                  [(and line-start? (char=? c #\>)) (loop (fx+ i 1) #t)]
                  [else i]))
              i)))
      (define (value-end i)
        (let ([c (string-ref text i)])
          (if (memv c '(#\" #\'))
              (let loop ([j (fx+ i 1)]) (cond [(fx>= j last) last] [(char=? (string-ref text j) c) (fx+ j 1)] [else (loop (fx+ j 1))]))
              (run-of (lambda (c) (not (or (blank? c) (line-break? c) (memv c '(#\" #\' #\>))))) i last))))
      (let* ([name (if (char-at? (fx+ s 1) #\/) (fx+ s 2) (fx+ s 1))] [name-end (run-of name-char? name last)])
        (mark-as! 'markup-tag s name)
        (emit! name name-end (faces-of-role 'tag) depth)
        (let ([close (let loop ([i name-end])
                       (let ([i (space-end i)])
                         (cond
                           [(fx= i last) last]
                           [(and (fx= i (fx- last 1)) (char-at? i #\/)) i]
                           [else
                            (let ([a-end (run-of attribute-char? i last)])
                              (if (fx= a-end i)
                                  (loop (fx+ i 1))
                                  (let ([j (skip-blanks text a-end last)])
                                    (emit! i a-end (faces-of-role 'attribute) depth)
                                    (if (char-at? j #\=)
                                        (let ([v (space-end (fx+ j 1))])
                                          (mark-as! 'markup-tag j (fx+ j 1))
                                          (if (fx< v last)
                                              (let ([v-end (value-end v)])
                                                (emit! v v-end (faces-of-role 'attribute-value) depth)
                                                (loop v-end))
                                              (loop v)))
                                        (loop a-end)))))])))])
          (mark-as! 'markup-tag close e))))

    ;; md4c reads [[target|label]]; markdown-mode, by default, reads the
    ;; part after the bar as the page, markdown-wiki-link-alias-first.
    (define (wiki-link! x depth)
      (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)] [inlines (markdown-wiki-link-inlines x)])
        (if (not s)
            (walk-inlines inlines (fx+ depth 1))
            (let* ([open (fx+ s 2)] [close (fx- e 2)] [first (first-start inlines)] [label (and first (escape-start first))]
                   [bar (and label (fx> label open) (char-at? (fx- label 1) #\|) (fx- label 1))]
                   ;; In [[page|]], md4c ends the link before the bar, which is
                   ;; then after its last text.
                   [trailing-bar (and (not bar) (char-at? (fx- close 1) #\|)
                                      (let ([l (last-end inlines)]) (or (not l) (fx<= l (fx- close 1))))
                                      (fx- close 1))]
                   [page (cond [bar (if alias-first? (substring text label close) (substring text open bar))]
                               [trailing-bar (substring text open trailing-bar)]
                               [else (substring text open close)])])
              (set! links (cons (list s e (list (cons 'title page) (cons 'wiki page))) links))
              (let-values ([(alias-start alias-end page-start page-end)
                            (cond
                              [(and bar alias-first?) (values open bar label close)]
                              [bar (values label close open bar)]
                              [else (let ([end (or trailing-bar close)]) (values open end open end))])])
                (part! 'wiki s e alias-start alias-end page-start page-end #f #f #f #f))
              (mark! s open)
              (if bar
                  (begin
                    (emit! open bar (faces-of-role (if alias-first? 'link 'url)) depth)
                    (mark! bar label)
                    (emit! label close (faces-of-role (if alias-first? 'url 'link)) depth))
                  (let ([end (or trailing-bar close)])
                    (emit! open end (faces-of-role 'link) depth)
                    (mark! end close)))
              (walk-inlines inlines (fx+ depth 1))
              (mark! close e)))))

    ;; The parts are those of the link as written, so a command can
    ;; offer them and write the link back unchanged.
    (define (part! kind s e . positions)
      (set! parts (cons (apply vector kind s e positions) parts)))

    (define (link! x inlines address title opener-width depth)
      (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)])
        (if (not s)
            (walk-inlines inlines (fx+ depth 1))
            (let ([l (or (last-end inlines) s)] [image? (fx= opener-width 2)])
              (when (and image? (not in-table?) (fx<= e (line-end text s n)))
                (set! images (cons (vector s e address (heading-text inlines)) images)))
              (set! links (cons (list s e (list (cons 'title (if (string=? title "") address (string-append title "\n" address)))
                                                (cons 'address address)))
                                links))
              (cond
                [(or (char-at? s #\[) (and image? (char-at? s #\!)))
                 (mark! s (fx+ s opener-width))
                 (emit! (fx+ s opener-width) l (faces-of-role 'link) depth)
                 (walk-inlines inlines (fx+ depth 1))
                 (let-values ([(kind d d-end t t-end r r-end) (link-tail! l e depth)])
                   (when kind
                     (part! kind s e (fx+ s opener-width) l d d-end t t-end r r-end))
                   (unless (or image? (not (eq? kind 'inline)) (fx= d d-end) (all-blank? (fx+ s 1) l) (fx< (line-end text l n) e))
                     (hide! s e 'none (cons s (fx+ s 1)) (cons l e))))]
                [(char-at? s #\<)
                 (hide! s e 'touching (cons s (fx+ s 1)) (cons l e))
                 (mark! s (fx+ s 1))
                 (emit! (fx+ s 1) l (faces-of-role 'link) depth)
                 (walk-inlines inlines (fx+ depth 1))
                 (mark! l e)
                 (if (and (mailto? address) (not (string-at? (fx+ s 1) "mailto:")))
                     (part! 'email s e (fx+ s 1) (fx- e 1) #f #f #f #f #f #f)
                     (part! 'autolink s e (fx+ s 1) (fx- e 1) (fx+ s 1) (fx- e 1) #f #f #f #f))]
                [else
                 (emit! s e (faces-of-role 'link) depth)
                 (walk-inlines inlines (fx+ depth 1))
                 (if (mailto? address)
                     (part! 'email s e s e #f #f #f #f #f #f)
                     (part! 'bare s e s e s e #f #f #f #f))])))))

    (define (link-tail! l e depth)
      (cond
        [(and (char-at? l #\]) (char-at? (fx+ l 1) #\() (char-at? (fx- e 1) #\)))
         (mark! l (fx+ l 2))
         (let* ([limit (fx- e 1)]
                [space? (lambda (i) (memv (string-ref text i) '(#\space #\tab #\newline #\return #\>)))]
                [skip (lambda (i) (let loop ([i i]) (if (and (fx< i limit) (space? i)) (loop (fx+ i 1)) i)))]
                [d (skip (fx+ l 2))]
                [d-end (if (char-at? d #\<)
                           (let loop ([i (fx+ d 1)])
                             (cond
                               [(fx>= i limit) limit]
                               [(char-at? i #\\) (loop (fx+ i 2))]
                               [(char-at? i #\>) (fx+ i 1)]
                               [else (loop (fx+ i 1))]))
                           (let loop ([i d])
                             (if (or (fx>= i limit) (memv (string-ref text i) '(#\space #\tab #\newline #\return)))
                                 (fxmin i limit)
                                 (loop (fx+ i (if (char-at? i #\\) 2 1))))))]
                [t (skip d-end)]
                [titled? (and (fx< t limit) (memv (string-ref text t) '(#\" #\' #\()))]
                [t-end (and titled? (trim-end text t limit))])
           (emit! d d-end (faces-of-role 'url) (fx+ depth 1))
           (when titled?
             (emit! t t-end (faces-of-role 'title) (fx+ depth 1)))
           (mark! limit e)
           (if (and titled? (fx>= (fx- t-end t) 2))
               (values 'inline d d-end (fx+ t 1) (fx- t-end 1) #f #f)
               (values 'inline d d-end #f #f #f #f)))]
        [(char-at? l #\])
         (reference-tail! l e)
         (cond
           [(and (char-at? (fx+ l 1) #\[) (char-at? (fx- e 1) #\]) (fx>= (fx- e l) 3))
            (values (if (fx= (fx- e l) 3) 'collapsed 'full) #f #f #f #f (fx+ l 2) (fx- e 1))]
           [(fx= e (fx+ l 1)) (values 'shortcut #f #f #f #f #f #f)]
           [else (values #f #f #f #f #f #f #f)])]
        [else (values #f #f #f #f #f #f #f)]))

    ;; As markdown-mode's markdown-reference-face, a full reference's label
    ;; is apart from the brackets around it.
    (define (reference-tail! l e)
      (if (and (char-at? (fx+ l 1) #\[) (char-at? (fx- e 1) #\]) (fx> (fx- e l) 3))
          (begin
            (mark! l (fx+ l 2))
            (mark-as! 'markup-reference (fx+ l 2) (fx- e 1))
            (mark! (fx- e 1) e))
          (mark! l e)))

    (define (atx-hashes s first)
      (let* ([text-start (escape-start first)]
             [hashes-end (let back ([i text-start]) (if (and (fx> i s) (blank? (string-ref text (fx- i 1)))) (back (fx- i 1)) i))]
             [hashes (let back ([i hashes-end]) (if (and (fx> i s) (char-at? (fx- i 1) #\#)) (back (fx- i 1)) i))])
        (values hashes hashes-end)))

    ;; md4c gives a heading no record of its kind; one with a # run before
    ;; its text is ATX, since a setext heading's text may itself start
    ;; with #.
    (define (setext-underline b)
      (let ([first (first-start (markdown-heading-inlines b))])
        (and first
             (let-values ([(hashes hashes-end) (atx-hashes (markdown-block-start b) first)])
               (and (fx= hashes hashes-end)
                    (let ([u (next-line text (line-end text (last-end (markdown-heading-inlines b)) n) n)])
                      (and (fx< u (markdown-block-end b)) u)))))))

    (define (heading! b depth top?)
      (fluid-let ([in-heading? #t])
        (heading-body! b depth top?)))

    (define (heading-body! b depth top?)
      (let* ([s (markdown-block-start b)] [inlines (markdown-heading-inlines b)]
             [first (first-start inlines)] [last (last-end inlines)] [first-end (line-end text s n)] [underline (setext-underline b)]
             [level (markdown-heading-level b)] [heading-face (faces-of-role (vector-ref '#(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6) (fx- level 1)))])
        (define (record! point)
          (set! heading-ranges (cons (cons s (line-end text (or underline s) n)) heading-ranges))
          (set! headings
            (cons (vector level (heading-text inlines) (start-of s) (start-of point) top? (end-of (line-end text (or underline s) n))
                          (and underline #t) (start-of (if underline (line-start text (fx- underline 1)) s)))
                  headings)))
        ;; A heading's markers lie on its face, so they take its size.
        (define (heading-marker! a z)
          (emit! a z heading-face depth)
          (mark-as! 'markup-heading a z))
        (look! s (line-end text (or underline s) n) (list (cons 'line-face (car heading-face))))
        (cond
          [(not first)
           (let loop ([i s] [point #f])
             (if (fx< i first-end)
                 (if (char-at? i #\#)
                     (let ([r (run-end text i first-end #\#)]) (heading-marker! i r) (loop r (or point i)))
                     (loop (fx+ i 1) point))
                 (record! (or point s))))]
          [(and underline current-item (empty-item-line underline))
           => (lambda (u)
                (walk-inlines inlines depth)
                (empty-item! u))]
          [underline
           (let ([text-start (escape-start first)] [ue (line-end text underline n)])
             (record! text-start)
             (emit! text-start last heading-face depth)
             (walk-inlines inlines (fx+ depth 1))
             (let ([r (let skip ([i underline]) (if (and (fx< i ue) (or (blank? (string-ref text i)) (char=? (string-ref text i) #\>))) (skip (fx+ i 1)) i))])
               (when (and (fx< r ue) (memv (string-ref text r) '(#\= #\-))
                          (fx= (run-end text r ue (string-ref text r)) (trim-end text r ue)))
                 (heading-marker! r (trim-end text r ue)))))]
          [else
           (let-values ([(hashes hashes-end) (atx-hashes s first)])
             (record! hashes)
             (heading-marker! hashes hashes-end)
             (emit! (escape-start first) last heading-face depth)
             (walk-inlines inlines (fx+ depth 1))
             (let loop ([i last] [closed last])
               (cond
                 [(char-at? i #\#) (let ([r (run-end text i first-end #\#)]) (heading-marker! i r) (loop r r))]
                 [(and (fx< i first-end) (blank? (string-ref text i))) (loop (fx+ i 1) closed)]
                 [else (hide! hashes first-end 'line (cons hashes (escape-start first)) (cons last closed))])))])))

    (define (nth-line l k) (if (fx= k 0) l (nth-line (next-line text l n) (fx- k 1))))

    (define (fence-of s)
      (let ([first-end (line-end text s n)])
        (let find ([i s]) (cond [(fx>= i first-end) #f] [(memv (string-ref text i) '(#\` #\~)) i] [else (find (fx+ i 1))]))))

    (define (closing-fence b fence)
      (let* ([c (string-ref text fence)] [width (fx- (run-end text fence (line-end text fence n) c) fence)]
             [l (nth-line (line-start text (markdown-block-start b)) (fx+ (newlines (markdown-code-block-text b)) 1))]
             [le (line-end text l n)]
             [r (let skip ([i l]) (if (and (fx< i le) (or (blank? (string-ref text i)) (char=? (string-ref text i) #\>))) (skip (fx+ i 1)) i))]
             [r-end (run-end text r le c)])
        (and (fx< l (markdown-block-end b)) (fx>= (fx- r-end r) width) (fx= r-end (trim-end text r le))
             (cons r r-end))))

    ;; md4c ends every line of a code block's text with a line break, so
    ;; the text counts the block's lines.
    (define (code-end b)
      (let* ([s (markdown-block-start b)] [lines (newlines (markdown-code-block-text b))] [l (line-start text s)])
        (if (markdown-code-block-fenced? b)
            (let ([fence (fence-of s)])
              (cond
                [(not fence) (markdown-block-end b)]
                [(closing-fence b fence) => cdr]
                [else (line-end text (nth-line l lines) n)]))
            (line-end text (nth-line l (fxmax 0 (fx- lines 1))) n))))

    (define (code-block! b depth)
      (let* ([s (markdown-block-start b)] [e (code-end b)])
        (look! s e (list (cons 'line-face (face 'raw-block))))
        (set! codes (cons (cons s e) codes))
        (emit! s e (faces-of-role 'raw-block) depth)
        (when (markdown-code-block-fenced? b)
          (let ([fence (fence-of s)])
            (when fence
              (let* ([first-end (line-end text s n)] [c (string-ref text fence)] [fence-end (run-end text fence first-end c)]
                     [info-end (trim-end text fence-end (if (char-at? (fx- first-end 1) #\return) (fx- first-end 1) first-end))]
                     [word (skip-blanks text fence-end info-end)]
                     [word-end (let loop ([i word]) (if (and (fx< i info-end) (not (blank? (string-ref text i)))) (loop (fx+ i 1)) i))]
                     [rest (skip-blanks text word-end info-end)]
                     [closing (closing-fence b fence)])
                (mark! fence fence-end)
                (if closing
                    (hide! s e 'line (cons fence first-end) closing)
                    (hide! s e 'line (cons fence first-end)))
                (emit! word word-end (faces-of-role 'language) (fx+ depth 1))
                (emit! rest info-end (faces-of-role 'info) (fx+ depth 1))
                (when closing
                  (mark! (car closing) (cdr closing))
                  (when natively?
                    (let ([name (let ([written (fence-language text fence-end info-end)])
                                  (if (and (string=? written "") default-language) default-language written))])
                      (unless (string=? name "")
                        (code-language! b (next-line text s n) (line-start text (car closing)) name)))))))))))

    ;; A block's language reads the code md4c reads: each line without
    ;; the container's prefix and the fence's indentation. A line that is
    ;; not its code's line with a prefix, as where md4c widened a tab, is
    ;; no text to colour.
    (define (code-language! b start end name)
      (let loop ([l start] [lines (code-lines (markdown-code-block-text b))] [excluded '()])
        (cond
          [(fx>= l end)
           (when (fx< start end)
             (set! embedded
               (cons (list start end
                           (append (list (cons 'language name))
                                   (if (null? excluded) '() (list (cons 'excluded (reverse excluded))))
                                   (list (cons 'base (face 'code-block)))))
                     embedded)))]
          [(null? lines) #f]
          [else
           (let* ([e (line-end text l n)] [code (car lines)] [k (fx- (fx- e l) (string-length code))])
             (and (fx>= k 0) (string=? code (substring text (fx+ l k) e))
                  (loop (next-line text l n) (cdr lines)
                        (if (fx> k 0) (cons (cons (fx- l start) (fx- (fx+ l k) start)) excluded) excluded))))])))

    (define (code-lines code)
      (let loop ([i 0] [from 0] [acc '()])
        (cond
          [(fx= i (string-length code)) (reverse (if (fx< from i) (cons (substring code from i) acc) acc))]
          [(char=? (string-ref code i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring code from i) acc))]
          [else (loop (fx+ i 1) from acc)])))

    (define (html-end b)
      (line-end text (nth-line (line-start text (markdown-block-start b)) (fxmax 0 (fx- (newlines (markdown-html-block-text b)) 1))) n))

    ;; Each comment within the block runs from <!-- to the next --> or the
    ;; block's end, as md4c ends the block; markdown-mode's syntactic
    ;; comments may run on past it.
    (define (html-block! b depth)
      (let ([end (html-end b)])
        (set! html-ranges (cons (cons (markdown-block-start b) end) html-ranges))
        (let next ([i (markdown-block-start b)])
          (let ([open (let find ([i i]) (cond [(fx> (fx+ i 4) end) #f] [(string-at? i "<!--") i] [else (find (fx+ i 1))]))])
            (when open
              (let ([close (let find ([i (fx+ open 4)]) (cond [(fx> (fx+ i 3) end) end] [(string-at? i "-->") (fx+ i 3)] [else (find (fx+ i 1))]))])
                (emit! open close (faces-of-role 'comment) depth)
                (next close)))))
        (html-markup! (markdown-block-start b) end depth)))

    ;; markdown-mode's tag and entity patterns run over the whole buffer,
    ;; so an HTML block's tags and entities outside its comments are
    ;; coloured as in text. A quoted value ends at its line, and no tag holds
    ;; a < outside quotes, so a tag left open cannot make each later < read
    ;; to the block's end.
    (define (html-markup! from to depth)
      (let loop ([i from])
        (when (fx< i to)
          (cond
            [(string-at? i "<!--")
             (loop (let find ([j (fx+ i 4)]) (cond [(fx> (fx+ j 3) to) to] [(string-at? j "-->") (fx+ j 3)] [else (find (fx+ j 1))])))]
            [(and (char-at? i #\<)
                  (let ([c (if (char-at? (fx+ i 1) #\/) (fx+ i 2) (fx+ i 1))]) (and (fx< c to) (char-alphabetic? (string-ref text c)))))
             (let find ([j (fx+ i 1)] [open #f])
               (cond
                 [(fx>= j to) (loop (fx+ i 1))]
                 [(and open (line-break? (string-ref text j))) (loop (fx+ i 1))]
                 [open (find (fx+ j 1) (if (char=? (string-ref text j) open) #f open))]
                 [(memv (string-ref text j) '(#\" #\')) (find (fx+ j 1) (string-ref text j))]
                 [(char=? (string-ref text j) #\>) (tag! i (fx+ j 1) depth) (loop (fx+ j 1))]
                 [(char=? (string-ref text j) #\<) (loop j)]
                 [else (find (fx+ j 1) #f)]))]
            [(entity-end i to) => (lambda (e) (emit! i e (faces-of-role 'entity) depth) (loop e))]
            [else (loop (fx+ i 1))]))))

    (define (entity-end i to)
      (and (char-at? i #\&)
           (let* ([a (if (char-at? (fx+ i 1) #\#) (fx+ i 2) (fx+ i 1))]
                  [z (let run ([j a]) (if (and (fx< j to) (let ([c (string-ref text j)]) (or (char-alphabetic? c) (char-numeric? c)))) (run (fx+ j 1)) j))])
             (and (fx> z a) (fx< z to) (char=? (string-ref text z) #\;) (fx+ z 1)))))

    (define (prefix-quotes l)
      (let loop ([i l] [k 0])
        (if (fx< i n)
            (let ([c (string-ref text i)])
              (cond
                [(char=? c #\>) (loop (fx+ i 1) (fx+ k 1))]
                [(blank? c) (loop (fx+ i 1) k)]
                [else k]))
            k)))

    ;; md4c's range of a block runs over a link reference definition after
    ;; it, of which it gives no record, so a block's faces end where its
    ;; records do. A quote also holds each line its own > marks, such as a
    ;; last line with only >.
    (define (content-end b enclosing)
      (let ([s (markdown-block-start b)])
        (cond
          [(markdown-paragraph? b) (line-end text (or (last-end (markdown-paragraph-inlines b)) s) n)]
          [(markdown-heading? b) (line-end text (or (setext-underline b) s) n)]
          [(markdown-code-block? b) (code-end b)]
          [(markdown-html-block? b) (html-end b)]
          [(markdown-table? b) (line-end text (nth-line (line-start text s) (fx+ 1 (length (markdown-table-rows b)))) n)]
          [(or (markdown-quote? b) (markdown-admonition? b))
           (let* ([e (markdown-block-end b)] [children (block-children b)]
                  [inner (if (null? children) (line-end text s n) (content-end (car (last-pair children)) (fx+ enclosing 1)))])
             (let loop ([l (next-line text inner n)] [end inner])
               (if (and (fx< l e) (fx< l n))
                   (loop (next-line text l n) (if (fx> (prefix-quotes l) enclosing) (line-end text l n) end))
                   end)))]
          [(or (markdown-list? b) (markdown-item? b))
           (let ([children (block-children b)])
             (if (null? children) (line-end text s n) (content-end (car (last-pair children)) enclosing)))]
          [else (line-end text s n)])))

    (define (rule! b)
      (let* ([s (markdown-block-start b)] [end (trim-end text s (line-end text s n))])
        (set! rules (cons (cons s (markdown-block-end b)) rules))
        (when (fx> end s)
          (let* ([c (string-ref text (fx- end 1))]
                 [x (let back ([i end]) (if (and (fx> i s) (or (char-at? (fx- i 1) c) (blank? (string-ref text (fx- i 1))))) (back (fx- i 1)) i))])
            (mark-as! 'markup-rule (skip-blanks text x end) end)
            (draw-as! (skip-blanks text x end) end 'line '(markdown:%rule ()))))))

    ;; md4c starts a quote at its first line's start, before any list
    ;; marker there; its own > is the one after those of the quotes around
    ;; it.
    (define (quote-marker s enclosing)
      (let ([end (line-end text s n)])
        (let loop ([i (line-start text s)] [k enclosing])
          (cond
            [(fx>= i end) s]
            [(char=? (string-ref text i) #\>) (if (fx= k 0) i (loop (fx+ i 1) (fx- k 1)))]
            [else (loop (fx+ i 1) k)]))))

    ;; A lone - and blanks under an item's text is the empty item a list
    ;; command just inserted, as markdown-mode's markdown-regex-list reads
    ;; it, not a setext underline as md4c reads it, so the text does not
    ;; turn into a heading while the user is about to type the item.
    (define (empty-item-line u)
      (let* ([ue (line-end text u n)]
             [r (let skip ([i u]) (if (and (fx< i ue) (or (blank? (string-ref text i)) (char=? (string-ref text i) #\>))) (skip (fx+ i 1)) i))])
        (and (fx< (fx+ r 1) ue) (char=? (string-ref text r) #\-) (blank? (string-ref text (fx+ r 1)))
             (fx= (trim-end text r ue) (fx+ r 1))
             u)))

    (define (empty-item! u)
      (let* ([ue (line-end text u n)]
             [l (vector list-count u ue)]
             [item (vector item-count u (trim-end text u ue) #f #f #f current-item l)])
        (set! list-count (fx+ list-count 1))
        (set! lists (cons l lists))
        (set! item-count (fx+ item-count 1))
        (set! items (cons (cons u item) items))
        (set! empties (cons item empties))))

    ;; md4c opens a list for the items after the empty one, so the empty
    ;; item joins it when their markers stand in one column, as markdown-mode
    ;; reads the lines as one list.
    (define (join-empties!)
      (for-each
        (lambda (e)
          (let* ([u (vector-ref e 1)] [own (vector-ref e 7)] [next (next-line text u n)]
                 [l (find (lambda (l) (and (not (eq? l own)) (fx= (vector-ref l 1) next))) lists)]
                 [first (and l (exists (lambda (pair) (and (eq? (vector-ref (cdr pair) 7) l) (cdr pair))) (reverse items)))])
            (when (and first (vector-ref e 3) (vector-ref first 3)
                       (fx= (fx- (vector-ref e 3) u) (fx- (vector-ref first 3) next)))
              (vector-set! e 7 l)
              (vector-set! l 1 u))))
        empties))

    ;; The bars of the quotes around it are drawn by the outer quotes'
    ;; lines, so each depth is a face of its own.
    (define (quote-face enclosing)
      (let ([face (face 'blockquote)])
        (if (fx= enclosing 0)
            face
            (string->symbol (format "~a.~a" face (fxmin (fx+ enclosing 1) 3))))))

    ;; Found in the text, since md4c tells of one only where the dialect
    ;; has admonitions, and reads the line after its tag as the quote's. Its
    ;; bar is the line's own only where no quote is around it.
    (define (callout! marker e enclosing)
      (let* ([end (line-end text marker n)] [open (skip-blanks text (fx+ marker 1) end)]
             [name (fx+ open 2)] [name-end (let loop ([i name]) (if (and (fx< i end) (label-char? (string-ref text i))) (loop (fx+ i 1)) i))])
        (when (and (string-at? open "[!") (fx> name-end name) (char-at? name-end #\]))
          (let* ([kind (string-downcase (substring text name name-end))] [close (fx+ name-end 1)]
                 [role (cond [(assoc kind callout-roles) => cdr] [else 'callout])])
            (when (fx= enclosing 0) (look! marker e (list (cons 'line-face (face role)))))
            (look! open close (list (cons 'face (face role))))
            (draw-as! open close 'line (string-titlecase kind))))))

    (define (admonition-tag! marker)
      (let* ([end (line-end text marker n)] [open (skip-blanks text (fx+ marker 1) end)])
        (when (and (char-at? open #\[) (char-at? (fx+ open 1) #\!))
          (let find ([i (fx+ open 2)])
            (when (fx< i end)
              (if (char=? (string-ref text i) #\]) (mark! open (fx+ i 1)) (find (fx+ i 1))))))))

    (define (footnote-definition! d)
      (let ([s (markdown-footnote-definition-start d)] [e (markdown-footnote-definition-end d)])
        (when s
          (let find ([i (fx+ s 2)])
            (when (fx< i e)
              (if (char=? (string-ref text i) #\])
                  (labelled! 'markup-footnote s (fx+ s 2) i (if (char-at? (fx+ i 1) #\:) (fx+ i 2) (fx+ i 1)))
                  (find (fx+ i 1))))))
        (walk-inlines (markdown-footnote-definition-inlines d) 0)))

    (define (walk-block b depth top? enclosing)
      (cond
        [(markdown-paragraph? b)
         (let ([inlines (markdown-paragraph-inlines b)])
           ;; md4c gives no place to an image with no description.
           (when (and (fx= (length inlines) 1) (markdown-image? (car inlines)) (not (markdown-inline-start (car inlines))))
             (set! bare-images (cons (cons (markdown-block-start b) (markdown-image-src (car inlines))) bare-images)))
           (walk-inlines inlines depth))]
        [(markdown-heading? b) (heading! b depth top?)]
        [(markdown-code-block? b) (code-block! b depth)]
        [(markdown-html-block? b) (html-block! b depth)]
        [(or (markdown-quote? b) (markdown-admonition? b))
         (let ([marker (quote-marker (markdown-block-start b) enclosing)])
           (set! quotes (cons (cons (markdown-block-start b) (markdown-block-end b)) quotes))
           (emit! marker (content-end b enclosing) (faces-of-role 'blockquote) depth)
           (look! marker (content-end b enclosing) (list (cons 'line-face (quote-face enclosing))))
           (callout! marker (content-end b enclosing) enclosing)
           (when (markdown-admonition? b) (admonition-tag! marker))
           (for-each (lambda (c) (walk-block c (fx+ depth 1) #f (fx+ enclosing 1))) (block-children b)))]
        [(markdown-item? b)
         (let* ([box (markdown-item-task-start b)]
                [item (vector item-count (markdown-block-start b) (markdown-block-end b) #f #f box current-item current-list)])
           (when box
             (emit! box (fx+ box 3) (faces-of-role 'box) marker-depth)
             (set! boxes (cons (list box (fx+ box 3) '()) boxes)))
           (set! item-count (fx+ item-count 1))
           (set! items (cons (cons (markdown-block-start b) item) items))
           (fluid-let ([current-item item])
             (for-each (lambda (c) (walk-block c (fx+ depth 1) #f enclosing)) (block-children b))))]
        [(markdown-list? b)
         (let ([l (vector list-count (markdown-block-start b) (markdown-block-end b))])
           (set! list-count (fx+ list-count 1))
           (set! lists (cons l lists))
           (fluid-let ([current-list l])
             (for-each (lambda (c) (walk-block c depth #f enclosing)) (block-children b))))]
        [(markdown-table? b)
         (set! tables (cons (cons (markdown-block-start b) (fx+ 2 (length (markdown-table-rows b)))) tables))
         (when (and (fx= enclosing 0) (not current-item))
           (set! table-records (cons b table-records)))
         (fluid-let ([in-table? #t])
           (for-each (lambda (cell) (walk-inlines cell depth)) (markdown-table-header b))
           (for-each (lambda (row) (for-each (lambda (cell) (walk-inlines cell depth)) row)) (markdown-table-rows b)))]
        [(markdown-rule? b) (rule! b)]))

    (define text-starts #f)
    (define text-ends #f)

    (define code-span-starts #f)
    (define code-span-ends #f)
    (define code-starts #f)
    (define code-ends #f)

    (define (in-text? i) (within? text-starts text-ends i))

    (define (in-code? i) (within? code-starts code-ends i))

    (define (text-outside-code? i) (and (in-text? i) (not (within? code-span-starts code-span-ends i))))

    (define (scan! role s e) (set! scanned (cons (make-interval s e (faces-of-role role) marker-depth) scanned)))

    (define (labelled! role s label close e)
      (mark! s label)
      (mark-as! role label close)
      (mark! close e))

    ;; md4c gives a table's pipes and delimiter row no record; they are
    ;; what of its lines is not text.
    (define (table-markers!)
      (for-each
        (lambda (table)
          (let loop ([l (line-start text (car table))] [k 0])
            (when (and (fx< k (cdr table)) (fx< l n))
              (let* ([e (line-end text l n)]
                     [first (let skip ([i l]) (if (and (fx< i e) (or (blank? (string-ref text i)) (char=? (string-ref text i) #\>))) (skip (fx+ i 1)) i))])
                (if (fx= k 1)
                    (mark-as! 'markup-table first (trim-end text first e))
                    (do ([i first (fx+ i 1)]) ((fx= i e))
                      (when (and (char=? (string-ref text i) #\|) (not (in-text? i)))
                        (mark-as! 'markup-table i (fx+ i 1)))))
                (loop (next-line text l n) (fx+ k 1))))))
        tables))

    ;; markdown-mode colours an entity and a bare address of one of its
    ;; schemes in any text; md4c's own autolinks and links are left as
    ;; md4c read them, and an entity in a heading takes no face, as
    ;; markdown-mode's entity pattern does not override the heading's.
    (define (text-markup!)
      (let*-values ([(link-starts link-ends) (disjoint (map (lambda (l) (cons (car l) (cadr l))) links))]
                    [(heading-starts heading-ends) (disjoint heading-ranges)])
        (define (plain? i) (and (text-outside-code? i) (not (within? link-starts link-ends i))))
        (define (scheme-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\+ #\- #\.))))
        (define (address-end colon)
          (let run ([j (fx+ colon 1)])
            (if (and (fx< j n) (plain? j) (not (memv (string-ref text j) '(#\] #\tab #\newline #\return #\< #\> #\; #\space))))
                (run (fx+ j 1))
                j)))
        ;; Positions are tested against the indexes only where the text
        ;; could start an entity or an address, so a large buffer is read
        ;; once by character.
        (let loop ([i 0])
          (when (fx< i n)
            (let ([c (string-ref text i)])
              (cond
                [(and (char=? c #\&) (entity-end i n) (plain? i) (not (within? heading-starts heading-ends i)))
                 (let ([e (entity-end i n)]) (emit! i e (faces-of-role 'entity) (fx- marker-depth 1)) (loop e))]
                [(and (char-alphabetic? c) (not (and (fx> i 0) (scheme-char? (string-ref text (fx- i 1))))))
                 (let* ([colon (let run ([j i]) (if (and (fx< j n) (scheme-char? (string-ref text j))) (run (fx+ j 1)) j))]
                        [e (and (char-at? colon #\:) (member (substring text i colon) uri-types) (plain? i) (address-end colon))])
                   (if (and e (fx> e (fx+ colon 1)))
                       (let ([address (substring text i e)])
                         (set! links (cons (list i e (list (cons 'title address) (cons 'address address))) links))
                         (part! 'bare i e i e i e #f #f #f #f)
                         (emit! i e (faces-of-role 'link) 1)
                         (loop e))
                       (loop colon)))]
                [else (loop (fx+ i 1))]))))))

    ;; md4c reads a reference link whose label has no definition as text,
    ;; where markdown-mode's markdown-regex-link-reference reads a link,
    ;; whose definition C-c C-d adds; so text of that shape outside code
    ;; is one. markdown-mode's brackets may hold anything but ], so a [
    ;; left open would reach a later reference across paragraphs; here a
    ;; bracket's text ends at a blank line, and a later [ outside code
    ;; starts it again, as CommonMark pairs brackets.
    (define (undefined-references!)
      (let ([text? text-outside-code?])
        (define (blank-line-after? i)
          (let* ([j (if (and (char=? (string-ref text i) #\return) (char-at? (fx+ i 1) #\newline)) (fx+ i 2) (fx+ i 1))]
                 [k (skip-blanks text j n)])
            (or (fx>= k n) (line-break? (string-ref text k)))))
        (define (close-of i)
          (let find ([i i])
            (cond
              [(fx>= i n) #f]
              [(char=? (string-ref text i) #\]) i]
              [(and (char=? (string-ref text i) #\[) (text? i)) #f]
              [(and (line-break? (string-ref text i)) (blank-line-after? i)) #f]
              [else (find (fx+ i 1))])))
        (let loop ([i 0])
          (when (fx< i n)
            (let* ([open (and (char=? (string-ref text i) #\[) (text? i) (not (char-at? (fx+ i 1) #\^)) i)]
                   [close (and open (close-of (fx+ open 1)))]
                   [ref-close (and close (char-at? (fx+ close 1) #\[) (text? close) (text? (fx+ close 1)) (close-of (fx+ close 2)))])
              (cond
                [(and ref-close (text? ref-close))
                 (let ([start (if (and (char-at? (fx- open 1) #\!) (text? (fx- open 1))) (fx- open 1) open)] [end (fx+ ref-close 1)])
                   (part! (if (fx= ref-close (fx+ close 2)) 'collapsed 'full) start end
                          (fx+ open 1) close #f #f #f #f (fx+ close 2) ref-close)
                   (mark! start (fx+ open 1))
                   (emit! (fx+ open 1) close (faces-of-role 'link) 1)
                   (reference-tail! close end)
                   (loop end))]
                [close (loop (fx+ close 1))]
                [else (loop (fx+ i 1))]))))))

    ;; markdown-mode's alphabetic table sort leaves out what it hides:
    ;; markup, a link's address and title; so the job gives them on lines
    ;; that start with blanks and |, whether or not the faces are shown.
    (define (hidden-in-tables face-runs)
      (let ([hidden (append marker-faces (map face '(url title comment)))] [count (vector-length face-runs)])
        (define (hidden? run)
          (let ([f (cdr (car (caddr run)))]) (exists (lambda (h) (if (pair? f) (memq h f) (eq? h f))) hidden)))
        (let loop ([lines (reverse table-lines)] [i 0] [acc '()])
          (if (null? lines)
              (reverse acc)
              (let ([l (caar lines)] [e (cdar lines)])
                (let skip ([i i])
                  (if (and (fx< i count) (fx<= (cadr (vector-ref face-runs i)) l))
                      (skip (fx+ i 1))
                      (let take ([j i] [acc acc])
                        (if (and (fx< j count) (fx< (car (vector-ref face-runs j)) e))
                            (let ([run (vector-ref face-runs j)])
                              (take (fx+ j 1)
                                    (if (hidden? run) (cons (cons (fxmax l (car run)) (fxmin e (cadr run))) acc) acc)))
                            (loop (cdr lines) i acc))))))))))

    ;; markdown-mode's markdown-footnote-find-marker takes any [^label]
    ;; not followed by :, and md4c records a marker only when footnotes
    ;; are in the dialect and it has read the footnote's text, dropping a
    ;; footnote nothing outside it refers to; so every such [^label] is a
    ;; marker but where md4c read code or HTML or recorded the marker
    ;; itself.
    (define (pattern-markers!)
      (let*-values ([(starts ends) (disjoint (append html-ranges codes (map (lambda (m) (cons (vector-ref m 0) (vector-ref m 1))) markers)
                                                     (map (lambda (x) (cons (vector-ref x 1) (vector-ref x 2)))
                                                          (filter (lambda (x) (eq? (vector-ref x 0) 'code)) spans))))]
                    [(heading-starts heading-ends) (disjoint heading-ranges)])
        (let loop ([i 0])
          (when (fx< (fx+ i 2) n)
            (let ([close (and (char=? (string-ref text i) #\[) (char=? (string-ref text (fx+ i 1)) #\^) (not (within? starts ends i))
                              (let scan ([j (fx+ i 2)])
                                (cond
                                  [(fx>= j n) #f]
                                  [(char=? (string-ref text j) #\]) j]
                                  [(label-char? (string-ref text j)) (scan (fx+ j 1))]
                                  [else #f])))])
              (if (and close (not (char-at? (fx+ close 1) #\:)))
                  (begin
                    (set! markers (cons (vector i (fx+ close 1)) markers))
                    (unless (within? heading-starts heading-ends i) (labelled! 'markup-footnote i (fx+ i 2) close (fx+ close 1)))
                    (loop (fx+ close 1)))
                  (loop (fx+ i 1))))))))

    ;; md4c keeps no record of a link reference definition or of a
    ;; footnote no marker refers to, reads a definition with no address or
    ;; one after a paragraph line as text, and reads every footnote as text
    ;; without footnotes in the dialect; so a line shaped as
    ;; markdown-mode's markdown-regex-reference-definition or
    ;; markdown-regex-footnote-definition outside code is one, as
    ;; markdown-mode reads it.
    ;; markdown-mode finds references, footnotes and the counter's numbers
    ;; by three searches, so a line a definition's address takes is still
    ;; read for the other two; a reference search resumes after its match.
    (define (definitions from)
      (let loop ([l from] [references '()] [footnotes '()] [reach 0]
                 [seed (let front ([l 0] [seed 0])
                         (if (fx< l from) (front (next-line text l n) (max seed (or (footnote-number l (line-end text l n)) 0))) seed))])
        (if (fx>= l n)
            (values (reverse references) (reverse footnotes) seed)
            (let* ([e (line-end text l n)] [i (skip-blanks text l e)] [seed (max seed (or (footnote-number l e) 0))]
                   [close (and (fx<= (fx- i l) 3) (fx< i e) (char=? (string-ref text i) #\[) (not (in-code? i))
                               (let find ([j (fx+ i 1)])
                                 (cond
                                   [(fx>= (fx+ j 1) e) #f]
                                   [(char=? (string-ref text j) #\])
                                    (and (fx> j (fx+ i 1)) (char=? (string-ref text (fx+ j 1)) #\:) j)]
                                   [else (find (fx+ j 1))])))]
                   [label (and close (substring text (fx+ i 1) close))])
              (when (and (fx< i e) (char=? (string-ref text i) #\|))
                (set! table-lines (cons (cons l e) table-lines)))
              (cond
                [(not close) (loop (next-line text l n) references footnotes reach seed)]
                [(footnote-label? label (fx+ close 2) e)
                 (labelled! 'markup-footnote i (fx+ i 2) close (fx+ close 2))
                 (loop (next-line text l n) references
                       (cons (vector label l (skip-blanks text (fx+ close 2) e)) footnotes) reach seed)]
                [(fx< i reach) (loop (next-line text l n) references footnotes reach seed)]
                [else
                 ;; The pattern's white space after the colon takes line
                 ;; breaks, so the address may start on a later line.
                 (let*-values ([(url-start) (let skip ([j (fx+ close 2)])
                                              (if (and (fx< j n) (or (blank? (string-ref text j)) (line-break? (string-ref text j))))
                                                  (skip (fx+ j 1))
                                                  j))]
                               [(url-end end title) (definition-url url-start (line-end text url-start n))])
                   (labelled! 'markup-reference i (fx+ i 1) close (fx+ close 2))
                   (emit! url-start url-end (faces-of-role 'url) 1)
                   (when title (emit! title (line-end text url-start n) (faces-of-role 'title) 1))
                   (loop (next-line text l n) (cons (vector label l end url-start url-end) references) footnotes (fxmax end url-end) seed))])))))

    ;; markdown-mode's markdown-footnote-counter starts from the largest
    ;; number of a line starting [^N]:, code and front matter included.
    (define (footnote-number l e)
      (and (fx< (fx+ l 1) e) (char=? (string-ref text l) #\[) (char=? (string-ref text (fx+ l 1)) #\^)
           (let scan ([j (fx+ l 2)])
             (cond
               [(fx>= (fx+ j 1) e) #f]
               [(and (char=? (string-ref text j) #\]) (char=? (string-ref text (fx+ j 1)) #\:))
                (let digits ([k (fx+ l 2)] [v 0])
                  (if (and (fx< k j) (char<=? #\0 (string-ref text k) #\9))
                      (digits (fx+ k 1) (+ (* v 10) (fx- (char->integer (string-ref text k)) (char->integer #\0))))
                      v))]
               [(label-char? (string-ref text j)) (scan (fx+ j 1))]
               [else #f]))))

    (define (footnote-label? label after e)
      (and (char=? (string-ref label 0) #\^)
           (for-all label-char? (cdr (string->list label)))
           (or (fx= after e) (blank? (string-ref text after)))))

    ;; markdown-regex-reference-definition's URL is the shortest text
    ;; after which only white space, or a space and a "title", ends the
    ;; line. Its white space takes line breaks too, so a definition with
    ;; no title ends at the last line end that white space reaches.
    (define (definition-url url-start e)
      (let ([title (and (fx> e url-start) (char=? (string-ref text (fx- e 1)) #\")
                        (let back ([j (fx- e 2)])
                          (cond
                            [(fx< j url-start) #f]
                            [(char=? (string-ref text j) #\") (and (fx> j url-start) (char=? (string-ref text (fx- j 1)) #\space) j)]
                            [else (back (fx- j 1))])))])
        (let ([url-end (let back ([j (if title (fx- title 1) e)])
                         (if (and (fx> j url-start) (blank? (string-ref text (fx- j 1)))) (back (fx- j 1)) j))])
          (values url-end
                  (if title
                      e
                      (let run ([i url-end] [last-end e])
                        (cond
                          [(fx= i n) n]
                          [(or (blank? (string-ref text i)) (line-break? (string-ref text i)))
                           (run (fx+ i 1) (if (char=? (string-ref text i) #\newline) i last-end))]
                          [else last-end])))
                  title))))

    ;; Only as many markers as md4c's quotes and items, and none in md4c's
    ;; text, so the scan cannot disagree with the parse.
    (define (scan-prefix! line quotes-in items-here)
      (let loop ([i line] [quotes-in quotes-in] [items-here items-here])
        (let ([i (skip-blanks text i n)])
          (when (and (fx< i n) (not (line-break? (string-ref text i))) (not (in-text? i)))
            (cond
              [(and (fx> quotes-in 0) (char=? (string-ref text i) #\>))
               (scan! 'markup-quote i (fx+ i 1))
               (let ([end (if (and (fx< (fx+ i 1) n) (char=? (string-ref text (fx+ i 1)) #\space)) (fx+ i 2) (fx+ i 1))])
                 (hide! i end 'line (cons i end)))
               (loop (fx+ i 1) (fx- quotes-in 1) items-here)]
              [(and (pair? items-here) (list-marker-end text i n))
               => (lambda (m)
                    (when (or (fx= m n) (blank? (string-ref text m)) (line-break? (string-ref text m)))
                      (scan! 'markup-list i m)
                      (vector-set! (cdar items-here) 3 i)
                      (vector-set! (cdar items-here) 4 m)
                      (loop m quotes-in (cdr items-here))))])))))

    (define (scan-lines! quotes items)
      (let ([lines (merge-lines (quote-lines quotes) (map car items))])
        (let loop ([lines lines] [pending quotes] [open '()] [items items])
          (unless (null? lines)
            (let* ([line (car lines)]
                   [opened (let more ([pending pending] [open open])
                             (if (and (pair? pending) (fx<= (caar pending) line))
                                 (more (cdr pending) (cons (car pending) open))
                                 (cons pending open)))]
                   [pending (car opened)]
                   [open (filter (lambda (q) (fx< line (cdr q))) (cdr opened))]
                   [items (let drop ([items items]) (if (and (pair? items) (fx< (caar items) line)) (drop (cdr items)) items))]
                   [here (let take ([items items]) (if (and (pair? items) (fx= (caar items) line)) (cons (car items) (take (cdr items))) '()))])
              (scan-prefix! line (length open) here)
              (loop (cdr lines) pending open (list-tail items (length here))))))))

    (define (quotes-end l e)
      (let loop ([i l])
        (let ([j (skip-blanks text i e)])
          (if (and (fx< j e) (char=? (string-ref text j) #\>) (not (in-text? j)))
              (loop (if (char-at? (fx+ j 1) #\space) (fx+ j 2) (fx+ j 1)))
              i))))

    (define (table-looks!)
      (for-each
        (lambda (b)
          (let* ([rows (markdown-table-rows b)] [count (length rows)] [start (line-start text (markdown-block-start b))]
                 [end (line-end text (nth-line start (fx+ count 1)) n)])
            (when (and (fx<= count most-table-rows) (fx<= (fx- end start) most-table-text))
              (let* ([alignments (markdown-table-alignments b)] [seen '()] [elements '()] [placed? #t]
                     [cell (lambda (inlines place)
                             (let ([pieces (list (cons place place))])
                               (let ([content (cell-datums inlines start #f
                                                (lambda (s e) (if s (set! pieces (cons (cons s e) pieces)) (set! placed? #f)))
                                                (lambda (s e) (when s (set! elements (cons (cons (fx- s start) (fx- e start)) elements)))) '())])
                                 (set! seen
                                   (cons (map (lambda (x) (cons (fx- (car x) start) (fx- (cdr x) start)))
                                              (list-sort (lambda (x y) (fx< (car x) (car y))) (reverse pieces)))
                                         seen))
                                 (cons* 'markdown:%placed (list (cons 'offset (fx- place start))) content))))]
                     [row (lambda (k l cells header?)
                            (cons* 'rich-text:table-row (list (cons 'key k))
                              (let loop ([cells cells] [alignments alignments] [places (cell-places l)] [i 0])
                                (if (or (null? cells) (null? alignments))
                                    '()
                                    (cons (list 'rich-text:table-cell
                                                (append (list (cons 'key i)) (if header? '((header . #t)) '())
                                                        (if (car alignments) (list (cons 'align (car alignments))) '()))
                                                (cell (car cells) (if (pair? places) (car places) (line-end text l n))))
                                          (loop (cdr cells) (cdr alignments) (if (pair? places) (cdr places) '()) (fx+ i 1)))))))])
                (let* ([header (row 0 start (markdown-table-header b) #t)]
                       [rows (let loop ([rows rows] [k 1] [l (nth-line start 2)])
                               (if (null? rows) '() (cons (row k l (car rows) #f) (loop (cdr rows) (fx+ k 1) (next-line text l n)))))])
                  (when placed?
                    (set! drawn-tables
                      (cons (list start end
                                  (list (cons 'hidden
                                          (list 'markdown:%table '()
                                            (cons* 'rich-text:table (list (cons 'columns (length alignments))) header rows)))
                                        (cons 'seen (list-sort (lambda (a b) (fx< (caar a) (caar b))) seen)) (cons 'elements elements)))
                            drawn-tables))))))))
        table-records))

    (define (cell-places l)
      (let* ([e (trim-end text l (line-end text l n))] [first (skip-blanks text l e)])
        (let loop ([from (if (char-at? first #\|) (fx+ first 1) first)])
          (if (fx>= from e)
              '()
              (let* ([s (skip-blanks text from e)]
                     [bar (let find ([i s]) (cond [(fx= i e) e] [(and (char=? (string-ref text i) #\|) (not (in-text? i)) (not (escaped? i))) i] [else (find (fx+ i 1))]))])
                (cons (if (fx= s bar) (fxmin s (fx+ from 1)) s) (loop (fx+ bar 1))))))))

    ;; Rows that are no table yet, as while one is typed, or that md4c reads
    ;; as a paragraph's text, line up only in the code font.
    (define (table-rows-looks!)
      (let ([done (make-eqv-hashtable)])
        (for-each
          (lambda (t)
            (let ([first (line-start text (car t))])
              (let loop ([l first] [k (cdr t)] [end first])
                (if (and (fx> k 0) (fx< l n))
                    (begin (hashtable-set! done l #t) (loop (next-line text l n) (fx- k 1) (line-end text l n)))
                    ;; From past the quotes' >, so that it is inside their
                    ;; faces.
                    (look! (fxmax (car t) (quotes-end first (line-end text first n))) end fixed)))))
          tables)
        (let loop ([l 0])
          (when (fx< l n)
            (let* ([e (line-end text l n)] [i (skip-blanks text (quotes-end l e) e)] [z (trim-end text i e)])
              (when (and (fx< (fx+ i 1) z) (char-at? i #\|) (char-at? (fx- z 1) #\|) (not (hashtable-ref done l #f)) (not (in-code? i)))
                (look! i z fixed)))
            (loop (next-line text l n))))))

    (define (escaped? i) (and (char-at? (fx- i 1) #\\) (not (escaped? (fx- i 1)))))

    ;; SHOWN! is told each stretch of the text that the cell shows, and
    ;; WHOLE! each that holds markup it does not show.
    (define (cell-datums inlines start code? shown! whole! acc)
      (fold-right
        (lambda (x acc)
          (cond
            [(markdown-text? x)
             (let* ([s (markdown-inline-start x)] [shown (markdown-text-string x)] [shown (if code? (bars-unescaped shown) shown)])
               (when (and s (not code?) (escaped? s)) (whole! (fx- s 1) (fx+ s 1)))
               (if s (append (placed-text shown s (markdown-inline-end x) start shown! whole!) acc) (cons shown acc)))]
            [(markdown-line-break? x) (cons " " acc)]
            [(and (markdown-span? x)
                  (assq (markdown-span-kind x) '((emphasis . rich-text:emphasis) (strong . rich-text:strong) (strikethrough . rich-text:strikethrough)
                                                 (code . rich-text:code) (underline . rich-text:underline))))
             => (lambda (kind)
                  (whole! (markdown-inline-start x) (markdown-inline-end x))
                  (cons (cons* (cdr kind) '() (cell-datums (markdown-span-inlines x) start (eq? (markdown-span-kind x) 'code) shown! whole! '())) acc))]
            ;; Placed at its own start, so that a press on it finds the
            ;; keys the text has there.
            [(markdown-link? x)
             (let ([s (markdown-inline-start x)] [inside (cell-datums (markdown-link-inlines x) start #f shown! whole! '())])
               (whole! s (markdown-inline-end x))
               (if s
                   (cons (cons* 'markdown:%placed (list (cons 'offset (fx- s start)) (cons 'address (markdown-link-href x))) inside) acc)
                   (append inside acc)))]
            [(markdown-image? x)
             (whole! (markdown-inline-start x) (markdown-inline-end x))
             (cell-datums (markdown-image-inlines x) start #f shown! whole! '())
             (cons (list 'markdown:%picture (list (cons 'alt (heading-text (markdown-image-inlines x))))) acc)]
            ;; What shows as its text outside a table, as HTML, a wiki link, a
            ;; footnote's marker or x^2^, does in a cell; the table is not
            ;; drawn where md4c gives one no place, or the cell would leave it
            ;; out unsaid.
            [else
             (let ([s (markdown-inline-start x)] [e (markdown-inline-end x)])
               (shown! s e)
               (if s (cons (list 'markdown:%words (list (cons 'offset (fx- s start))) (substring text s e)) acc) acc))]))
        acc inlines))

    ;; SHOWN, which md4c made of the text from S to E, in pieces that each
    ;; stand character for character for their text, but for an entity's
    ;; character and what cannot be matched.
    (define (placed-text shown s e start shown! whole!)
      (define (piece from to at end as-written?)
        (if (fx= from to)
            '()
            (begin
              (shown! at end)
              (list (list 'markdown:%words (cons (cons 'offset (fx- at start)) (if as-written? '() (list (cons 'end (fx- end start)))))
                          (substring shown from to))))))
      (let ([count (string-length shown)])
        ;; In code an entity is its characters.
        (define (entity-shown i j)
          (and (not (and (fx< (fx+ i 1) count) (char=? (string-ref shown (fx+ i 1)) (string-ref text (fx+ j 1)))))
               (entity-end j e)))
        (let loop ([i 0] [j s] [from 0] [at s])
          (define (run) (piece from i at j #t))
          (cond
            [(fx= i count) (run)]
            [(fx>= j e) (append (run) (piece i count j e #f))]
            [(entity-shown i j) =>
             (lambda (z) (append (run) (piece i (fx+ i 1) j z #f) (loop (fx+ i 1) z (fx+ i 1) z)))]
            [(char=? (string-ref shown i) (string-ref text j)) (loop (fx+ i 1) (fx+ j 1) from at)]
            [(and (char-at? j #\\) (fx< (fx+ j 1) e) (char=? (string-ref shown i) (string-ref text (fx+ j 1))))
             (whole! j (fx+ j 2))
             (append (run) (loop (fx+ i 1) (fx+ j 2) i (fx+ j 1)))]
            [else (append (run) (piece i count j e #f))]))))

    ;; Only a picture with a line to itself is drawn: another would part
    ;; the lines it is among, so it is its description.
    (define (image-looks!)
      (for-each
        (lambda (image)
          (let* ([l (line-start text (car image))] [end (line-end text l n)] [s (skip-blanks text (quotes-end l end) end)])
            (when (string-at? s "![](") (set! images (cons (vector s (trim-end text s end) (cdr image) "") images)))))
        bare-images)
      (filter values
        (map (lambda (image)
               (let* ([s (vector-ref image 0)] [e (vector-ref image 1)] [address (vector-ref image 2)] [alt (vector-ref image 3)]
                      [l (line-start text s)] [end (line-end text s n)]
                      [own? (and (fx= s (skip-blanks text (quotes-end l end) end)) (fx= e (trim-end text s end)))])
                 (if own?
                     (draw-as! s e 'line `(markdown:%picture ((alt . ,alt) (address . ,address))) '(below . #t))
                     (draw-as! s e 'touching (list 'markdown:%picture (list (cons 'alt alt)))))
                 (and own? address)))
             (reverse images))))

    ;; What stands before a list line's text is in the code font, whose
    ;; columns its wrapped rows start at.
    (define (list-looks!)
      (let ([text-starts (make-eqv-hashtable)] [narrower (make-eqv-hashtable)])
        (define (columns from to)
          (let loop ([i from] [c 0])
            (cond [(fx= i to) c] [(char=? (string-ref text i) #\tab) (loop (fx+ i 1) (fx* 4 (fx+ (fxquotient c 4) 1)))] [else (loop (fx+ i 1) (fx+ c 1))])))
        (for-each
          (lambda (pair)
            (let* ([item (cdr pair)] [marker (vector-ref item 3)] [box (vector-ref item 5)])
              (when marker
                (let* ([l (line-start text marker)] [e (line-end text l n)] [t (skip-blanks text (if box (fx+ box 3) (vector-ref item 4)) e)]
                       [bullet? (memv (string-ref text marker) '(#\- #\* #\+))] [from (if bullet? marker box)])
                  (hashtable-update! text-starts l (lambda (old) (fxmax old t)) 0)
                  (cond
                    ;; It stands for the bullet too, and is as wide.
                    [box
                     (hashtable-set! narrower l (fx+ (hashtable-ref narrower l 0) (fx- (fx+ box 2) from)))
                     (draw-as! from (fx+ box 3) 'none (list 'markdown:%box (list (cons 'checked (not (char=? (string-ref text (fx+ box 1)) #\space))))))]
                    [bullet? (draw-as! marker (fx+ marker 1) 'touching '(markdown:%bullet ()))])))))
          items)
        (let-values ([(starts ends) (disjoint (map (lambda (l) (cons (vector-ref l 1) (vector-ref l 2))) lists))])
          (let next ([k 0])
            (when (fx< k (fxvector-length starts))
              (let loop ([l (line-start text (fxvector-ref starts k))])
                (when (and (fx< l (fxvector-ref ends k)) (fx< l n))
                  (let* ([e (line-end text l n)] [from (quotes-end l e)]
                         [to (or (hashtable-ref text-starts l #f) (if (in-code? (fx- e 1)) from (skip-blanks text from e)))])
                    (when (fx< from to)
                      (look! from to `((face . ,(face 'fixed-pitch)) (wrap-indent . ,(fx- (columns from to) (hashtable-ref narrower l 0))))))
                    (loop (next-line text l n)))))
              (next (fx+ k 1)))))))

    (define (quote-lines quotes)
      (let loop ([quotes quotes] [reached 0] [acc '()])
        (if (null? quotes)
            (reverse acc)
            (let ([s (caar quotes)] [e (cdar quotes)])
              (let lines ([l (line-start text (fxmax s reached))] [acc acc])
                (if (and (fx< l e) (fx< l n))
                    (lines (next-line text l n) (if (and (pair? acc) (fx>= (car acc) l)) acc (cons l acc)))
                    (loop (cdr quotes) (fxmax reached l) acc)))))))

    (define (merge-lines a b)
      (cond
        [(null? a) b]
        [(null? b) a]
        [(fx< (car a) (car b)) (cons (car a) (merge-lines (cdr a) b))]
        [(fx< (car b) (car a)) (cons (car b) (merge-lines a (cdr b)))]
        ;; Two items can start on one line, as in > - - x.
        [else (merge-lines a (cdr b))]))

    (define (front-matter! s1 e1 s2 e2)
      (let ([fm '()])
        (define (add! s e faces) (when (fx< s e) (set! fm (cons (make-interval s e faces 0) fm))))
        (add! s1 e1 markup)
        (look! s1 e2 fixed)
        (let loop ([l (next-line text e1 n)])
          (when (fx< l s2)
            (let* ([e (line-end text l n)] [parts (metadata-line text l e)])
              (when parts
                (let-values ([(key colon value end) (apply values parts)])
                  (add! key colon (faces-of-role 'key))
                  (add! colon value markup)
                  (add! value end (faces-of-role 'value))))
              (loop (next-line text l n)))))
        (add! s2 e2 markup)
        (when (and front-matter-natively? (fx< (next-line text e1 n) s2))
          (set! embedded
            (cons (list (next-line text e1 n) s2 (list (cons 'language (if (string=? (substring text s1 e1) "---") "yaml" "toml"))))
                  embedded)))
        (reverse fm)))

    (let-values ([(matter source)
                  (call-with-values
                    (lambda () (if front-matter? (front-matter text n) #f))
                    (case-lambda
                      [(none) (values '() text)]
                      [(s1 e1 s2 e2) (values (front-matter! s1 e1 s2 e2) (blanked text e2))]))])
      (for-each
        (lambda (r) (if (markdown-footnote-definition? r) (footnote-definition! r) (walk-block r 0 #t 0)))
        (markdown-parse source (flag-set flags)))
      (let-values ([(starts ends) (range-index texts car cdr)])
        (set! text-starts starts)
        (set! text-ends ends))
      (let-values ([(starts ends) (range-index (filter (lambda (x) (eq? (vector-ref x 0) 'code)) spans)
                                               (lambda (x) (vector-ref x 1)) (lambda (x) (vector-ref x 2)))])
        (set! code-span-starts starts)
        (set! code-span-ends ends))
      (let-values ([(starts ends) (range-index codes car cdr)])
        (set! code-starts starts)
        (set! code-ends ends))
      (scan-lines! (reverse quotes) (reverse items))
      (join-empties!)
      (list-looks!)
      (undefined-references!)
      (pattern-markers!)
      (table-markers!)
      (text-markup!)
      (table-looks!)
      (table-rows-looks!)
      (let*-values ([(pictures) (image-looks!)]
                    [(links) (list-sort (lambda (a b) (fx< (car a) (car b))) (reverse links))]
                    [(references footnotes seed) (definitions (if (null? matter) 0 (next-line text (interval-end (car (last-pair matter))) n)))]
                    [(face-runs) (runs matter tree scanned
                                   (append marker-faces (map face '(url title))) (map face '(link strikethrough)))])
        (values (list face-runs
                      (list->vector links)
                      (list->vector (reverse boxes))
                      (literal-spans matter codes spans)
                      (list->vector (list-sort (lambda (a b) (fx< (car a) (car b))) embedded))
                      (sorted-by car (made-order hidings))
                      (sorted-by car (made-order looks))
                      (sorted-by car (list->vector drawn-tables)))
                (vector (end-of n) (list->vector (reverse headings))
                        (list->vector
                          (map (lambda (pair)
                                 (let ([item (cdr pair)])
                                   (vector (start-of (vector-ref item 1)) (end-of (vector-ref item 2))
                                           (and (vector-ref item 3) (start-of (vector-ref item 3)))
                                           (and (vector-ref item 4) (start-of (vector-ref item 4)))
                                           (and (vector-ref item 5) (start-of (vector-ref item 5)))
                                           (let ([parent (vector-ref item 6)]) (and parent (vector-ref parent 0)))
                                           (let ([l (vector-ref item 7)]) (and l (vector-ref l 0))))))
                               (reverse items)))
                        (list->vector
                          (map (lambda (l)
                                 (vector (start-of (vector-ref l 1)) (end-of (vector-ref l 2))))
                               (reverse lists)))
                        (ranges codes start-of end-of)
                        (ranges rules start-of end-of)
                        (list->vector
                          (map (lambda (x)
                                 (vector (vector-ref x 0) (start-of (vector-ref x 1)) (end-of (vector-ref x 2))
                                         (start-of (vector-ref x 3)) (end-of (vector-ref x 4))))
                               (reverse spans)))
                        (list->vector
                          (map (lambda (d)
                                 (vector (vector-ref d 0) (start-of (vector-ref d 1)) (end-of (vector-ref d 2))
                                         (start-of (vector-ref d 3)) (end-of (vector-ref d 4))))
                               references))
                        (list->vector (map (lambda (x) (positions x start-of end-of)) (list-sort part<? parts)))
                        (list->vector
                          (map (lambda (f) (vector (vector-ref f 0) (start-of (vector-ref f 1)) (start-of (vector-ref f 2))))
                               footnotes))
                        (list->vector
                          (map (lambda (m)
                                 (vector (substring text (fx+ (vector-ref m 0) 1) (fx- (vector-ref m 1) 1))
                                         (start-of (vector-ref m 0)) (end-of (vector-ref m 1))))
                               (list-sort (lambda (a b) (fx< (vector-ref a 0) (vector-ref b 0))) markers)))
                        seed
                        (if (null? matter) #f (end-of (interval-end (car (last-pair matter)))))
                        (list->vector
                          (map (lambda (r) (cons (start-of (car r)) (end-of (cdr r))))
                               (list-sort (lambda (a b) (fx< (car a) (car b))) html-ranges)))
                        (list->vector
                          (map (lambda (r) (cons (start-of (car r)) (end-of (cdr r))))
                               (hidden-in-tables face-runs)))
                        (list front-matter? flags alias-first? uri-types)
                        (list->vector pictures))))))

  ;; A large file holds thousands of code spans, and the job's garbage
  ;; stops every thread to be collected, so the spans go straight into one
  ;; vector sorted in place rather than through lists appended and sorted.
  (define (literal-spans matter codes spans)
    (let* ([block '((literal . block))] [span '((literal . span))]
           [n (fold-left (lambda (k x) (if (eq? (vector-ref x 0) 'code) (fx+ k 1) k))
                         (fx+ (if (null? matter) 0 1) (length codes)) spans)]
           [v (make-vector n)] [k 0])
      (define (add! s) (vector-set! v k s) (set! k (fx+ k 1)))
      (unless (null? matter) (add! (list 0 (interval-end (car (last-pair matter))) block)))
      (for-each (lambda (r) (add! (list (car r) (cdr r) block))) codes)
      (for-each (lambda (x) (when (eq? (vector-ref x 0) 'code) (add! (list (vector-ref x 1) (vector-ref x 2) span)))) spans)
      (vector-sort! (lambda (a b) (fx< (car a) (car b))) v)
      v))

  ;; The anchors are read from the buffer's own reading of the text, not
  ;; from md4c's headings, which take an empty item's - line for a setext
  ;; underline where the buffer does not.
  (define (heading-anchors text reading)
    (unless (string? text)
      (assertion-violation 'heading-anchors "not a string" text))
    (unless (and (list? reading) (fx= (length reading) 5))
      (assertion-violation 'heading-anchors "not a reading" reading))
    (let-values ([(layers data) (apply read-text text (string-length text) (append reading (list #f #f #f values values)))])
      (github-slugs (map (lambda (h) (vector-ref h 1)) (vector->list (vector-ref data 1))))))

  (define (part<? a b) (fx< (vector-ref a 1) (vector-ref b 1)))

  (define (positions part start-of end-of)
    (let ([v (vector-copy part)])
      (let loop ([i 1])
        (when (fx< i (vector-length v))
          (let ([p (vector-ref v i)])
            (when p (vector-set! v i ((if (fxodd? i) start-of end-of) p))))
          (loop (fx+ i 1))))
      v))

  (define (disjoint ranges)
    (let loop ([ranges (list-sort (lambda (a b) (fx< (car a) (car b))) ranges)] [starts '()] [ends '()])
      (cond
        [(null? ranges) (values (list->fxvector (reverse starts)) (list->fxvector (reverse ends)))]
        [(and (pair? ends) (fx< (caar ranges) (car ends)))
         (loop (cdr ranges) starts (cons (fxmax (car ends) (cdar ranges)) (cdr ends)))]
        [else (loop (cdr ranges) (cons (caar ranges) starts) (cons (cdar ranges) ends))])))

  ;; Only for ranges sorted by start and apart, as text records, code
  ;; spans and code blocks are.
  (define (within? starts ends i)
    (let loop ([lo 0] [hi (fx- (fxvector-length starts) 1)])
      (and (fx<= lo hi)
           (let ([mid (fxsrl (fx+ lo hi) 1)])
             (cond
               [(fx< i (fxvector-ref starts mid)) (loop lo (fx- mid 1))]
               [(fx>= i (fxvector-ref ends mid)) (loop (fx+ mid 1) hi)]
               [else #t])))))

  (define (ranges pairs start-of end-of)
    (list->vector (map (lambda (r) (cons (start-of (car r)) (end-of (cdr r)))) (reverse pairs))))

  ;; The walk conses newest first, and the stable sorts that follow need
  ;; the order it made things in.
  (define (made-order items)
    (let ([v (make-vector (length items))])
      (let loop ([l items] [k (fx- (vector-length v) 1)])
        (unless (null? l)
          (vector-set! v k (car l))
          (loop (cdr l) (fx- k 1))))
      v))

  (define (sorted-by start v)
    (if (let sorted? ([k 1])
          (or (fx>= k (vector-length v))
              (and (fx<= (start (vector-ref v (fx- k 1))) (start (vector-ref v k))) (sorted? (fx+ k 1)))))
        v
        (vector-sort (lambda (a b) (fx< (start a) (start b))) v)))

  ;; Footnote definitions are walked after the blocks, so their text
  ;; comes out of order.
  (define (range-index ranges start end)
    (let* ([v (sorted-by start (made-order ranges))] [n (vector-length v)]
           [starts (make-fxvector n)] [ends (make-fxvector n)])
      (do ([k 0 (fx+ k 1)]) ((fx= k n) (values starts ends))
        (fxvector-set! starts k (start (vector-ref v k)))
        (fxvector-set! ends k (end (vector-ref v k))))))

  ;; A face drawn around another's element decorates it, so a run whose
  ;; innermost face is PLAIN, such as a marker or an address inside a
  ;; link's text, drops the DECORATIONS, a link's underline or a strike.
  (define (faces-of active plain decorations)
    (let ([all (let loop ([active active] [acc '()])
                 (if (null? active)
                     (reverse acc)
                     (loop (cdr active)
                           (fold-left (lambda (acc f) (if (memq f acc) acc (cons f acc))) acc (interval-faces (car active))))))])
      (if (and (pair? active) (memq (car (interval-faces (car active))) plain))
          (remp (lambda (f) (memq f decorations)) all)
          all)))

  ;; active is ordered deepest first and, among intervals of one depth,
  ;; newest first, the order faces-of reads faces in.
  (define (runs matter tree scanned plain decorations)
    ;; A quote's face starts at its marker, after the start of a code block
    ;; md4c gives inside it on the same line; the sort is stable, so the
    ;; walk's order holds among intervals that start together.
    (let ([made (sorted-by interval-start (made-order tree))] [markers (made-order scanned)]
          [values-of (make-hashtable equal-hash equal?)] [found (cons #f (make-eq-hashtable))]
          [head (list #f)] [p 0] [active '()])
      (define tail head)
      (define last-run #f)
      (define (value-of faces)
        (or (hashtable-ref values-of faces #f)
            (let ([v (list (cons 'face (if (null? (cdr faces)) (car faces) faces)))])
              (hashtable-set! values-of faces v)
              v)))
      (define (active-value)
        (let loop ([node found] [is active])
          (if (null? is)
              (or (car node)
                  (let ([v (value-of (faces-of active plain decorations))])
                    (set-car! node v)
                    v))
              (let ([key (interval-faces (car is))] [children (cdr node)])
                (loop (or (eq-hashtable-ref children key #f)
                          (let ([child (cons #f (make-eq-hashtable))])
                            (eq-hashtable-set! children key child)
                            child))
                      (cdr is))))))
      (define (run! a b)
        (when (and (fx< a b) (pair? active))
          (let ([value (active-value)])
            (if (and last-run (fx= (cadr last-run) a) (eq? (caddr last-run) value))
                (set-car! (cdr last-run) b)
                (let ([run (list a b value)])
                  (set-cdr! tail (list run))
                  (set! tail (cdr tail))
                  (set! last-run run))))))
      (define (drop-ended! m)
        (let loop ()
          (when (and (pair? active) (fx<= (interval-end (car active)) m))
            (set! active (cdr active))
            (loop)))
        (unless (null? active)
          (let loop ([before active])
            (let ([next (cdr before)])
              (unless (null? next)
                (if (fx<= (interval-end (car next)) m)
                    (begin (set-cdr! before (cdr next)) (loop before))
                    (loop next)))))))
      (define (enter! i)
        (let ([depth (interval-depth i)])
          (if (or (null? active) (fx<= (interval-depth (car active)) depth))
              (set! active (cons i active))
              (let loop ([before active])
                (if (or (null? (cdr before)) (fx<= (interval-depth (cadr before)) depth))
                    (set-cdr! before (cons i (cdr before)))
                    (loop (cdr before)))))))
      (define (advance! target)
        (let loop ()
          (if (null? active)
              (set! p target)
              (let ([m (fold-left (lambda (m i) (fxmin m (interval-end i))) (interval-end (car active)) (cdr active))])
                (if (fx<= m target)
                    (begin
                      (run! p m)
                      (set! p m)
                      (drop-ended! m)
                      (loop))
                    (begin (run! p target) (set! p target)))))))
      (define (take! i)
        (when (fx< (interval-start i) p)
          (assertion-violation 'markdown-highlight "an interval starts before the last" (interval-start i) p))
        (advance! (interval-start i))
        (enter! i))
      (for-each take! matter)
      (let loop ([a 0] [b 0])
        (let ([a? (fx< a (vector-length made))] [b? (fx< b (vector-length markers))])
          (cond
            [(and a? (or (not b?) (fx<= (interval-start (vector-ref made a)) (interval-start (vector-ref markers b)))))
             (take! (vector-ref made a))
             (loop (fx+ a 1) b)]
            [b? (take! (vector-ref markers b)) (loop a (fx+ b 1))])))
      (advance! (most-positive-fixnum))
      (list->vector (cdr head))))

  (define (make-highlight)
    (lambda (doc input edits)
      (let* ([text (document:text doc)] [n (string-length text)])
        (let-values ([(start-of end-of) (position-mapping doc n)])
          (apply read-text text n (append input (list start-of end-of))))))))
