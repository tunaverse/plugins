(library (mail html)
  (export clean-text clean-body
          html->blocks text->blocks blocks->text node-count link-address picture-address content-id
          &too-much too-much-condition? longest-html)
  (import (chezscheme) (html read) (html tree)
          (only (url) string->url url-scheme url->string percent-decode))

  (define (dropped? c)
    (or (memv c '(#\xad #\x34f #\x61c #\x180e #\x200b #\x200e #\x200f #\xfeff #\xfffc))
        (char<=? #\x202a c #\x202e)
        (char<=? #\x2060 c #\x206f)
        (char<=? #\xe0000 c #\xe007f)
        (eq? (char-general-category c) 'Cc)))

  (define longest 500)

  ;; A joiner shapes the letters and emoji it stands between, so it goes
  ;; only where nothing stands before it.
  (define (joiner? c) (memv c '(#\x200c #\x200d)))

  (define clean-text
    (case-lambda
      [(s) (clean-text s longest)]
      [(s most)
       (unless (string? s) (assertion-violation 'clean-text "not a string" s))
       (unless (and (fixnum? most) (fx> most 0)) (assertion-violation 'clean-text "not a positive number" most))
       (let-values ([(out done) (open-string-output-port)] [(end) (string-length s)])
         (let loop ([i 0] [written 0] [space? #f])
           (if (fx= i end)
               (done)
               (let ([c (string-ref s i)])
                 (cond
                   [(char-whitespace? c) (loop (fx+ i 1) written (fx> written 0))]
                   [(or (dropped? c) (and (joiner? c) (or space? (fx= written 0)))) (loop (fx+ i 1) written space?)]
                   [(fx> (fx+ written (if space? 2 1)) most)
                    (let ([text (done)])
                      (string-append (substring text 0 (fxmin written (fx- most 1))) "…"))]
                   [else
                    (when space? (put-char out #\space))
                    (put-char out c)
                    (loop (fx+ i 1) (fx+ written (if space? 2 1)) #f)])))))]))

  (define-condition-type &too-much &error make-too-much too-much-condition?)

  (define (too-much reason)
    (raise (condition (make-too-much) (make-who-condition 'html->blocks) (make-message-condition reason))))

  (define longest-html 500000)
  (define most-nodes 20000)
  (define most-cells 500)
  (define longest-cell 200)
  (define longest-row-line 120)
  (define deepest-tables 24)
  (define deepest-containers 8)

  ;; The page draws an inline node whole, however long, and a long one
  ;; holds every key back.
  (define longest-inline 1000)

  (define (address-of who s schemes)
    (unless (string? s) (assertion-violation who "not a string" s))
    (let ([url (string->url s)])
      (and url (member (url-scheme url) schemes) (url->string url))))

  (define (link-address s) (address-of 'link-address s '("http" "https" "mailto")))

  (define (picture-address s) (address-of 'picture-address s '("http" "https")))

  (define (content-id s)
    (unless (string? s) (assertion-violation 'content-id "not a string" s))
    (and (fx> (string-length s) 4) (string-ci=? "cid:" (substring s 0 4)) (percent-decode (substring s 4 (string-length s)))))

  (define (node-count blocks)
    (fold-left
      (lambda (n d)
        (cond
          [(string? d) n]
          [(vector? d) (fx+ n 1)]
          [else (fx+ n 1 (node-count (cddr d)))]))
      0 blocks))

  (define-record-type style
    (sealed #t)
    (fields bold? italic? underline? strike? code? href pre? align cited? containers tables))

  (define plain (make-style #f #f #f #f #f #f #f #f #f 0 0))

  (define-syntax with-style
    (lambda (x)
      (define names '(bold? italic? underline? strike? code? href pre? align cited? containers tables))
      (syntax-case x ()
        [(k s [field value] ...)
         (for-all (lambda (name) (memq name names)) (syntax->datum #'(field ...)))
         (let ([given (map cons (syntax->datum #'(field ...)) #'(value ...))])
           (with-syntax ([(new ...)
                          (map (lambda (name)
                                 (cond
                                   [(assq name given) => cdr]
                                   [else #`(#,(datum->syntax #'k (string->symbol (format "style-~a" name))) old)]))
                               names)])
             #'(let ([old s]) (make-style new ...))))])))

  (define-record-type converter
    (sealed #t)
    (fields picture link))

  (define-record-type block
    (sealed #t)
    (fields kind attributes content (mutable space?) chars line?))

  ;; Blocks and runs are kept last first, and the runs become a block of
  ;; the sink's kind once they end.
  (define-record-type sink
    (sealed #t)
    (fields (mutable blocks) (mutable runs) (mutable kind) (mutable attributes)))

  (define (new-sink) (make-sink '() '() 'rich-text:paragraph '()))

  (define (white? c) (memv c '(#\space #\tab #\newline #\return #\page)))

  (define (trimmed s)
    (let* ([n (string-length s)]
           [start (let loop ([i 0]) (if (and (fx< i n) (char<=? (string-ref s i) #\space)) (loop (fx+ i 1)) i))]
           [end (let loop ([i n]) (if (and (fx> i start) (char<=? (string-ref s (fx- i 1)) #\space)) (loop (fx- i 1)) i))])
      (substring s start end)))

  (define (index-of s c start end)
    (let loop ([i start])
      (cond [(fx= i end) #f] [(char=? (string-ref s i) c) i] [else (loop (fx+ i 1))])))

  (define (prefix? p s)
    (and (fx>= (string-length s) (string-length p)) (string=? p (substring s 0 (string-length p)))))

  (define (blank? s) (for-all char-whitespace? (string->list s)))

  (define (without-end s ends)
    (let loop ([i (string-length s)])
      (if (and (fx> i 0) (memv (string-ref s (fx- i 1)) ends)) (loop (fx- i 1)) (substring s 0 i))))

  (define (words s)
    (let loop ([i (string-length s)] [end (string-length s)] [found '()])
      (cond
        [(fx= i 0) (if (fx= end 0) found (cons (substring s 0 end) found))]
        [(char=? (string-ref s (fx- i 1)) #\space)
         (loop (fx- i 1) (fx- i 1) (if (fx= i end) found (cons (substring s i end) found)))]
        [else (loop (fx- i 1) end found)])))

  (define (whole s)
    (and s
         (let loop ([i 0] [n 0])
           (if (and (fx< i (string-length s)) (fx< i 5) (char<=? #\0 (string-ref s i) #\9))
               (loop (fx+ i 1) (fx+ (fx* n 10) (fx- (char->integer (string-ref s i)) 48)))
               (and (fx> i 0) (not (and (fx< i (string-length s)) (char=? (string-ref s i) #\%))) n)))))

  ;; A document copies an attribute's string for each node unless it is
  ;; immutable, and one long address can be the link of 20,000 nodes.
  (define (shared v) (if (string? v) (string->immutable-string v) v))

  (define (link-to link address) (shared (and address (link address))))

  (define (attribute el name)
    (let ([a (find (lambda (a) (and (not (html-attribute-namespace a)) (string=? (html-attribute-name a) name)))
                   (html-element-attributes el))])
      (and a (html-attribute-value a))))

  (define (lower-attribute el name) (let ([v (attribute el name)]) (and v (string-downcase v))))

  (define (class-holds? el part)
    (let ([c (attribute el "class")] [m (string-length part)])
      (and c
           (let ([last (fx- (string-length c) m)])
             (let loop ([i 0])
               (and (fx<= i last) (or (string=? part (substring c i (fx+ i m))) (loop (fx+ i 1)))))))))

  ;; An element's own style attribute, the last declaration first, which
  ;; is the one that holds.
  (define (declarations el)
    (let ([s (lower-attribute el "style")])
      (if (not s)
          '()
          (let ([n (string-length s)])
            (let loop ([i 0] [found '()])
              (let* ([end (or (index-of s #\; i n) n)] [colon (index-of s #\: i end)]
                     [found (if colon
                                (cons (cons (trimmed (substring s i colon)) (trimmed (substring s (fx+ colon 1) end))) found)
                                found)])
                (if (fx< end n) (loop (fx+ end 1) found) found)))))))

  (define (declared ds name) (let ([d (assoc name ds)]) (and d (cdr d))))

  (define (declared? ds name . starts)
    (let ([v (declared ds name)]) (and v (exists (lambda (start) (prefix? start v)) starts))))

  (define (no-length? v)
    (and v
         (or (member v '("0" "0.0"))
             (exists (lambda (start) (prefix? start v)) '("0 " "0p" "0%" "0!" "0e" "0i")))))

  (define (hidden? el ds)
    (or (attribute el "hidden")
        (declared? ds "display" "none")
        (declared? ds "visibility" "hidden")
        (no-length? (declared ds "opacity"))
        (and (declared? ds "overflow" "hidden")
             (or (no-length? (declared ds "max-height")) (no-length? (declared ds "height"))))))

  (define (no-space-after? ds)
    (or (let ([margin (declared ds "margin")])
          (and (no-length? margin)
               (let ([sides (words margin)]) (or (fx< (length sides) 3) (no-length? (caddr sides))))))
        (no-length? (declared ds "margin-bottom"))))

  (define (alignment-named v)
    (define (starts? . starts) (exists (lambda (start) (prefix? start v)) starts))
    (cond
      [(not v) #f]
      [(starts? "center" "middle") 'center]
      [(starts? "right" "end") 'right]
      [(starts? "left" "start" "justify") 'left]
      [else #f]))

  (define (alignment el ds) (alignment-named (or (declared ds "text-align") (lower-attribute el "align"))))

  (define (drawn-alignment align) (if (memq align '(center right)) (list (cons 'align align)) '()))

  (define (aligned s align) (if align (with-style s [align align]) s))

  (define (styled s name ds)
    (let ([weight (declared ds "font-weight")]
          [line (or (declared ds "text-decoration") (declared ds "text-decoration-line") "")])
      (with-style s
        [bold? (if weight
                   (or (prefix? "bold" weight) (let ([n (whole weight)]) (and n (fx>= n 600))))
                   (or (style-bold? s) (and (member name '("b" "strong")) #t)))]
        [italic? (if (declared ds "font-style")
                     (declared? ds "font-style" "italic" "oblique")
                     (or (style-italic? s) (and (member name '("i" "em" "cite" "var" "dfn" "address")) #t)))]
        [underline? (or (style-underline? s)
                        (and (member name '("u" "ins")) #t)
                        (and (not (string=? name "a")) (prefix? "underline" line)))]
        [strike? (or (style-strike? s) (and (member name '("s" "strike" "del")) #t) (prefix? "line-through" line))]
        [code? (or (style-code? s) (and (member name '("code" "kbd" "samp" "tt")) #t))])))

  ;; A run is a pair of a style and a string, a picture's datum, or the
  ;; symbol break.

  (define (cleaned s)
    (list->string
      (map (lambda (c) (if (char=? c #\xa0) #\space c))
           (remp (lambda (c) (and (dropped? c) (not (memv c '(#\newline #\tab))))) (string->list s)))))

  ;; A break written CR LF, or CR alone as old mail has it, is one line's end.
  (define (clean-body s)
    (unless (string? s) (assertion-violation 'clean-body "not a string" s))
    (let ([n (string-length s)])
      (let-values ([(out done) (open-string-output-port)])
        (let loop ([i 0])
          (when (fx< i n)
            (let ([c (string-ref s i)])
              (unless (and (char=? c #\return) (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\newline))
                (put-char out (if (char=? c #\return) #\newline c)))
              (loop (fx+ i 1)))))
        (cleaned (done)))))

  ;; A no-break space becomes a space once others have collapsed, so that a
  ;; search for the words around it finds them.
  (define (collapse s open?)
    (let-values ([(out done) (open-string-output-port)])
      (let loop ([i 0] [open? open?])
        (if (fx= i (string-length s))
            (values (done) open?)
            (let ([c (string-ref s i)])
              (cond
                [(white? c) (when open? (put-char out #\space)) (loop (fx+ i 1) #f)]
                [(or (dropped? c) (and (joiner? c) (not open?))) (loop (fx+ i 1) open?)]
                [else (put-char out (if (char=? c #\xa0) #\space c)) (loop (fx+ i 1) #t)]))))))

  (define (collapsed runs)
    (let loop ([runs runs] [open? #f] [found '()])
      (if (null? runs)
          (reverse found)
          (let ([s (caar runs)] [v (cdar runs)])
            (cond
              [(string? v)
               (let-values ([(text open?) (collapse v open?)])
                 (loop (cdr runs) open? (if (string=? text "") found (cons (cons s text) found))))]
              [else (loop (cdr runs) (not (eq? v 'break)) (cons (car runs) found))])))))

  (define (shows? run) (or (vector? (cdr run)) (and (string? (cdr run)) (not (blank? (cdr run))))))

  (define (lines-of runs)
    (let loop ([runs runs] [line '()] [lines '()])
      (cond
        [(null? runs) (reverse (cons (trimmed-line line) lines))]
        [(eq? (cdar runs) 'break) (loop (cdr runs) '() (cons (trimmed-line line) lines))]
        [else (loop (cdr runs) (cons (car runs) line) lines)])))

  (define (trimmed-line backward)
    (let loop ([runs backward])
      (cond
        [(null? runs) #f]
        [(string? (cdar runs))
         (let ([text (without-end (cdar runs) '(#\space))])
           (if (string=? text "")
               (loop (cdr runs))
               (let ([line (cons (cons (caar runs) text) (cdr runs))]) (and (exists shows? line) (reverse line)))))]
        [else (reverse runs)])))

  (define (chars-in runs)
    (fold-left (lambda (n run) (fx+ n (if (string? (cdr run)) (string-length (cdr run)) 1))) 0 runs))

  (define layers
    (list (cons 'rich-text:link style-href) (cons 'rich-text:strong style-bold?) (cons 'rich-text:emphasis style-italic?)
          (cons 'rich-text:underline style-underline?) (cons 'rich-text:strikethrough style-strike?)
          (cons 'rich-text:code style-code?)))

  (define (pieces runs)
    (let loop ([runs runs] [room longest-inline] [piece '()] [found '()])
      (cond
        [(null? runs) (reverse (if (null? piece) found (cons (reverse piece) found)))]
        [(fx= room 0) (loop runs longest-inline '() (cons (reverse piece) found))]
        [else
         (let* ([run (car runs)] [v (cdr run)] [n (if (string? v) (string-length v) 1)])
           (if (fx<= n room)
               (loop (cdr runs) (fx- room n) (cons run piece) found)
               (loop (cons (cons (car run) (substring v room n)) (cdr runs)) 0
                 (cons (cons (car run) (substring v 0 room)) piece) found)))])))

  ;; One node for each stretch that has a style: 500 elements around 1,000
  ;; lines would else be 500,000 nodes.
  (define inline
    (case-lambda
      [(runs) (inline runs layers)]
      [(runs layers)
       (if (null? layers)
           (joined (map cdr runs))
           (let ([kind (caar layers)] [value-of (cdar layers)])
             (let loop ([runs runs] [found '()])
               (if (null? runs)
                   (joined (apply append (reverse found)))
                   (let ([value (value-of (caar runs))])
                     (let-values ([(stretch rest) (split-while (lambda (run) (equal? (value-of (car run)) value)) runs)])
                       (define (node piece) (cons* kind (inline-attributes value) (inline piece (cdr layers))))
                       (loop rest (cons (if value (map node (pieces stretch)) (inline stretch (cdr layers))) found))))))))]))

  (define (inline-attributes value)
    (if (string? value) (list (cons 'href value) (cons 'title (clean-text value))) '()))

  (define (split-while keep? items)
    (let loop ([items items] [kept '()])
      (if (and (pair? items) (keep? (car items)))
          (loop (cdr items) (cons (car items) kept))
          (values (reverse kept) items))))

  ;; Joined at once, since adding each string to the last would copy the
  ;; text once per string.
  (define (joined datums)
    (let-values ([(strings rest) (split-while string? datums)])
      (let* ([text (let-values ([(out done) (open-string-output-port)])
                     (for-each (lambda (s) (put-string out s)) strings)
                     (done))]
             [more (if (null? rest) '() (cons (car rest) (joined (cdr rest))))])
        (if (string=? text "") more (cons text more)))))

  (define dropped-names
    '("head" "title" "base" "link" "meta" "style" "script" "template" "iframe" "object" "embed" "svg" "math" "audio" "video"
      "canvas" "map" "input" "select" "textarea" "datalist" "progress" "meter" "dialog" "rp" "colgroup" "frameset"))

  (define block-names
    '("address" "article" "aside" "body" "caption" "dd" "details" "dir" "div" "dl" "dt" "fieldset" "figcaption" "figure"
      "footer" "form" "header" "hgroup" "html" "legend" "li" "main" "nav" "noscript" "section" "summary" "table" "tbody" "td"
      "tfoot" "th" "thead" "tr"))

  (define (html? node) (and (html-element? node) (eq? (html-element-namespace node) 'html)))

  (define (contents el)
    (let ([children (html-element-children el)])
      (if (and (pair? children) (html-template-contents? (car children))) '() children)))

  (define (named? el . names) (and (member (html-element-name el) names) #t))

  (define (shown-elements nodes)
    (filter (lambda (node) (and (html? node) (not (hidden? node (declarations node))))) nodes))

  (define (space! sink)
    (when (pair? (sink-blocks sink)) (block-space?-set! (car (sink-blocks sink)) #t)))

  (define (push! sink block) (sink-blocks-set! sink (cons block (sink-blocks sink))))

  (define (run! sink s v) (sink-runs-set! sink (cons (cons s v) (sink-runs sink))))

  (define (text-block sink lines align)
    (let* ([heading? (eq? (sink-kind sink) 'rich-text:heading)]
           [runs (let join ([lines lines])
                   (if (null? (cdr lines)) (car lines) (append (car lines) (cons (cons plain "\n") (join (cdr lines))))))]
           [runs (if heading? (map (lambda (run) (cons (with-style (car run) [bold? #f]) (cdr run))) runs) runs)])
      (make-block (sink-kind sink) (append (sink-attributes sink) (drawn-alignment align)) (inline runs) heading?
        (chars-in runs) (null? (cdr lines)))))

  ;; A blank line is space after the block before it, never a line, since a
  ;; designed page has many.
  (define (flush! sink s)
    (let ([runs (reverse (sink-runs sink))])
      (sink-runs-set! sink '())
      (unless (null? runs)
        (let loop ([lines (lines-of (collapsed runs))] [part '()])
          (define (end!)
            (unless (null? part) (push! sink (text-block sink (reverse part) (style-align s)))))
          (cond
            [(null? lines) (end!)]
            [(car lines) (loop (cdr lines) (cons (car lines) part))]
            [else (end!) (unless (null? (cdr lines)) (space! sink)) (loop (cdr lines) '())])))))

  (define (walk-all c nodes s sink) (for-each (lambda (node) (walk c node s sink)) nodes))

  (define walk-block
    (case-lambda
      [(c nodes s sink) (walk-block c nodes s sink (sink-kind sink) (sink-attributes sink))]
      [(c nodes s sink kind attributes)
       (let ([outer-kind (sink-kind sink)] [outer-attributes (sink-attributes sink)])
         (flush! sink s)
         (sink-kind-set! sink kind)
         (sink-attributes-set! sink attributes)
         (walk-all c nodes s sink)
         (flush! sink s)
         (sink-kind-set! sink outer-kind)
         (sink-attributes-set! sink outer-attributes))]))

  (define (blocks-in c nodes s)
    (let ([inner (new-sink)])
      (walk-all c nodes s inner)
      (flush! inner s)
      (reverse (sink-blocks inner))))

  (define (walk c node s sink)
    (cond
      [(html-text? node) (run! sink s (html-text-data node))]
      [(and (html? node) (not (member (html-element-name node) dropped-names)))
       (let ([ds (declarations node)])
         (unless (hidden? node ds) (walk-element c node (html-element-name node) ds s sink)))]))

  (define (walk-element c el name ds outer sink)
    (let* ([own (styled outer name ds)] [align (alignment el ds)] [s (aligned own align)])
      (case name
        [("br") (run! sink own 'break)]
        [("img") (let ([d (picture c el ds)]) (when d (run! sink own d)))]
        [("hr")
         (flush! sink own)
         (push! sink (make-block 'rich-text:rule '() '() #t 0 #f))]
        [("a") (walk-link c el own sink)]
        [("p")
         (walk-block c (contents el) s sink 'rich-text:paragraph '())
         (unless (no-space-after? ds) (space! sink))]
        [("h1" "h2" "h3" "h4" "h5" "h6")
         (walk-block c (contents el) (with-style s [bold? #f]) sink 'rich-text:heading
           (list (cons 'level (fx- (char->integer (string-ref name 1)) 48))))]
        [("pre" "listing" "xmp" "plaintext")
         (flush! sink own)
         (preformatted! c el sink)]
        [("blockquote")
         (flush! sink own)
         (quote! c el s sink (or (style-cited? own) (equal? (lower-attribute el "type") "cite") (class-holds? el "gmail_quote")))]
        [("ul" "ol" "menu")
         (flush! sink own)
         (list! c el name s sink)]
        [("center") (walk-block c (contents el) (with-style own [align 'center]) sink)]
        [else
         (cond
           [(and (string=? name "table") (fx< (style-tables own) deepest-tables))
            (flush! sink own)
            (table! c el
              (with-style own [align (alignment-named (declared ds "text-align"))] [tables (fx+ (style-tables own) 1)])
              sink)]
           [(or (member name block-names) (and (not (string=? name "span")) (declared? ds "display" "block")))
            (walk-block c (contents el)
              (if (exists (lambda (part) (class-holds? el part)) '("gmail_quote" "yahoo_quoted" "protonmail_quote"))
                  (with-style s [cited? #t])
                  s)
              sink)]
           [else (walk-all c (contents el) own sink)])])))

  ;; A link that would show nothing shows that it holds a picture, or
  ;; nobody could follow it.
  (define (walk-link c el s sink)
    (let ([href (link-to (converter-link c) (attribute el "href"))])
      (if (not href)
          (walk-all c (contents el) s sink)
          (let ([s (with-style s [href href] [underline? #f])] [before (sink-runs sink)] [blocks (sink-blocks sink)])
            (walk-all c (contents el) s sink)
            (when (and (eq? (sink-blocks sink) blocks) (holds-picture? el)
                       (let loop ([runs (sink-runs sink)])
                         (or (eq? runs before) (and (pair? runs) (not (shows? (car runs))) (loop (cdr runs))))))
              (run! sink s (vector 'rich-text:image '((alt . "")))))))))

  (define (attribute-size el name) (let ([v (attribute el name)]) (and v (whole (trimmed v)))))

  (define (tiny? el ds)
    (exists (lambda (side) (or (memv (attribute-size el side) '(0 1)) (memv (whole (declared ds side)) '(0 1)))) '("width" "height")))

  (define (holds-picture? el)
    (exists (lambda (node) (or (and (named? node "img") (not (tiny? node (declarations node)))) (holds-picture? node)))
            (filter html? (contents el))))

  (define (picture c el ds)
    (let* ([side (lambda (name) (or (attribute-size el name) (whole (declared ds name))))]
           [width (side "width")] [height (side "height")]
           [alt (let-values ([(text open?) (collapse (or (attribute el "alt") "") #f)]) (without-end text '(#\space)))]
           [address (attribute el "src")])
      (and (not (tiny? el ds))
           (let ([src (shared (and address ((converter-picture c) (trimmed address))))])
             (cond
               [src
                (vector 'rich-text:image
                  (cons* (cons 'alt alt) (cons 'src src)
                    (append (if width (list (cons 'width width)) '()) (if height (list (cons 'height height)) '()))))]
               [(string=? alt "") #f]
               [else (vector 'rich-text:image (list (cons 'alt alt)))])))))

  (define (preformatted! c el sink)
    (define (runs-of node s found)
      (cond
        [(html-text? node) (cons (cons s (cleaned (html-text-data node))) found)]
        [(or (not (html? node)) (member (html-element-name node) dropped-names) (hidden? node (declarations node))) found]
        [(named? node "br") (cons (cons s "\n") found)]
        [else
         (let* ([href (and (named? node "a") (link-to (converter-link c) (attribute node "href")))]
                [s (if href (with-style plain [href href]) s)])
           (fold-left (lambda (found node) (runs-of node s found)) found (contents node)))]))
    (let* ([runs (let loop ([runs (fold-left (lambda (found node) (runs-of node plain found)) '() (contents el))])
                   (if (null? runs)
                       '()
                       (let ([text (without-end (cdar runs) '(#\newline #\space))])
                         (if (string=? text "") (loop (cdr runs)) (reverse (cons (cons (caar runs) text) (cdr runs)))))))])
      (when (exists shows? runs)
        (push! sink (make-block 'rich-text:code-block '() (inline runs) #t (chars-in runs) #f)))))

  (define (total blocks) (fold-left (lambda (n b) (fx+ n (block-chars b))) 0 blocks))

  (define (inside s) (with-style s [cited? #f] [containers (fx+ (style-containers s) 1)]))

  (define (too-deep? s) (fx>= (style-containers s) deepest-containers))

  (define (quote! c el s sink cited?)
    (if (too-deep? s)
        (walk-block c (contents el) s sink)
        (let ([blocks (blocks-in c (contents el) (inside s))])
          (when (pair? blocks)
            (push! sink (make-block 'rich-text:quote (if cited? '((cited . #t)) '()) blocks #t (total blocks) #f))))))

  (define (list! c el name s sink)
    (let ([ordered? (string=? name "ol")])
      (let loop ([elements (shown-elements (contents el))] [n (or (and ordered? (whole (attribute el "start"))) 1)] [items '()])
        (cond
          [(null? elements)
           (when (pair? items)
             (push! sink (make-block 'rich-text:list '((tight . #t)) (reverse items) #t (total items) #f)))]
          [else
           (let* ([item (car elements)] [nodes (if (named? item "li") (contents item) (list item))]
                  [blocks (if (too-deep? s)
                              (begin (walk-block c nodes s sink) '())
                              (blocks-in c nodes (inside (styled s "li" (declarations item)))))])
             (loop (cdr elements) (fx+ n 1)
               (if (null? blocks)
                   items
                   (cons (make-block 'rich-text:item (if ordered? (list (cons 'marker (format "~a." n))) '()) blocks #f
                           (total blocks) #f)
                         items))))]))))

  (define-record-type cell
    (sealed #t)
    (fields blocks header? colspan rowspan align))

  (define (cell-chars c) (total (cell-blocks c)))

  (define (full-cell? c) (pair? (cell-blocks c)))

  (define (paragraph? b) (eq? (block-kind b) 'rich-text:paragraph))

  (define (lines-only? c) (for-all paragraph? (cell-blocks c)))

  (define (one-line? c)
    (let ([blocks (cell-blocks c)])
      (and (pair? blocks) (null? (cdr blocks)) (block-line? (car blocks)) (paragraph? (car blocks)))))

  (define (text-in? d)
    (cond
      [(string? d) (not (blank? d))]
      [(vector? d) (not (assq 'src (vector-ref d 1)))]
      [else (exists text-in? (cddr d))]))

  (define (filled? c)
    (exists (lambda (b) (and (memq (block-kind b) '(rich-text:paragraph rich-text:heading)) (exists text-in? (block-content b))))
            (cell-blocks c)))

  (define (row-elements table)
    (apply append
      (map (lambda (part)
             (cond
               [(named? part "tr") (list part)]
               [(named? part "tbody" "thead" "tfoot")
                (filter (lambda (el) (named? el "tr")) (shown-elements (contents part)))]
               [else '()]))
           (shown-elements (contents table)))))

  (define (row-cells c row s)
    (let* ([ds (declarations row)] [s (aligned (styled s "tr" ds) (alignment row ds))]
           [span (lambda (el name most) (let ([n (whole (attribute el name))]) (if (and n (fx> n 0)) (fxmin n most) 1)))])
      (map (lambda (el)
             (let* ([ds (declarations el)] [s (aligned (styled s "td" ds) (alignment el ds))])
               (make-cell (blocks-in c (contents el) s) (named? el "th") (span el "colspan" 100) (span el "rowspan" 500)
                 (style-align s))))
           (filter (lambda (el) (named? el "td" "th")) (shown-elements (contents row))))))

  ;; Mail lays its pages out with tables, so a table is one of data only
  ;; when what its cells show says so.
  (define (table! c el s sink)
    (let ([caption (find (lambda (part) (named? part "caption")) (shown-elements (contents el)))]
          [rows (filter (lambda (row) (exists full-cell? row)) (map (lambda (row) (row-cells c row s)) (row-elements el)))])
      (when caption (walk-block c (contents caption) s sink 'rich-text:paragraph '()))
      (cond
        [(and (data-table? rows) (grid rows)) => (lambda (block) (push! sink block))]
        [else
         (for-each (lambda (row) (row-as-lines! row sink)) rows)
         (unless (and (pair? rows)
                      (let ([last (filter full-cell? (car (last-pair rows)))]) (and (pair? (cdr last)) (for-all one-line? last))))
           (space! sink))])))

  (define (data-table? rows)
    (let ([cells (apply append rows)])
      (and (fx<= (length cells) most-cells)
           (fx>= (length (filter (lambda (row) (fx>= (length (filter filled? row)) 2)) rows)) 2)
           (for-all lines-only? cells)
           (for-all (lambda (c) (fx<= (cell-chars c) longest-cell)) cells))))

  (define (row-as-lines! row sink)
    (let* ([cells (filter full-cell? row)] [chars (fold-left (lambda (n c) (fx+ n (cell-chars c))) 0 cells)])
      (if (and (pair? (cdr cells)) (for-all one-line? cells) (fx<= chars longest-row-line))
          (push! sink
            (make-block 'rich-text:paragraph '()
              (joined
                (let loop ([cells cells])
                  (let ([content (block-content (car (cell-blocks (car cells))))])
                    (if (null? (cdr cells)) content (append content (cons "   " (loop (cdr cells))))))))
              #f chars #t))
          (for-each
            (lambda (c)
              (for-each (lambda (b) (push! sink b)) (cell-blocks c))
              (when (pair? (cdr (cell-blocks c))) (space! sink)))
            cells))))

  ;; HELD lists what cells above reach down into: a first column, the one
  ;; after the last, and how many more rows.
  (define (placed-rows rows)
    (let loop ([rows rows] [held '()] [placed '()])
      (if (null? rows)
          (reverse placed)
          (let place ([cells (car rows)] [at 0] [row '()] [now '()])
            (cond
              [(find (lambda (h) (and (fx<= (car h) at) (fx< at (cadr h)))) held)
               => (lambda (h) (place cells (cadr h) row now))]
              [(null? cells)
               (loop (cdr rows)
                 (append now
                   (map (lambda (h) (list (car h) (cadr h) (fx- (caddr h) 1))) (filter (lambda (h) (fx> (caddr h) 1)) held)))
                 (cons (reverse row) placed))]
              [else
               (let* ([c (car cells)] [end (fx+ at (cell-colspan c))] [more (fx- (cell-rowspan c) 1)])
                 (place (cdr cells) end (cons (cons at c) row) (if (fx> more 0) (cons (list at end more) now) now)))])))))

  ;; A sender puts empty columns between others for room, so a column no
  ;; full cell starts at is left out. The cells are counted as drawn, since
  ;; a few hundred can span to tens of thousands.
  (define (grid rows)
    (let* ([placed (placed-rows rows)]
           [starts (fold-left
                     (lambda (starts at+cell)
                       (if (and (full-cell? (cdr at+cell)) (not (memv (car at+cell) starts))) (cons (car at+cell) starts) starts))
                     '() (apply append placed))]
           [columns (length starts)]
           [covered (lambda (at span) (length (filter (lambda (start) (fx<= at start (fx+ at span -1))) starts)))])
      (define (empty-cells n acc) (if (fx<= n 0) acc (empty-cells (fx- n 1) (cons (cell-block #f 1) acc))))
      (define (row-block row)
        (let loop ([row row] [column 0] [found '()])
          (if (null? row)
              (make-block 'rich-text:table-row '() (reverse (empty-cells (fx- columns column) found)) #f 0 #f)
              (let* ([at (caar row)] [c (cdar row)] [from (covered 0 at)] [n (covered at (cell-colspan c))])
                (if (fx= n 0)
                    (loop (cdr row) column found)
                    (loop (cdr row) (fx+ from n) (cons (cell-block c n) (empty-cells (fx- from column) found))))))))
      (and (fx<= (fx* columns (length placed)) most-cells)
           (make-block 'rich-text:table (list (cons 'columns columns)) (map row-block placed) #t
             (fold-left (lambda (n row) (fold-left (lambda (n c) (fx+ n (cell-chars c))) n row)) 0 rows) #f))))

  (define (cell-block c columns)
    (define (align-of b) (let ([a (assq 'align (block-attributes b))]) (and a (cdr a))))
    (if (not c)
        (make-block 'rich-text:table-cell '() '() #f 0 #f)
        (make-block 'rich-text:table-cell
          (append (if (cell-header? c) '((header . #t)) '())
                  (if (fx> columns 1) (list (cons 'colspan columns)) '())
                  (drawn-alignment (or (exists align-of (cell-blocks c)) (cell-align c))))
          (let loop ([blocks (cell-blocks c)])
            (cond
              [(null? blocks) '()]
              [(null? (cdr blocks)) (block-content (car blocks))]
              [else (append (block-content (car blocks)) (cons "\n" (loop (cdr blocks))))]))
          #f 0 #f)))

  (define (block->datum b key)
    (let ([kind (block-kind b)] [attributes (cons (cons 'key key) (block-attributes b))])
      (case kind
        [(rich-text:rule) (vector kind attributes)]
        [(rich-text:quote rich-text:list rich-text:item rich-text:table rich-text:table-row)
         (cons* kind attributes (blocks->datums (block-content b)))]
        [else
         (cons* kind (if (or (block-space? b) (not (paragraph? b))) attributes (append attributes '((tight . #t))))
           (joined (append (block-content b) (list "\n"))))])))

  (define (blocks->datums blocks) (map block->datum blocks (iota (length blocks))))

  (define (check-converters who text what picture link most)
    (unless (string? text) (assertion-violation who what text))
    (unless (procedure? picture) (assertion-violation who "not a procedure" picture))
    (unless (procedure? link) (assertion-violation who "not a procedure" link))
    (unless (and (fixnum? most) (fx>= most 0)) (assertion-violation who "not a number of nodes" most)))

  (define html->blocks
    (case-lambda
      [(html picture link) (html->blocks html picture link most-nodes)]
      [(html picture link most)
       (check-converters 'html->blocks html "not HTML" picture link most)
       (when (fx> (string-length html) longest-html) (too-much "too large"))
       (let* ([document (guard (c [(html-nesting-limit-condition? c) (too-much "nested too deeply")]
                                  [(html-element-limit-condition? c) (too-much "in too many pieces")])
                          (read-html html))]
              [blocks (blocks->datums (blocks-in (make-converter picture link) (html-document-children document) plain))])
         (when (fx> (node-count blocks) (fxmin most most-nodes)) (too-much "in too many pieces"))
         blocks)]))

  ;; An address ends where browse-url:url-at ends it.
  (define (address-char? c)
    (not (or (char-whitespace? c) (memv c '(#\" #\' #\< #\> #\[ #\] #\^ #\` #\{ #\} #\|)))))

  (define (letter-or-digit? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)))

  (define address-starts '("http://" "https://" "mailto:"))

  (define (address-end s start)
    (define (starts-at? prefix)
      (let ([end (fx+ start (string-length prefix))])
        (and (fx< end (string-length s)) (string-ci=? prefix (substring s start end)) end)))
    (and (memv (string-ref s start) '(#\h #\H #\m #\M))
         (or (fx= start 0) (not (letter-or-digit? (string-ref s (fx- start 1)))))
         (let ([body (exists starts-at? address-starts)])
           (and body
                (let* ([n (string-length s)]
                       [end (let loop ([i body]) (if (and (fx< i n) (address-char? (string-ref s i))) (loop (fx+ i 1)) i))]
                       [open? (index-of s #\( body end)]
                       [end (let loop ([i end])
                              (if (and (fx> i body)
                                       (or (memv (string-ref s (fx- i 1)) '(#\. #\, #\; #\: #\! #\?))
                                           (and (char=? (string-ref s (fx- i 1)) #\)) (not open?))))
                                  (loop (fx- i 1))
                                  i))])
                  (and (fx> end body) end))))))

  (define (linked-runs s link)
    (let ([n (string-length s)])
      (define (run-to start end found) (if (fx= start end) found (cons (cons plain (substring s start end)) found)))
      (let loop ([i 0] [from 0] [found '()])
        (if (fx= i n)
            (reverse (run-to from n found))
            (let* ([end (address-end s i)] [href (link-to link (and end (substring s i end)))])
              (cond
                [href
                 (loop end end (cons (cons (with-style plain [href href]) (substring s i end)) (run-to from i found)))]
                [else (loop (or end (fx+ i 1)) from found)]))))))

  (define (text-lines s)
    (let ([s (cleaned s)])
      (let loop ([end (string-length s)] [i (string-length s)] [lines '()])
        (cond
          [(fx= i 0) (cons (substring s 0 end) lines)]
          [(char=? (string-ref s (fx- i 1)) #\newline) (loop (fx- i 1) (fx- i 1) (cons (substring s i end) lines))]
          [else (loop end (fx- i 1) lines)]))))

  (define (quoted? line) (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\>)))

  (define (unquoted line)
    (let ([n (string-length line)])
      (substring line (if (and (fx> n 1) (char=? (string-ref line 1) #\space)) 2 1) n)))

  (define (drop-blank lines) (let-values ([(blanks rest) (split-while blank? lines)]) rest))

  (define (without-blank-ends lines) (reverse (drop-blank (reverse (drop-blank lines)))))

  (define (lines->text lines)
    (let-values ([(out done) (open-string-output-port)])
      (for-each (lambda (line) (put-string out line) (put-char out #\newline)) lines)
      (done)))

  (define text->blocks
    (case-lambda
      [(text link) (text->blocks text link most-nodes)]
      [(text link most)
       (check-converters 'text->blocks text "not a string" link link most)
       (let ([left (fxmin most most-nodes)])
         (define (paragraph key content) (cons* 'rich-text:paragraph (list (cons 'key key) '(tight . #t)) content))
         (define (blocks-of lines depth)
           (let loop ([lines lines] [key 0] [found '()])
             (cond
               [(null? lines) (reverse found)]
               [(fx< left 3)
                (set! left (fx- left 1))
                (reverse (cons (paragraph key (list (lines->text lines))) found))]
               [(and (quoted? (car lines)) (fx< depth deepest-containers))
                (let-values ([(run rest) (split-while quoted? lines)])
                  ;; One is kept for what comes after the quotation.
                  (set! left (fx- left 2))
                  (let ([inner (blocks-of (map unquoted run) (fx+ depth 1))])
                    (set! left (fx+ left 1))
                    (loop (drop-blank rest) (fx+ key 1)
                      (cons (cons* 'rich-text:quote (list (cons 'key key) '(cited . #t)) inner) found))))]
               [else
                (let*-values ([(own?) (lambda (line) (or (fx= depth deepest-containers) (not (quoted? line))))]
                              [(run rest) (split-while own? lines)] [(text) (lines->text run)]
                              [(linked) (inline (linked-runs text link))]
                              [(content) (if (fx< (node-count linked) (fx- left 1)) linked (list text))])
                  (set! left (fx- left 1 (node-count content)))
                  (loop rest (fx+ key 1) (cons (paragraph key content) found)))])))
         (blocks-of (without-blank-ends (text-lines text)) 0))]))

  (define (datum-attribute d name)
    (let ([a (assq name (if (vector? d) (vector-ref d 1) (cadr d)))]) (and a (cdr a))))

  (define (contains-text? s part)
    (let ([m (string-length part)])
      (let loop ([i 0]) (and (fx<= (fx+ i m) (string-length s)) (or (string=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

  ;; An address is written out where the words of its link do not say it,
  ;; since plain text has no other place for it.
  (define (inline-text items)
    (define (text-of d)
      (cond
        [(string? d) d]
        [(vector? d) (let ([alt (datum-attribute d 'alt)]) (if (and alt (not (blank? alt))) (string-append "[" alt "]") ""))]
        [else
         (let ([text (inline-text (cddr d))] [href (and (eq? (car d) 'rich-text:link) (datum-attribute d 'href))])
           (if (or (not href) (blank? text) (contains-text? href text) (contains-text? text href))
               text
               (string-append text " <" href ">")))]))
    (apply string-append (map text-of items)))

  (define (content-lines text)
    (let ([lines (text-lines text)])
      (if (and (pair? lines) (string=? "" (car (last-pair lines)))) (reverse (cdr (reverse lines))) lines)))

  (define (quoted-lines lines) (map (lambda (line) (if (string=? line "") ">" (string-append "> " line))) lines))

  (define (joined-by separator strings)
    (if (null? strings) "" (fold-left (lambda (text s) (string-append text separator s)) (car strings) (cdr strings))))

  (define (item-lines d)
    (let* ([mark (string-append (or (datum-attribute d 'marker) "-") " ")] [indent (make-string (string-length mark) #\space)]
           [lines (block-lines (cddr d))])
      (if (null? lines)
          '()
          (cons (string-append mark (car lines))
                (map (lambda (line) (if (string=? line "") "" (string-append indent line))) (cdr lines))))))

  (define (lines-of-block d)
    (case (if (vector? d) (vector-ref d 0) (car d))
      [(rich-text:rule) '("----")]
      [(rich-text:quote) (quoted-lines (block-lines (cddr d)))]
      [(rich-text:list) (block-lines (cddr d))]
      [(rich-text:item) (item-lines d)]
      [(rich-text:table) (block-lines (cddr d))]
      [(rich-text:table-row)
       (list (joined-by "  " (map (lambda (cell) (joined-by " " (content-lines (inline-text (cddr cell))))) (cddr d))))]
      [else (content-lines (inline-text (cddr d)))]))

  (define (apart? d)
    (not (or (and (pair? d) (memq (car d) '(rich-text:item rich-text:table-row)))
             (datum-attribute d 'tight))))

  (define (block-lines blocks)
    (let loop ([blocks blocks] [before #f] [found '()])
      (if (null? blocks)
          (apply append (reverse found))
          (let ([d (car blocks)])
            (loop (cdr blocks) d
              (cons (if (and before (or (apart? before) (apart? d))) (cons "" (lines-of-block d)) (lines-of-block d)) found))))))

  (define (blocks->text blocks)
    (unless (list? blocks) (assertion-violation 'blocks->text "not a list of blocks" blocks))
    (lines->text (block-lines blocks))))
