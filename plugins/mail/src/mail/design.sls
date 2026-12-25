(library (mail design)
  (export html->design make-design-spending)
  (import (chezscheme) (html tree) (mail elements) (mail css) (mail style) (mail selector)
          (only (mail html) clean-text) (only (base64) bytevector->base64))

  (define (refuse reason) (too-much 'html->design reason))

  (define longest-styles 200000)
  (define most-selectors 5000)
  (define most-trials 2000000)
  (define most-looks 5000)
  (define most-styled 100000)
  (define most-slots 100000)
  (define widest-span 100)
  (define highest-span 500)
  ;; A browser's parser flattens what is nested past 512 elements, those
  ;; Tuna draws around a message among them.
  (define deepest 256)
  (define deepest-tables 12)
  (define deepest-flexes 10)

  ;; Tuna draws all of a message that is on screen, and sends it, after
  ;; every key, so each element makes the screen after a key later.
  (define most-elements 3000)
  (define most-sheets 100)
  (define most-effects 30)

  ;; What the pages of one message have used of the limits above: with
  ;; limits of its own for each page, a message of many has none.
  (define-record-type (design-spending make-design-spending design-spending?)
    (sealed #t)
    (fields (mutable characters) (mutable styles) (mutable selectors) (mutable trials) (mutable looks) (mutable styled) (mutable slots)
            (mutable pieces) (mutable elements) (mutable effects) (mutable sheets) (mutable sheet-characters))
    (protocol (lambda (new) (lambda () (new 0 0 0 0 0 0 0 0 0 0 0 0)))))

  ;; ENTRIES by the last part's class, id or name, or #f, so an element is
  ;; tried by those alone that could hold for it. LOOKS maps what styles
  ;; an element to its look.
  (define-record-type designer
    (sealed #t)
    (fields name width picture link entries looks spending most (mutable shows?) (mutable canvas) (mutable narrowest) (mutable widest)))

  ;; What one rule says by those of its selectors that weigh the same. An
  ;; entry of a higher rank wins over one of a lower. TELLING holds the
  ;; declarations that tell this library something, the last first.
  (define-record-type entry
    (sealed #t)
    (fields rank rule state telling (mutable looks)))

  ;; All that styles an element: HINTS are its attributes', OWN its style
  ;; attribute's. The browser is given its class in place of the sender's
  ;; selectors, so none of those reaches an element of Tuna's, and one
  ;; that counts or steps over children holds as it does in the sender's
  ;; page, though the elements around a buffer's text are others.
  (define-record-type look
    (sealed #t)
    (fields class hints entries own effect? round-dashes?))

  ;; ITEMS are strings, kept strings as pairs, breaks and pieces. PLACE is
  ;; block, inline, or around for an inline element that holds blocks.
  ;; SIZED? is true of one whose text has a size that is not a share of
  ;; the size around it.
  (define-record-type piece
    (sealed #t)
    (fields html tag place look sized? items))

  (define (counted! spending used used-set! by most reason)
    (let ([n (fx+ (used spending) by)])
      (when (fx> n most) (refuse reason))
      (used-set! spending n)))

  (define (piece! d)
    (counted! (designer-spending d) design-spending-pieces design-spending-pieces-set! 1 most-elements "in too many pieces"))

  ;; An inline element is drawn once for each line and block in it.
  (define (element! d)
    (counted! (designer-spending d) design-spending-elements design-spending-elements-set! 1 (designer-most d) "in too many pieces"))

  ;;; What styles an element

  (define (telling? declaration)
    (let ([name (declaration-name declaration)])
      (or (member name '("display" "visibility" "opacity" "max-height" "height" "width" "overflow" "overflow-x" "overflow-y" "font-size"
                         "white-space"))
          (background? declaration))))

  (define (background? declaration) (background-name? (declaration-name declaration)))

  (define (weighed selectors)
    (let loop ([selectors selectors] [groups '()])
      (if (null? selectors)
          (reverse groups)
          (let*-values ([(first) (car selectors)]
                        [(same rest)
                         (partition
                           (lambda (s) (and (fx= (selector-weight s) (selector-weight first)) (equal? (selector-state s) (selector-state first))))
                           selectors)])
            (loop rest (cons same groups))))))

  (define (entries-by-key rules as-named spending)
    (let* ([found (fold-left
                    (lambda (found rule)
                      (let ([all (or (and (pair? (rule-declarations rule)) (selectors (rule-prelude rule) as-named)) '())])
                        (counted! spending design-spending-selectors design-spending-selectors-set! (length all) most-selectors "styled by too many rules")
                        (fold-left (lambda (found same) (cons (cons rule same) found)) found (weighed all))))
                    '() rules)]
           [found (list-sort (lambda (a b) (fx< (selector-weight (cadr a)) (selector-weight (cadr b)))) (reverse found))]
           [table (make-hashtable equal-hash equal?)])
      (for-each
        (lambda (rule+selectors rank)
          (let* ([rule (car rule+selectors)] [state (selector-state (cadr rule+selectors))]
                 [entry (make-entry rank rule state (if state '() (reverse (filter telling? (rule-declarations rule)))) '())])
            (for-each
              (lambda (selector) (hashtable-update! table (selector-key selector) (lambda (others) (cons (cons selector entry) others)) '()))
              (cdr rule+selectors))))
        found (iota (length found)))
      table))

  (define (tried! d n)
    (counted! (designer-spending d) design-spending-trials design-spending-trials-set! n most-trials "styled by too many rules"))

  (define (entries-of d e)
    (define (at key) (hashtable-ref (designer-entries d) key '()))
    (define (holding found candidates)
      (fold-left
        (lambda (found selector+entry)
          (if (selector-holds? (car selector+entry) e (lambda (n) (tried! d n))) (cons (cdr selector+entry) found) found))
        found candidates))
    (let* ([found (fold-left holding '()
                    (cons* (at #f) (at (cons 'name (element-name e))) (at (cons 'id (element-id e)))
                      (map (lambda (class) (at (cons 'class class))) (element-classes e))))]
           [last-first (list-sort (lambda (a b) (fx> (entry-rank a) (entry-rank b))) found)]
           ;; Two selectors of one rule can both hold.
           [entries (fold-left (lambda (entries entry) (if (and (pair? entries) (eq? entry (car entries))) entries (cons entry entries)))
                      '() last-first)])
      (counted! (designer-spending d) design-spending-styled design-spending-styled-set! (length entries) most-styled "styled by too many rules")
      entries))

  ;; A width at which none of a sender's rules turns on or off.
  (define sliver 1/100)

  ;; The text is right as long as every rule that told something of it
  ;; still holds or still does not.
  (define (note-bounds! d ranges)
    (define (above! v) (when (> v (designer-narrowest d)) (designer-narrowest-set! d v)))
    (define (below! v) (when (< v (designer-widest d)) (designer-widest-set! d v)))
    (let ([width (designer-width d)])
      (for-each
        (lambda (r)
          (if (< width (car r)) (below! (- (car r) sliver)) (above! (car r)))
          (if (> width (cdr r)) (above! (+ (cdr r) sliver)) (below! (cdr r))))
        ranges)))

  (define (cascade d entries own)
    (let*-values ([(told) (fold-left
                            (lambda (told entry)
                              (let ([ranges (rule-ranges (entry-rule entry))])
                                (cond
                                  [(null? (entry-telling entry)) told]
                                  [else
                                   (tried! d (length (entry-telling entry)))
                                   (note-bounds! d ranges)
                                   (if (holds-at? ranges (designer-width d)) (append (entry-telling entry) told) told)])))
                            '() entries)]
                  [(important normal) (partition declaration-important? told)]
                  [(own-important own-normal) (partition declaration-important? (reverse (filter telling? own)))])
      (append own-important important own-normal normal)))

  (define (read-declarations text) (declarations (component-values text)))

  (define (legacy-color s)
    (let* ([s (trimmed s)] [digits? (for-all (lambda (c) (string->number (string c) 16)) (string->list s))])
      (if (and digits? (memv (string-length s) '(3 6))) (string-append "#" s) s)))

  ;; The attributes that a browser takes for styles by an element's name,
  ;; for elements drawn under another.
  (define (hints-of html name)
    (define (given attribute-name property convert)
      (let ([v (attribute html attribute-name)]) (if v (read-declarations (string-append property ":" (convert v))) '())))
    (define (margin property . names)
      (let ([n (exists (lambda (name) (whole (attribute html name))) names)])
        (if n (read-declarations (format "~a:~apx" property (fxmin n 1000))) '())))
    (append
      (let ([address (attribute html "background")]) (if address (list (picture-declaration (trimmed address))) '()))
      (case name
        [("body")
         (append (given "bgcolor" "background-color" legacy-color) (given "text" "color" legacy-color)
           (margin "margin-left" "marginwidth" "leftmargin") (margin "margin-right" "marginwidth" "rightmargin")
           (margin "margin-top" "marginheight" "topmargin") (margin "margin-bottom" "marginheight" "bottommargin"))]
        [("p") (given "align" "text-align" values)]
        [else '()])))

  ;; A box that scrolls by itself would keep point out of sight, since the
  ;; view alone goes to it.
  (define as-high-as-its-text (read-declarations "overflow:visible!important;height:auto!important;max-height:none!important"))

  (define (scrolls? told)
    (exists
      (lambda (name)
        (let ([told (find (lambda (declaration) (member (declaration-name declaration) (list "overflow" name))) told)])
          (and told (exists (lambda (item) (member (first-word (list item)) '("auto" "scroll" "overlay"))) (declaration-items told)))))
      '("overflow-x" "overflow-y")))

  (define no-background (read-declarations "background:none!important"))

  ;; A page's background is that of all its window, though its body
  ;; gives it.
  (define (with-canvas d name hints told own)
    (define backgrounds (append (filter background? hints) (reverse (filter background? told))))
    (case name
      [("body") (designer-canvas-set! d backgrounds) (values hints (if (null? backgrounds) own (append own no-background)))]
      [("html") (values (if (null? backgrounds) (designer-canvas d) hints) own)]
      [else (values hints own)]))

  (define (look! d hints entries own)
    (and (or (pair? hints) (pair? entries) (pair? own))
         (let ([key (call-with-string-output-port
                      (lambda (out)
                        (for-each (lambda (entry) (put-datum out (entry-rank entry)) (put-char out #\space)) entries)
                        (put-string out (declarations->text hints values))
                        (put-char out #\nul)
                        (put-string out (declarations->text own values))))]
               [looks (designer-looks d)])
           (or (hashtable-ref looks key #f)
               (let* ([said (cons own (map (lambda (entry) (rule-declarations (entry-rule entry))) entries))]
                      [look (make-look (format "~a-~a" (designer-name d) (hashtable-size looks)) hints entries own
                              (exists (lambda (ds) (exists effect? ds)) said) (round-dashes? (apply append said)))])
                 (counted! (designer-spending d) design-spending-looks design-spending-looks-set! 1 most-looks "styled in too many ways")
                 (hashtable-set! looks key look)
                 look)))))

  ;;; What is shown

  (define allowed-names
    '("a" "abbr" "acronym" "address" "article" "aside" "b" "bdi" "big" "blockquote" "caption" "center" "cite" "code" "col" "colgroup"
      "dd" "del" "dfn" "div" "dl" "dt" "em" "figcaption" "figure" "font" "footer" "h1" "h2" "h3" "h4" "h5" "h6" "header" "hr" "i" "img"
      "ins" "kbd" "li" "main" "mark" "nav" "nobr" "ol" "pre" "q" "s" "samp" "section" "small" "strike" "strong" "sub" "sup"
      "table" "tbody" "td" "tfoot" "th" "thead" "tr" "tt" "u" "ul" "var"))

  (define block-names
    '("address" "article" "aside" "blockquote" "body" "caption" "center" "col" "colgroup" "dd" "details" "dir" "div" "dl" "dt" "fieldset"
      "figcaption" "figure" "footer" "form" "h1" "h2" "h3" "h4" "h5" "h6" "header" "hgroup" "hr" "html" "legend" "li" "listing" "main" "menu"
      "nav" "ol" "p" "plaintext" "pre" "section" "summary" "table" "tbody" "td" "tfoot" "th" "thead" "tr" "ul" "xmp"))

  (define table-parts '("caption" "col" "colgroup" "tbody" "td" "tfoot" "th" "thead" "tr"))

  ;; The parser moves out of these all that is no part of a table.
  (define table-frames '("colgroup" "table" "tbody" "tfoot" "thead" "tr"))

  ;; Tuna's own elements in a line are spans, and a browser ends a p at a
  ;; block, which older pages have inside one. A bdo would show its letters
  ;; in another order than the buffer has them.
  (define (tag-for name)
    (cond
      [(member name '("body" "html" "p" "span")) (string-append "mail" name)]
      [(member name allowed-names) name]
      [(member name '("listing" "xmp" "plaintext")) "pre"]
      [(member name '("dir" "menu")) "ul"]
      [(member name block-names) "div"]
      [else "mailspan"]))

  ;; What stands in place of a plug-in's content is for a reader without it.
  (define (never-shown? name)
    (and (or (member name dropped-names) (member name '("noembed" "noframes" "embed" "param")))
         (not (member name '("colgroup" "object")))))

  (define-record-type surroundings
    (sealed #t)
    (fields kept? sizeless? unseen? laid-out? depth tables flexes))

  (define (absolute-size? items)
    (and (pair? items)
         (token? (car items))
         (case (token-kind (car items))
           [(number) (and (member (token-unit (car items)) '("px" "pt" "pc" "in" "cm" "mm")) #t)]
           [else (not (member (first-word items) '("smaller" "larger" "inherit" "unset")))])))

  (define (first-of-kind items kind)
    (and (pair? items) (token? (car items)) (eq? (token-kind (car items)) kind) (token-text (car items))))

  (define (first-word items) (let ([word (first-of-kind items 'ident)]) (and word (string-downcase word))))

  (define (none? items)
    (let ([digits (first-of-kind items 'number)])
      (and digits (for-all (lambda (c) (memv c '(#\0 #\. #\+ #\-))) (string->list digits)))))

  (define (hidden? html value)
    (or (equal? (first-word (value "display")) "none")
        (and (attribute html "hidden") (null? (value "display")))
        (none? (value "opacity"))
        (and (equal? (first-word (value "overflow")) "hidden") (or (none? (value "max-height")) (none? (value "height"))))))

  (define (unseen-in? visibility around)
    (cond
      [(member visibility '("hidden" "collapse")) #t]
      [(member visibility '("visible" "initial")) #f]
      [else (surroundings-unseen? around)]))

  ;; A picture with no width or no height shows nothing, and leaves point
  ;; no place beside it that a page could find.
  (define (flat? html value)
    (exists (lambda (side) (or (eqv? 0 (whole (attribute html side))) (none? (value side)))) '("width" "height")))

  (define (blocks-in? items) (exists (lambda (i) (and (piece? i) (not (eq? (piece-place i) 'inline)))) items))

  (define (breaks? items)
    (exists (lambda (i) (or (eq? i 'break) (and (piece? i) (breaks? (piece-items i))))) items))

  (define inline-boxes '("inline-block" "inline-flex" "inline-table"))

  ;; A box in a line begins and ends lines of its own.
  (define (without-end-blanks items)
    (define (blank? i) (and (string? i) (for-all white? (string->list i))))
    (define (without-first items trim)
      (cond
        [(null? items) '()]
        [(blank? (car items)) (without-first (cdr items) trim)]
        [(string? (car items)) (cons (trim (car items)) (cdr items))]
        [else items]))
    (define (from-start s) (let loop ([i 0]) (if (white? (string-ref s i)) (loop (fx+ i 1)) (substring s i (string-length s)))))
    (define (to-end s) (let loop ([i (string-length s)]) (if (white? (string-ref s (fx- i 1))) (loop (fx- i 1)) (substring s 0 i))))
    (reverse (without-first (reverse (without-first items from-start)) to-end)))

  (define (place-of name display laid-out? items)
    (define (in-line) (if (blocks-in? items) 'around 'inline))
    (cond
      [(string=? name "img") 'inline]
      [(or laid-out? (member name table-parts)) 'block]
      [(not display) (if (member name block-names) 'block (in-line))]
      [(member display '("inline" "contents")) (in-line)]
      [(member display inline-boxes) (if (or (blocks-in? items) (breaks? items)) 'block 'inline)]
      [(member display '("inherit" "initial" "unset")) (in-line)]
      [else 'block]))

  (define (keeps-spaces? name display-value kept?)
    (cond
      [display-value => (lambda (word) (and (member word '("pre" "pre-wrap" "pre-line" "break-spaces")) #t))]
      [(member name '("pre" "listing" "xmp" "plaintext")) #t]
      [else kept?]))

  (define (text-items s around)
    (cond
      [(or (surroundings-sizeless? around) (surroundings-unseen? around)) '()]
      [(not (surroundings-kept? around)) (list s)]
      [else
       (let ([n (string-length s)])
         (let loop ([i 0] [start 0] [found '()])
           (define (kept) (if (fx= i start) found (cons (cons 'kept (substring s start i)) found)))
           (cond
             [(fx= i n) (reverse (kept))]
             [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons 'break (kept)))]
             [else (loop (fx+ i 1) start found)])))]))

  ;; A comment or an element that is not shown can stand between any two
  ;; letters, so the text on both sides is joined, and once.
  (define (pieces-in d e around)
    (let ([frame? (member (element-name e) table-frames)])
      (define (with-text texts found)
        (if (or frame? (null? texts))
            found
            (append (reverse (text-items (apply string-append (reverse texts)) around)) found)))
      (let loop ([nodes (contents (element-html e))] [elements (child-elements e)] [texts '()] [found '()])
        (cond
          [(null? nodes) (reverse (with-text texts found))]
          [(html-text? (car nodes)) (loop (cdr nodes) elements (cons (html-text-data (car nodes)) texts) found)]
          [(html-element? (car nodes))
           (let ([p (and (or (not frame?) (member (element-name (car elements)) table-parts)) (piece-of d (car elements) around))])
             (if p
                 (loop (cdr nodes) (cdr elements) '() (cons p (with-text texts found)))
                 (loop (cdr nodes) (cdr elements) texts found)))]
          [else (loop (cdr nodes) elements texts found)]))))

  (define (count-slots! d html)
    (define (span name most) (fxmax 1 (fxmin most (or (whole (attribute html name)) 1))))
    (counted! (designer-spending d) design-spending-slots design-spending-slots-set! (fx* (span "colspan" widest-span) (span "rowspan" highest-span)) most-slots
      "in too many pieces"))

  (define (one-deeper depth-of around deeper? most)
    (let ([depth (fx+ (depth-of around) (if deeper? 1 0))])
      (when (fx> depth most) (refuse "nested too deeply"))
      depth))

  (define (piece-of d e around)
    (let ([html (element-html e)] [name (element-name e)])
      (cond
        [(or (not (html? html)) (never-shown? name)) #f]
        [(string=? name "br") 'break]
        [else
         (when (member name '("td" "th")) (count-slots! d html))
         (let* ([depth (one-deeper surroundings-depth around #t deepest)] [style (attribute html "style")] [own (if style (read-declarations style) '())] [entries (entries-of d e)]
                [told (cascade d entries own)] [own (if (scrolls? told) (append own as-high-as-its-text) own)])
           (define (value name)
             (let ([found (find (lambda (declaration) (string=? name (declaration-name declaration))) told)])
               (if found (declaration-items found) '())))
           (and (not (hidden? html value))
                (not (and (string=? name "img") (flat? html value)))
                (let* ([display (first-word (value "display"))] [size (value "font-size")]
                       [table? (or (string=? name "table") (member display '("table" "inline-table")))] [flex? (member display '("flex" "inline-flex"))]
                       [tables (one-deeper surroundings-tables around table? deepest-tables)] [flexes (one-deeper surroundings-flexes around flex? deepest-flexes)]
                       [unseen? (unseen-in? (first-word (value "visibility")) around)]
                       [items (pieces-in d e
                                (make-surroundings (keeps-spaces? name (first-word (value "white-space")) (surroundings-kept? around))
                                  (if (null? size) (surroundings-sizeless? around) (none? size)) unseen?
                                  (and flex? #t) depth tables flexes))]
                       [place (place-of name display (surroundings-laid-out? around) items)])
                  ;; What is seen can stand inside what is not.
                  (and (or (not unseen?) (exists piece? items))
                       (let-values ([(hints own) (with-canvas d name (hints-of html name) told own)])
                         (piece! d)
                         (make-piece html (tag-for name) place (look! d hints entries own)
                           (or (absolute-size? size) (and (string=? name "font") (attribute html "size") #t))
                           (if (and (eq? place 'inline) (member display inline-boxes)) (without-end-blanks items) items)))))))])))

  ;;; Writing it as a buffer's nodes

  ;; Lines are lists of runs, each a pair of the inline pieces around a
  ;; string or a picture, the outermost first, and it. A text's own
  ;; element is known once what stands beside it is.
  (define-record-type text
    (sealed #t)
    (fields lines class))

  ;; A page without a doctype gives a line no height of the block's own
  ;; text size but where text stands in the block itself. Where none does,
  ;; that size may be nothing.
  (define (close-class line)
    (define (every-run? holds?) (and (pair? line) (for-all holds? line)))
    (cond
      [(every-run? (lambda (run) (piece? (cdr run)))) "mail-original-pictures"]
      [(every-run? (lambda (run) (or (piece? (cdr run)) (exists piece-sized? (car run))))) "mail-original-sized"]
      [else #f]))

  (define (texts-of lines)
    (if (null? lines)
        '()
        (let*-values ([(class) (close-class (car lines))] [(alike rest) (split-while (lambda (line) (equal? class (close-class line))) lines)])
          (cons (make-text alike class) (texts-of rest)))))

  (define (kept-text s)
    (list->string (remp (lambda (c) (and (dropped? c) (not (char=? c #\tab)))) (string->list s))))

  ;; As a browser does with white-space: normal: runs of blanks are one,
  ;; and there is none at either end of a line.
  (define (squeezed s open?)
    (let-values ([(out done) (open-string-output-port)])
      (let loop ([i 0] [open? open?])
        (if (fx= i (string-length s))
            (values (done) open?)
            (let ([c (string-ref s i)])
              (cond
                [(white? c) (when open? (put-char out #\space)) (loop (fx+ i 1) #f)]
                [(or (dropped? c) (and (joiner? c) (not open?))) (loop (fx+ i 1) open?)]
                [else (put-char out c) (loop (fx+ i 1) #t)]))))))

  (define (without-last-blank line)
    (if (and (pair? line) (string? (cdar line)))
        (let* ([s (cdar line)] [end (fx- (string-length s) 1)])
          (cond
            [(not (char=? #\space (string-ref s end))) line]
            [(fx= end 0) (without-last-blank (cdr line))]
            [else (cons (cons (caar line) (substring s 0 end)) (cdr line))]))
        line))

  (define (lines-of runs)
    (let loop ([runs runs] [open? #f] [line '()] [lines '()])
      (define (with-line) (cons (reverse (without-last-blank line)) lines))
      (if (null? runs)
          (reverse (if (null? (without-last-blank line)) lines (with-line)))
          (let ([path (caar runs)] [thing (cdar runs)])
            (define (take s open?) (loop (cdr runs) open? (if (equal? (if (pair? s) (cdr s) s) "") line (cons (cons path s) line)) lines))
            (cond
              [(eq? thing 'break) (loop (cdr runs) #f '() (with-line))]
              [(string? thing) (let-values ([(s open?) (squeezed thing open?)]) (take s open?))]
              [(pair? thing) (take (cons 'kept (kept-text (cdr thing))) #t)]
              [else (loop (cdr runs) #t (cons (car runs) line) lines)])))))

  (define (inline-runs p path runs)
    (if (string=? (piece-tag p) "img")
        (cons (cons path p) runs)
        (let ([path (append path (list p))])
          (fold-left (lambda (runs i) (if (piece? i) (inline-runs i path runs) (cons (cons path i) runs))) runs (piece-items p)))))

  (define kept-attributes
    '("align" "valign" "width" "bgcolor" "border" "bordercolor" "cellpadding" "cellspacing" "color" "size" "nowrap" "span"
      "dir" "lang" "hspace" "vspace" "start" "type" "noshade" "clear" "rules" "frame"))

  (define (share? height) (exists (lambda (c) (char=? c #\%)) (string->list height)))

  ;; An element past the limit is drawn without what makes it one.
  (define (effect-classes d look)
    (define effects (design-spending-effects (designer-spending d)))
    (append
      (cond
        [(not (look-effect? look)) '()]
        [(fx< effects most-effects) (design-spending-effects-set! (designer-spending d) (fx+ effects 1)) '()]
        [else '("mail-original-without-effect")])
      (if (look-round-dashes? look) '("mail-original-dashed") '())))

  (define (attributes-of d p classes others)
    (let* ([html (piece-html p)] [look (piece-look p)]
           [classes (if look (cons (look-class look) (append (effect-classes d look) classes)) classes)]
           [given (lambda (name value-of) (let ([v (attribute html name)]) (if v (list (cons name (shared (value-of v)))) '())))]
           [at-most (lambda (most) (lambda (v) (format "~a" (fxmin most (or (whole v) 1)))))])
      (cons 'attributes
        (append
          (if (null? classes) '() (list (cons "class" (shared (format "~a~{ ~a~}" (car classes) (cdr classes))))))
          (apply append (map (lambda (name) (given name values)) kept-attributes))
          (let ([height (attribute html "height")]) (if (and height (not (share? height))) (list (cons "height" (shared height))) '()))
          (given "face" (lambda (v) (values->text (families (component-values v)))))
          (given "colspan" (at-most widest-span))
          (given "rowspan" (at-most highest-span))
          others))))

  (define (link-of d p)
    (and (string=? (piece-tag p) "a")
         (let ([address (attribute (piece-html p) "href")]) (and address (shared ((designer-link d) address))))))

  (define (element d p kind link-kind classes content)
    (element! d)
    (let ([href (link-of d p)])
      (cons* (if href link-kind kind)
        (cons* (cons 'tag (piece-tag p))
               (attributes-of d p (if href (cons "mail-original-link" classes) classes) (if href (list (cons "title" (clean-text href))) '()))
               (if href (list (cons 'href href)) '()))
        content)))

  (define (run-element d p content) (element d p 'mail/original:run 'mail/original:link-run '() content))

  (define (box-element d p content) (element d p 'mail/original:box 'mail/original:link-box '() content))

  (define (image d p)
    (element! d)
    (let* ([html (piece-html p)] [side? (lambda (name) (eqv? 1 (whole (attribute html name))))]
           [style (attribute html "style")])
      (if (or (side? "width") (side? "height") (and style (tiny? (read-declarations style))))
          (vector 'mail/original:spacer (list (attributes-of d p '() '())))
          (let* ([address (attribute html "src")] [src (and address (shared ((designer-picture d) (trimmed address))))])
            (designer-shows?-set! d #t)
            (vector 'mail/original:image
              (cons* (cons 'alt (clean-text (or (attribute html "alt") "")))
                     (attributes-of d p (if src '() '("mail-original-unloaded")) '())
                     (if src (list (cons 'src src)) '())))))))

  (define (line-content d line depth)
    (let loop ([line line] [found '()])
      (cond
        [(null? line) (reverse found)]
        [(fx> (length (caar line)) depth)
         (let*-values ([(around) (list-ref (caar line) depth)]
                       [(inside rest) (split-while (lambda (run) (and (fx> (length (car run)) depth) (eq? around (list-ref (car run) depth)))) line)])
           (loop rest (cons (run-element d around (line-content d inside (fx+ depth 1))) found)))]
        [(piece? (cdar line)) (loop (cdr line) (cons (image d (cdar line)) found))]
        [else
         (let ([text (if (pair? (cdar line)) (cddar line) (cdar line))])
           (unless (for-all char-whitespace? (string->list text)) (designer-shows?-set! d #t))
           (loop (cdr line) (cons text found)))])))

  (define (split-while keep? items)
    (let loop ([items items] [kept '()])
      (if (and (pair? items) (keep? (car items))) (loop (cdr items) (cons (car items) kept)) (values (reverse kept) items))))

  (define (text-classes t) (if (text-class t) (list (text-class t)) '()))

  (define (text-content d t)
    (apply append (map (lambda (line) (element! d) (append (line-content d line 0) (list "\n"))) (text-lines t))))

  (define (blocks d items)
    (let ([runs '()] [found '()])
      (define (end-text!)
        (set! found (append (reverse (texts-of (lines-of (reverse runs)))) found))
        (set! runs '()))
      ;; An inline element round blocks is cut at each, as CSS cuts its box.
      (let walk ([items items] [path '()])
        (for-each
          (lambda (i)
            (cond
              [(not (piece? i)) (set! runs (cons (cons path i) runs))]
              [(eq? (piece-place i) 'inline) (set! runs (inline-runs i path runs))]
              [(eq? (piece-place i) 'around) (walk (piece-items i) (append path (list i)))]
              [else
               (end-text!)
               (set! found (cons (fold-right (lambda (around datum) (box-element d around (list datum))) (block d i) path) found))]))
          items))
      (end-text!)
      (reverse found)))

  (define (block d p)
    (case (piece-tag p)
      [("hr") (element! d) (vector 'mail/original:rule (list (attributes-of d p '() '())))]
      [("col") (element! d) (vector 'mail/original:column (list (attributes-of d p '() '())))]
      [else
       (let ([inside (blocks d (piece-items p))])
         (cond
           [(null? inside) (element d p 'mail/original:empty 'mail/original:empty '("mail-original-empty") '())]
           [(and (null? (cdr inside)) (text? (car inside)))
            (element d p 'mail/original:text 'mail/original:link-text (text-classes (car inside)) (text-content d (car inside)))]
           [else (box-element d p (map (lambda (b) (if (text? b) (bare-text d b) b)) inside))]))]))

  (define (bare-text d t)
    (element! d)
    (cons* 'mail/original:text
      (list '(tag . "mailtext") (cons 'attributes (map (lambda (class) (cons "class" class)) (text-classes t))))
      (text-content d t)))

  ;;; The style sheet

  (define longest-sheet 400000)

  ;; A picture fetched only under the pointer would tell its server where
  ;; that is.
  (define (pointer? state) (and state (fx>= (string-length state) 6) (string=? ":hover" (substring state 0 6))))

  (define (never address) #f)

  (define (style-sheet d link-color)
    (define looks
      (list-sort (lambda (a b) (string<? (look-class a) (look-class b))) (vector->list (hashtable-values (designer-looks d)))))
    (define entries
      (let loop ([looks looks] [found '()])
        (if (null? looks)
            (list-sort (lambda (a b) (fx< (entry-rank a) (entry-rank b))) found)
            (loop (cdr looks)
              (fold-left
                (lambda (found entry)
                  (let ([others (entry-looks entry)])
                    (entry-looks-set! entry (cons (car looks) others))
                    (if (null? others) (cons entry found) found)))
                found (look-entries (car looks)))))))
    ;; RULES are pairs of whether a rule names a picture Tuna itself
    ;; serves, and its text, the last first.
    (let ([rules '()] [network? #f])
      (define (said-of declarations)
        (define (said serve?)
          (let* ([served? #f] [away? #f]
                 [text (declarations->text declarations
                         (lambda (address)
                           (let* ([url ((designer-picture d) address)] [here? (and url (char=? #\/ (string-ref url 0)))])
                             (cond
                               [(not url) #f]
                               [(not here?) (set! away? #t) url]
                               [serve? (set! served? #t) url]
                               [else #f]))))])
            (values text served? away?)))
        (let-values ([(text served? away?) (said #t)])
          (when away? (set! network? #t))
          ;; One sheet cannot name both, by what is said where they are
          ;; written.
          (if (and served? away?) (said #f) (values text served? away?))))
      (define (rule! looks state declarations ranges)
        (unless (null? declarations)
          (let*-values ([(said served? away?) (if (pointer? state) (values (declarations->text declarations never) #f #f) (said-of declarations))]
                        [(names) (map (lambda (look) (string-append "." (look-class look) (or state ""))) looks)]
                        [(rule) (format "~a~{,~a~}{~a}" (car names) (cdr names) said)] [(at) (ranges->text ranges)]
                        [(text) (if at (format "@container mail-original ~a{~a}" at rule) rule)])
            (counted! (designer-spending d) design-spending-sheet-characters design-spending-sheet-characters-set! (string-length text) longest-sheet
              "styled at too great a length")
            (set! rules (cons (cons served? text) rules)))))
      (define (looks! declarations-of)
        (for-each (lambda (look) (rule! (list look) #f (declarations-of look) every-width)) looks))
      (define (entries! keep?)
        (for-each
          (lambda (entry)
            (let ([rule (entry-rule entry)])
              (rule! (entry-looks entry) (entry-state entry)
                (filter keep? ((if (pointer? (entry-state entry)) colours-alone values) (rule-declarations rule))) (rule-ranges rule))))
          entries))
      (define (normal? declaration) (not (declaration-important? declaration)))
      (define (sheet!) (counted! (designer-spending d) design-spending-sheets design-spending-sheets-set! 1 most-sheets "styled in too many ways"))
      (define (joined rules) (apply string-append (map cdr rules)))
      (define (sheet-here rules) (string-append "@layer defaults.mail-original{" (joined rules) "}"))
      ;; Chromium tells a picture's server the address of the page whose
      ;; style sheet names it, whatever that page's Referrer-Policy says,
      ;; but nothing where the sheet is a data address. No path of Tuna's
      ;; own leads anywhere from there.
      (define (sheet-away rules)
        (string-append "@import url(\"data:text/css;charset=utf-8;base64," (bytevector->base64 (string->utf8 (joined rules)))
          "\") layer(defaults.mail-original);"))
      ;; A later rule wins over an earlier one across sheets as in one.
      (define (sheets-in-order rules)
        (cond
          [(null? rules) '()]
          [else
           (sheet!)
           (let*-values ([(served?) (caar rules)] [(alike rest) (split-while (lambda (rule) (eq? served? (car rule))) rules)])
             (cons ((if served? sheet-here sheet-away) alike) (sheets-in-order rest)))]))
      (when link-color
        (set! rules (list (cons #f (format ":where(.~a .mail-original-link){~a}" (designer-name d) (declarations->text link-color values))))))
      ;; An importance would turn the order of the layers round, and let a
      ;; sender paint over Tuna's cursor, so what has it is written last.
      (looks! look-hints)
      (entries! normal?)
      (looks! (lambda (look) (filter normal? (look-own look))))
      (entries! declaration-important?)
      (looks! (lambda (look) (filter declaration-important? (look-own look))))
      (cond [network? (sheets-in-order (reverse rules))] [else (sheet!) (list (sheet-here (reverse rules)))])))

  ;;; Elements a browser leaves where they are

  (define headings '("h1" "h2" "h3" "h4" "h5" "h6"))

  ;; A browser's parser ends an open li, dd, dt, a, nobr or heading at the
  ;; next, and the end tag Tuna then writes for it would end an element of
  ;; Tuna's own, with the rest of the message outside its page. A sender's
  ;; stood apart by an element Tuna draws as another, or leaves out, so
  ;; the inner one is drawn under a name the parser knows nothing of.
  (define (apart d)
    (define (apart-in d in-item? in-term? in-link? in-nobr? in-heading?)
      (cond
        [(or (string? d) (vector? d)) d]
        [else
         (let* ([tag (cdr (assq 'tag (cadr d)))]
                [tag (cond
                       [(or (and in-item? (string=? tag "li")) (and in-term? (member tag '("dd" "dt")))) (string-append "mail" tag)]
                       [(and in-heading? (member tag headings)) "mailheading"]
                       [(or (and in-link? (string=? tag "a")) (and in-nobr? (string=? tag "nobr"))) "mailspan"]
                       [else tag])]
                [item? (string=? tag "li")] [term? (member tag '("dd" "dt"))]
                [stops? (and (member tag block-names) (not (member tag '("address" "div"))))] [cell? (member tag '("caption" "td" "th"))])
           (cons* (car d) (map (lambda (a) (if (eq? (car a) 'tag) (cons 'tag tag) a)) (cadr d))
             (map (lambda (inside)
                    (apart-in inside (or item? (and in-item? (not stops?))) (or term? (and in-term? (not stops?)))
                      (or (string=? tag "a") (and in-link? (not cell?))) (or (string=? tag "nobr") (and in-nobr? (not cell?)))
                      (member tag headings)))
                  (cddr d))))]))
    (apart-in d #f #f #f #f #f))

  (define (atom-tag d)
    (case (vector-ref d 0) [(mail/original:rule) "hr"] [(mail/original:column) "col"] [else "img"]))

  ;; What a browser would read of what is to be written, by its tags.
  (define (kept-as-nested? d)
    (define (tree d)
      (cond [(string? d) '("span")] [(vector? d) (list (atom-tag d))] [else (cons (cdr (assq 'tag (cadr d))) (map tree (cddr d)))]))
    (define (put out t)
      (put-string out (format "<~a>" (car t)))
      (unless (member (car t) '("hr" "col" "img"))
        (for-each (lambda (t) (put out t)) (cdr t))
        (put-string out (format "</~a>" (car t)))))
    (define (read-tree html) (cons (html-element-name html) (map read-tree (contents html))))
    (let* ([written (tree d)]
           [html (call-with-string-output-port (lambda (out) (put-string out "<!doctype html><body>") (put out written)))]
           [document (read-page 'html->design html)])
      (equal? (list "html" '("head") (list "body" written)) (read-tree (find html-element? (html-document-children document))))))

  ;;; The page

  ;; Each is read alone, or one left open would take the next with it.
  (define (sheets html)
    (define (text-of node) (if (html-text? node) (html-text-data node) ""))
    (let walk ([html html] [found '()])
      (cond
        [(and (html? html) (string=? (html-element-name html) "style"))
         (let ([ranges (media-ranges (component-values (or (attribute html "media") "all")))])
           (if (null? ranges) found (cons (cons (apply string-append (map text-of (contents html))) ranges) found)))]
        [else (fold-left (lambda (found node) (if (html-element? node) (walk node found) found)) found (contents html))])))

  ;; A line's height and a table's text differ in a page written without a
  ;; doctype, or with an old one.
  (define (mode-classes document)
    (let* ([doctype (find html-doctype? (html-document-children document))]
           [id (string-downcase (or (and doctype (html-doctype-public-id doctype)) ""))]
           [starts? (lambda (start) (let ([n (string-length start)]) (and (fx>= (string-length id) n) (string=? start (substring id 0 n)))))]
           [quirks '("mail-original-quirks" "mail-original-close-lines")] [limited '("mail-original-close-lines")])
      (cond
        [(not doctype) quirks]
        [(exists starts? '("-//w3c//dtd xhtml 1.0 transitional" "-//w3c//dtd xhtml 1.0 frameset")) limited]
        [(exists starts? '("-//w3c//dtd html 4.01 transitional" "-//w3c//dtd html 4.01 frameset"))
         (if (html-doctype-system-id doctype) limited quirks)]
        [(exists starts? '("-//w3c//dtd html 4.0 " "-//w3c//dtd html 3" "-//w3c//dtd html 2" "-//ietf//")) quirks]
        [else '()])))

  (define (check html name width picture link most spending)
    (define (refuse-argument message v) (assertion-violation 'html->design message v))
    (unless (string? html) (refuse-argument "not HTML" html))
    (unless (and (string? name) (fx> (string-length name) 0) (char-alphabetic? (string-ref name 0))) (refuse-argument "not a class name" name))
    (unless (and (real? width) (> width 0)) (refuse-argument "not a width" width))
    (unless (procedure? picture) (refuse-argument "not a procedure" picture))
    (unless (procedure? link) (refuse-argument "not a procedure" link))
    (unless (and (fixnum? most) (fx>= most 0)) (refuse-argument "not a number of nodes" most))
    (unless (design-spending? spending) (refuse-argument "not what a message's pages have used" spending)))

  ;; SPENDING is one for all the pages of a message.
  (define (html->design html name width picture link most spending)
    (check html name width picture link most spending)
    (counted! spending design-spending-characters design-spending-characters-set! (string-length html) longest-html "too large")
    (let* ([document (read-page 'html->design html)] [root (find html-element? (html-document-children document))]
           [sheets (reverse (sheets root))] [modes (mode-classes document)]
           ;; Such a page's classes and ids are the same in any case.
           [as-named (if (member "mail-original-quirks" modes) string-downcase values)])
      (counted! spending design-spending-styles design-spending-styles-set! (fold-left (lambda (n sheet) (fx+ n (string-length (car sheet)))) 0 sheets)
        longest-styles "styled at too great a length")
      (let* ([d (make-designer name width picture link (entries-by-key (apply append (map (lambda (sheet) (style-rules (car sheet) (cdr sheet))) sheets)) as-named spending)
                  (make-hashtable string-hash string=?)
                  spending
                  (fxmin (fx+ (design-spending-elements spending) most) most-elements)
                  #f '() 0 +inf.0)]
             [page (piece-of d (root-element root as-named) (make-surroundings #f #f #f #f 0 0 0))]
             [body (and page (find (lambda (i) (and (piece? i) (string=? (piece-tag i) "mailbody"))) (piece-items page)))]
             [link-color (let ([color (and body (attribute (piece-html body) "link"))])
                           (and color (read-declarations (string-append "color:" (legacy-color color)))))]
             [drawn (and body
                         (apart (element d page 'mail/original:box 'mail/original:box (cons name modes) (list (block d body)))))])
        (when (and drawn (not (kept-as-nested? drawn))) (refuse "nested too oddly"))
        (and drawn
             (designer-shows? d)
             (list 'mail/original:page
               (list (cons 'name name) (cons 'narrowest (designer-narrowest d)) (cons 'widest (designer-widest d))
                     (cons 'styles (map shared (style-sheet d link-color))))
               drawn))))))
