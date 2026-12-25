(library (mail style)
  (export declarations declaration-name declaration-items declaration-important? declarations->text background-name? effect? round-dashes? colours-alone tiny? families picture-declaration
          style-rules rule-ranges rule-prelude rule-declarations media-ranges every-width holds-at? ranges->text)
  (import (chezscheme) (mail css) (mail elements))

  (define-record-type declaration
    (sealed #t)
    (fields name items important?))

  ;; RANGES are the message's widths in pixels the rule holds at, each a
  ;; pair of the narrowest and the widest, apart and in order.
  (define-record-type rule
    (sealed #t)
    (fields ranges prelude declarations))

  (define (table-of names)
    (let ([table (make-hashtable string-hash string=?)])
      (for-each (lambda (name) (hashtable-set! table name #t)) names)
      table))

  (define (in? table name) (hashtable-contains? table name))

  (define (with-parts name . parts) (cons name (map (lambda (part) (string-append name "-" part)) parts)))

  ;; Those that lay out and paint an element inside the message. One left
  ;; out could name something of the page's (a layer, a counter, an
  ;; anchor, a container, a transition), take the user's pointer or keys,
  ;; or show what a sender should not learn. Nor are there any by which
  ;; boxes cost a browser more at each level: in WebKit ten grids inside
  ;; one another take minutes. "order" would show text in another order
  ;; than the buffer has it.
  (define properties
    (table-of
      (append
        (with-parts "background" "color" "image" "position" "size" "repeat" "origin" "clip")
        (with-parts "border" "color" "style" "width" "collapse" "spacing" "radius" "top-left-radius" "top-right-radius"
          "bottom-left-radius" "bottom-right-radius")
        (apply append
          (map (lambda (side) (with-parts (string-append "border-" side) "color" "style" "width"))
               '("top" "right" "bottom" "left" "block" "inline" "block-start" "block-end" "inline-start" "inline-end")))
        (apply append
          (map (lambda (name) (with-parts name "top" "right" "bottom" "left" "block" "inline" "block-start" "block-end" "inline-start" "inline-end"))
               '("margin" "padding" "inset")))
        (with-parts "font" "family" "size" "style" "weight" "variant" "stretch")
        (with-parts "text-decoration" "line" "color" "style" "thickness")
        (with-parts "outline" "color" "style" "width" "offset")
        (with-parts "list-style" "type" "position" "image")
        (with-parts "flex" "grow" "shrink" "basis" "direction" "wrap" "flow")
        (with-parts "overflow" "x" "y" "wrap")
        '("align-content" "align-items" "align-self" "bottom" "box-shadow" "box-sizing" "caption-side"
          "clear" "color" "column-gap" "content" "direction" "display" "empty-cells" "float" "gap" "height" "hyphens" "justify-content" "left" "letter-spacing" "line-height" "max-height" "max-width" "min-height" "min-width" "object-fit"
          "object-position" "opacity" "position" "quotes" "right" "row-gap"
          "table-layout" "text-align" "text-indent" "text-overflow" "text-shadow" "text-transform"
          "text-underline-offset" "top" "transform" "transform-origin" "vertical-align" "visibility" "white-space" "width" "word-break" "word-spacing" "word-wrap"
          "z-index"))))

  (define functions
    (table-of
      '("rgb" "rgba" "hsl" "hsla" "calc" "min" "max" "clamp" "linear-gradient" "radial-gradient" "translate" "translatex" "translatey" "rotate")))

  (define units
    (table-of '("" "%" "px" "em" "ex" "ch" "lh" "pt" "pc" "in" "cm" "mm" "q" "deg" "rad" "grad" "turn" "vh")))

  (define with-pictures '("background" "background-image" "list-style" "list-style-image"))

  (define with-strings '("content" "quotes" "list-style" "list-style-type"))

  ;; A page's own fonts are Tuna's, so a family is taken only when it is
  ;; one a sender may expect on the reader's system.
  (define known-families
    (table-of
      '("serif" "sans-serif" "monospace" "cursive" "fantasy" "system-ui" "ui-serif" "ui-sans-serif" "ui-monospace" "ui-rounded" "emoji" "math"
        "inherit" "initial" "unset" "-apple-system" "blinkmacsystemfont" "andale mono" "arial" "arial black" "arial narrow" "avenir" "avenir next"
        "baskerville" "big caslon" "book antiqua" "bookman old style" "brush script mt" "calibri" "cambria" "candara" "cantarell" "century gothic"
        "charter" "comic sans ms" "consolas" "constantia" "copperplate" "corbel" "courier" "courier new" "dejavu sans" "didot" "droid sans"
        "franklin gothic medium" "futura" "garamond" "geneva" "georgia" "gill sans" "helvetica" "helvetica neue" "hoefler text" "impact" "lato" "liberation sans"
        "lucida console" "lucida grande" "lucida sans" "lucida sans unicode" "menlo" "merriweather" "monaco" "montserrat" "ms sans serif" "ms serif" "nimbus sans l"
        "noto sans" "noto serif" "nunito" "nunito sans" "open sans" "optima" "oswald" "oxygen" "oxygen-sans" "palatino" "palatino linotype" "perpetua"
        "playfair display" "poppins" "raleway" "roboto" "roboto mono" "rockwell" "segoe ui" "segoe ui emoji" "apple color emoji" "noto color emoji"
        "source sans pro" "tahoma" "times" "times new roman" "trebuchet ms" "ubuntu" "verdana" "work sans"
        "hiragino sans" "hiragino kaku gothic pro" "meiryo" "ms gothic" "ms pgothic" "yu gothic" "noto sans cjk jp" "noto sans jp" "microsoft yahei"
        "pingfang sc" "pingfang tc" "simsun" "simhei" "malgun gothic" "apple sd gothic neo")))

  (define (ident text) (make-token 'ident text #f))

  (define (ident? item . texts)
    (and (token? item)
         (eq? (token-kind item) 'ident)
         (or (null? texts) (exists (lambda (text) (string-ci=? (token-text item) text)) texts))))

  (define (numeric? item) (and (token? item) (eq? (token-kind item) 'number)))

  (define (value-of number)
    (let ([s (token-text number)]) (string->number (if (char=? (string-ref s 0) #\+) (substring s 1 (string-length s)) s))))

  ;; The page's root and window are Tuna's: the message's own root stands
  ;; at a browser's 16 pixels, and its box is its window.
  (define (own-length number)
    (let ([v (value-of number)] [unit (token-unit number)])
      (cond
        [(in? units unit) number]
        [(or (not v) (> (abs v) 1e6)) #f]
        [(string=? unit "rem") (make-token 'number (format "~a" (inexact (* 16 v))) "px")]
        [(member unit '("vw" "vi")) (make-token 'number (token-text number) "cqw")]
        [else #f])))

  (define (mapped proc items)
    (let loop ([items items] [found '()])
      (if (null? items) (reverse found) (let ([v (proc (car items))]) (and v (loop (cdr items) (cons v found)))))))

  ;; What a style writes beside an element's words is in no buffer: no
  ;; search would find it, and it could make a link say another site than
  ;; the one it is asked about, by letters, by the dots between them, or by
  ;; a character that turns their order. Some characters are letters or
  ;; dots only once they are taken apart.
  (define (could-say? s)
    (exists (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\.) (dropped? c) (joiner? c)))
      (append (string->list s) (string->list (string-normalize-nfkd s)))))

  (define (string-allowed? name s)
    (or (member name '("font" "font-family")) (and (member name with-strings) (not (could-say? s)))))

  (define (clean-value name items)
    (define (clean item)
      (cond
        [(group? item)
         (and (case (group-kind item) [(paren) #t] [(function) (in? functions (group-name item))] [else #f])
              (let ([items (mapped clean (without-blanks (group-items item)))])
                (and items (make-group (group-kind item) (group-name item) items))))]
        [else
         (case (token-kind item)
           [(ident)
            (let ([text (token-text item)])
              (and (not (and (fx>= (string-length text) 2) (string=? (substring text 0 2) "--"))) (not (ident? item "revert" "revert-layer")) item))]
           [(number) (own-length item)]
           [(hash) (and (for-all (lambda (c) (string->number (string c) 16)) (string->list (token-text item))) item)]
           [(string) (and (string-allowed? name (token-text item)) item)]
           [(url) (and (member name with-pictures) item)]
           [(delim) (and (delim? item "," "/" "*" "+" "-") item)]
           [else #f])]))
    (and (pair? items) (mapped clean items)))

  (define comma (make-token 'delim "," #f))

  (define (family-name part)
    (cond
      [(null? part) ""]
      [(and (null? (cdr part)) (token? (car part)) (eq? (token-kind (car part)) 'string)) (token-text (car part))]
      [(for-all ident? part) (format "~a~{ ~a~}" (token-text (car part)) (map token-text (cdr part)))]
      [else ""]))

  (define (families items)
    (let* ([known (filter (lambda (part) (in? known-families (string-downcase (family-name part)))) (map without-blanks (split-at items ",")))]
           [known (list-head known (fxmin (length known) most-listed))])
      (if (null? known) (list (ident "serif")) (apply append (car known) (map (lambda (part) (cons comma part)) (cdr known))))))

  (define (font-size? item)
    (or (and (numeric? item) (or (not (string=? (token-unit item) "")) (eqv? (value-of item) 0)))
        (group? item)
        (ident? item "xx-small" "x-small" "small" "medium" "large" "x-large" "xx-large" "smaller" "larger")))

  (define (font items)
    (let loop ([rest items] [before '()])
      (cond
        [(null? rest) (and (fx= (length items) 1) (ident? (car items) "inherit" "initial" "unset") items)]
        [(font-size? (car rest))
         (let* ([height? (and (pair? (cdr rest)) (pair? (cddr rest)) (delim? (cadr rest) "/"))] [n (if height? 3 1)])
           (append (reverse before) (list-head rest n) (families (list-tail rest n))))]
        [else (loop (cdr rest) (cons (car rest) before))])))

  ;;; What a browser is given to do

  ;; The browser does the work of a value for each element that has it,
  ;; again after a key.
  (define most-listed 16)
  (define most-items 200)
  (define deepest-value 6)

  (define (short? items)
    (define (left-after items depth left)
      (cond
        [(or (fx> depth deepest-value) (fx> (length (split-at items ",")) most-listed)) #f]
        [else
         (fold-left
           (lambda (left item) (and left (fx> left 0) (if (group? item) (left-after (group-items item) (fx+ depth 1) (fx- left 1)) (fx- left 1))))
           left items)]))
    (and (left-after items 0 most-items) #t))

  (define (starts? name start) (let ([n (string-length start)]) (and (fx>= (string-length name) n) (string=? start (substring name 0 n)))))

  (define (background-name? name) (starts? name "background"))

  (define (color? item)
    (if (group? item)
        (member (group-name item) '("rgb" "rgba" "hsl" "hsla"))
        (memq (token-kind item) '(ident hash))))

  (define (at-least? n item) (let ([v (value-of item)]) (or (eqv? v 0) (and v (>= v n)))))

  (define most-shadows 4)
  (define most-backgrounds 2)
  (define widest-shadow 40)

  ;; A blur costs by its size. That of a text is inherited, and done for
  ;; each line in the box.
  (define (light-shadows? items blurred?)
    (define (light? shadow)
      (let ([lengths (filter numeric? shadow)])
        (and (for-all (lambda (item) (or (color? item) (numeric? item))) shadow)
             (for-all
               (lambda (item) (and (member (token-unit item) '("" "px")) (let ([v (value-of item)]) (and v (<= (abs v) widest-shadow)))))
               lengths)
             (or blurred? (fx< (length lengths) 3) (eqv? 0 (value-of (caddr lengths)))))))
    (for-all light? (split-at items ",")))

  ;; Firefox paints a gradient's tiles one by one where they do not lie on
  ;; whole pixels, and hangs on those of a few.
  (define (large-tile? item)
    (or (ident? item)
        (delim? item ",")
        (and (numeric? item)
             (case (token-unit item) [("" "px") (at-least? 16 item)] [("%") (at-least? 10 item)] [else #f]))))

  (define (large-tiles? items)
    (let loop ([items items])
      (or (null? items)
          (and (or (not (delim? (car items) "/")) (for-all large-tile? (list-head (cdr items) (fxmin 2 (length (cdr items))))))
               (loop (cdr items))))))

  (define (light? name items)
    (define listed (length (split-at items ",")))
    (and (short? items)
         (or (not (background-name? name)) (fx<= listed most-backgrounds))
         (case name
           [("box-shadow") (and (fx<= listed most-shadows) (light-shadows? items #t))]
           [("text-shadow") (and (fx<= listed most-shadows) (light-shadows? items #f))]
           [("background-size") (for-all large-tile? items)]
           [("background") (large-tiles? items)]
           [else #t])))

  ;; A share of the height around a box, which is mostly its own text's,
  ;; is laid out twice and more, and again at each level.
  (define (height-of-its-own? items)
    (for-all
      (lambda (item)
        (cond
          [(group? item) (height-of-its-own? (group-items item))]
          [(numeric? item) (not (string=? (token-unit item) "%"))]
          [(ident? item) (ident? item "auto" "none" "inherit" "initial" "unset")]
          [else #t]))
      items))

  (define displays
    (table-of
      '("none" "contents" "block" "inline" "inline-block" "flow-root" "list-item" "flex" "inline-flex" "table" "inline-table" "table-caption" "table-cell"
        "table-column" "table-column-group" "table-footer-group" "table-header-group" "table-row" "table-row-group" "inherit" "initial" "unset")))

  (define (display-of items)
    (cond
      [(or (null? items) (pair? (cdr items)) (not (ident? (car items)))) #f]
      [(ident? (car items) "grid" "inline-grid") (list (ident "block"))]
      [else (and (in? displays (string-downcase (token-text (car items)))) items)]))

  ;; A search and the question on a link read the buffer, so boxes stand
  ;; in the order it has them.
  (define (unreversed items)
    (map (lambda (item)
           (cond [(ident? item "row-reverse") (ident "row")]
                 [(ident? item "column-reverse") (ident "column")]
                 [(ident? item "wrap-reverse") (ident "wrap")]
                 [else item]))
         items))

  ;; ITEMS as Tuna takes them for the declaration NAME, or #f.
  (define (taken name items)
    (let ([items (case name
                   [("font-family") (families items)]
                   [("font") (font items)]
                   [("display") (display-of items)]
                   [("height" "min-height") (if (height-of-its-own? items) items (list (ident "auto")))]
                   [("max-height") (if (height-of-its-own? items) items (list (ident "none")))]
                   [("flex-direction" "flex-flow" "flex-wrap") (unreversed items)]
                   [else items])])
      (and items (light? name items) items)))

  ;; What is fixed to the window or sticks to its edge would cover what is
  ;; Tuna's and take its clicks in WebKit, which does not clip it to the
  ;; box around it. A buffer holds a message's spaces as its page shows
  ;; them, each a place for point, so the browser is not to collapse them.
  (define (written name items)
    (define (word? . texts) (apply ident? (car items) texts))
    (cond
      [(and (string=? name "position") (word? "fixed")) (list (ident "absolute"))]
      [(and (string=? name "position") (word? "sticky" "-webkit-sticky")) (list (ident "relative"))]
      [(and (string=? name "white-space") (word? "normal" "pre-line")) (list (ident "pre-wrap"))]
      [(and (string=? name "white-space") (word? "nowrap")) (list (ident "pre"))]
      [else items]))

  (define (without-importance items)
    (let ([back (reverse items)])
      (if (and (pair? back) (ident? (car back) "important") (pair? (cdr back)) (delim? (cadr back) "!"))
          (values (reverse (cddr back)) #t)
          (values items #f))))

  (define (declaration-of items)
    (and (pair? items)
         (ident? (car items))
         (pair? (cdr items))
         (delim? (cadr items) ":")
         (let-values ([(name) (string-downcase (token-text (car items)))] [(value important?) (without-importance (cddr items))])
           (and (in? properties name)
                (let* ([value (clean-value name value)] [value (and value (taken name value))])
                  (and value (make-declaration name value important?)))))))

  ;; Under the pointer an element changes in these alone, so nothing
  ;; comes to be there, or to be fetched.
  (define (colours-alone ds)
    (filter
      (lambda (d)
        (member (declaration-name d)
          '("background" "background-color" "border-color" "color" "opacity" "text-decoration" "text-decoration-color" "text-decoration-line")))
      ds))

  (define (declarations items) (filter values (map (lambda (part) (declaration-of (without-blanks part))) (split-at items ";"))))

  (define (picture-declaration address)
    (make-declaration "background-image" (list (make-token 'url address #f)) #f))

  ;; What costs a browser by the box, and most where boxes lie on one
  ;; another.
  (define (effect? d) (and (member (declaration-name d) '("box-shadow" "opacity" "transform")) #t))

  ;; Dashes round a corner are each drawn alone, all along a box of any
  ;; height.
  (define (round-dashes? ds)
    (define (dashes? d)
      (and (or (starts? (declaration-name d) "border") (starts? (declaration-name d) "outline"))
           (exists (lambda (item) (ident? item "dotted" "dashed" "inherit")) (declaration-items d))))
    (and (exists dashes? ds)
         (exists (lambda (d) (member (declaration-name d) corners)) ds)))

  (define corners '("border-radius" "border-top-left-radius" "border-top-right-radius" "border-bottom-left-radius" "border-bottom-right-radius"))

  ;; A picture in a box a pixel wide or high shows nothing and tells its
  ;; sender that it was fetched.
  (define (tiny? ds)
    (exists
      (lambda (d)
        (let ([item (car (declaration-items d))])
          (and (member (declaration-name d) '("width" "height"))
               (numeric? item)
               (memv (value-of item) '(0 1))
               (member (token-unit item) '("" "px"))
               #t)))
      ds))

  ;; PICTURE takes an address as written and returns the one to fetch or #f.
  (define (declarations->text ds picture)
    (define never? (tiny? ds))
    (define (drawn item)
      (if (and (token? item) (eq? (token-kind item) 'url))
          (let ([address (and (not never?) (picture (token-text item)))]) (if address (make-token 'url address #f) (ident "none")))
          item))
    (call-with-string-output-port
      (lambda (out)
        (for-each
          (lambda (d)
            (put-string out (declaration-name d))
            (put-char out #\:)
            (put-string out (values->text (map drawn (written (declaration-name d) (declaration-items d)))))
            (put-char out #\;))
          ds))))

  ;;; Rules

  (define every-width '((0 . +inf.0)))

  (define (holds-at? ranges width) (exists (lambda (r) (<= (car r) width (cdr r))) ranges))

  (define (united ranges)
    (let loop ([ranges (list-sort (lambda (a b) (< (car a) (car b))) ranges)] [found '()])
      (cond
        [(null? ranges) (reverse found)]
        [(and (pair? found) (<= (caar ranges) (cdar found)))
         (loop (cdr ranges) (cons (cons (caar found) (max (cdar found) (cdar ranges))) (cdr found)))]
        [else (loop (cdr ranges) (cons (car ranges) found))])))

  (define (common a b)
    (united
      (apply append
        (map (lambda (r)
               (filter (lambda (r) (<= (car r) (cdr r))) (map (lambda (q) (cons (max (car r) (car q)) (min (cdr r) (cdr q)))) b)))
             a))))

  (define (pixels item)
    (and (numeric? item)
         (let ([v (value-of item)])
           (and v
                (>= v 0)
                (cond [(member (token-unit item) '("px" "")) v] [(member (token-unit item) '("em" "rem")) (* 16 v)] [else #f])))))

  ;; What a query asks of its window it asks of the message's box. Of the
  ;; device it is told nothing but that it shows a light screen.
  (define (feature-range items)
    (and (fx= (length items) 3)
         (ident? (car items))
         (delim? (cadr items) ":")
         (let ([name (string-downcase (token-text (car items)))] [value (caddr items)])
           (cond
             [(member name '("min-width" "min-device-width")) (let ([v (pixels value)]) (and v (cons v +inf.0)))]
             [(member name '("max-width" "max-device-width")) (let ([v (pixels value)]) (and v (cons 0 v)))]
             [(or (and (string=? name "prefers-color-scheme") (ident? value "light"))
                  (and (string=? name "-webkit-min-device-pixel-ratio") (eqv? (pixels value) 0)))
              (car every-width)]
             [else #f]))))

  (define (query-ranges items)
    (let loop ([items (without-blanks items)] [ranges every-width])
      (cond
        [(null? items) ranges]
        [(ident? (car items) "only" "and" "screen" "all") (loop (cdr items) ranges)]
        [(and (group? (car items)) (eq? (group-kind (car items)) 'paren) (feature-range (without-blanks (group-items (car items)))))
         => (lambda (range) (loop (cdr items) (common ranges (list range))))]
        [else '()])))

  ;; Lists of queries inside one another could multiply without end.
  (define most-queries 16)

  (define (media-ranges items)
    (let ([queries (split-at items ",")])
      (if (fx> (length queries) most-queries) '() (united (apply append (map query-ranges queries))))))

  (define (curly? item) (and (group? item) (eq? (group-kind item) 'curly)))

  (define (at-rule? items) (and (pair? items) (token? (car items)) (eq? (token-kind (car items)) 'at)))

  ;; RANGES are those of the style element's own media.
  (define (style-rules text ranges)
    (define (rules items ranges found)
      (let loop ([items items] [prelude '()] [found found])
        (cond
          [(null? items) found]
          [(and (null? prelude) (blank? (car items))) (loop (cdr items) prelude found)]
          [(curly? (car items))
           (let ([prelude (reverse prelude)] [inside (group-items (car items))])
             (loop (cdr items) '()
               (cond
                 [(not (at-rule? prelude)) (cons (make-rule ranges prelude (declarations inside)) found)]
                 [(string=? (token-text (car prelude)) "media")
                  (let ([ranges (common ranges (media-ranges (cdr prelude)))])
                    (if (or (null? ranges) (fx> (length ranges) most-queries)) found (rules inside ranges found)))]
                 [else found])))]
          [(and (delim? (car items) ";") (at-rule? (reverse prelude))) (loop (cdr items) '() found)]
          [else (loop (cdr items) (cons (car items) prelude) found)])))
    (reverse (rules (component-values text) ranges '())))

  (define (ranges->text ranges)
    (define (range->text r)
      (string-append "("
        (if (> (car r) 0) (format "(min-width: ~apx)" (car r)) "")
        (if (and (> (car r) 0) (< (cdr r) +inf.0)) " and " "")
        (if (< (cdr r) +inf.0) (format "(max-width: ~apx)" (cdr r)) "")
        ")"))
    (and (not (equal? ranges every-width))
         (fold-left (lambda (text r) (string-append text " or " (range->text r))) (range->text (car ranges)) (cdr ranges)))))
