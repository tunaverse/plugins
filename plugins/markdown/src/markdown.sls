#!tuna
(plugin markdown)
(import (buffers) (document) (views) (ui) (commands) (keys) (editing) (faces) (web) (haml) (browse-url) (modes)
        (languages) (text) (syntax) (comment-syntax) (indentation) (jobs) (syntax-highlighting) (outline) (files)
        (layout) (jump-history) (hooks) (options) (md4c) (markdown unfinished) (markdown anchors) (markdown table) (tables)
        (ask) (saved) (kill-ring) (search) (undo) (projects) (folding) (unicode-width) (rich-text) (paths)
        (only (rich-text picture) picture-points-fit?))

(define %self (current-owner))

;; This module defines do as a command, so its own code loops with named
;; let.

(module %convert (blocks->datums keep-line-breaks?)

  (define keep-line-breaks? (make-thread-parameter #f))

  (define (blocks->datums records first)
    (let loop ([records records] [key first] [acc `()])
      (if (null? records)
          (reverse acc)
          (loop (cdr records) (fx+ key 1) (cons (block->datum (car records) key) acc)))))

  (define (block->datum b key)
    (cond
      [(markdown-paragraph? b) (apply rich-text:paragraph `((key . ,key)) (text-content (markdown-paragraph-inlines b)))]
      [(markdown-heading? b)
       (apply rich-text:heading `((key . ,key) (level . ,(markdown-heading-level b))) (text-content (markdown-heading-inlines b)))]
      [(markdown-code-block? b)
       (let ([text (markdown-code-block-text b)])
         (apply rich-text:code-block `((key . ,key) (language . ,(markdown-code-block-language b)))
           (if (string=? text "") `() (cons text `()))))]
      [(markdown-quote? b) (apply rich-text:quote `((key . ,key)) (blocks->datums (markdown-quote-blocks b) 0))]
      [(markdown-list? b)
       (apply rich-text:list `((key . ,key) (tight . ,(markdown-list-tight? b)))
         (let ([first (and (markdown-list-ordered? b) (markdown-list-first-number b))])
           (let loop ([items (markdown-list-items b)] [key 0])
             (if (null? items)
                 `()
                 (cons (item->datum (car items) key (and first (+ first key))) (loop (cdr items) (fx+ key 1)))))))]
      [(markdown-table? b)
       (let ([alignments (markdown-table-alignments b)])
         (apply rich-text:table `((key . ,key) (columns . ,(length alignments)))
           (table-row-datum (markdown-table-header b) alignments 0 #t)
           (let loop ([rows (markdown-table-rows b)] [key 1])
             (if (null? rows)
                 `()
                 (cons (table-row-datum (car rows) alignments key #f) (loop (cdr rows) (fx+ key 1)))))))]
      [(markdown-rule? b) (rich-text:rule `((key . ,key)))]
      [else (assertion-violation `markdown "unknown md4c block" b)]))

  (define (item->datum b key number)
    (apply rich-text:item
      `((key . ,key) ,@(if number `((marker . ,(format "~a." number))) `())
        ,@(if (markdown-item-task? b) `((task . ,(if (markdown-item-checked? b) `checked `unchecked))) `()))
      (blocks->datums (markdown-item-blocks b) 0)))

  (define (table-row-datum cells alignments key header?)
    (apply rich-text:table-row `((key . ,key))
      (let loop ([cells cells] [alignments alignments] [key 0])
        (if (null? cells)
            `()
            (let ([align (and (pair? alignments) (car alignments))])
              (cons (apply rich-text:table-cell
                      `((key . ,key) ,@(if header? `((header . #t)) `()) ,@(if align `((align . ,align)) `()))
                      (text-content (car cells)))
                    (loop (cdr cells) (if (pair? alignments) (cdr alignments) alignments) (fx+ key 1))))))))

  (define (text-content inlines)
    (joined (inlines->datums inlines #f) "\n"))

  (define (inlines->datums inlines in-link?)
    (fold-right (lambda (x acc) (inline->datums x in-link? acc)) `() inlines))

  ;; A link cannot hold another, so a link or image in a link's label is
  ;; its label. The text may be anyone's, such as a model's reply, so a
  ;; link to an address browse-url would not open is its label too.
  (define (inline->datums x in-link? acc)
    (cond
      [(markdown-text? x) (cons (markdown-text-string x) acc)]
      [(markdown-line-break? x) (cons (if (or (markdown-line-break-hard? x) (keep-line-breaks?)) "\n" " ") acc)]
      [(markdown-span? x)
       (cons (apply (case (markdown-span-kind x)
                      [(emphasis) rich-text:emphasis]
                      [(strong) rich-text:strong]
                      [(strikethrough) rich-text:strikethrough]
                      [(code) rich-text:code]
                      [else (assertion-violation `markdown "unknown md4c span" (markdown-span-kind x))])
               `()
               (joined (inlines->datums (markdown-span-inlines x) in-link?) ""))
             acc)]
      [(and (markdown-link? x) (browse-url:openable? (markdown-link-href x)))
       (let ([label (inlines->datums (markdown-link-inlines x) #t)])
         (if in-link?
             (append label acc)
             (cons (apply rich-text:link `((href . ,(markdown-link-href x))) (joined label "")) acc)))]
      [(markdown-link? x) (append (inlines->datums (markdown-link-inlines x) in-link?) acc)]
      [(and (markdown-image? x) (browse-url:openable? (markdown-image-src x)))
       (let ([label (let ([text (markdown-inlines-text (markdown-image-inlines x))])
                      (if (string=? text "") "image" text))])
         (cons (if in-link? label (rich-text:link `((href . ,(markdown-image-src x))) label)) acc))]
      [(markdown-image? x) (append (inlines->datums (markdown-image-inlines x) in-link?) acc)]
      [else (assertion-violation `markdown "unknown md4c inline" x)]))

  ;; Adjacent strings are one, as a document reads them back, so that an
  ;; unchanged block is equal? to what the buffer holds.
  (define (joined datums end)
    (let loop ([ds datums] [acc `()])
      (cond
        [(null? ds)
         (reverse
           (cond
             [(string=? end "") acc]
             [(and (pair? acc) (string? (car acc))) (cons (string-append (car acc) end) (cdr acc))]
             [else (cons end acc)]))]
        [(not (string? (car ds))) (loop (cdr ds) (cons (car ds) acc))]
        [(string=? (car ds) "") (loop (cdr ds) acc)]
        [(and (pair? acc) (string? (car acc))) (loop (cdr ds) (cons (string-append (car acc) (car ds)) (cdr acc)))]
        [else (loop (cdr ds) (cons (car ds) acc))]))))

(import %convert)

(define (%check-text who text)
  (unless (string? text)
    (assertion-violation who "not a string" text)))

(define blocks
  (case-lambda
    [(text) (blocks text #f)]
    ;; As some who write Markdown mean it, such as one who types a message.
    [(text every-line-break?)
     (%check-text `markdown:blocks text)
     (parameterize ([keep-line-breaks? (and every-line-break? #t)])
       (blocks->datums (markdown-parse text) 0))]))

(define (unfinished-blocks text)
  (%check-text `markdown:unfinished-blocks text)
  (let ([records (markdown-parse text)])
    (if (null? records)
        `()
        (let* ([n (fx- (length records) 1)] [source (unfinished-source text (list-ref records n))])
          (if source
              (append (blocks->datums (list-head records n) 0) (blocks->datums (markdown-parse source) n))
              (blocks->datums records 0))))))

(tables:define-table keymap "Keys in Markdown buffers.")

(hooks:define-hook mode-hook
  "Called in each buffer that turns on markdown:mode, after text:mode-hook.")

(modes:define-major-mode mode
  (parent text:mode)
  (lighter "Markdown")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "markdown"
  (mode mode)
  (aliases "md" "pandoc")
  (file-names "md" "markdown" "mkd" "mdown" "mkdn" "mdwn" "mdx")
  (block-comments ("<!--" "-->")))

(options:define-option indent-on-enter #t (lambda (v) (memq v `(#f #t indent-and-new-item)))
  "#t: RET indents the new line to the line it ends; indent-and-new-item: also, in a list item, starts an item like it, or ends the list on an empty one; #f: RET only breaks the line.")

(define markup `markdown.markup)
(define markup.heading `markdown.markup.heading)
(define markup.list `markdown.markup.list)
(define markup.quote `markdown.markup.quote)
(define markup.rule `markdown.markup.rule)
(define markup.table `markdown.markup.table)
(define markup.reference `markdown.markup.reference)
(define markup.footnote `markdown.markup.footnote)
(define markup.tag `markdown.markup.tag)

(define callout `markdown.callout)
(define callout.note `markdown.callout.note)
(define callout.tip `markdown.callout.tip)
(define callout.important `markdown.callout.important)
(define callout.warning `markdown.callout.warning)
(define callout.caution `markdown.callout.caution)

;; Renumbering edits after a wait for the parse, in a later batch than the
;; command's own edits, so one group holds both and one undo takes both.
(define-syntax %list-command
  (syntax-rules ()
    [(_ who view s body ...)
     (let ([view (views:command-view who)])
       (undo:with-edit-group (views:buffer view)
         (let* ([s (%command-structure who view)] [marks (%cursor-marks s view)])
           body ...
           (%renumber-after! view marks))))]))

(options:define-option rich-view? #t boolean?
  "Whether a buffer that visits a file opens in the rich view, which hides the text's symbols and gives it the look they stand for; markdown:toggle-rich-view switches one view. A buffer that visits no file opens raw.")

(options:define-option rich-view-width 80 (lambda (v) (or (not v) (and (fixnum? v) (fx> v 0))))
  "How many columns wide the rich view's text is at most, as views:text-width; #f for the view's width.")

(define (%rich-settings)
  `((,views:hide-markup? . #t) (,views:text-face . ,faces:variable-pitch) (,views:text-width . ,(rich-view-width))))

(define (%mode-settings)
  (when (and (rich-view?) (files:path (buffers:current)))
    (for-each (lambda (setting) (options:set-local! (car setting) (cdr setting))) (%rich-settings)))
  (options:set-local! views:tab-width 4)
  (options:set-local! comment-syntax:column 0)
  (hooks:add-local! editing:media-handlers media-handler))

(commands:define-command (enter-key)
  "In a Markdown table in the text, moves to the next row as markdown:table-next-row does; elsewhere breaks the line at each cursor, keeping the blanks before the break; as markdown:indent-on-enter says, indents each new line to the line it ends, and in a list item starts a new item."
  (let* ([view (views:command-view `markdown:enter-key)] [b (views:buffer view)])
    (cond
      [(%table-at-point? `markdown:enter-key view #f) (table-next-row)]
      [(eq? (buffers:with-buffer b (indent-on-enter)) `indent-and-new-item)
       (%list-command `markdown:enter-key view s (%edit-at-cursors `markdown:enter-key %enter-plan))]
      [else (%enter-key view b)])))

(define (%enter-key view b)
  (editing:newline 1)
  (when (buffers:with-buffer b (indent-on-enter))
    (for-each
      (lambda (c)
        (let* ([doc (buffers:document b)] [p (views:cursor-point c)]
               [above (indentation:text-start doc (fx- (document:line doc p) 1))])
          (indentation:line-to! b p
            (indentation:column b (indentation:blanks-end doc above (document:length doc))))))
      (views:cursors view))))

(define (%empty-item? doc bounds p)
  (let ([after (%skip-blanks doc (if (%bounds-checkbox bounds)
                                     (fx+ (%item-box (%bounds-item bounds)) 3)
                                     (%item-marker-end (%bounds-item bounds))))])
    (and (fx= after (%eol doc after)) (fx= (%eol doc (%bounds-begin bounds)) (%eol doc p)))))

(define (%outdent-empty-plan s b p)
  (let* ([doc (buffers:document b)] [bounds (and (not (%code-at s p)) (%bounds-at s b p))])
    (and bounds (buffers:with-buffer b (outdent-empty-item)) (%parent-bounds s b bounds) (%empty-item? doc bounds p)
         (let* ([a (%bol doc (%item-marker-start (%bounds-item bounds)))] [z (%eol doc p)]
                [text (%new-item-text s b bounds 4 a "\n")])
           (cons (cons (%edit a z text) `()) (fx+ a (string-length text)))))))

(define (%enter-plan s b p mark)
  (let* ([doc (buffers:document b)] [bounds (and (not (%code-at s p)) (%bounds-at s b p))])
    (cond
      [(%outdent-empty-plan s b p) => (lambda (plan) (values (car plan) (cdr plan) #f))]
      [(and bounds (%empty-item? doc bounds p))
       (let ([a (%bounds-begin bounds)] [z (%eol doc p)])
         (values (cons (%edit a z "\n") `()) (fx+ a 1) #f))]
      [bounds ((%list-item-plan (commands:prefix-number)) s b p mark)]
      [else
       (let* ([indent (indentation:blanks b 0 (%indentation b p))] [after (%skip-blanks doc p)])
         (values (cons (%edit p after (string-append "\n" indent)) `()) (fx+ p 1 (string-length indent)) #f))])))

(options:define-option gfm-uppercase-checkbox #f boolean?
  "When true, checking a task box writes X rather than x.")

(options:define-option front-matter #t boolean?
  "When true, text between --- or +++ lines at the start of a Markdown buffer is metadata, not Markdown."
  (lambda (v) (syntax-highlighting:update!)))

(define %flag-names (remq `collapse-whitespace (enum-set->list (enum-set-universe markdown-default-flags))))

(options:define-option dialect `(permissive-url-autolinks tables strikethrough tasklists superscripts subscripts footnotes)
  (lambda (v) (and (list? v) (for-all (lambda (flag) (memq flag %flag-names)) v)))
  "The md4c flags a Markdown buffer's text is read with: extensions such as footnotes and tables, and deviations from CommonMark such as no-html-spans. collapse-whitespace is refused: it changes only white space in rendered text, which a buffer shows as written, and leaves md4c's ranges inexact."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option wiki-link-alias-first #t boolean?
  "When true, a wiki link [[text|page]] links to the part after the bar; otherwise [[page|text]] links to the part before it."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option uri-types
  `("acap" "cid" "data" "dav" "fax" "file" "ftp" "geo" "gopher" "http" "https" "imap" "ldap" "mailto" "mid" "message"
    "modem" "news" "nfs" "nntp" "pop" "prospero" "rtsp" "service" "sip" "tel" "telnet" "tip" "urn" "vemmi" "wais")
  (lambda (v) (and (list? v) (for-all string? v)))
  "The schemes of the bare addresses in a Markdown buffer's text that are links, such as tel:+1-555-0100, besides those md4c reads as autolinks."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option fontify-code-blocks-natively #t boolean?
  "When true, a fenced code block's text is coloured as its language, as the language's highlighter colours a buffer of it."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option fontify-code-block-default-language #f (lambda (v) (or (not v) (string? v)))
  "The language a fenced code block that names none is coloured as, or #f to colour it as code."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option fontify-front-matter-natively #t boolean?
  "When true, front matter between --- lines is coloured as YAML and between +++ lines as TOML."
  (lambda (v) (syntax-highlighting:update!)))

(options:define-option link-space-sub-char "_" string?
  "The text that stands for each space of a wiki link's page in the name of the file it links to.")

(tables:define-table source-link-keymap "Keys on a link in a Markdown buffer's text.")

(tables:define-table task-box-keymap "Keys on a task item's box in a Markdown buffer's text.")

(buffers:define-layer source-links (evaporate) (keymap source-link-keymap))

(buffers:define-layer task-boxes (evaporate) (keymap task-box-keymap))

(buffers:define-layer %literal (evaporate))

(define (%draw-rule node view) (haml (:span.markdown-rule ([role "separator"]))))

(buffers:define-kind %rule (content atom) (draw %draw-rule))

;; As wide as the character it stands for in the code font, whatever font
;; has the bullet, so that the line's text stays where it is.
(define (%draw-bullet node view)
  (haml (:span.markdown-bullet "•")))

(buffers:define-kind %bullet (content atom) (draw %draw-bullet))

(define (%draw-box node view)
  (haml (:span.markdown-box (:input ([type "checkbox"] [tabindex "-1"] [checked (document:node-attribute node `checked #f)])))))

(buffers:define-kind %box (content atom) (keymap task-box-keymap) (draw %draw-box))

(define (%draw-table node view) (haml (:div.markdown-table (views:draw-children view node))))

(buffers:define-kind %table (content nodes) (draw %draw-table))

;; Text of a table that is drawn: a character that is written as several
;; has where those END.
(define (%draw-words node view)
  (let* ([start (views:datum-position)] [end (document:node-attribute node `end #f)] [children (views:draw-children view node)]
         [p (and start (fx+ start (document:node-attribute node `offset 0)))])
    (cond
      [(not p) children]
      [end (haml (:span ([data-tuna-at (views:position-mark p)] [data-to (fx+ start end)]) children))]
      [else (haml (:span ([data-tuna-at (views:text-position-mark p)]) children))])))

(buffers:define-kind %words (inline) (draw %draw-words))

;; A cell or a link of a table that is drawn, marked with its place in the
;; text, which a press on it and a cursor that comes from above go to.
(define (%draw-placed node view)
  (let* ([start (views:datum-position)] [p (and start (fx+ start (document:node-attribute node `offset 0)))]
         [address (document:node-attribute node `address #f)] [children (views:draw-children view node)])
    (if address
        (haml (:a.ui-link ([role "link"] [title address] [data-tuna-at (and p (views:position-mark p))] [data-to (and p (fx+ p 1))]) children))
        (haml (:span.markdown-cell ([data-tuna-at (and p (views:position-mark p))] [data-to (and p (fx+ p 1))]) children)))))

(buffers:define-kind %placed (inline) (draw %draw-placed))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (markdown highlight))
  (serve input emit receive make-highlight))

(define %face-roles
  `((markup . ,markup) (markup-heading . ,markup.heading) (markup-list . ,markup.list) (markup-quote . ,markup.quote)
    (markup-rule . ,markup.rule) (markup-table . ,markup.table) (markup-reference . ,markup.reference)
    (markup-footnote . ,markup.footnote) (markup-tag . ,markup.tag) (entity . ,faces:variable) (heading-1 . ,faces:markup.heading.1) (heading-2 . ,faces:markup.heading.2)
    (heading-3 . ,faces:markup.heading.3) (heading-4 . ,faces:markup.heading.4) (heading-5 . ,faces:markup.heading.5)
    (heading-6 . ,faces:markup.heading.6) (italic . ,faces:markup.italic) (strong . ,faces:markup.strong)
    (strikethrough . ,faces:markup.strikethrough) (raw . ,faces:markup.raw) (raw-block . ,faces:markup.raw.block)
    (link . ,faces:markup.link) (url . ,faces:markup.link.url) (title . ,faces:comment) (blockquote . ,faces:markup.quote)
    (box . ,faces:constant.builtin) (underline . ,faces:markup.underline) (constant . ,faces:constant)
    (language . ,faces:type) (info . ,faces:string) (key . ,faces:variable) (value . ,faces:string)
    (comment . ,faces:comment) (tag . ,faces:type) (attribute . ,faces:variable) (attribute-value . ,faces:string)
    (callout . ,callout) (callout-note . ,callout.note) (callout-tip . ,callout.tip) (callout-important . ,callout.important)
    (callout-warning . ,callout.warning) (callout-caution . ,callout.caution) (fixed-pitch . ,faces:fixed-pitch) (math . ,faces:string) (highlight . ,faces:match) (code-block . markdown.code-block)))

;; The data's version is syntax-highlighting:data-version's, never kept
;; here: data equal to the last moves that version without reaching the
;; input procedure.
(define %data (make-weak-eq-hashtable))

(define (%highlight-input buffer language data)
  (when (and data (%markdown-buffer? buffer)) (eq-hashtable-set! %data buffer data))
  (append (cons %face-roles (%reading buffer))
          `(,(fontify-code-blocks-natively) ,(fontify-front-matter-natively) ,(fontify-code-block-default-language))))

(define (reading buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:reading "not a buffer" buffer))
  (cons %face-roles (%reading buffer)))

(define-record-type (%structure-record %make-structure %structure?)
  (sealed #t)
  (fields (immutable version %structure-version) (immutable data %structure-data)))

(define (%structure-text-end s) (vector-ref (%structure-data s) 0))
(define (%structure-headings s) (vector-ref (%structure-data s) 1))
(define (%structure-items s) (vector-ref (%structure-data s) 2))
(define (%structure-lists s) (vector-ref (%structure-data s) 3))
(define (%structure-codes s) (vector-ref (%structure-data s) 4))
(define (%structure-rules s) (vector-ref (%structure-data s) 5))
(define (%structure-spans s) (vector-ref (%structure-data s) 6))
(define (%structure-definitions s) (vector-ref (%structure-data s) 7))
(define (%structure-links s) (vector-ref (%structure-data s) 8))
(define (%structure-footnotes s) (vector-ref (%structure-data s) 9))
(define (%structure-markers s) (vector-ref (%structure-data s) 10))
(define (%structure-footnote-seed s) (vector-ref (%structure-data s) 11))
(define (%structure-front-matter-end s) (vector-ref (%structure-data s) 12))
(define (%structure-html s) (vector-ref (%structure-data s) 13))
(define (%structure-hidden s) (vector-ref (%structure-data s) 14))

(define (%definition-label d) (vector-ref d 0))
(define (%definition-start d) (vector-ref d 1))
(define (%definition-end d) (vector-ref d 2))
(define (%definition-url-start d) (vector-ref d 3))
(define (%definition-url-end d) (vector-ref d 4))

(define (%link-kind x) (vector-ref x 0))
(define (%link-start x) (vector-ref x 1))
(define (%link-end x) (vector-ref x 2))
(define (%link-text-start x) (vector-ref x 3))
(define (%link-text-end x) (vector-ref x 4))
(define (%link-destination-start x) (vector-ref x 5))
(define (%link-destination-end x) (vector-ref x 6))
(define (%link-title-start x) (vector-ref x 7))
(define (%link-title-end x) (vector-ref x 8))
(define (%link-reference-start x) (vector-ref x 9))
(define (%link-reference-end x) (vector-ref x 10))

(define (%footnote-label f) (vector-ref f 0))
(define (%footnote-start f) (vector-ref f 1))
(define (%footnote-text-start f) (vector-ref f 2))

(define (%marker-label m) (vector-ref m 0))
(define (%marker-start m) (vector-ref m 1))
(define (%marker-end m) (vector-ref m 2))

(define (%heading-level h) (vector-ref h 0))
(define (%heading-text h) (vector-ref h 1))
(define (%heading-start h) (vector-ref h 2))
(define (%heading-point h) (vector-ref h 3))
(define (%heading-top? h) (vector-ref h 4))
(define (%heading-end h) (vector-ref h 5))
(define (%heading-setext? h) (vector-ref h 6))

;; markdown-mode's setext heading is the one line above the underline,
;; where CommonMark's takes the whole paragraph, so the commands act on
;; that line and leave the lines above it as text.
(define (%heading-line h) (vector-ref h 7))
(define (%heading-target h) (if (%heading-setext? h) (%heading-line h) (%heading-point h)))

(define (%item-start i) (vector-ref i 0))
(define (%item-end i) (vector-ref i 1))
(define (%item-marker-start i) (vector-ref i 2))
(define (%item-marker-end i) (vector-ref i 3))
(define (%item-box i) (vector-ref i 4))
(define (%item-parent i) (vector-ref i 5))
(define (%item-list i) (vector-ref i 6))

(define (%list-start l) (vector-ref l 0))
(define (%list-end l) (vector-ref l 1))

(define (%span-kind x) (vector-ref x 0))
(define (%span-start x) (vector-ref x 1))
(define (%span-end x) (vector-ref x 2))
(define (%span-opener-end x) (vector-ref x 3))
(define (%span-closer-start x) (vector-ref x 4))

(define (%reading b) (buffers:with-buffer b `(,(front-matter) ,(dialect) ,(wiki-link-alias-first) ,(uri-types))))

;; A change of an option the parse reads sends the job new input without
;; a new version, so data read with other options is not current.
(define (%current-structure b)
  (let ([version (syntax-highlighting:data-version b)] [data (eq-hashtable-ref %data b #f)])
    (and version data (fx= version (buffers:version b)) (equal? (vector-ref data 15) (%reading b))
         (%make-structure version data))))

(define (%drawn-pictures b)
  (let ([data (eq-hashtable-ref %data b #f)]) (if data (vector-ref data 16) (vector))))

(define %waiters (make-weak-eq-hashtable))

(define (%markdown-buffer? b) (modes:derived? (modes:major-mode b) mode))

;; Whether a job runs is known only once syntax-highlighting has started
;; this batch's jobs, so a wait is answered at a batch's end.
;; A resumed task runs after the tasks already queued, which may edit the
;; buffer, so the structure is read again once the wait ends.
(define (%structure b)
  (and (%markdown-buffer? b)
       (let again ()
         (or (%current-structure b)
             (and (let ([me #f])
                    (guard (c [(cancelled? c)
                               (eq-hashtable-set! %waiters b (remq me (eq-hashtable-ref %waiters b `())))
                               (raise c)])
                      (web:suspend-holding-input
                        (lambda (resume)
                          (set! me resume)
                          (eq-hashtable-set! %waiters b (cons resume (eq-hashtable-ref %waiters b `())))))))
                  (again))))))

(define (%answer-waiters b)
  (let ([answer (cond
                  [(not (buffers:live? b)) #f]
                  [(%current-structure b)]
                  [(and (%markdown-buffer? b) (syntax-highlighting:running? b)) `waiting]
                  [else #f])])
    (unless (eq? answer `waiting)
      (let ([resumes (eq-hashtable-ref %waiters b `())])
        (eq-hashtable-delete! %waiters b)
        (for-each (lambda (resume) (resume (lambda () answer))) resumes)))))

;; markdown imports syntax-highlighting, so this advice is added after its
;; own and runs around it: once next returns, the batch's jobs have
;; started and stopped.
(define (%answer-structures ended)
  (ended)
  (unless (fx= (hashtable-size %waiters) 0)
    (call-as-owner %self (lambda () (vector-for-each %answer-waiters (hashtable-keys %waiters))))))

(define (%blank? text) (for-all char-whitespace? (string->list text)))

;; A caller between keys may not wait, and the parse of the last key may
;; not have come, so this reads the newest parse, current or not.
(define (anchors buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:anchors "not a buffer" buffer))
  (let ([data (and (%markdown-buffer? buffer) (eq-hashtable-ref %data buffer #f))])
    (and data (github-slugs (map %heading-text (vector->list (vector-ref data 1)))))))

;; A code span holds a position strictly between its ends, so a link
;; typed against either end is not code; a block holds its end, where
;; an unclosed fence goes on.
(define (literal-at? buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:literal-at? "not a buffer" buffer))
  (let ([n (document:length (buffers:document buffer))])
    (unless (and (fixnum? position) (fx<= 0 position n))
      (assertion-violation `markdown:literal-at? "not a position in the buffer" position))
    (exists (lambda (s)
              (and (fx< (car s) position)
                   (if (eq? (cdr (assq `literal (caddr s))) `span) (fx< position (cadr s)) (fx<= position (cadr s)))))
            (buffers:spans (buffers:layer buffer %literal) (fxmax 0 (fx- position 1)) (fxmin n (fx+ position 1))))))

(define (%outline-entries s)
  (let ([ends (make-vector 7 (%structure-text-end s))])
    (let loop ([hs (reverse (filter %heading-top? (vector->list (%structure-headings s))))] [acc `()])
      (if (null? hs)
          acc
          (let* ([h (car hs)] [level (%heading-level h)] [start (%heading-start h)]
                 [end (let earliest ([l 1] [m (vector-ref ends 1)])
                        (if (fx> l level) m (earliest (fx+ l 1) (fxmin m (vector-ref ends l)))))])
            (vector-set! ends level start)
            (loop (cdr hs)
                  (cons (outline:make-entry (if (%blank? (%heading-text h)) "-" (%heading-text h)) `heading start end
                          (%heading-point h))
                        acc)))))))

(define (foldable-blocks buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:foldable-blocks "not a buffer" buffer))
  (let ([s (%structure buffer)])
    (and s (buffers:live? buffer)
         (let ([matter-end (%structure-front-matter-end s)])
           (append
             (if matter-end (cons (cons (%text-start (buffers:document buffer)) matter-end) `()) `())
             (map (lambda (i) (cons (%item-start i) (%item-end i))) (%items-list s))
             (vector->list (%structure-codes s)))))))

(define (outline-source buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:outline-source "not a buffer" buffer))
  (let ([s (%structure buffer)])
    (and s (buffers:live? buffer)
         (outline:make-outline buffer (%structure-version s) (outline:nest (%outline-entries s))))))

;; An image inside a link, such as a badge, is part of the link, so the
;; outermost span at the position is the one followed, as GitHub follows it.
(define (%span-at b layer-type p)
  (let* ([n (document:length (buffers:document b))]
         [found (filter (lambda (s) (and (fx<= (car s) p) (fx< p (cadr s))))
                        (buffers:spans (buffers:layer b layer-type) (fxmax 0 (fx- p 1)) (fxmin n (fx+ p 1))))])
    (and (pair? found)
         (fold-left (lambda (best s) (if (fx< (car s) (car best)) s best)) (car found) (cdr found)))))

(define (%span-address b span)
  (let ([wiki (assq `wiki (caddr span))])
    (if wiki
        (let ([file (files:path b)] [page (cdr wiki)])
          (unless (or file (and (fx> (string-length page) 0) (char=? (string-ref page 0) #\#)))
            (error `markdown:follow-link-at-point "Must be visiting a file"))
          (wiki-page-address page (buffers:with-buffer b (link-space-sub-char)) (if file (path-extension file) "")))
        (cdr (assq `address (caddr span))))))

;; The layer is read after any wait for the parse, so a link whose
;; address the last keys changed is followed to its new address.
(define (%link-address)
  (let* ([view (views:current)] [b (and view (views:buffer view))]
         [span (and b (begin
                        (when (%markdown-buffer? b) (%command-structure `markdown:follow-link-at-point view))
                        (%span-at b source-links (views:point view))))])
    (unless span
      (error `markdown:follow-link-at-point "Point is not at a Markdown link"))
    (%span-address b span)))

;; A fragment that names no heading's anchor is read as a heading's text,
;; as an Obsidian wiki link's #Heading is. The target is #f in a buffer
;; with no Markdown parse, where only a line can be named.
(define (%fragment-target b fragment)
  (let ([line (line-fragment fragment)])
    (if line
        (editing:line-position b line)
        (let ([s (%structure b)])
          (and s
               (let* ([headings (vector->list (%structure-headings s))]
                      [slugs (map cons (github-slugs (map %heading-text headings)) headings)]
                      [found (or (find (lambda (pair) (string=? (car pair) fragment)) slugs)
                                 (let ([slug (car (github-slugs (cons fragment `())))])
                                   (find (lambda (pair) (string=? (car pair) slug)) slugs)))])
                 (unless found
                   (layout:switch-to-buffer b)
                   (error `markdown:follow-link-at-point "No heading has this anchor" fragment))
                 (%heading-start (cdr found))))))))

(define (%go-to-fragment! b fragment)
  (let ([target (%fragment-target b fragment)])
    (if target (jump-history:jump-to b target) (layout:switch-to-buffer b))))

(options:define-option project-root-links #t boolean?
  "When true, a link's path that starts with / starts at the root of the project of the buffer's file, as on GitHub; otherwise at the file system's root, as markdown-mode reads it.")

(options:define-option guess-link-extension "md" (lambda (v) (or (not v) (string? v)))
  "The extension a link's path without one is tried with when no file has that path, as VS Code tries .md, or #f.")

(define (%link-path b path rooted?)
  (let* ([file (files:path b)]
         [project (and rooted? file (fx> (string-length path) 0) (char=? (string-ref path 0) #\/)
                       (buffers:with-buffer b (project-root-links)) (projects:find (files:directory b)))]
         [full (if project
                   (string-append (projects:root project) (substring path 1 (string-length path)))
                   (files:expanded-path path (files:directory b)))]
         [extension (buffers:with-buffer b (guess-link-extension))])
    (if (and extension (not (file-exists? full)) (string=? (path-extension full) ""))
        (let ([guess (string-append full "." extension)]) (if (file-exists? guess) guess full))
        full)))

(define (link-path buffer path)
  (unless (buffers:buffer? buffer)
    (assertion-violation `markdown:link-path "not a buffer" buffer))
  (unless (string? path)
    (assertion-violation `markdown:link-path "not a string" path))
  (%link-path buffer path #t))

;;; Pictures in the rich view

(define %largest-picture 10000000)
(define %largest-pictures 100000000)

(define-record-type (%picture-record %make-picture %picture?)
  (sealed #t)
  (fields (immutable address %picture-address) (mutable state %picture-state %picture-state-set!)))

(define %pictures (make-weak-eq-hashtable))

(define %loaded (make-weak-eq-hashtable))

(define (%picture-of b address)
  (find (lambda (p) (string=? (%picture-address p) address)) (eq-hashtable-ref %pictures b `())))

(define (%withdraw-picture! p)
  (when (pair? (%picture-state p)) (web:withdraw! (car (%picture-state p))))
  (%picture-state-set! p #f))

(define (%network-address? address)
  (let-values ([(kind path fragment) (address-parts address)]) (eq? kind `web)))

(jobs:define-worker (%picture-reader input emit)
  (import (markdown picture-file))
  (emit (read-picture (car input) (cdr input))))

(define (%picture-file b address)
  (let*-values ([(kind path fragment) (address-parts address)])
    (and path (not (string=? path ""))
         (let ([full (%link-path b path (eq? kind `file))])
           (and (string=? (paths:computer full) "/") (paths:path->name full))))))

(define (%read-picture! b p)
  (define (size q) (if (pair? (%picture-state q)) (cadddr (%picture-state q)) 0))
  (define (points q) (if (pair? (%picture-state q)) (* (cadr (%picture-state q)) (caddr (%picture-state q))) 0))
  (define (sum of) (fold-left (lambda (n q) (+ n (of q))) 0 (eq-hashtable-ref %pictures b `())))
  (define (settle! found)
    (when (eq? (%picture-state p) `reading)
      (%picture-state-set! p
        (cond
          [(string? found) found]
          [(not (and (<= (+ (sum size) (bytevector-length (cadddr found))) %largest-pictures)
                     (picture-points-fit? (* (cadr found) (caddr found)) (sum points))))
           "the pictures before it are as many as are drawn"]
          [else (list (web:publish! (cadddr found) (car found) #f) (cadr found) (caddr found) (bytevector-length (cadddr found)))]))))
  (let ([file (guard (c [(not (cancelled? c)) #f]) (%picture-file b (%picture-address p)))])
    (if file
        (jobs:start %picture-reader (cons file %largest-picture) settle!)
        (settle! "not a file of this computer"))))

(define (%shows-pictures? v) (views:with-view v (views:hide-markup?)))

(define (%addresses-in b start end)
  (fold-left
    (lambda (acc s)
      (let* ([value (caddr s)] [datum (and (pair? value) (cdar value))] [address (and (pair? datum) (assq `address (cadr datum)))])
        (if address (cons (cdr address) acc) acc)))
    `() (buffers:spans (buffers:layer b views:markup) start end)))

;; Pictures are read as they come to be drawn and kept while a rich view
;; shows the buffer and its text names them, so scrolling back reads
;; none again.
(define (%keep-pictures! b)
  (let* ([named (if (buffers:live? b) (vector->list (%drawn-pictures b)) `())]
         [views (if (null? named) `() (filter %shows-pictures? (views:showing b)))] [kept (eq-hashtable-ref %pictures b `())])
    (unless (and (null? kept) (null? views))
      (let-values ([(kept gone) (partition (lambda (p) (and (pair? views) (member (%picture-address p) named))) kept)])
        (for-each %withdraw-picture! gone)
        (eq-hashtable-set! %pictures b kept)
        (for-each
          (lambda (address)
            (unless (or (%network-address? address) (%picture-of b address))
              (let ([p (%make-picture address `reading)])
                (eq-hashtable-set! %pictures b (cons p (eq-hashtable-ref %pictures b `())))
                (%read-picture! b p))))
          (apply append
            (map (lambda (range) (%addresses-in b (car range) (cdr range))) (apply append (map views:drawn-ranges views)))))))))

(define (%keep-all-pictures ended)
  (ended)
  (unless (fx= (hashtable-size %data) 0)
    (call-as-owner %self (lambda () (vector-for-each %keep-pictures! (hashtable-keys %data))))))

(define (%forget-pictures! b) (for-each %withdraw-picture! (eq-hashtable-ref %pictures b `())) (eq-hashtable-delete! %pictures b))

(tables:define-table %picture-keymap "Keys on the button that loads a picture in the rich view.")

(commands:define-command (load-picture-at-mouse)
  "Loads the picture on the network whose button was pressed, which tells its server that this file is read, when and from where."
  (let* ([event (keys:command-event)] [posn (and (keys:event? event) (keys:event-start event))] [view (and posn (views:posn-view posn))]
         [b (and view (views:buffer view))] [p (and b (views:posn-point posn))]
         [addresses (if p (%addresses-in b p (fxmin (fx+ p 1) (document:length (buffers:document b)))) `())])
    (when (null? addresses)
      (error `markdown:load-picture-at-mouse "no picture is there"))
    (eq-hashtable-set! %loaded b (append addresses (eq-hashtable-ref %loaded b `())))))

(define (%draw-picture node view) (haml (:span.markdown-picture (%picture-html node view))))

(define (%picture-html node view)
  (let* ([b (views:buffer view)] [alt (document:node-attribute node `alt "")] [address (document:node-attribute node `address #f)]
         [label (lambda (why) (rich-text:draw-image #f (if (string=? alt "") why (string-append alt " (" why ")")) #f #f))])
    (cond
      [(not address) (rich-text:draw-image #f alt #f #f)]
      [(%network-address? address)
       (if (member address (eq-hashtable-ref %loaded b `()))
           (rich-text:draw-image address alt #f #f)
           (haml (:span.markdown-picture-offer
                   (rich-text:draw-image #f alt #f #f) " "
                   (:button.ui-button ([type "button"] [tabindex "-1"] [title address] [data-tuna-at (views:keymap-mark %picture-keymap)])
                     "Load"))))]
      [else
       (let* ([p (%picture-of b address)] [state (and p (%picture-state p))])
         (cond
           [(pair? state) (rich-text:draw-image (car state) alt (cadr state) (caddr state))]
           [(string? state) (label state)]
           [else (rich-text:draw-image #f alt #f #f)]))])))

(buffers:define-kind %picture (content atom) (draw %draw-picture))

(commands:define-command (follow-link-at-point [address (%link-address)] [other-view? (commands:prefix-argument)])
  "Follows ADDRESS, by default the address of the link at point: a web address in the browser, a file in Tuna, in another view when OTHER-VIEW? is true, as a prefix makes it; #NAME, alone or after a file, goes to the heading whose GitHub anchor is NAME, and #L10 or #L10-L20 to that line. A wiki link's address is its page's file beside the buffer's, with the buffer's extension."
  (unless (string? address)
    (assertion-violation `markdown:follow-link-at-point "not a string" address))
  (let-values ([(kind path fragment) (address-parts address)])
    (case kind
      [(web) (browse-url:open address (web:current-client))]
      [(anchor)
       (let* ([view (views:command-view `markdown:follow-link-at-point)] [b (views:buffer view)])
         (if other-view?
             (let ([target (%fragment-target b fragment)] [left (views:point view)])
               (layout:call-with-overriding-action layout:display-in-other-view (lambda () (layout:switch-to-buffer b)))
               (when target
                 (jump-history:push! b left view)
                 (views:set-point! (layout:selected-view) target)))
             (%go-to-fragment! b fragment)))]
      [else
       (unless (string=? path "")
         (let* ([view (views:command-view `markdown:follow-link-at-point)]
                [go (lambda ()
                      (let ([target (files:visit (%link-path (views:buffer view) path (eq? kind `file)))])
                        (if (and fragment (not (string=? fragment "")))
                            (%go-to-fragment! target fragment)
                            (layout:switch-to-buffer target))))])
           (if other-view?
               (layout:call-with-overriding-action layout:display-in-other-view go)
               (go))))])))

(commands:define-command (toggle-gfm-checkbox-button [position (views:point (views:command-view `markdown:toggle-gfm-checkbox-button))])
  "Checks or clears the task box at POSITION, by default point's, as clicking a box does."
  (let* ([who `markdown:toggle-gfm-checkbox-button] [view (views:command-view who)] [b (views:buffer view)])
    (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document b))))
      (assertion-violation who "not a position in the buffer" position))
    (unless (%markdown-buffer? b)
      (error who "No task box here"))
    ;; A box span moves with the text around it, so an edit the parse has
    ;; not read can leave one on text that is no box; the parse decides.
    (let* ([kept (buffers:anchor b position)] [s (%command-structure who view)] [doc (buffers:document b)]
           [box (%box-at s (buffers:anchor-position kept))])
      (unless box
        (error who "No task box here"))
      (let* ([at (fx+ box 1)]
             [mark (case (document:token doc at)
                     [(#\space) (if (buffers:with-buffer b (gfm-uppercase-checkbox)) "X" "x")]
                     [(#\x #\X) " "]
                     [else (error who "Not a task box" (document:text doc box (fx+ box 3)))])])
        (buffers:replace! b at (fx+ at 1) mark)))))

(define (%box-at s p)
  (let ([items (%structure-items s)])
    (let loop ([i 0])
      (and (fx< i (vector-length items))
           (let ([box (%item-box (vector-ref items i))])
             (if (and box (fx<= (or (%item-marker-start (vector-ref items i)) box) p) (fx< p (fx+ box 3))) box (loop (fx+ i 1))))))))

(tables:define-table style-keymap "Keys after C-c C-s in Markdown buffers, which insert or wrap markup.")

(tables:define-table command-keymap "Keys after C-c C-c in Markdown buffers.")

(options:define-option bold-underscore #f boolean?
  "When true, bold markup is two underscores rather than two asterisks.")

(options:define-option italic-underscore #f boolean?
  "When true, italic markup is one underscore rather than one asterisk.")

(options:define-option asymmetric-header #t boolean?
  "When true, an ATX heading is written with hashes before its text only; when false, after it too.")

(options:define-option hr-strings
  `("-------------------------------------------------------------------------------"
    "* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *"
    "---------------------------------------"
    "* * * * * * * * * * * * * * * * * * * *"
    "---------"
    "* * * * *")
  (lambda (v) (and (pair? v) (for-all string? v)))
  "The strings a horizontal rule is written as, most prominent first; the first is the default, and promoting and demoting a rule steps through them.")

(options:define-option list-indent-width 4 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The columns a list item moves when it is promoted, demoted, or inserted one level in or out.")

(options:define-option unordered-list-item-prefix "  * " string?
  "What starts a new list where there was none.")

(options:define-option renumber-lists #t boolean?
  "When true, the list commands renumber each ordered list they change, from its first item's number, while markdown:ordered-list-enumeration is on.")

(options:define-option outdent-empty-item #t boolean?
  "When true, RET while markdown:indent-on-enter is indent-and-new-item, or M-RET, on an empty nested list item moves it one level out; otherwise RET ends the list and M-RET adds an item.")

(define %list-markers `("-" "+" "*" "1." "1)"))

(options:define-option list-marker-cycle `("-" "+" "*" "1." "1)")
  (lambda (v) (and (list? v) (pair? v) (for-all (lambda (m) (member m %list-markers)) v)))
  "The list markers markdown:cycle-list-marker steps through, each \"-\", \"+\", \"*\", \"1.\" or \"1)\"; the first is the one markdown:toggle-item writes.")

(options:define-option gfm-use-electric-backquote #t boolean?
  "When true, a third backquote typed at a line's start runs markdown:insert-gfm-code-block in its place.")

(options:define-option delete-markup-backward #f boolean?
  "When true, DEL right after a bare list marker or task box removes that markup: the box, else a nested item's level, else the marker, which becomes blanks.")

(options:define-option ordered-list-enumeration #t boolean?
  "When true, a new ordered item and renumbering count up from the first; when false, every number is 1.")

(options:define-option reference-location `header (lambda (v) (memq v `(end immediately subtree header)))
  "Where a new reference definition goes: end of the buffer, immediately after the current block, at the end of the subtree, or before the next heading.")

(options:define-option footnote-location `end (lambda (v) (memq v `(end immediately subtree header)))
  "Where a new footnote's text goes: end of the buffer, immediately after the current block, at the end of the subtree, or before the next heading.")

(options:define-option disable-tooltip-prompt #f boolean?
  "When true, inserting a link or image asks for no title.")

(options:define-option link-make-text-function #f (lambda (v) (or (not v) (procedure? v)))
  "#f, or a procedure of a link's address that returns the text a new link is offered.")

(options:define-option spaces-after-code-fence 1 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "The spaces between an inserted code block's opening fence and its language.")

(options:define-option code-block-braces #f boolean?
  "When true, an inserted code block's language is written in braces after the fence.")

(options:define-option gfm-additional-languages `() (lambda (v) (and (list? v) (for-all string? v)))
  "Languages offered, besides those the buffer uses and those Tuna knows, when inserting a code block.")

(options:define-option mouse-follow-link #t boolean?
  "When true, a click on a link follows it; when false, it only moves point.")

(options:define-option make-gfm-checkboxes-buttons #t boolean?
  "When true, a click on a task box checks or clears it; when false, it only moves point.")

(options:define-option paste-url-as-link #t boolean?
  "When true, pasting an http, https, mailto or file URL while text on one line is selected makes the text a link to it, unless the text is code, a link, a definition or itself a URL, as VS Code's smartWithSelection does.")

(saved:define-saved link-history `() (lambda (v) (and (list? v) (for-all string? v))))

(define (%char doc p)
  (and (fx>= p 0) (fx< p (document:length doc))
       (let ([t (document:token doc p)]) (and (char? t) t))))

(define (%blank-char? c) (and c (or (char=? c #\space) (char=? c #\tab))))

(define (%text-start doc) (indentation:text-start doc 1))

(define (%text-end doc)
  (let ([n (document:length doc)])
    (if (and (fx> n 0) (eq? (document:token doc (fx- n 1)) `close)) (fx- n 1) n)))

(define (%bol doc p) (indentation:text-start doc (document:line doc p)))

(define (%eol doc p)
  (let loop ([p p])
    (let ([c (%char doc p)]) (if (and c (not (char=? c #\newline))) (loop (fx+ p 1)) p))))

(define (%next-bol doc p)
  (let ([e (%eol doc p)]) (and (eqv? (%char doc e) #\newline) (fx+ e 1))))

(define (%previous-bol doc p)
  (let ([l (document:line doc p)]) (and (fx> l 1) (indentation:text-start doc (fx- l 1)))))

(define (%string doc s e) (buffers:text-between doc s e))

(define (%line doc p) (%string doc (%bol doc p) (%eol doc p)))

(define (%blank-string? s) (for-all (lambda (c) (or (char=? c #\space) (char=? c #\tab))) (string->list s)))

(define (%blank-line? doc p) (%blank-string? (%line doc p)))

(define (%skip-blanks doc p) (let loop ([p p]) (if (%blank-char? (%char doc p)) (loop (fx+ p 1)) p)))

(define (%skip-blanks-back doc p start)
  (let loop ([p p]) (if (and (fx> p start) (%blank-char? (%char doc (fx- p 1)))) (loop (fx- p 1)) p)))

(define (%indentation-end doc p) (%skip-blanks doc (%bol doc p)))

(define (%indentation b p) (indentation:column b (%indentation-end (buffers:document b) p)))

;; A word ending at point counts, as Emacs's bounds-of-thing-at-point
;; takes it.
(define (%word-at b p)
  (let ([word? (lambda (q)
                 (and (fx>= q 0) (fx<= q (document:length (buffers:document b)))
                      (eq? (syntax:character-class-after b q) (syntax:character-class word))))])
    (and (or (word? p) (word? (fx- p 1)))
         (let ([s (let loop ([q p]) (if (word? (fx- q 1)) (loop (fx- q 1)) q))]
               [e (let loop ([q p]) (if (word? q) (loop (fx+ q 1)) q))])
           (cons s e)))))

(define (%compressed text)
  (let loop ([cs (string->list text)] [acc `()] [space? #f])
    (cond
      [(null? cs) (list->string (reverse (if (and (pair? acc) (char=? (car acc) #\space)) (cdr acc) acc)))]
      [(memv (car cs) `(#\space #\tab #\newline)) (loop (cdr cs) acc (pair? acc))]
      [space? (loop (cdr cs) (cons (car cs) (cons #\space acc)) #f)]
      [else (loop (cdr cs) (cons (car cs) acc) #f)])))

;; Every edit of a command is planned in positions of the text before
;; any of them, from one parse. A position in a replaced range goes to its
;; start, as an Emacs marker does when the range is deleted and the text
;; inserted there, which markdown-mode's commands do.

(define (%edit s e text) (vector s e text))

(define (%post edits p)
  (fold-left
    (lambda (q edit)
      (let ([s (vector-ref edit 0)] [e (vector-ref edit 1)] [text (vector-ref edit 2)])
        (cond
          [(fx< p s) q]
          [(and (fx< s e) (fx<= p e)) (fx- q (fx- p s))]
          [(fx= s e p) q]
          [else (fx+ q (fx- (string-length text) (fx- e s)))])))
    p edits))

(define (%apply! b edits)
  (for-each (lambda (edit) (buffers:replace! b (vector-ref edit 0) (vector-ref edit 1) (vector-ref edit 2)))
    (list-sort (lambda (x y) (fx> (vector-ref x 0) (vector-ref y 0))) edits)))

(define (%command-structure who view)
  (let* ([b (views:buffer view)]
         [s (or (and (%markdown-buffer? b) (%current-structure b))
                (let* ([target (%target view)] [s (%structure b)])
                  (when s (%resume! who target))
                  s)
                (error who "The buffer's Markdown parse is not available"))])
    (%index-lines! s b)
    s))

;; While a command waits for the parse or for an answer, a hand's scroll
;; may move its cursors, and another page may move them, add or remove
;; one, narrow the view or show another buffer in it. A key acts where it
;; was typed, as Emacs runs a command before the events after its key:
;; each cursor goes back to where it was, moved only by the edits made
;; meanwhile; a command refuses whose view or set of cursors changed,
;; whose place lost the text on either side of it, or whose place the
;; view's narrowing no longer holds. A point is kept on the side of an
;; insertion that views keeps it on.
(define (%target view)
  (let* ([b (views:buffer view)] [n (document:length (buffers:document b))]
         [after? (buffers:with-buffer b (views:point-after-insertion?))])
    (vector view b
      (map (lambda (c)
             (let ([p (views:cursor-point c)] [m (views:cursor-mark c)])
               (vector c (if after? (buffers:anchor-after b p) (buffers:anchor b p))
                       (and m (buffers:anchor b m))
                       (and (fx< p n) (buffers:anchor-after b (fx+ p 1))))))
           (views:cursors view)))))

(define (%resume! who target)
  (let ([view (vector-ref target 0)] [b (vector-ref target 1)] [kept (vector-ref target 2)])
    (unless (memq view (views:showing b))
      (error who "The view no longer shows the buffer the command was given"))
    (unless (let ([cs (views:cursors view)])
              (and (fx= (length cs) (length kept)) (for-all (lambda (c k) (eq? c (vector-ref k 0))) cs kept)))
      (error who "The view's cursors changed while the command waited"))
    (let-values ([(lo hi) (views:bounds view)])
      (let ([places (map (lambda (k)
                           (let ([p (buffers:anchor-position (vector-ref k 1))]
                                 [m (let ([a (vector-ref k 2)]) (and a (buffers:anchor-position a)))])
                             (when (or (buffers:anchor-deleted? (vector-ref k 1))
                                       (let ([a (vector-ref k 3)]) (and a (buffers:anchor-deleted? a))))
                               (error who "The text at the command's place was deleted while it waited"))
                             (unless (fx<= lo p hi)
                               (error who "The view no longer holds the place the command was given"))
                             (cons p m)))
                         kept)])
        (for-each
          (lambda (k place)
            (let ([c (vector-ref k 0)])
              (unless (and (fx= (car place) (views:cursor-point c)) (eqv? (cdr place) (views:cursor-mark c)))
                (views:set-cursor! c (car place) (cdr place)))))
          kept places)))))

(define (%region-of point mark) (and mark (not (fx= mark point)) (cons (fxmin point mark) (fxmax point mark))))

;; Cursors are taken last first, so the parse still holds before each
;; edit; a cursor whose edits would reach text already changed is left.
(define (%edit-at-cursors who plan)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)])
    (let loop ([cs (list-sort (lambda (x y) (fx> (views:cursor-point x) (views:cursor-point y))) (views:cursors view))]
               [limit (greatest-fixnum)])
      (unless (null? cs)
        (let ([c (car cs)])
          (if (memq c (views:cursors view))
              (let-values ([(edits point mark) (plan s b (views:cursor-point c) (views:cursor-mark c))])
                (if (and edits (for-all (lambda (edit) (fx<= (vector-ref edit 1) limit)) edits))
                    (begin
                      (%apply! b edits)
                      (views:set-cursor! c point mark)
                      (loop (cdr cs) (fold-left (lambda (m edit) (fxmin m (vector-ref edit 0))) limit edits)))
                    (loop (cdr cs) limit)))
              (loop (cdr cs) limit)))))))

(define (%edit-at-point who plan)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [c (car (views:cursors view))])
    (let-values ([(edits point mark) (plan s b (views:cursor-point c) (views:cursor-mark c))])
      (when edits
        (%apply! b edits)
        (views:set-cursor! c point mark)))))

(define (%innermost v holds?)
  (let loop ([i (fx- (vector-length v) 1)])
    (cond [(fx< i 0) #f] [(holds? (vector-ref v i)) (vector-ref v i)] [else (loop (fx- i 1))])))

(define (%item-at s b p)
  (let* ([l (%bol (buffers:document b) p)] [items (%structure-items s)]
         [last (let search ([lo 0] [hi (vector-length items)])
                 (if (fx< lo hi)
                     (let ([mid (fxsrl (fx+ lo hi) 1)])
                       (if (fx<= (%item-start (vector-ref items mid)) l) (search (fx+ mid 1) hi) (search lo mid)))
                     (fx- lo 1)))])
    (let loop ([k last])
      (and (fx>= k 0)
           (let ([i (vector-ref items k)])
             (if (and (%item-marker-start i) (fx<= l (%item-end i))) i (loop (fx- k 1))))))))

(define (%item-by-index s k) (and k (vector-ref (%structure-items s) k)))

(define (%code-at s p)
  (%innermost (%structure-codes s) (lambda (r) (and (fx<= (car r) p) (fx<= p (cdr r))))))

(define (%rule-at s doc p) (hashtable-ref (%line-index-record-rules (%line-index s)) (%bol doc p) #f))

(define (%inline-at s kind p)
  (%innermost (%structure-spans s)
    (lambda (x) (and (eq? (%span-kind x) kind) (fx<= (%span-start x) p) (fx<= p (%span-end x))))))

(define %top-headings (make-weak-eq-hashtable))

(define (%headings s)
  (let ([data (%structure-data s)])
    (or (eq-hashtable-ref %top-headings data #f)
        (let ([headings (filter %heading-top? (vector->list (%structure-headings s)))])
          (eq-hashtable-set! %top-headings data headings)
          headings))))

(define (%heading-at s doc p) (hashtable-ref (%line-index-record-heading-lines (%line-index s)) (%bol doc p) #f))

;; A command asks of every line of a region what lies at its start, so the
;; parse's elements are indexed by line once per version. The index is
;; made when a command takes the structure, before its first edit, since
;; it reads lines of the text the parse read.
(define-record-type %line-index-record
  (sealed #t)
  (fields heading-lines rules item-starts baselines marker-columns definition-lines footnote-lines))

(define %line-indexes (make-weak-eq-hashtable))

(define (%line-index s)
  (or (eq-hashtable-ref %line-indexes (%structure-data s) #f)
      (assertion-violation `markdown "no line index for this structure" s)))

(define (%index-lines! s b)
  (let ([data (%structure-data s)] [doc (buffers:document b)])
    (unless (eq-hashtable-ref %line-indexes data #f)
        (let ([heading-lines (make-eqv-hashtable)] [rules (make-eqv-hashtable)] [item-starts (make-eqv-hashtable)])
          (define (each-line! table start end value)
            (let loop ([l (%bol doc start)])
              (when (and l (fx<= l end))
                (hashtable-set! table l value)
                (loop (%next-bol doc l)))))
          (for-each (lambda (h) (each-line! heading-lines (%heading-line h) (%heading-end h) h)) (%headings s))
          (vector-for-each (lambda (r) (each-line! rules (car r) (cdr r) r)) (%structure-rules s))
          (vector-for-each (lambda (i) (hashtable-set! item-starts (%item-start i) #t)) (%structure-items s))
          (eq-hashtable-set! %line-indexes data
            (make-%line-index-record heading-lines rules item-starts (make-eqv-hashtable)
              (vector-map (lambda (i) (and (%item-marker-start i) (indentation:column b (%item-marker-start i))))
                          (%structure-items s))
              (%definition-lines doc (%structure-definitions s))
              (%by-start (%structure-footnotes s) %footnote-start)))))))

;; markdown-mode's definition pattern takes the blank lines its white
;; space reaches, so each of them is on the definition.
(define (%definition-lines doc v)
  (let ([table (make-eqv-hashtable)])
    (vector-for-each
      (lambda (d)
        (let loop ([l (%definition-start d)])
          (when (and l (fx<= l (%definition-end d)))
            (unless (hashtable-contains? table l) (hashtable-set! table l d))
            (loop (%next-bol doc l)))))
      v)
    table))

(define (%by-start v start)
  (let ([table (make-eqv-hashtable)])
    (vector-for-each (lambda (x) (unless (hashtable-contains? table (start x)) (hashtable-set! table (start x) x))) v)
    table))

(define (%atx-at s doc p) (let ([h (%heading-at s doc p)]) (and h (not (%heading-setext? h)) h)))

(define (%setext-at s doc p) (let ([h (%heading-at s doc p)]) (and h (%heading-setext? h) h)))

(define-record-type %bounds
  (sealed #t)
  (fields item begin end indent marker checkbox))

(define (%bounds-of b i)
  (let* ([doc (buffers:document b)] [m (%item-marker-start i)] [me (%item-marker-end i)] [after (%skip-blanks doc me)]
         [box (%item-box i)])
    (make-%bounds i (%item-start i)
      (if (and (fx= after (%eol doc after)) (fx<= (%item-end i) after)) after (%item-end i))
      (indentation:column b m) (if (fx= after me) (string-append (%string doc m me) " ") (%string doc m after))
      (and box (%string doc box (%skip-blanks doc (fx+ box 3)))))))

(define (%bounds-at s b p) (let ([i (%item-at s b p)]) (and i (%bounds-of b i))))

(define (%ordered-marker? marker) (char-numeric? (string-ref marker 0)))


(define (%blank-before doc p)
  (let ([l (%bol doc p)])
    (if (fx= p l)
        (if (or (fx= p (%text-start doc))
                (let ([q (%previous-bol doc p)]) (and q (%blank-line? doc q) (%previous-bol doc q))))
            ""
            "\n")
        (if (%blank-string? (%string doc l p)) "\n" "\n\n"))))

(define (%blank-after doc p)
  (cond
    [(not (fx= p (%eol doc p))) "\n\n"]
    [(fx= p (%text-end doc)) ""]
    [(let ([q (%next-bol doc p)]) (and q (%blank-line? doc q) (eqv? (%char doc (%eol doc q)) #\newline))) ""]
    [else "\n"]))

(define (%wrap-plan doc a b s1 s2 p)
  (values (cons (%edit b b s2) (cons (%edit a a s1) `())) (fx+ p (string-length s1)) #f))

;; Markup around a region goes around each stretch of it that VIEW shows:
;; around the symbols hidden between two, it would part them from their
;; other halves.
(define (%wrap-region-plan view region s1 s2 trimmed p)
  (let* ([doc (buffers:document (views:buffer view))] [all (views:shown-ranges view (car region) (cdr region))]
         [parts (if (and (pair? all) (null? (cdr all)))
                    all
                    (filter (lambda (x) (not (%blank-string? (%string doc (car x) (cdr x))))) all))]
         [before (length (filter (lambda (x) (fx<= (car x) p)) parts))] [past (length (filter (lambda (x) (fx< (cdr x) p)) parts))])
    (values (fold-left (lambda (acc x) (let ([x (trimmed x)]) (cons* (%edit (cdr x) (cdr x) s2) (%edit (car x) (car x) s1) acc))) `() parts)
            (fx+ (fx* before (string-length s1)) (fx* past (string-length s2))))))

(define (%unwrap-plan x p save-excursion?)
  (let ([s (%span-start x)] [o (%span-opener-end x)] [c (%span-closer-start x)] [e (%span-end x)])
    (values (cons (%edit c e "") (cons (%edit s o "") `()))
            (cond
              [(and save-excursion? (fx< o p) (fx< p c)) s]
              [(and save-excursion? (fx= p o)) s]
              [(fx< p o) s]
              [(fx< p c) (fx- p (fx- o s))]
              [(fx<= p e) (fx- p (fx+ (fx- o s) (fx- p c)))]
              [else (fx- p (fx+ (fx- o s) (fx- e c)))])
            #f)))

(define (%spans-within s kind a z)
  (filter (lambda (x) (and (eq? (%span-kind x) kind) (fx<= a (%span-start x)) (fx<= (%span-end x) z)))
          (vector->list (%structure-spans s))))

(define (%style-plan view kind delimiter skip-space?)
  (lambda (s b p mark)
    (let ([doc (buffers:document b)] [region (%region-of p mark)])
      (cond
        [region
         (let* ([inner (%spans-within s kind (car region) (cdr region))]
                [removals (fold-left (lambda (acc x)
                                       (cons (%edit (%span-start x) (%span-opener-end x) "")
                                             (cons (%edit (%span-closer-start x) (%span-end x) "") acc)))
                                     `() inner)]
                [trimmed (lambda (part)
                           (if skip-space?
                               (let ([a (%skip-blanks doc (car part))]) (cons a (%skip-blanks-back doc (cdr part) a)))
                               part))])
           (let-values ([(additions moved) (%wrap-region-plan view region delimiter delimiter trimmed p)])
             (values (append removals additions) (fx+ (%post removals p) moved) #f)))]
        [(%inline-at s kind p) => (lambda (x) (%unwrap-plan x p (not (eq? kind `code))))]
        [(%word-at b p) => (lambda (w) (%wrap-plan doc (car w) (cdr w) delimiter delimiter p))]
        [else (values (cons (%edit p p (string-append delimiter delimiter)) `()) (fx+ p (string-length delimiter)) #f)]))))

(commands:define-command (insert-bold)
  "Makes the region or the word at each cursor bold, removes the bold markup around it, or inserts empty markup."
  (%edit-at-cursors `markdown:insert-bold
    (%style-plan (views:command-view `markdown:insert-bold) `strong (if (buffers:with-buffer (views:buffer (views:command-view `markdown:insert-bold)) (bold-underscore)) "__" "**") #t)))

(commands:define-command (insert-italic)
  "Makes the region or the word at each cursor italic, removes the italic markup around it, or inserts empty markup."
  (%edit-at-cursors `markdown:insert-italic
    (%style-plan (views:command-view `markdown:insert-italic) `emphasis (if (buffers:with-buffer (views:buffer (views:command-view `markdown:insert-italic)) (italic-underscore)) "_" "*") #t)))

(commands:define-command (insert-strike-through)
  "Strikes through the region or the word at each cursor, removes the markup around it, or inserts empty markup."
  (%edit-at-cursors `markdown:insert-strike-through (%style-plan (views:command-view `markdown:insert-strike-through) `strikethrough "~~" #t)))

(commands:define-command (insert-code)
  "Makes the region or the word at each cursor inline code, removes the code markup around it, or inserts empty markup."
  (%edit-at-cursors `markdown:insert-code (%style-plan (views:command-view `markdown:insert-code) `code "`" #f)))

;; markdown-mode finds <kbd> tags by markdown-regex-kbd, in code and
;; emphasis too, and whatever markdown:dialect makes md4c read them as.
(define (%kbd-pairs line)
  (let loop ([i 0])
    (let* ([open (%find-string line "<kbd>" i)] [close (and open (%find-string line "</kbd>" (fx+ open 5)))])
      (if close (cons (cons open close) (loop (fx+ close 6))) `()))))

(define (%kbd-at doc p)
  (let* ([l (%bol doc p)] [k (fx- p l)]
         [pair (find (lambda (x) (and (fx<= (car x) k) (fx<= k (fx+ (cdr x) 6)))) (%kbd-pairs (%line doc p)))])
    (and pair (vector (fx+ l (car pair)) (fx+ l (car pair) 5) (fx+ l (cdr pair)) (fx+ l (cdr pair) 6)))))

(define (%find-string text piece from)
  (let ([n (string-length text)] [m (string-length piece)])
    (let loop ([i from])
      (cond [(fx> (fx+ i m) n) #f] [(string=? (substring text i (fx+ i m)) piece) i] [else (loop (fx+ i 1))]))))

(commands:define-command (insert-kbd)
  "Wraps the region or the word at each cursor in <kbd> tags, removes the tags around it, or inserts empty tags."
  (%edit-at-cursors `markdown:insert-kbd
    (lambda (s b p mark)
      (let ([doc (buffers:document b)] [region (%region-of p mark)])
        (cond
          [region
           (let-values ([(edits moved) (%wrap-region-plan (views:command-view `markdown:insert-kbd) region "<kbd>" "</kbd>" values p)])
             (values edits (fx+ p moved) #f))]
          [(%kbd-at doc p)
           => (lambda (k)
                (%unwrap-plan (vector `kbd (vector-ref k 0) (vector-ref k 3) (vector-ref k 1) (vector-ref k 2)) p #f))]
          [(%word-at b p) => (lambda (w) (%wrap-plan doc (car w) (cdr w) "<kbd>" "</kbd>" p))]
          [else (values (cons (%edit p p "<kbd></kbd>") `()) (fx+ p 5) #f)])))))

;; A closing run of # is one only after a blank, as CommonMark reads it,
;; so the # of "C#" stays in the heading's text.
(define (%atx-text doc h)
  (let ([l (%heading-line h)]) (%atx-text-at doc (%skip-blanks doc l) (%eol doc l))))

(define (%atx-text-at doc start e)
  (let* ([hashes (let loop ([q start]) (if (eqv? (%char doc q) #\#) (loop (fx+ q 1)) q))]
         [a (%skip-blanks doc hashes)]
         [end (%skip-blanks-back doc e a)]
         [run (let loop ([q end]) (if (and (fx> q a) (eqv? (%char doc (fx- q 1)) #\#)) (loop (fx- q 1)) q))]
         [z (if (or (fx= run a) (and (fx< run end) (%blank-char? (%char doc (fx- run 1))))) run end)])
    (%string doc a (%skip-blanks-back doc z a))))

(define (%header-plan level setext? text-of)
  (lambda (s b p mark)
    (let* ([doc (buffers:document b)] [region (%region-of p mark)] [h (and (not region) (%heading-at s doc p))]
           [level (fxmin (fxmax level 1) (if setext? 2 6))])
      (let-values ([(a z text)
                    (cond
                      [region (values (car region) (cdr region) (%string doc (car region) (cdr region)))]
                      [(and h (%heading-setext? h))
                       (values (%heading-line h) (%heading-end h) (%line doc (%heading-line h)))]
                      [(and h (not (%heading-setext? h)))
                       (values (%bol doc p) (%eol doc p) (%atx-text doc h))]
                      [else (values (%bol doc p) (%eol doc p) (%line doc p))])])
        (let* ([text (%compressed (if (and setext? (%blank-string? text)) (text-of) text))]
               [before (%blank-before doc a)]
               [heading (if setext?
                            (string-append text "\n" (make-string (string-width text) (if (fx= level 2) #\- #\=)))
                            (string-append (make-string level #\#) " " text
                              (if (buffers:with-buffer b (asymmetric-header)) "" (string-append " " (make-string level #\#)))))]
               [after (%blank-after doc z)]
               [start (fx+ a (string-length before))]
               [point (cond
                        [setext? (fx+ start (string-length text))]
                        [(buffers:with-buffer b (asymmetric-header)) (fx+ start (string-length heading))]
                        [else (fx- (fx+ start (string-length heading)) (fx+ level 1))])])
          (values (cons (%edit a z (string-append before heading after)) `()) point #f))))))

(define (%insert-header who level setext?)
  (let ([view (views:command-view who)])
    (if (and setext?
             (let* ([b (views:buffer view)] [doc (buffers:document b)] [p (views:point view)])
               (and (not (views:mark view)) (%blank-line? doc p))))
        (let* ([target (%target view)] [text (ask:line "Header text: ")])
          (%resume! who target)
          (%edit-at-point who (%header-plan level #t (lambda () text))))
        (%edit-at-cursors who (%header-plan level setext? (lambda () ""))))))

(define-syntax define-header
  (syntax-rules ()
    [(_ name level setext? doc)
     (commands:define-command (name) doc (%insert-header `name level setext?))]))

(define-header insert-header-atx-1 1 #f "Makes the line or region at each cursor a level 1 ATX heading, or inserts one.")
(define-header insert-header-atx-2 2 #f "Makes the line or region at each cursor a level 2 ATX heading, or inserts one.")
(define-header insert-header-atx-3 3 #f "Makes the line or region at each cursor a level 3 ATX heading, or inserts one.")
(define-header insert-header-atx-4 4 #f "Makes the line or region at each cursor a level 4 ATX heading, or inserts one.")
(define-header insert-header-atx-5 5 #f "Makes the line or region at each cursor a level 5 ATX heading, or inserts one.")
(define-header insert-header-atx-6 6 #f "Makes the line or region at each cursor a level 6 ATX heading, or inserts one.")
(define-header insert-header-setext-1 1 #t
  "Makes the line or region at each cursor a level 1 setext heading, underlined with =, asking for its text on a blank line.")
(define-header insert-header-setext-2 2 #t
  "Makes the line or region at each cursor a level 2 setext heading, underlined with -, asking for its text on a blank line.")

(define (%insert-header-dwim who prefix prefer-setext?)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [p (views:point view)]
         [h (or (%heading-at s doc p)
                (let ([before (filter (lambda (h) (fx< (%heading-line h) (%bol doc p))) (%headings s))])
                  (and (pair? before) (car (last-pair before)))))]
         [level (and h (%heading-level h))]
         [setext? (if h (%heading-setext? h) prefer-setext?)]
         [level (cond
                  [(and (equal? prefix `(4)) level (fx> level 1)) (fx- level 1)]
                  [(and (equal? prefix `(16)) level (fx< level 6)) (fx+ level 1)]
                  [(fixnum? prefix) prefix]
                  [(pair? prefix) level]
                  [else level])])
    (%insert-header who (or level 1) (and setext? (or (not level) (fx<= level 2))))))

(commands:define-command (insert-header-dwim [prefix (commands:prefix-argument)])
  "Makes the line or region at point a heading of the level and style of the heading at or before it; C-u one level up, C-u C-u one down, a number that level."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:insert-header-dwim "not a prefix argument" prefix))
  (%insert-header-dwim `markdown:insert-header-dwim prefix #f))

(commands:define-command (insert-header-setext-dwim [prefix (commands:prefix-argument)])
  "Does what markdown:insert-header-dwim does, preferring a setext heading where there is no heading before."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:insert-header-setext-dwim "not a prefix argument" prefix))
  (%insert-header-dwim `markdown:insert-header-setext-dwim prefix #t))

;; markdown-calculate-list-levels counts only the items after the last
;; baseline: a heading, a rule, or a line at column 0 after a blank line
;; that starts no item.
(define (%list-levels s b p)
  (let* ([width (buffers:with-buffer b (list-indent-width))]
         [baseline (%baseline s b p)] [items (%structure-items s)] [n (vector-length items)]
         [columns (%line-index-record-marker-columns (%line-index s))])
    (let loop ([k 0] [levels `()])
      (if (or (fx= k n) (fx> (%item-start (vector-ref items k)) p))
          levels
          (let ([i (vector-ref items k)])
            (loop (fx+ k 1)
                  (if (and (%item-marker-start i) (fx>= (%item-start i) baseline) (fx<= (%item-marker-end i) p))
                      (let ([indent (vector-ref columns k)])
                        (cond
                          [(null? levels) (cons indent `())]
                          [(fx>= indent (fx+ (car levels) width)) (cons indent levels)]
                          [(fx>= indent (car levels)) levels]
                          [else (let pop ([levels levels])
                                  (if (and (pair? (cdr levels)) (fx< indent (fx+ (cadr levels) width))) (pop (cdr levels)) levels))]))
                      levels)))))))

(define (%baseline s b p)
  (let* ([doc (buffers:document b)] [index (%line-index s)] [known (%line-index-record-baselines index)])
    (let loop ([l (%bol doc p)] [passed `()])
      (let* ([above (%previous-bol doc l)]
             [found (cond
                      [(hashtable-ref known l #f)]
                      [(not above) (%text-start doc)]
                      [(or (%heading-at s doc l) (%rule-at s doc l)) l]
                      [(and (%blank-line? doc above) (not (%blank-line? doc l)) (fx= (%indentation b l) 0)
                            (not (hashtable-ref (%line-index-record-item-starts index) l #f)))
                       l]
                      [else #f])])
        (if found
            (begin (for-each (lambda (q) (hashtable-set! known q found)) (cons l passed)) found)
            (loop above (cons l passed)))))))

(define (%block-plan prefix-of)
  (lambda (s b p mark)
    (let ([doc (buffers:document b)] [region (%region-of p mark)])
      (if region
          (%block-region-plan doc (car region) (cdr region) (prefix-of s b (fxmax (%text-start doc) (fx- (car region) 1))))
          (let* ([before (%blank-before doc p)] [prefix (prefix-of s b p)] [after (%blank-after doc p)])
            (values (cons (%edit p p (string-append before prefix after)) `())
                    (fx+ p (string-length before) (string-length prefix)) #f))))))

(define (%block-region-plan doc a z prefix)
  (let* ([z (let loop ([q z]) (let ([c (%char doc (fx- q 1))]) (if (and (fx> q a) c (char-whitespace? c)) (loop (fx- q 1)) q)))]
         [z-end (%skip-blanks doc z)]
         [a (let loop ([q a]) (let ([c (%char doc q)]) (if (and (fx< q z) c (char-whitespace? c)) (loop (fx+ q 1)) q)))]
         [a-start (%skip-blanks-back doc a (%bol doc a))]
         [bare (let loop ([i (string-length prefix)])
                 (if (and (fx> i 0) (%blank-char? (string-ref prefix (fx- i 1)))) (loop (fx- i 1)) (substring prefix 0 i)))]
         [lines (let loop ([l a] [acc `()])
                  (if (and l (fx< l z))
                      (loop (%next-bol doc l) (cons (%edit l l (if (fx= (%eol doc l) l) bare prefix)) acc))
                      acc))])
    (values (append lines
                    (cons (%edit z z-end (%blank-after doc z-end))
                          (cons (%edit a-start a (%blank-before doc a-start)) `())))
            #f #f)))

(define (%pre-indentation s b p) (make-string (fx* 4 (fx+ 1 (length (%list-levels s b p)))) #\space))

(define (%blockquote-indentation s b p) (string-append (make-string (fx* 4 (length (%list-levels s b p))) #\space) "> "))

(define (%block-command who prefix-of)
  (%edit-at-cursors who
    (lambda (s b p mark)
      (let-values ([(edits point m) ((%block-plan prefix-of) s b p mark)])
        (values edits (or point (%post edits p)) #f)))))

(commands:define-command (insert-pre)
  "Starts an indented code block at each cursor, or indents the lines of its region as one."
  (%block-command `markdown:insert-pre %pre-indentation))

(commands:define-command (pre-region)
  "Indents the lines of the region at each cursor as an indented code block."
  (%block-command `markdown:pre-region %pre-indentation))

(commands:define-command (insert-blockquote)
  "Starts a block quote at each cursor, or quotes the lines of its region."
  (%block-command `markdown:insert-blockquote %blockquote-indentation))

(commands:define-command (blockquote-region)
  "Quotes the lines of the region at each cursor."
  (%block-command `markdown:blockquote-region %blockquote-indentation))

(commands:define-command (insert-hr [prefix (commands:prefix-argument)])
  "Inserts a horizontal rule at each cursor, replacing the rule there: the first of markdown:hr-strings, the last with C-u, the Nth with N."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:insert-hr "not a prefix argument" prefix))
  (%edit-at-cursors `markdown:insert-hr
    (lambda (s b p mark)
      (let* ([doc (buffers:document b)] [strings (buffers:with-buffer b (hr-strings))]
             [rule (%rule-at s doc p)]
             [a (if rule (%bol doc p) p)] [z (if rule (%eol doc p) p)]
             [text (cond
                     [(equal? prefix `(4)) (car (last-pair strings))]
                     [(and (fixnum? prefix) (fx> prefix 0) (fx<= prefix (length strings))) (list-ref strings (fx- prefix 1))]
                     [else (car strings)])]
             [before (%blank-before doc a)] [after (%blank-after doc z)])
        (values (cons (%edit a z (string-append before text after)) `())
                (fx+ a (string-length before) (string-length text)) #f)))))

(define (%fenced-plan s b p mark open close-line middle point-in-middle?)
  (let ([doc (buffers:document b)] [region (%region-of p mark)])
    (if region
        (let* ([a (car region)] [z (cdr region)] [indent (make-string (%indentation b a) #\space)]
               [z-text (string-append (if (fx= z (%bol doc z)) "" "\n") indent close-line)]
               [after (%blank-after doc z)]
               [a-text (if (fx= a (%eol doc a)) "" "\n")]
               [before (%blank-before doc a)])
          (values (cons (%edit z z (string-append z-text after))
                        (cons (%edit a a (string-append before indent open a-text)) `()))
                  (fx+ a (string-length before) (string-length indent) (string-length open))
                  #f))
        (let* ([indent (make-string (%indentation b p) #\space)]
               [from (%skip-blanks-back doc p (%bol doc p))]
               [before (%blank-before doc from)]
               [text (string-append before indent open "\n" indent middle indent close-line)]
               [after (%blank-after doc p)])
          (values (cons (%edit from p (string-append text after)) `())
                  (fx+ from (string-length before) (string-length indent) (string-length open)
                       (if point-in-middle? (fx+ 1 (string-length indent)) 0))
                  #f)))))

(define %used-languages (make-weak-eq-hashtable))

(define (%code-block-info who view)
  (let* ([b (views:buffer view)] [target (%target view)]
         [used (eq-hashtable-ref %used-languages b `())]
         [candidates (fold-right (lambda (l acc) (if (member l acc) acc (cons l acc))) `()
                       (append used (buffers:with-buffer b (gfm-additional-languages)) (map car (tables:entries languages:mode))))]
         [language (%clean-language (ask:line-with-candidates "Programming language: " candidates (and (pair? used) (car used))))])
    (%resume! who target)
    (unless (string=? language "")
      (eq-hashtable-set! %used-languages b (cons language (remove language used))))
    (cond
      [(string=? language "") ""]
      [(buffers:with-buffer b (code-block-braces)) (string-append "{" language "}")]
      [else (string-append (make-string (buffers:with-buffer b (spaces-after-code-fence)) #\space) language)])))

(define (%code-block-plan info)
  (lambda (s b p mark) (%fenced-plan s b p mark (string-append "```" info) "```" "\n" #t)))

(commands:define-command (insert-gfm-code-block)
  "Inserts a fenced code block at point, or fences the region, asking for its language."
  (let* ([who `markdown:insert-gfm-code-block] [view (views:command-view who)])
    (%edit-at-point who (%code-block-plan (%code-block-info who view)))))

(commands:define-command (electric-backquote [n (commands:prefix-number)])
  "Inserts N backquotes as editing:self-insert does; while markdown:gfm-use-electric-backquote is on, the third at a line's start is replaced, with the two before it, at each cursor where it is, by the fenced block markdown:insert-gfm-code-block inserts, asking for the language once."
  (editing:self-insert n #\`)
  (let* ([who `markdown:electric-backquote] [view (views:command-view who)] [b (views:buffer view)] [doc (buffers:document b)]
         [fences (filter (lambda (p) (let ([l (%bol doc p)]) (and (fx= (fx- p l) 3) (string=? (%string doc l p) "```"))))
                         (map views:cursor-point (views:cursors view)))])
    (when (and (buffers:with-buffer b (gfm-use-electric-backquote)) (pair? fences))
      (for-each (lambda (p) (buffers:replace! b (fx- p 3) p "")) (list-sort fx> fences))
      ;; Every cursor typed the backquote, so only one whose fence was
      ;; taken away stands at its line's start.
      (let ([plan (%code-block-plan (%code-block-info who view))])
        (%edit-at-cursors who
          (lambda (s b p mark)
            (if (fx= p (%bol (buffers:document b) p)) (plan s b p mark) (values #f p mark))))))))

(define (%clean-language text)
  (let* ([text (list->string (filter (lambda (c) (not (memv c `(#\{ #\})))) (string->list text)))]
         [chars (string->list text)]
         [trimmed (let ([l (let skip ([cs chars]) (if (and (pair? cs) (char-whitespace? (car cs))) (skip (cdr cs)) cs))])
                    (reverse (let skip ([cs (reverse l)]) (if (and (pair? cs) (char-whitespace? (car cs))) (skip (cdr cs)) cs))))])
    (list->string (if (and (pair? trimmed) (char=? (car trimmed) #\.)) (cdr trimmed) trimmed))))

(commands:define-command (insert-foldable-block)
  "Inserts a details element with a summary at each cursor, or wraps its region in one."
  (%edit-at-cursors `markdown:insert-foldable-block
    (lambda (s b p mark)
      (let ([doc (buffers:document b)] [region (%region-of p mark)])
        (if region
            (let-values ([(edits point m) (%fenced-plan s b p mark "<details>\n<summary> </summary>" "</details>" "" #f)])
              (values edits (fx- point (string-length " </summary>")) #f))
            (let* ([indent (make-string (%indentation b p) #\space)]
                   [from (%skip-blanks-back doc p (%bol doc p))]
                   [before (%blank-before doc from)]
                   [text (string-append before indent "<details>\n<summary> </summary>\n</details>" indent)]
                   [after (%blank-after doc p)])
              (values (cons (%edit from p (string-append text after)) `())
                      (fx+ from (string-length before) (string-length indent) (string-length "<details>\n<summary>"))
                      #f)))))))

(define (%checkbox-plan s b p)
  (let* ([doc (buffers:document b)] [bounds (%bounds-at s b p)])
    (if bounds
        (if (%bounds-checkbox bounds)
            (values `() p #f)
            (let ([at (%skip-blanks doc (%item-marker-end (%bounds-item bounds)))])
              (values (cons (%edit at at "[ ] ") `()) (if (fx< at p) (fx+ p 4) (fx+ at 4)) #f)))
        (let ([at (%indentation-end doc p)])
          (if (or (%heading-at s doc p) (%code-at s p))
              (values `() p #f)
              (let* ([above (%previous-bol doc p)]
                     [marker (or (and above (let ([bounds (%bounds-at s b above)])
                                              (and bounds (fx= (%bounds-begin bounds) (%bol doc above)) (%bounds-marker bounds))))
                                 (buffers:with-buffer b (unordered-list-item-prefix)))]
                     [markup (string-append marker "[ ] ")])
                (values (cons (%edit at at markup) `())
                        (if (fx< at p) (fx+ p (string-length markup)) (fx+ at (string-length markup))) #f)))))))

(commands:define-command (insert-gfm-checkbox)
  "Adds a task box to the list item at each cursor, or makes its line a task item."
  (%edit-at-cursors `markdown:insert-gfm-checkbox (lambda (s b p mark) (%checkbox-plan s b p))))

(define (%region-boxes s b region)
  (let ([from (%bol (buffers:document b) (car region))])
    (filter (lambda (q) (and (fx<= from q) (fx< q (cdr region)))) (filter values (map %item-box (%items-list s))))))

;; As Markdown All in One's checkTaskList, a region's boxes take the
;; opposite of the first one's state, so they end alike.
(define (%toggle-plan s b p mark)
  (let* ([doc (buffers:document b)] [checked (if (buffers:with-buffer b (gfm-uppercase-checkbox)) "X" "x")]
         [region (%region-of p mark)] [boxes (if region (%region-boxes s b region) `())])
    (if (pair? boxes)
        (let ([new (if (eqv? (%char doc (fx+ (car boxes) 1)) #\space) checked " ")])
          (values (map (lambda (q) (%edit (fx+ q 1) (fx+ q 2) new))
                       (filter (lambda (q) (not (string=? (%string doc (fx+ q 1) (fx+ q 2)) new))) boxes))
                  p mark))
        (let* ([bounds (%bounds-at s b p)] [box (and bounds (%item-box (%bounds-item bounds)))])
          (if box
              (values (cons (%edit (fx+ box 1) (fx+ box 2) (if (eqv? (%char doc (fx+ box 1)) #\space) checked " ")) `()) p #f)
              (values #f p #f))))))

(commands:define-command (toggle-fontify-code-blocks-natively [arg (commands:prefix-argument)])
  "Turns on or off colouring each fenced code block as its language: with no prefix argument switches it, with one turns it on when positive and off otherwise."
  (let ([on? (if arg (fx> (commands:prefix-number) 0) (not (fontify-code-blocks-natively)))])
    (options:set! fontify-code-blocks-natively on?)
    (ask:message (if on? "Code blocks coloured as their language" "Code blocks not coloured as their language"))))

(commands:define-command (toggle-rich-view)
  "Turns on or off, in the current view alone while it shows this buffer, the rich view: prose in the reading font and markdown:rich-view-width columns wide, headings in their sizes, and the text's symbols hidden. A cursor in an element, but a link, shows its symbols."
  (let* ([view (views:command-view `markdown:toggle-rich-view)] [rich? (not (views:with-view view (views:hide-markup?)))])
    (for-each (lambda (setting) (views:set-option-in-buffer! view (car setting) (if rich? (cdr setting) (options:setting (car setting)))))
              (buffers:with-buffer (views:buffer view) (%rich-settings)))
    (ask:message (if rich? "Rich view" "Raw view"))))

(commands:define-command (toggle-gfm-checkbox)
  "Checks or clears the task box of the list item at each cursor; with a region, gives every task item whose line starts in it the opposite of the first one's state."
  (%edit-at-cursors `markdown:toggle-gfm-checkbox %toggle-plan))

(define (%point-at! view p) (views:set-cursor! (car (views:cursors view)) p #f))

;; Each link's parts come from the parse; the commands that act on a
;; link take the one with the latest start that holds point, the end
;; included, as markdown-mode's thing-at-point-looking-at takes a link
;; point has just finished.
(define (%link-at s p)
  (let ([links (%structure-links s)])
    (let loop ([i (fx- (vector-length links) 1)])
      (and (fx>= i 0)
           (let ([x (vector-ref links i)])
             (if (and (fx<= (%link-start x) p) (fx<= p (%link-end x))) x (loop (fx- i 1))))))))

(define (%reference-link? x) (memq (%link-kind x) `(full collapsed shortcut)))

(define (%link-text doc x) (%string doc (%link-text-start x) (%link-text-end x)))

(define (%link-reference doc x)
  (if (eq? (%link-kind x) `full) (%string doc (%link-reference-start x) (%link-reference-end x)) (%link-text doc x)))

;; CommonMark, and md4c, match a label with its case folded and each run
;; of white space, line breaks included, one space; markdown-mode compares
;; it as written, so a label wrapped by filling found no definition. A new
;; definition's label is written in lower case, as markdown-mode writes
;; it, where the comparison folds case fully, so ẞ matches SS.
(define (%spaced label)
  (let loop ([cs (string->list label)] [acc `()] [space? #f])
    (cond
      [(null? cs) (list->string (reverse acc))]
      [(memv (car cs) `(#\space #\tab #\newline #\return)) (loop (cdr cs) acc (pair? acc))]
      [space? (loop (cdr cs) (cons (car cs) (cons #\space acc)) #f)]
      [else (loop (cdr cs) (cons (car cs) acc) #f)])))

(define (%label label) (string-downcase (%spaced label)))

(define (%label-key label) (string-foldcase (%spaced label)))

(define (%definition-of s label)
  (let ([key (%label-key label)])
    (find (lambda (d) (string=? (%label-key (%definition-label d)) key)) (vector->list (%structure-definitions s)))))

(define (%defined? s label) (and (%definition-of s label) #t))

(define (%definition-at s doc p) (hashtable-ref (%line-index-record-definition-lines (%line-index s)) (%bol doc p) #f))

;; The layer is read after the wait for the parse, so a link the last
;; keys finished is found as the parse has it; point just after a link is
;; on it, as markdown-mode's markdown-link-p takes it.
(commands:define-command (do)
  "Does what fits point: goes between a footnote's marker and its text or between a reference link and its definition, follows a link, toggles a task item's box, aligns a Markdown table, or adds a box."
  (let* ([view (views:command-view `markdown:do)] [b (views:buffer view)] [s (%command-structure `markdown:do view)]
         [doc (buffers:document b)] [p (views:point view)] [link (%link-at s p)])
    (cond
      [(%footnote-text-at s b p) => (lambda (f) (%footnote-return `markdown:do view s f))]
      [(%marker-at s p) => (lambda (m) (%footnote-goto-text `markdown:do view s m))]
      [(and link (%reference-link? link)) (%reference-goto-definition `markdown:do view s link)]
      [(%definition-at s doc p) => (lambda (d) (%reference-goto-link `markdown:do view s d))]
      [(and link (or (%span-at b source-links p) (and (fx> p 0) (%span-at b source-links (fx- p 1)))))
       => (lambda (span) (follow-link-at-point (%span-address b span) #f))]
      [(and (%in-table? s doc p) (not (let ([bounds (%bounds-at s b p)]) (and bounds (%item-box (%bounds-item bounds))))))
       (table-align)]
      [else
       (%edit-at-cursors `markdown:do
         (lambda (s b p mark)
           (let ([bounds (%bounds-at s b p)])
             (if (or (let ([region (%region-of p mark)]) (and region (pair? (%region-boxes s b region))))
                     (and bounds (%item-box (%bounds-item bounds))))
                 (%toggle-plan s b p mark)
                 (%checkbox-plan s b p)))))])))

(define (%url? text)
  (let ([colon (%find-string text ":" 0)])
    (and colon (fx> colon 0)
         (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c `(#\+ #\- #\.)))) (string->list (substring text 0 colon)))
         (char-alphabetic? (string-ref text 0))
         (not (exists char-whitespace? (string->list text))))))

;; The parse gives the references and addresses markdown-mode searches
;; the text for, so none comes from code, and a footnote is no reference.
(define (%link-candidates s doc)
  (let ([references
         (let loop ([ds (vector->list (%structure-definitions s))] [keys `()] [acc `()])
           (cond
             [(null? ds) (reverse acc)]
             [(member (%label-key (%definition-label (car ds))) keys) (loop (cdr ds) keys acc)]
             [else (loop (cdr ds) (cons (%label-key (%definition-label (car ds))) keys)
                         (cons (%label (%definition-label (car ds))) acc))]))]
        [placed
         (append
           (fold-right
             (lambda (d acc)
               (let ([address (%definition-address (%string doc (%definition-url-start d) (%definition-url-end d)))])
                 (if address (cons (cons (%definition-url-start d) address) acc) acc)))
             `() (vector->list (%structure-definitions s)))
           (fold-right
             (lambda (x acc)
               (case (%link-kind x)
                 [(inline autolink bare)
                  (cons (cons (%link-destination-start x) (%string doc (%link-destination-start x) (%link-destination-end x))) acc)]
                 [(email) (cons (cons (%link-text-start x) (%string doc (%link-text-start x) (%link-text-end x))) acc)]
                 [else acc]))
             `() (vector->list (%structure-links s))))])
    (values references
            (let loop ([ps (list-sort (lambda (a b) (fx< (car a) (car b))) placed)] [acc `()])
              (cond
                [(null? ps) (reverse acc)]
                [(or (string=? (cdar ps) "") (member (cdar ps) acc)) (loop (cdr ps) acc)]
                [else (loop (cdr ps) (cons (cdar ps) acc))])))))

;; A definition's range is markdown-mode's colouring pattern's, which
;; keeps a title in ' or () and reaches across a line break to the next
;; line when the address is missing; the address is CommonMark's
;; destination at its start: up to the > of one in <>, else up to white
;; space. A missing one, whose range starts the next line's [, gives none.
(define (%definition-address text)
  (let ([n (string-length text)])
    (cond
      [(or (fx= n 0) (char=? (string-ref text 0) #\[)) #f]
      [(char=? (string-ref text 0) #\<)
       (let loop ([i 1])
         (cond
           [(or (fx>= i n) (memv (string-ref text i) `(#\newline #\<))) #f]
           [(char=? (string-ref text i) #\\) (loop (fx+ i 2))]
           [(char=? (string-ref text i) #\>) (substring text 0 (fx+ i 1))]
           [else (loop (fx+ i 1))]))]
      [else
       (let loop ([i 0])
         (if (or (fx= i n) (char-whitespace? (string-ref text i))) (substring text 0 i) (loop (fx+ i 1))))])))

;; The address is offered as written, where markdown-mode decodes it, so
;; keeping it keeps a link whose address has spaces or escapes.
(define (%link-answers doc x)
  (case (%link-kind x)
    [(inline)
     (values (%string doc (%link-destination-start x) (%link-destination-end x)) (%link-text doc x)
             (and (%link-title-start x) (%string doc (%link-title-start x) (%link-title-end x))))]
    [(full) (values (string-append "[" (%link-reference doc x) "]") (%link-text doc x) #f)]
    [(collapsed shortcut) (values "[]" (%link-text doc x) #f)]
    [else (values (%link-text doc x) #f #f)]))

(define (%insert-link who image?)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [p (views:point view)] [region (%region-of p (views:mark view))]
         [link (and (not region) (%link-at s p))])
    (when (and link (eq? (%link-kind link) `wiki))
      (error who "Point is in a wiki link"))
    (when (and (not region) (not link) (%marker-at s p))
      (error who "Point is in a footnote marker"))
    (let*-values ([(link-uri link-text link-title) (if link (%link-answers doc link) (values #f #f #f))]
                  [(references addresses) (%link-candidates s doc)])
      (let* ([target (%target view)] [region-text (and region (%string doc (car region) (cdr region)))]
             [replaced (cond [region region] [link (cons (%link-start link) (%link-end link))] [else #f])]
             [replaced-text (and replaced (%string doc (car replaced) (cdr replaced)))]
             [anchor-start (and replaced (buffers:anchor b (car replaced)))]
             [anchor-end (and replaced (buffers:anchor-after b (cdr replaced)))]
             [uri (or link-uri (and region-text (%url? region-text) region-text))]
             [text (or link-text (and region-text (not (%url? region-text)) region-text))]
             [answer (ask:line-with-candidates "URL or [reference]: "
                       (append (map (lambda (r) (string-append "[" r "]")) references) addresses) #f uri link-history)]
             [ref (cond
                    [(and (fx>= (string-length answer) 2) (char=? (string-ref answer 0) #\[)
                          (char=? (string-ref answer (fx- (string-length answer) 1)) #\]))
                     (substring answer 1 (fx- (string-length answer) 1))]
                    [(string=? answer "") ""]
                    [else #f])]
             [uri (and (not ref) answer)]
             [maker (buffers:with-buffer b (link-make-text-function))]
             [text (or text (and maker uri (maker uri)))]
             [text (ask:line-with-candidates (cond [image? "Alt text: "] [ref "Link text: "] [else "Link text (blank for plain URL): "])
                     references #f text link-history)]
             [text (and (not (string=? text "")) text)]
             [plain? (and uri (not text))]
             [implicit? (equal? ref "")]
             [ref (if implicit? text ref)]
             [defined? (and ref (%defined? s ref))]
             [ref-url (and (not uri) (not defined?) (ask:line-with-candidates "Reference URL: " addresses #f #f link-history))]
             [title (and (not (or plain? defined? (buffers:with-buffer b (disable-tooltip-prompt))))
                         (ask:line-with-history "Title (tooltip text, optional): " link-title link-history))]
             [title (and title (not (string=? title "")) title)])
        (when (and image? implicit?)
          (error who "Reference required: implicit image references are invalid"))
        (%resume! who target)
        ;; The parse may be waited for again, while edits before the link
        ;; move its anchors, so they are read after it. Text another page
        ;; inserted at point lies between two anchors there, so an
        ;; insertion goes at point, and a replacement whose text changed
        ;; is refused.
        (let* ([s (%command-structure who view)] [doc (buffers:document b)]
               [range (if replaced
                          (let ([a (buffers:anchor-position anchor-start)] [z (buffers:anchor-position anchor-end)])
                            (unless (and (fx<= a z) (string=? (%string doc a z) replaced-text))
                              (error who "The text the command was given changed while it waited"))
                            (cons a z))
                          (let ([p (views:point view)]) (cons p p)))]
               [a (car range)] [z (cdr range)]
               [definition-at (and ref text (not (%defined? s ref))
                                   (%new-text-location s b z (buffers:with-buffer b (reference-location))))]
               [title-part (if title (string-append " \"" title "\"") "")]
               [bang (if image? "!" "")]
               [link-text (cond
                            [(and uri text) (string-append bang "[" text "](" uri title-part ")")]
                            [(and implicit? text link (eq? (%link-kind link) `shortcut)) (string-append bang "[" text "]")]
                            [(and ref text) (string-append bang "[" text "][" (if implicit? "" ref) "]")]
                            [uri (string-append "<" uri ">")]
                            [else ""])]
               [point (fx+ a (string-length link-text))])
          ;; An unchanged link is not written again: the edit would make
          ;; the buffer modified, and a save would then change the file.
          (unless (string=? link-text (%string doc a z))
            (buffers:replace! b a z link-text))
          (%point-at! view point)
          (when definition-at
            (%insert-definition! b (fx+ definition-at (fx- (string-length link-text) (fx- z a))) ref ref-url title)
            (when ref-url
              (ask:message (string-append "Reference [" ref "] was defined, press " (%keys-of do) " to jump there")))))))))

(define (%keys-of command)
  (let ([keys (keys:where-is (web:current-client) command)])
    (if (pair? keys) (car keys) (string-append "M-x " (symbol->string (commands:command-name command))))))

(define (%new-text-location s b p location)
  (let ([doc (buffers:document b)])
    (case location
      [(end) (%text-end doc)]
      [(immediately) (%end-of-text-block doc p)]
      [(subtree) (%end-of-subtree s doc p)]
      [else (%end-of-defun s doc p)])))

(define (%insert-definition! b at label url title)
  (let* ([doc (buffers:document b)]
         [blank? (or (%blank-line? doc at) (%definition-line? doc at))]
         [lead (string-append (if blank? "" "\n") "\n[" label "]: ")]
         [text (string-append lead (or url "") (if title (string-append " \"" title "\"") ""))]
         [text (if (eqv? (%char doc at) #\newline) text (string-append text "\n"))])
    (buffers:replace! b at at text)
    (fx+ at (string-length lead))))

(define (%definition-line? doc p)
  (let ([line (%line doc p)])
    (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\[) (%find-string line "]:" 1) #t)))

(define (%end-of-defun s doc p)
  (let ([next (find (lambda (h) (fx> (%heading-line h) p)) (%headings s))])
    (if next
        (let loop ([q (%heading-line next)])
          (let ([c (%char doc (fx- q 1))]) (if (and c (char-whitespace? c) (fx> q p)) (loop (fx- q 1)) q)))
        (%text-end doc))))

(define (%end-of-text-block doc p)
  (let loop ([l (%next-bol doc p)])
    (cond [(not l) (%text-end doc)] [(%blank-line? doc l) l] [else (loop (%next-bol doc l))])))

(commands:define-command (insert-link)
  "Inserts a link at point or edits the one there, or makes the region its text or its address, asking for its address, text and title."
  (%insert-link `markdown:insert-link #f))

(commands:define-command (insert-image)
  "Inserts an image at point or edits the link or image there, or makes the region its alternative text or its address, asking for its address, text and title."
  (%insert-link `markdown:insert-image #t))

(commands:define-command (kill-thing-at-point)
  "Deletes the code span, heading, rule, link, image, autolink, wiki link, bold, italic, strikethrough, footnote, reference definition or list item at point and puts its text, without markup, on the kill ring."
  (%list-command `markdown:kill-thing-at-point view s (%kill-thing-at-point)))

(define (%kill-thing-at-point)
  (%edit-at-point `markdown:kill-thing-at-point
    (lambda (s b p mark)
      (let* ([doc (buffers:document b)]
             [kill (lambda (text a z) (kill-ring:push! (cons text `())) (values (cons (%edit a z "") `()) a #f))])
        (cond
          [(%inline-at s `code p)
           => (lambda (x) (kill (%string doc (%span-opener-end x) (%span-closer-start x)) (%span-start x) (%span-end x)))]
          [(%atx-at s doc p) => (lambda (h) (kill (%atx-text doc h) (%bol doc p) (%eol doc p)))]
          [(%setext-at s doc p)
           => (lambda (h) (kill (%line doc (%heading-line h)) (%heading-line h) (%eol doc (%heading-end h))))]
          [(%rule-at s doc p) (kill (%line doc p) (%bol doc p) (%eol doc p))]
          [(%link-at s p) => (lambda (x) (kill (%link-text doc x) (%link-start x) (%link-end x)))]
          [(exists (lambda (kind) (%inline-at s kind p)) `(strong emphasis strikethrough))
           => (lambda (x) (kill (%string doc (%span-opener-end x) (%span-closer-start x)) (%span-start x) (%span-end x)))]
          [(or (%marker-at s p) (%footnote-text-at s b p)) (%footnote-kill-plan `markdown:kill-thing-at-point s b p)]
          [(%definition-at s doc p)
           => (lambda (d) (kill (%string doc (%definition-url-start d) (%definition-url-end d)) (%definition-start d) (%definition-end d)))]
          [(%bounds-at s b p)
           => (lambda (bounds) (kill (%string doc (%bounds-begin bounds) (%bounds-end bounds)) (%bounds-begin bounds) (%bounds-end bounds)))]
          [else (error `markdown:kill-thing-at-point "Nothing found at point to kill")])))))

(define (%marker-at s p)
  (let ([markers (%structure-markers s)])
    (let loop ([i 0])
      (and (fx< i (vector-length markers))
           (let ([m (vector-ref markers i)])
             (if (and (fx<= (%marker-start m) p) (fx<= p (%marker-end m))) m (loop (fx+ i 1))))))))

(define (%first-marker s label)
  (find (lambda (m) (string-ci=? (%marker-label m) label)) (vector->list (%structure-markers s))))

(define (%footnote-of s label)
  (find (lambda (f) (string-ci=? (%footnote-label f) label)) (vector->list (%structure-footnotes s))))

(define (%footnote-at-line s l) (hashtable-ref (%line-index-record-footnote-lines (%line-index s)) l #f))

(define (%indented? b l) (fx>= (%indentation b l) 4))

;; markdown-mode's markdown-footnote-text-positions: a footnote's text
;; runs from its label's line over the blank and indented lines after it,
;; less trailing blank lines, and a blank or indented line below a label
;; is in its footnote.
(define (%footnote-text-at s b p)
  (let ([doc (buffers:document b)])
    (let up ([l (%bol doc p)])
      (cond
        [(%footnote-at-line s l) => (lambda (f) (cons f (%footnote-text-end b l)))]
        [(and (%previous-bol doc l) (or (%blank-line? doc l) (%indented? b l))) (up (%previous-bol doc l))]
        [else #f]))))

(define (%footnote-text-end b l)
  (let* ([doc (buffers:document b)]
         [last (let down ([l l])
                 (let ([next (%next-bol doc l)])
                   (if (and next (or (%blank-line? doc next) (%indented? b next))) (down next) l)))]
         [last (let back ([l last]) (if (%blank-line? doc l) (back (%previous-bol doc l)) l))])
    (or (%next-bol doc last) (%eol doc last))))

(define (%footnote-goto-text who view s m)
  (let ([f (%footnote-of s (%marker-label m))])
    (unless f
      (error who (string-append "No definition found for footnote ‘" (%marker-label m) "’")))
    (%point-at! view (%footnote-text-start f))))

(define (%footnote-return who view s text)
  (let* ([label (%footnote-label (car text))] [m (%first-marker s label)])
    (unless m
      (error who (string-append "Footnote marker ‘" label "’ not found")))
    (%point-at! view (%marker-end m))))

;; From a marker, markdown-mode's markdown-footnote-kill deletes that
;; marker; from the text, the first marker of its label. It then deletes
;; the text, and one line break where two blank lines would meet. A
;; marker inside the footnote's own text goes with the text and out of
;; the kill, since markdown-mode deletes the marker first.
(define (%footnote-kill-plan who s b p)
  (let* ([doc (buffers:document b)] [in-text (%footnote-text-at s b p)]
         [marker (if in-text (%first-marker s (%footnote-label (car in-text))) (%marker-at s p))])
    (unless (or in-text marker)
      (error who "Not at a footnote"))
    (let ([text (or in-text
                    (let ([f (%footnote-of s (%marker-label marker))])
                      (unless f
                        (error who (string-append "No text for footnote ‘" (%marker-label marker) "’")))
                      (cons f (%footnote-text-end b (%footnote-start f)))))])
      (let* ([start (%footnote-start (car text))] [end (cdr text)]
             [inside? (and marker (fx<= start (%marker-start marker)) (fx< (%marker-start marker) end))]
             [from (%footnote-text-start (car text))]
             [killed (if inside?
                         (string-append (%string doc from (%marker-start marker)) (%string doc (%marker-end marker) end))
                         (%string doc from end))]
             ;; markdown-mode deletes the marker before it looks at the
             ;; lines around the text, so a line holding only the marker is
             ;; blank then.
             [blank? (lambda (l)
                       (let ([line (%line doc l)] [bol (%bol doc l)])
                         (%blank-string?
                           (if (and marker (not inside?) (fx= (%bol doc (%marker-start marker)) bol))
                               (string-append (substring line 0 (fx- (%marker-start marker) bol))
                                              (substring line (fx- (%marker-end marker) bol) (string-length line)))
                               line))))]
             [joined? (and (fx> start (%text-start doc)) (or (fx= end (%text-end doc)) (blank? end))
                           (let ([before (%previous-bol doc start)]) (and before (blank? before))))]
             [text-edit (%edit (if joined? (fx- start 1) start) end "")]
             [edits (if (and marker (not inside?)) `(,(%edit (%marker-start marker) (%marker-end marker) "") ,text-edit) `(,text-edit))]
             [point (if in-text
                        (if (and marker (not inside?) (fx< (%marker-start marker) start))
                            (fx- start (fx- (%marker-end marker) (%marker-start marker)))
                            start)
                        (%post edits (%marker-start marker)))])
        (kill-ring:push! `(,(let skip ([i 0])
                              (if (and (fx< i (string-length killed)) (char-whitespace? (string-ref killed i)))
                                  (skip (fx+ i 1))
                                  (substring killed i (string-length killed))))))
        (values edits (fxmin point (%post edits (%text-end doc))) #f)))))

(commands:define-command (footnote-goto-text)
  "Moves point to the text of the footnote whose marker is at point."
  (let* ([view (views:command-view `markdown:footnote-goto-text)]
         [s (%command-structure `markdown:footnote-goto-text view)]
         [m (%marker-at s (views:point view))])
    (unless m
      (error `markdown:footnote-goto-text "Not at a footnote marker"))
    (%footnote-goto-text `markdown:footnote-goto-text view s m)))

(commands:define-command (footnote-return)
  "Moves point to just after the marker of the footnote whose text holds point."
  (let* ([view (views:command-view `markdown:footnote-return)] [b (views:buffer view)]
         [s (%command-structure `markdown:footnote-return view)] [text (%footnote-text-at s b (views:point view))])
    (unless text
      (error `markdown:footnote-return "Not in a footnote"))
    (%footnote-return `markdown:footnote-return view s text)))

(commands:define-command (footnote-kill)
  "Deletes the footnote at point, its marker and its text, and puts the text on the kill ring."
  (%edit-at-point `markdown:footnote-kill (lambda (s b p mark) (%footnote-kill-plan `markdown:footnote-kill s b p))))

;; markdown-mode's markdown-footnote-counter is seeded once, then counted
;; up, so a number given out is not given again after its footnote is
;; undone.
(define %footnote-counters (make-weak-eq-hashtable))

(define (%next-footnote-number s b)
  (let ([n (+ 1 (or (eq-hashtable-ref %footnote-counters b #f) (%structure-footnote-seed s)))])
    (eq-hashtable-set! %footnote-counters b n)
    n))

(define (%whitespace? c) (and c (char-whitespace? c)))

;; BEFORE is the marker when it is inserted at the same place, since
;; markdown-mode's blank-line rules look back over it.
(define (%footnote-text doc at before label)
  (let* ([char-before (lambda (k) (let ([i (fx- (string-length before) k)])
                                    (if (fx>= i 0) (string-ref before i) (%char doc (fx- at (fx- k (string-length before)))))))]
         [start? (and (string=? before "") (fx= at (%text-start doc)))]
         [first (if (or start? (eqv? (char-before 1) #\newline)) "" "\n")]
         [blank-before? (or start?
                            (let back ([k (if (string=? first "") 2 1)])
                              (let ([c (char-before k)])
                                (cond [(eqv? c #\newline) #t] [(%whitespace? c) (back (fx+ k 1))] [else #f]))))]
         [line-end (%eol doc at)]
         [blank-line? (%blank-string? (%string doc at line-end))]
         [lead (string-append first (if blank-before? "" "\n") (if blank-line? "" "\n"))]
         [at-eol? (and blank-line? (fx= at line-end))]
         [trail (cond
                  [(not at-eol?) "\n\n"]
                  [(fx= at (%text-end doc)) ""]
                  [(let skip ([q (fx+ at 1)])
                     (let ([c (%char doc q)])
                       (cond [(eqv? c #\newline) #t] [(and (%whitespace? c) (fx< q (%text-end doc))) (skip (fx+ q 1))] [else #f])))
                   ""]
                  [else "\n"])])
    (values (string-append lead label trail) (fx+ (string-length lead) (string-length label)))))

(commands:define-command (insert-footnote)
  "Inserts a footnote marker with the next number at point, and its text where markdown:footnote-location says, leaving point in the text."
  (let* ([view (views:command-view `markdown:insert-footnote)] [b (views:buffer view)]
         [s (%command-structure `markdown:insert-footnote view)] [doc (buffers:document b)] [p (views:point view)]
         [n (number->string (%next-footnote-number s b))]
         [marker (string-append "[^" n "]")]
         [at (%new-text-location s b p (buffers:with-buffer b (footnote-location)))])
    (let-values ([(text offset) (%footnote-text doc at (if (fx= at p) marker "") (string-append "[^" n "]: "))])
      (%apply! b (if (fx= at p)
                     `(,(%edit p p (string-append marker text)))
                     `(,(%edit p p marker) ,(%edit at at text))))
      (%point-at! view (fx+ at (string-length marker) offset))
      (jump-history:push! b (fx+ p (string-length marker)) view))))

;; markdown-mode's markdown-make-regex-link-generic finds inline links and
;; images, full and collapsed references, wiki links and autolinks in
;; angle brackets with a scheme; a link inside another is passed with it.
(define (%motion-links s)
  (let loop ([links (vector->list (%structure-links s))] [end -1] [acc `()])
    (cond
      [(null? links) (reverse acc)]
      [(and (memq (%link-kind (car links)) `(inline full collapsed wiki autolink)) (fx>= (%link-start (car links)) end))
       (loop (cdr links) (%link-end (car links)) (cons (car links) acc))]
      [else (loop (cdr links) end acc)])))

(define (%next-link-start links p)
  (let ([from (let ([on (find (lambda (x) (and (fx<= (%link-start x) p) (fx<= p (%link-end x)))) (reverse links))])
                (if on (%link-end on) (fx+ p 1)))])
    (let ([next (find (lambda (x) (and (fx>= (%link-start x) from) (fx> (%link-start x) p))) links)])
      (and next (%link-start next)))))

(define (%previous-link-start links p)
  (let ([previous (find (lambda (x) (and (fx<= (%link-end x) p) (fx< (%link-start x) p))) (reverse links))])
    (and previous (%link-start previous))))

;; editing:move-cursors! raises when the main cursor stays, where
;; markdown-mode's command returns nil, so with no link for the main
;; cursor nothing moves.
(define (%link-motion who target)
  (let* ([view (views:command-view who)] [s (%command-structure who view)] [links (%motion-links s)])
    (when (target links (views:point view))
      (editing:move-cursors! who view 1
        (lambda (c doc lo hi) (values (or (target links (views:cursor-point c)) (views:cursor-point c)) #f))))))

(commands:define-command (next-link)
  "Moves each cursor to the start of the next inline link or image, full or collapsed reference link, autolink in angle brackets with a scheme, or wiki link."
  (%link-motion `markdown:next-link %next-link-start))

(commands:define-command (previous-link)
  "Moves each cursor to the start of the previous inline link or image, full or collapsed reference link, autolink in angle brackets with a scheme, or wiki link."
  (%link-motion `markdown:previous-link %previous-link-start))

(define (%reference-goto-definition who view s x)
  (let* ([b (views:buffer view)] [doc (buffers:document b)]
         [label (%label (%link-reference doc x))] [d (%definition-of s label)])
    (if d
        (%point-at! view (%definition-url-start d))
        (let ([at (%new-text-location s b (%link-start x) (buffers:with-buffer b (reference-location)))])
          (%point-at! view (%insert-definition! b at label #f #f))))))

(commands:define-command (reference-goto-definition)
  "Moves point to the definition of the reference link at point, adding an empty one where markdown:reference-location says when there is none."
  (let* ([view (views:command-view `markdown:reference-goto-definition)]
         [s (%command-structure `markdown:reference-goto-definition view)] [x (%link-at s (views:point view))])
    (when (and x (%reference-link? x))
      (%reference-goto-definition `markdown:reference-goto-definition view s x))))

;; markdown-mode lists the links in a buffer of buttons; here the user
;; picks one, and the positions offered are anchors, since the buffer may
;; change while the question waits.
(define (%reference-goto-link who view s d)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [label (%definition-label d)]
         [uses (filter (lambda (x) (and (%reference-link? x) (string=? (%label-key (%link-reference doc x)) (%label-key label))))
                       (vector->list (%structure-links s)))])
    (cond
      [(null? uses) (error who (string-append "No links for reference " label))]
      [(null? (cdr uses)) (%point-at! view (%link-start (car uses)))]
      [else
       (let* ([choices (map (lambda (x)
                              (cons (string-append (%link-text doc x) " (line " (number->string (document:line doc (%link-start x))) ")")
                                    (buffers:anchor b (%link-start x))))
                            uses)]
              [target (%target view)]
              [chosen (ask:choice (string-append "Links using reference " label ": ") choices)])
         (%resume! who target)
         (jump-history:jump-to b (buffers:anchor-position chosen)))])))

;; A heading or rule in a quote or a list item keeps what stands before it
;; on its line, the quote's marks or the item's indentation, which
;; markdown-mode's line-start patterns never reach; a setext heading there
;; is left, as its underline is a line of its own.
(define (%completion s b h-or-rule)
  (let ([doc (buffers:document b)])
    (cond
      [(and (vector? h-or-rule) (not (%heading-setext? h-or-rule)))
       (let* ([h h-or-rule] [a (%heading-point h)] [e (%eol doc a)] [hashes (make-string (%heading-level h) #\#)]
              [text (%compressed (%atx-text-at doc a e))]
              [new (if (string=? text "") (string-append hashes " " hashes) (string-append hashes " " text " " hashes))])
         (and (not (string=? new (%string doc a e)))
              (cons (%edit a e new) (fx+ a (string-length hashes) 1 (string-length text)))))]
      [(vector? h-or-rule)
       (let* ([h h-or-rule] [a (%heading-line h)] [z (%eol doc (%heading-end h))] [raw (%line doc a)] [text (%compressed raw)]
              [u (%bol doc (%heading-end h))]
              [trimmed (%string doc (%skip-blanks doc u) (%skip-blanks-back doc z u))])
         (and (not (memv (%char doc u) `(#\space #\tab #\>)))
              (not (eqv? (%char doc a) #\>))
              ;; Code points, as markdown-incomplete-setext-p counts them,
              ;; though the underline written counts display width.
              (or (not (fx= (string-length trimmed) (string-length text))) (not (string=? raw text)))
              (let ([before (%blank-before doc a)] [after (%blank-after doc z)])
                (cons (%edit a z (string-append before text "\n"
                                   (make-string (string-width text) (if (fx= (%heading-level h) 1) #\= #\-)) after))
                      (fx+ a (string-length before) (string-length text))))))]
      [else
       (let* ([l (car h-or-rule)] [e (%eol doc l)] [strings (buffers:with-buffer b (hr-strings))]
              [a (let loop ([q l]) (if (memv (%char doc q) `(#\space #\tab #\>)) (loop (fx+ q 1)) q))])
         (and (not (member (%string doc a e) strings))
              (cons (%edit a e (car strings)) (fx+ a (string-length (car strings))))))])))

(define (%markup-on-line s doc l)
  (or (%atx-at s doc l) (%setext-at s doc l) (and (%rule-at s doc l) (cons (%bol doc l) #f))))

(define (%complete-plan who region-of)
  (lambda (s b p mark)
    (let* ([doc (buffers:document b)] [region (region-of b p mark)])
      (if region
          (let* ([things (let loop ([l (%bol doc (car region))] [acc `()])
                           (if (and l (fx< l (cdr region)))
                               (loop (%next-bol doc l)
                                     (let ([thing (%markup-on-line s doc l)])
                                       (if (and thing (not (member thing acc))) (cons thing acc) acc)))
                               acc))]
                 [edits (filter values (map (lambda (thing) (let ([c (%completion s b thing)]) (and c (car c)))) things))])
            (values edits (%post edits p) #f))
          (let ([thing (%markup-on-line s doc p)])
            (unless thing (error who "Nothing to complete at point"))
            (let ([c (%completion s b thing)])
              (unless c (error who "Markup at point is complete"))
              (values (cons (car c) `()) (cdr c) #f)))))))

(commands:define-command (complete)
  "Completes the markup of the heading or rule at point, or of those in the region: an ATX heading's closing hashes and single spaces, a setext heading's underline to its text's length, a rule as the first of markdown:hr-strings, as markdown-mode's markdown-complete does."
  (%edit-at-point `markdown:complete (%complete-plan `markdown:complete (lambda (b p mark) (%region-of p mark)))))

(commands:define-command (complete-buffer)
  "Completes the markup of every heading and rule of the buffer as markdown:complete does."
  (%edit-at-point `markdown:complete-buffer
    (%complete-plan `markdown:complete-buffer
      (lambda (b p mark) (let ([doc (buffers:document b)]) (cons (%text-start doc) (%text-end doc)))))))

(commands:define-command (toggle-math [prefix (commands:prefix-argument)])
  "Adds latex-math to the buffer's markdown:dialect, so $…$ and $$…$$ are math, or takes it away; a prefix adds it when its number is positive and takes it away otherwise, as markdown-mode's markdown-toggle-math does."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:toggle-math "not a prefix argument" prefix))
  (let* ([b (views:buffer (views:command-view `markdown:toggle-math))]
         [flags (buffers:with-buffer b (dialect))]
         [on? (cond [(not prefix) (not (memq `latex-math flags))] [(eq? prefix `-) #f] [(pair? prefix) (> (car prefix) 0)] [else (> prefix 0)])])
    (buffers:with-buffer b (options:set-local! dialect (if on? (if (memq `latex-math flags) flags (append flags `(latex-math))) (remq `latex-math flags))))
    (ask:message (if on? "Markdown math support enabled" "Markdown math support disabled"))))

(define (%draw-reference-page node view) (haml (:div.markdown-reference-page (views:draw-children view node))))

(buffers:define-kind %reference-page (content nodes) (draw %draw-reference-page))

;; The list is written with splice!, which asks no layer, and nothing else
;; may edit it.
(buffers:define-layer %reference-read-only (read-only) (sticky both))

(commands:define-command (push-reference-button [button (ui:pushed-button)])
  "Does what a button of markdown:check-refs or markdown:unused-refs says: goes to its line, adds its reference's definition, or kills its definition."
  (unless (and (document:node? button) (eq? (document:node-kind button) `markdown:reference-button))
    (assertion-violation `markdown:push-reference-button "not a reference button" button))
  (let* ([who `markdown:push-reference-button] [attribute (lambda (name) (document:node-attribute button name))]
         [b (buffers:find (attribute `buffer))])
    (unless (and b (buffers:live? b) (%markdown-buffer? b))
      (error who "The Markdown buffer the list was made from is gone"))
    (layout:call-with-overriding-action layout:display-in-other-view (lambda () (layout:switch-to-buffer b)))
    (let* ([view (layout:selected-view)] [line (attribute `line)] [p (editing:line-position b line)])
      (views:set-point! view p)
      (case (attribute `action)
        [(define)
         (let ([s (%structure b)])
           (unless s (error who "The buffer's Markdown parse is not available"))
           (%index-lines! s b)
           (views:set-point! view
             (%insert-definition! b (%new-text-location s b p (buffers:with-buffer b (reference-location))) (attribute `label) #f #f))
           (%show-references! b `undefined #t))]
        [(kill)
         (let ([doc (buffers:document b)])
           (buffers:replace! b (%bol doc p) (or (%next-bol doc p) (%eol doc p)) "")
           (%show-references! b `unused #t))]))))

(ui:define-link reference-button push-reference-button)

(define (%reference-key doc x) (%label-key (%link-reference doc x)))

;; A shortcut reference, [r], uses its definition too, which markdown-mode's
;; pattern does not find.
(define (%references s doc kind)
  (let ([links (filter %reference-link? (vector->list (%structure-links s)))])
    (case kind
      [(undefined)
       (let ([entries (fold-left
                        (lambda (acc x)
                          (let ([key (%reference-key doc x)] [line (document:line doc (%link-start x))])
                            (cond
                              [(%defined? s (%link-reference doc x)) acc]
                              [(find (lambda (e) (string=? (vector-ref e 0) key)) acc)
                               => (lambda (e) (vector-set! e 2 (cons line (vector-ref e 2))) acc)]
                              [else (cons (vector key (%label (%link-reference doc x)) (cons line `())) acc)])))
                        `() links)])
         (reverse (map (lambda (e) (vector (vector-ref e 0) (vector-ref e 1) (reverse (vector-ref e 2)))) entries)))]
      [else
       (fold-right
         (lambda (d acc)
           (if (exists (lambda (x) (string=? (%reference-key doc x) (%label-key (%definition-label d)))) links)
               acc
               (cons (vector #f (%definition-label d) (cons (document:line doc (%definition-start d)) `())) acc)))
         `() (vector->list (%structure-definitions s)))])))

(define (%show-references! b kind silent?)
  (let ([s (%structure b)] [name (string-append (if (eq? kind `undefined) "*Undefined references for " "*Unused references for ")
                                                (buffers:name b) "*")])
    (unless s (error `markdown:check-refs "The buffer's Markdown parse is not available"))
    (%index-lines! s b)
    (let ([found (%references s (buffers:document b) kind)] [shown (buffers:find name)])
      (if (null? found)
          (begin
            (when shown (buffers:kill! shown))
            (unless silent?
              (ask:message (if (eq? kind `undefined) "No undefined references found" "No unused references found"))))
          (let* ([button (lambda (action line label text)
                           (reference-button `((action . ,action) (buffer . ,(buffers:name b)) (line . ,line) (label . ,label)) text))]
                 [rows (map (lambda (e)
                              (let ([label (vector-ref e 1)] [lines (vector-ref e 2)])
                                (apply rich-text:paragraph `()
                                  (if (eq? kind `undefined)
                                      `(,(button `define (car lines) label label) " ("
                                        ,@(let loop ([lines lines])
                                            (if (null? (cdr lines))
                                                `(,(button `go (car lines) label (number->string (car lines))))
                                                `(,(button `go (car lines) label (number->string (car lines))) " " ,@(loop (cdr lines)))))
                                        ")\n")
                                      `(,(button `go (car lines) label label) ,(string-append " (" (number->string (car lines)) ") [")
                                        ,(button `kill (car lines) label "X") "]\n")))))
                            found)]
                 [page (apply %reference-page `()
                         (rich-text:paragraph `() (if (eq? kind `undefined) "The following references are undefined:\n" "The following references are unused:\n"))
                         (rich-text:paragraph `() "\n")
                         rows)]
                 [list-buffer (or shown (let ([new (buffers:make name (%reference-page `()))])
                                          (buffers:set-silent! new #t)
                                          (modes:set-major-mode modes:special new)
                                          new))])
            (buffers:splice! list-buffer 0 (document:length (buffers:document list-buffer)) (document:from-datum page))
            (let ([n (document:length (buffers:document list-buffer))])
              (buffers:set-spans! (buffers:layer list-buffer %reference-read-only) 0 n `((0 ,n ()))))
            (unless (layout:find-view list-buffer)
              (layout:call-with-overriding-action layout:display-in-other-view (lambda () (layout:switch-to-buffer list-buffer)))))))))

(commands:define-command (check-refs)
  "Lists the references of the buffer's links that no definition has, in a buffer of buttons, as markdown-mode's markdown-check-refs does."
  (let ([view (views:command-view `markdown:check-refs)])
    (%command-structure `markdown:check-refs view)
    (%show-references! (views:buffer view) `undefined #f)))

(commands:define-command (unused-refs)
  "Lists the reference definitions no link of the buffer uses, in a buffer of buttons, as markdown-mode's markdown-unused-refs does."
  (let ([view (views:command-view `markdown:unused-refs)])
    (%command-structure `markdown:unused-refs view)
    (%show-references! (views:buffer view) `unused #f)))

(commands:define-command (reference-goto-link)
  "Moves point to the link using the reference defined at point, asking which when several do."
  (let* ([view (views:command-view `markdown:reference-goto-link)] [b (views:buffer view)]
         [s (%command-structure `markdown:reference-goto-link view)] [d (%definition-at s (buffers:document b) (views:point view))])
    (unless d
      (error `markdown:reference-goto-link "No reference definition at point"))
    (%reference-goto-link `markdown:reference-goto-link view s d)))

;; md4c reads a wiki link only with wiki-links in markdown:dialect, and
;; markdown-mode's command works without, so the link is found on the
;; line, as markdown-regex-wiki-link finds it.
(define (%wiki-at doc p)
  (let* ([l (%bol doc p)] [line (%line doc p)] [n (string-length line)] [k (fx- p l)])
    (let loop ([i 0])
      (let ([open (%find-string line "[[" i)])
        (and open
             (let* ([first-end (let scan ([j (fx+ open 2)])
                                 (if (and (fx< j n) (not (memv (string-ref line j) `(#\] #\|)))) (scan (fx+ j 1)) j))]
                    [bar? (and (fx< first-end n) (char=? (string-ref line first-end) #\|))]
                    [second-end (if bar?
                                    (let scan ([j (fx+ first-end 1)]) (if (and (fx< j n) (not (char=? (string-ref line j) #\]))) (scan (fx+ j 1)) j))
                                    first-end)]
                    [ok? (and (fx> first-end (fx+ open 2)) (or (not bar?) (fx> second-end (fx+ first-end 1)))
                              (fx< (fx+ second-end 1) n) (char=? (string-ref line second-end) #\])
                              (char=? (string-ref line (fx+ second-end 1)) #\])
                              (or (fx= open 0) (not (char=? (string-ref line (fx- open 1)) #\\))))])
               (cond
                 [(and ok? (fx<= open k (fx+ second-end 2)))
                  (vector (fx+ l open) (fx+ l first-end) (and bar? (fx+ l first-end 1)) (fx+ l second-end 2))]
                 [else (loop (fx+ open 2))])))))))

(commands:define-command (insert-wiki-link)
  "Wraps the region or the word at each cursor in [[ ]], removes the brackets of the wiki link there, or inserts empty brackets."
  (%edit-at-cursors `markdown:insert-wiki-link
    (lambda (s b p mark)
      (let ([doc (buffers:document b)] [region (%region-of p mark)])
        (cond
          [region
           (let-values ([(edits moved) (%wrap-region-plan (views:command-view `markdown:insert-wiki-link) region "[[" "]]" values p)])
             (values edits (fx+ p moved) #f))]
          [(%wiki-at doc p)
           => (lambda (w)
                (let ([start (vector-ref w 0)] [first-end (vector-ref w 1)] [second (vector-ref w 2)] [end (vector-ref w 3)])
                  (if (or (not second) (buffers:with-buffer b (wiki-link-alias-first)))
                      (%unwrap-plan (vector `wiki start end (fx+ start 2) first-end) p #f)
                      (%unwrap-plan (vector `wiki start end second (fx- end 2)) p #f))))]
          [(%word-at b p) => (lambda (w) (%wrap-plan doc (car w) (cdr w) "[[" "]]" p))]
          [else (values (cons (%edit p p "[[]]") `()) (fx+ p 2) #f)])))))

(define (%previous-number doc from indent)
  (let loop ([l (%bol doc from)])
    (and l
         (let* ([line (%line doc l)] [n (string-length line)] [k (string-length indent)])
           (if (and (fx>= n k) (string=? (substring line 0 k) indent)
                    (fx< k n) (char-numeric? (string-ref line k)))
               (let* ([digits-end (let d ([i k]) (if (and (fx< i n) (char-numeric? (string-ref line i))) (d (fx+ i 1)) i))])
                 (if (and (fx< digits-end n) (memv (string-ref line digits-end) `(#\. #\))))
                     (cons (substring line k digits-end)
                           (substring line digits-end
                             (let sp ([i (fx+ digits-end 1)]) (if (and (fx< i n) (memv (string-ref line i) `(#\space #\tab))) (sp (fx+ i 1)) i))))
                     (loop (%previous-bol doc l))))
               (loop (%previous-bol doc l)))))))

(define (%parent-bounds s b bounds)
  (let ([parent (%item-by-index s (%item-parent (%bounds-item bounds)))])
    (and parent (%item-marker-start parent) (%bounds-of b parent))))

(define (%list-item-plan arg)
  (lambda (s b p mark)
    (let ([plan (and (eqv? arg 1) (%outdent-empty-plan s b p))])
      (if plan
          (values (car plan) (cdr plan) #f)
          ((%new-item-plan arg) s b p mark)))))

(define (%new-item-plan arg)
  (lambda (s b p mark)
    (let* ([doc (buffers:document b)]
           [found-above (let loop ([l (%bol doc p)])
                          (let ([bounds (%bounds-at s b l)])
                            (cond
                              [bounds bounds]
                              [(and (%blank-line? doc l) (%previous-bol doc l)) => loop]
                              [else #f])))]
           [found (or found-above
                      (let loop ([l (%bol doc p)])
                        (and (%blank-line? doc l)
                             (let ([next (%next-bol doc l)])
                               (and next (or (%bounds-at s b next) (loop next)))))))]
           [at-marker? (and found-above
                            (let ([back (%skip-blanks-back doc p (%bol doc p))])
                              (and (fx= back (%bol doc p)) (%item-at s b back)
                                   (let ([i (%item-at s b back)]) (fx= (%item-start i) (%bol doc p))))))]
           [blank? (%blank-line? doc p)])
      (let-values ([(insert-at break)
                    (cond
                      [(not found) (values p (if blank? "" "\n"))]
                      [found-above
                       (cond
                         [at-marker? (values (%bol doc p) `above)]
                         [blank? (values p "")]
                         [else (values p "\n")])]
                      [else (values p (if blank? "" "\n"))])])
        (let* ([new (if (not found)
                        (buffers:with-buffer b (unordered-list-item-prefix))
                        (%new-item-text s b found arg (if (eq? break `above) (%bol doc p) p) break))]
               [text (if (eq? break `above) (string-append new "\n") (string-append break new))]
               [point (if (eq? break `above)
                          (fx+ insert-at (string-length new))
                          (fx+ insert-at (string-length text)))])
          (values (cons (%edit insert-at insert-at text) `()) point #f))))))

;; A list item in a quote is written after the quote's > marks: a line
;; without them would end the quote, as CommonMark reads it.
(define (%quote-part doc i)
  (let* ([m (%item-marker-start i)] [l (%bol doc m)]
         [last (let loop ([q l] [found #f]) (if (fx< q m) (loop (fx+ q 1) (if (eqv? (%char doc q) #\>) q found)) found))])
    (if last
        (let ([e (if (%blank-char? (%char doc (fx+ last 1))) (fx+ last 2) (fx+ last 1))])
          (list->string (map (lambda (c) (if (char=? c #\>) c #\space)) (string->list (%string doc l e)))))
        "")))

(define (%delimiter marker) (if (memv #\) (string->list marker)) ")" "."))

(define (%new-item-text s b bounds arg at break)
  (let* ([doc (buffers:document b)] [width (buffers:with-buffer b (list-indent-width))]
         [quote-part (%quote-part doc (%bounds-item bounds))]
         [cur-indent (fx- (%bounds-indent bounds) (string-length quote-part))]
         [marker (string-append (%bounds-marker bounds)
                   (let ([box (%bounds-checkbox bounds)])
                     (if box (list->string (map (lambda (c) (if (memv c `(#\x #\X)) #\space c)) (string->list box))) "")))]
         [indent (cond [(eqv? arg 4) (fxmax (fx- cur-indent width) 0)] [(eqv? arg 16) (fx+ cur-indent width)] [else cur-indent])]
         [marker (if (eqv? arg 4)
                     (let ([parent (%parent-bounds s b bounds)]) (if parent (%bounds-marker parent) marker))
                     marker)]
         [new-indent (string-append quote-part (make-string indent #\space))])
    (if (%ordered-marker? marker)
        (if (eqv? arg 16)
            (string-append new-indent "1" (%delimiter marker) " ")
            (let* ([previous (%previous-number doc (if (eq? break `above) (or (%previous-bol doc at) at) at) new-indent)]
                   [old (and previous (car previous))] [old-spacing (and previous (cdr previous))]
                   [new (if (and old (buffers:with-buffer b (ordered-list-enumeration)))
                            (number->string (+ 1 (string->number old)))
                            "1")]
                   [adjust (and old (fx- (string-length old) (string-length new)))]
                   [spacing (if (and old (not (memv #\tab (string->list old-spacing))) (fx< adjust 0)
                                     (fx> adjust (fx- 1 (string-length old-spacing))))
                                (substring old-spacing 0 (fx+ (string-length old-spacing) adjust))
                                (or old-spacing (string-append (%delimiter marker) " ")))])
              (string-append new-indent new
                (if (exists (lambda (c) (memv c `(#\space #\tab))) (string->list spacing)) spacing (string-append spacing " ")))))
        (string-append new-indent marker))))

(commands:define-command (insert-list-item [n (commands:prefix-number)])
  "Inserts a list item after the one at each cursor, like it; with N of 4, as C-u gives, one level out, and of 16, as C-u C-u gives, one level in; outside a list, starts one."
  (unless (and (integer? n) (exact? n))
    (assertion-violation `markdown:insert-list-item "not an exact integer" n))
  (%list-command `markdown:insert-list-item view s (%edit-at-cursors `markdown:insert-list-item (%list-item-plan n))))

;; markdown-mode renumbers every list of the buffer, and in a list every
;; line shaped as an item, code and HTML included; only the list at point
;; is, and a line whose start lies in code or HTML is literal text, so no
;; other text changes.
(define (%renumber-plan s b p)
  (let* ([doc (buffers:document b)]
         [literal (append (vector->list (%structure-codes s)) (vector->list (%structure-html s))
                          (map (lambda (x) (cons (%span-start x) (%span-end x)))
                               (filter (lambda (x) (eq? (%span-kind x) `code)) (vector->list (%structure-spans s)))))]
         [in-literal? (lambda (l)
                        (let ([q (%skip-blanks doc l)])
                          (exists (lambda (r) (and (fx<= (car r) q) (fx< q (cdr r)))) literal)))]
         [markers (let ([t (make-eqv-hashtable)])
                    (vector-for-each (lambda (i) (let ([m (%item-marker-start i)]) (when m (hashtable-set! t m #t))))
                                     (%structure-items s))
                    t)]
         [top (let up ([i (%item-at s b p)]) (and i (let ([parent (%item-by-index s (%item-parent i))]) (if parent (up parent) i))))]
         [l (and top (vector-ref (%structure-lists s) (%item-list top)))])
    (unless l (error `markdown:cleanup-list-numbers "Point is not in a list"))
    (let ([end (%list-end l)] [edits `()])
      ;; markdown-mode's pattern lets - stand in the indentation, for an
      ;; item that starts inside a bullet item on its line; a - anywhere
      ;; else, as in -12., is text, so a - counts only where the parse
      ;; starts an item at the number.
      (define (numbered l line)
        (let* ([n (string-length line)]
               [pfx-end (let loop ([i 0]) (if (and (fx< i n) (memv (string-ref line i) `(#\space #\-))) (loop (fx+ i 1)) i))]
               [digits-end (let loop ([i pfx-end]) (if (and (fx< i n) (char-numeric? (string-ref line i))) (loop (fx+ i 1)) i))])
          (and (fx> digits-end pfx-end) (fx< (fx+ digits-end 1) n) (memv (string-ref line digits-end) `(#\. #\)))
               (char=? (string-ref line (fx+ digits-end 1)) #\space)
               (or (not (memv #\- (string->list (substring line 0 pfx-end)))) (hashtable-contains? markers (fx+ l pfx-end)))
               (cons (substring line 0 pfx-end) digits-end))))
      (define (level line-start pfx prev-item)
        (let loop ([l line-start] [idx 0] [sep #f])
          (if (or (not l) (fx> l end))
              (values l sep)
              (let* ([line (%line doc l)] [item (and (not (in-literal? l)) (numbered l line))])
                (cond
                  [item
                   (let ([cpfx (car item)] [cur (substring line 0 (cdr item))])
                     (cond
                       [(or (fx= (string-length cpfx) (string-length pfx)) (fx= (string-length cur) (string-length prev-item)))
                        (let ([idx (fx+ idx 1)])
                          (set! edits (cons (%edit l (fx+ l (cdr item) 2)
                                              (string-append pfx (if (buffers:with-buffer b (ordered-list-enumeration)) (number->string idx) "1")
                                                             (string (string-ref line (cdr item))) " "))
                                            edits))
                          (loop (%next-bol doc l) idx #f))]
                       [(fx< (string-length pfx) (string-length cpfx))
                        (let-values ([(next inner-sep) (level l cpfx cur)])
                          (loop next idx inner-sep))]
                       [else (values l sep)]))]
                  [(not (%blank-string? line))
                   (let* ([cpfx (substring line 0 (let skip ([i 0]) (if (and (fx< i (string-length line)) (memv (string-ref line i) `(#\space #\-))) (skip (fx+ i 1)) i)))])
                     (cond
                       [(string=? cpfx pfx) (loop (%next-bol doc l) (if sep 0 idx) sep)]
                       [(string<? cpfx pfx) (values l sep)]
                       [else (loop (%next-bol doc l) idx sep)]))]
                  [else (loop (%next-bol doc l) idx #t)])))))
      (let ([first (%list-start l)])
        (level first (make-string (fx- (%indentation-end doc first) first) #\space) ""))
      (values edits (%post edits p) #f))))

(commands:define-command (cleanup-list-numbers)
  "Renumbers the ordered list at point, every level of it, touching no other text."
  (%edit-at-point `markdown:cleanup-list-numbers (lambda (s b p mark) (%renumber-plan s b p))))

(define (%digits-end doc m) (let loop ([q m]) (if (and (%char doc q) (char-numeric? (%char doc q))) (loop (fx+ q 1)) q)))

(define (%ordered-item? doc i) (let ([c (%char doc (%item-marker-start i))]) (and c (char-numeric? c))))

(define %list-items (make-weak-eq-hashtable))

;; Built once per parse, since a list command asks for the items of many
;; lists and a filter of all items for each would be quadratic.
(define (%items-of-list s l)
  (let ([table (let ([data (%structure-data s)])
                 (or (eq-hashtable-ref %list-items data #f)
                     (let ([table (make-eqv-hashtable)])
                       (for-each (lambda (i) (hashtable-update! table (%item-list i) (lambda (acc) (cons i acc)) `()))
                                 (reverse (%items-list s)))
                       (eq-hashtable-set! %list-items data table)
                       table)))])
    (hashtable-ref table l `())))

(define (%top-item s i) (let up ([i i]) (let ([parent (%item-by-index s (%item-parent i))]) (if parent (up parent) i))))

;; A marker that widens or narrows would leave its item's lines outside
;; the item's content column, so they move with it, as Org's
;; org-list-struct-fix-ind moves them.
(define (%follow-marker-plan b i delta)
  (let* ([doc (buffers:document b)] [m (%item-marker-start i)] [me (%item-marker-end i)]
         [after (%skip-blanks doc me)]
         [content (indentation:column b (if (or (fx= after (%eol doc after)) (fx> (fx- after me) 4)) (fx+ me 1) after))]
         [quotes (fold-left (lambda (k c) (if (char=? c #\>) (fx+ k 1) k)) 0 (string->list (%string doc (%bol doc m) m)))])
    (if (fx= delta 0)
        `()
        (let loop ([l (%next-bol doc m)] [edits `()])
          (if (and l (fx< l (%item-end i)))
              (loop (%next-bol doc l)
                    (let* ([base (let skip ([q l] [k quotes])
                                   (cond
                                     [(fx= k 0) q]
                                     [(%blank-char? (%char doc q)) (skip (fx+ q 1) k)]
                                     [(eqv? (%char doc q) #\>) (skip (fx+ q 1) (fx- k 1))]
                                     [else q]))]
                           [text (%skip-spaces doc base)])
                      (cond
                        [(or (%blank-line? doc l) (fx< (indentation:column b text) content)) edits]
                        [(fx> delta 0) (cons (%edit base base (make-string delta #\space)) edits)]
                        [else (cons (%edit base (fx+ base (fxmin (fx- delta) (fx- text base))) "") edits)])))
              edits)))))

;; Org renumbers a list from its first item's counter; the first number
;; is the one the list had before the command, as markdown-ts-mode's
;; markdown-ts-renumber-list keeps it, since CommonMark draws a list from
;; it. A list the command made, such as a demoted item's, starts at 1, as
;; Org starts it. A first number written with leading zeros keeps its
;; width, so 007. is not rewritten.
(define (%renumber-list-plan s b l first)
  (let ([doc (buffers:document b)] [items (%items-of-list s l)])
    (if (or (null? items) (not (%ordered-item? doc (car items))))
        `()
        (let* ([m0 (%item-marker-start (car items))] [digits0 (%string doc m0 (%digits-end doc m0))]
               [width (if (and (fx> (string-length digits0) 1) (char=? (string-ref digits0 0) #\0)) (string-length digits0) 0)])
          (let loop ([items items] [n first] [edits `()])
            (if (null? items)
                edits
                (let* ([i (car items)] [m (%item-marker-start i)] [e (%digits-end doc m)] [old (%string doc m e)]
                       [new (let ([digits (number->string n)])
                              (if (fx< (string-length digits) width)
                                  (string-append (make-string (fx- width (string-length digits)) #\0) digits)
                                  digits))])
                  (loop (cdr items) (+ n 1)
                        (if (or (string=? old new) (fx= m e))
                            edits
                            (append (cons (%edit m e new) (%follow-marker-plan b i (fx- (string-length new) (string-length old))))
                                    edits))))))))))

(define (%list-first-number doc s l)
  (let ([first (car (%items-of-list s l))])
    (and (%ordered-item? doc first)
         (let ([m (%item-marker-start first)]) (string->number (%string doc m (%digits-end doc m)))))))

;; The parse after a command no longer shows the list an item left or the
;; number a list started at, so both are marked from the parse before it,
;; at the items whose lists the command changes and at every list's first
;; item, which a kill or a move may take away.
(define (%list-marks s b p)
  (let ([i (%item-at s b p)] [doc (buffers:document b)])
    (if (and i (%item-marker-start i)
             (let* ([top (%top-item s i)] [l (vector-ref (%structure-lists s) (%item-list top))])
               (exists (lambda (j) (and (fx<= (%list-start l) (%item-start j)) (fx<= (%item-start j) (%list-end l)) (%ordered-item? doc j)))
                       (%items-list s))))
        (let* ([top (%top-item s i)] [l (vector-ref (%structure-lists s) (%item-list top))]
               [mark (lambda (j place?) (vector (buffers:anchor b (%item-start j)) (%list-first-number doc s (%item-list j)) place?))]
               [beside (filter values `(,(%sibling-item s b p #f) ,(%sibling-item s b p #t)))])
          (append
            (map (lambda (j) (mark j #t)) (cons i (map (lambda (q) (%item-at s b q)) beside)))
            (fold-left (lambda (acc j)
                         (if (and (fx<= (%list-start l) (%item-start j)) (fx<= (%item-start j) (%list-end l))
                                  (eq? j (car (%items-of-list s (%item-list j)))))
                             (cons (mark j #f) acc)
                             acc))
                       `() (%items-list s))))
        `())))

(define (%cursor-marks s view)
  (let ([b (views:buffer view)])
    (if (buffers:with-buffer b (and (renumber-lists) (ordered-list-enumeration)))
        (apply append (map (lambda (c) (%list-marks s b (views:cursor-point c))) (views:cursors view)))
        `())))

;; Renumbering reads the parse of the text the command left, so it waits
;; for it once; a buffer whose parse does not come is left as the command
;; left it, since a raise here would take back the command's own edits.
(define (%renumber-after! view marks)
  (let ([b (views:buffer view)])
    (when (and (pair? marks) (buffers:with-buffer b (and (renumber-lists) (ordered-list-enumeration))))
      (let ([marks (append marks (map (lambda (c) (vector (buffers:anchor b (views:cursor-point c)) #f #t)) (views:cursors view)))]
            [s (%structure b)])
        (when s
          (let* ([list-at (lambda (mark)
                            (let ([i (%item-at s b (buffers:anchor-position (vector-ref mark 0)))])
                              (and i (%item-marker-start i) (%item-list i))))]
                 [lists (fold-left (lambda (acc mark)
                                     (let ([l (and (vector-ref mark 2) (not (buffers:anchor-deleted? (vector-ref mark 0))) (list-at mark))])
                                       (if (and l (not (memv l acc))) (cons l acc) acc)))
                                   `() marks)]
                 [firsts (let ([table (make-eqv-hashtable)])
                           (for-each (lambda (mark)
                                       (when (vector-ref mark 1)
                                         (hashtable-set! table (buffers:anchor-position (vector-ref mark 0)) (vector-ref mark 1))))
                                     marks)
                           table)]
                 [first-of (lambda (l)
                             (or (exists (lambda (item) (hashtable-ref firsts (%item-start item) #f)) (%items-of-list s l))
                                 1))]
                 [edits (apply append (map (lambda (l) (%renumber-list-plan s b l (first-of l))) lists))])
            (unless (null? edits)
              (let ([places (map (lambda (c) (vector c (views:cursor-point c) (views:cursor-mark c))) (views:cursors view))])
                (%apply! b edits)
                (for-each (lambda (place)
                            (let ([m (vector-ref place 2)])
                              (views:set-cursor! (vector-ref place 0) (%post edits (vector-ref place 1)) (and m (%post edits m)))))
                          places)))))))))


(define (%indent-positions s b p)
  (let ([above (%previous-bol (buffers:document b) p)])
    (%shifted-indent-positions s b p (if above (%indentation b above) 0) 0)))

;; A region's lines are planned from one parse, so the line above may sit
;; SHIFT columns from where the parse saw it.
(define (%shifted-indent-positions s b p previous shift)
  (let* ([doc (buffers:document b)] [tab-width (buffers:with-buffer b (views:tab-width))]
         [above (%previous-bol doc p)]
         [above-item (and above (let ([i (%item-at s b above)]) (and i (fx= (%item-start i) above) i)))]
         [levels (%list-levels s b p)])
    (append
      (cons previous `())
      (if above-item (cons (fx+ shift (indentation:column b (%skip-blanks doc (%item-marker-end above-item)))) `()) `())
      (cons (fx* 4 (fx+ 1 (length levels))) `())
      (cons (fx+ previous tab-width) `())
      (if (fx> previous tab-width) (cons (fx- previous tab-width) `()) `())
      (reverse levels)
      (cons 0 `()))))

(define (%sorted-positions positions)
  (fold-right (lambda (x acc) (if (and (pair? acc) (fx= x (car acc))) acc (cons x acc))) `() (list-sort fx< positions)))

(define (%line-to-plan b p column)
  (let* ([doc (buffers:document b)] [l (%bol doc p)] [e (%indentation-end doc l)])
    (if (fx= (indentation:column b e) column)
        `()
        (cons (%edit l e (indentation:blanks b 0 column)) `()))))

(define (%cycle-next s b p)
  (let* ([positions (%sorted-positions (%indent-positions s b p))] [tail (memv (%indentation b p) positions)])
    (if (and tail (pair? (cdr tail))) (cadr tail) 0)))

(define (%repeated?) (eq? (commands:last-command) (commands:this-command)))

;; markdown-mode keeps one status of each cycle for the session; a view's
;; folds are its own, so each view keeps its own.
(define %buffer-cycle-statuses (make-weak-eq-hashtable))

(define %subtree-cycle-statuses (make-weak-eq-hashtable))

(define (%cycle-buffer view)
  (case (if (%repeated?) (eq-hashtable-ref %buffer-cycle-statuses view `show-all) `show-all)
    [(overview)
     (folding:hide-sublevels 1)
     (eq-hashtable-set! %buffer-cycle-statuses view `contents)
     (ask:message "CONTENTS")]
    [(contents)
     (folding:show-all)
     (eq-hashtable-set! %buffer-cycle-statuses view `show-all)
     (ask:message "SHOW ALL")]
    [else
     (folding:hide-body)
     (eq-hashtable-set! %buffer-cycle-statuses view `overview)
     (ask:message "OVERVIEW")]))

;; One empty line alone after a heading leaves nothing to show or hide,
;; where markdown-mode's test finds it hidden and says CHILDREN at every
;; press; a longer gap, or blanks on the line, it folds as any text.
(define (%one-empty-line? doc from to)
  (and (fx= to (fx+ from 2)) (eqv? (%char doc from) #\newline) (eqv? (%char doc (fx+ from 1)) #\newline)))

;; The outline may come from another source than this plugin's, such as
;; a language server's, which need not list the heading; then the key
;; only moves to the heading. Each folding command waits for the outline
;; and keeps point where it found it, so point is put back on the heading
;; before each.
(define (%cycle-subtree view s b h)
  (let* ([doc (buffers:document b)] [kept (buffers:anchor b (%heading-line h))])
    (define (at-heading!) (views:set-point! view (buffers:anchor-position kept)))
    (at-heading!)
    (let ([visibility (if (%one-empty-line? doc (%eol doc (%heading-start h)) (%subtree-end s doc h))
                          `empty
                          (folding:subtree-visibility view (views:point view)))])
      (at-heading!)
      (cond
        [(not visibility) (eq-hashtable-delete! %subtree-cycle-statuses view)]
        [(eq? visibility `empty)
         (eq-hashtable-delete! %subtree-cycle-statuses view)
         (ask:message "EMPTY ENTRY")]
        [(eq? visibility `hidden)
         (folding:show-entry)
         (at-heading!)
         (folding:show-children 1)
         (eq-hashtable-set! %subtree-cycle-statuses view `children)
         (ask:message "CHILDREN")]
        [(and (%repeated?) (eq? (eq-hashtable-ref %subtree-cycle-statuses view #f) `children))
         (folding:show-subtree)
         (eq-hashtable-set! %subtree-cycle-statuses view `subtree)
         (ask:message "SUBTREE")]
        [else
         (folding:hide-subtree)
         (eq-hashtable-set! %subtree-cycle-statuses view `folded)
         (ask:message "FOLDED")]))))

(commands:define-command (cycle [prefix (commands:prefix-argument)])
  "With a prefix, cycles the buffer's headings as markdown:shifttab does; with one cursor on a heading, moves it to the heading's start and cycles the subtree: folded, its children's headings, everything. In a Markdown table in the text, moves to the next cell as markdown:table-forward-cell does; elsewhere indents the line at each cursor to the next of the columns markdown-mode offers there, wrapping to 0, a cursor on a heading moving to its start; with a region, indents its lines as markdown:indent-lines does; where editing:tab-always-indent is not #t, does what editing:indent-for-tab-command does."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:cycle "not a prefix argument" prefix))
  (let* ([view (views:command-view `markdown:cycle)] [b (views:buffer view)])
    (cond
      [prefix (%cycle-buffer view)]
      [(and (null? (cdr (views:cursors view)))
            (let ([s (%command-structure `markdown:cycle view)])
              (let ([h (%heading-at s (buffers:document b) (views:point view))]) (and h (cons s h)))))
       => (lambda (found) (%cycle-subtree view (car found) b (cdr found)))]
      [(%table-at-point? `markdown:cycle view #t) (table-forward-cell)]
      [(exists (lambda (c) (%region-of (views:cursor-point c) (views:cursor-mark c))) (views:cursors view))
       (%indent-lines `markdown:cycle #t)]
      [(not (eq? (buffers:with-buffer b (editing:tab-always-indent)) #t))
       (editing:indent-for-tab-command #f)]
      [else
       (%edit-at-cursors `markdown:cycle
         (lambda (s b p mark)
           (let* ([doc (buffers:document b)] [h (%heading-at s doc p)])
             (if h
                 (values `() (%heading-line h) #f)
                 (let* ([next (%cycle-next s b p)]
                        [goal (fxmax 0 (fx+ (indentation:column b p) (fx- next (%indentation b p))))]
                        [edits (%line-to-plan b p next)]
                        [text (fx- (%eol doc p) (%indentation-end doc p))])
                   (values edits (fx+ (%post edits (%bol doc p)) (fxmin goal (fx+ next text))) #f))))))])))

(define (%outdents? b c)
  (let ([doc (buffers:document b)] [p (views:cursor-point c)])
    (and (not (%region-of p (views:cursor-mark c))) (fx> (indentation:column b p) 0) (fx= p (%indentation-end doc p)))))

;; Read from the text alone, so a backspace elsewhere never waits for the
;; parse.
(define (%after-bare-markup? doc p)
  (let* ([line (%string doc (%bol doc p) p)] [n (string-length line)]
         [blanks (lambda (i) (let loop ([i i]) (if (and (fx< i n) (memv (string-ref line i) `(#\space #\tab))) (loop (fx+ i 1)) i)))]
         [m (blanks 0)]
         [me (cond
               [(and (fx< m n) (memv (string-ref line m) `(#\- #\+ #\*))) (fx+ m 1)]
               [else (let ([d (let loop ([i m]) (if (and (fx< i n) (char-numeric? (string-ref line i))) (loop (fx+ i 1)) i))])
                       (and (fx> d m) (fx< d n) (memv (string-ref line d) `(#\. #\))) (fx+ d 1)))])]
         [after (and me (blanks me))])
    (and after (fx> after me)
         (or (fx= after n)
             (and (fx<= (fx+ after 3) n) (char=? (string-ref line after) #\[) (memv (string-ref line (fx+ after 1)) `(#\space #\x #\X))
                  (char=? (string-ref line (fx+ after 2)) #\]) (fx> (blanks (fx+ after 3)) (fx+ after 3)) (fx= (blanks (fx+ after 3)) n))))))

;; CodeMirror's deleteMarkupBackward and Markdown All in One's backspace:
;; a box goes first, then a nested item's level, then the marker, which
;; becomes blanks so that the line stays in the item before it.
(define (%delete-markup-plan s b p)
  (let* ([doc (buffers:document b)] [bounds (%bounds-at s b p)] [i (and bounds (%bounds-item bounds))])
    (and i (%item-marker-start i) (fx= (%bol doc (%item-marker-start i)) (%bol doc p)) (fx<= (%item-marker-end i) p)
         (cond
           [(and (%item-box i) (fx<= (fx+ (%item-box i) 3) p))
            (cons (cons (%edit (%item-box i) p "") `()) (%item-box i))]
           [(%parent-bounds s b bounds)
            (let ([edits (%shift-item-edits b bounds -1)]) (cons edits (%post edits p)))]
           [else
            (let ([m (%item-marker-start i)])
              (cons (cons (%edit m p (make-string (fx- p m) #\space)) `()) p))]))))

;; N code points of what VIEW shows back from P, or forward for a negative
;; N, where what is drawn in markup's place is one.
(define (%seen-code-points view p n)
  (let ([back? (> n 0)] [doc (buffers:document (views:buffer view))])
    (define (beside ranges p)
      (let ([r (if back?
                   (and (fx> p (%text-start doc)) (find (lambda (r) (fx= (cdr r) p)) (ranges view (fx- p 1) p)))
                   (and (fx< p (%text-end doc)) (find (lambda (r) (fx= (car r) p)) (ranges view p (fx+ p 1)))))])
        (and r (if back? (car r) (cdr r)))))
    (let loop ([p p] [k (abs n)])
      (cond
        [(= k 0) p]
        [(beside views:unseen-ranges p) => (lambda (q) (loop q k))]
        [(fx= p (if back? (%text-start doc) (%text-end doc))) p]
        [else (loop (or (beside views:hidden-ranges p) (if back? (fx- p 1) (fx+ p 1))) (- k 1))]))))

(define (%outdent-or-delete-plan view n markup?)
  (lambda (s b p mark)
    (let ([doc (buffers:document b)])
      (cond
        [(and markup? (%after-bare-markup? doc p) (%delete-markup-plan s b p))
         => (lambda (plan) (values (car plan) (cdr plan) #f))]
        [(and (= n 1) (%drawn-box-before view p)) => (lambda (box) (values `(,(%edit box (%skip-blanks doc p) "")) box #f))]
        [(and (fx> (indentation:column b p) 0) (fx= p (%indentation-end doc p)))
         (let* ([current (indentation:column b p)]
                [column (fold-left (lambda (m x) (if (fx< x current) (fxmax m x) m)) 0 (%indent-positions s b p))]
                [edits (%line-to-plan b p column)])
           (values edits (fx+ (%post edits (%bol doc p)) column) #f))]
        [else
         (let* ([q (fxmax (%text-start doc) (fxmin (%text-end doc) (%seen-code-points view p n)))]
                [seen (views:shown-ranges view (fxmin p q) (fxmax p q))])
           (values (map (lambda (r) (%edit (car r) (cdr r) "")) seen) (if (null? seen) p (fxmin p (caar seen))) #f))]))))

;; Where the drawn box of a task starts in the text, for a P after it with
;; nothing but blanks between, or #f. It stands for the marker too, which
;; DEL there leaves.
(define (%drawn-box-before view p)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [bol (%bol doc p)]
         [end (%skip-blanks-back doc p bol)]
         [boxes (if (and (fx> end bol) (eqv? (document:token doc (fx- end 1)) #\]))
                    (filter (lambda (s) (and (fx= (cadr s) end) (pair? (caddr s)) (%box-datum? (cdar (caddr s)))))
                            (buffers:spans (buffers:layer b views:markup) (fx- end 1) end))
                    `())])
    (and (pair? boxes) (member (cons (caar boxes) end) (views:hidden-ranges view (fx- end 1) end)) (fx- end 3))))

(define (%box-datum? datum) (and (pair? datum) (eq? (car datum) `markdown:%box)))

;; Only a cursor at the end of a line's indentation, or after a task's box
;; or bare list markup, needs the parse, so a backspace elsewhere never
;; waits for the job.
(commands:define-command (outdent-or-delete [n (commands:prefix-number)])
  "After a task's box a view draws, removes the box with the blanks after it, leaving a list item; at each cursor at the end of a line's non-empty indentation, moves the line to the largest column markdown-mode offers below it; while markdown:delete-markup-backward is on, removes bare list markup before a cursor as it says; elsewhere deletes N code points backward, or -N forward for a negative N, without editing:delete-backward-char's other rules; with no cursor at such a place or with a region, does what editing:delete-backward-char does."
  (unless (and (integer? n) (exact? n))
    (assertion-violation `markdown:outdent-or-delete "not an exact integer" n))
  (let* ([view (views:command-view `markdown:outdent-or-delete)] [b (views:buffer view)] [cs (views:cursors view)]
         [markup? (buffers:with-buffer b (delete-markup-backward))])
    (if (and (exists (lambda (c)
                       (or (%outdents? b c)
                           (and (= n 1) (%drawn-box-before view (views:cursor-point c)))
                           (and markup? (not (%region-of (views:cursor-point c) (views:cursor-mark c)))
                                (%after-bare-markup? (buffers:document b) (views:cursor-point c)))))
                     cs)
             (not (exists (lambda (c) (%region-of (views:cursor-point c) (views:cursor-mark c))) cs)))
        (%list-command `markdown:outdent-or-delete view s
          (%edit-at-cursors `markdown:outdent-or-delete (%outdent-or-delete-plan view n markup?)))
        (editing:delete-backward-char n))))

(define (%shift-region-plan forward?)
  (lambda (s b p mark)
    (let ([region (%region-of p mark)])
      (if (not region)
          (values #f p mark)
          (let* ([doc (buffers:document b)]
                 [positions (%sorted-positions (%indent-positions s b p))]
                 [lines-from (lambda (first)
                               (let loop ([l first] [acc `()])
                                 (if (and l (fx< l (cdr region))) (loop (%next-bol doc l) (cons l acc)) (reverse acc))))]
                 [leftmost (fold-left (lambda (m l) (if (%blank-line? doc l) m (fxmin m (%indentation b l))))
                                      1000 (lines-from (%bol doc (car region))))]
                 [lines (lines-from (if (fx= (car region) (%bol doc (car region))) (car region) (%next-bol doc (car region))))]
                 [next (if forward?
                           (let ([tail (memv leftmost positions)]) (if (and tail (pair? (cdr tail))) (cadr tail) 0))
                           (fold-left (lambda (m x) (if (fx< x leftmost) (fxmax m x) m)) 0 positions))]
                 [delta (fx- next leftmost)]
                 [edits (fold-left (lambda (acc l)
                                     (cond
                                       [(not (%blank-line? doc l))
                                        (append (%line-to-plan b l (fxmax 0 (fx+ (%indentation b l) delta))) acc)]
                                       [(fx< l (%eol doc l)) (cons (%edit l (%eol doc l) "") acc)]
                                       [else acc]))
                                   `() lines)])
            (values edits (%post edits p) (%post edits mark)))))))

(commands:define-command (indent-region)
  "Moves the lines that start in the region at each cursor right together, to the next column markdown-mode offers, keeping the region."
  (%edit-at-cursors `markdown:indent-region (%shift-region-plan #t))
  (editing:keep-marks! (views:command-view `markdown:indent-region)))

(commands:define-command (outdent-region)
  "Moves the lines that start in the region at each cursor left together, to the column markdown-mode offers before, keeping the region."
  (%edit-at-cursors `markdown:outdent-region (%shift-region-plan #f))
  (editing:keep-marks! (views:command-view `markdown:outdent-region)))

;; As markdown--indent-region, a region starting at a line's start leaves
;; that line.
(define (%indent-lines who cycle?)
  (%edit-at-cursors who
    (lambda (s b p mark)
      (let ([region (%region-of p mark)])
        (if (not region)
            (values #f p mark)
            (let* ([doc (buffers:document b)] [start (car region)] [end (cdr region)]
                   [first (if (fx= start (%bol doc start)) (%next-bol doc start) (%bol doc start))])
              (let loop ([l first] [above (and first (let ([a (%previous-bol doc first)]) (if a (%indentation b a) 0)))]
                         [shift 0] [edits `()])
                (if (or (not l) (fx>= l end))
                    (values edits (%post edits p) #f)
                    (let ([current (%indentation b l)])
                      (if (or (%code-at s l) (fx= l (%eol doc l)))
                          (loop (%next-bol doc l) current 0 edits)
                          (let ([column (if cycle?
                                            (let* ([positions (%sorted-positions (%shifted-indent-positions s b l above shift))]
                                                   [tail (memv current positions)])
                                              (if (and tail (pair? (cdr tail))) (cadr tail) 0))
                                            above)])
                            (loop (%next-bol doc l) column (fx- column current)
                                  (append (%line-to-plan b l column) edits)))))))))))))

(commands:define-command (indent-lines)
  "Indents each line of the region at each cursor to the indentation of the line above it, leaving code blocks and empty lines, as C-M-\\ does in Markdown."
  (%indent-lines `markdown:indent-lines #f))

(define (%indenter b start)
  (let ([above (%previous-bol (buffers:document b) start)]) (if above (%indentation b above) 0)))

(define (%same-list? s x y)
  (let top ([i x])
    (let ([parent (%item-by-index s (%item-parent i))])
      (if parent (top parent)
          (let top2 ([j y])
            (let ([parent (%item-by-index s (%item-parent j))]) (if parent (top2 parent) (eqv? (%item-list i) (%item-list j)))))))))

(define (%items-list s) (filter %item-marker-start (vector->list (%structure-items s))))

(define (%outline-target who choose message)
  (let ([view (views:command-view who)])
    (let* ([b (views:buffer view)] [s (%command-structure who view)])
      (editing:move-cursors! who view 1
        (lambda (c doc lo hi)
          (let ([target (choose s b doc (views:cursor-point c))])
            (values (or target (views:cursor-point c)) #f)))
        message))))

(define (%next-heading s doc p)
  (let ([l (%bol doc p)]) (find (lambda (h) (fx> (%heading-line h) l)) (%headings s))))

(define (%previous-heading s doc p)
  (let ([before (filter (lambda (h) (fx< (%heading-line h) (%bol doc p))) (%headings s))])
    (and (pair? before) (car (last-pair before)))))

(define (%current-heading s doc p)
  (or (%heading-at s doc p) (%previous-heading s doc p)))

(commands:define-command (outline-next)
  "Moves each cursor to the next item of its list, or outside a list to the next heading."
  (%outline-target `markdown:outline-next
    (lambda (s b doc p)
      (let ([i (%item-at s b p)])
        (or (and i (let ([next (find (lambda (j) (and (fx> (%item-start j) (%item-start i)) (%same-list? s i j))) (%items-list s))])
                     (and next (%item-start next))))
            (let ([h (%next-heading s doc p)]) (if h (%heading-target h) (%text-end doc))))))
    "End of buffer"))

(commands:define-command (outline-previous)
  "Moves each cursor to the previous item of its list, or outside a list to the previous heading."
  (%outline-target `markdown:outline-previous
    (lambda (s b doc p)
      (let ([i (%item-at s b p)])
        (or (and i (let ([before (filter (lambda (j) (and (fx< (%item-start j) p) (%same-list? s i j))) (%items-list s))])
                     (and (pair? before) (%item-start (car (last-pair before))))))
            (let ([h (%previous-heading s doc p)]) (if h (%heading-target h) (%text-start doc))))))
    "Beginning of buffer"))

(define (%sibling-heading s doc p forward?)
  (let ([h (%current-heading s doc p)])
    (unless h (error `markdown:outline "Before first heading"))
    (let loop ([hs (if forward?
                       (filter (lambda (x) (fx> (%heading-line x) (%heading-line h))) (%headings s))
                       (reverse (filter (lambda (x) (fx< (%heading-line x) (%heading-line h))) (%headings s))))])
      (cond
        [(null? hs) #f]
        [(fx= (%heading-level (car hs)) (%heading-level h)) (%heading-target (car hs))]
        [(fx< (%heading-level (car hs)) (%heading-level h)) #f]
        [else (loop (cdr hs))]))))

(define (%sibling-item s b p forward?)
  (let ([i (%item-at s b p)])
    (and i
         (let ([siblings (filter (lambda (j) (and (eqv? (%item-list j) (%item-list i)) (not (eq? j i))))
                                 (%items-list s))])
           (if forward?
               (let ([next (find (lambda (j) (fx> (%item-start j) (%item-start i))) siblings)]) (and next (%item-start next)))
               (let ([before (filter (lambda (j) (fx< (%item-start j) (%item-start i))) siblings)])
                 (and (pair? before) (%item-start (car (last-pair before))))))))))

(commands:define-command (outline-next-same-level)
  "Moves each cursor to the next item at its item's level, or outside a list to the next heading of its heading's level."
  (%outline-target `markdown:outline-next-same-level
    (lambda (s b doc p) (if (%item-at s b p) (%sibling-item s b p #t) (%sibling-heading s doc p #t)))
    "No following same-level heading"))

(commands:define-command (outline-previous-same-level)
  "Moves each cursor to the previous item at its item's level, or outside a list to the previous heading of its heading's level."
  (%outline-target `markdown:outline-previous-same-level
    (lambda (s b doc p) (if (%item-at s b p) (%sibling-item s b p #f) (%sibling-heading s doc p #f)))
    "No previous same-level heading"))

(commands:define-command (outline-up)
  "Moves each cursor to the item holding its item, or outside a list to the heading above its heading, or from a section's text to its heading."
  (%outline-target `markdown:outline-up
    (lambda (s b doc p)
      (let* ([i (%item-at s b p)] [parent (and i (%item-by-index s (%item-parent i)))])
        (if parent
            (%item-start parent)
            (let ([h (%current-heading s doc p)])
              (and h
                   (let ([up (find (lambda (x) (fx< (%heading-level x) (%heading-level h)))
                                   (reverse (filter (lambda (x) (fx< (%heading-line x) (%heading-line h))) (%headings s))))])
                     (cond
                       [up (%heading-target up)]
                       [(%heading-at s doc p) #f]
                       [else (%heading-target h)])))))))
    "Already at top level of the outline"))

(define (%subtree-end s doc h)
  (let ([next (find (lambda (x) (and (fx> (%heading-line x) (%heading-line h)) (fx<= (%heading-level x) (%heading-level h))))
                    (%headings s))])
    (if next (%heading-line next) (%text-end doc))))

(define (%end-of-subtree s doc p)
  (let ([h (%current-heading s doc p)])
    (if h
        (let* ([end (%subtree-end s doc h)] [end (if (eqv? (%char doc (fx- end 1)) #\newline) (fx- end 1) end)])
          (if (eqv? (%char doc (fx- end 1)) #\newline) (fx- end 1) end))
        (%text-end doc))))

(commands:define-command (mark-subtree)
  "Puts point at the start of the heading at or before point and the mark at the end of its subtree."
  (let* ([view (views:command-view `markdown:mark-subtree)] [b (views:buffer view)]
         [s (%command-structure `markdown:mark-subtree view)] [doc (buffers:document b)] [p (views:point view)]
         [h (%current-heading s doc p)])
    (unless h (error `markdown:mark-subtree "Before first heading"))
    (views:set-cursor! (car (views:cursors view)) (%heading-line h) (%end-of-subtree s doc (%heading-line h)))))

(define (%promote-subtree! b s h delta)
  (let ([subtree (let loop ([hs (filter (lambda (x) (fx> (%heading-line x) (%heading-line h))) (%headings s))] [acc (cons h `())])
                   (if (or (null? hs) (%heading-setext? (car hs)) (fx<= (%heading-level (car hs)) (%heading-level h)))
                       acc
                       (loop (cdr hs) (cons (car hs) acc))))])
    (for-each
      (lambda (x)
        (let* ([doc (buffers:document b)] [level (fx+ (%heading-level x) delta)] [a (%heading-line x)] [z (%eol doc a)])
          (cond
            [(fx= level 0) (buffers:replace! b a z (%atx-text doc x))]
            [(fx<= level 6)
             (buffers:replace! b a z (string-append (%blank-before doc a) (%atx-line doc x level b) (%blank-after doc z)))])))
      subtree)))

(define (%promote who delta)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [c (car (views:cursors view))] [p (views:cursor-point c)]
         [h (%heading-at s doc p)])
    (cond
      [(and h (not (%heading-setext? h)))
       (let* ([a (%bol doc p)] [z (%eol doc p)]
              [level (fx+ (%heading-level h) delta)] [text (%atx-text doc h)])
         (%promote-subtree! b s h delta)
         (views:set-cursor! c
           (cond
             [(fx= level 0) (if (fx= p z) (fx+ a (string-length text)) a)]
             [(fx<= level 6) a]
             [else p])
           #f))]
      [h
       (let* ([level (fx+ (%heading-level h) delta)]
              [level (if (fx= level 0) 6 level)]
              [text (%compressed (%line doc (%heading-line h)))]
              [a (%heading-line h)] [z (%eol doc (%heading-end h))]
              [before (%blank-before doc a)] [after (%blank-after doc z)]
              [heading (if (fx<= level 2)
                           (string-append text "\n" (make-string (string-width text) (if (fx= level 2) #\- #\=)))
                           (string-append (make-string level #\#) " " text))])
         (buffers:replace! b a z (string-append before heading after))
         (views:set-cursor! c (fx+ a (string-length before) (string-length (if (fx<= level 2) text heading))) #f))]
      [(%rule-at s doc p)
       (let* ([strings (buffers:with-buffer b (hr-strings))] [strings (if (fx< delta 0) (reverse strings) strings)]
              [a (%bol doc p)] [z (%eol doc p)] [tail (member (%string doc a z) strings)]
              [new (if (and tail (pair? (cdr tail))) (cadr tail) (car strings))])
         (buffers:replace! b a z new)
         (views:set-cursor! c (fx+ a (string-length new)) #f))]
      [(%bounds-at s b p) => (lambda (bounds) (%shift-item! b c bounds delta))]
      [(%in-table? s doc p) (if (fx< delta 0) (table-move-column-left) (table-move-column-right))]
      [(or (%inline-at s `strong p) (%inline-at s `emphasis p))
       => (lambda (x)
            (let* ([o (%string doc (%span-start x) (%span-opener-end x))]
                   [new (make-string (string-length o) (if (char=? (string-ref o 0) #\*) #\_ #\*))])
              (%apply! b (cons (%edit (%span-start x) (%span-opener-end x) new)
                               (cons (%edit (%span-closer-start x) (%span-end x) new) `())))
              (views:set-cursor! c p #f)))]
      [else (error who (if (fx< delta 0) "Nothing to promote at point" "Nothing to demote at point"))])))

(define (%skip-spaces doc p) (let loop ([p p]) (if (eqv? (%char doc p) #\space) (loop (fx+ p 1)) p)))

(define (%shift-item! b c bounds delta)
  (let ([edits (%shift-item-edits b bounds delta)] [p (views:cursor-point c)])
    (%apply! b edits)
    (views:set-cursor! c (%post edits p) #f)))

(define (%shift-item-edits b bounds delta)
  (let* ([doc (buffers:document b)] [width (buffers:with-buffer b (list-indent-width))]
         [lines (let loop ([l (%bounds-begin bounds)] [acc `()])
                  (if (and l (fx< l (%bounds-end bounds))) (loop (%next-bol doc l) (cons l acc)) acc))]
         [first (fx- (%skip-spaces doc (%bounds-begin bounds)) (%bounds-begin bounds))]
         [edits (cond
                  [(fx> delta 0)
                   (fold-left (lambda (acc l) (if (%blank-line? doc l) acc (cons (%edit l l (make-string width #\space)) acc)))
                              `() lines)]
                  [(fx= first 0) `()]
                  [else
                   (let ([num (fxmin first width)])
                     (fold-left (lambda (acc l)
                                  (let ([k (fxmin num (fx- (%skip-spaces doc l) l))])
                                    (if (fx> k 0) (cons (%edit l (fx+ l k) "") acc) acc)))
                                `() lines))])])
    edits))

(define (%atx-line doc h level b)
  (string-append (make-string level #\#) " " (%atx-text doc h)
    (if (buffers:with-buffer b (asymmetric-header)) "" (string-append " " (make-string level #\#)))))

(commands:define-command (promote)
  "Promotes what is at point: a heading with its subtree, a setext heading, a rule through markdown:hr-strings, a list item; or moves a Markdown table's column left; or swaps bold and italic markup."
  (%list-command `markdown:promote view s (%promote `markdown:promote -1)))

(commands:define-command (demote)
  "Demotes what is at point: a heading with its subtree, a setext heading, a rule through markdown:hr-strings, a list item; or moves a Markdown table's column right; or swaps bold and italic markup."
  (%list-command `markdown:demote view s (%promote `markdown:demote 1)))

(define (%move who up?)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [c (car (views:cursors view))] [p (views:cursor-point c)]
         [bounds (%bounds-at s b p)])
    (cond
      [bounds
       (let ([other (%sibling-item s b p (not up?))])
         (when other
           (let* ([other-bounds (%bounds-at s b other)]
                  [first (if up? other-bounds bounds)] [second (if up? bounds other-bounds)]
                  [a1 (%bounds-begin first)] [z1 (%bounds-end first)] [a2 (%bounds-begin second)] [z2 (%bounds-end second)]
                  [t1 (%string doc a1 z1)] [t2 (%string doc a2 z2)])
             (%apply! b (cons (%edit a2 z2 t1) (cons (%edit a1 z1 t2) `())))
             (views:set-cursor! c
               (if up?
                   (fx+ a1 (fx- p (%bounds-begin bounds)))
                   (fx+ p (fx- z2 z1)))
               #f))))]
      [(%in-table? s doc p) (if up? (table-move-row-up) (table-move-row-down))]
      [else
       (let ([h (%current-heading s doc p)])
         (unless h (error who "Before first heading"))
         (let* ([level (%heading-level h)]
                [start (%heading-line h)]
                [end (%subtree-end s doc h)]
                [sibling (if up?
                             (let loop ([hs (reverse (filter (lambda (x) (fx< (%heading-line x) start)) (%headings s)))])
                               (cond
                                 [(null? hs) #f]
                                 [(fx= (%heading-level (car hs)) level) (car hs)]
                                 [(fx< (%heading-level (car hs)) level) #f]
                                 [else (loop (cdr hs))]))
                             (let ([next (find (lambda (x) (fx>= (%heading-line x) end)) (%headings s))])
                               (and next (fx= (%heading-level next) level) next)))])
           (unless sibling (error who "Cannot move past superior level"))
           (let* ([text (%string doc start end)]
                  [text (if (and (fx= end (%text-end doc)) (not (fx= end (%bol doc end)))) (string-append text "\n") text)])
             (if up?
                 (let ([at (%heading-line sibling)])
                   (%apply! b (cons (%edit start end "") (cons (%edit at at text) `())))
                   (views:set-cursor! c at #f))
                 (let* ([sibling-end (%subtree-end s doc sibling)]
                        [pad (if (and (fx= sibling-end (%text-end doc)) (not (fx= sibling-end (%bol doc sibling-end)))) "\n" "")])
                   (%apply! b (cons (%edit sibling-end sibling-end (string-append pad text)) (cons (%edit start end "") `())))
                   (views:set-cursor! c (fx+ sibling-end (string-length pad) (fx- start end)) #f))))))])))

(commands:define-command (shifttab)
  "In a Markdown table in the text, moves to the previous cell as markdown:table-backward-cell does; on a list item, moves it and its items one level out as markdown:promote does; elsewhere cycles the buffer's headings: every body hidden, then the top level only, then everything."
  (let* ([who `markdown:shifttab] [view (views:command-view who)])
    (cond
      [(%table-at-point? who view #f) (table-backward-cell)]
      [(%bounds-at (%command-structure who view) (views:buffer view) (views:point view))
       (%list-command who view s
         (let ([bounds (%bounds-at s (views:buffer view) (views:point view))])
           (when bounds (%shift-item! (views:buffer view) (car (views:cursors view)) bounds -1))))]
      [else (%cycle-buffer view)])))

(define (%marker-kind text)
  (if (char-numeric? (string-ref text 0)) (string-append "1" (%delimiter text)) (string (string-ref text 0))))

(define (%cycle-marker-plan s b p mark)
  (let* ([doc (buffers:document b)] [bounds (%bounds-at s b p)])
    (unless bounds (error `markdown:cycle-list-marker "Not at a list item"))
    (let* ([items (%items-of-list s (%item-list (%bounds-item bounds)))]
           [marker-of (lambda (i) (%string doc (%item-marker-start i) (%item-marker-end i)))]
           [current (%marker-kind (marker-of (car items)))]
           [cycle (buffers:with-buffer b (list-marker-cycle))]
           [next (let ([tail (member current cycle)]) (if (and tail (pair? (cdr tail))) (cadr tail) (car cycle)))]
           [edits (let loop ([items items] [k 1] [edits `()])
                    (if (null? items)
                        edits
                        (let* ([i (car items)] [old (marker-of i)]
                               [new (cond
                                      [(not (char-numeric? (string-ref next 0))) next]
                                      [(char-numeric? (string-ref old 0))
                                       (string-append (substring old 0 (fx- (string-length old) 1)) (%delimiter next))]
                                      [else (string-append (number->string k) (%delimiter next))])])
                          (loop (cdr items) (fx+ k 1)
                                (if (string=? old new)
                                    edits
                                    (append (cons (%edit (%item-marker-start i) (%item-marker-end i) new)
                                                  (%follow-marker-plan b i (fx- (string-length new) (string-length old))))
                                            edits))))))])
      (values edits (%post edits p) #f))))

(commands:define-command (cycle-list-marker)
  "Gives every item of the list at point the next of markdown:list-marker-cycle's markers, numbering them from 1 when they become ordered, and moves each item's lines with its marker, as Org's org-cycle-list-bullet does."
  (%list-command `markdown:cycle-list-marker view s (%edit-at-point `markdown:cycle-list-marker %cycle-marker-plan)))

(define (%toggle-item-plan s b p mark)
  (let* ([doc (buffers:document b)] [region (%region-of p mark)]
         [z (if region (cdr region) (%eol doc p))]
         [lines (let loop ([l (%bol doc (if region (car region) p))] [acc `()])
                  (if (and l (or (fx< l z) (and (not region) (fx= l z)))) (loop (%next-bol doc l) (cons l acc)) (reverse acc)))]
         [item-on (lambda (l) (let ([i (%item-at s b l)]) (and i (%item-marker-start i) (fx= (%bol doc (%item-marker-start i)) l) i)))]
         [content-start (lambda (l) (let loop ([q l]) (if (memv (%char doc q) `(#\space #\tab #\>)) (loop (fx+ q 1)) q)))]
         [empty? (lambda (l) (fx= (content-start l) (%eol doc l)))]
         [first (find (lambda (l) (not (empty? l))) lines)]
         [edits (cond
                  [(not first) `()]
                  [(item-on first)
                   (fold-left (lambda (acc l)
                                (let ([i (item-on l)])
                                  (if i
                                      (cons (%edit (%item-marker-start i) (%skip-blanks doc (%item-marker-end i)) "") acc)
                                      acc)))
                              `() lines)]
                  [else
                   (let ([marker (car (buffers:with-buffer b (list-marker-cycle)))])
                     (let loop ([lines lines] [k 1] [acc `()])
                       (cond
                         [(null? lines) acc]
                         [(empty? (car lines)) (loop (cdr lines) k acc)]
                         [else
                          (let ([at (content-start (car lines))])
                            (loop (cdr lines) (fx+ k 1)
                                  (cons (%edit at at (string-append (if (char-numeric? (string-ref marker 0))
                                                                         (string-append (number->string k) (%delimiter marker))
                                                                         marker)
                                                                     " "))
                                        acc)))])))])])
    (values edits (%post edits p) #f)))

(commands:define-command (toggle-item)
  "Makes the lines that start in the region, or point's line, list items with the first marker of markdown:list-marker-cycle at their indentation; when the first of them is an item, makes their items plain lines instead, as Org's org-toggle-item does."
  (%list-command `markdown:toggle-item view s (%edit-at-point `markdown:toggle-item %toggle-item-plan)))

(commands:define-command (item-dwim)
  "With a region, does what markdown:toggle-item does; on a list item, what markdown:cycle-list-marker does; elsewhere makes point's line an item, as Org's C-c - does."
  (%list-command `markdown:item-dwim view s
    (let ([c (car (views:cursors view))])
      (%edit-at-point `markdown:item-dwim
        (if (and (not (%region-of (views:cursor-point c) (views:cursor-mark c))) (%bounds-at s (views:buffer view) (views:cursor-point c)))
            %cycle-marker-plan
            %toggle-item-plan)))))

(commands:define-command (move-up)
  "Moves the list item at point above the item before it, a Markdown table's row above the row before it, or the heading at or before point with its subtree above the heading before it."
  (%list-command `markdown:move-up view s (%move `markdown:move-up #t)))

(commands:define-command (move-down)
  "Moves the list item at point below the item after it, a Markdown table's row below the row after it, or the heading at or before point with its subtree below the heading after it."
  (%list-command `markdown:move-down view s (%move `markdown:move-down #f)))

;; A picture of the rich view is drawn where its text was, and a press on
;; it or on its text is to edit that.
(define (%on-picture? view)
  (and (views:with-view view (views:hide-markup?))
       (let* ([b (views:buffer view)] [doc (buffers:document b)] [p (views:point view)])
         (exists (lambda (s) (and (fx<= (car s) p) (fx< p (cadr s)) (eqv? (document:token doc (car s)) #\!)))
                 (buffers:spans (buffers:layer b source-links) p (fxmin (fx+ p 1) (document:length doc)))))))

(commands:define-command (follow-link-at-mouse)
  "Follows the link the press put point on while markdown:mouse-follow-link is on; otherwise, and on a picture where markup is hidden, leaves point there."
  (let ([view (views:command-view `markdown:follow-link-at-mouse)])
    (when (and (buffers:with-buffer (views:buffer view) (mouse-follow-link)) (not (%on-picture? view)))
      (follow-link-at-point (%link-address) #f))))

(commands:define-command (toggle-gfm-checkbox-at-mouse)
  "Checks or clears the task box the press put point on while markdown:make-gfm-checkboxes-buttons is on; otherwise leaves point there."
  (let ([view (views:command-view `markdown:toggle-gfm-checkbox-at-mouse)])
    (when (buffers:with-buffer (views:buffer view) (make-gfm-checkboxes-buttons))
      (toggle-gfm-checkbox-button (views:point view)))))

(define (%trimmed text)
  (let* ([n (string-length text)]
         [a (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref text i))) (loop (fx+ i 1)) i))]
         [z (let loop ([i n]) (if (and (fx> i a) (char-whitespace? (string-ref text (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring text a z)))

;; VS Code's smartWithSelection links only these schemes.
(define (%pasted-url text)
  (let ([url (%trimmed text)])
    (and (%url? url)
         (exists (lambda (scheme) (let ([k (string-length scheme)])
                                    (and (fx> (string-length url) k) (string-ci=? scheme (substring url 0 k)))))
                 `("http:" "https:" "mailto:" "file:"))
         url)))

;; A destination with unbalanced parentheses or white space goes in <>,
;; where < and > are escaped, as CommonMark's link destination needs.
(define (%destination url)
  (let ([balanced? (let loop ([cs (string->list url)] [depth 0])
                     (cond
                       [(null? cs) (fx= depth 0)]
                       [(char=? (car cs) #\() (loop (cdr cs) (fx+ depth 1))]
                       [(char=? (car cs) #\)) (and (fx> depth 0) (loop (cdr cs) (fx- depth 1)))]
                       [else (loop (cdr cs) depth)]))])
    (if (and balanced? (not (exists (lambda (c) (or (memv c `(#\< #\>)) (char-whitespace? c))) (string->list url))))
        url
        (string-append "<" (apply string-append (map (lambda (c) (if (memv c `(#\< #\>)) (string #\\ c) (string c))) (string->list url))) ">"))))

;; Brackets that do not pair would end the link's text early or open
;; another, so they are escaped.
(define (%link-label text)
  (let* ([cs (list->vector (string->list text))] [n (vector-length cs)] [escape (make-vector n #f)])
    (let loop ([i 0] [open `()])
      (if (fx= i n)
          (for-each (lambda (k) (vector-set! escape k #t)) open)
          (let ([c (vector-ref cs i)])
            (cond
              [(char=? c #\\) (loop (fx+ i 2) open)]
              [(char=? c #\[) (loop (fx+ i 1) (cons i open))]
              [(char=? c #\]) (if (pair? open) (loop (fx+ i 1) (cdr open)) (begin (vector-set! escape i #t) (loop (fx+ i 1) open)))]
              [else (loop (fx+ i 1) open)]))))
    (apply string-append
      (let loop ([i 0])
        (if (fx>= i n) `() (cons (if (vector-ref escape i) (string #\\ (vector-ref cs i)) (string (vector-ref cs i))) (loop (fx+ i 1))))))))

(define (%linkable-region? s b region)
  (let* ([doc (buffers:document b)] [a (car region)] [z (cdr region)] [text (%string doc a z)])
    (and (not (memv #\newline (string->list text)))
         (not (%url? (%trimmed text)))
         (not (%code-at s a))
         (not (exists (lambda (x) (and (eq? (%span-kind x) `code) (fx< (%span-start x) z) (fx< a (%span-end x))))
                      (vector->list (%structure-spans s))))
         (not (exists (lambda (x) (and (fx< (%link-start x) z) (fx< a (%link-end x)))) (vector->list (%structure-links s))))
         (not (%definition-at s doc a)))))

(commands:define-command (paste text)
  "Pastes TEXT as editing:paste does; while markdown:paste-url-as-link is on, TEXT is a URL and a cursor has a region on one line that is not code, a link, a definition or a URL, makes each cursor's region a link to it and pastes it at each cursor without one."
  (unless (string? text)
    (assertion-violation `markdown:paste "not a string" text))
  (let* ([view (views:command-view `markdown:paste)] [b (views:buffer view)]
         [regions (filter values (map (lambda (c) (%region-of (views:cursor-point c) (views:cursor-mark c))) (views:cursors view)))]
         [url (and (pair? regions) (buffers:with-buffer b (paste-url-as-link)) (%pasted-url text))])
    (if (and url
             (let ([s (%command-structure `markdown:paste view)])
               (for-all (lambda (c)
                          (let ([region (%region-of (views:cursor-point c) (views:cursor-mark c))])
                            (or (not region) (%linkable-region? s b region))))
                        (views:cursors view))))
        (begin
          (kill-ring:push! (cons text `()))
          (for-each
            (lambda (c)
              (let* ([p (views:cursor-point c)] [region (%region-of p (views:cursor-mark c))] [doc (buffers:document b)]
                     [a (if region (car region) p)]
                     [inserted (if region
                                   (string-append "[" (%link-label (%string doc (car region) (cdr region))) "](" (%destination url) ")")
                                   text)])
                (buffers:replace! b a (if region (cdr region) p) inserted)
                (views:set-cursor! c (fx+ a (string-length inserted)) #f)))
            (list-sort (lambda (x y) (fx> (views:cursor-point x) (views:cursor-point y))) (views:cursors view))))
        (editing:paste text))))

(options:define-option media-folder #f (lambda (v) (or (not v) (and (string? v) (fx> (string-length v) 0))))
  "The folder pasted and dropped files are written to: #f for the Markdown file's folder, or a folder relative to it, such as \"images\".")

(options:define-option ask-media-name? #t boolean?
  "When true, a pasted or dropped file's name and link text are asked, as markdown-mode asks; when false, the offered name is taken, and an image's text is empty and another file's its name.")

;; A name keeps any extension of its type, where mailcap's one extension
;; per type, which markdown-mode gives, renames .jpg and makes SVG's
;; .svg+xml.
(define %image-extensions
  `(("image/png" "png") ("image/jpeg" "jpeg" "jpg") ("image/gif" "gif") ("image/webp" "webp") ("image/avif" "avif")
    ("image/bmp" "bmp") ("image/tiff" "tiff" "tif") ("image/svg+xml" "svg") ("image/x-icon" "ico")
    ("image/vnd.microsoft.icon" "ico")))

(define (%image-type? type) (and (fx> (string-length type) 6) (string=? "image/" (substring type 0 6))))

(define (%with-type-extension name type)
  (let ([extensions (assoc type %image-extensions)])
    (if (and extensions (not (member (string-downcase (path-extension name)) (cdr extensions))))
        (string-append (path-root name) "." (cadr extensions))
        name)))

(define (%with-slash folder)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/) folder (string-append folder "/")))

;; VS Code's numbering; files:write-new! numbers a name taken after the
;; check its own way.
(define (%free-name folder name)
  (let ([root (path-root name)] [extension (path-extension name)])
    (let loop ([i 0])
      (let ([candidate (if (fx= i 0)
                           name
                           (string-append root "-" (number->string i) (if (string=? extension "") "" (string-append "." extension))))])
        (if (file-exists? (string-append folder candidate) #f) (loop (fx+ i 1)) candidate)))))

(define (%path-parts path)
  (let loop ([i 0] [start 0] [acc `()])
    (cond
      [(fx= i (string-length path)) (reverse (if (fx< start i) (cons (substring path start i) acc) acc))]
      [(char=? (string-ref path i) #\/) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring path start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%relative-path path folder)
  (let loop ([ps (%path-parts path)] [fs (%path-parts folder)])
    (if (and (pair? fs) (pair? (cdr ps)) (string=? (car ps) (car fs)))
        (loop (cdr ps) (cdr fs))
        (fold-left (lambda (acc part) (if (string=? acc "") part (string-append acc "/" part)))
                   "" (append (map (lambda (f) "..") fs) ps)))))

(define (%media-folder b base ask?)
  (let ([configured (buffers:with-buffer b (media-folder))])
    (cond
      [(or (files:path b) (and configured (memv (string-ref configured 0) `(#\/ #\~))))
       (%with-slash (if configured (files:expanded-path configured base) base))]
      [ask? base]
      [else (%with-slash (files:expanded-path (ask:file-name "Folder for pasted files: " base) base))])))

(define (%asked-place m folder offer image?)
  (let loop ([folder folder] [offer offer] [prefix ""])
    (let* ([answer (ask:file-name (string-append prefix (if image? "Insert filename for image: " "Insert filename for file: "))
                                  folder offer)]
           [path (files:expanded-path answer folder)]
           [dir (%with-slash (path-parent path))]
           [safe (files:safe-file-name (path-last path) offer)]
           [name (if image? (%with-type-extension safe (editing:media-type m)) safe)])
      (if (file-exists? (string-append dir name) #f)
          (loop dir (%free-name dir name) (format "~a exists; " name))
          (values dir name)))))

(define (%escaped-path path)
  (apply string-append
    (map (lambda (c)
           (case c
             [(#\%) "%25"]
             [(#\#) "%23"]
             [(#\?) "%3F"]
             [(#\:) "%3A"]
             [else (string c)]))
         (string->list path))))

;; The questions and the transfer pause, and the view may show another
;; buffer or the buffer refuse text by the time the file is written, so
;; the link goes where AT has followed the edits, and nothing is written
;; when it cannot go there. A path reads as a link's address only once
;; %, #, ? and : are escaped, which a file's name may hold.
(define (%put-link! m b at between folder base ask?)
  (let* ([type (editing:media-type m)] [image? (%image-type? type)]
         [came (files:safe-file-name (editing:media-name m) (if image? "image" "file"))]
         [offer (%free-name folder (if image? (%with-type-extension came type) came))])
    (let-values ([(dir name) (if ask? (%asked-place m folder offer image?) (values folder offer))])
      (let* ([text (cond
                     [(not ask?) ""]
                     [image? (ask:line "Link text: ")]
                     [else (ask:line (format "Link text (default ~a): " name) name)])]
             [bytes (editing:media-bytes m)])
        (buffers:check-takes-text `markdown:media-handler b (buffers:anchor-position at) (buffers:anchor-position at))
        (unless (file-directory? dir)
          (files:make-folder dir))
        (let* ([written (path-last (files:write-new! dir name bytes))]
               [shown (if (or image? (not (string=? text ""))) text written)]
               [link (string-append (if image? "![" "[") (%link-label shown) "]("
                                    (%destination (%escaped-path (%relative-path (string-append dir written) base))) ")")]
               [p (buffers:anchor-position at)])
          (buffers:replace! b p p (string-append between link))
          (buffers:set-anchor! at (fx+ p (string-length between) (string-length link))))))))

(define (%put-media! media)
  (let* ([view (views:command-view `markdown:media-handler)] [b (views:buffer view)] [base (files:directory b)]
         [at (buffers:anchor b (views:point view))]
         [ask? (buffers:with-buffer b (ask-media-name?))] [folder (%media-folder b base ask?)])
    (let loop ([ms media] [between ""])
      (unless (null? ms)
        (%put-link! (car ms) b at between folder base ask?)
        (when (memq view (views:showing b))
          (views:set-point! view (buffers:anchor-position at)))
        (loop (cdr ms) " ")))))

(define (media-handler type)
  (unless (string? type)
    (assertion-violation `markdown:media-handler "not a string" type))
  %put-media!)

(options:define-option table-align? #t boolean?
  "When true, the commands that edit a Markdown table in the text align it after the edit, and TAB, S-TAB and RET in a table align it before they move.")

;; Code ranges are in document order and never overlap.
(define (%in-code? s q)
  (let ([codes (%structure-codes s)])
    (let search ([lo 0] [hi (vector-length codes)])
      (if (fx< lo hi)
          (let ([mid (fxsrl (fx+ lo hi) 1)])
            (if (fx<= (car (vector-ref codes mid)) q) (search (fx+ mid 1) hi) (search lo mid)))
          (and (fx> lo 0) (fx<= q (cdr (vector-ref codes (fx- lo 1)))))))))

;; markdown-mode's table is any run of lines starting with blanks and |
;; outside code, so the commands work on the tables they leave half built,
;; which md4c reads as no table; front matter is not Markdown.
(define (%no-table s)
  (let ([matter-end (%structure-front-matter-end s)])
    (lambda (q) (or (%in-code? s q) (and matter-end (fx<= q matter-end))))))

(define (%table-line? doc p no-table?)
  (and (table-line? (%line doc p)) (not (no-table? (%bol doc p)))))

(define (%in-table? s doc p) (%table-line? doc p (%no-table s)))

(define (%table-starts doc p no-table?)
  (and (%table-line? doc p no-table?)
       (let ([top (let up ([l (%bol doc p)])
                    (let ([q (%previous-bol doc l)]) (if (and q (%table-line? doc q no-table?)) (up q) l)))])
         (let down ([l top] [acc `()])
           (if (and l (%table-line? doc l no-table?))
               (down (%next-bol doc l) (cons l acc))
               (list->vector (reverse acc)))))))

;; Only lines whose text changes are replaced, so a cursor on any other
;; keeps its place.
(define (%apply-rows! b starts rows)
  (let* ([doc (buffers:document b)] [n (vector-length starts)]
         [ends (vector-map (lambda (l) (%eol doc l)) starts)]
         [breaks (vector-map (lambda (e) (eqv? (%char doc e) #\newline)) ends)]
         [last (fx- (length rows) 1)] [edits `()])
    (define (extent k) (if (vector-ref breaks k) (fx+ (vector-ref ends k) 1) (vector-ref ends k)))
    (define (emit! a z text) (set! edits (cons (%edit a z text) edits)))
    (define (delete-from! k origin)
      (when (fx< k origin)
        (emit! (vector-ref starts k) (extent k) "")
        (delete-from! (fx+ k 1) origin)))
    (let loop ([rows rows] [i 0] [next 0] [pending ""])
      (if (null? rows)
          (begin
            (delete-from! next n)
            (unless (string=? pending "") (emit! (extent (fx- n 1)) (extent (fx- n 1)) pending)))
          (let* ([origin (caar rows)]
                 [text (string-append (cdar rows) (if (or (fx< i last) (not origin) (vector-ref breaks origin)) "\n" ""))])
            (if origin
                (let ([a (vector-ref starts origin)]
                      [old (string-append (%string doc (vector-ref starts origin) (vector-ref ends origin))
                                          (if (vector-ref breaks origin) "\n" ""))])
                  (delete-from! next origin)
                  (cond
                    [(not (string=? old text)) (emit! a (extent origin) (string-append pending text))]
                    [(not (string=? pending "")) (emit! a a pending)])
                  (loop (cdr rows) (fx+ i 1) (fx+ origin 1) ""))
                (loop (cdr rows) (fx+ i 1) next (string-append pending text))))))
    (%apply! b edits)
    edits))

;; Inserted text maps to its edit's start, so a line a command inserted
;; is in code or front matter where the insertion point was.
(define (%before-edits edits q)
  (let loop ([es (list-sort (lambda (x y) (fx< (vector-ref x 0) (vector-ref y 0))) edits)] [shift 0])
    (if (null? es)
        (fx- q shift)
        (let* ([e (car es)] [a (vector-ref e 0)] [inserted (string-length (vector-ref e 2))] [from (fx+ a shift)])
          (cond
            [(fx< q from) (fx- q shift)]
            [(fx< q (fx+ from inserted)) a]
            [else (loop (cdr es) (fx+ shift (fx- inserted (fx- (vector-ref e 1) a))))])))))

(define (%align? b) (buffers:with-buffer b (table-align?)))

(define (%table-row who doc p no-table?)
  (let ([starts (%table-starts doc p no-table?)])
    (unless starts (error who "Not at a table"))
    (values starts (let find ([k 0]) (if (fx= (vector-ref starts k) (%bol doc p)) k (find (fx+ k 1)))))))

(define (%on-table who view p no-table? act)
  (let ([b (views:buffer view)] [doc (buffers:document (views:buffer view))])
    (let-values ([(starts line) (%table-row who doc p no-table?)])
      (let-values ([(rows line offset message)
                    (act (map (lambda (l) (%string doc l (%eol doc l))) (vector->list starts)) line
                         (fx- p (vector-ref starts line)) (%align? b))])
        (%apply-rows! b starts rows)
        (views:set-cursor! (car (views:cursors view))
          (fold-left (lambda (q row) (fx+ q (string-length (cdr row)) 1)) (fx+ (vector-ref starts 0) offset) (list-head rows line))
          #f)
        (when message (error who message))))))

(define (%table-command who act)
  (let* ([view (views:command-view who)] [s (%command-structure who view)])
    (%on-table who view (views:point view) (%no-table s) act)))

;; Only a line starting with blanks and | can be a table's, so no other
;; waits for the parse; the line is read again after the wait, since a
;; task run meanwhile may edit it.
(define (%table-at-point? who view heading-first?)
  (let ([b (views:buffer view)])
    (and (table-line? (%line (buffers:document b) (views:point view)))
         (let* ([s (%command-structure who view)] [doc (buffers:document b)] [p (views:point view)])
           (and (not (and heading-first? (%heading-at s doc p))) (%in-table? s doc p))))))

(commands:define-command (table-align)
  "Aligns the Markdown table in the text at point, padding each cell to its column's widest as the delimiter row's colons say."
  (%table-command `markdown:table-align (lambda (lines line offset align?) (aligned-table lines line offset))))

(commands:define-command (table-forward-cell)
  "Moves point to the next cell of the Markdown table in the text at point, adding a row past the last cell; while markdown:table-align? is on, aligns the table first."
  (%table-command `markdown:table-forward-cell cell-after))

(commands:define-command (table-backward-cell)
  "Moves point to the previous cell of the Markdown table in the text at point; while markdown:table-align? is on, aligns the table first."
  (%table-command `markdown:table-backward-cell cell-before))

(commands:define-command (table-next-row)
  "Moves point to its column in the next row of the Markdown table in the text at point, adding a row where there is none, after aligning the table while markdown:table-align? is on; at a row's start or end, only breaks the line there."
  (let* ([who `markdown:table-next-row] [view (views:command-view who)] [b (views:buffer view)]
         [s (%command-structure who view)] [doc (buffers:document b)] [p (views:point view)] [no-table? (%no-table s)])
    (unless (%table-line? doc p no-table?) (error who "Not at a table"))
    (if (row-edge? (%line doc p) (fx- p (%bol doc p)))
        (begin
          (buffers:replace! b p p "\n")
          (views:set-cursor! (car (views:cursors view)) (fx+ p 1) #f))
        (%on-table who view p no-table? row-after))))

(commands:define-command (table-insert-row [prefix (commands:prefix-argument)])
  "Inserts an empty row above the row of the Markdown table in the text at point, or below it with a prefix."
  (unless (commands:prefix-argument? prefix)
    (assertion-violation `markdown:table-insert-row "not a prefix argument" prefix))
  (%table-command `markdown:table-insert-row
    (lambda (lines line offset align?) (with-blank-row lines line (and prefix #t)))))

(define (%table-at who)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [p (views:point view)] [no-table? (%no-table s)])
    (let-values ([(starts k) (%table-row who doc p no-table?)])
      (values view b doc p starts k no-table?))))

(commands:define-command (table-delete-row)
  "Kills the row of the Markdown table in the text at point; point keeps its column on the next row, or on the line above when the row was the table's last."
  (let-values ([(view b doc p starts k no-table?) (%table-at `markdown:table-delete-row)])
    (let* ([l (vector-ref starts k)] [e (%eol doc l)] [end (if (eqv? (%char doc e) #\newline) (fx+ e 1) e)]
           [column (indentation:column b p)] [line (document:line doc l)])
      (editing:kill-range! view l end)
      (views:set-cursor! (car (views:cursors view))
        (indentation:column-position b (if (fx< (fx+ k 1) (vector-length starts)) line (fxmax 1 (fx- line 1))) column) #f))))

(define (%move-row who up?)
  (let-values ([(view b doc p starts k no-table?) (%table-at who)])
    (let* ([column (indentation:column b p)] [line (document:line doc p)] [other (if up? (fx- k 1) (fx+ k 1))]
           [c (car (views:cursors view))])
      (cond
        [(and up? (fx= k 0) (fx= line 1)) (views:set-cursor! c (indentation:column-position b line column) #f)]
        [(or (fx< other 0) (fx>= other (vector-length starts))) (error who "Cannot move row further")]
        [else
         (let ([texts (map (lambda (l) (%string doc l (%eol doc l))) (vector->list starts))])
           (%apply-rows! b starts
             (map (lambda (i t) (cons i (cond [(fx= i k) (list-ref texts other)] [(fx= i other) (list-ref texts k)] [else t])))
                  (iota (length texts)) texts))
           (views:set-cursor! c (indentation:column-position b (if up? (fx- line 1) (fx+ line 1)) column) #f))]))))

(commands:define-command (table-move-row-up)
  "Swaps the row of the Markdown table in the text at point with the row above it."
  (%move-row `markdown:table-move-row-up #t))

(commands:define-command (table-move-row-down)
  "Swaps the row of the Markdown table in the text at point with the row below it."
  (%move-row `markdown:table-move-row-down #f))

(commands:define-command (table-insert-column)
  "Inserts an empty column before the column of the Markdown table in the text at point, then aligns the table while markdown:table-align? is on."
  (%table-command `markdown:table-insert-column with-blank-column))

(commands:define-command (table-delete-column)
  "Deletes the column of the Markdown table in the text at point, then aligns the table while markdown:table-align? is on."
  (%table-command `markdown:table-delete-column without-column))

(commands:define-command (table-move-column-left)
  "Swaps the column of the Markdown table in the text at point with the column to its left, then aligns the table while markdown:table-align? is on."
  (%table-command `markdown:table-move-column-left
    (lambda (lines line offset align?) (with-column-moved lines line offset #t align?))))

(commands:define-command (table-move-column-right)
  "Swaps the column of the Markdown table in the text at point with the column to its right, then aligns the table while markdown:table-align? is on."
  (%table-command `markdown:table-move-column-right
    (lambda (lines line offset align?) (with-column-moved lines line offset #f align?))))

(commands:define-command (table-transpose)
  "Turns the rows of the Markdown table in the text at point into its columns, dropping its delimiter rows, then aligns it while markdown:table-align? is on."
  (%table-command `markdown:table-transpose transposed-table))

(define %column-alignments `(left center right none))

(define (%align-column who align)
  (unless (memq align %column-alignments)
    (assertion-violation who "not left, center, right or none" align))
  (%table-command who (lambda (lines line offset align?) (with-column-alignment lines line offset align align?))))

(commands:define-command (table-align-column
                           [align (ask:multiple-choice "Align column: "
                                    (map (lambda (key label value) (ask:option key label value))
                                         `("l" "c" "r" "u") `("left" "center" "right" "unspecified") %column-alignments))])
  "Sets the alignment of the Markdown table column at point to ALIGN, left, center, right or none, in the delimiter row's colons, then aligns the table while markdown:table-align? is on."
  (%align-column `markdown:table-align-column align))

(commands:define-command (table-align-column-left)
  "Aligns the Markdown table column at point to the left, as markdown:table-align-column does."
  (%align-column `markdown:table-align-column-left `left))

(commands:define-command (table-align-column-center)
  "Centers the Markdown table column at point, as markdown:table-align-column does."
  (%align-column `markdown:table-align-column-center `center))

(commands:define-command (table-align-column-right)
  "Aligns the Markdown table column at point to the right, as markdown:table-align-column does."
  (%align-column `markdown:table-align-column-right `right))

;; markdown-mode sorts alphabetically by a cell's text less what it hides
;; with markdown-hide-markup: the markup, a link's address and title, and
;; <kbd> tags. The job colours an HTML tag's delimiters and an HTML
;; comment as markup and title too, but markdown-mode hides neither.

(define (%line-html s l e)
  (let ([html (%structure-html s)])
    (let search ([lo 0] [hi (vector-length html)])
      (if (fx< lo hi)
          (let ([mid (fxsrl (fx+ lo hi) 1)])
            (if (fx<= (cdr (vector-ref html mid)) l) (search (fx+ mid 1) hi) (search lo mid)))
          (let collect ([i lo] [acc `()])
            (if (and (fx< i (vector-length html)) (fx< (car (vector-ref html i)) e))
                (collect (fx+ i 1) (cons (vector-ref html i) acc))
                (reverse acc)))))))

;; RANGES are sorted and apart.
(define (%outside start end ranges)
  (let loop ([start start] [ranges ranges] [acc `()])
    (cond
      [(fx>= start end) (reverse acc)]
      [(or (null? ranges) (fx>= (caar ranges) end)) (reverse (cons (cons start end) acc))]
      [(fx<= (cdar ranges) start) (loop start (cdr ranges) acc)]
      [else (loop (fxmax start (cdar ranges)) (cdr ranges)
              (if (fx< start (caar ranges)) (cons (cons start (caar ranges)) acc) acc))])))

;; A span of one face can run from markup into a tag, as ** does into the
;; < after it, so only its part outside HTML is hidden.
(define (%markup-ranges s b starts)
  (let ([doc (buffers:document b)])
    (map (lambda (l)
           (let* ([e (%eol doc l)] [html (%line-html s l e)])
             (fold-right
               (lambda (r acc)
                 (fold-right (lambda (r acc) (cons (cons (fx- (car r) l) (fx- (cdr r) l)) acc))
                   acc (%outside (fxmax (car r) l) (fxmin (cdr r) e) html)))
               (fold-right (lambda (x acc) (cons* (cons (car x) (fx+ (car x) 5)) (cons (cdr x) (fx+ (cdr x) 6)) acc))
                 `() (%kbd-pairs (%string doc l e)))
               (%ranges-within (%structure-hidden s) l e))))
         (vector->list starts))))

(define (%ranges-within v l e)
  (let search ([lo 0] [hi (vector-length v)])
    (if (fx< lo hi)
        (let ([mid (fxsrl (fx+ lo hi) 1)])
          (if (fx<= (cdr (vector-ref v mid)) l) (search (fx+ mid 1) hi) (search lo mid)))
        (let collect ([i lo] [acc `()])
          (if (and (fx< i (vector-length v)) (fx< (car (vector-ref v i)) e))
              (collect (fx+ i 1) (cons (vector-ref v i) acc))
              (reverse acc))))))

(define %sort-types
  `(,(ask:option "a" "alphabetic" #\a) ,(ask:option "A" "alphabetic, reversed" #\A) ,(ask:option "n" "numeric" #\n)
    ,(ask:option "N" "numeric, reversed" #\N)))

;; As markdown-mode asks only at a table, the parse is read before the
;; questions; the command waits for it and reads the table again after
;; them, so an edit made while they are open is read as it then is.
(define (%sort-choices who type)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
         [doc (buffers:document b)] [p (views:point view)])
    (unless (%in-table? s doc p) (error who "Not at a table"))
    (let* ([target (%target view)]
           [column (and (fx= 0 (column-at (%line doc p) (fx- p (%bol doc p)))) (ask:number "Use column N for sorting: "))])
      (unless (or (not column) (and (fixnum? column) (fx> column 0)))
        (error who "Column numbers start at 1" column))
      (let ([type (or type (ask:multiple-choice "Sort type: " %sort-types))])
        (%resume! who target)
        (values column type)))))

(commands:define-command (table-sort-lines [type #f])
  "Sorts the rows of the Markdown table in the text at point between the delimiter rows around point, or the region's rows within the table, by the column at point; TYPE a or n sorts alphabetically or numerically, A or N in reverse, and is asked for when #f."
  (unless (or (not type) (memv type `(#\a #\A #\n #\N)))
    (assertion-violation `markdown:table-sort-lines "not a sorting type" type))
  (let*-values ([(who) `markdown:table-sort-lines] [(asked type) (%sort-choices who type)]
                [(view b doc p starts k no-table?) (%table-at who)])
    (let* ([lines (map (lambda (l) (%string doc l (%eol doc l))) (vector->list starts))] [n (vector-length starts)]
           [offset (fx- p (vector-ref starts k))] [m (views:mark view)]
           [column (or asked (column-at (list-ref lines k) offset))]
           [index (lambda (q) (let find ([i 0]) (if (and (fx< (fx+ i 1) n) (fx<= (vector-ref starts (fx+ i 1)) q)) (find (fx+ i 1)) i)))]
           [separator? (lambda (i) (separator-line? (list-ref lines i)))])
      (let-values ([(first last)
                    (if (and m (not (fx= m p)))
                        (values (index (fxmin p m)) (fx+ (index (fxmax p m)) 1))
                        (values (let up ([i k]) (cond [(fx< i 0) 0] [(and (separator? i) (or (fx< i k) (fx> offset 0))) (fx+ i 1)] [else (up (fx- i 1))]))
                                (let down ([i k]) (cond [(fx= i n) n] [(and (separator? i) (or (fx> i k) (fx= offset 0))) i] [else (down (fx+ i 1))]))))])
        (let ([hidden (%markup-ranges (%command-structure who view) b starts)])
          (%on-table who view p no-table?
            (lambda (lines line offset align?) (sorted-table lines first last column type hidden))))))))

;; The search is in Tuna's regexp syntax, as every regexp a user types.
(define (%separator-matches b starts ends regexp)
  (let ([query (search:make-query regexp search:regexp `fold)])
    (map (lambda (l e)
           (let loop ([from l] [acc `()])
             (let ([m (and (fx<= from e) (search:find b query from `forward l e))])
               (if (not m)
                   (reverse acc)
                   (let ([a (search:match-start m)] [z (search:match-end m)])
                     (if (fx= a z)
                         (loop (fx+ z 1) acc)
                         (loop z (cons (cons (fx- a l) (fx- z l)) acc))))))))
         starts ends)))

;; The region is held in anchors while the regexp is asked for, as
;; markdown-mode holds it in markers, since a command run meanwhile may
;; edit the text and clear the mark; the region's lines are read after.
(commands:define-command (table-convert-region [separator (commands:prefix-argument)])
  "Makes the region's lines a Markdown table, splitting them at tabs if every line holds one, else at commas if every line holds one, else at blanks; C-u splits at commas, C-u C-u at tabs, C-u C-u C-u at matches of a regexp asked for, and a count N at runs of N blanks or a tab."
  (unless (commands:prefix-argument? separator)
    (assertion-violation `markdown:table-convert-region "not a prefix argument" separator))
  (let* ([who `markdown:table-convert-region] [view (views:command-view who)] [b (views:buffer view)]
         [p (views:point view)] [m (views:mark view)])
    (unless m (error who "The mark is not set now, so there is no region"))
    (let* ([low (buffers:anchor b (fxmin p m))] [high (buffers:anchor b (fxmax p m))] [target (%target view)]
           [regexp (and (equal? separator `(64)) (ask:line "Regexp for cell separator: "))]
           [s (begin (%resume! who target) (%command-structure who view))] [doc (buffers:document b)]
           [lo (buffers:anchor-position low)] [hi (buffers:anchor-position high)] [begin (%bol doc lo)]
           [end (if (and (fx= hi (%bol doc hi)) (fx> hi begin)) (fx- hi 1) (%eol doc hi))]
           [starts (let down ([l begin] [acc `()]) (if (and l (fx<= l end)) (down (%next-bol doc l) (cons l acc)) (list->vector (reverse acc))))]
           [ends (vector-map (lambda (l) (fxmin (%eol doc l) end)) starts)]
           [lines (map (lambda (l e) (%string doc l e)) (vector->list starts) (vector->list ends))]
           [filled (filter (lambda (t) (not (string=? t ""))) lines)]
           [holds? (lambda (c) (for-all (lambda (t) (memv c (string->list t))) filled))]
           [separator (cond
                        [(not separator) (cond [(holds? #\tab) `tab] [(holds? #\,) `csv] [else 1])]
                        [(equal? separator `(4)) `csv]
                        [(equal? separator `(16)) `tab]
                        [(equal? separator `(64))
                         (%separator-matches b (vector->list starts) (vector->list ends) regexp)]
                        [(and (fixnum? separator) (fx> separator 0)) separator]
                        [(fixnum? separator) (error who "Cell separator must contain one or more spaces")]
                        [else (error who "Invalid cell separator")])])
      (let-values ([(new line offset) (converted-lines lines separator)])
        (let* ([edits (%apply-rows! b starts (map cons (iota (length new)) new))] [at (fx+ begin offset)]
               [no-table? (%no-table s)])
          (if (%align? b)
              (%on-table who view at (lambda (q) (no-table? (%before-edits edits q)))
                (lambda (lines line offset align?) (aligned-table lines line offset)))
              (views:set-cursor! (car (views:cursors view)) at #f)))))))

(define (%table-questions)
  (let* ([who `markdown:insert-table] [target (%target (views:command-view who))]
         [rows (ask:number "Number of Rows: ")] [columns (ask:number "Number of Columns: ")]
         [align (ask:line "Alignment ([l]eft, [r]ight, [c]enter, or RET for default): ")])
    (%resume! who target)
    (values rows columns align)))

(commands:define-command (insert-table [(rows columns align) (%table-questions)])
  "Inserts an empty Markdown table of ROWS rows and COLUMNS columns at point, indented to point's column, with a delimiter row after its first row aligned as ALIGN says, l, r or c, and moves to its first cell."
  (let ([who `markdown:insert-table])
    (unless (and (fixnum? rows) (fx>= rows 0)) (error who "The number of rows must be a whole number, 0 or more" rows))
    (unless (and (fixnum? columns) (fx>= columns 0)) (error who "The number of columns must be a whole number, 0 or more" columns))
    (unless (string? align) (assertion-violation who "not a string" align))
    (let* ([view (views:command-view who)] [b (views:buffer view)] [s (%command-structure who view)]
           [doc (buffers:document b)] [p (views:point view)] [l (%bol doc p)] [blank? (%blank-string? (%string doc l p))]
           [at (if blank? l p)] [break (if blank? "" "\n")]
           [edits (cons (%edit at at
                          (apply string-append break
                            (map (lambda (row) (string-append row "\n"))
                                 (blank-table rows columns align (make-string (indentation:column b p) #\space)))))
                        `())]
           [no-table? (%no-table s)])
      (%apply! b edits)
      (%on-table who view (fx+ at (string-length break)) (lambda (q) (no-table? (%before-edits edits q))) cell-after))))

(tables:set! web:stylesheets `markdown "markdown/markdown.css")
(tables:set! views:previews outdent-or-delete "erase-back")
(tables:set! views:previews enter-key "newline")
(tables:set! web:stylesheets `markdown-faces "markdown/faces.css")

(hooks:add! mode-hook %mode-settings)
;; markdown-mode's syntax table makes the apostrophe punctuation, which
;; text-mode's makes part of a word.
(tables:set! syntax:word-characters mode "\x5f3;\x5f4;\xb7;\x2027;\xff1a;")
(keys:bind! keymap "RET" enter-key)
(tables:set! syntax-highlighting:highlighters mode
  (syntax-highlighting:make-highlighter %highlighter
    `(,syntax-highlighting:faces ,source-links ,task-boxes ,%literal ,syntax-highlighting:embedded ,views:markup ,views:unmarked-look ,views:markup-lines)
    %highlight-input))
(hooks:add! outline:sources outline-source)
(hooks:add! folding:block-sources foldable-blocks)
(keys:bind! source-link-keymap "<mouse-1>" follow-link-at-mouse)
(keys:bind! task-box-keymap "<mouse-1>" toggle-gfm-checkbox-at-mouse)
(tables:set! indentation:indenters mode %indenter)
(keys:bind! keymap "C-c C-s" style-keymap)
(for-each (lambda (binding) (keys:bind! style-keymap (car binding) (cdr binding)))
  `(("1" . ,insert-header-atx-1) ("2" . ,insert-header-atx-2) ("3" . ,insert-header-atx-3) ("4" . ,insert-header-atx-4)
    ("5" . ,insert-header-atx-5) ("6" . ,insert-header-atx-6) ("!" . ,insert-header-setext-1)
    ("@" . ,insert-header-setext-2) ("b" . ,insert-bold) ("c" . ,insert-code) ("C" . ,insert-gfm-code-block)
    ("F" . ,insert-foldable-block) ("h" . ,insert-header-dwim) ("H" . ,insert-header-setext-dwim) ("i" . ,insert-italic)
    ("k" . ,insert-kbd) ("l" . ,insert-link) ("p" . ,insert-pre) ("P" . ,pre-region) ("q" . ,insert-blockquote)
    ("s" . ,insert-strike-through) ("t" . ,insert-table) ("Q" . ,blockquote-region) ("-" . ,insert-hr)
    ("[" . ,insert-gfm-checkbox) ("f" . ,insert-footnote) ("w" . ,insert-wiki-link)))
(keys:bind! keymap "C-c C-c" command-keymap)
(keys:bind! keymap "C-c C-t a" table-align-column)
(keys:bind! keymap "C-c -" item-dwim)
(keys:bind! keymap "C-c C-]" complete)
(keys:bind! keymap "C-c C-x C-e" toggle-math)
(keys:bind! keymap "`" electric-backquote)
(keys:bind! command-keymap "n" cleanup-list-numbers)
(keys:bind! command-keymap "c" check-refs)
(keys:bind! command-keymap "u" unused-refs)
(keys:bind! command-keymap "]" complete-buffer)
(for-each (lambda (binding) (keys:bind! command-keymap (car binding) (cdr binding)))
  `(("^" . ,table-sort-lines) ("|" . ,table-convert-region) ("t" . ,table-transpose)))
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  `(("C-c C-l" . ,insert-link) ("C-c C-i" . ,insert-image) ("C-c C-k" . ,kill-thing-at-point) ("C-c C--" . ,promote)
    ("C-c C-=" . ,demote) ("C-c C-o" . ,follow-link-at-point) ("C-c C-d" . ,do) ("DEL" . ,outdent-or-delete)
    ("C-c >" . ,indent-region) ("C-c <" . ,outdent-region) ("TAB" . ,cycle) ("C-c C-n" . ,outline-next)
    ("C-c C-p" . ,outline-previous) ("C-c C-f" . ,outline-next-same-level) ("C-c C-b" . ,outline-previous-same-level)
    ("C-c C-u" . ,outline-up) ("C-c <up>" . ,move-up) ("C-c <down>" . ,move-down) ("C-c <left>" . ,promote)
    ("C-c <right>" . ,demote) ("C-c C-M-h" . ,mark-subtree) ("M-RET" . ,insert-list-item) ("C-c C-j" . ,insert-list-item)
    ("C-c C-x C-m" . ,toggle-rich-view) ("C-c C-x C-f" . ,toggle-fontify-code-blocks-natively) ("C-c C-x u" . ,move-up) ("C-c C-x d" . ,move-down) ("C-c C-x l" . ,promote) ("C-c C-x r" . ,demote)
    ("M-n" . ,next-link) ("M-p" . ,previous-link) ("S-TAB" . ,shifttab) ("C-c S-<up>" . ,table-delete-row)
    ("C-c S-<down>" . ,table-insert-row) ("C-c S-<left>" . ,table-delete-column) ("C-c S-<right>" . ,table-insert-column)))
(keys:remap! keymap editing:indent-region indent-lines)
(keys:remap! keymap editing:paste paste)
(advice-add! batch-ended %answer-structures)
(advice-add! batch-ended %keep-all-pictures)
(hooks:add! buffers:killed %forget-pictures!)
(keys:bind! %picture-keymap "<mouse-1>" load-picture-at-mouse)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list toggle-rich-view toggle-gfm-checkbox toggle-gfm-checkbox-button toggle-item cycle-list-marker footnote-goto-text
        footnote-return footnote-kill reference-goto-definition reference-goto-link table-align
        table-align-column-left table-align-column-center table-align-column-right table-forward-cell
        table-backward-cell table-next-row table-move-row-up table-move-row-down table-move-column-left
        table-move-column-right))
(for-each (lambda (command) (tables:set! commands:command-modes command `()))
  (list paste follow-link-at-mouse toggle-gfm-checkbox-at-mouse load-picture-at-mouse push-reference-button))
