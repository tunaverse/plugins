#!tuna
(plugin rich-text)
(import (buffers) (document) (views) (ui) (commands) (keys) (editing) (faces) (web) (haml) (browse-url) (ask) (tables)
        (kill-ring) (timers) (jobs) (modes) (hooks) (syntax-highlighting)
        (prefix (only (url) string->url url-username url-password) url:))

;; This module defines quote and list as kind constructors, so its own
;; code writes symbols with quasiquote and builds lists with cons.

(tables:define-table table-keymap "Keys in a table of formatted text.")

(tables:define-table copied-kinds "The kinds whose text rich-text:copy-block copies, each a kind's constructor.")

;; The attributes may be a stranger's, as a message's are, and haml raises
;; on a value it cannot write, so each is checked where it is drawn.

(define (%true? v) (eq? v #t))

(define (%whole v most) (and (fixnum? v) (fx<= 1 v most) v))

(define (%label v)
  (and (string? v)
       (not (string=? v ""))
       (if (fx> (string-length v) 500) (string-append (substring v 0 500) "…") v)))

;; What a browser takes for an HTML cell's colspan. Each column costs the
;; browser a track of the grid.
(define (%columns v) (or (%whole v 1000) 1))

(define (%align v)
  (case v
    [(left) "left"]
    [(center) "center"]
    [(right) "right"]
    [else #f]))

(define %copied #f)

(define %copied-seconds 1.5)

(define (%show-copied! b node)
  (let ([copied (cons b (buffers:anchor b (document:node-start node)))])
    (set! %copied copied)
    (timers:run-after %copied-seconds (lambda () (when (eq? %copied copied) (set! %copied #f))))))

(define (%copied? b node)
  (and %copied (eq? (car %copied) b) (eqv? (buffers:anchor-position (cdr %copied)) (document:node-start node))))

(define (%copied-kind? node)
  (exists (lambda (e) (eq? (buffers:kind-name (buffers:constructor-kind (car e))) (document:node-kind node))) (tables:entries copied-kinds)))

(define (%block-from doc node)
  (cond
    [(not node) #f]
    [(%copied-kind? node) node]
    [else (%block-from doc (%holder doc node))]))

(define (%block-at-command)
  (let* ([event (keys:command-event)] [posn (and (keys:event? event) (keys:event-start event))]
         [view (if posn (views:posn-view posn) (views:current))] [b (and view (views:buffer view))])
    (if b
        (let ([doc (buffers:document b)])
          (values b (%block-from doc (document:enclosing doc (if posn (views:posn-point posn) (views:point view))))))
        (values #f #f))))

;; The line break that ends a block's last line is the buffer's, and one
;; pasted into a shell would run the command.
(define (%block-text doc node)
  (let* ([text (buffers:text-between doc (document:node-start node) (document:node-end node))] [n (string-length text)])
    (if (and (fx> n 0) (char=? (string-ref text (fx- n 1)) #\newline)) (substring text 0 (fx- n 1)) text)))

(commands:define-command (copy-block)
  "Copies the code of the block at point, or of the one whose button was pushed, to the kill ring."
  (let-values ([(b node) (%block-at-command)])
    (unless node
      (error `rich-text:copy-block "no block of code is at point"))
    (kill-ring:push! (cons (%block-text (buffers:document b) node) `()))
    (%show-copied! b node)))

(ui:define-action %copy-action (title "Copy") (icon `copy "⧉") (command copy-block))
(ui:define-action %copied-action (title "Copied") (icon `check "✓") (command copy-block))

;; data-copies has the page ask for its clipboard in the tap's own task.
;; A node drawn from a datum is in no buffer, where no click finds it.
(define (copy-button node view)
  (unless (document:node? node)
    (assertion-violation `rich-text:copy-button "not a node" node))
  (unless (views:view? view)
    (assertion-violation `rich-text:copy-button "not a view" view))
  (let ([b (views:buffer view)])
    (if (and b (eq? (document:node-document node) (buffers:document b)))
        (let ([copied? (%copied? b node)] [p (views:point view)])
          (haml (:span.rich-text-copy ([contenteditable "false"] [data-copies] [data-copied copied?]
                                       [data-at-point (fx< (document:node-start node) p (document:node-end node))])
                  (ui:draw-actions view (cons (if copied? %copied-action %copy-action) `())))))
        `())))

;; A view draws a long block in part, and the block would lose its place
;; sideways as its longest line went out of what is drawn. What is not
;; ASCII may take more or less than a cell and counts as none, since a
;; block wider than its text would scroll to nothing.
(define (%code-columns node)
  (let* ([text (buffers:text-between (document:node-document node) (document:node-start node) (document:node-end node))] [n (string-length text)])
    (let loop ([i 0] [column 0] [most 0])
      (if (fx= i n)
          (fxmax column most)
          (let ([c (string-ref text i)])
            (cond
              [(char=? c #\newline) (loop (fx+ i 1) 0 (fxmax column most))]
              [(char=? c #\tab) (loop (fx+ i 1) (fx* 8 (fx+ (fxquotient column 8) 1)) most)]
              [else (loop (fx+ i 1) (if (char<=? #\space c #\~) (fx+ column 1) column) most)]))))))

(define (%draw node view)
  (let ([a (lambda (name) (document:node-attribute node name #f))]
        [children (if (document:atom? node) `() (views:draw-children view node))])
    (case (document:node-kind node)
      [(rich-text:paragraph)
       (haml (:div.rich-text-paragraph ([data-tight (%true? (a `tight))] [data-align (%align (a `align))]) children))]
      [(rich-text:heading)
       (haml (:div.rich-text-heading ([role "heading"] [aria-level (or (%whole (a `level) 6) 6)] [data-align (%align (a `align))])
               children))]
      [(rich-text:code-block)
       (haml (:div.rich-text-code-block ([data-language (%label (a `language))]
                                         ;; Code of a language has the language's colours over plain text's.
                                         [data-face (and (not (%label (a `language))) (symbol->string faces:markup.raw))])
               (:div.rich-text-code-lines ([style "--rich-text-code-columns:" (%code-columns node)]) children)
               (copy-button node view)))]
      [(rich-text:quote) (haml (:blockquote.rich-text-quote children))]
      [(rich-text:list) (haml (:div.rich-text-list ([role "list"] [data-tight (%true? (a `tight))]) children))]
      [(rich-text:item) (haml (:div.rich-text-item ([role "listitem"]) (%item-marker (a `task) (a `marker)) children))]
      [(rich-text:table)
       (haml (:div.rich-text-table ([role "table"] [style "--rich-text-table-columns:" (%columns (a `columns))]) children))]
      [(rich-text:table-row) (haml (:div.rich-text-table-row ([role "row"]) children))]
      [(rich-text:table-cell)
       (let ([columns (%columns (a `colspan))])
         (haml (:div.rich-text-table-cell ([role (if (%true? (a `header)) "columnheader" "cell")]
                                           [aria-colspan (and (fx> columns 1) columns)]
                                           [data-align (%align (a `align))]
                                           [style (and (fx> columns 1) (format "--rich-text-table-cell-columns:~a" columns))])
                 children)))]
      [(rich-text:rule) (haml (:hr.rich-text-rule))]
      [(rich-text:strong) (haml (:strong.rich-text-strong children))]
      [(rich-text:emphasis) (haml (:em.rich-text-emphasis children))]
      [(rich-text:underline) (haml (:u.rich-text-underline children))]
      [(rich-text:strikethrough) (haml (:del.rich-text-strikethrough children))]
      [(rich-text:code) (haml (:code.rich-text-code ([data-face (symbol->string faces:markup.raw)]) children))]
      [(rich-text:image) (draw-image (a `src) (a `alt) (a `width) (a `height))])))

(define (%item-marker task marker)
  (if (memq task `(checked unchecked))
      (haml (:input.rich-text-item-box ([type "checkbox"] [tabindex "-1"] [disabled] [checked (eq? task `checked)])))
      (haml (:span.rich-text-item-marker (or (%label marker) "•")))))

;; Without no-referrer, the request tells the picture's server the address
;; of the user's Tuna.
;; Chromium raises the priority of a picture on screen to that of a key's
;; request, and over HTTP/1.1 thirty pictures of Tuna's own then held a key
;; back until the last had come.
(define (draw-image src alt width height)
  (let ([alt (%label alt)] [width (%whole width 10000)] [height (%whole height 10000)])
    (if (string? src)
        (haml (:img.rich-text-image ([src src] [alt (or alt "")] [width width] [height height]
                                     [style (and width height (format "--rich-text-image-ratio:~a/~a" width height))]
                                     [loading "lazy"] [fetchpriority "low"]
                                     [referrerpolicy "no-referrer"] [draggable "false"])))
        (haml (:span.rich-text-image-label (or alt "picture"))))))

(define (%image-text node)
  (let ([alt (document:node-attribute node `alt #f)])
    (if (string? alt) alt "")))

;; The site is the end of a host's name, and what a stranger puts before
;; it can be of any length.
(define (%shown-host host)
  (let* ([n (string-length host)] [end (if (char=? (string-ref host (fx- n 1)) #\.) (fx- n 1) n)])
    (if (fx> end 100) (string-append "…" (substring host (fx- end 100) end)) (substring host 0 end))))

(define (%shown-name name)
  (if (fx> (string-length name) 100) (string-append (substring name 0 100) "…") name))

(define (%labels host)
  (let loop ([i 0] [start 0] [acc `()])
    (cond
      [(fx= i (string-length host)) (if (fx= start i) acc (cons (substring host start i) acc))]
      [(char=? (string-ref host i) #\.) (loop (fx+ i 1) (fx+ i 1) (cons (substring host start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

;; The labels of a number say nothing of a site.
(define (%number-address? host)
  (or (char=? (string-ref host 0) #\[)
      (for-all char-numeric? (string->list (car (%labels host))))))

(define (%prefix? a b)
  (or (null? a) (and (pair? b) (string=? (car a) (car b)) (%prefix? (cdr a) (cdr b)))))

;; A registry of two short labels, such as co.uk, is no site of its own.
(define (%site-length labels)
  (if (and (pair? (cdr labels)) (fx<= (string-length (car labels)) 2) (fx<= (string-length (cadr labels)) 3)) 3 2))

;; Two hosts are of one site when one is within the other, as dhl.de and
;; www.dhl.de are, though both labels of dhl.de are as short as a
;; registry's.
(define (%same-site? a b)
  (if (or (%number-address? a) (%number-address? b))
      (string=? a b)
      (let* ([a (%labels a)] [b (%labels b)] [n (%site-length a)])
        (or (%prefix? a b)
            (%prefix? b a)
            (and (fx>= (length a) n) (fx>= (length b) n) (equal? (list-head a n) (list-head b n)))))))

;; A character nobody sees could split a host's name.
(define (%bare-text text)
  (let* ([seen (remp (lambda (c) (eq? (char-general-category c) `Cf)) (string->list text))]
         [drop (lambda (chars)
                 (let loop ([chars chars])
                   (if (or (null? chars) (char-alphabetic? (car chars)) (char-numeric? (car chars))) chars (loop (cdr chars)))))])
    (reverse (drop (reverse (drop seen))))))

;; Most words with a dot in them are file names, versions and code, and a
;; question asked for each would teach its reader to answer y.
(define (%site-name? host)
  (let ([labels (%labels host)] [endings `("com" "net" "org" "edu" "gov")])
    (and (pair? labels)
         (pair? (cdr labels))
         (or (string=? (car (last-pair labels)) "www")
             (member (car labels) endings)
             (and (pair? (cddr labels)) (fx= (string-length (car labels)) 2) (member (cadr labels) (cons "co" endings))))
         #t)))

(define (%host-named text)
  (let ([chars (%bare-text text)])
    (and (not (exists char-whitespace? chars))
         (let ([s (list->string chars)])
           (or (browse-url:url-host s)
               (let ([host (browse-url:url-host (string-append "http://" s))])
                 (and host (%site-name? host) host)))))))

;; What an address holds before the @ of its host, which reads as if it
;; were the host.
(define (%name-before-host href)
  (let ([url (url:string->url href)])
    (exists (lambda (name) (and (not (string=? name "")) name)) `(,(url:url-username url) ,(url:url-password url)))))

;; They put letters on the screen in another order than the one read here,
;; and one before a link holds in it too, to the end of the line.
(define (%reorders? c) (memv c `(#\x202D #\x202E)))

(define (%question before text href)
  (let ([host (browse-url:url-host href)])
    (and host
         (let ([says (%host-named text)] [goes (%shown-host host)])
           (cond
             [(exists %reorders? (string->list (string-append before text)))
              (format "The link's text hides its real order and goes to ~a. Open ~a? " goes goes)]
             [(and says (not (%same-site? says host)))
              (format "The link says ~a but goes to ~a. Open ~a? " (%shown-host says) goes goes)]
             [(%name-before-host href)
              => (lambda (name) (format "The address starts with ~a but goes to ~a. Open ~a? " (%shown-name name) goes goes))]
             [else #f])))))

(commands:define-command (follow-link [link (ui:pushed-button)])
  "Opens the address of the link pushed in a new tab of the browser whose click or key ran the command, asking first when the link or its address reads as another site."
  (unless (and (document:node? link) (or (eq? (document:node-kind link) `rich-text:link) (document:node-attribute link `href #f)))
    (assertion-violation `rich-text:follow-link "not a link" link))
  (let* ([client (web:current-client)] [href (document:node-attribute link `href #f)]
         [doc (document:node-document link)] [start (document:node-start link)]
         [question (%question (buffers:text-between doc (document:line-start doc (document:line doc start)) start)
                     (buffers:text-between doc start (document:node-end link))
                     href)])
    (when (or (not question) (ask:y-or-n? question))
      (browse-url:open href client))))

(buffers:define-kind paragraph (draw %draw))
(buffers:define-kind heading (draw %draw))
(buffers:define-kind code-block (draw %draw))
(buffers:define-kind quote (content nodes) (draw %draw))
(buffers:define-kind list (content nodes) (draw %draw))
(buffers:define-kind item (content nodes) (draw %draw))
(buffers:define-kind table (content nodes) (whole) (keymap table-keymap) (draw %draw))
(buffers:define-kind table-row (content nodes) (draw %draw))
(buffers:define-kind table-cell (isolating) (draw %draw))
(buffers:define-kind rule (content atom) (draw %draw))
(buffers:define-kind strong (inline) (draw %draw))
(buffers:define-kind emphasis (inline) (draw %draw))
(buffers:define-kind underline (inline) (draw %draw))
(buffers:define-kind strikethrough (inline) (draw %draw))
(buffers:define-kind code (inline) (draw %draw))
(buffers:define-kind image (content atom) (text %image-text) (draw %draw))
(ui:define-link link follow-link)

(define (%kind? node kind) (and node (eq? (document:node-kind node) kind)))

(define (%same-node? a b) (fx= (document:node-start a) (document:node-start b)))

(define (%children node)
  (let ([acc `()])
    (unless (document:atom? node)
      (document:for-each-child node (document:node-start node) (document:node-end node)
        (lambda (child at) (when (document:node? child) (set! acc (cons child acc))))))
    (reverse acc)))

(define (%holder doc node) (document:enclosing doc (document:node-start node)))

;; The row and table CELL stands in, or #f and #f: a datum can put a cell
;; anywhere.
(define (%row-and-table doc cell)
  (let* ([row (%holder doc cell)] [table (and row (%holder doc row))])
    (if (and (%kind? row `rich-text:table-row) (%kind? table `rich-text:table))
        (values row table)
        (values #f #f))))

(define (%cell-columns cell) (%columns (document:node-attribute cell `colspan #f)))

(define (%columns-before cell cells)
  (let loop ([cells cells] [n 0])
    (if (%same-node? (car cells) cell) n (loop (cdr cells) (fx+ n (%cell-columns (car cells)))))))

(define (%cell-at-column column cells)
  (let loop ([cells cells] [n 0])
    (let ([n (fx+ n (%cell-columns (car cells)))])
      (if (or (fx< column n) (null? (cdr cells))) (car cells) (loop (cdr cells) n)))))

(define (%header-row? row)
  (let ([cells (%children row)])
    (and (pair? cells) (for-all (lambda (cell) (%true? (document:node-attribute cell `header #f))) cells))))

(define (%rows-before row rows)
  (let loop ([rows rows] [acc `()])
    (if (%same-node? (car rows) row) (reverse acc) (loop (cdr rows) (cons (car rows) acc)))))

(define (describe-cell cell view)
  (unless (and (document:node? cell) (eq? (document:node-kind cell) `rich-text:table-cell))
    (assertion-violation `rich-text:describe-cell "not a table cell" cell))
  (unless (and (views:view? view) (views:buffer view))
    (assertion-violation `rich-text:describe-cell "not a view showing a buffer" view))
  (let ([doc (buffers:document (views:buffer view))])
    (let-values ([(row table) (%row-and-table doc cell)])
      (if (not row)
          (views:describe-line cell view)
          (let ([column (fx+ (%columns-before cell (%children row)) 1)])
            (if (%header-row? row)
                (format "header, column ~a" column)
                (format "row ~a, column ~a" (fx+ (length (remp %header-row? (%rows-before row (%children table)))) 1) column)))))))

(define (%cell-at doc p)
  (let loop ([n (document:enclosing doc p)])
    (cond
      [(not n) #f]
      [(and (%kind? n `rich-text:table-cell) (let-values ([(row table) (%row-and-table doc n)]) row)) n]
      [else (loop (%holder doc n))])))

(define (%row-line doc cell n)
  (let*-values ([(row table) (%row-and-table doc cell)]
                [(rows) (%children table)]
                [(r) (+ (length (%rows-before row rows)) n)])
    (cond
      [(< r 0) (+ (document:line doc (document:node-start table)) r)]
      [(>= r (length rows)) (+ (document:line doc (fx- (document:node-end table) 1)) (- r (length rows)))]
      [else
       (let* ([target (list-ref rows r)] [cells (%children target)])
         (document:line doc
           (document:node-start
             (if (null? cells)
                 target
                 (%cell-at-column (%columns-before cell (%children row)) cells)))))])))

(define (%check-count who n)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n)))

(define (%move-rows who n)
  (let ([view (views:current)])
    (unless (and view (views:buffer view))
      (assertion-violation who "no view showing a buffer is current"))
    (editing:move-cursors! who view n
      (lambda (c doc lo hi)
        (let* ([p (views:cursor-point c)] [cell (%cell-at doc p)])
          ((editing:line-motion-target view (if cell (- (%row-line doc cell n) (document:line doc p)) n)) c doc lo hi))))))

(commands:define-command (next-row [n (commands:prefix-number)])
  "Moves each cursor in a table cell to the cell in its column N rows down, or past the last row to the lines after the table, and each other cursor N lines down, as next-line does."
  (%check-count `rich-text:next-row n)
  (%move-rows `rich-text:next-row n))

(commands:define-command (previous-row [n (commands:prefix-number)])
  "Moves each cursor in a table cell to the cell in its column N rows up, or past the header to the lines before the table, and each other cursor N lines up, as previous-line does."
  (%check-count `rich-text:previous-row n)
  (%move-rows `rich-text:previous-row (- n)))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (rich-text highlight))
  (serve input emit receive make-highlight))

;; views gives the clients' ranges in no particular order; sorted, the
;; same ranges make an equal input, which is not sent again.
(define (%drawn-ranges buffer language data)
  (list-sort (lambda (a b) (or (fx< (car a) (car b)) (and (fx= (car a) (car b)) (fx< (cdr a) (cdr b)))))
    (apply append (map views:drawn-ranges (views:showing buffer)))))

(define highlighter
  (syntax-highlighting:make-highlighter %highlighter `(,syntax-highlighting:faces ,syntax-highlighting:embedded) %drawn-ranges))

(define (%input-changed! buffer)
  (when (exists (lambda (mode) (eq? (tables:ref syntax-highlighting:highlighters mode #f) highlighter)) (modes:ancestry (modes:major-mode buffer)))
    (syntax-highlighting:input-changed! buffer)))

(define (%drawn-ranges-changed view buffer) (%input-changed! buffer))

;; views does not tell of a drawn range that an edit alone moved or made
;; longer, as text that streams in does, and what it drew past the range
;; the job has would get no colours.
(define (%drawn-ranges-moved buffer edit) (%input-changed! buffer))

(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:after-edit %drawn-ranges-moved)
(keys:remap! table-keymap editing:next-line next-row)
(keys:remap! table-keymap editing:previous-line previous-row)
(tables:set! copied-kinds code-block)
(tables:set! views:position-describers code-block views:describe-line)
(tables:set! views:position-describers table-cell describe-cell)
(tables:set! web:stylesheets `rich-text "rich-text/rich-text.css")

(tables:set! commands:command-modes copy-block #t)
(for-each (lambda (command) (tables:set! commands:command-modes command `()))
  (list follow-link next-row previous-row))
