#!tuna
(plugin (houses list))
(import (houses city) (houses county) (houses fields) (houses filter) (houses helpers) (houses look) (houses store)
        (houses text) (houses zillow)
        (buffers) (document) (views) (modes) (header-line) (ui) (icons) (hooks) (options) (tables) (saved)
        (commands) (editing) (completion) (map) (web) (haml))

(define %name "*Houses*")

(define map-name "*Houses map*")

(tables:define-table keymap "Keys in the list of houses.")

(tables:define-table row-keymap "Clicks on a row of the list of houses.")

(tables:define-table heading-keymap "Clicks on a heading of the list of houses, whose part names the column.")

(tables:define-table tab-keymap "Clicks on the name of a view above the list of houses, whose part names the view.")

(tables:define-table look-keymap "Clicks on the button above the list of houses that looks for new homes.")

(tables:define-table filter-menu-keymap "Clicks on the button above the list of houses that opens the filter's menu.")

(tables:define-table columns-keymap "Clicks on the button above the list of houses that changes its columns.")

(tables:define-table menu-keymap "Clicks on the menu's button above the list of houses.")

(tables:define-table search-keymap "Clicks on the words above the list of houses that say what a look searches for.")

(tables:define-table filter-keymap "Keys while the filter takes text, before those of the list.")

(tables:define-table term-keymap "Clicks on a term of the filter, whose part is its place among the terms, or on the filter.")

(tables:define-table remove-term-keymap "Clicks on the cross of a term of the filter, whose part is its place among the terms.")

(tables:define-table map-keymap "Keys in the map beside the list of houses.")

(hooks:define-hook mode-hook "Called in the list of houses as its mode is set.")

(hooks:define-hook map-mode-hook "Called in the map beside the list of houses as its mode is set.")

(hooks:define-hook moved "Called with the home point has moved to in a view of the list of houses.")

(modes:define-major-mode mode (parent modes:special) (lighter "Houses") (keymap keymap) (hook mode-hook) (plugin-only #t))

(modes:define-major-mode map-mode (parent modes:special) (lighter "Map") (keymap map-keymap) (hook map-mode-hook)
  (plugin-only #t))

(define view-names '((new . "New") (changed . "Changed") (kept . "Kept") (rejected . "Rejected") (gone . "Gone")))

(saved:define-saved columns '(price beds baths sqft built garage days reduced other address)
  (lambda (v) (and (list? v) (for-all symbol? v))))

(saved:define-saved order '(price . #f) (lambda (v) (and (pair? v) (symbol? (car v)) (boolean? (cdr v)))))

(saved:define-saved current-view 'new (lambda (v) (and (assq v view-names) #t)))

(saved:define-saved kept-filter "" string?)

(saved:define-saved map-ground 'streets (lambda (v) (and (memq v '(streets aerial)) #t)))

(saved:define-saved map-layers '() (lambda (v) (and (list? v) (for-all symbol? v))))

(define %homes '())
(define %fields '())
(define %shown '())
(define %column #f)
(define %filtering? #f)
(define %filter-before "")
;; Where each view was when typing began: its view, the key and offset of
;; point, and the key of the row at its top.
(define %places-before '())
(define %filtered-by "")
(define %matcher (lambda (home) #t))
(define %filter-problem #f)
(define %outcome #f)

(define (buffer) "Returns the buffer *Houses*, or #f." (buffers:find %name))

(define (homes) "Returns the homes the list shows, in its order." %shown)

(define (fields) "Returns the fields there are, as of the last read." %fields)

(define (field name)
  "Returns the field called NAME, or #f."
  (find (lambda (f) (eq? (houses/fields:field-name f) name)) %fields))

(define (%columns-shown) (filter values (map field (columns))))

;; New holds only what the search asks for, so homes of a wider search of
;; before are left out; what you have decided on stays.
(define (%in-view? home view)
  (and (eq? (houses/store:home-view home) view)
       (or (not (eq? view 'new))
           (houses/zillow:inside? (houses/zillow:current-search) (houses/store:home-region home)
             (houses/store:home-type home) (houses/store:home-price home)))))

(define (view-homes)
  "Returns the homes of the view shown, before the filter."
  (filter (lambda (h) (%in-view? h (current-view))) %homes))

(define (%count view) (length (filter (lambda (h) (%in-view? h view)) %homes)))

(define (%joined words)
  (if (null? words)
      ""
      (fold-left (lambda (text word) (string-append text " " word)) (car words) (cdr words))))

;; While the filter takes text, its last term is half typed while it has no
;; value yet, or one that something offered starts with, and is then left
;; out without a word.
(define (%half? word)
  (let-values ([(not? name operator value) (houses/filter:term-parts word)])
    (and operator
         (or (string=? value "")
             (let-values ([(start found) (houses/filter:completions word %fields (view-homes) (lambda (h) #t))])
               (let ([part (substring word start (string-length word))])
                 (exists (lambda (offer)
                           (let ([text (car offer)])
                             (and (>= (string-length text) (string-length part))
                                  (string-ci=? part (substring text 0 (string-length part))))))
                   found)))))))

(define (%match text)
  (guard (c [(error? c)
             (let* ([words (houses/filter:terms text)]
                    [before (and %filtering? (pair? words) (list-head words (- (length words) 1)))])
               (set! %filter-problem (reason c))
               (when before
                 (guard (c [(error? c) (void)])
                   (set! %matcher (houses/filter:matcher (%joined before) %fields))
                   (when (%half? (car (reverse words))) (set! %filter-problem #f)))))])
    (set! %matcher (houses/filter:matcher text %fields))
    (set! %filter-problem #f)))

(define (%ordered homes)
  (let ([by (or (field (car (order))) (field 'price))])
    (if (cdr (order))
        (houses/filter:sorted-descending homes by)
        (houses/filter:sorted homes by))))

(define (%refuse node edit) #f)

;; A line break would hide what is before it.
(define (%filter-edit? node edit)
  (and %filtering?
       (let ([doc (buffers:piece-document (buffers:edit-inserted edit))]) (= 1 (document:line doc (document:length doc))))))

(define (%attribute node key) (document:node-attribute node key #f))

(define (%root b) (document:token (buffers:document b) 0))

(define (%children b)
  (let ([root (%root b)] [found '()])
    (document:for-each-child root (fx+ (document:node-start root) 1) (fx- (document:node-end root) 1)
      (lambda (child at) (when (document:node? child) (set! found (cons child found)))))
    (reverse found)))

(define (%key node) (%attribute node 'key))

(define (%row? node) (fixnum? (%key node)))

(define (%child-keyed children key) (find (lambda (n) (equal? key (%key n))) children))

(define (%child-at children point) (find (lambda (n) (fx< point (document:node-end n))) children))

(define (filter-range b)
  "Returns the start and end of the filter's text in the list B, as a pair, or #f."
  (let ([line (%child-keyed (%children b) 'filter)])
    (and line
         (let ([text (document:token (buffers:document b) (fx+ (document:node-start line) 1))])
           (cons (fx+ (document:node-start text) 1) (fx- (document:node-end text) 1))))))

(define (filter-text)
  "Returns what the list is filtered by, or the empty text."
  (let* ([b (buffer)] [range (and b (filter-range b))])
    (if range (buffers:text-between (buffers:document b) (car range) (cdr range)) "")))

;; A mark asks every keymap what a click does, so the rows of a draw share
;; theirs.
(define %row-mark (make-thread-parameter #f))

(define (%draw-row node view)
  (let ([point (views:point view)])
    (haml (:li.houses-row ([data-gone (and (%attribute node 'gone) "true")]
                           [data-map-point (number->string (%attribute node 'key))]
                           [aria-current (and (fx< (document:node-start node) point (document:node-end node)) "true")]
                           [data-tuna-at (or (%row-mark) (views:keymap-mark row-keymap))])
            (views:draw-children view node)))))

(define (%draw-cell node view)
  (haml (:span.houses-cell ([data-column (symbol->string (%attribute node 'column))] [data-label (%attribute node 'label)]
                            [data-unknown (and (%attribute node 'unknown) "true")]
                            [data-end (and (%attribute node 'end) "true")] [title (%attribute node 'whole)])
          (views:draw-children view node))))

(define (%draw-mark node view)
  (haml (:span ([class (string-append "houses-" (symbol->string (%attribute node 'mark)))]
                [data-trend (let ([trend (%attribute node 'trend)]) (and trend (symbol->string trend)))])
          (views:draw-children view node))))

(define (%draw-status node view)
  (haml (:li.houses-note ([data-problem (and (%attribute node 'problem) "true")] [data-status (and (%attribute node 'status) "true")])
          (views:draw-children view node))))

(define (%draw-empty node view)
  (haml (:li.houses-empty
          (:p (views:draw-children view node))
          (when (%attribute node 'look)
            (:button.ui-button ([type "button"] [tabindex "-1"]
                                [data-tuna-at (views:keymap-mark look-keymap)])
              "Look  g")))))

(define (%draw-filter-text node view) (haml (:span.houses-filter-text (views:draw-children view node))))

(define (%sort-direction name)
  (and (eq? name (car (order))) (if (cdr (order)) "descending" "ascending")))

(define (%draw-heading f)
  (let* ([name (houses/fields:field-name f)] [label (houses/fields:field-label f)] [sorted (%sort-direction name)])
    (haml (:button.houses-heading ([type "button"] [tabindex "-1"] [data-column (symbol->string name)]
                                   [data-end (and (memq (houses/fields:field-kind f) '(number money percent)) "true")]
                                   [title (if sorted "Reverse the order  s" (string-append "Sort by " label "  s"))]
                                   [aria-sort sorted]
                                   [data-tuna-at (views:keymap-mark heading-keymap (symbol->string name))])
            label (when sorted (icons:icon (if (cdr (order)) 'arrow-down 'arrow-up) (if (cdr (order)) "↓" "↑")))))))

(define (%count-shown) (format "~a of ~a" (length %shown) (length (view-homes))))

(define (%terms-line)
  (let ([words (houses/filter:terms (filter-text))])
    (haml (:div.houses-terms
            (let loop ([words words] [i 0] [drawn '()])
              (if (null? words)
                  (reverse drawn)
                  (loop (cdr words) (+ i 1)
                    (cons (haml (:span.houses-term
                                  (:button ([type "button"] [tabindex "-1"] [title "Edit the filter  /"]
                                            [data-tuna-at (views:keymap-mark term-keymap (number->string i))])
                                    (car words))
                                  (:button ([type "button"] [tabindex "-1"] [aria-label "Remove this term"] [title "Remove this term"]
                                            [data-tuna-at (views:keymap-mark remove-term-keymap (number->string i))])
                                    (icons:icon 'close "×"))))
                      drawn))))
            (:button.houses-filter-hint ([type "button"] [tabindex "-1"] [title "Filter the homes  /"]
                                         [data-tuna-at (views:keymap-mark term-keymap "end")])
              (if (null? words) "Filter  /" "+"))
            (:span.houses-count (%count-shown))))))

(define (%template left-out)
  (let ([shown (remp (lambda (f) (memq (houses/fields:field-name f) left-out)) (%columns-shown))])
    (apply string-append
      (append (map (lambda (f) (string-append (%width f) " ")) shown)
        (if (exists (lambda (f) (eq? (houses/fields:field-name f) 'address)) shown) '() '("minmax(0, 1fr)"))))))

;; A narrow list leaves out the later of the first columns, which the style
;; sheet chooses among these by its width.
(define (%template-style)
  (format "--houses-columns: ~a; --houses-columns-narrow: ~a; --houses-columns-narrower: ~a"
    (%template '()) (%template '(other)) (%template '(other reduced))))

;; Widths are in ch, so that a column holds as many figures at any text
;; size; a heading of the user's own may be a sentence.
(define (%width f)
  (let* ([name (houses/fields:field-name f)]
         ;; The sorted column's arrow needs room beside its name.
         [label (min 20 (+ (string-length (houses/fields:field-label f)) (if (%sort-direction name) 2 0)))]
         [kind (houses/fields:field-kind f)]
         [ch (lambda (n) (format "~ach" (max n label)))]
         ;; Words are cut short before the list has to scroll sideways.
         [words (lambda (n) (format "minmax(6ch, ~ach)" (max n label)))])
    (case name
      [(address) "minmax(16ch, 2fr)"]
      [(other) "minmax(3ch, 1fr)"]
      [(garage) (ch 13)]
      [(price) (ch (if (eq? (current-view) 'changed) 20 8))]
      [(beds baths) (ch 2.5)]
      [(sqft days) (ch 5)]
      [(built reduced) (ch 4)]
      [else (cond
              [(eq? (houses/fields:field-source f) 'user) (words (min 14 label))]
              [(vector? kind) (words 9)]
              [(eq? kind 'text) (words 13)]
              [else (ch 8)])])))

(define (%column-headings)
  (haml (:div.houses-columns ([style (%template-style)]) (map %draw-heading (%columns-shown)))))

;; Views draws only the lines near what shows, so the terms and the columns'
;; names stand over the view, not in the list. While the filter takes text
;; they are in the list, at its top, where the text is.
(define (%draw-filter node view)
  (if %filtering?
      (haml (:li.houses-top
              (:div.houses-terms ([data-editing "true"])
                (:span.houses-filter-field (icons:icon 'search "/") (views:draw-children view node))
                (:span.houses-count (%attribute node 'count)))
              (%column-headings)))
      (haml (:li.houses-filter-text-hidden (views:draw-children view node)))))

(define (%heads? view) (and (eq? (views:buffer view) (buffer)) (not %filtering?)))

(define (%show-terms view) (and (%heads? view) (%terms-line)))

(define (%show-headings view) (and (%heads? view) (%column-headings)))

(define (%draw-list node view)
  (haml (:ul.ui-list.houses-list ([style (%template-style)])
          ;; The cell the keys are at, on the row of point.
          (when %column
            (:style (format ".houses-row[aria-current] [data-column=\"~a\"] { outline: var(--tuna-border-width-2) solid var(--tuna-focus); outline-offset: -1px; }"
                      %column)))
          (parameterize ([%row-mark (views:keymap-mark row-keymap)])
            (views:draw-children view node)))))

(buffers:define-kind %list (content nodes) (consent %refuse) (draw %draw-list))
(buffers:define-kind %row (whole) (consent %refuse) (draw %draw-row))
(buffers:define-kind %cell (inline) (draw %draw-cell))
(buffers:define-kind %mark (inline) (draw %draw-mark))
(buffers:define-kind %status (whole) (consent %refuse) (draw %draw-status))
(buffers:define-kind %empty (whole) (consent %refuse) (draw %draw-empty))
(buffers:define-kind %filter (whole) (stops children) (consent %refuse) (draw %draw-filter))
(buffers:define-kind %filter-text (inline) (consent %filter-edit?) (draw %draw-filter-text))

(define (%marked mark trend text) (%mark (list (cons 'mark mark) (cons 'trend trend)) text))

(define (%garage-text home f)
  (let ([garage (houses/text:value f home)]
        [area (field 'garage-area)])
    ;; The county's area is of the garage the county saw.
    (if (and area (not (houses/store:home-garage home)) (real? ((houses/fields:field-value area) home)))
        (string-append garage " " (houses/text:value area home))
        garage)))

(define (%price-content home f)
  (let ([price (houses/text:value f home)]
        [trend (houses/text:trend home)])
    (if trend
        (list (if (eq? (current-view) 'changed)
                  (%marked 'was #f (string-append (houses/text:money (houses/store:home-was-price home)) " → "))
                  "")
          price (%marked 'trend trend (if (eq? trend 'down) " ↓" " ↑")))
        (list price))))

(define (%about home)
  (let ([status (houses/store:home-status home)]
        [was (houses/store:home-was-status home)]
        [notes (houses/store:home-notes home)])
    (append
      (if (string=? status "active") '() (list " " (%marked 'tag #f (houses/text:status-words status))))
      (if (and (eq? (current-view) 'changed) (not (string=? status was)))
          (list " " (%marked 'was #f (string-append "was " (houses/text:status-words was))))
          '())
      (if (null? notes) '() (list " " (%marked 'comment #f (houses/text:one-line (cadr (car (reverse notes))))))))))

(define (%cell-datum home f)
  (let* ([name (houses/fields:field-name f)]
         [text (let ([text (case name
                             [(garage) (%garage-text home f)]
                             [else (houses/text:value f home)])])
                 (if (and (memq name '(garage other)) (string=? text "-")) "none" text))])
    (apply %cell
      (list (cons 'column name) (cons 'label (houses/fields:field-label f))
            (cons 'unknown (and (member text '("?" "-" "none" "no")) #t))
            ;; A narrow column cuts words short, a building's size among them.
            (cons 'whole (and (eq? (houses/fields:field-kind f) 'text) (houses/text:one-line text)))
            (cons 'end (and (memq (houses/fields:field-kind f) '(number money percent)) #t)))
      (append
        (case name
          [(price) (%price-content home f)]
          [(address) (cons (houses/text:one-line text) (%about home))]
          [else (list (houses/text:one-line text))])
        (list "\t")))))

(define (%row-datum home shown)
  (apply %row
    (list (cons 'key (houses/store:home-zpid home))
          (cons 'gone (string=? (houses/store:home-status home) "not listed")))
    (append
      (map (lambda (f) (%cell-datum home f)) shown)
      (if (exists (lambda (f) (eq? (houses/fields:field-name f) 'address)) shown)
          '()
          (list (apply %cell '((column . about)) (%about home))))
      (list "\n"))))

(define (%note key text . attributes)
  (%status (cons (cons 'key key) attributes) text "\n"))

(define (%last-seen)
  (fold-left (lambda (last h) (max last (houses/store:home-last-seen h))) 0 %homes))

(define (%summary)
  (let* ([o (car %outcome)] [at (houses/text:moment (cdr %outcome))] [found (houses/look:outcome-found o)])
    (cond
      [found
       (format "~a: ~a homes, ~a new, ~a changed, ~a not in the search~a" at found (houses/look:outcome-new o)
         (houses/look:outcome-different o) (houses/look:outcome-gone o)
         (if (houses/look:outcome-whole? o) "" "; Zillow did not return them all, so none were marked as gone"))]
      [(null? (houses/look:outcome-failures o)) (format "~a: the county file is downloaded" at)]
      [else (format "~a: failed" at)])))

(define (status)
  "Returns what the look or county fetch is doing, what the last one of this run came to, or when the last look was; #f before any."
  (cond
    [(houses/look:running)]
    [%outcome (%summary)]
    [(null? %homes) #f]
    [else (string-append "Last look " (houses/text:moment (%last-seen)))]))

(define (%empty-datum)
  (define (say text look?) (%empty (list (cons 'key 'empty) (cons 'look look?)) text "\n"))
  (cond
    [(pair? %homes)
     (let ([view (cdr (assq (current-view) view-names))])
       (if (zero? (%count (current-view)))
           (say (format "No home is in ~a." view) (eq? (current-view) 'new))
           (say (format "No home in ~a matches the filter. Take a term off above, or press K to clear it." view) #f)))]
    [(houses/county:ready?) (say "No homes yet." (not (houses/look:running)))]
    [else (say "No homes yet. The first look also downloads the county's 292 MB file." (not (houses/look:running)))]))

(define (%filter-datum text)
  (%filter (list (cons 'key 'filter)
                 (cons 'count (format "~a of ~a" (length %shown) (length (view-homes))))
                 ;; What the head of the list is drawn from, so a change draws it again.
                 (cons 'drawn (format "~s" (list %filtering? (columns) (order) (current-view)))))
    (%filter-text '() text) "\n"))

(define (%datums)
  (append
    (list (%filter-datum (filter-text)))
    (if %filter-problem (list (%note 'problem %filter-problem (cons 'problem #t))) '())
    (cond
      [(houses/look:running) => (lambda (stage) (list (%note 'status stage (cons 'status #t))))]
      [%outcome (list (%note 'status (%summary) (cons 'status #t)))]
      [else '()])
    (if %outcome
        (let loop ([failures (houses/look:outcome-failures (car %outcome))] [i 0])
          (if (null? failures)
              '()
              (cons (%note (format "failure-~a" i) (string-append "Failed: " (houses/text:one-line (car failures))) (cons 'problem #t))
                (loop (cdr failures) (+ i 1)))))
        '())
    (if (null? %shown)
        (list (%empty-datum))
        (let ([shown (%columns-shown)])
          (map (lambda (home) (%row-datum home shown)) %shown)))))

(define (%place-in node offset) (fxmin (fx+ (document:node-start node) offset) (fx- (document:node-end node) 2)))

(define (%go-to! view node offset) (views:set-point! view (%place-in node offset)))

(define (%index-of node nodes)
  (let loop ([rest nodes] [i 0])
    (cond
      [(null? rest) #f]
      [(eq? (car rest) node) i]
      [else (loop (cdr rest) (+ i 1))])))

(define (%places b)
  (let* ([children (%children b)] [rows (filter %row? children)])
    (map (lambda (view)
           (let* ([point (views:point view)] [node (%child-at children point)] [row? (and node (%row? node))])
             (list view (and node (%key node)) (if node (fxmax 1 (fx- point (document:node-start node))) 1)
               (and row? (%index-of node rows)))))
      (views:showing b))))

(define (%restore-places! b places)
  (let* ([children (%children b)] [rows (filter %row? children)])
    (for-each
      (lambda (place)
        (let* ([view (car place)] [key (cadr place)] [same (%child-keyed children key)] [index (cadddr place)])
          (cond
            [same (unless (fx< (document:node-start same) (views:point view) (document:node-end same))
                    (%go-to! view same (caddr place)))]
            [(null? rows) (%go-to! view (car (reverse children)) 1)]
            [else (%go-to! view (list-ref rows (min (or index 0) (- (length rows) 1))) 1)])))
      places)))

(define %map #f)

;; The layers published, each (name file-time . path).
(define %published '())

(define (%published-layer name)
  (let ([file (houses/city:layer-file name)])
    (and (file-exists? file)
         (let ([at (time-second (file-modification-time file))] [had (assq name %published)])
           (if (and had (= (cadr had) at))
               (cddr had)
               (let ([path (web:publish! (call-with-port (open-file-input-port file) get-bytevector-all)
                             "application/geo+json" #f)])
                 (when had (web:withdraw! (cddr had)))
                 (set! %published (cons (cons* name at path) (remp (lambda (e) (eq? (car e) name)) %published)))
                 path))))))

(define (%layers)
  (filter values
    (list
      (let ([path (%published-layer 'flood)])
        (and path (map:layer 'flood "Flood zones" path "FEMA, City of Spokane" "FloodCode"
                    (list (map:paint 'blue 0.55 "100-year flood" '("A" "AE" "AH"))
                          (map:paint 'teal 0.55 "500-year" '("X"))))))
      (let ([path (%published-layer 'zoning)])
        (and path (map:layer 'zoning "Zoning" path "City of Spokane" "ZoneGen"
                    (list (map:paint 'green 0.35 "houses" '("Low Density Residential" "Residential Agricultural"))
                          (map:paint 'amber 0.35 "apartments" '("Medium Density Residential" "High Density Residential"))
                          (map:paint 'purple 0.35 "industry" '("Industrial"))
                          (map:paint 'red 0.25 "shops, offices" #f))))))))

(define (%update-layers!)
  (when %map
    (map:set-layers! %map (%layers)
      '((streets . "A street map") (aerial . "Photos from above, by Esri")
        (flood . "The city's flood zones") (zoning . "The city's zoning")))
    (map:set-ground! %map (map-ground))
    (map:show-layers! %map (map-layers))))

(define %homes-at (make-weak-eq-hashtable))

(define %selected #f)
(define %mapped-any? #f)

(define (%update-map!)
  (when %map
    (let* ([price (field 'price)]
           [points (filter values
                     (map (lambda (home)
                            (let ([place (houses/store:home-place home)])
                              (and place
                                   (list (car place) (cdr place) (houses/text:value price home) (houses/store:home-zpid home)))))
                       %shown))])
      (map:set-points! %map points)
      ;; A map that had no point shows the world, and does not fit itself again.
      (when (and (not %mapped-any?) (pair? points)) (map:refit! %map))
      (set! %mapped-any? (pair? points)))
    (map:select-point! %map %selected)))

(define (%select-on-map! home)
  (let ([zpid (and home (houses/store:home-zpid home))])
    (unless (eqv? zpid %selected)
      (set! %selected zpid)
      (when %map
        (map:select-point! %map zpid)
        (let ([place (and home (houses/store:home-place home))])
          (when place (map:pan-to! %map place)))))))

(define (shown-map)
  "Returns the map beside the list. Raises when there is none."
  (or %map (errorf 'houses "No map is shown")))

(define (%write! b)
  (set! %filtered-by (filter-text))
  (%match %filtered-by)
  (set! %shown (%ordered (filter %matcher (view-homes))))
  (let ([places (%places b)])
    (buffers:with-read-only-inhibited b (buffers:reconcile! b (%root b) (%datums)))
    (%restore-places! b places))
  (%update-map!))

(define (%show-first! b)
  (let* ([children (%children b)]
         [row (or (find %row? children) (car (reverse children)))])
    (for-each (lambda (view) (%go-to! view row 1) (views:place! view 1 'start)) (views:showing b))))

(define (redraw!)
  "Writes the list again from the homes as last read."
  (let ([b (buffer)])
    (when b (%write! b))))

(define (refresh!)
  "Reads the homes again and shows them."
  (let ([b (buffer)])
    (when b
      (set! %homes (houses/store:homes))
      (set! %fields (houses/fields:all-fields))
      (%write! b))))

(define (open!)
  "Returns the buffer *Houses*, made if there is none."
  (or (buffer)
      (let ([b (buffers:make %name (%list '() (%filter (list (cons 'key 'filter) (cons 'count "") (cons 'drawn ""))
                                                 (%filter-text '() (kept-filter)) "\n")))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        (set! %filtering? #f)
        (set! %filtered-by "")
        (refresh!)
        (%show-first! b)
        b)))

(define (%draw-map-root node view) (haml (:div.houses-map (views:draw-children view node))))

(buffers:define-kind %map-root (content nodes) (consent %refuse) (draw %draw-map-root))

(define (map-buffer)
  "Returns the buffer *Houses map*, made if there is none, with a point for each home the list shows."
  (or (buffers:find map-name)
      (let ([b (buffers:make map-name (%map-root '()))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode map-mode b)
        (set! %map (map:make b))
        (map:set-follows! %map #t)
        (set! %mapped-any? #f)
        (buffers:splice! b 1 1 (document:from-datum (map:atom %map)))
        (buffers:set-read-only! b #t)
        (%update-layers!)
        (%update-map!)
        b)))

(define (%check-view who view)
  (unless (and (views:view? view) (buffer) (eq? (views:buffer view) (buffer)))
    (assertion-violation who "not a view of the list" view)))

(define (home-at view)
  "Returns the home of the row that VIEW's point is in, or #f."
  (%check-view 'houses/list:home-at view)
  (let ([node (%child-at (%children (buffer)) (views:point view))])
    (and node (%row? node) (find (lambda (h) (eqv? (%key node) (houses/store:home-zpid h))) %shown))))

(define (%cells row)
  (let ([doc (buffers:document (buffer))] [found '()])
    (document:for-each-child row (fx+ (document:node-start row) 1) (fx- (document:node-end row) 1)
      (lambda (child at) (when (and (document:node? child) (%attribute child 'column)) (set! found (cons child found)))))
    (reverse found)))

(define (cell-position view name)
  "Returns where the cell of the column NAME begins in the row of VIEW's point, or that of the row."
  (let ([row (%child-at (%children (buffer)) (views:point view))])
    (if (and row (%row? row))
        (cond
          [(find (lambda (cell) (eq? name (%attribute cell 'column))) (%cells row)) => (lambda (cell) (fx+ (document:node-start cell) 1))]
          [else (%place-in row 1)])
        (views:point view))))

(define (column-at position)
  "Returns the column of the cell at POSITION in the list, or #f."
  (let ([row (%child-at (%children (buffer)) position)])
    (and row (%row? row)
         (let ([cell (find (lambda (cell) (and (fx<= (document:node-start cell) position) (fx< position (document:node-end cell))))
                       (%cells row))])
           (and cell (not (eq? 'about (%attribute cell 'column))) (%attribute cell 'column))))))

(define (position zpid)
  "Returns how many rows are above the home of ZPID, or #f when the list leaves it out."
  (let loop ([rest %shown] [i 0])
    (cond
      [(null? rest) #f]
      [(eqv? zpid (houses/store:home-zpid (car rest))) i]
      [else (loop (cdr rest) (+ i 1))])))

(define (after zpid)
  "Returns the home the list shows below that of ZPID, else the one above it, else #f."
  (let ([i (position zpid)] [n (length %shown)])
    (and i (> n 1) (list-ref %shown (if (< (+ i 1) n) (+ i 1) (- i 1))))))

(define (at i)
  "Returns the home the list shows at position I, or #f."
  (and (< -1 i (length %shown)) (list-ref %shown i)))

;; A view goes back to a buffer where it left it, whatever the buffer's
;; last point, so a view that will come back to the list, or a list no
;; view shows, is shown it for the moment.
(define (select! zpid view)
  "Puts point on the row of ZPID, if it is there, in every view of the list and in VIEW for when it goes back to the list, and marks its home on the map."
  (let* ([b (buffer)] [row (and b (%child-keyed (%children b) zpid))])
    (when row
      (let ([showing (views:showing b)] [previous (views:previous-buffers view)])
        (for-each (lambda (view) (%go-to! view row 1)) showing)
        (when (and (not (memq view showing))
                   (or (null? showing) (and (pair? previous) (eq? (car previous) b))))
          (let ([shown (views:buffer view)])
            (views:set-buffer! view b)
            (%go-to! view row 1)
            (when shown (views:set-buffer! view shown)))))
      (let ([home (find (lambda (h) (eqv? zpid (houses/store:home-zpid h))) %shown)])
        (%select-on-map! home)
        (when home (moved home))))))

(define (show-view! view)
  "Shows the homes of VIEW: new, changed, kept, rejected or gone."
  (unless (assq view view-names) (assertion-violation 'houses/list:show-view! "not a view of the homes" view))
  (saved:set! current-view view)
  (let ([b (buffer)])
    (when b
      (%write! b)
      (%show-first! b))))

(define (%sort! name descending?)
  (saved:set! order (cons name descending?))
  (let ([b (buffer)])
    (when b
      (%write! b)
      (%show-first! b))))

(define (sort! name)
  "Sorts the list by the column NAME, from the least up."
  (%sort! name #f))

(define (sort-descending! name)
  "Sorts the list by the column NAME, from the greatest down."
  (%sort! name #t))

(define (set-columns! names)
  "Shows the columns NAMES, in their order."
  (saved:set! columns names)
  (redraw!))

(define (column)
  "Returns the column the keys are at, or #f."
  (and (memq %column (columns)) %column))

(define (set-column! name)
  "Puts the keys at the column NAME."
  (set! %column name)
  (redraw!))

(define (move-column! step)
  "Puts the keys at the column STEP to the right of the one they are at, or the first."
  (let ([shown (columns)])
    (unless (null? shown)
      (let ([i (cond [(memq %column shown) => (lambda (rest) (- (length shown) (length rest)))] [else #f])])
        (set-column! (list-ref shown (if i (max 0 (min (- (length shown) 1) (+ i step))) 0)))
        ;; Point moving is what has the view scroll, sideways to the column's cell.
        (let ([view (views:current)])
          (when (and view (eq? (views:buffer view) (buffer)))
            (views:set-point! view (cell-position view %column))))))))

(define (%column-range view)
  (let* ([row (%child-at (%children (buffer)) (views:point view))]
         [cell (and row (%row? row) (find (lambda (cell) (eq? (column) (%attribute cell 'column))) (%cells row)))])
    (and cell (cons (fx+ (document:node-start cell) 1) (fx- (document:node-end cell) 1)))))

(modes:define-minor-mode takes-filter? "Whether the filter of the list of houses takes text."
  (state () (and %filtering? (eq? (buffers:current) (buffer))))
  (depth -10)
  (keymap filter-keymap))

;; The row to put at the view's top again is the first one wholly in it, or
;; that of point where point is above it and in sight: the list's first line
;; has no height, so the first whole row can be the one past the first.
(define (%place-of view)
  (let* ([b (buffer)] [children (%children b)]
         [edges (views:edges view (web:current-client))]
         [start (%child-at children (views:edges-start edges))]
         ;; No page has said which row is first where none shows the view.
         [first (%child-at children (or (views:edges-first edges) (views:edges-start edges)))]
         [point (views:point view)]
         [node (%child-at children point)]
         [top (if (and node start first
                       (fx<= (document:node-start start) (document:node-start node) (document:node-start first)))
                  node
                  first)])
    (list view (and node (%key node)) (if node (fxmax 1 (fx- point (document:node-start node))) 1)
      (and top (%key top)))))

(define (start-filter!)
  "Takes text to filter the list by."
  (let ([b (buffer)])
    (unless %filtering?
      (set! %filter-before (filter-text))
      (set! %places-before (map %place-of (views:showing b))))
    (set! %filtering? #t)
    ;; A wheel would else take point out of the filter, and typing with it.
    (buffers:with-buffer b (options:set-local! views:cursor-visible #t views:hand-scroll-moves-point #f))
    (buffers:set-read-only! b #f)
    (%write! b)
    (let ([end (cdr (filter-range b))])
      (for-each (lambda (view) (views:set-point! view end) (views:place! view 1 'start)) (views:showing b)))))

(define (%splice-filter! b text)
  (let ([range (filter-range b)])
    (when range
      (buffers:with-read-only-inhibited b
        (buffers:splice! b (car range) (cdr range) (document:from-utf8 (string->utf8 text)))))))

(define (set-filter! text)
  "Filters the list by TEXT, and keeps it."
  (let ([b (buffer)])
    (when b
      (%splice-filter! b text)
      (saved:set! kept-filter text)
      (%write! b)
      (%show-first! b))))

(define (leave-filter!)
  "Keeps what was typed and stops taking text, leaving point where it is."
  (let ([b (buffer)])
    (when %filtering?
      (set! %filtering? #f)
      (buffers:with-buffer b (options:set-local! views:cursor-visible #f views:hand-scroll-moves-point #t))
      (buffers:set-read-only! b #t)
      (saved:set! kept-filter (filter-text))
      (%write! b))))

(define (end-filter!)
  "Keeps what was typed, stops taking text and shows the first home."
  (leave-filter!)
  (%show-first! (buffer)))

(define (cancel-filter!)
  "Puts back the filter from before typing, and each view of the list where it was."
  (let ([b (buffer)])
    (%splice-filter! b %filter-before)
    (leave-filter!)
    (let ([children (%children b)] [showing (views:showing b)])
      (for-each
        (lambda (place)
          (let* ([view (car place)] [row (%child-keyed children (cadr place))] [top (%child-keyed children (cadddr place))])
            (when (memq view showing)
              (when row (%go-to! view row (caddr place)))
              (when top (views:place! view (fx+ (document:node-start top) 1) 'start)))))
        %places-before))))

(define (terms)
  "Returns the terms of the filter."
  (houses/filter:terms (filter-text)))

(define (remove-term! i)
  "Takes the term at I, counted from 0, out of the filter."
  (let ([words (terms)])
    (set-filter! (%joined (let loop ([words words] [j 0])
                            (cond
                              [(null? words) '()]
                              [(= i j) (cdr words)]
                              [else (cons (car words) (loop (cdr words) (+ j 1)))]))))))

;; The part of the word at point being typed is completed, so its column's
;; values are offered after the operator.
(define (%offers word others)
  (let-values ([(start found) (houses/filter:completions word %fields (view-homes) others)])
    (values start
      (map (lambda (offer)
             (let* ([f (and (= start (if (and (> (string-length word) 0) (char=? (string-ref word 0) #\!)) 1 0))
                            (field (string->symbol (car offer))))]
                    [text (if (and f (let ([kind (houses/fields:field-kind f)]) (or (vector? kind) (eq? kind 'text))))
                              (string-append (car offer) ":")
                              (car offer))])
               (vector text text (cdr offer))))
        found))))

(define (%filter-source others)
  (completion:source
    (candidates (lambda (kept)
                  (let-values ([(start found) (%offers kept others)])
                    (list->vector
                      (map (lambda (c) (vector (vector-ref c 0) (string-append (substring kept 0 start) (vector-ref c 1)) (vector-ref c 2)))
                        found)))))
    (split (lambda (text) (let-values ([(start found) (%offers text others)]) start)))
    (in-order)
    (category 'houses-filter)))

(define (%filter-region)
  (let ([b (buffer)] [view (views:current)])
    (and %filtering? b view (eq? (views:buffer view) b)
         (let ([range (filter-range b)] [point (views:point view)])
           (and range (<= (car range) point (cdr range))
                (let* ([text (filter-text)]
                       [at (- point (car range))]
                       [start (houses/filter:word-start text at)]
                       [other (%joined (houses/filter:terms (string-append (substring text 0 start) " "
                                                              (substring text at (string-length text)))))]
                       [others (guard (c [(error? c) (lambda (h) #t)]) (houses/filter:matcher other %fields))])
                  (completion:region (+ (car range) start) point (list (%filter-source others)))))))))

(define (%annotator session)
  (lambda (value details) (if details (list (cons 'shadow details)) '())))

(define (%after-command command)
  (when (and %filtering? (eq? (buffers:current) (buffer))
             (memq command (list editing:self-insert editing:delete-backward-char))
             (not (completion:current-session)))
    (completion:start-at-point 0)))

;; A raise here would skip the advice inside, which draws every client.
(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
    (let ([b (buffer)])
      (when b
        (when (and %filtering? (not (string=? %filtered-by (filter-text)))) (%write! b))
        ;; No view is current here, so the one whose point moved is told from
        ;; the other views of the list by the home each was at.
        (for-each
          (lambda (view)
            (let* ([home (home-at view)] [zpid (and home (houses/store:home-zpid home))])
              (unless (eqv? zpid (eq-hashtable-ref %homes-at view #f))
                (eq-hashtable-set! %homes-at view zpid)
                (when home
                  ;; Typing goes to the filter, which point has left.
                  (leave-filter!)
                  (%select-on-map! home)
                  (moved home)))))
          (views:showing b)))))
  (ended))

(define (%pressed m key posn)
  (when (and (eq? m %map) (buffer))
    (for-each (lambda (view) (select! key view)) (views:showing (buffer)))))

(define (%switched m)
  (when (eq? m %map)
    (saved:set! map-ground (map:ground m))
    (saved:set! map-layers (map:shown-layers m))))

(define (%killed b)
  (cond
    [(string=? %name (buffers:name b)) (set! %filtering? #f)]
    [(string=? map-name (buffers:name b)) (set! %map #f) (set! %selected #f)]))

(define (%search-words)
  (let* ([search (houses/zillow:current-search)]
         [place (houses/zillow:search-region search)]
         [short (let loop ([i 0])
                  (cond [(= i (string-length place)) place]
                        [(char=? (string-ref place i) #\,) (substring place 0 i)]
                        [else (loop (+ i 1))]))]
         [low (houses/zillow:search-lowest search)]
         [high (houses/zillow:search-highest search)])
    (string-append short
      (cond
        [(and low high) (format ", ~a to ~a" (houses/text:money low) (houses/text:money high))]
        [high (string-append ", up to " (houses/text:money high))]
        [low (string-append ", from " (houses/text:money low))]
        [else ""]))))

(define (%button clicks icon title key)
  (haml (:button.ui-action ([type "button"] [tabindex "-1"] [aria-label title] [title (string-append title "  " key)]
                            [data-tuna-at (views:keymap-mark clicks)])
          (icons:icon icon key))))

(define (%show-bar view)
  (and (eq? (views:buffer view) (buffer))
       (haml (:span.houses-bar
               (:span.houses-tabs
                 (map (lambda (entry)
                        (haml (:button.houses-tab ([type "button"] [tabindex "-1"]
                                                   [aria-current (and (eq? (car entry) (current-view)) "true")]
                                                   [data-tuna-at (views:keymap-mark tab-keymap (symbol->string (car entry)))])
                                (cdr entry) " " (:span.houses-count (number->string (%count (car entry)))))))
                   (filter (lambda (entry) (or (not (eq? (car entry) 'gone)) (eq? (current-view) 'gone))) view-names)))
               (:span.houses-bar-end
                 (:button.houses-search ([type "button"] [tabindex "-1"] [title "What a look asks Zillow for. Change it  S"]
                                         [data-tuna-at (views:keymap-mark search-keymap)])
                   (%search-words))
                 (:span.ui-actions
                   (%button look-keymap 'refresh
                     (cond [(houses/look:running)] [(status) => (lambda (s) (string-append "Look for new homes. " s))] [else "Look for new homes"])
                     "g")
                   (%button filter-menu-keymap 'filter "Filter by the cell at point" "f")
                   (%button columns-keymap 'split-horizontal "Columns" "c")
                   (%button menu-keymap 'menu "Menu" "?")))))))

(define (%describe-position view)
  (let ([by (field (car (order)))] [n (length %shown)])
    (format "~a ~a by ~a" n (if (= n 1) "home" "homes") (if by (string-downcase (houses/fields:field-label by)) "price"))))

(define (%set-local-options)
  (options:set-local! views:wrap-lines #f views:cursor-visible #f views:position-description %describe-position
    views:drawn-screens 1 views:range-in-view %column-range))

(define (%set-map-options)
  (options:set-local! views:cursor-visible #f views:position-description #f))

(define (%changed) (refresh!))

(define (%progressed) (redraw!))

(define (%finished outcome)
  (set! %outcome (cons outcome (time-second (current-time 'time-utc))))
  (refresh!)
  (%update-layers!))

(ui:define-segment bar (show %show-bar))
(ui:define-segment terms-line (show %show-terms))
(ui:define-segment headings-line (show %show-headings))

(hooks:add! mode-hook %set-local-options)
(hooks:add! map-mode-hook %set-map-options)
(tables:set! header-line:segments bar (header-line:staying 10 0))
(tables:set! header-line:segments terms-line (header-line:staying 10 1/2))
(tables:set! header-line:segments headings-line (header-line:moving 10 3/4))
(tables:set! web:stylesheets 'houses-list "list.css")
(tables:set! completion:annotators 'houses-filter %annotator)
(hooks:add! completion:find-region %filter-region)
(hooks:add! commands:after-command %after-command)
(hooks:add! houses/store:changed %changed)
(hooks:add! houses/look:progressed %progressed)
(hooks:add! houses/look:finished %finished)
(hooks:add! map:point-pressed %pressed)
(hooks:add! map:switched %switched)
(hooks:add! buffers:killed %killed)
(advice-add! batch-ended %batch-ended)
