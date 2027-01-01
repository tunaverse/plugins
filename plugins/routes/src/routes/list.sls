#!tuna
(plugin (routes list))
(import (routes model) (routes screen) (activities text) (buffers) (document) (views) (modes) (tables) (hooks) (options)
        (haml) (icons))

(tables:define-table keymap "Keys in the list of routes.")
(tables:define-table row-keymap "Clicks on a row of the list of routes.")
(tables:define-table filter-keymap "Keys while the filter of the list of routes takes text, before those of the list.")
(tables:define-table click-keymap "Clicks on the buttons and headings of the list of routes, whose part names what was clicked.")
(hooks:define-hook mode-hook "Called in the list of routes as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Routes") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %name "*Routes*")

(define columns '((name . "Name") (sport . "Sport") (distance . "Distance") (climb . "Climb") (time . "Time") (changed . "Changed")))

(define %sorted-by 'changed)
(define %reversed? #f)
(define %filtering? #f)
(define %marked '())
(define %deleted '())

;; What each saved route's sketch and time came to, by its id and when it
;; changed, since both read its whole line.
(define %drawn (make-hashtable equal-hash equal?))

(define %entries '())
(define %shown '())

(define (%get alist key) (cdr (assq key alist)))

(define (buffer) "Returns the buffer of the list of routes, or #f." (buffers:find %name))

;;; The entries

(define sketch-width 56)
(define sketch-height 28)

(define (%sketch stretches)
  (let ([points (apply append (map (lambda (s) (%get s 'line)) stretches))])
    (and (pair? points) (pair? (cdr points))
         (let* ([latitude (cdar points)]
                [k (cos (/ (* latitude (acos -1.0)) 180.0))]
                [xs (map (lambda (p) (* k (car p))) points)] [ys (map cdr points)]
                [left (apply min xs)] [right (apply max xs)] [bottom (apply min ys)] [top (apply max ys)]
                [z (min (/ (- sketch-width 4) (max 1e-9 (- right left))) (/ (- sketch-height 2) (max 1e-9 (- top bottom))))]
                [step (max 1 (div (length points) 160))])
           (let ([out (open-output-string)])
             (let loop ([xs xs] [ys ys] [i 0] [first #t])
               (unless (null? xs)
                 (when (or (= 0 (mod i step)) (null? (cdr xs)))
                   (fprintf out "~a~,1f ~,1f" (if first "M" "L")
                     (+ (* (- (car xs) left) z) (/ (- sketch-width (* (- right left) z)) 2))
                     (+ (* (- top (car ys)) z) (/ (- sketch-height (* (- top bottom) z)) 2))))
                 (loop (cdr xs) (cdr ys) (+ i 1) (and first (not (= 0 (mod i step)))))))
             (get-output-string out))))))

(define (%entry saved)
  (let* ([id (%get saved 'id)] [key (cons id (%get saved 'changed))]
         [drawn (or (hashtable-ref %drawn key #f)
                    (let ([drawn (cons (%sketch (routes/model:stretches id)) (%get (routes/model:figures id) 'time))])
                      (hashtable-set! %drawn key drawn)
                      drawn))])
    (list (cons 'id id) (cons 'name (%get saved 'name)) (cons 'sport (%get saved 'sport))
          (cons 'distance (%get saved 'distance)) (cons 'climb (%get saved 'climb)) (cons 'time (cdr drawn))
          (cons 'changed (%get saved 'changed)) (cons 'sketch (car drawn)))))

(define (%draft-entry)
  (and (routes/model:draft-changed?)
       ;; Else the route just deleted still seems to be there.
       (not (routes/model:draft-deleted?))
       (let* ([summary (routes/model:summary)] [waiting? (> (%get summary 'waiting) 0)])
         (list (cons 'id 'draft) (cons 'name (%get summary 'title)) (cons 'sport (%get summary 'sport))
               (cons 'distance (and (not waiting?) (%get summary 'distance)))
               (cons 'climb (and (not waiting?) (%get summary 'climb)))
               (cons 'time (and (not waiting?) (%get summary 'time)))
               (cons 'changed #f) (cons 'sketch (%sketch (routes/model:stretches)))))))

;;; Filtering and sorting

(define (%words text)
  (let loop ([chars (string->list (string-downcase text))] [word '()] [words '()])
    (let ([ended (if (null? word) words (cons (list->string (reverse word)) words))])
      (cond
        [(null? chars) ended]
        [(char-whitespace? (car chars)) (loop (cdr chars) '() ended)]
        [else (loop (cdr chars) (cons (car chars) word) words)]))))

(define (%contains? text word)
  (let ([n (string-length word)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? word (substring text i (+ i n))) (loop (+ i 1)))))))

(define (%matching entries text)
  (let ([words (%words text)])
    (filter (lambda (e)
              (let ([searched (string-downcase (format "~a ~a" (%get e 'name) (routes/screen:sport-label (%get e 'sport))))])
                (for-all (lambda (w) (%contains? searched w)) words)))
      entries)))

;; Words go up at first, and figures and dates down; the draft stays first.
(define (%ordered entries)
  (let-values ([(draft rest) (partition (lambda (e) (eq? (%get e 'id) 'draft)) entries)])
    (let* ([words? (memq %sorted-by '(name sport))] [up? (if words? (not %reversed?) %reversed?)]
           [before? (cond [(and words? up?) string-ci<?] [words? string-ci>?] [up? <] [else >])]
           [value (lambda (e)
                    (case %sorted-by
                      [(sport) (routes/screen:sport-label (%get e 'sport))]
                      [else (%get e %sorted-by)]))])
      (let-values ([(known unknown) (partition value rest)])
        (append draft
          (list-sort (lambda (a b) (before? (value a) (value b))) known)
          unknown)))))

;;; Drawing

(define (%mark part) (views:keymap-mark click-keymap part))

(define %month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%day seconds)
  (let* ([date (time-utc->date (make-time 'time-utc 0 seconds))] [now (current-date)])
    (if (and (= (date-day date) (date-day now)) (= (date-month date) (date-month now)) (= (date-year date) (date-year now)))
        "today"
        (format "~a ~a~a" (date-day date) (vector-ref %month-names (- (date-month date) 1))
          (if (= (date-year date) (date-year now)) "" (format " ~a" (date-year date)))))))

(define (%attribute node key) (document:node-attribute node key #f))

(define (%changed-text e)
  (if (%get e 'changed) (%day (%get e 'changed)) "today"))

(define (%draw-row node view)
  (let* ([e (%attribute node 'entry)] [id (%get e 'id)] [point (views:point view)]
         [figure (lambda (name text) (let ([v (%get e name)]) (if v (text v) "…")))])
    (haml (:li.routes-row ([aria-current (and (< (- (document:node-start node) 1) point (document:node-end node)) "true")]
                           [data-marked (and (memv id %marked) "true")] [data-tuna-at (views:keymap-mark row-keymap)])
            (:span.routes-sketch
              (:svg ([viewBox (format "0 0 ~a ~a" sketch-width sketch-height)] [aria-hidden "true"])
                (when (%get e 'sketch) (:path ([d (%get e 'sketch)])))))
            (:span.routes-title (views:draw-children view node) (when (eq? id 'draft) (:span.routes-tag "draft")))
            (:span.routes-sport.routes-muted (routes/screen:sport-label (%get e 'sport)))
            (:span.routes-figure (figure 'distance routes/screen:distance-number))
            (:span.routes-figure (figure 'climb routes/screen:height-number))
            (:span.routes-figure.routes-time (figure 'time routes/screen:clock))
            (:span.routes-figure.routes-date.routes-muted
              (%changed-text e))
            ;; A tap on the row opens it, so a finger needs another way to
            ;; what else is done with a route.
            (:button.routes-more ([type "button"] [tabindex "-1"] [title "What is done with this route  ?"]
                                  [aria-label "What is done with this route"] [contenteditable %not-text]
                                  [data-tuna-at (views:keymap-mark row-keymap "more")])
              "⋯")))))

(define (%draw-note node view) (haml (:li.routes-note.routes-muted (views:draw-children view node))))

;; The box is drawn around the field's line, which the views draw, so an empty
;; field has a place the caret can go.
(define (%draw-filter view filter-node)
  (let ([empty? (= (+ (document:node-start filter-node) 3) (document:node-end filter-node))])
    (haml (:div.routes-filter ([data-editing (and %filtering? "true")]
                               [data-empty (and empty? "Filter by name or sport")]
                               [data-tuna-at (and (not %filtering?) (%mark "filter"))])
            (icons:icon 'search "/")
            (:div.routes-typed (views:draw-children view filter-node))
            (:kbd ([contenteditable %not-text]) "/")))))

;; A browser edits the filter natively, so a tap on the other parts is not to be
;; taken for a place in the text. The rows are, since point is in one of them.
(define %not-text "false")

(define (%draw-heading column)
  (let* ([name (car column)] [sorted? (eq? name %sorted-by)]
         [down? (if (memq name '(name sport)) %reversed? (not %reversed?))])
    (haml (:span ([class (format "routes-col-~a" name)])
            (:button ([type "button"] [tabindex "-1"] [aria-sort (and sorted? (if down? "descending" "ascending"))]
                      [title (if sorted? "Reverse the order" (string-append "Sort by " (string-downcase (cdr column))))]
                      [data-tuna-at (%mark (format "sort:~a" name))])
              (case name
                [(distance) (activities/text:length-unit)]
                [(climb) (format "Climb, ~a" (activities/text:height-unit))]
                [else (cdr column)])
              (when sorted? (icons:icon (if down? 'arrow-down 'arrow-up) (if down? "↓" "↑"))))))))

(define (%draw-rows node view) (views:draw-children view node))

(define hints
  '(("RET" . "open") ("r" . "rename") ("c" . "copy") ("m" . "mark") ("d" . "delete") ("u" . "take back")
    ("x" . "export") ("?" . "every key")))

(define (%draw-root node view)
  (let-values ([(filter-node rows-node) (%places-of node)])
    (haml (:article.routes-list
            (:header.routes-list-head
              (:h1 ([contenteditable %not-text]) "Routes")
              (:div.routes-acts
                (:button.routes-button ([type "button"] [tabindex "-1"] [title "Plan a route  +"]
                                        [contenteditable %not-text] [data-tuna-at (%mark "plan")])
                  "Plan a route" (:kbd "+"))
                (:button.routes-button ([type "button"] [tabindex "-1"] [title "Read a GPX file  i"]
                                        [contenteditable %not-text] [data-tuna-at (%mark "import")])
                  "Import GPX" (:kbd "i"))
                (%draw-filter view filter-node)))
            (:div.routes-columns ([contenteditable %not-text]) (:span) (map %draw-heading columns))
            (:ul (views:draw-children view rows-node))
            (:p.routes-keys.routes-muted ([contenteditable %not-text])
              (map (lambda (pair i)
                     (haml (:button ([type "button"] [tabindex "-1"] [data-tuna-at (%mark (format "key:~a" i))])
                             (:kbd (car pair)) " " (cdr pair))))
                hints (iota (length hints))))))))

(define (%refuse node edit) #f)

;; A line break would hide what is before it.
(define (%filter-edit? node edit)
  (and %filtering?
       (let ([inserted (buffers:piece-document (buffers:edit-inserted edit))] [start (buffers:edit-start edit)])
         (and (= 1 (document:line inserted (document:length inserted)))
              (> start (document:node-start node))
              (<= (+ start (buffers:piece-length (buffers:edit-removed edit))) (- (document:node-end node) 2))))))

(buffers:define-kind %list (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %rows (content nodes) (consent %refuse) (draw %draw-rows))
(buffers:define-kind %row (whole) (consent %refuse) (draw %draw-row))
(buffers:define-kind %note (consent %refuse) (draw %draw-note))
(buffers:define-kind %filter-place (isolating) (consent %filter-edit?))

;;; The text

(define (%root b) (document:token (buffers:document b) 0))

(define (%nodes-of node)
  (let ([found '()])
    (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
      (lambda (child at) (when (document:node? child) (set! found (cons child found)))))
    (reverse found)))

(define (%places-of root)
  (let ([nodes (%nodes-of root)])
    (values (car nodes) (cadr nodes))))

(define (%rows-of b)
  (let-values ([(filter-node rows-node) (%places-of (%root b))])
    (%nodes-of rows-node)))

;; The field's text is the line of its place, without the line break.
(define (%filter-range b)
  (let-values ([(holder rows-node) (%places-of (%root b))])
    (cons (+ (document:node-start holder) 1) (- (document:node-end holder) 2))))

(define (filter-text)
  "Returns what the list is filtered by, or the empty text."
  (let* ([b (buffer)] [range (and b (%filter-range b))])
    (if range (buffers:text-between (buffers:document b) (car range) (cdr range)) "")))

(define (%datums text)
  (list
    (%filter-place '((key . filter)) text "\n")
    (apply %rows '((key . rows))
      (cond
        [(pair? %shown)
         (map (lambda (e) (%row (list (cons 'key (%get e 'id)) (cons 'entry e)) (%get e 'name) "\n")) %shown)]
        [(pair? %entries) (list (%note '((key . note)) "No route matches" "\n"))]
        [else (list (%note '((key . note)) "No routes yet. Press + to plan one, or i to read a GPX file." "\n"))]))))

(define (%key node) (%attribute node 'key))

(define (%row-at-point b point)
  (find (lambda (n) (< point (document:node-end n))) (%rows-of b)))

;; A row that changed its place is made anew, which leaves a cursor behind,
;; so each view's cursor goes back to its row.
(define (%places b)
  (map (lambda (view)
         (let ([node (%row-at-point b (views:point view))])
           (cons view (and node (%key node)))))
    (views:showing b)))

(define (%restore-places! b places)
  (for-each
    (lambda (place)
      (let* ([view (car place)] [rows (%rows-of b)]
             [node (or (and (cdr place) (find (lambda (n) (equal? (cdr place) (%key n))) rows))
                       (and (pair? rows) (car rows)))])
        (when node (views:set-point! view (+ (document:node-start node) 1)))))
    places))

(define (%write! b)
  (let* ([text (filter-text)]
         [places (%places b)])
    (set! %shown (%ordered (%matching %entries text)))
    (buffers:with-read-only-inhibited b
      (buffers:with-silent-edits b
        (buffers:reconcile! b (%root b) (%datums text))))
    (unless %filtering? (%restore-places! b places))))

(define %reader #f)
(define %again? #f)

(define (refresh!)
  "Reads the routes again and shows them, soon."
  (set! %again? #t)
  (unless (and %reader (not (eq? (task-state %reader) 'done)))
    (set! %reader
      (spawn-task
        (lambda (restore)
          (let loop ()
            (when (and %again? (buffer))
              (set! %again? #f)
              (let ([draft (%draft-entry)] [saved (map %entry (routes/model:saved))] [b (buffer)])
                (when b
                  (set! %entries (if draft (cons draft saved) saved))
                  (%write! b)))
              (loop))))))))

(define (open!)
  "Returns the buffer of the list of routes, made if there is none, and reads them."
  (or (let ([b (buffer)]) (when b (refresh!)) b)
      (let ([b (buffers:make %name (%list '() (%filter-place '((key . filter)) "" "\n")
                                              (%rows '((key . rows)) (%note '((key . note)) "Reading…\n"))))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
        (set! %filtering? #f)
        (set! %marked '())
        (refresh!)
        b)))

;;; What the list is asked

(define (entry-at view)
  "Returns the id of the route of the row point of VIEW is in, draft for the route being planned, or #f."
  (let* ([b (buffer)] [node (and b (%row-at-point b (views:point view)))])
    (and node (let ([key (%key node)]) (and (or (fixnum? key) (eq? key 'draft)) key)))))

(define (name-of id)
  "Returns the name of the route ID in the list."
  (let ([e (find (lambda (e) (eqv? (%get e 'id) id)) %entries)]) (and e (%get e 'name))))

(define (marked) "Returns the ids of the marked routes." %marked)

(define (toggle-mark! id)
  "Marks the saved route ID, or unmarks it."
  (set! %marked (if (memv id %marked) (remv id %marked) (cons id %marked)))
  (let ([b (buffer)]) (when b (%write! b))))

(define (clear-marks!) "Unmarks every route." (set! %marked '()))

(define (note-deleted! ids)
  "Keeps IDS, deleted at once, to be taken back together."
  (set! %deleted (cons ids %deleted)))

(define (take-deleted!)
  "Returns the ids last deleted here, and forgets them, or #f."
  (and (pair? %deleted)
       (let ([ids (car %deleted)])
         (set! %deleted (cdr %deleted))
         ids)))

(define (sort-by! column)
  "Sorts the list by COLUMN, or the other way when it is sorted by it."
  (unless (assq column columns) (assertion-violation 'routes/list:sort-by! "not a column" column))
  (if (eq? column %sorted-by)
      (set! %reversed? (not %reversed?))
      (begin (set! %sorted-by column) (set! %reversed? #f)))
  (let ([b (buffer)]) (when b (%write! b))))

(define (finding?) "Returns whether the filter takes text." %filtering?)

(define (start-filter!)
  "Takes text to filter the list by."
  (let ([b (buffer)])
    (when b
      (set! %filtering? #t)
      (buffers:set-read-only! b #f)
      (buffers:with-buffer b (options:set-local! views:cursor-visible #t))
      (let ([end (cdr (%filter-range b))]) (for-each (lambda (view) (views:set-point! view end)) (views:showing b))))))

(define (end-filter! clear?)
  "Stops taking text in the filter, which is emptied when CLEAR?."
  (let ([b (buffer)])
    (when b
      (let ([range (%filter-range b)])
        (when (and clear? range)
          (buffers:with-read-only-inhibited b
            (buffers:splice! b (car range) (cdr range) (document:from-utf8 (string->utf8 ""))))))
      (set! %filtering? #f)
      (buffers:set-read-only! b #t)
      (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
      (%write! b)
      (for-each
        (lambda (view)
          (let ([rows (%rows-of b)])
            (when (pair? rows) (views:set-point! view (+ (document:node-start (car rows)) 1)))))
        (views:showing b)))))

(define (retype!)
  "Filters again by what the field holds."
  (let ([b (buffer)]) (when (and b %filtering?) (%write! b))))

(define (%killed b)
  (when (string=? (buffers:name b) %name) (set! %filtering? #f) (set! %entries '())))

(hooks:add! buffers:killed %killed)
