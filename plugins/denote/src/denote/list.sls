#!tuna
(plugin (denote list))
(import (denote notes) (denote marks) (only (denote names) day-text)
        (buffers) (document) (views) (modes) (layout) (ui) (header-line) (files) (file-operations)
        (commands) (keys) (hooks) (options) (tables) (web) (haml)
        (only (files order) numbered-name<?))

(tables:define-table keymap "Keys in lists of notes.")

(tables:define-table heading-keymap "Clicks on a heading of a list of notes, whose part names the column.")

(hooks:define-hook mode-hook "Called in each list of notes as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Notes") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %self (current-owner))

(define %columns '(date title keywords folder))

(define (%column-name column)
  (case column
    [(date) "Date"]
    [(title) "Title"]
    [(keywords) "Keywords"]
    [(folder) "Folder"]))

(define (%sort-key column)
  (case column
    [(date) "s d"]
    [(title) "s t"]
    [(keywords) "s k"]
    [(folder) "s f"]))

(define-record-type %list
  (sealed #t)
  (fields (mutable select) (mutable all) (mutable shown) (mutable column) (mutable reversed?) (mutable words)
          (mutable folders?) marks moved)
  (protocol
    (lambda (new)
      (lambda (select)
        (new select (vector) (vector) 'date #f "" #f (make-hashtable string-hash string=?)
             (make-hashtable string-hash string=?))))))

(define %lists (make-weak-eq-hashtable))

(define (%list-of buffer) (eq-hashtable-ref %lists buffer #f))

(define (%check-list who buffer)
  (unless (and (buffers:buffer? buffer) (%list-of buffer))
    (assertion-violation who "not a list of notes" buffer))
  (%list-of buffer))

(define (%list-node buffer) (document:token (buffers:document buffer) 0))

(define (%live-lists) (filter buffers:live? (vector->list (hashtable-keys %lists))))

(define (%folder-of note)
  (let ([folder (path-parent (denote/notes:note-path note))]
        [root (denote/notes:note-folder note)])
    (cond
      [(not root) (files:abbreviated-path folder)]
      [(fx> (string-length folder) (string-length root))
       (substring folder (fx+ (string-length root) 1) (string-length folder))]
      [else ""])))

(define (%date-number note)
  (let ([date (denote/notes:note-date note)])
    (if date (time-second (date->time-utc date)) 0)))

;; Sorted first, the notes with nothing to sort by would head the list.
(define (%text<? a b)
  (cond
    [(string=? a "") #f]
    [(string=? b "") #t]
    [else (numbered-name<? a b)]))

(define (%ordered notes column reversed?)
  (let* ([newest (list-sort (lambda (a b) (> (car a) (car b)))
                            (map (lambda (note) (cons (%date-number note) note)) notes))]
         [dated (map cdr newest)]
         [sorted (if (eq? column 'date)
                     dated
                     (let ([key (case column [(title) denote/notes:signed-title] [(keywords) denote/notes:keyword-words] [(folder) %folder-of])])
                       (map cdr (list-sort (lambda (a b) (%text<? (car a) (car b)))
                                           (map (lambda (note) (cons (key note) note)) dated)))))])
    (if reversed? (reverse sorted) sorted)))

(define (%words text)
  (let loop ([cs (string->list text)] [word '()] [words '()])
    (let ([ended (lambda () (if (null? word) words (cons (list->string (reverse word)) words)))])
      (cond
        [(null? cs) (reverse (ended))]
        [(char-whitespace? (car cs)) (loop (cdr cs) '() (ended))]
        [else (loop (cdr cs) (cons (car cs) word) words)]))))

(define (%matching notes text)
  (let ([words (%words text)])
    (if (null? words)
        notes
        (filter (lambda (note)
                  (denote/notes:holds-words?
                    (string-append (denote/notes:signed-title note) " " (denote/notes:keyword-words note) " "
                                   (day-text (denote/notes:note-date note)) " " (%folder-of note))
                    words))
                notes))))

(define (%draw-title note)
  (let ([signature (denote/notes:note-signature note)])
    (haml (:span.denote-list-title
            (when signature
              (list (haml (:span ([data-face "denote.signature"]) signature)) "  "))
            (denote/notes:shown-title note)
            (when (denote/notes:note-unsaved? note)
              (:span.denote-list-unsaved " not saved"))))))

(define (%draw-row note marked? folders?)
  (haml (:div.denote-list-row ([data-folders (and folders? "true")] [data-marked (and marked? "true")])
          (:span.denote-list-mark (if marked? "*" ""))
          (:span.denote-list-date (day-text (denote/notes:note-date note)))
          (%draw-title note)
          (:span.denote-list-keywords
            (map (lambda (keyword)
                   (haml (:span.denote-list-keyword ([data-face "denote.keyword"]) "#" keyword)))
                 (denote/notes:note-keywords note)))
          (when folders? (:span.denote-list-folder (%folder-of note))))))

(define (%draw-empty text)
  (haml (:div.denote-list-empty text)))

(define (%empty-text l)
  (cond
    [(not (denote/notes:scanned?)) "Reading notes…"]
    [(fx= (vector-length (%list-all l)) 0) "No notes"]
    [else "No note matches the filter"]))

(define (%row l view node)
  (let ([i (ui:selected-row node view)])
    (and i (fx< i (vector-length (%list-shown l))) i)))

(define (%path-at l i)
  (denote/notes:note-path (vector-ref (%list-shown l) i)))

(define (%index-of-path notes path)
  (let loop ([i 0])
    (cond
      [(fx= i (vector-length notes)) #f]
      [(string=? (denote/notes:note-path (vector-ref notes i)) path) i]
      [else (loop (fx+ i 1))])))

;; ui keeps each view's row index, which after a change names another note,
;; so each view's note is found again by its path.
(define (%show-rows! b)
  (let* ([l (%list-of b)]
         [node (%list-node b)]
         [kept (map (lambda (view)
                      (let ([i (%row l view node)])
                        (list view i (and i (%path-at l i)))))
                    (views:showing b))]
         [shown (list->vector (%matching (vector->list (%list-all l)) (%list-words l)))]
         [n (vector-length shown)]
         [folders? (%list-folders? l)]
         [marks (%list-marks l)])
    (%list-shown-set! l shown)
    ;; A message is no row to rest on. A command runs as (repl), whose local
    ;; value would outrank the next one set as the plugin.
    (call-as-owner %self
      (lambda () (buffers:with-buffer b (options:set-local! views:cursor-visible (fx> n 0)))))
    (ui:set-rows! b node (fxmax n 1)
      (lambda (i)
        (if (fx< i n)
            (let ([note (vector-ref shown i)])
              (%draw-row note (hashtable-contains? marks (denote/notes:note-path note)) folders?))
            (%draw-empty (%empty-text l))))
      (lambda (i)
        (when (fx< i n)
          (denote/marks:visit (denote/notes:note-path (vector-ref shown i)) #f))))
    (let ([node (%list-node b)])
      (for-each
        (lambda (k)
          (let ([view (car k)] [was (cadr k)] [path (caddr k)])
            (ui:select-row! node view
              (and (fx> n 0)
                   (or (and path (%index-of-path shown path))
                       (and path (%index-of-path shown (hashtable-ref (%list-moved l) path path)))
                       (and was (fxmin was (fx- n 1)))
                       0)))))
        kept))))

(define (%fill! b)
  (let* ([l (%list-of b)]
         [notes (%ordered ((%list-select l) (or (denote/notes:cached) '())) (%list-column l) (%list-reversed? l))])
    (%list-all-set! l (list->vector notes))
    (%list-folders?-set! l (and (exists (lambda (note) (not (string=? (%folder-of note) ""))) notes) #t))
    (%show-rows! b)))

(define (%refill!) (for-each %fill! (%live-lists)))

(define (%created! note) (%refill!))

(define (%make-list! name select)
  (let ([b (buffers:make name (ui:list '((click . choose))))])
    (eq-hashtable-set! %lists b (make-%list select))
    (modes:set-major-mode mode b)
    b))

(define (show name select)
  "Shows in the selected view the list of notes called NAME, holding what SELECT, a procedure of the notes, returns of them; call it in a task."
  (unless (string? name)
    (assertion-violation 'denote/list:show "not a string" name))
  (unless (procedure? select)
    (assertion-violation 'denote/list:show "not a procedure" select))
  (denote/notes:notes)
  (let ([b (let ([found (buffers:find name)])
             (if (and found (%list-of found)) found (%make-list! (buffers:free-name name) select)))])
    (%list-select-set! (%list-of b) select)
    (%fill! b)
    (layout:switch-to-buffer b)))

(define (filter-words buffer)
  "What the list of notes in BUFFER is filtered by, or the empty string."
  (%list-words (%check-list 'denote/list:filter-words buffer)))

(define (set-filter! buffer words)
  "Filters the list of notes in BUFFER to those holding every word of WORDS."
  (let ([l (%check-list 'denote/list:set-filter! buffer)])
    (unless (string? words)
      (assertion-violation 'denote/list:set-filter! "not a string" words))
    (%list-words-set! l words)
    (%show-rows! buffer)))

(define (%current who)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (unless (and b (%list-of b))
      (error who "not in a list of notes"))
    (values view b (%list-of b) (%list-node b))))

(define (%marked-in-order l)
  (let ([marks (%list-marks l)])
    (filter (lambda (path) (hashtable-contains? marks path))
            (map denote/notes:note-path (vector->list (%list-all l))))))

(define marked
  (case-lambda
    [(view) (marked view #f)]
    [(view prefix)
     "The paths the file commands act on in VIEW's list: the marked notes, else the one at point; with a numeric PREFIX, that many rows from point."
     (let* ([b (views:buffer view)]
            [l (%check-list 'denote/list:marked b)]
            [i (%row l view (%list-node b))]
            [n (vector-length (%list-shown l))]
            [chosen (%marked-in-order l)]
            [paths
             (cond
               [(and (fixnum? prefix) (not (fx= prefix 0)) i)
                (let ([from (if (fx> prefix 0) i (fxmax 0 (fx+ i prefix)))]
                      [to (if (fx> prefix 0) (fxmin n (fx+ i prefix)) i)])
                  (map (lambda (k) (%path-at l (fx+ from k))) (iota (fx- to from))))]
               [(pair? chosen) chosen]
               [i (list (%path-at l i))]
               [else '()])])
       (when (null? paths)
         (error 'denote/list:marked "no note on this line"))
       paths)]))

(define (%go-row! view node l i)
  (ui:select-row! node view (fxmax 0 (fxmin i (fx- (vector-length (%list-shown l)) 1)))))

(define (%set-marks! who n mark?)
  (let-values ([(view b l node) (%current who)])
    (let ([i (%row l view node)])
      (unless i
        (error who "no note on this line"))
      (let ([step (if (fx< n 0) -1 1)])
        (let loop ([at (if (fx< n 0) (fx- i 1) i)] [left (abs n)])
          (when (and (fx> left 0) (fx<= 0 at) (fx< at (vector-length (%list-shown l))))
            (let ([path (%path-at l at)])
              (if mark?
                  (hashtable-set! (%list-marks l) path #t)
                  (hashtable-delete! (%list-marks l) path)))
            (loop (fx+ at step) (fx- left 1)))))
      (%go-row! view node l (fx+ i n)))))

(commands:define-command (mark [n (commands:prefix-number)])
  "Marks the note at point and N - 1 below it, and moves past them."
  (%set-marks! 'denote/list:mark n #t))

(commands:define-command (unmark [n (commands:prefix-number)])
  "Takes the mark off the note at point and N - 1 below it, and moves past them."
  (%set-marks! 'denote/list:unmark n #f))

(commands:define-command (unmark-backward [n (commands:prefix-number)])
  "Moves up N notes, taking their marks off."
  (%set-marks! 'denote/list:unmark-backward (fx- n) #f))

(commands:define-command (unmark-all)
  "Takes every mark off."
  (let-values ([(view b l node) (%current 'denote/list:unmark-all)])
    (hashtable-clear! (%list-marks l))))

(commands:define-command (toggle-marks)
  "Marks the unmarked notes shown, and unmarks the marked ones."
  (let-values ([(view b l node) (%current 'denote/list:toggle-marks)])
    (let ([marks (%list-marks l)])
      (vector-for-each
        (lambda (note)
          (let ([path (denote/notes:note-path note)])
            (if (hashtable-contains? marks path)
                (hashtable-delete! marks path)
                (hashtable-set! marks path #t))))
        (%list-shown l)))))

(define (%selected-path who)
  (let-values ([(view b l node) (%current who)])
    (let ([i (%row l view node)])
      (unless i
        (error who "no note on this line"))
      (%path-at l i))))

(commands:define-command (visit-other-view)
  "Visits the note at point in another view, which it selects."
  (denote/marks:visit (%selected-path 'denote/list:visit-other-view) #t))

(commands:define-command (show-note)
  "Shows the note at point in another view, staying in the list."
  (let ([path (%selected-path 'denote/list:show-note)])
    (when (denote/marks:openable? path)
      (layout:display-buffer (denote/notes:visit path) layout:display-in-other-view))))

(define (%sort! column reversed?)
  (let-values ([(view b l node) (%current 'denote/list:sort-by-clicked)])
    (%list-column-set! l column)
    (%list-reversed?-set! l reversed?)
    (%fill! b)))

(commands:define-command (sort-by-date) "Sorts the notes by date, newest first." (%sort! 'date #f))

(commands:define-command (sort-by-title) "Sorts the notes by signature and title." (%sort! 'title #f))

(commands:define-command (sort-by-keywords) "Sorts the notes by their keywords." (%sort! 'keywords #f))

(commands:define-command (sort-by-folder) "Sorts the notes by folder." (%sort! 'folder #f))

(commands:define-command (reverse-order)
  "Reverses the order of the notes."
  (let-values ([(view b l node) (%current 'denote/list:reverse-order)])
    (%sort! (%list-column l) (not (%list-reversed? l)))))

(commands:define-command (sort-by-clicked [event (keys:command-event)])
  "Sorts by the column whose heading was clicked; again reverses the order."
  (unless (keys:event? event)
    (assertion-violation 'denote/list:sort-by-clicked "not a mouse event" event))
  ;; The headings are drawn beside the view, so a click on one is in the
  ;; layout's buffer.
  (let* ([posn (keys:event-start event)]
         [node (views:posn-node posn)]
         [at (views:posn-view posn)]
         [view (if (and node at (eq? (views:buffer at) layout:buffer)) (layout:part-view node) at)]
         [part (views:posn-part posn)]
         [column (and part (string->symbol part))])
    (when (and view (memq column %columns) (%list-of (views:buffer view)))
      (layout:select! view)
      (views:with-view view
        (let ([l (%list-of (views:buffer view))])
          (%sort! column (and (eq? column (%list-column l)) (not (%list-reversed? l)))))))))

(commands:define-command (clear-filter)
  "Shows every note of the list again."
  (let-values ([(view b l node) (%current 'denote/list:clear-filter)])
    (set-filter! b "")))

(commands:define-command (scan)
  "Reads the note folders again."
  (let-values ([(view b l node) (%current 'denote/list:scan)])
    (denote/notes:refresh!)
    (%fill! b)))

;; A date goes newest first and words A first, so the arrow says which way.
(define (%descending? l)
  (if (eq? (%list-column l) 'date) (not (%list-reversed? l)) (%list-reversed? l)))

(define (%draw-heading l column)
  (let ([sorted? (eq? column (%list-column l))])
    (haml (:span ([class (format "denote-list-~a" column)])
            (:button ([type "button"] [tabindex "-1"]
                      [title (if sorted?
                                 "Reverse the order  s r"
                                 (string-append "Sort by " (string-downcase (%column-name column)) "  " (%sort-key column)))]
                      [aria-sort (and sorted? (if (%descending? l) "descending" "ascending"))]
                      [data-tuna-at (views:keymap-mark heading-keymap (symbol->string column))])
              (%column-name column)
              (when sorted?
                (:span.denote-list-arrow ([aria-hidden "true"]) (if (%descending? l) " ↓" " ↑"))))))))

(define (%show-headings view)
  (let ([l (%list-of (views:buffer view))])
    (and l
         (haml (:span.denote-list-headings ([data-folders (and (%list-folders? l) "true")])
                 (:span.denote-list-mark "")
                 (map (lambda (column) (%draw-heading l column))
                      (if (%list-folders? l) %columns (remq 'folder %columns))))))))

(define (%show-filter view)
  (let ([l (%list-of (views:buffer view))])
    (and l
         (let ([words (%list-words l)] [marks (hashtable-size (%list-marks l))])
           (and (or (not (string=? words "")) (fx> marks 0))
                (haml (:span.denote-list-filter
                        (unless (string=? words "")
                          (list "Filter: " (haml (:span.denote-list-words words))
                                (format "  ~a of ~a" (vector-length (%list-shown l)) (vector-length (%list-all l)))))
                        (when (fx> marks 0)
                          (:span.denote-list-marked (format "~a marked" marks))))))))))

(define (%renamed! from to)
  (for-each
    (lambda (b)
      (let ([l (%list-of b)])
        (hashtable-set! (%list-moved l) from to)
        (when (hashtable-contains? (%list-marks l) from)
          (hashtable-delete! (%list-marks l) from)
          (hashtable-set! (%list-marks l) to #t))))
    (%live-lists)))

(define (%killed! b) (eq-hashtable-delete! %lists b))

(ui:define-segment headings (show %show-headings))

(ui:define-segment filter-line (show %show-filter))

(tables:set! header-line:segments filter-line (header-line:moving 10 0))
(tables:set! header-line:segments headings (header-line:moving 10 1))
(tables:set! web:stylesheets 'denote-list "list.css")
(tables:set! file-operations:path-finders mode marked)
(hooks:add! denote/notes:changed %refill!)
(hooks:add! denote/notes:created %created!)
(hooks:add! files:after-rename %renamed!)
(hooks:add! buffers:killed %killed!)

(for-each
  (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "n" ui:next-row) (cons "p" ui:previous-row) (cons "o" visit-other-view) (cons "C-o" show-note)
        (cons "g" scan) (cons "c" clear-filter)
        (cons "m" mark) (cons "u" unmark) (cons "DEL" unmark-backward) (cons "U" unmark-all) (cons "t" toggle-marks)
        (cons "s d" sort-by-date) (cons "s t" sort-by-title) (cons "s k" sort-by-keywords) (cons "s f" sort-by-folder)
        (cons "s r" reverse-order)))
(for-each (lambda (key) (keys:bind! heading-keymap key sort-by-clicked)) '("<mouse-1>" "<double-mouse-1>"))
(for-each (lambda (key) (keys:bind! heading-keymap key keys:ignore))
          '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>"))
