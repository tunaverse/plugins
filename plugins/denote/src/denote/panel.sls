#!tuna
(plugin (denote panel))
(import (denote notes) (denote links) (denote marks) (only (denote names) day-text)
        (buffers) (document) (views) (modes) (layout) (layout-split) (ui) (icons) (files) (commands) (keys) (hooks)
        (options) (tables)
        (web) (haml))

(tables:define-table keymap "Keys in the panel of a note's links.")

(hooks:define-hook mode-hook "Called in the panel of links as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Links") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %self (current-owner))

(define %name " *Links*")

(define-record-type %row
  (sealed #t)
  (fields group path line identifier section before match after title date))

;; The buffer the panel lists and the file it had, so a rename lists it
;; again.
(define %followed #f)
(define %listed-path #f)
(define %rows (vector))
(define %stale? #t)
(define %filled-scanned? #f)
(define %selections (make-hashtable string-hash string=?))

(define (%panel) (buffers:find %name))

(define (%node b) (document:token (buffers:document b) 0))

(define (%squeezed text)
  (let loop ([cs (string->list text)] [space? #f] [out '()])
    (cond
      [(null? cs) (list->string (reverse out))]
      [(char-whitespace? (car cs)) (loop (cdr cs) #t out)]
      [else (loop (cdr cs) #f (cons (car cs) (if (and space? (pair? out)) (cons #\space out) out)))])))

;; The paragraph is clamped to a few lines, so what stands before the link
;; is cut until the link shows.
(define %before-most 40)

(define (%before text)
  (let ([n (string-length text)])
    (if (fx<= n %before-most)
        text
        (let loop ([i (fx- n %before-most)])
          (cond
            [(fx>= i n) (string-append "…" (substring text (fx- n %before-most) n))]
            [(char=? (string-ref text i) #\space) (string-append "…" (substring text i n))]
            [else (loop (fx+ i 1))])))))

(define (%segment-text segment)
  (if (string? segment)
      segment
      (let ([note (denote/notes:find (car segment))])
        (if note (denote/notes:shown-title note) (car segment)))))

(define (%space-at? s i)
  (and (fx>= i 0) (fx< i (string-length s)) (char-whitespace? (string-ref s i))))

;; The paragraph around LINK with every link read as its text; TITLE is that
;; of the note linked to, which an identifier alone reads as.
(define (%context link title)
  (let* ([text-of (lambda (key) (apply string-append (map %segment-text (cdr (assq key link)))))]
         [before (text-of 'before)]
         [after (text-of 'after)]
         [description (cdr (assq 'description link))])
    (values (let ([kept (%before (%squeezed before))])
              (if (%space-at? before (fx- (string-length before) 1)) (string-append kept " ") kept))
            (if (and description (not (string=? description ""))) description title)
            (if (%space-at? after 0) (string-append " " (%squeezed after)) (%squeezed after)))))

(define (%note-count word n)
  (format "~a · ~a ~a" word n (if (fx= n 1) "note" "notes")))

(define (%link-from group target note link)
  (let-values ([(before match after) (%context link (denote/notes:shown-title target))])
    (make-%row group (denote/notes:note-path note) (cdr (assq 'line link)) (cdr (assq 'identifier link))
               (cdr (assq 'heading link)) before match after
               (denote/notes:shown-title note) (day-text (denote/notes:note-date note)))))

(define (%link-to group identifier)
  (let ([target (denote/notes:find identifier)])
    (make-%row group (and target (denote/notes:note-path target)) #f identifier #f #f #f #f
               (and target (denote/notes:shown-title target))
               (and target (day-text (denote/notes:note-date target))))))

;; By the notes' dates, not by when they were saved, so a row keeps its
;; place when its note is edited.
(define (%newest-first links)
  (define (seconds pair)
    (let ([date (denote/notes:note-date (car pair))])
      (if date (time-second (date->time-utc date)) 0)))
  (list-sort (lambda (a b) (> (seconds a) (seconds b))) links))

(define (%rows-of note)
  (let* ([identifier (denote/notes:note-identifier note)]
         [linking (if identifier (%newest-first (denote/notes:backlinks identifier)) '())]
         [linked (denote/notes:distinct
                   (filter values
                           (map (lambda (link)
                                  (let ([to (cdr (assq 'identifier link))])
                                    (and to (not (equal? to identifier)) to)))
                                (denote/notes:note-links note)))
                   values)])
    (append
      (let ([group (%note-count "Linked from"
                     (length (denote/notes:distinct (map car linking) denote/notes:note-path)))])
        (map (lambda (pair) (%link-from group note (car pair) (cdr pair))) linking))
      (let ([group (%note-count "Links from here" (length linked))])
        (map (lambda (to) (%link-to group to)) linked)))))

(define (%draw-note title date)
  (haml (:div.denote-panel-target
          (:span.denote-panel-title title)
          (:span.denote-panel-date date))))

(define (%draw-row row)
  (cond
    [(%row-match row)
     (haml (:div.denote-panel-link
             (%draw-note (%row-title row) (%row-date row))
             (when (%row-section row) (:div.denote-panel-heading (%row-section row)))
             (:div.denote-panel-context (%row-before row) (:mark (%row-match row)) (%row-after row))))]
    [(%row-path row) (%draw-note (%row-title row) (%row-date row))]
    [else
     (haml (:div.denote-panel-missing ([data-face "denote.dead-link"])
             (icons:icon 'warning "⚠") "Missing: " (%row-identifier row)))]))

(define (%note-of path)
  (and path
       (denote/notes:scanned?)
       (denote/notes:in-folders? path)
       (denote/notes:note-at path)))

(define (%message path note rows)
  (cond
    [(not (denote/notes:scanned?)) "Reading notes…"]
    [(not note) "Not a note"]
    [(fx= (vector-length rows) 0) "No links to or from this note"]
    [else #f]))

(define (%draw-message text) (haml (:div.denote-panel-empty text)))

(define (%view-of b)
  (find (lambda (view) (eq? (views:buffer view) b)) (layout:views)))

(define (%keep-selection! b)
  (when %listed-path
    (let ([view (%view-of b)])
      (when view
        (let ([i (ui:selected-row (%node b) view)])
          (when i (hashtable-set! %selections %listed-path i)))))))

(define (%fill! b)
  (%keep-selection! b)
  (let* ([path (and %followed (buffers:live? %followed) (files:path %followed))]
         [note (%note-of path)]
         [rows (list->vector (if note (%rows-of note) '()))]
         [message (%message path note rows)]
         [n (vector-length rows)])
    (set! %listed-path path)
    (set! %rows rows)
    (set! %stale? #f)
    (set! %filled-scanned? (denote/notes:scanned?))
    ;; A message is no row to rest on. A command runs as (repl), whose local
    ;; value would outrank the next one set as the plugin.
    (call-as-owner %self
      (lambda () (buffers:with-buffer b (options:set-local! views:cursor-visible (not message)))))
    (ui:set-rows! b (%node b) (if message 1 n)
      (lambda (i) (if message (%draw-message message) (%draw-row (vector-ref rows i))))
      (lambda (i) (when (fx< i (vector-length rows)) (%go! (vector-ref rows i))))
      (lambda (i) (and (not message) (%row-group (vector-ref rows i)))))
    (for-each
      (lambda (view)
        (ui:select-row! (%node b) view
          (and (not message)
               (fxmin (if path (hashtable-ref %selections path 0) 0) (fx- n 1)))))
      (views:showing b))))

(define (%users-view)
  (let ([b (%panel)])
    (layout:users-view (lambda (view) (not (eq? (views:buffer view) b))))))

;; While the panel is selected it keeps what it lists, so showing a row's
;; note beside it does not list that note's links in place of these.
(define (%follow! b)
  (unless (and %followed
               (buffers:live? %followed)
               (let ([selected (layout:selected-view)]) (and selected (eq? (views:buffer selected) b))))
    (let ([view (%users-view)])
      (when (and view (views:buffer view))
        (set! %followed (views:buffer view))))))

(define (%shown? b)
  (exists (lambda (view) (let ([node (layout:view-node view)]) (and node (layout:shown? node))))
          (views:showing b)))

(define (%keep-up!)
  (let ([b (%panel)])
    (when (and b (%shown? b))
      (%follow! b)
      (let ([path (and %followed (buffers:live? %followed) (files:path %followed))])
        (when (or %stale?
                  (not (equal? path %listed-path))
                  (not (eq? %filled-scanned? (denote/notes:scanned?))))
          (%fill! b))))))

(define (buffer)
  "Returns the panel of the links of the note the user last worked in, made if there is none; for sidebar:add!."
  (or (%panel)
      (let ([b (buffers:make %name (ui:list '((click . choose))))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:with-buffer b
          ;; A row's group heading sticks to the top, over what is above
          ;; the row at point.
          (options:set-local! layout:view-title "Links" views:scroll-margin 2))
        (set! %stale? #t)
        b)))

(define (show)
  "Shows the panel of the links of the current note and selects it; call it in a task."
  (let* ([current (views:current)]
         [from (and current (views:buffer current))]
         [b (buffer)])
    (when (and from (not (eq? from b)))
      (set! %followed from))
    (let ([view (layout:display-buffer b layout:display-in-other-view)])
      (%fill! b)
      (layout:select! view))))

;; The index gives a link's line, not its place in the buffer, which may
;; have been edited since.
(define (%position buffer row)
  (let* ([doc (buffers:document buffer)]
         [characters (document:unit characters)]
         [line (fxmin (%row-line row) (document:line doc (document:length doc)))]
         [start (document:line-start doc line)]
         [end (if (fx< line (document:line doc (document:length doc)))
                  (document:line-start doc (fx+ line 1))
                  (document:length doc))]
         [link (find (lambda (link) (equal? (cdr (assq 'identifier link)) (%row-identifier row)))
                     (find-links (document:text doc start end)))])
    (if link
        (document:position doc (fx+ (document:offset doc start characters) (cdr (assq 'start link))) characters)
        start)))

(define (%go-to-link! view row)
  (when (%row-match row)
    (views:set-point! view (%position (views:buffer view) row))))

(define (%selected-row who)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (unless (and b (eq? b (%panel)))
      (error who "not in the panel of links"))
    (let ([i (ui:selected-row (%node b) view)])
      (unless (and i (fx< i (vector-length %rows)))
        (error who "nothing at point"))
      (let ([row (vector-ref %rows i)])
        (unless (%row-path row)
          (error who (string-append "No note with identifier " (%row-identifier row))))
        row))))

(define (%go! row)
  (unless (%row-path row)
    (error 'denote/panel:visit (string-append "No note with identifier " (%row-identifier row))))
  (let ([view (%users-view)])
    (when view (layout:select! view))
    ;; The place left is recorded in the history of the view it was in.
    (views:with-view (layout:selected-view)
      (denote/marks:visit (%row-path row) (not view)))
    (%go-to-link! (layout:selected-view) row)))

;; A view beside the one the panel follows, never the panel's own, which
;; layout would otherwise choose.
(define (%view-beside b)
  (let* ([panel (%panel)]
         [followed (%users-view)]
         [beside? (lambda (view) (and (not (eq? view followed)) (not (eq? (views:buffer view) panel))))])
    (cond
      [(not followed) (layout:display-buffer b layout:display-in-other-view)]
      [(layout:users-view beside?)
       => (lambda (view)
            (views:set-buffer! view b)
            view)]
      [else (layout-split:split-view! followed (layout-split:direction row) b)])))

(commands:define-command (visit-other-view)
  "Visits the note of the row at point, at its link, in a view beside the one the panel follows, and selects it."
  (let ([row (%selected-row 'denote/panel:visit-other-view)])
    (when (denote/marks:openable? (%row-path row))
      (let ([view (%view-beside (denote/notes:visit (%row-path row)))])
        (layout:select! view)
        (%go-to-link! view row)))))

(commands:define-command (show-note)
  "Shows the note of the row at point, at its link, staying in the panel."
  (let ([row (%selected-row 'denote/panel:show-note)])
    (when (denote/marks:openable? (%row-path row))
      (let* ([b (denote/notes:visit (%row-path row))]
             [view (%users-view)]
             [shown (if view
                        (begin (views:set-buffer! view b) view)
                        (layout:display-buffer b layout:display-in-other-view))])
        (%go-to-link! shown row)))))

(commands:define-command (scan)
  "Reads the note folders again and lists the links anew."
  (denote/notes:refresh!)
  (let ([b (%panel)])
    (when b (%fill! b))))

(define (%changed!)
  (set! %stale? #t)
  (vector-for-each
    (lambda (path) (unless (denote/notes:note-at path) (hashtable-delete! %selections path)))
    (hashtable-keys %selections)))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)])
    (%keep-up!))
  (ended))

(tables:set! web:stylesheets 'denote-panel "panel.css")
(hooks:add! denote/notes:changed %changed!)
(hooks:add! denote/notes:created (lambda (note) (%changed!)))
(advice-add! batch-ended %end-batch)

(for-each
  (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "o" visit-other-view) (cons "C-o" show-note) (cons "n" ui:next-row) (cons "p" ui:previous-row)
        (cons "g" scan)))
