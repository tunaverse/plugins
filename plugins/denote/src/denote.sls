#!tuna
(plugin denote)
;; denote:find and denote:list are commands, so Chez's go by other names here.
(import (rename (only (chezscheme) find list) (find chez:find) (list chez:list))
        (denote notes) (denote names) (denote links) (denote picker) (denote journal) (denote marks)
        (denote preview) (denote list) (denote panel)
        (commands) (keys) (completion) (minibuffer) (ask) (buffers) (document) (views) (modes) (files) (file-operations)
        (layout) (jump-history) (editing) (kill-ring) (browse-url) (hooks) (options) (tables) (web))

(define %all-prompts '(folder file-type title keywords signature date template))

(define (%prompt-list? v)
  (and (list? v)
       (let loop ([v v])
         (or (null? v)
             (and (memq (car v) %all-prompts) (not (memq (car v) (cdr v))) (loop (cdr v)))))))

(options:define-option prompts '(title keywords) %prompt-list?
  "What denote:new asks, in order: any of title, keywords, signature, date, folder, file-type and template.")

(tables:define-table keymap "The keys of denote's commands, for the user to bind to a prefix.")

(define (%read-line question initial)
  (minibuffer:call-with-setup
    (lambda (prompt) (minibuffer:set-input! prompt initial))
    (lambda () (minibuffer:read question))))

(define (%read-checked question initial parse complain)
  (let loop ([initial initial] [complaint #f])
    (let ([text (minibuffer:call-with-setup
                  (lambda (prompt)
                    (minibuffer:set-input! prompt initial)
                    (when complaint (minibuffer:message! prompt complaint)))
                  (lambda () (minibuffer:read question)))])
      (cond
        [(parse (one-line text))]
        [else (loop text (string-append complain text))]))))

(define (%read-date question initial)
  (let ([answer (%read-checked question initial
                  (lambda (text)
                    (cond
                      [(or (string=? text "") (string=? text initial)) 'none]
                      [else (parse-date text (current-date))]))
                  "Not a date: ")])
    (and (not (eq? answer 'none)) answer)))

(define (%read-from question choices)
  (completion:read question
    (chez:list (completion:source (candidates (list->vector choices)) (in-order)))
    #f))

(define (%read-file-type)
  (let ([first (denote/notes:file-type)])
    (%read-from "File type: "
                (map (lambda (type) (cons (symbol->string type) type))
                     (cons first (remq first '(markdown-yaml markdown-toml org text)))))))

(define (%folder-choices)
  (let* ([roots (denote/notes:root-folders)]
         [first (car roots)]
         [under (string-append first "/")]
         [others (remp (lambda (folder) (string=? folder first)) (denote/notes:subfolders))])
    (cons (cons "./" first)
          (list-sort (lambda (a b) (string<? (car a) (car b)))
                     (map (lambda (folder)
                            (cons (if (and (fx> (string-length folder) (string-length under))
                                           (string=? (substring folder 0 (string-length under)) under))
                                      (string-append (substring folder (string-length under) (string-length folder)) "/")
                                      (string-append (files:abbreviated-path folder) "/"))
                                  folder))
                          others)))))

(define (%read-template)
  (let ([choices (cons (cons "none" #f) (map (lambda (t) (cons (car t) (car t))) (denote/notes:templates)))])
    (%read-from "Template: " choices)))

(define (%read-field prompt title)
  (case prompt
    [(folder) (cons 'folder (%read-from "Folder: " (%folder-choices)))]
    [(file-type) (cons 'file-type (%read-file-type))]
    [(title) (cons 'title (%read-line "Title: " title))]
    [(keywords) (cons 'keywords (denote/picker:read-keywords "Keywords: "))]
    [(signature) (cons 'signature (minibuffer:read "Signature: "))]
    [(date) (let ([date (%read-date "Date (YYYY-MM-DD, or YYYY-MM-DD HH:MM): " "")]) (and date (cons 'date date)))]
    [(template) (and (pair? (denote/notes:templates))
                     (let ([template (%read-template)]) (and template (cons 'template template))))]))

(define (%read-fields asked title)
  (let loop ([asked asked] [fields '()])
    (if (null? asked)
        (reverse fields)
        (let ([field (%read-field (car asked) title)])
          (loop (cdr asked) (if field (cons field fields) fields))))))

(define (%read-fields-after-title title)
  (cons (cons 'title title) (%read-fields (remq 'title (prompts)) "")))

(define (%view) (views:current))

(define (%buffer) (views:buffer (%view)))

(define (%region view)
  (let ([point (views:point view)] [mark (views:mark view)])
    (and mark (not (fx= mark point))
         (cons (fxmin mark point) (fxmax mark point)))))

;; Whitespace at a region's ends belongs to the text around a link made of it.
(define (%words-region view)
  (let ([region (%region view)])
    (and region
         (let* ([doc (buffers:document (views:buffer view))]
                [text (document:text doc (car region) (cdr region))]
                [n (string-length text)])
           (let skip ([i 0])
             (cond
               [(fx= i n) #f]
               [(char-whitespace? (string-ref text i)) (skip (fx+ i 1))]
               [else (let back ([j n])
                       (if (char-whitespace? (string-ref text (fx- j 1)))
                           (back (fx- j 1))
                           (cons (fx+ (car region) i) (fx+ (car region) j))))]))))))

(define (%region-text view)
  (let ([region (%region view)])
    (and region (document:text (buffers:document (views:buffer view)) (car region) (cdr region)))))

(define (%check-writable who buffer)
  (when (buffers:read-only? buffer)
    (error who "the buffer is read-only")))

(define (%link-type buffer)
  (denote/notes:link-type (files:path buffer)))

(define (%show buffer)
  (let* ([view (%view)] [from (views:buffer view)] [left (views:point view)])
    (when (and from (not (eq? from buffer)))
      (jump-history:push! from left view))
    (layout:switch-to-buffer buffer)))

(define (%listed-file buffer)
  (let ([path (and buffer (files:path buffer))])
    (and path (denote/notes:listed-path path))))

(define (%current-note)
  (let* ([buffer (%buffer)]
         [path (and buffer (files:path buffer))])
    (and path
         (begin (denote/notes:notes)
                (and (denote/notes:in-folders? path) (denote/notes:note-at path))))))

(define (%read-new)
  (let ([text (%region-text (%view))])
    (%read-fields (if (commands:prefix-argument) %all-prompts (prompts))
                  (if text (one-line text) ""))))

(commands:define-command (new [fields (%read-new)])
  "Makes a note, asking what denote:prompts lists, or with a prefix argument everything, and shows it; it is saved when you save it. FIELDS is the alist denote/notes:create takes."
  (%show (denote/notes:create fields)))

(define (%read-target question notes)
  (let ([answer (denote/picker:read-note question notes #t)])
    (if (pair? answer) (%read-fields-after-title (cdr answer)) answer)))

;; The preview and the note must share one view: a second display would open a
;; third.
(define (%one-other-view)
  (let ([chosen #f])
    (lambda (buffer)
      (if (and chosen (memq chosen (layout:views)))
          (views:set-buffer! chosen buffer)
          (set! chosen (layout:display-in-other-view buffer)))
      chosen)))

(define (%read-find)
  (let ([action (and (commands:prefix-argument) (%one-other-view))]
        [read-it (lambda () (%read-target "Note: " (denote/notes:notes)))])
    (values (if action (layout:call-with-overriding-action action read-it) (read-it))
            action)))

(commands:define-command (find [(target action) (%read-find)])
  "Visits TARGET, a note chosen by title, keyword or date, in the selected view, or with a prefix argument in another, which ACTION, a display action or #f, chooses. A title that names no note makes a new one; TARGET is then its fields, as denote/notes:create takes them."
  (define (open)
    (cond
      [(string? target) (denote/marks:visit target #f)]
      [target (%show (denote/notes:create target))]))
  (if action
      (layout:call-with-overriding-action action open)
      (open)))

(define (%read-keyword-note)
  (let ([keyword (denote/picker:read-keyword "Keyword: ")])
    (denote/picker:read-note "Note: "
      (filter (lambda (note) (member keyword (denote/notes:note-keywords note))) (denote/notes:notes)))))

(commands:define-command (find-keyword [path (%read-keyword-note)])
  "Asks for a keyword, then visits PATH, one of its notes."
  (when path (denote/marks:visit path #f)))

(define (%jump location)
  (let ([buffer (denote/notes:visit (car location))])
    (jump-history:jump-to buffer (editing:line-position buffer (cadr location) (cddr location)))))

(commands:define-command (search [location (denote/picker:read-match)])
  "Searches the text of the notes as you type and visits LOCATION, the line chosen. What follows # filters the lines found."
  (when location (%jump location)))

(define (%read-linked)
  (let ([note (%current-note)])
    (if (not note)
        (begin (ask:message "Not a note") #f)
        (let* ([identifier (denote/notes:note-identifier note)]
               [others (lambda (notes)
                         (denote/notes:distinct
                                           (remp (lambda (n) (string=? (denote/notes:note-path n) (denote/notes:note-path note)))
                                                 notes)
                                           denote/notes:note-path))]
               [here (others (if identifier (map car (denote/notes:backlinks identifier)) '()))]
               [from (others (filter values
                                     (map (lambda (link)
                                            (let ([to (cdr (assq 'identifier link))])
                                              (and to (denote/notes:find to))))
                                          (denote/notes:note-links note))))])
          (if (and (null? here) (null? from))
              (begin (ask:message "No links to or from this note") #f)
              (denote/picker:read-linked "Linked note: " here from))))))

(commands:define-command (find-linked [path (%read-linked)])
  "Visits PATH, a note that links to this note or that this note links to."
  (when path (denote/marks:visit path #f)))

(define (%insert-link! buffer start end link)
  (buffers:replace! buffer start end link)
  (views:set-point! (%view) (fx+ start (string-length link))))

(define (%read-link-target)
  (let* ([buffer (%buffer)]
         [path (%listed-file buffer)])
    (%check-writable 'denote:link buffer)
    (%read-target "Link to: "
                  (filter (lambda (note)
                            (and (denote/notes:note-identifier note)
                                 (not (equal? (denote/notes:note-path note) path))))
                          (denote/notes:notes)))))

(define (%save-new buffer)
  (unless (denote/notes:save-new?)
    (web:holding-input 'denote (lambda () (files:save-buffer buffer))))
  buffer)

(commands:define-command (link [target (%read-link-target)] [id-only? (and (commands:prefix-argument) #t)])
  "Inserts at point a link to TARGET, a note chosen by title, its path or the fields of a new note, which is then made and saved. A region is replaced and is the link's text. With a prefix argument, the link is the identifier alone."
  (when target
    (let* ([view (%view)]
           [buffer (views:buffer view)]
           [note (denote/notes:note-at (if (string? target) target (files:path (%save-new (denote/notes:create target)))))]
           [region (%words-region view)]
           [description (and region (one-line (document:text (buffers:document buffer) (car region) (cdr region))))]
           [link (denote/notes:link-to note (%link-type buffer) description id-only?)])
      (%insert-link! buffer
                     (if region (car region) (views:point view))
                     (if region (cdr region) (views:point view))
                     link))))

(define (%matches? note words)
  (denote/notes:holds-words?
    (string-append (denote/notes:shown-title note) " " (denote/notes:keyword-words note))
    words))

(define (%read-link-all)
  (let* ([buffer (%buffer)]
         [path (%listed-file buffer)])
    (%check-writable 'denote:link-all buffer)
    (let* ([words (minibuffer:read "Link all notes matching: ")]
           [notes (if (string=? (one-line words) "")
                      #f
                      (filter (lambda (note)
                                (and (denote/notes:note-identifier note)
                                     (not (equal? (denote/notes:note-path note) path))
                                     (%matches? note (completion:components words))))
                              (denote/notes:notes)))])
      (cond
        [(not notes) '()]
        [(null? notes) (ask:message (string-append "No note matches " words)) '()]
        [else (list-sort (lambda (a b) (string-ci<? (denote/notes:shown-title a) (denote/notes:shown-title b)))
                         notes)]))))

(define (%link-lines buffer position notes id-only?)
  (let ([doc (buffers:document buffer)]
        [type (%link-type buffer)])
    (fold-left (lambda (text note)
                 (string-append text "- " (denote/notes:link-to note type #f id-only?) "\n"))
               (if (string=? (document:text doc (document:line-start doc (document:line doc position)) position) "")
                   ""
                   "\n")
               notes)))

(commands:define-command (link-all [notes (%read-link-all)] [id-only? (and (commands:prefix-argument) #t)])
  "Inserts at point a list of links, one line each, to NOTES, those whose title and keywords hold the words asked for; #word matches a keyword. With a prefix argument, each link is the identifier alone."
  (when (pair? notes)
    (let* ([view (%view)]
           [buffer (views:buffer view)]
           [point (views:point view)])
      (%insert-link! buffer point point (%link-lines buffer point notes id-only?)))))

(define (%newlines text)
  (fold-left (lambda (n c) (if (char=? c #\newline) (fx+ n 1) n)) 0 (string->list text)))

(define (%read-extract)
  (let ([view (%view)])
    (%check-writable 'denote:extract (views:buffer view))
    (let ([region (%region view)])
      (cond
        [(not region) (ask:message "Select the text to move") (values #f #f)]
        [else
         (let* ([buffer (views:buffer view)]
                [anchors (cons (buffers:anchor buffer (car region)) (buffers:anchor-after buffer (cdr region)))])
           (values (cons buffer anchors) (%read-fields (prompts) "")))]))))

(commands:define-command (extract [(region fields) (%read-extract)])
  "Moves REGION, the region of the current buffer, to a new note made as denote:new makes one, saved, and leaves a link to it in its place."
  (when region
    (let* ([buffer (car region)]
           [start (buffers:anchor-position (cadr region))]
           [end (buffers:anchor-position (cddr region))]
           [text (document:text (buffers:document buffer) start end)]
           [length (string-length text)]
           [ends-line? (and (fx> length 0) (char=? (string-ref text (fx- length 1)) #\newline))]
           [new (%save-new (denote/notes:create
                             (append fields (chez:list (cons 'body (if ends-line? text (string-append text "\n")))))))]
           [note (denote/notes:note-at (files:path new))]
           [title (denote/notes:note-title note)]
           [link (denote/notes:link-to note (%link-type buffer) (if (string=? title "") #f title)
                                       (string=? title ""))]
           [lines (fx+ (%newlines text) (if ends-line? 0 1))])
      (%check-writable 'denote:extract buffer)
      (buffers:replace! buffer start end (if ends-line? (string-append link "\n") link))
      (ask:message (format "Moved ~a ~a to ~a" lines (if (fx= lines 1) "line" "lines")
                           (denote/notes:shown-title note))))))

(commands:define-command (copy-link)
  "Puts a link to the current note on the kill ring."
  (let ([note (%current-note)])
    (if (and note (denote/notes:note-identifier note))
        (let ([link (denote/notes:link-to note (denote/notes:note-type note))])
          (kill-ring:push! (chez:list link))
          (ask:message (string-append "Copied " link)))
        (ask:message "Not a note"))))

(define (%link-here)
  (or (denote/marks:link-at (%buffer) (views:point (%view)))
      (begin (ask:message "No link here") #f)))

(define (%search-for words)
  (let ([location (denote/picker:read-link-match words)])
    (when location (%jump location))))

(define (%list-named words)
  (denote/list:show (format "*Notes: ~a*" words)
    (lambda (notes)
      (let ([words (completion:components words)])
        (filter (lambda (note) (denote/notes:holds-words? (path-last (denote/notes:note-path note)) words)) notes)))))

(define (%follow-parts identifier query words other-view?)
  (case query
    [(contents) (%search-for words)]
    [(filenames) (%list-named words)]
    [else (denote/marks:follow identifier other-view?)]))

(commands:define-command (follow-link [link (%link-here)] [other-view? (and (commands:prefix-argument) #t)])
  "Follows LINK, the link at point as denote/marks:link-at gives it: shows its note, in another view with a prefix argument, or searches for a query link's words."
  (when link
    (%follow-parts (cdr (assq 'identifier link)) (cdr (assq 'query link)) (cdr (assq 'words link)) other-view?)))

(define (%follow-address address client)
  (let-values ([(identifier search query words) (parse-target (substring address 7 (string-length address)))])
    (%follow-parts identifier query words (and (commands:prefix-argument) #t))))

(define (%read-words)
  (let ([text (%region-text (%view))])
    (one-line (or text (minibuffer:read "Search words: ")))))

(define (%insert-query! query words)
  (unless (string=? words "")
    (let* ([view (%view)]
           [buffer (views:buffer view)]
           [region (%words-region view)])
      (%insert-link! buffer
                     (if region (car region) (views:point view))
                     (if region (cdr region) (views:point view))
                     (format-query-link (%link-type buffer) query words)))))

(commands:define-command (link-search [words (%read-words)])
  "Inserts a link that searches the text of the notes for WORDS, the region or asked for."
  (%insert-query! 'contents words))

(commands:define-command (link-names [words (%read-words)])
  "Inserts a link that lists the notes whose names hold WORDS, the region or asked for."
  (%insert-query! 'filenames words))

(define (%read-day)
  (%read-checked "Day (YYYY-MM-DD): " ""
    (lambda (text)
      (if (string=? text "") (denote/journal:today) (parse-date text (current-date))))
    "Not a date: "))

(define (%read-today)
  (let* ([date (if (commands:prefix-argument) (%read-day) (denote/journal:today))]
         [notes (denote/journal:of-day date)])
    (values date
            (and (pair? notes) (pair? (cdr notes)) (not (denote/journal:holds-encrypted? notes))
                 (denote/picker:read-note "Journal note: " notes)))))

(commands:define-command (today [(date path) (%read-today)])
  "Shows PATH, else the journal note of DATE's day, made and saved if there is none, with point at its end when lines have been captured into it since. With a prefix argument, asks for the day."
  (let ([shown (if path
                   (begin (denote/marks:visit path #f) (%buffer))
                   (let ([buffer (denote/journal:find-or-make date)])
                     (when buffer (%show buffer))
                     buffer))])
    (when (and shown (denote/journal:take-captured! shown))
      (views:set-point! (%view) (fx- (document:length (buffers:document shown)) 1)))))

(define (%go-day step)
  (let* ([note (%current-note)]
         [date (if (and note (denote/journal:journal-note? note))
                   (identifier-date (denote/notes:note-identifier note))
                   (denote/journal:today))]
         [found (denote/journal:neighbour date step)])
    (if found
        (denote/marks:visit (denote/notes:note-path found) #f)
        (ask:message (format "No journal note ~a ~a" (if (fx= step 1) "after" "before")
                             (denote/journal:day-text date))))))

(commands:define-command (previous-day)
  "Visits the journal note of the nearest day before this journal note's, else before today."
  (%go-day -1))

(commands:define-command (next-day)
  "Visits the journal note of the nearest day after this journal note's, else after today."
  (%go-day 1))

(commands:define-command (capture [text (minibuffer:read "Capture: ")])
  "Adds TEXT as a line of today's journal note, without leaving the current buffer."
  (denote/journal:capture text))

(define (%finds-paths? buffer)
  (and (exists (lambda (mode) (tables:ref file-operations:path-finders mode #f))
               (modes:ancestry (modes:major-mode buffer)))
       #t))

(define (%read-files)
  (let* ([view (%view)]
         [buffer (views:buffer view)]
         [paths (cond
                  [(%finds-paths? buffer) (file-operations:chosen-paths view #f)]
                  ;; A visited symbolic link is renamed, not the file it
                  ;; leads to, which may be outside the note folders.
                  [(%listed-file buffer) => chez:list]
                  [else (let ([path (denote/picker:read-note "Note: ")])
                          (if path (chez:list path) '()))])])
    (web:holding-input 'denote
      (lambda () (remp (lambda (path) (eq? (files:kind path) 'folder)) paths)))))

(define (%keywords-text keywords)
  (fold-left (lambda (text keyword) (if (string=? text "") keyword (string-append text "," keyword)))
             ""
             keywords))

(define (%date-text date)
  (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d" (date-year date) (date-month date) (date-day date)
          (date-hour date) (date-minute date)))

;; An answer left as it was is no change, so a file keeps what the question
;; showed.
(define (%read-changes note one? all?)
  (define (question what)
    (if one?
        (format "New ~a: " what)
        (format "New ~a for ~a: " what (path-last (denote/notes:note-path note)))))
  (define (changed key new old same?)
    (if (same? new old) '() (chez:list (cons key new))))
  (let* ([title (denote/notes:note-title note)]
         [keywords (denote/notes:note-keywords note)]
         [signature (or (denote/notes:note-signature note) "")]
         [new-title (%read-line (question "title") title)]
         [new-keywords (denote/picker:read-keywords (question "keywords") (%keywords-text keywords))]
         [new-signature (if all? (%read-line (question "signature") signature) signature)]
         [date (denote/notes:note-date note)]
         [new-date (and all? (%read-date (question "date") (if date (%date-text date) "")))])
    (append (changed 'title new-title title string=?)
            (changed 'keywords new-keywords keywords equal?)
            (changed 'signature new-signature signature string=?)
            (if new-date (chez:list (cons 'date new-date)) '()))))

(define (%read-rename paths)
  (and (pair? paths)
       (let ([one? (null? (cdr paths))]
             [all? (and (commands:prefix-argument) #t)])
         (denote/notes:rename-plan paths
           (lambda (note) (%read-changes note one? all?))
           denote/preview:progress))))

(commands:define-command (rename [plan (%read-rename (%read-files))])
  "Renames the file of the current buffer, or the listed or marked files, and rewrites their front matter, asking for each file's title and keywords, and with a prefix argument its signature and date; PLAN, a plan of denote/notes, is shown and asked about first."
  (when plan (denote/preview:confirm! plan)))

(define (%read-rename-note)
  (let ([path (denote/picker:read-note "Rename note: ")])
    (%read-rename (if path (chez:list path) '()))))

(commands:define-command (rename-note [plan (%read-rename-note)])
  "Asks for a note, then renames it as denote:rename does."
  (when plan (denote/preview:confirm! plan)))

(commands:define-command (rename-from-front-matter [paths (%read-files)])
  "Renames the files PATHS after what their front matter says, keeping their identifiers, after showing what would change."
  (unless (null? paths)
    (denote/preview:confirm! (denote/notes:from-front-matter paths denote/preview:progress))))

(define (%plan-keywords paths change)
  (denote/notes:rename-plan paths
    (lambda (note)
      (let* ([keywords (denote/notes:note-keywords note)]
             [new (change keywords)])
        (and new (chez:list (cons 'keywords new)))))
    denote/preview:progress))

(define (%slugs words)
  (remove "" (map keyword-slug words)))

(define (%read-add-keywords)
  (let* ([paths (%read-files)]
         [added (if (null? paths) '() (%slugs (denote/picker:read-keywords "Add keywords: ")))])
    (and (pair? added)
         (%plan-keywords paths
           (lambda (keywords)
             (let* ([had (%slugs keywords)]
                    [new (remp (lambda (keyword) (member keyword had)) added)])
               (and (pair? new) (append keywords new))))))))

(commands:define-command (add-keywords [plan (%read-add-keywords)])
  "Adds keywords to the file of the current buffer, or to the listed or marked files, after showing what would change."
  (when plan (denote/preview:confirm! plan)))

(define (%read-remove-keywords)
  (let* ([paths (%read-files)]
         [removed (if (null? paths)
                      '()
                      (%slugs (denote/picker:read-keywords "Remove keywords: " "" (denote/notes:file-keywords paths))))])
    (and (pair? removed)
         (%plan-keywords paths
           (lambda (keywords)
             (let ([kept (remp (lambda (keyword) (member (keyword-slug keyword) removed)) keywords)])
               (and (fx< (length kept) (length keywords)) kept)))))))

(commands:define-command (remove-keywords [plan (%read-remove-keywords)])
  "Removes keywords from the file of the current buffer, or from the listed or marked files, after showing what would change."
  (when plan (denote/preview:confirm! plan)))

(define (%read-new-keyword)
  (%read-checked "New keyword (empty removes): " ""
    (lambda (text)
      (if (string=? text "")
          ""
          (let ([slug (keyword-slug text)])
            (and (not (string=? slug "")) slug))))
    "Not a keyword: "))

(define (%read-rename-keyword)
  (denote/notes:notes)
  (let ([old (denote/picker:read-keyword "Rename keyword: " (denote/notes:keywords #t))])
    (and (not (string=? old ""))
         (let ([new (%read-new-keyword)]
               [paths (map denote/notes:note-path
                           (filter (lambda (note) (member old (denote/notes:note-all-keywords note)))
                                   (denote/notes:notes)))])
           (%plan-keywords paths
             (lambda (keywords)
               (map (lambda (keyword) (if (string=? (keyword-slug keyword) old) new keyword))
                    keywords)))))))

(commands:define-command (rename-keyword [plan (%read-rename-keyword)])
  "Renames a keyword in every note that has it, or removes it with an empty new keyword, after showing what would change."
  (when plan (denote/preview:confirm! plan)))

(commands:define-command (backlinks)
  "Shows the panel of the links to and from the current note, and selects it."
  (denote/notes:notes)
  (denote/panel:show))

(commands:define-command (list)
  "Shows the list of notes in the selected view."
  (denote/list:show "*Notes*" values))

(define (%sharing notes)
  (let ([counts (make-hashtable string-hash string=?)])
    (for-each (lambda (note)
                (let ([identifier (denote/notes:note-identifier note)])
                  (when identifier
                    (hashtable-update! counts identifier (lambda (n) (fx+ n 1)) 0))))
              notes)
    (filter (lambda (note)
              (let ([identifier (denote/notes:note-identifier note)])
                (and identifier (fx> (hashtable-ref counts identifier 0) 1))))
            notes)))

(commands:define-command (duplicates)
  "Lists the notes that share an identifier with another."
  (if (null? (%sharing (denote/notes:notes)))
      (ask:message "No two notes share an identifier")
      (denote/list:show "*Duplicate notes*" %sharing)))

(define (%read-link-into)
  (let ([chosen (file-operations:chosen-paths (%view) #f)]
        [open (filter denote/notes:note-buffer? (buffers:all))])
    (if (null? open)
        (begin (ask:message "No note is open") (values #f '()))
        (let* ([buffer (completion:read "Link into: "
                         (chez:list (completion:source
                                      (candidates (list->vector
                                                    (map (lambda (b) (cons (buffers:name b) b)) open)))
                                      (in-order)
                                      (category completion:buffer-category)))
                         #f)]
               [path (and (buffers:buffer? buffer) (%listed-file buffer))])
          (values (and path buffer)
                  (filter (lambda (note)
                            (and (denote/notes:note-identifier note)
                                 (not (equal? (denote/notes:note-path note) path))))
                          (filter values (map denote/notes:note-at chosen))))))))

(commands:define-command (link-into [(buffer notes) (%read-link-into)])
  "Adds to BUFFER, a note asked for, at its point, a list of links to NOTES, the marked notes of a list or the one at point."
  (when (and buffer (pair? notes))
    (%check-writable 'denote:link-into buffer)
    (let* ([view (chez:find (lambda (v) (eq? (views:buffer v) buffer)) (layout:views))]
           [position (if view (views:point view) (views:last-point buffer))]
           [text (%link-lines buffer position notes #f)])
      (buffers:replace! buffer position position text)
      (let ([end (fx+ position (string-length text))])
        (if view (views:set-point! view end) (views:set-last-point! buffer end)))
      (ask:message (format "Added ~a ~a to ~a" (length notes) (if (null? (cdr notes)) "link" "links")
                           (buffers:name buffer))))))

(define %filtering #f)

(define (%filter-input-changed prompt)
  (when (and %filtering (eq? prompt (car %filtering)))
    (denote/list:set-filter! (cdr %filtering) (minibuffer:input prompt))))

(commands:define-command (filter-list)
  "Filters the list of notes as you type: words in any order over title, #keywords, date and folder."
  (let* ([buffer (%buffer)]
         [before (denote/list:filter-words buffer)])
    (define (filter-by words)
      (set! %filtering #f)
      (denote/list:set-filter! buffer words))
    (guard (c [(cancelled? c) (filter-by before) (raise c)])
      (filter-by (minibuffer:call-with-setup
                   (lambda (prompt)
                     (set! %filtering (cons prompt buffer))
                     (minibuffer:set-input! prompt before))
                   (lambda () (minibuffer:read "Filter: ")))))))

(define (%link-target view)
  (let* ([buffer (views:buffer view)]
         [link (denote/marks:link-at buffer (views:point view))]
         [identifier (and link (cdr (assq 'identifier link)))]
         [note (and identifier (denote/notes:find identifier))])
    (and note
         (completion:make-target denote/picker:note (denote/notes:note-path note)
                                 (denote/notes:shown-title note) (cdr (assq 'start link)) (cdr (assq 'end link))))))

(for-each
  (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (chez:list (cons "n" new) (cons "f" find) (cons "s" search) (cons "d" list) (cons "k" find-keyword)
             (cons "l" link) (cons "L" link-all) (cons "b" backlinks) (cons "o" find-linked) (cons "x" extract)
             (cons "y" copy-link) (cons "r" rename) (cons "R" rename-from-front-matter) (cons "+" add-keywords)
             (cons "-" remove-keywords) (cons "j" today) (cons "[" previous-day) (cons "]" next-day)
             (cons "c" capture) (cons "q c" link-search) (cons "q f" link-names)))

(for-each
  (lambda (binding) (keys:bind! denote/list:keymap (car binding) (cdr binding)))
  (chez:list (cons "R" rename) (cons "+" add-keywords) (cons "-" remove-keywords) (cons "L" link-into)
             (cons "/" filter-list)))

(keys:bind! denote/marks:link-keymap "C-c C-o" follow-link)
(keys:bind! denote/marks:link-keymap "<mouse-1>" follow-link)
(keys:bind! denote/picker:note-action-keymap "l" link)
(keys:bind! denote/picker:note-action-keymap "r" rename-note)
(tables:set! commands:region-commands new #t)
(tables:set! commands:region-commands extract #t)
(tables:set! commands:region-commands link-search #t)
(tables:set! commands:region-commands link-names #t)
(tables:set! browse-url:handlers "denote" %follow-address)
(hooks:add! completion:target-finders %link-target -35)
(hooks:add! minibuffer:input-changed %filter-input-changed)

(tables:set! commands:command-modes denote/list:sort-by-clicked '())
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (chez:list backlinks capture copy-link duplicates extract find find-keyword find-linked follow-link link
        link-all link-names link-search list new next-day previous-day rename-from-front-matter rename-keyword
        rename-note search today))
