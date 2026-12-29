#!tuna
(plugin (denote picker))
(import (denote notes) (denote names)
        (completion) (minibuffer) (grep search)
        (buffers) (document) (views) (files) (layout) (faces) (jump-history) (processes) (hooks) (options) (tables) (web)
        (commands) (editing) (keys) (ask))

(completion:define-category note "Notes, valued by their paths.")

(completion:define-category link-target "Notes a link typed after [[ may name, valued by the note.")

(completion:define-category keyword "The keywords of notes.")

(tables:define-table note-action-keymap "The actions on notes.")

(define %new-group "Make a new note with this title")

(define (%padded s width)
  (if (fx< (string-length s) width)
      (string-append s (make-string (fx- width (string-length s)) #\space))
      s))

(define (%widest strings most)
  (fxmin most (fold-left (lambda (width s) (fxmax width (string-length s))) 0 strings)))

(define (%details note)
  (let* ([path (denote/notes:note-path note)]
         [folder (path-parent path)]
         [root (denote/notes:note-folder note)]
         [places (append (if (and root (not (string=? folder root)))
                             (list (string-append (substring folder (fx+ (string-length root) 1) (string-length folder)) "/"))
                             '())
                         (if (denote/notes:note-unsaved? note) '("not saved") '()))])
    (and (pair? places)
         (fold-left (lambda (all place) (string-append all "  " place)) (car places) (cdr places)))))

(define (%rows notes)
  (let ([title-width (%widest (map denote/notes:signed-title notes) 48)]
        [keyword-width (%widest (map denote/notes:keyword-words notes) 30)]
        [faces (make-hashtable string-hash string=?)])
    (define (row note)
      (let* ([title (%padded (denote/notes:signed-title note) title-width)]
             [keywords (denote/notes:keyword-words note)]
             [middle (if (fx= keyword-width 0) "" (string-append "  " (%padded keywords keyword-width)))]
             [day (day-text (denote/notes:note-date note))]
             [text (string-append title middle "  " day)]
             [signature (denote/notes:note-signature note)]
             [keywords-at (fx+ (string-length title) 2)]
             [day-at (fx- (string-length text) (string-length day))])
        (hashtable-set! faces (denote/notes:note-path note)
          (append
            (if signature (list (list 0 (string-length signature) '((face . denote.signature)))) '())
            (if (string=? keywords "")
                '()
                (list (list keywords-at (fx+ keywords-at (string-length keywords)) '((face . denote.keyword)))))
            (if (string=? day "") '() (list (list day-at (string-length text) '((face . denote.date)))))))
        (vector text (denote/notes:note-path note) (%details note))))
    (values (lambda (notes) (list->vector (map row notes))) faces)))

;; A preview opens a file, which shows an attachment or an encrypted note as
;; bytes.
(define (%call-with-preview procedure)
  (layout:call-with-display-view
    (lambda (display-view)
      (let-values ([(show end) (completion:file-preview display-view)])
        (define (previewed path)
          (and path (text-name? (path-last path)) (not (encrypted-name? (path-last path))) path))
        (procedure (lambda (path) (show (previewed path)))
                   (lambda (path) (end (previewed path))))))))

(define (%note-source rows-of faces notes title show end)
  (completion:source
    (candidates (rows-of notes))
    (in-order)
    (title title)
    (category note)
    (faces (lambda (text path) (hashtable-ref faces path '())))
    (preview show end)))

(define %new-source
  (completion:source
    (own-matching)
    (candidates (lambda (input)
                  (if (string=? (one-line input) "")
                      (vector)
                      (vector (vector input (cons 'new input) #f)))))
    (group (lambda (text value) %new-group))))

(define read-note
  (case-lambda
    [(question) (read-note question (denote/notes:notes) #f)]
    [(question notes) (read-note question notes #f)]
    [(question notes new?)
     "Reads one of NOTES with QUESTION and returns its path, or with NEW? (new . title) for a title that names none, or #f for an empty answer."
     (unless (and (string? question) (list? notes) (for-all denote/notes:note? notes))
       (assertion-violation 'denote/picker:read-note "not a question and a list of notes" question notes))
     (let-values ([(rows-of faces) (%rows notes)])
       (let ([answer (%call-with-preview
                       (lambda (show end)
                         (let ([source (%note-source rows-of faces notes #f show end)])
                           (if new?
                               (completion:read-or-input question (list source %new-source) #f)
                               (completion:read question (list source) #f)))))])
         (cond
           [(pair? answer) answer]
           [(hashtable-contains? faces answer) answer]
           [(string=? (one-line answer) "") #f]
           [else (cons 'new answer)])))]))

(define (read-linked question here from)
  "Reads with QUESTION one of the notes HERE, under Links here, or FROM, under Links from here, and returns its path."
  (let-values ([(rows-of faces) (%rows (append here from))])
    (%call-with-preview
      (lambda (show end)
        (completion:read question
          (list (%note-source rows-of faces here "Links here" show end)
                (%note-source rows-of faces from "Links from here" show end))
          #f)))))

(define (%keyword-counts infer?)
  (let ([counts (make-hashtable string-hash string=?)])
    (for-each (lambda (known)
                (let ([slug (keyword-slug known)])
                  (unless (string=? slug "") (hashtable-set! counts slug 0))))
              (denote/notes:known-keywords))
    (for-each (lambda (pair)
                (when (or infer? (hashtable-contains? counts (car pair)))
                  (hashtable-set! counts (car pair) (cdr pair))))
              (denote/notes:keywords))
    (let-values ([(names numbers) (hashtable-entries counts)])
      (list-sort (lambda (a b) (string<? (car a) (car b)))
                 (vector->list (vector-map cons names numbers))))))

(define (%note-count n)
  (if (fx= n 1) "1 note" (format "~a notes" n)))

(define (%chosen-length input)
  (let loop ([i (string-length input)])
    (cond
      [(fx= i 0) 0]
      [(char=? (string-ref input (fx- i 1)) #\,)
       (let skip ([j i])
         (if (and (fx< j (string-length input)) (char=? (string-ref input j) #\space))
             (skip (fx+ j 1))
             j))]
      [else (loop (fx- i 1))])))

(define (%words-of input)
  (let loop ([cs (string->list input)] [word '()] [words '()])
    (define (with-word)
      (let ([w (one-line (list->string (reverse word)))])
        (if (or (string=? w "") (member w words)) words (cons w words))))
    (cond
      [(null? cs) (reverse (with-word))]
      [(char=? (car cs) #\,) (loop (cdr cs) '() (with-word))]
      [else (loop (cdr cs) (cons (car cs) word) words)])))

(define read-keywords
  (case-lambda
    [(question) (read-keywords question "" #f)]
    [(question initial) (read-keywords question initial #f)]
    [(question initial offered)
     "Reads with QUESTION any number of keywords, separated by commas, starting from INITIAL, and returns them as a list of strings. OFFERED is the list of keywords to offer, #f for those of the notes and denote/notes:known-keywords."
     (let ([known (if offered
                      (let ([counts (denote/notes:keywords #t)])
                        (map (lambda (keyword) (cons keyword (cond [(assoc keyword counts) => cdr] [else 0])))
                             (list-sort string<? offered)))
                      (%keyword-counts (denote/notes:infer-keywords?)))])
       (%words-of
         ;; Nothing may be selected, or RET would add a keyword nobody typed.
         (options:with ([completion:read-preselect 'none])
           (minibuffer:call-with-setup
             (lambda (p) (minibuffer:set-input! p initial))
             (lambda ()
               (completion:read-or-input question
                 (list (completion:source
                         (split %chosen-length)
                         (category keyword)
                         (in-order)
                         (candidates
                           (lambda (prefix)
                             (let ([chosen (map keyword-slug (%words-of prefix))])
                               (list->vector
                                 (map (lambda (pair)
                                        (vector (car pair) (string-append prefix (car pair)) (%note-count (cdr pair))))
                                      (remp (lambda (pair) (member (car pair) chosen)) known))))))))
                 #f))))))]))

(define read-keyword
  (case-lambda
    [(question) (read-keyword question (denote/notes:keywords))]
    [(question counts)
     "Reads with QUESTION one of the keywords of COUNTS, pairs of a keyword and how many notes have it, by default those of the notes' names."
     (completion:read question
       (list (completion:source
               (category keyword)
               (in-order)
               (candidates (list->vector
                             (map (lambda (pair) (vector (car pair) (car pair) (%note-count (cdr pair))))
                                  counts)))))
       #f)]))

(define (%by-path notes)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (note) (hashtable-set! table (denote/notes:note-path note) note)) notes)
    table))

;; rg searches several folders one after another, so its own sorting cannot
;; put the newest note first. The lines are held until the search ends and
;; sorted by file name, which begins with the note's identifier.
(define (%newest-first stream keep?)
  (lambda (emit)
    (let* ([chunks '()]
           [changed? #f]
           [receive
             (stream
               (lambda (v)
                 (cond
                   [(eq? v 'clear)
                    (set! chunks '())
                    (set! changed? #t)]
                   [(eq? v 'done)
                    (when changed?
                      (set! changed? #f)
                      (let ([lines (filter (lambda (c) (keep? (cadr c)))
                                           (apply append (map vector->list (reverse chunks))))])
                        (emit 'clear)
                        (emit (list->vector
                                (list-sort (lambda (a b) (string>? (path-last (cadr a)) (path-last (cadr b))))
                                           lines)))))
                    (emit 'done)]
                   [else
                    (set! chunks (cons v chunks))
                    (set! changed? #t)])))])
      receive)))

(define (%path-and-line-row text location)
  (substring text (fx+ (string-length (car location)) 1) (string-length text)))

(define (%title-of notes)
  (let ([path #f] [title #f])
    (lambda (text location)
      (unless (eq? (car location) path)
        (set! path (car location))
        (let ([note (hashtable-ref notes path #f)])
          (set! title (if note
                          (string-append (denote/notes:shown-title note) "  " (day-text (denote/notes:note-date note)))
                          path))))
      title)))

(define (%read-search input components history)
  (cond
    [(not (processes:program-path (car (grep/search:command-line))))
     (ask:message "denote:search needs rg")
     #f]
    [else
     (let* ([notes (%by-path (denote/notes:notes))]
            [folders (filter file-directory? (denote/notes:root-folders))])
       (and (pair? folders)
            (layout:call-with-display-view
              (lambda (display-view)
                (let-values ([(show end) (completion:location-preview display-view jump-history:after-jump)])
                  (minibuffer:call-with-setup
                    (lambda (p) (minibuffer:set-input! p input))
                    (lambda ()
                      (completion:read "Search notes: "
                        (list (completion:source
                                (stream
                                  (%newest-first
                                    (grep/search:stream 'denote:search (car folders) folders
                                      (list "--follow" "--no-messages" "--iglob=*.md" "--iglob=*.org" "--iglob=*.txt")
                                      components completion:async-min-input completion:async-delay)
                                    (lambda (path) (hashtable-contains? notes path))))
                                (split grep/search:split)
                                (in-order)
                                (group (%title-of notes) %path-and-line-row)
                                (category completion:location-category)
                                (preview show end)))
                        history))))))))]))

(define (read-match)
  "Searches the notes' text as it is typed and returns the location of the line chosen, (path line . column), or #f when nothing can search."
  (%read-search "" completion:components minibuffer:history))

(define (%option? component) (char=? (string-ref component 0) #\-))

;; A link's words are searched and never read as rg's options, such as
;; --pre, which runs a program on each file: not as they come, and not
;; after the input is edited.
(define (%words-only search)
  (map (lambda (component) (if (%option? component) (string-append "\\" component) component))
       (completion:components (%without-nul search))))

;; A program takes no argument holding one.
(define (%without-nul s)
  (list->string (remv #\nul (string->list s))))

;; The same backslashes in the input keep it harmless where it is copied.
(define (%escaped words)
  (let loop ([cs (string->list words)] [before #\space] [out '()])
    (if (null? cs)
        (list->string (reverse out))
        (let ([c (car cs)])
          (loop (cdr cs) c
                (if (and (char=? c #\-) (or (char-whitespace? before) (char=? before #\#)))
                    (cons* c #\\ out)
                    (cons c out)))))))

(define (read-link-match words)
  "As read-match, starting from WORDS, a contents query link's: each word is searched for, never read as an option of rg, and no history keeps them."
  (unless (string? words)
    (assertion-violation 'denote/picker:read-link-match "not a string" words))
  (%read-search (string-append (%escaped (%without-nul words)) "#") %words-only #f))

(define (buffer-source display-view)
  "A source of the open note buffers for buffer-picker:sources, hidden until the read is narrowed with n."
  (let* ([view (views:current)]
         [current (and view (views:buffer view))]
         [open (filter denote/notes:note-buffer? (buffers:all))]
         [ordered (if (memq current open) (append (remq current open) (list current)) open)]
         [shown #f])
    (completion:source
      (candidates (list->vector (map (lambda (b) (cons (buffers:name b) b)) ordered)))
      (in-order)
      (title "Notes")
      (narrow #\n)
      (hidden)
      (category completion:buffer-category)
      (preview (lambda (b)
                 (cond
                   [b (set! shown (display-view b)) (views:preview-buffer! shown b)]
                   [shown (views:end-preview! shown)]))
               (lambda (chosen) (when shown (views:end-preview! shown)))))))

(define (%opening doc point)
  (let loop ([q point])
    (cond
      [(fx< q 2) #f]
      [(and (eqv? (document:token doc (fx- q 1)) #\[) (eqv? (document:token doc (fx- q 2)) #\[))
       (fx- q 2)]
      [(let ([t (document:token doc (fx- q 1))])
         (or (not (char? t)) (memv t '(#\[ #\] #\newline))))
       #f]
      [else (loop (fx- q 1))])))

;; The completion has already replaced what was typed with the note's title,
;; so the link takes the place of everything from the [[.
(define (%finish-link! b at target)
  (let* ([view (views:current)] [open (buffers:anchor-position at)] [point (views:point view)]
         [doc (buffers:document b)])
    (when (and (eq? (views:buffer view) b) (fx<= (fx+ open 2) point)
               (string=? (document:text doc open (fx+ open 2)) "[["))
      (let ([end (if (and (fx<= (fx+ point 2) (document:length doc))
                          (string=? (document:text doc point (fx+ point 2)) "]]"))
                     (fx+ point 2)
                     point)]
            [link (denote/notes:link-to target (denote/notes:link-type (files:path b)))])
        (buffers:replace! b open end link)
        (views:set-point! view (fx+ open (string-length link)))))))

(define (%link-source b at)
  (completion:source
    (candidates
      (lambda (prefix)
        (let* ([path (files:path b)]
               [parts (parse-name (path-last path))]
               [own (and parts (cdr (assq 'identifier parts)))])
          (list->vector
            (map (lambda (n) (vector (denote/notes:shown-title n) n (day-text (denote/notes:note-date n))))
                 (filter (lambda (n)
                           (let ([identifier (denote/notes:note-identifier n)])
                             (and identifier (not (equal? identifier own)))))
                         (or (denote/notes:cached) '())))))))
    (category link-target)
    (in-order)
    (exit (lambda (target status)
            (when (eq? status 'finished)
              (%finish-link! b at target))))))

(define (link-region)
  "A completion:find-region entry: in a note buffer, the text after a [[ on point's line, completed with the notes' titles."
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (and b
         (denote/notes:note-buffer? b)
         (let* ([point (views:point view)] [open (%opening (buffers:document b) point)])
           (and open
                (completion:region (fx+ open 2) point
                  (list (%link-source b (buffers:anchor b open)))))))))

(define (%typed-brackets? view)
  (let ([point (views:point view)] [doc (buffers:document (views:buffer view))])
    (and (fx>= point 2)
         (eqv? (document:token doc (fx- point 1)) #\[)
         (eqv? (document:token doc (fx- point 2)) #\[))))

;; Runs after every command, so what nearly always fails is tried first.
(define (%start-at-brackets command)
  (let ([view (views:current)])
    (when (and view (views:buffer view) (%typed-brackets? view))
      (let ([client (web:current-client)])
        (when (and client
                   (or (eq? command editing:self-insert)
                       (eq? (keys:command-remapping client editing:self-insert) command))
                   (denote/notes:note-buffer? (views:buffer view))
                   (not (completion:current-session)))
          (completion:start-at-point 0))))))

(define (%annotate-details session)
  (lambda (value details)
    (if details (list (cons faces:shadow details)) '())))

(tables:set! completion:annotators note %annotate-details)
(tables:set! completion:annotators link-target %annotate-details)
(tables:set! completion:annotators keyword %annotate-details)
(tables:set! completion:category-default-styles note (list completion:any-order))
(tables:set! completion:category-default-styles link-target (list completion:any-order))
(tables:set! completion:action-keymaps note (list note-action-keymap completion:file-action-keymap))
(hooks:add! completion:find-region link-region -20)
(hooks:add! commands:after-command %start-at-brackets)
