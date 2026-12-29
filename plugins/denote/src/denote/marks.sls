#!tuna
(plugin (denote marks))
(import (denote notes) (denote names) (denote links) (denote front-matter)
        (buffers) (document) (views) (files) (files attributes) (dired) (layout) (jump-history) (docs-at-point) (haml) (web)
        (hooks) (options) (tables) (ask))

(options:define-option name-buffers? #t boolean?
  "When true, the buffer of a note is called by the note's title.")

(tables:define-table link-keymap "Keys on a link to a note.")

(buffers:define-layer links (priority 10) (evaporate) (keymap link-keymap))

;; Markdown follows its own link form by its own keys, which these must not
;; hide.
(buffers:define-layer markdown-links (priority 10) (evaporate))

(buffers:define-layer listed-names (priority 5) (evaporate))

(define (%name-face kind)
  (case kind
    [(identifier) 'denote.identifier]
    [(signature) 'denote.signature]
    [(title) 'denote.title]
    [(keyword) 'denote.keyword]
    [(delimiter) 'denote.delimiter]))

(define (%colour-entry! layer entry)
  (let ([path (dired:entry-path entry)])
    (unless (eq? (file-attributes-type (dired:entry-attributes entry)) (file-type folder))
      (let ([parts (and (denote/notes:in-folders? path) (name-parts (path-last path)))]
            [start (fx+ (document:node-start entry) 1)])
        (for-each (lambda (part)
                    (buffers:add-span! layer (fx+ start (car part)) (fx+ start (cadr part))
                                       (list (cons 'face (%name-face (caddr part))))))
                  (or parts '()))))))

(define (%colour-names! listing)
  (let ([layer (buffers:layer listing listed-names)]
        [length (document:length (buffers:document listing))])
    (buffers:set-spans! layer 0 length '())
    (for-each (lambda (entry) (%colour-entry! layer entry)) (dired:entries listing))))

(define (%draw-title node view)
  (haml (:span.denote-link-title (document:node-attribute node 'text ""))))

(buffers:define-kind %title (content atom) (draw %draw-title))

(define %characters (document:unit characters))

(define (%line-end doc line)
  (if (fx< line (document:line doc (document:length doc)))
      (document:line-start doc (fx+ line 1))
      (document:length doc)))

(define (%links-between buffer start end)
  (let* ([doc (buffers:document buffer)]
         [text (document:text doc start end)]
         [before (document:offset doc start %characters)])
    (define (position i)
      ;; Position 0 is before the buffer's root node, where no span goes.
      (fxmax 1 (document:position doc (fx+ before i) %characters)))
    (map (lambda (link)
           (let ([from (cdr (assq 'start link))] [to (cdr (assq 'end link))])
             (cons* (cons 'start (position from))
                    (cons 'end (position to))
                    (cons 'markdown? (and (char=? (string-ref text from) #\[)
                                          (not (char=? (string-ref text (fx+ from 1)) #\[))))
                    (remp (lambda (field) (memq (car field) '(start end description-start description-end))) link))))
         (find-links text))))

(define (%span-value face title chip?)
  (append (list (cons 'face face))
          (if title (list (cons 'title title)) '())
          (if chip? (list (cons 'after (%title (list (cons 'text title))))) '())))

(define (%link-value link)
  (let ([identifier (cdr (assq 'identifier link))])
    (cond
      [(not identifier) (%span-value 'denote.query-link #f #f)]
      [(denote/notes:find identifier)
       => (lambda (note)
            (%span-value 'denote.link (denote/notes:shown-title note)
                         (let ([description (cdr (assq 'description link))])
                           (or (not description) (string=? description "")))))]
      [(denote/notes:scanned?)
       (%span-value 'denote.dead-link (string-append "No note with identifier " identifier) #f)]
      [else (%span-value 'denote.link #f #f)])))

(define (%paint! buffer start end)
  (let* ([path (files:path buffer)]
         [markdown? (and path (string-ci=? (name-extension (path-last path)) ".md"))]
         [found (%links-between buffer start end)])
    (define (spans wanted)
      (map (lambda (link)
             (list (cdr (assq 'start link)) (cdr (assq 'end link)) (%link-value link)))
           (filter (lambda (link) (eq? (and markdown? (cdr (assq 'markdown? link))) wanted)) found)))
    (buffers:set-spans! (buffers:layer buffer links) start end (spans #f))
    (buffers:set-spans! (buffers:layer buffer markdown-links) start end (spans #t))))

;; The buffers marked, weakly held, each with its file's path, which files
;; forgets before a kill's other hooks see the buffer.
(define %notes (make-weak-eq-hashtable))

(define (repaint! buffer)
  "Marks the links of BUFFER again."
  (%paint! buffer 0 (document:length (buffers:document buffer))))

(define (%unmark! buffer)
  (let ([length (document:length (buffers:document buffer))])
    (buffers:set-spans! (buffers:layer buffer links) 0 length '())
    (buffers:set-spans! (buffers:layer buffer markdown-links) 0 length '())))

(define (%look! buffer)
  (cond
    [(denote/notes:note-buffer? buffer)
     (eq-hashtable-set! %notes buffer (files:path buffer))
     (repaint! buffer)]
    [(eq-hashtable-ref %notes buffer #f)
     (eq-hashtable-delete! %notes buffer)
     (%unmark! buffer)]))

(define (%edited! buffer edit)
  (when (eq-hashtable-ref %notes buffer #f)
    (let* ([doc (buffers:document buffer)]
           [start (buffers:edit-start edit)]
           [end (fxmin (document:length doc) (fx+ start (buffers:piece-length (buffers:edit-inserted edit))))])
      (%paint! buffer
               (document:line-start doc (document:line doc (fxmin start (document:length doc))))
               (%line-end doc (document:line doc end))))))

;; Kept to leave a name the user gave a buffer.
(define %names (make-weak-eq-hashtable))

(define (%buffer-title buffer)
  (let* ([name (path-last (files:path buffer))]
         [text (document:text (buffers:document buffer))]
         [front (read-front-matter text (front-matter-type (name-extension name) text (denote/notes:file-type)))]
         [written (and front (cdr (assq 'title front)))])
    (one-line
      (or written
          (let* ([parts (parse-name name)] [title (and parts (cdr (assq 'title parts)))])
            (if title (title-from-slug title) ""))))))

(define (%called? name title)
  (let ([n (string-length name)] [t (string-length title)])
    (and (fx>= n t)
         (string=? (substring name 0 t) title)
         (or (fx= n t)
             (and (fx> n (fx+ t 2))
                  (char=? (string-ref name t) #\<)
                  (char=? (string-ref name (fx- n 1)) #\>)
                  (for-all char-numeric? (string->list (substring name (fx+ t 1) (fx- n 1)))))))))

(define (%name! buffer)
  (when (and (name-buffers?) (eq-hashtable-ref %notes buffer #f))
    (let ([mine (eq-hashtable-ref %names buffer #f)]
          [name (buffers:name buffer)])
      (when (or (not mine) (string=? name mine))
        (let ([title (%buffer-title buffer)])
          (unless (or (string=? title "") (%called? name title))
            (buffers:rename! buffer (buffers:free-name title))))
        (eq-hashtable-set! %names buffer (buffers:name buffer))))))

(define (%visited! buffer)
  (%look! buffer)
  (%name! buffer))

(define (%path-changed! buffer old new)
  ;; files has just named the buffer after its new file.
  (eq-hashtable-set! %names buffer (buffers:name buffer))
  (%visited! buffer))

(define (%created! note)
  (let ([buffer (files:buffer-visiting (denote/notes:note-path note))])
    (when buffer
      ;; A new note is shown ready to be written under its front matter.
      (views:set-last-point! buffer (fx- (document:length (buffers:document buffer)) 1))
      (%visited! buffer))))

(define (%index-changed!)
  (for-each %look! (files:buffers)))

(define (%killed! buffer)
  (let ([path (eq-hashtable-ref %notes buffer #f)])
    (eq-hashtable-delete! %notes buffer)
    ;; A note never saved goes with its buffer, so links to it are dead.
    ;; The disk is asked here and now: a kill cannot pause.
    (when (and path (not (file-exists? path)))
      (spawn-task
        (lambda (restore)
          (vector-for-each (lambda (other) (when (buffers:live? other) (repaint! other)))
                           (hashtable-keys %notes)))))))

(define (link-at buffer position)
  "The link at POSITION in BUFFER, as denote/links:find-links gives it with start and end as positions of the buffer, or #f."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'denote/marks:link-at "not a buffer" buffer))
  (let* ([doc (buffers:document buffer)]
         [line (document:line doc position)])
    (find (lambda (link) (and (fx<= (cdr (assq 'start link)) position) (fx< position (cdr (assq 'end link)))))
          (%links-between buffer (document:line-start doc line) (%line-end doc line)))))

(define (openable? path)
  "Whether denote shows the note PATH; for an encrypted one, it says that it does not."
  (unless (string? path)
    (assertion-violation 'denote/marks:openable? "not a string" path))
  (or (not (encrypted-name? (path-last path)))
      (begin (ask:message "denote does not open encrypted notes") #f)))

(define (visit path other-view?)
  "Shows the note PATH in the selected view, or with OTHER-VIEW? in another, keeping the place left in the jump history; call it in a task."
  (unless (string? path)
    (assertion-violation 'denote/marks:visit "not a string" path))
  (when (openable? path)
    (let* ([view (views:current)]
           [from (and view (views:buffer view))]
           [left (and view (views:point view))])
      (define (show)
        (let ([buffer (denote/notes:visit path)])
          (when from (jump-history:push! from left view))
          (layout:switch-to-buffer buffer)))
      (if other-view?
          (layout:call-with-overriding-action layout:display-in-other-view show)
          (show)))))

(define (follow identifier other-view?)
  "Shows the note with IDENTIFIER as visit does, or says that there is none, and says when other files have the identifier too; call it in a task."
  (unless (string? identifier)
    (assertion-violation 'denote/marks:follow "not a string" identifier))
  (denote/notes:notes)
  (let ([note (denote/notes:find identifier)])
    (if (not note)
        (ask:message (string-append "No note with identifier " identifier))
        (begin
          (visit (denote/notes:note-path note) other-view?)
          (let ([sharing (assoc identifier (denote/notes:duplicates))])
            (when sharing
              (ask:message (format "~a files have identifier ~a; denote:duplicates lists them"
                                   (length (cdr sharing)) identifier))))))))

;; A note with unsaved edits is not saved by a rename, which alone would name
;; its buffer again.
(define (%renamed! entry)
  (let ([buffer (files:buffer-visiting (denote/notes:entry-new-path entry))])
    (when buffer (%name! buffer))))

(define (%first-lines text)
  (let ([port (open-input-string text)])
    (let loop ([lines ""] [count 0])
      (let ([line (if (fx= count 3) (eof-object) (get-line port))])
        (cond
          [(eof-object? line) lines]
          [(string=? (one-line line) "") (loop lines count)]
          [else (loop (if (fx= count 0) line (string-append lines "\n" line)) (fx+ count 1))])))))

(define (%docs view)
  (let ([buffer (views:buffer view)])
    (and (eq-hashtable-ref %notes buffer #f)
         (let* ([link (link-at buffer (views:point view))]
                [identifier (and link (cdr (assq 'identifier link)))]
                [note (and identifier (denote/notes:find identifier))])
           (and note
                (docs-at-point:make-doc (denote/notes:note-head note)
                  (docs-at-point:doc-options
                    (thing (denote/notes:shown-title note))
                    (echo (%first-lines (denote/notes:note-head note))))))))))

(tables:set! web:stylesheets 'denote "marks.css")
(hooks:add! buffers:after-edit %edited!)
(hooks:add! buffers:killed %killed!)
(hooks:add! files:after-visit %visited!)
(hooks:add! files:after-temporary-visit %visited!)
(hooks:add! files:visited-path-changed %path-changed!)
(hooks:add! files:after-save %name!)
(hooks:add! files:after-revert %name!)
(hooks:add! denote/notes:created %created!)
(hooks:add! denote/notes:changed %index-changed!)
(hooks:add! denote/notes:renamed %renamed!)
(hooks:add! docs-at-point:sources %docs -20)
(hooks:add! dired:after-read %colour-names!)
;; A task, so that it runs after the configuration has set the options.
(spawn-task
  (lambda (restore)
    (for-each %visited! (files:buffers))
    (for-each %colour-names! (filter dired:folder (buffers:all)))))
