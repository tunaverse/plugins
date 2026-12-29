#!tuna
(plugin (denote notes))
(import (rename (only (chezscheme) find) (find chez:find))
        (denote names) (denote front-matter) (denote links) (denote scan)
        (files) (only (files disk) text-format-literal?) (jobs) (file-watch) (buffers) (document) (hooks) (options)
        (paths) (ask) (web))

(define %self (current-owner))

(define (%local-path? path)
  (and (string? path)
       (fx> (string-length path) 0)
       (memv (string-ref path 0) '(#\/ #\~))
       (guard (c [(assertion-violation? c) #f])
         (string=? (paths:computer (files:expanded-path path)) "/"))))

(define (%strings? v) (and (list? v) (for-all string? v)))

(define %file-types '(markdown-yaml markdown-toml org text))

(define %loaded? #f)

(define (%configuration-changed! value)
  (when %loaded? (%request!)))

(options:define-option folders '("~/Documents/notes/")
  (lambda (v) (and (pair? v) (list? v) (for-all %local-path? v)))
  "The folders that hold notes, their subfolders included. New notes go to the first."
  %configuration-changed!)

(options:define-option file-type 'markdown-yaml (lambda (v) (and (memq v %file-types) #t))
  "The type of new notes: markdown-yaml, markdown-toml, org or text."
  %configuration-changed!)

(options:define-option known-keywords '() %strings?
  "Keywords the keyword prompts offer besides those in use.")

(options:define-option infer-keywords? #t boolean?
  "When true, the keyword prompts offer the keywords found in the notes' names.")

(options:define-option sort-keywords? #t boolean?
  "When true, a name's keywords are in the order of their characters' code points.")

(options:define-option excluded-folders '() %strings?
  "Folders left out of the notes, each a name, matched at any depth, or a path inside a note folder."
  %configuration-changed!)

(options:define-option excluded-files '() %strings?
  "Files left out of the notes, each a name, matched at any depth, or a path inside a note folder."
  %configuration-changed!)

(define (%templates? v)
  (and (list? v)
       (for-all (lambda (t) (and (pair? t) (string? (car t)) (or (string? (cdr t)) (procedure? (cdr t))))) v)
       (let distinct ([keys (map car v)])
         (or (null? keys) (and (not (member (car keys) (cdr keys))) (distinct (cdr keys)))))))

(options:define-option templates '() %templates?
  "Text new notes can start with after their front matter: a list of pairs of a key and a string, or a procedure of the new note that returns one.")

(options:define-option save-new? #f boolean?
  "When true, a new note is saved as it is made.")

(options:define-option update-link-text 'ask (lambda (v) (and (memq v '(ask always never)) #t))
  "Whether renaming a note updates the text of links that is its old link text: ask, always or never.")

(define (%default-link-text note)
  (let ([title (if (%note-front-titled? note) (note-title note) (%name-title (note-path note)))]
        [signature (note-signature note)])
    (if signature (string-append signature "  " title) title)))

(options:define-option link-text %default-link-text procedure?
  "A procedure of a note that returns the text of a link to it.")

(hooks:define-hook created
  "Called with each note denote/notes:create has made.")

(hooks:define-hook renamed
  "Called with the plan entry of each file denote/notes:apply-plan! has renamed or rewritten.")

(hooks:define-hook changed
  "Called with no argument after the index of notes has changed.")

(define-record-type (note %make-note note?)
  (sealed #t)
  (fields path folder identifier signature title keywords date type modified head links unsaved?
          (immutable front-titled? %note-front-titled?)
          (immutable front-keywords %note-front-keywords)))

(define (%without-repeats strings)
  (if (null? strings)
      '()
      (cons (car strings) (%without-repeats (remove (car strings) (cdr strings))))))

(define (%union-keywords names front)
  (%without-repeats (remove "" (map keyword-slug (append names front)))))

(define (note-all-keywords note)
  "The keywords of NOTE's name and, after them, those only its front matter has."
  (unless (note? note)
    (assertion-violation 'denote/notes:note-all-keywords "not a note" note))
  (%union-keywords (note-keywords note) (%note-front-keywords note)))

(define (distinct items key)
  "ITEMS without those whose KEY, compared by equal?, an earlier item has."
  (unless (and (list? items) (procedure? key))
    (assertion-violation 'denote/notes:distinct "not a list and a procedure" items key))
  (let ([seen (make-hashtable equal-hash equal?)])
    (filter (lambda (item)
              (let ([k (key item)])
                (and (not (hashtable-ref seen k #f))
                     (begin (hashtable-set! seen k #t) #t))))
            items)))

(define (%contains? text part)
  (let ([n (string-length text)] [k (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i k) n)
           (or (string=? part (substring text i (fx+ i k))) (loop (fx+ i 1)))))))

(define (holds-words? text words)
  "Whether TEXT holds every one of WORDS, one without capitals matching any case, as the pickers' words do."
  (unless (and (string? text) (%strings? words))
    (assertion-violation 'denote/notes:holds-words? "not a string and a list of strings" text words))
  (let ([lower (string-downcase text)])
    (for-all (lambda (word) (%contains? (if (exists char-upper-case? (string->list word)) text lower) word))
             words)))

(define (%name-title path)
  (let ([parts (parse-name (path-last path))])
    (or (and parts (cdr (assq 'title parts))) "")))

(define (%nanoseconds seconds nanoseconds)
  (+ (* seconds 1000000000) nanoseconds))

(define (%now-nanoseconds)
  (let ([t (current-time)])
    (%nanoseconds (time-second t) (time-nanosecond t))))

(define (%without-final-slash path)
  (let ([n (string-length path)])
    (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/)) (substring path 0 (fx- n 1)) path)))

(define (%join folder name)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/)
      (string-append folder name)
      (string-append folder "/" name)))

(define (%under? path folder)
  (let ([n (string-length folder)])
    (and (fx> (string-length path) n)
         (string=? (substring path 0 n) folder)
         (char=? (string-ref path n) #\/))))

(define (%roots)
  (map (lambda (folder) (%without-final-slash (files:expanded-path folder))) (folders)))

(define %root-of
  (case-lambda
    [(path) (%root-of path (%roots))]
    [(path roots)
     (fold-left (lambda (best root)
                  (if (and (%under? path root) (or (not best) (fx> (string-length root) (string-length best))))
                      root
                      best))
                #f
                roots)]))

(define (%excluded-in? path root)
  (let ([n (string-length path)] [start (fx+ (string-length root) 1)])
    (let loop ([from start] [i start])
      (cond
        [(fx= i n)
         (or (char=? (string-ref path from) #\.)
             (excluded? (substring path start n) (excluded-files)))]
        [(char=? (string-ref path i) #\/)
         (or (char=? (string-ref path from) #\.)
             (excluded? (substring path start i) (excluded-folders))
             (loop (fx+ i 1) (fx+ i 1)))]
        [else (loop from (fx+ i 1))]))))

(define %disk (make-hashtable string-hash string=?))
(define %stamps (make-hashtable string-hash string=?))
(define %paths-by-target (make-hashtable string-hash string=?))
(define %listed-folders '())
(define %missing '())
(define %unreadable (make-hashtable string-hash string=?))
(define %by-identifier #f)
(define %scanned? #f)

(define %job #f)
(define %again? #f)
;; Scans are counted so that a caller waits for one that started after it
;; asked.
(define %started 0)
(define %done 0)
(define %wanted 0)
(define %waiters '())
(define %watches (make-hashtable string-hash string=?))

;; A visited file is named by the path its symbolic links lead to, not by the
;; path the note folders list it by.
(define (%listed-path path)
  (or (hashtable-ref %paths-by-target path #f)
      (let ([folder (fold-left
                      (lambda (best folder)
                        (if (and (not (string=? (car folder) (cdr folder)))
                                 (%under? path (cdr folder))
                                 (or (not best) (fx> (string-length (cdr folder)) (string-length (cdr best)))))
                            folder
                            best))
                      #f
                      %listed-folders)])
        (if folder
            (string-append (car folder) (substring path (string-length (cdr folder)) (string-length path)))
            path))))

(define (in-folders? path)
  "Whether PATH is in a note folder and not excluded."
  (unless (string? path)
    (assertion-violation 'denote/notes:in-folders? "not a string" path))
  (let* ([path (%listed-path (files:expanded-path path))]
         [root (%root-of path)])
    (and root (not (%excluded-in? path root)))))

(define (%note-path? path)
  (and (parse-name (path-last path)) (in-folders? path)))

(define (%date written identifier)
  (or (and written
           (local-date (vector-ref written 0) (vector-ref written 1) (vector-ref written 2)
                       (vector-ref written 3) (vector-ref written 4) (vector-ref written 5) (vector-ref written 6)))
      (and identifier (identifier-date identifier))))

(define (%scanned->note scanned roots modified unsaved?)
  (let ([path (scanned-path scanned)] [identifier (scanned-identifier scanned)])
    (%make-note path (%root-of path roots) identifier (scanned-signature scanned) (scanned-title scanned) (scanned-keywords scanned)
                (%date (scanned-date scanned) identifier) (scanned-type scanned) modified (scanned-head scanned)
                (scanned-links scanned) unsaved? (scanned-front-titled? scanned) (scanned-front-keywords scanned))))

(define (%scan-buffer buffer path)
  (let* ([name (path-last path)]
         [text (and (text-name? name) (not (encrypted-name? name)) (document:text (buffers:document buffer)))])
    (scanned-file path path #f name text (file-type))))

(jobs:define-worker (%scanner input emit)
  (import (denote scan))
  (scan-folders (vector-ref input 0) (vector-ref input 1) (vector-ref input 2) (vector-ref input 3)
                (vector-ref input 4) emit))

(define (%known-stamps)
  (let-values ([(paths stamps) (hashtable-entries %stamps)])
    (vector-map cons paths stamps)))

;; A scan may have listed a file before it was saved.
(define %saved-while-scanning '())

;; Paths a file has had on disk, so that a buffer of one gone since is not
;; taken for one never saved.
(define %on-disk (make-hashtable string-hash string=?))

(define (%start-scan!)
  (set! %again? #f)
  (set! %saved-while-scanning '())
  (set! %started (fx+ %started 1))
  (let ([disk (make-hashtable string-hash string=?)]
        [stamps (make-hashtable string-hash string=?)]
        [linked (make-hashtable string-hash string=?)]
        [roots (%roots)]
        [differs? #f])
    (define (keep! found)
      (if (string? found)
          (let ([old (hashtable-ref %disk found #f)])
            (if old
                (begin
                  (hashtable-set! disk found old)
                  (hashtable-set! stamps found (hashtable-ref %stamps found #f)))
                (set! %again? #t)))
          (let ([path (scanned-path found)] [true (scanned-true-path found)] [stamp (scanned-stamp found)])
            (set! differs? #t)
            (hashtable-set! disk path
              (%scanned->note found roots (if stamp (%nanoseconds (vector-ref stamp 0) (vector-ref stamp 1)) 0) #f))
            (when stamp (hashtable-set! stamps path stamp))
            (unless (string=? path true) (hashtable-set! linked true path)))))
    (define (finish! listed failures)
      (for-each
        (lambda (path)
          (let ([note (hashtable-ref %disk path #f)])
            (when note
              (set! differs? #t)
              (hashtable-set! disk path note)
              (hashtable-delete! stamps path))))
        %saved-while-scanning)
      (vector-for-each (lambda (path) (hashtable-set! %on-disk path #t)) (hashtable-keys disk))
      (unless (fx= (hashtable-size disk) (hashtable-size %disk)) (set! differs? #t))
      ;; An unchanged file's entry does not say where its link leads.
      (let-values ([(trues paths) (hashtable-entries %paths-by-target)])
        (vector-for-each
          (lambda (true path)
            (when (hashtable-contains? disk path) (hashtable-set! linked true path)))
          trues paths))
      (set! %disk disk)
      (set! %stamps stamps)
      (set! %paths-by-target linked)
      (set! %listed-folders listed)
      (set! %by-identifier #f)
      (set! %missing (map car (filter (lambda (f) (eq? (cdr f) 'missing)) failures)))
      (set! %scanned? #t)
      (for-each
        (lambda (failure)
          (let ([path (car failure)])
            (when (and (eq? (cdr failure) 'unreadable) (not (hashtable-contains? %unreadable path)))
              (hashtable-set! %unreadable path #t)
              (ask:message (string-append "Cannot read " (files:abbreviated-path path))))))
        failures))
    (call-as-owner %self
      (lambda ()
        (set! %job
          (jobs:start %scanner
            (vector roots (%known-stamps) (excluded-folders) (excluded-files) (file-type))
            (lambda (value)
              (if (vector? value)
                  (vector-for-each keep! value)
                  (finish! (cadr value) (caddr value))))
            (lambda (ended)
              (set! %job #f)
              (set! %done %started)
              ;; A file made between the listing of its folder and the
              ;; folder's watch would otherwise be missed.
              (when (%watch!) (set! %again? #t))
              (%resume-waiters!)
              (when differs?
                (spawn-task (lambda (restore) (changed))))
              (when %again? (%start-scan!)))))))))

(define (%request!)
  (set! %wanted (fx+ %started 1))
  (if %job
      (set! %again? #t)
      (%start-scan!)))

(define (%resume-waiters!)
  (let-values ([(ready waiting) (partition (lambda (w) (fx<= (car w) %done)) %waiters)])
    (set! %waiters waiting)
    (for-each (lambda (w) ((cdr w) values)) (reverse ready))))

;; Keys typed while a command waits are for what it shows after.
(define (%await)
  (when (fx< %done %wanted)
    (let ([target %wanted])
      (web:suspend-holding-input (lambda (resume) (set! %waiters (cons (cons target resume) %waiters)))))))

(define (%held thunk)
  (web:holding-input 'denote thunk))

;; A batch of renames is read once it ends, not after each of its files.
(define %applying 0)

(define (%files-changed!)
  (when (fx= %applying 0)
    (%request!)))

(define (%folder-changed entry kind)
  (%files-changed!))

(define (%watch!)
  (let ([wanted (make-hashtable string-hash string=?)] [added? #f])
    (for-each (lambda (folder) (hashtable-set! wanted (car folder) #t)) %listed-folders)
    (vector-for-each
      (lambda (path)
        (unless (hashtable-contains? wanted path)
          (file-watch:unwatch! (hashtable-ref %watches path #f))
          (hashtable-delete! %watches path)))
      (hashtable-keys %watches))
    (for-each
      (lambda (folder)
        (let* ([path (car folder)] [watch (hashtable-ref %watches path #f)])
          (unless (and watch (file-watch:active? watch))
            (when watch (file-watch:unwatch! watch))
            (let ([watch (call-as-owner %self (lambda () (file-watch:watch! path %folder-changed)))])
              (cond
                [(file-watch:active? watch)
                 (hashtable-set! %watches path watch)
                 (set! added? #t)]
                [else
                 (file-watch:unwatch! watch)
                 (hashtable-delete! %watches path)])))))
      %listed-folders)
    added?))

(define (%watched?)
  (and (null? %missing)
       (for-all (lambda (folder)
                  (let ([watch (hashtable-ref %watches (car folder) #f)])
                    (and watch (file-watch:active? watch))))
                %listed-folders)))

(define (%current!)
  (unless (if %scanned? (%watched?) %job)
    (%request!))
  (when (and (not %scanned?) (fx< %done %wanted))
    (ask:message "Reading notes…"))
  (%await))

(define (%tell-missing)
  (for-each
    (lambda (folder)
      (ask:message (format "No notes folder ~a/" (files:abbreviated-path folder))))
    %missing))

(define %buffer-notes (make-weak-eq-hashtable))

(define (%buffer-note buffer)
  (and (buffers:modified? buffer)
       (let ([file (files:path buffer)])
         (and file
              (let ([path (%listed-path file)]
                    [version (buffers:version buffer)]
                    [known (hashtable-ref %buffer-notes buffer #f)])
                (and (%note-path? path)
                     (if (and known (fx= (vector-ref known 0) version) (string=? (vector-ref known 1) path))
                         (vector-ref known 2)
                         (let ([note (%scanned->note (%scan-buffer buffer path) (%roots) (%now-nanoseconds) #t)])
                           (hashtable-set! %buffer-notes buffer (vector version path note))
                           note))))))))

(define (%unsaved)
  (fold-right (lambda (buffer notes)
                (let ([note (%buffer-note buffer)])
                  (if note (cons note notes) notes)))
              '()
              (files:buffers)))

(define (%saved-only notes unsaved)
  (if (null? unsaved)
      notes
      (let ([paths (make-hashtable string-hash string=?)])
        (for-each (lambda (note) (hashtable-set! paths (note-path note) #t)) unsaved)
        (remp (lambda (note) (hashtable-contains? paths (note-path note))) notes))))

(define (%newer? a b)
  (or (> (note-modified a) (note-modified b))
      (and (= (note-modified a) (note-modified b)) (string<? (note-path a) (note-path b)))))

(define (%merged)
  (let ([unsaved (%unsaved)])
    (list-sort %newer?
      (append unsaved (%saved-only (vector->list (hashtable-values %disk)) unsaved)))))

(define (notes)
  "Every note, newest modified first and those modified at one time in their paths' order, once the index is current; call it in a task."
  (%current!)
  (%tell-missing)
  (%merged))

(define (listed-path path)
  "PATH as the note folders list it: a note reached by a symbolic link is visited under the name the link leads to. Call it in a task."
  (unless (string? path)
    (assertion-violation 'denote/notes:listed-path "not a string" path))
  (%current!)
  (%listed-path (files:expanded-path path)))

;; files:visit asks about a file it would not open unasked, which held input
;; could not answer, so only a file read unasked is visited with it held.
(define (visit path)
  "A buffer visiting PATH, holding the keys typed while it is read; call it in a task."
  (unless (string? path)
    (assertion-violation 'denote/notes:visit "not a string" path))
  (guard (c [(files:confirmation-needed-condition? c) (files:visit path)])
    (%held (lambda () (files:visit-temporarily path) (files:visit path)))))

(define (note-buffer? buffer)
  "Whether BUFFER visits a Markdown, Org or text file of the note folders."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'denote/notes:note-buffer? "not a buffer" buffer))
  (let ([path (files:path buffer)])
    (and path (text-name? (path-last path)) (in-folders? path))))

(define (cached)
  "Every note the index holds, newest modified first, or #f before the folders have been read."
  (and %scanned? (%merged)))

(define (root-folders)
  "The note folders as the notes' paths begin, expanded and with no final /."
  (%roots))

(define (shown-title note)
  "The title of NOTE, else the name of its file."
  (let ([title (note-title note)])
    (if (string=? title "") (path-last (note-path note)) title)))

(define (signed-title note)
  "The shown title of NOTE, after its signature where it has one."
  (let ([signature (note-signature note)])
    (if signature
        (string-append signature "  " (shown-title note))
        (shown-title note))))

(define (keyword-words note)
  "The keywords of NOTE, each after a #, separated by spaces."
  (fold-left (lambda (words keyword)
               (string-append words (if (string=? words "") "#" " #") keyword))
             ""
             (note-keywords note)))

(define (link-type path)
  "The type that says how a link is written in the file PATH; with PATH #f, or another extension, that of new notes."
  (or (and path (front-matter-type (name-extension (path-last path)) "" (file-type)))
      (file-type)))

(define (scanned?)
  "Whether the note folders have been read."
  %scanned?)

(define (subfolders)
  "The note folders and every folder inside them that holds notes or may, once the index is current; call it in a task."
  (%current!)
  (map car %listed-folders))

(define (refresh!)
  "Reads the note folders again and waits for the index; call it in a task."
  (%request!)
  (%await)
  (%tell-missing))

(define (%identifiers)
  (unless %by-identifier
    (let ([table (make-hashtable string-hash string=?)])
      (vector-for-each
        (lambda (note)
          (when (note-identifier note)
            (hashtable-update! table (note-identifier note) (lambda (notes) (cons note notes)) '())))
        (hashtable-values %disk))
      (set! %by-identifier table)))
  %by-identifier)

(define (%text-note-first notes)
  (cond
    [(null? notes) #f]
    [(chez:find note-type notes)]
    [else (car notes)]))

(define (%named? buffer identifier)
  (let* ([file (files:path buffer)]
         [parts (and file (buffers:modified? buffer) (parse-name (path-last file)))])
    (and parts (equal? (cdr (assq 'identifier parts)) identifier))))

;; A link is looked up after each edit of its line, so only the buffers
;; whose names could be the note are read.
(define (find identifier)
  "The note with IDENTIFIER, or #f."
  (unless (string? identifier)
    (assertion-violation 'denote/notes:find "not a string" identifier))
  (let ([unsaved (fold-right (lambda (buffer notes)
                               (let ([note (and (%named? buffer identifier) (%buffer-note buffer))])
                                 (if note (cons note notes) notes)))
                             '()
                             (files:buffers))])
    (or (%text-note-first unsaved)
        (%text-note-first (%saved-only (hashtable-ref (%identifiers) identifier '()) unsaved)))))

(define (note-at path)
  "The note of the file PATH, or #f."
  (unless (string? path)
    (assertion-violation 'denote/notes:note-at "not a string" path))
  (let ([path (%listed-path (files:expanded-path path))])
    (or (chez:find (lambda (note) (string=? (note-path note) path)) (%unsaved))
        (hashtable-ref %disk path #f))))

(define (%link-identifier link) (cdr (assq 'identifier link)))

(define (%links-to identifier notes)
  (fold-right
    (lambda (note pairs)
      (fold-right (lambda (link pairs)
                    (if (equal? (%link-identifier link) identifier) (cons (cons note link) pairs) pairs))
                  pairs
                  (note-links note)))
    '()
    notes))

(define (backlinks identifier)
  "The links to the note with IDENTIFIER from other notes, each a pair of the linking note and the link."
  (unless (string? identifier)
    (assertion-violation 'denote/notes:backlinks "not a string" identifier))
  (%links-to identifier
    (remp (lambda (note) (equal? (note-identifier note) identifier)) (%merged))))

(define keywords
  (case-lambda
    [() (keywords #f)]
    [(front-too?)
     "The keywords of the notes' names, or with FRONT-TOO? of their front matter too, each a pair of the keyword and how many notes have it."
     (let ([counts (make-hashtable string-hash string=?)])
       (for-each
         (lambda (note)
           (for-each (lambda (keyword) (hashtable-update! counts keyword (lambda (n) (fx+ n 1)) 0))
                     (if front-too? (note-all-keywords note) (note-keywords note))))
         (%merged))
       (let-values ([(names numbers) (hashtable-entries counts)])
         (list-sort (lambda (a b) (string<? (car a) (car b)))
                    (vector->list (vector-map cons names numbers)))))]))

(define (duplicates)
  "Each identifier that more than one file has, as a list of the identifier and their notes."
  (let ([table (make-hashtable string-hash string=?)])
    (for-each
      (lambda (note)
        (when (note-identifier note)
          (hashtable-update! table (note-identifier note) (lambda (notes) (cons note notes)) '())))
      (%merged))
    (let-values ([(identifiers lists) (hashtable-entries table)])
      (list-sort (lambda (a b) (string<? (car a) (car b)))
        (filter (lambda (entry) (pair? (cddr entry)))
                (vector->list
                  (vector-map (lambda (identifier notes)
                                (cons identifier
                                      (list-sort (lambda (a b) (string<? (note-path a) (note-path b))) notes)))
                              identifiers lists)))))))

(define (%keep-saved! buffer)
  (let ([file (files:path buffer)])
    (when file
      (let ([path (%listed-path file)])
        (when (%note-path? path)
          ;; A command may ask for the note before the folders are read again.
          (hashtable-set! %disk path (%scanned->note (%scan-buffer buffer path) (%roots) (%now-nanoseconds) #f))
          (hashtable-delete! %stamps path)
          (set! %by-identifier #f)
          (hashtable-set! %on-disk path #t)
          (when %job
            (set! %saved-while-scanning (cons path %saved-while-scanning)))
          (%files-changed!))))))

(define (%keep-renamed! from to)
  (when (or (%root-of (%listed-path from)) (%root-of (%listed-path to)))
    (%files-changed!)))

(define (%field fields key default)
  (cond [(assq key fields) => cdr] [else default]))

(define (%keyword-list keywords)
  (let ([slugs (%without-repeats (remove "" (map keyword-slug keywords)))])
    (if (sort-keywords?) (list-sort string<? slugs) slugs)))

;; Two notes made at once could take one identifier before either is listed.
(define %reserved '())

(define (%taken? identifier)
  (or (member identifier %reserved) (find identifier)))

(define (%ensure-folder! folder)
  (unless (eq? (files:kind folder) 'folder)
    (%ensure-folder! (path-parent folder))
    (guard (c [(i/o-file-already-exists-error? c) (values)])
      (files:make-folder folder))))

(define (%template-text key note)
  (if (not key)
      ""
      (let ([template (assoc key (templates))])
        (unless template
          (assertion-violation 'denote/notes:create "no template has this key" key))
        (if (string? (cdr template))
            (cdr template)
            (let ([text ((cdr template) note)])
              (unless (string? text)
                (assertion-violation 'denote/notes:create "the template returned no string" key))
              text)))))

(define (create fields)
  "Makes a note and returns a buffer visiting it, saved only when denote/notes:save-new? is true. FIELDS is an alist of title, keywords, signature, date, folder, file-type, template and body, all optional; a folder not starting with / or ~ is inside the first note folder. Call it in a task."
  (unless (and (list? fields) (for-all pair? fields))
    (assertion-violation 'denote/notes:create "not an alist" fields))
  (%current!)
  (let* ([root (car (%roots))]
         [folder (let ([given (%field fields 'folder #f)])
                   (cond
                     [(not given) root]
                     [(memv (string-ref given 0) '(#\/ #\~)) (%without-final-slash (files:expanded-path given))]
                     [else (%without-final-slash (%join root given))]))]
         [type (%field fields 'file-type (file-type))]
         [date (%field fields 'date (current-date))]
         [title (one-line (%field fields 'title ""))]
         [keywords (%keyword-list (%field fields 'keywords '()))]
         [signature (signature-slug (%field fields 'signature ""))]
         [identifier (free-identifier date %taken?)]
         [path (%join folder (format-name identifier signature title keywords (type-extension type)))])
    (dynamic-wind
      (lambda () (set! %reserved (cons identifier %reserved)))
      (lambda ()
        (%held
          (lambda ()
            (%ensure-folder! folder)
            (when (files:kind path)
              (assertion-violation 'denote/notes:create "a file already has the name" path))))
        ;; A template may ask, so its call is not held.
        (let* ([note (%make-note path (%root-of path) identifier (and (not (string=? signature "")) signature)
                                 title keywords date type (%now-nanoseconds) "" '() #t #t keywords)]
               [text (string-append
                       (new-front-matter type title date keywords identifier signature)
                       (%template-text (%field fields 'template #f) note)
                       (%field fields 'body ""))]
               [buffer (%held (lambda () (files:visit path)))])
          (buffers:replace! buffer 1 1 text)
          (when (save-new?) (%held (lambda () (files:save-buffer buffer))))
          (created (or (note-at path) note))
          buffer))
      (lambda ()
        ;; This runs at each pause too, when the identifier is still being
        ;; used.
        (unless (memq (task-state (current-task)) '(paused woken))
          (set! %reserved (remove identifier %reserved)))))))

(define link-to
  (case-lambda
    [(note type) (link-to note type #f #f)]
    [(note type description) (link-to note type description #f)]
    [(note type description id-only?)
     (unless (note? note)
       (assertion-violation 'denote/notes:link-to "not a note" note))
     (unless (note-identifier note)
       (assertion-violation 'denote/notes:link-to "the note has no identifier" (note-path note)))
     (format-link type (note-identifier note)
                  (cond [id-only? ""] [description] [else ((link-text) note)]))]))

(define-record-type (entry %make-entry entry?)
  (sealed #t)
  (fields old-path new-path
          lines
          adds-block? unsaved? modified? skipped
          (immutable stamp %entry-stamp)
          (immutable type %entry-type)
          (immutable fields %entry-fields)
          (immutable block %entry-block)
          (immutable old-note %entry-old-note)
          (immutable new-note %entry-new-note)))

(define-record-type (update %make-update update?)
  (sealed #t)
  (fields path line old new
          (immutable identifier %update-identifier)
          (immutable stamp %update-stamp)))

(define-record-type (plan %make-plan plan?)
  (sealed #t)
  (fields entries link-updates))

;; The inspection of each path of the input's car, then the names in each
;; folder of its cdr.
(jobs:define-worker (%inspector input emit)
  (import (denote scan) (files disk))
  (define (utf-16? path)
    (guard (c [(i/o-error? c) #f])
      (and (file-regular? path)
           (call-with-port (open-file-input-port path)
             (lambda (port)
               (let* ([a (get-u8 port)] [b (get-u8 port)])
                 (or (and (eqv? a #xFF) (eqv? b #xFE)) (and (eqv? a #xFE) (eqv? b #xFF)))))))))
  (emit (cons (map (lambda (path) (vector (file-stamp path) (writable? path) (file-directory? path) (utf-16? path)))
                   (car input))
              (map (lambda (folder) (cons folder (guard (c [(i/o-error? c) '()]) (directory-list folder))))
                   (cdr input)))))

(define (%inspect-all paths folders)
  (%held (lambda () (call-as-owner %self (lambda () (jobs:call %inspector (cons paths folders)))))))

(define (%inspect paths)
  (car (%inspect-all paths '())))

(define (%info-stamp info) (vector-ref info 0))
(define (%info-writable? info) (vector-ref info 1))
(define (%info-folder? info) (vector-ref info 2))
(define (%info-utf-16? info) (vector-ref info 3))

(define (utf-16? path)
  "Whether the file PATH begins with a UTF-16 byte order mark; call it in a task."
  (unless (string? path)
    (assertion-violation 'denote/notes:utf-16? "not a string" path))
  (%info-utf-16? (car (%inspect (list (files:expanded-path path))))))

(define (%reason c)
  (cond
    [(not (condition? c)) (format "~a" c)]
    [(and (message-condition? c) (irritants-condition? c) (pair? (condition-irritants c)))
     (if (format-condition? c)
         (apply format (condition-message c) (condition-irritants c))
         (format "~a: ~{~a~^ ~}" (condition-message c) (condition-irritants c)))]
    [(message-condition? c) (condition-message c)]
    [else (call-with-string-output-port (lambda (port) (display-condition c port)))]))

(define (%call-with-file-buffer path procedure)
  (let* ([before (files:buffers)]
         [buffer (files:visit-temporarily path)]
         [value (procedure buffer)])
    (when (and (not (memq buffer before)) (files:temporary? buffer) (not (buffers:modified? buffer)))
      (buffers:kill! buffer))
    value))

(define (%read-file path)
  (%held
    (lambda ()
      (%call-with-file-buffer path
        (lambda (buffer)
          (cons (document:text (buffers:document buffer)) (buffers:read-only? buffer)))))))

;; The buffer's text and whether it is read-only, or why it cannot be
;; rewritten, or #f for a file not of text.
(define (%read-text path buffer)
  (and (text-name? (path-last path))
       (not (encrypted-name? (path-last path)))
       (guard (c [(not (cancelled? c)) (%reason c)])
         (cond
           ;; Its characters stand for bytes, so text written there would not
           ;; be the text meant.
           [(and buffer (text-format-literal? (files:text-format buffer))) "opened literally"]
           [buffer (cons (document:text (buffers:document buffer)) (buffers:read-only? buffer))]
           [else (%read-file path)]))))

(define (%base-title name)
  (substring name 0 (fx- (string-length name) (string-length (name-extension name)))))

(define (%stamp-date stamp)
  (if stamp
      (time-utc->date (make-time 'time-utc 0 (vector-ref stamp 0)))
      (current-date)))

;; Bytes that are not UTF-8 are read as these, which no name can give back.
(define (%damaged? s)
  (let loop ([i 0])
    (and (fx< i (string-length s))
         (or (memv (string-ref s i) '(#\xFFFC #\xFFFD)) (loop (fx+ i 1))))))

(define (%never-on-disk? buffer path)
  (and (not (hashtable-ref %on-disk path #f))
       (let-values ([(length hash) (files:fingerprint buffer)])
         (= length 0))))

(define (%block-edit text type block)
  (let* ([at (front-matter-place text type)]
         [open? (and (fx> at 0) (not (char=? (string-ref text (fx- at 1)) #\newline)))])
    (list at at (if open? (string-append "\n" block) block) #f block)))

(define (%plan-entry path info listings change taken-paths taken-identifiers)
  (define (skipped reason)
    (%make-entry path path '() #f #f #f reason #f #f '() #f #f #f))
  (if (not (string=? (paths:computer path) "/"))
      (skipped "Not on this computer")
      (let* ([buffer (files:buffer-visiting path)]
             [stamp (%info-stamp info)])
        (cond
          [(and (not stamp) (not (and buffer (%never-on-disk? buffer path)))) (skipped "no such file")]
          [(%info-folder? info) #f]
          [else
           (let* ([name (path-last path)]
                  [parts (parse-name name)]
                  [part (lambda (key) (and parts (cdr (assq key parts))))]
                  [extension (name-extension name)]
                  [read (%read-text path buffer)]
                  [text (and (pair? read) (car read))]
                  [type (and text (front-matter-type extension text (file-type)))])
             (cond
               [(string? read) (skipped read)]
               [(and type (or (%info-utf-16? info) (front-matter-unreadable? text type)))
                (skipped "front matter not understood")]
               [else
                (let* ([front (and type (read-front-matter text type))]
                       [written (lambda (key)
                                  (let ([value (and front (cdr (assq key front)))])
                                    (and value
                                         (cond
                                           [(string? value) (not (%damaged? value))]
                                           [(list? value) (not (exists %damaged? value))]
                                           [else #t])
                                         value)))]
                       [has? (lambda (key) (and front (memq key (cdr (assq 'present front))) #t))]
                       [identifier
                        (or (part 'identifier)
                            (let ([id (written 'identifier)])
                              (and id (date-identifier? id) (not (%taken? id)) (not (member id taken-identifiers)) id))
                            (free-identifier (%stamp-date stamp)
                              (lambda (id) (or (%taken? id) (member id taken-identifiers)))))]
                       [title (or (written 'title)
                                  (cond [(part 'title) => title-from-slug] [else (if parts "" (%base-title name))]))]
                       [front-keywords (and (has? 'keywords) (written 'keywords))]
                       ;; Only a plan from front matter lets it alone decide.
                       [keywords (if change
                                     (%union-keywords (or (part 'keywords) '()) (or front-keywords '()))
                                     (or front-keywords (part 'keywords) '()))]
                       [signature (or (part 'signature) "")]
                       [date (or (written 'date) (identifier-date identifier) (%stamp-date stamp))]
                       [changes
                        (if change
                            (change (%make-note path (%root-of path) identifier (part 'signature) title keywords date
                                                type 0 "" '() (and buffer (buffers:modified? buffer))
                                                (and (written 'title) #t) keywords))
                            (append (if (written 'title) (list (cons 'title (written 'title))) '())
                                    (if front-keywords (list (cons 'keywords front-keywords)) '())
                                    (if (written 'signature) (list (cons 'signature (written 'signature))) '())))]
                       [wanted (or changes '())]
                       [new-title (one-line (%field wanted 'title title))]
                       [new-keywords (%keyword-list (%field wanted 'keywords keywords))]
                       [new-signature (signature-slug (%field wanted 'signature signature))]
                       [new-date (%field wanted 'date date)]
                       [new-name (format-name identifier new-signature new-title new-keywords extension)]
                       [new-path (%join (path-parent path) new-name)]
                       [all (list (cons 'title new-title) (cons 'date new-date) (cons 'keywords new-keywords)
                                  (cons 'identifier identifier) (cons 'signature new-signature))]
                       [asked? (not (and (string=? new-title (one-line title))
                                         (equal? new-keywords (%keyword-list keywords))
                                         (string=? new-signature (signature-slug signature))
                                         (eq? new-date date)))]
                       [fields
                        (cond
                          [(not change)
                           (let ([id (written 'identifier)])
                             (if (and id (not (equal? id identifier))) (list (cons 'identifier identifier)) '()))]
                          [else
                           (filter (lambda (field)
                                     (or (assq (car field) wanted)
                                         (and (eq? (car field) 'identifier) (not (part 'identifier)))))
                                   all)])]
                       [block
                        (and type change (not front) (or asked? (not (string=? new-name name)))
                             (new-front-matter type new-title new-date new-keywords identifier new-signature))]
                       [edits (cond [block (list (%block-edit text type block))]
                                    [front (edit-front-matter text type fields)]
                                    [else '()])]
                       [lines (map (lambda (edit) (cons (list-ref edit 3) (list-ref edit 4))) (reverse edits))]
                       [old-note (%make-note path (%root-of path) identifier (part 'signature) title keywords date
                                             type 0 "" '() #f (and (written 'title) #t) keywords)]
                       [new-note (%make-note new-path (%root-of new-path) identifier
                                             (and (not (string=? new-signature "")) new-signature)
                                             new-title new-keywords new-date type 0 "" '() #f
                                             (and (or block (written 'title)
                                                      (and (assq 'title fields) front))
                                                  #t)
                                             new-keywords)]
                       [entry (lambda (reason)
                                (%make-entry path new-path lines (and block #t)
                                             (and buffer (not stamp)) (and buffer stamp (buffers:modified? buffer))
                                             reason stamp type (if block all fields) block old-note new-note))])
                  (cond
                    [(not changes) #f]
                    [(and (not change) (not front)) (skipped "no front matter")]
                    [(and (string=? new-path path) (null? edits)) #f]
                    [(and (pair? edits) (or (cdr read) (and stamp (not (%info-writable? info))))) (entry "read-only")]
                    [(and (not (string=? new-path path))
                          (or (member new-path taken-paths)
                              (files:buffer-visiting new-path)
                              (member new-name (cdr (assoc (path-parent path) listings)))))
                     (entry (string-append new-name " already exists"))]
                    [else (entry #f)]))]))]))))

(define (%written-description type text)
  (let* ([link (format-link type "x" text)]
         [found (car (find-links link))]
         [start (cdr (assq 'description-start found))])
    (if start
        (values (cdr (assq 'description found)) (substring link start (cdr (assq 'description-end found))))
        (values "" ""))))

(define (%links-by-identifier)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each
      (lambda (note)
        (for-each (lambda (link)
                    (when (%link-identifier link)
                      (hashtable-update! table (%link-identifier link)
                                         (lambda (pairs) (cons (cons note link) pairs)) '())))
                  (reverse (note-links note))))
      (reverse (%merged)))
    table))

;; The index has just read the files; one saved during that read has no
;; stamp yet.
(define (%stamps-of paths)
  (let* ([unknown (remp (lambda (path) (hashtable-ref %stamps path #f)) paths)]
         [found (make-hashtable string-hash string=?)])
    (unless (null? unknown)
      (for-each (lambda (path info) (hashtable-set! found path (%info-stamp info))) unknown (%inspect unknown)))
    (map (lambda (path) (cons path (or (hashtable-ref %stamps path #f) (hashtable-ref found path #f)))) paths)))

(define (%link-updates entries)
  (if (eq? (update-link-text) 'never)
      '()
      (let* ([table (%links-by-identifier)]
             [found
              (fold-right
                (lambda (entry found)
                  (if (entry-skipped entry)
                      found
                      (let ([old ((link-text) (%entry-old-note entry))]
                            [new ((link-text) (%entry-new-note entry))]
                            [identifier (note-identifier (%entry-old-note entry))])
                        (if (or (string=? old new) (string=? new ""))
                            found
                            (fold-right
                              (lambda (pair found)
                                (let* ([source (car pair)]
                                       [link (cdr pair)])
                                  (let-values ([(read written) (%written-description (note-type source) old)])
                                    (if (and (not (string=? read "")) (equal? (cdr (assq 'description link)) read))
                                        (cons (vector (note-path source) (cdr (assq 'line link)) old new identifier) found)
                                        found))))
                              found
                              (hashtable-ref table identifier '()))))))
                '()
                entries)]
             [stamps (let ([table (make-hashtable string-hash string=?)])
                       (for-each (lambda (pair) (hashtable-set! table (car pair) (cdr pair)))
                                 (%stamps-of (distinct (map (lambda (u) (vector-ref u 0)) found) values)))
                       table)])
        (map (lambda (u)
               (%make-update (vector-ref u 0) (vector-ref u 1) (vector-ref u 2) (vector-ref u 3) (vector-ref u 4)
                             (hashtable-ref stamps (vector-ref u 0) #f)))
             found))))

(define (%plan who paths change progress)
  (unless (%strings? paths)
    (assertion-violation who "not a list of paths" paths))
  (unless (or (not progress) (procedure? progress))
    (assertion-violation who "not a procedure or #f" progress))
  (%request!)
  (%await)
  (let ([paths (%without-repeats (map files:expanded-path paths))])
    ;; A save of a buffer whose file another program changed would ask.
    (let ([buffers (filter values (map files:buffer-visiting paths))])
      (%held
        (lambda ()
          (files:revert-changed-buffers
            (lambda (buffer) (or (memq buffer buffers) (in-folders? (files:path buffer))))))))
    (let-values ([(infos listings)
                  (let ([found (%inspect-all paths (%without-repeats (map path-parent paths)))])
                    (values (car found) (cdr found)))])
      (let ([total (length paths)])
        (let loop ([paths paths] [infos infos] [read 0] [entries '()] [targets '()] [identifiers '()])
          (if (null? paths)
              (let ([entries (reverse entries)])
                (%make-plan entries (%link-updates entries)))
              (let ([entry (begin
                             (when (and progress (fx> total 1)) (progress 'read read total))
                             (%plan-entry (car paths) (car infos) listings change targets identifiers))])
                (if (and entry (not (entry-skipped entry)))
                    (loop (cdr paths) (cdr infos) (fx+ read 1) (cons entry entries)
                          (cons (entry-new-path entry) targets)
                          (cons (note-identifier (%entry-new-note entry)) identifiers))
                    (loop (cdr paths) (cdr infos) (fx+ read 1) (if entry (cons entry entries) entries)
                          targets identifiers)))))))))

(define rename-plan
  (case-lambda
    [(paths change) (rename-plan paths change #f)]
    [(paths change progress)
     "A plan that renames the files PATHS and rewrites their front matter. CHANGE is called with each file's note and returns an alist of the title, keywords, signature and date to set; what it leaves out stays, and a file for which it returns #f is left out of the plan. It may pause, as to ask. PROGRESS, or #f, is called with read, how many files have been read and how many there are. Call it in a task."
     (unless (procedure? change)
       (assertion-violation 'denote/notes:rename-plan "not a procedure" change))
     (%plan 'denote/notes:rename-plan paths change progress)]))

(define from-front-matter
  (case-lambda
    [(paths) (from-front-matter paths #f)]
    [(paths progress)
     "A plan that renames the files PATHS after what their front matter says, keeping their identifiers; PROGRESS as for rename-plan. Call it in a task."
     (%plan 'denote/notes:from-front-matter paths #f progress)]))

(define (file-keywords paths)
  "The keywords of the names and front matter of the files PATHS; call it in a task."
  (unless (%strings? paths)
    (assertion-violation 'denote/notes:file-keywords "not a list of paths" paths))
  (distinct
    (apply append
      (map (lambda (path)
             (let* ([parts (parse-name (path-last path))]
                    [read (%read-text path (files:buffer-visiting path))]
                    [type (and (pair? read) (front-matter-type (name-extension (path-last path)) (car read) (file-type)))]
                    [front (and type (read-front-matter (car read) type))])
               (%union-keywords (if parts (cdr (assq 'keywords parts)) '())
                                (if front (remp %damaged? (cdr (assq 'keywords front))) '()))))
           paths))
    values))

(define %writing (make-hashtable string-hash string=?))

;; Renaming many files would fill the recent files with them.
(define (%being-written? path)
  (hashtable-ref %writing (%listed-path path) #f))

(define (%position buffer index)
  (let ([document (buffers:document buffer)])
    (fxmax 1 (document:position document index (document:unit characters)))))

(define (%replace! buffer start end text)
  (buffers:replace! buffer (%position buffer start) (%position buffer end) text))

(define (%edit-front-matter! buffer entry)
  (let ([text (document:text (buffers:document buffer))]
        [type (%entry-type entry)])
    (if (and (%entry-block entry) (not (read-front-matter text type)))
        (let ([edit (%block-edit text type (%entry-block entry))])
          (%replace! buffer (car edit) (cadr edit) (caddr edit)))
        (for-each (lambda (edit) (%replace! buffer (car edit) (cadr edit) (caddr edit)))
                  (edit-front-matter text type (%entry-fields entry))))))

(define (%rewrite! path edit)
  (%call-with-file-buffer path
    (lambda (buffer)
      (let ([modified? (buffers:modified? buffer)])
        (edit buffer)
        (unless modified?
          ;; Only what the plan showed changes.
          (options:with ([files:trim-trailing-whitespace? #f] [files:require-final-newline #f])
            (files:save-buffer buffer)))))))

(define (%apply-entry! entry moved!)
  (let* ([old (entry-old-path entry)]
         [new (entry-new-path entry)]
         [infos (%inspect (list old new))]
         [stamp (%info-stamp (car infos))])
    (define moved? (not (string=? old new)))
    (define (target-taken?)
      (and moved? (or (files:buffer-visiting new) (%info-stamp (cadr infos)))))
    (cond
      [(entry-unsaved? entry)
       (let ([buffer (files:buffer-visiting old)])
         (cond
           [(not buffer) "no longer open"]
           [stamp "changed on disk"]
           [(target-taken?) (string-append (path-last new) " already exists")]
           [else
            (when (pair? (entry-lines entry)) (%edit-front-matter! buffer entry))
            (when moved?
              (files:write-file new buffer)
              (moved!))
            #t]))]
      [(not (equal? stamp (%entry-stamp entry))) "changed on disk"]
      [(target-taken?) (string-append (path-last new) " already exists")]
      [else
       (when moved?
         (files:rename-file old new)
         (moved!))
       (if (null? (entry-lines entry))
           #t
           (guard (c [(not (cancelled? c))
                      (string-append (if moved? "Renamed; front matter" "front matter") " not saved: " (%reason c))])
             (%rewrite! new (lambda (buffer) (%edit-front-matter! buffer entry)))
             #t))])))

(define (%apply-updates! path updates renamed?)
  (let ([info (car (%inspect (list path)))])
    (cond
      [(not (or renamed? (equal? (%info-stamp info) (%update-stamp (car updates))))) "changed on disk"]
      [(and (%info-stamp info) (not (%info-writable? info))) "read-only"]
      [else
       (let ([made 0])
         (define (edit! buffer)
           (let* ([text (document:text (buffers:document buffer))]
                  [type (front-matter-type (name-extension path) text (file-type))])
             (for-each
               (lambda (link)
                 (let ([update (chez:find
                                 (lambda (update)
                                   (and (equal? (%update-identifier update) (%link-identifier link))
                                        (let-values ([(read written) (%written-description type (update-old update))])
                                          (equal? (cdr (assq 'description link)) read))))
                                 updates)])
                   (when update
                     (let-values ([(read written) (%written-description type (update-new update))])
                       (%replace! buffer (cdr (assq 'description-start link)) (cdr (assq 'description-end link))
                                  written))
                     (set! made (fx+ made 1)))))
               (reverse (find-links text)))))
         (if (%info-stamp info)
             (%rewrite! path edit!)
             (edit! (files:buffer-visiting path)))
         made)])))

;; In a task of its own, so that a quit stops between files, never inside
;; one. THEN is called in that task with what the file gave, so that a file
;; under way when the quit comes is still counted.
(define (%apart thunk then)
  (join-task
    (spawn-task
      (lambda (restore)
        (then (guard (c [(not (cancelled? c)) (%reason c)])
                (thunk)))))))

(define (%call-writing paths thunk)
  (dynamic-wind
    (lambda () (for-each (lambda (path) (hashtable-set! %writing path #t)) paths))
    thunk
    (lambda ()
      (unless (memq (task-state (current-task)) '(paused woken))
        (for-each (lambda (path) (hashtable-delete! %writing path)) paths)))))

(define (%apply-link-updates! updates moved progress)
  (let* ([sources (distinct (map update-path updates) values)]
         [total (length sources)]
         [failures '()]
         [count 0])
    (let loop ([sources sources] [done 0])
      (if (null? sources)
          (values (reverse failures) count)
          (let* ([source (car sources)]
                 [renamed (assoc source moved)]
                 [path (if renamed (cdr renamed) source)]
                 [these (filter (lambda (u) (string=? (update-path u) source)) updates)])
            (when (and progress (fx= done 0)) (progress 'links 0 total))
            (%call-writing (list path)
              (lambda ()
                (%apart
                  (lambda () (%apply-updates! path these (and renamed #t)))
                  (lambda (made)
                    (if (string? made)
                        (set! failures (cons (cons path made) failures))
                        (set! count (fx+ count made)))
                    (when progress (progress 'links (fx+ done 1) total))))))
            (loop (cdr sources) (fx+ done 1)))))))

;; The index is read once, after the batch, however it ends.
(define (%call-applying thunk)
  (set! %applying (fx+ %applying 1))
  (dynamic-wind
    void
    thunk
    (lambda ()
      (unless (memq (task-state (current-task)) '(paused woken))
        (set! %applying (fx- %applying 1))
        (%files-changed!)))))

(define apply-plan!
  (case-lambda
    [(plan update-links?) (apply-plan! plan update-links? #f)]
    [(plan update-links? progress)
     "Renames and rewrites what PLAN says, and updates the link text when UPDATE-LINKS? is true. PROGRESS, or #f, is called with files or links, how many of them are done and how many there are; after a quit it is still called for the file under way. With one file to rename, the page's input is held until the call ends. Returns two values: for each file a pair of its old path and #t or why it was not done, and the number of links updated. Call it in a task."
     (unless (plan? plan)
       (assertion-violation 'denote/notes:apply-plan! "not a plan" plan))
     (unless (or (not progress) (procedure? progress))
       (assertion-violation 'denote/notes:apply-plan! "not a procedure or #f" progress))
     (let* ([entries (plan-entries plan)]
            [total (length (remp entry-skipped entries))]
            ;; Links are updated where a file went, though its front matter failed.
            [moved '()]
            [results '()]
            [link-failures '()]
            [links 0])
       (define (done-entries)
         (filter (lambda (entry) (eq? (cond [(assoc (entry-old-path entry) results) => cdr] [else #f]) #t)) entries))
       (define (apply-entries!)
         (when progress (progress 'files 0 total))
         (let loop ([left entries] [done 0])
           (unless (null? left)
             (let ([entry (car left)])
               (define (record! result)
                 (set! results (cons (cons (entry-old-path entry) result)
                                     (remp (lambda (r) (string=? (car r) (entry-old-path entry))) results))))
               (if (entry-skipped entry)
                   (begin (record! (entry-skipped entry)) (loop (cdr left) done))
                   (begin
                     (%call-writing (list (entry-new-path entry))
                       (lambda ()
                         (%apart
                           (lambda ()
                             (%apply-entry! entry
                               (lambda ()
                                 (set! moved (cons (cons (entry-old-path entry) (entry-new-path entry)) moved)))))
                           (lambda (result)
                             (record! result)
                             (when (eq? result #t) (renamed entry))
                             (when progress (progress 'files (fx+ done 1) total))))))
                     (loop (cdr left) (fx+ done 1))))))))
       (define (apply-all!)
         (apply-entries!)
         (when update-links?
           ;; A link to a note that kept its name keeps its text.
           (let* ([done (done-entries)]
                  [failed (map (lambda (entry) (note-identifier (%entry-old-note entry)))
                               (remp (lambda (entry) (or (entry-skipped entry) (memq entry done)))
                                     entries))])
             (let-values ([(failures count)
                           (%apply-link-updates!
                             (remp (lambda (update) (member (%update-identifier update) failed))
                                   (plan-link-updates plan))
                             moved progress)])
               (set! link-failures failures)
               (set! links count)))))
       ;; The one file is likely the one in view, where a key typed before its
       ;; front matter is rewritten would leave that edit unsaved.
       (%call-applying (if (= total 1) (lambda () (%held apply-all!)) apply-all!))
       (%await)
       (values (append (reverse results) link-failures) links))]))

(hooks:add! files:after-save %keep-saved!)
(hooks:add! files:after-rename %keep-renamed!)
(hooks:add! files:recent-excluded %being-written?)
(set! %loaded? #t)
;; A task, so that it runs after the configuration has set the options.
(spawn-task (lambda (restore) (unless (or %job %scanned?) (%request!))))
