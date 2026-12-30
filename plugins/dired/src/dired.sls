#!tuna
(plugin dired)
(import (paths) (buffers) (document) (views) (keys) (commands) (modes) (editing) (layout) (ui)
        (files) (file-operations) (shell-commands) (diff-mode) (file-icons) (icons) (mode-icons) (jobs) (ask) (web) (haml) (completion) (files attributes)
        (files reading) (files order)
        (hooks) (options) (tables) (saved)
        (only (datetime) format-date-time instant->zoned-date-time make-instant local-time-zone))

(define %self (current-owner))

(define-enumeration sorting (name time size extension) %sortings)

(define-enumeration column (mode links owner group size time) %columns)

(define (%names-of names) (enum-set->list (enum-set-universe names)))

(define (%one-of names)
  (lambda (v) (and (memq v (%names-of names)) #t)))

(define (%columns? v)
  (and (list? v)
       (for-all (lambda (c) (memq c (%names-of (%columns)))) v)
       (let loop ([v v]) (or (null? v) (and (not (memq (car v) (cdr v))) (loop (cdr v)))))))

(options:define-option sort (sorting name) (%one-of (%sortings))
  "How entries are ordered: name, time, size or extension, given with dired:sorting.")

(options:define-option reverse-sort? #f boolean?
  "When true, entries are in the reverse of dired:sort's order.")

(options:define-option folders-first? #f boolean?
  "When true, folders come before other entries.")

(options:define-option columns (list (column mode) (column links) (column owner) (column group) (column size) (column time))
  %columns?
  "The columns drawn before each name, in order, each given with dired:column.")

(options:define-option icons? #t boolean?
  "When true, each entry's icon is drawn before its name.")

(options:define-option free-space? #t boolean?
  "When true, the header gives the space available on the folder's file system.")

(options:define-option refresh-when-revisited? #f boolean?
  "When true, visiting a listing whose folder changed since it was read reads it again.")

(hooks:define-hook after-read "Called with a listing, current, after each read of its folder.")

(hooks:define-hook mode-hook "Called in each listing when its mode is set.")

(hooks:define-hook omitted
  "Called with an entry's path and attributes as a listing with dired:omit? true is read; an entry that returns true leaves the entry out of the listing, unless it is marked.")

(tables:define-table keymap "Keys in folder listings.")

(tables:define-table name-keymap "Keys on an entry's name, for clicks.")

(saved:define-saved %folders '() (lambda (v) (and (list? v) (for-all string? v)))
  (lambda (v) (map files:portable-path v)) (lambda (v) (map files:expanded-path v)))

(modes:define-major-mode mode (parent modes:special) (lighter "Folder") (keymap keymap) (hook mode-hook) (plugin-only #t))

(modes:define-minor-mode hide-details?
  "When true, a listing draws only marks and names."
  (majors mode))

(modes:define-minor-mode omit?
  "When true, a listing leaves out the entries an entry of dired:omitted returns true for, unless they are marked."
  (lighter "Omit")
  (majors mode)
  (on-change (lambda (on?) (%follow-omit!))))

(define %listing-kind 'dired:%listing)
(define %folder-kind 'dired:%folder)
(define %entry-kind 'dired:%entry)

(define (%with-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/))
        folder
        (string-append folder "/"))))

(define (%without-slash path)
  (let ([n (string-length path)])
    (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/))
        (substring path 0 (fx- n 1))
        path)))

(define (%home) (%with-slash (or (getenv "HOME") "/")))

(define (%parent-folder path) (%with-slash (paths:name->path ".." path)))

(jobs:define-disk-worker (%resolver path input emit)
  (may-run-late)
  (import (files reading))
  (emit (resolve-folder path)))

(jobs:define-disk-worker (%reader folder input emit)
  (may-run-late)
  (import (files reading))
  (emit (read-folder folder)))

(jobs:define-disk-worker (%state-reader folder input emit)
  (may-run-late)
  (import (files reading))
  (emit (folder-state folder)))

(module %internals
  (job-result)

  (define waiting '())

  (define (take-waiter! w)
    (and (memq w waiting)
         (begin (set! waiting (remq w waiting)) #t)))

  (define (failure-condition who f path)
    (define (as-path x)
      (if (and (string? x) (fx> (string-length x) 0) (char=? (string-ref x 0) #\/)) (paths:name->path x path) x))
    (let ([irritants (map (lambda (x) (let ([x (as-path x)]) (if (string? x) (files:abbreviated-path x) x))) (failure-irritants f))])
      (condition (failure-base-condition f as-path) (make-who-condition who)
                 (make-message-condition (if (failure-format? f) (apply format (failure-message f) irritants) (failure-message f)))
                 (make-irritants-condition (if (failure-format? f) '() irritants)))))

  (define (job-result who worker path)
    (let ([job #f] [result #f])
      (guard (c [#t (when job (jobs:stop! job)) (raise c)])
        (suspend
          (lambda (resume)
            (let ([w (cons who resume)])
              (call-as-owner %self
                (lambda ()
                  (set! job
                    (jobs:start worker path #f
                      (lambda (v) (set! result v))
                      (lambda (ended)
                        (when (take-waiter! w)
                          (resume
                            (lambda ()
                              (cond
                                [(condition? ended) (raise ended)]
                                [ended (assertion-violation who "the job was stopped")]
                                [(failure? result) (raise (failure-condition who result path))])
                              result))))))))
              (set! waiting (cons w waiting)))))))))

(import %internals)

(define (%check-buffer who b)
  (unless (buffers:buffer? b)
    (assertion-violation who "not a buffer" b)))

(define (%check-view who view)
  (unless (and (views:view? view) (views:buffer view))
    (assertion-violation who "not a view showing a buffer" view)))

(define (%check-entry who entry)
  (unless (and (document:node? entry) (eq? (document:node-kind entry) %entry-kind))
    (assertion-violation who "not an entry" entry)))

(define (%folder-node doc)
  (and (fx> (document:length doc) 2)
       (let ([root (document:token doc 0)] [folder (document:token doc 1)])
         (and (document:node? root) (eq? (document:node-kind root) %listing-kind)
              (document:node? folder) (eq? (document:node-kind folder) %folder-kind)
              folder))))

(define (folder buffer)
  (%check-buffer 'dired:folder buffer)
  (and (buffers:live? buffer)
       (let ([node (%folder-node (buffers:document buffer))])
         (and node (document:node-attribute node 'path)))))

(define (%listing-of folder-path)
  (find (lambda (b) (equal? (folder b) folder-path)) (buffers:all)))

(define (%listings) (filter folder (buffers:all)))

(define (%check-listing who b)
  (%check-buffer who b)
  (unless (folder b)
    (assertion-violation who "not a listing" b)))

;; Saved by the last run and not listed again so far, as while their
;; computer does not answer.
(define %unopened (%folders))

(define (%save-folders! listings)
  (saved:set! %folders (append (map folder listings) %unopened)))

(define (%remember-folders!) (%save-folders! (%listings)))

(define (%children node)
  (let ([acc '()])
    (document:for-each-child node (document:node-start node) (document:node-end node)
      (lambda (child at) (when (document:node? child) (set! acc (cons child acc)))))
    (reverse acc)))

(define (%entries b)
  (let ([node (%folder-node (buffers:document b))])
    (if node (filter (lambda (n) (eq? (document:node-kind n) %entry-kind)) (%children node)) '())))

(define (%entry-name entry) (document:node-attribute entry 'key))

(define (%trivial-name? name) (member name '("." "..")))

(define (%trivial? entry) (%trivial-name? (%entry-name entry)))

(define (%entry-containing doc p)
  (let loop ([node (document:enclosing doc p)])
    (cond
      [(not node) #f]
      [(eq? (document:node-kind node) %entry-kind) node]
      [else (loop (document:enclosing doc (document:node-start node)))])))

(define (entry-at view)
  (%check-view 'dired:entry-at view)
  (%entry-containing (buffers:document (views:buffer view)) (views:point view)))

(define (entries buffer)
  (%check-listing 'dired:entries buffer)
  (remp %trivial? (%entries buffer)))

(define (entry-path entry)
  (%check-entry 'dired:entry-path entry)
  (document:node-attribute entry 'path))

(define (entry-mark entry)
  (%check-entry 'dired:entry-mark entry)
  (document:node-attribute entry 'mark))

(define (entry-attributes entry)
  (%check-entry 'dired:entry-attributes entry)
  (document:node-attribute entry 'attributes))

(define (%name-start entry) (fx+ (document:node-start entry) 1))

(define (%next-entry doc entry)
  (let ([t (document:token doc (document:node-end entry))])
    (and (document:node? t) (eq? (document:node-kind t) %entry-kind) t)))

(define (%previous-entry doc entry)
  (let ([p (document:node-start entry)])
    (and (fx> p 0) (%entry-containing doc (fx- p 1)))))

;; A negative count leaves the entry at point out, as Dired's repeated
;; commands do, so DEL unmarks the entry above rather than the one at point.
(define (%entries-from doc at n)
  (let ([step (if (fx> n 0) %next-entry %previous-entry)])
    (let loop ([entry (if (fx> n 0) at (and at (%previous-entry doc at)))] [k (abs n)] [acc '()])
      (if (or (fx= k 0) (not entry))
          (reverse acc)
          (loop (step doc entry) (fx- k 1) (cons entry acc))))))

(define (%first-entry doc)
  (let ([folder (%folder-node doc)])
    (and folder
         (find (lambda (n) (eq? (document:node-kind n) %entry-kind)) (%children folder)))))

(define (%entry-datum folder-path e mark)
  (let ([name (listed-name e)])
    (%entry (list (cons 'key name) (cons 'path (string-append folder-path name)) (cons 'attributes (listed-attributes e))
                  (cons 'broken (listed-broken? e)) (cons 'folder (listed-folder? e)) (cons 'mark mark))
            (string-append name "\n"))))

(define (%header-datum folder-path used available hidden)
  (apply %header (list (cons 'key 'header) (cons 'used used) (cons 'available available) (cons 'hidden hidden))
    (append (%path-links folder-path) (list "\n"))))

(define (%path-links folder-path)
  (let* ([shown (files:abbreviated-path folder-path)]
         [home? (and (fx> (string-length shown) 0) (char=? (string-ref shown 0) #\~))]
         [start (if home? (%home) (paths:computer folder-path))]
         [parts (let loop ([chars (string->list (substring shown (if home? 2 (string-length start)) (string-length shown)))] [part '()] [acc '()])
                  (cond
                    [(null? chars) (reverse (if (null? part) acc (cons (list->string (reverse part)) acc)))]
                    [(char=? (car chars) #\/) (loop (cdr chars) '() (if (null? part) acc (cons (list->string (reverse part)) acc)))]
                    [else (loop (cdr chars) (cons (car chars) part) acc)]))])
    (let loop ([parts parts] [at start] [acc (list (%folder-link (list (cons 'path start)) (if home? "~/" start)))])
      (if (null? parts)
          (reverse acc)
          (let ([at (string-append at (car parts) "/")])
            (loop (cdr parts) at (cons* "/" (%folder-link (list (cons 'path at)) (car parts)) acc)))))))

(define (%folder? e) (eq? (file-attributes-type (listed-attributes e)) (file-type folder)))

(define (%sorted buffer entries)
  (buffers:with-buffer buffer
    (ordered entries (sort) (reverse-sort?) (and (folders-first?) %folder?) name<?)))

(define (%widths entries)
  (map (lambda (c)
         (cons c (fold-left (lambda (w e) (fxmax w (string-length (%column-text c (listed-attributes e))))) 0 entries)))
       (%names-of (%columns))))

(define (default-omitted? path attributes)
  (unless (string? path)
    (assertion-violation 'dired:default-omitted? "not a string" path))
  (let ([name (path-last path)])
    (or (string=? name ".") (string=? name "..")
        (and (fx>= (string-length name) 1) (char=? (string-ref name 0) #\#))
        (and (fx>= (string-length name) 2) (string=? (substring name 0 2) ".#")))))

;; A marked entry is kept, as Dired's omitting skips marked lines, so a
;; mark is never on an entry the user cannot see. With dired:omit? false
;; the hidden list is #f, not empty, so a change of the option is seen to
;; need a read even where nothing would be hidden.
(define (%split-hidden b folder-path entries marks)
  (buffers:with-buffer b
    (if (omit?)
        (let ([omitters (hooks:entries omitted)])
          (partition (lambda (e)
                       (and (not (marks (listed-name e)))
                            (exists (lambda (omitter) (omitter (string-append folder-path (listed-name e)) (listed-attributes e)))
                                    omitters)))
                     entries))
        (values #f entries))))

;; The names left out are kept on the folder, so a listing that hides
;; entries is still read as matching the disk.
(define (%folder-datum b folder-path read marks)
  (let*-values ([(entries) (vector->list (folder-read-entries read))]
                [(hidden shown) (%split-hidden b folder-path entries marks)]
                [(trivial others) (partition (lambda (e) (%trivial-name? (listed-name e))) shown)])
    (apply %folder (list (cons 'key 'folder) (cons 'path folder-path)
                         (cons 'modified (modification-stamp (folder-read-attributes read)))
                         (cons 'widths (%widths entries))
                         (cons 'omitted (and hidden (map listed-name hidden))))
      (%header-datum folder-path
                     (fold-left (lambda (n e) (+ n (* 512 (file-attributes-blocks (listed-attributes e))))) 0 entries)
                     (folder-read-space read)
                     (if hidden (length hidden) 0))
      (map (lambda (e)
             (%entry-datum folder-path e (marks (listed-name e))))
           (append trivial (%sorted b others))))))

(define (%protect! b)
  (let ([n (document:length (buffers:document b))])
    (buffers:set-spans! (buffers:layer b %read-only) 0 n (list (list 0 n '())))))

;; Marks are read just before the write, so a mark set while the job read
;; is kept. A mark carried to a path, as a copy's or a renamed file's,
;; comes before a mark the name already had.
(define (%marks-of b)
  (let ([marks (make-hashtable string-hash string=?)])
    (for-each (lambda (e) (let ([m (document:node-attribute e 'mark)]) (when m (hashtable-set! marks (%entry-name e) m))))
              (%entries b))
    (lambda (name) (hashtable-ref marks name #f))))

(define (%with-carried-marks folder-path carried marks)
  (lambda (name)
    (or (hashtable-ref carried (string-append folder-path name) #f) (marks name))))

(define (%no-carried-marks) (make-hashtable string-hash string=?))

(define (%points b)
  (map (lambda (view)
         (let ([entry (%entry-containing (buffers:document b) (views:point view))])
           (list view
                 (and entry (%entry-name entry))
                 (and entry (fx- (views:point view) (%name-start entry))))))
       (views:showing b)))

(define (%restore-points! b points)
  (for-each
    (lambda (p)
      (let ([view (car p)] [name (cadr p)])
        (when name
          (let ([entry (find (lambda (e) (equal? (%entry-name e) name)) (%entries b))])
            (when entry
              (views:set-point! view
                (fxmin (fx+ (%name-start entry) (caddr p)) (fx- (document:node-end entry) 2))))))))
    points))

;; Entries that keep their order are reconciled, so a read keeps their
;; history; a new order, as after a sort, would make every entry a change
;; of its own, so the folder is written whole.
(define (%reordered? b datum)
  (let ([old (make-hashtable string-hash string=?)] [new (make-hashtable string-hash string=?)])
    (for-each (lambda (e) (hashtable-set! old (%entry-name e) #t)) (%entries b))
    (let ([new-names (filter (lambda (name) (hashtable-contains? old name))
                             (map (lambda (child) (cdr (assq 'key (cadr child)))) (cdddr datum)))])
      (for-each (lambda (name) (hashtable-set! new name #t)) new-names)
      (not (equal? new-names
                   (filter (lambda (name) (hashtable-contains? new name)) (map %entry-name (%entries b))))))))

;; A mark whose file is gone at a read, as a rename under way takes it,
;; is kept by its path, for files:after-rename comes only once the rename
;; has ended, and a version control system's takes longer than a read.
(define %dropped-marks (make-hashtable string-hash string=?))

(define (%keep-dropped-marks! b read)
  (let ([marked (filter (lambda (e) (document:node-attribute e 'mark)) (%entries b))])
    (unless (null? marked)
      (let ([names (make-hashtable string-hash string=?)])
        (vector-for-each (lambda (e) (hashtable-set! names (listed-name e) #t)) (folder-read-entries read))
        (for-each
          (lambda (e)
            (unless (hashtable-contains? names (%entry-name e))
              (hashtable-set! %dropped-marks (document:node-attribute e 'path) (document:node-attribute e 'mark))))
          marked)))))

(define (%write-read! b read carried)
  (%keep-dropped-marks! b read)
  (let* ([folder-path (folder b)] [points (%points b)]
         [datum (%folder-datum b folder-path read (%with-carried-marks folder-path carried (%marks-of b)))])
    (buffers:with-silent-edits b
      (if (%reordered? b datum)
          (let ([node (%folder-node (buffers:document b))])
            (buffers:splice! b (document:node-start node) (document:node-end node) (document:from-datum datum)))
          (buffers:reconcile! b (document:token (buffers:document b) 0) (list datum))))
    (%protect! b)
    (%restore-points! b points)
    (buffers:with-buffer b (after-read b))))

(define (%make-listing! folder-path read)
  (let ([b (buffers:make (files:abbreviated-path folder-path) (%listing '()))])
    (buffers:with-silent-edits b
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (list (%folder-datum b folder-path read (lambda (name) #f)))))
    (modes:set-major-mode mode b)
    (%protect! b)
    (set! %unopened (remove folder-path %unopened))
    (%remember-folders!)
    (buffers:with-buffer b (after-read b))
    b))

(define (%check-task who)
  (unless (current-task)
    (assertion-violation who "not in a task")))

(define (%read-at? listing state)
  (let ([node (%folder-node (buffers:document listing))])
    (and (eqv? (state-stamp state) (document:node-attribute node 'modified))
         (equal? (state-names state)
                 (list-sort string<?
                   (append (map %entry-name (remp %trivial? (%entries listing)))
                           (remp %trivial-name? (or (document:node-attribute node 'omitted) '()))))))))

;; A folder that is gone is no change, so a listing of it is not read again
;; until the user asks.
(define (%stale? listing)
  (let ([state (guard (c [(i/o-error? c) #f]) (job-result 'dired:stale? %state-reader (folder listing)))])
    (and state (not (%read-at? listing state)))))

(define (%no-such-folder who c)
  (let ([path (%with-slash (i/o-error-filename c))])
    (raise (condition (make-i/o-file-does-not-exist-error path) (make-who-condition who) (make-format-condition)
                      (make-message-condition "Cannot read ~a: no such folder")
                      (make-irritants-condition (list (files:abbreviated-path path)))))))

(define (visit folder-path)
  (unless (string? folder-path)
    (assertion-violation 'dired:visit "not a string" folder-path))
  (%check-task 'dired:visit)
  (let* ([given (files:expanded-path folder-path)]
         [found (guard (c [(i/o-file-does-not-exist-error? c) (%no-such-folder 'dired:visit c)])
                  (job-result 'dired:visit %resolver given))]
         [resolved (%with-slash (paths:name->path (resolved-path found) given))] [modified (resolved-modified found)])
    (unless modified
      (raise (condition (make-i/o-filename-error resolved) (make-who-condition 'dired:visit) (make-format-condition)
                        (make-message-condition "~a is not a folder")
                        (make-irritants-condition (list (files:abbreviated-path (%without-slash resolved)))))))
    (let ([b (%listing-of resolved)])
      (if b
          (begin
            (when (%stale? b)
              (if (buffers:with-buffer b (refresh-when-revisited?))
                  (refresh b)
                  (ask:message "Folder changed on disk; type g to refresh")))
            b)
          (let ([read (job-result 'dired:visit %reader resolved)])
            (or (%listing-of resolved) (%make-listing! resolved read)))))))

(define (%refresh! who buffer carried)
  (%check-listing who buffer)
  (%check-task who)
  (let* ([folder-path (folder buffer)]
         [read (guard (c [(i/o-file-does-not-exist-error? c) (%no-such-folder who c)])
                 (job-result who %reader folder-path))])
    (when (and (buffers:live? buffer) (equal? (folder buffer) folder-path))
      (%write-read! buffer read carried))))

(commands:define-command (refresh [buffer (buffers:current)])
  "Reads the folder of the listing BUFFER again, keeping marks and points."
  (%refresh! 'dired:refresh buffer (%no-carried-marks)))

(define (%refresh-folders! folders carried)
  (for-each
    (lambda (f)
      (let ([b (%listing-of f)])
        (when b
          (guard (c [(and (i/o-error? c) (not (cancelled? c))) (void)])
            (%refresh! 'dired:refresh b carried)))))
    (let loop ([fs folders] [acc '()])
      (cond
        [(null? fs) (reverse acc)]
        [(member (car fs) acc) (loop (cdr fs) acc)]
        [else (loop (cdr fs) (cons (car fs) acc))]))))

(define (%read-hiding? b)
  (and (document:node-attribute (%folder-node (buffers:document b)) 'omitted) #t))

;; The listings are chosen when the task runs, so one a command has read
;; again meanwhile, as dired:jump does, is not read twice.
(define (%follow-omit!)
  (spawn-task
    (lambda (restore)
      (%refresh-folders!
        (map folder (filter (lambda (b) (not (eq? (%read-hiding? b) (and (buffers:with-buffer b (omit?)) #t)))) (%listings)))
        (%no-carried-marks)))))

(define (%hiding? b name)
  (and (member name (or (document:node-attribute (%folder-node (buffers:document b)) 'omitted) '())) #t))

(define (place-point! view)
  (%check-view 'dired:place-point! view)
  (%check-listing 'dired:place-point! (views:buffer view))
  (let* ([b (views:buffer view)]
         [entry (or (find (lambda (e) (not (%trivial? e))) (%entries b)) (%first-entry (buffers:document b)))])
    (when entry
      (views:set-point! view (%name-start entry)))))

;; A view shows a buffer from its first stop, which in a listing is ., so
;; point there or on .. has not been placed.
(define (%place-point! view)
  (let ([at (%entry-containing (buffers:document (views:buffer view)) (views:point view))])
    (when (or (not at) (%trivial? at))
      (place-point! view))))

(define (%point-on! view path)
  (let ([entry (find (lambda (e) (equal? (document:node-attribute e 'path) path)) (%entries (views:buffer view)))])
    (if entry
        (views:set-point! view (%name-start entry))
        (%place-point! view))))

(define (%show-listing! b)
  (layout:switch-to-buffer b)
  (let ([view (layout:selected-view)])
    (when (eq? (views:buffer view) b)
      (%place-point! view))))

(define (%path-of-point who)
  (let* ([view (views:current)] [entry (and view (views:buffer view) (entry-at view))])
    (unless entry
      (error who "no file on this line"))
    (entry-path entry)))

(commands:define-command (open [folder-path (ask:file-name "Folder: " (files:directory))])
  "Shows the listing of FOLDER-PATH in the selected view."
  (%show-listing! (visit folder-path)))

(define (%show-at! b path)
  (layout:switch-to-buffer b)
  (let ([view (layout:selected-view)])
    (when (eq? (views:buffer view) b)
      (%point-on! view path))))

(define (%show-in-folder! file)
  (let ([b (visit (%with-slash (path-parent file)))])
    (when (%hiding? b (path-last file))
      (buffers:with-buffer b (options:set-local! omit? #f))
      (refresh b))
    (%show-at! b file)))

(commands:define-command (jump [buffer (buffers:current)])
  "Shows the listing of the folder holding BUFFER's file, with point on it; for a listing, its parent's listing, with point on its folder."
  (%check-buffer 'dired:jump buffer)
  (let ([listed (folder buffer)] [file (files:path buffer)])
    (cond
      [listed (%show-at! (visit (%parent-folder listed)) (substring listed 0 (fx- (string-length listed) 1)))]
      [file (%show-in-folder! file)]
      [else (%show-listing! (visit (files:directory buffer)))])))

(commands:define-command (jump-to-file [path (ask:file-name "Jump to file: ")] [other-view? (and (commands:prefix-argument) #t)])
  "Shows the listing of the folder holding PATH, with point on it, as dired:jump does for a buffer's file; with OTHER-VIEW?, in another view, which it selects."
  (let ([path (%named-path 'dired:jump-to-file path)])
    (if other-view?
        (layout:call-with-overriding-action layout:display-in-other-view (lambda () (%show-in-folder! path)))
        (%show-in-folder! path))))

(commands:define-command (up [buffer (buffers:current)])
  "Shows the listing of the parent of the folder the listing BUFFER lists, with point on that folder."
  (%check-listing 'dired:up buffer)
  (let ([listed (folder buffer)])
    (%show-at! (visit (%parent-folder listed)) (substring listed 0 (fx- (string-length listed) 1)))))

(commands:define-command (find-file [path (%path-of-point 'dired:find-file)])
  "Visits PATH and shows its buffer in the selected view; a folder shows its listing."
  (unless (string? path)
    (assertion-violation 'dired:find-file "not a string" path))
  (let ([b (files:visit path)])
    (if (folder b) (%show-listing! b) (layout:switch-to-buffer b))))

(define (%display-path! path select?)
  (let* ([b (files:visit path)] [view (layout:display-buffer b)])
    (when (folder b) (%place-point! view))
    (when select? (layout:select! view))))

(commands:define-command (find-file-other-view [path (%path-of-point 'dired:find-file-other-view)])
  "Visits PATH, shows its buffer in another view and selects that view."
  (unless (string? path)
    (assertion-violation 'dired:find-file-other-view "not a string" path))
  (%display-path! path #t))

(commands:define-command (display-file [path (%path-of-point 'dired:display-file)])
  "Visits PATH and shows its buffer in another view, leaving the listing's view selected."
  (unless (string? path)
    (assertion-violation 'dired:display-file "not a string" path))
  (%display-path! path #f))

(commands:define-command (mouse-find-file [event (keys:command-event)])
  "Visits the entry clicked, shows it in another view and selects that view."
  (unless (keys:event? event)
    (assertion-violation 'dired:mouse-find-file "not a mouse event" event))
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [p (views:posn-point posn)]
         [entry (and view p (views:buffer view) (%entry-containing (buffers:document (views:buffer view)) p))])
    (unless entry
      (error 'dired:mouse-find-file "no file at the click"))
    (%display-path! (entry-path entry) #t)))

(commands:define-command (%follow-folder-link [link (ui:pushed-button)])
  "Shows the listing of the folder the header's link names."
  (%show-listing! (visit (document:node-attribute link 'path))))

(define (%check-count who n)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n)))

(define (%entry-after doc p n)
  (let ([entry (%entry-containing doc p)])
    (if entry
        (let loop ([entry entry] [n n])
          (cond
            [(fx= n 0) entry]
            [(fx> n 0) (let ([next (%next-entry doc entry)]) (if next (loop next (fx- n 1)) entry))]
            [else (let ([before (%previous-entry doc entry)]) (if before (loop before (fx+ n 1)) entry))]))
        (let ([first (%first-entry doc)])
          (and first (if (fx> n 0) (%entry-after doc (%name-start first) (fx- n 1)) first))))))

(define (%move-entries who n)
  (let ([view (views:current)])
    (editing:move-cursors! who view n
      (lambda (c doc lo hi)
        (let ([entry (%entry-after doc (views:cursor-point c) n)])
          (values (if entry (%name-start entry) (views:cursor-point c)) #f))))))

(commands:define-command (next-line [n (commands:prefix-number)])
  "Moves each cursor N entries down, to the start of the entry's name."
  (%check-count 'dired:next-line n)
  (%move-entries 'dired:next-line n))

(commands:define-command (previous-line [n (commands:prefix-number)])
  "Moves each cursor N entries up, to the start of the entry's name."
  (%check-count 'dired:previous-line n)
  (%move-entries 'dired:previous-line (- n)))

;; Only an entry's opening holds its mark, so a mark change rewrites the
;; opening alone and the name's text, points and anchors stay.
(define (%set-mark! b entry mark)
  (let ([start (document:node-start entry)])
    (buffers:splice! b start (fx+ start 1)
      (document:slice
        (document:from-datum
          (%entry (map (lambda (key) (cons key (if (eq? key 'mark) mark (document:node-attribute entry key))))
                       '(key path attributes broken folder mark))))
        0 1))))

(define (%check-mark who mark)
  (unless (or (not mark) (char? mark))
    (assertion-violation who "not a mark character or #f" mark)))

(define (%change-marks! b entries mark-of)
  (fold-left
    (lambda (n e)
      (let ([new (mark-of e)])
        (if (or (%trivial? e) (eqv? new (document:node-attribute e 'mark)))
            n
            (begin (%set-mark! b e new) (fx+ n 1)))))
    0 entries))

(define (mark-where! buffer predicate mark)
  (%check-listing 'dired:mark-where! buffer)
  (unless (procedure? predicate)
    (assertion-violation 'dired:mark-where! "not a procedure" predicate))
  (%check-mark 'dired:mark-where! mark)
  (%change-marks! buffer (filter predicate (%entries buffer)) (lambda (e) mark)))

(define (%region-entries view)
  (let ([mark (views:mark view)])
    (and mark
         (let* ([point (views:point view)] [lo (fxmin point mark)] [hi (fxmax point mark)])
           (filter (lambda (e) (and (fx< (%name-start e) hi) (fx> (fx- (document:node-end e) 1) lo)))
                   (%entries (views:buffer view)))))))

(define (%mark-entries! who n mark)
  (%check-count who n)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (%check-listing who b)
    (let ([region (%region-entries view)])
      (if region
          (%change-marks! b region (lambda (e) mark))
          (let* ([doc (buffers:document b)]
                 [entries (%entries-from doc (%entry-containing doc (views:point view)) n)])
            (%change-marks! b entries (lambda (e) mark))
            (unless (null? entries)
              (let ([last (car (last-pair entries))])
                (views:set-point! view
                  (%name-start (or (and (fx> n 0) (%next-entry doc last)) last))))))))))

(commands:define-command (mark [n (commands:prefix-number)])
  "Marks the entry at point with * and moves to the next, N times, or every entry in the region."
  (%mark-entries! 'dired:mark n #\*))

(commands:define-command (unmark [n (commands:prefix-number)])
  "Removes the mark of the entry at point and moves to the next, N times, or of every entry in the region."
  (%mark-entries! 'dired:unmark n #f))

(commands:define-command (unmark-backward [n (commands:prefix-number)])
  "Moves to the entry above and removes its mark, N times."
  (%mark-entries! 'dired:unmark-backward (- n) #f))

(commands:define-command (flag-deletion [n (commands:prefix-number)])
  "Flags the entry at point with D and moves to the next, N times, or every entry in the region."
  (%mark-entries! 'dired:flag-deletion n #\D))

(commands:define-command (unmark-all [buffer (buffers:current)])
  "Removes every mark in the listing BUFFER."
  (%check-listing 'dired:unmark-all buffer)
  (let ([n (%change-marks! buffer (%entries buffer) (lambda (e) #f))])
    (ask:message (if (fx= n 1) "1 mark removed" (format "~a marks removed" n)))))

(commands:define-command (toggle-marks [buffer (buffers:current)])
  "Marks with * the unmarked entries of BUFFER and unmarks those marked *, or only the entries in the region."
  (%check-listing 'dired:toggle-marks buffer)
  (let* ([view (views:current)]
         [entries (or (and view (eq? (views:buffer view) buffer) (%region-entries view)) (%entries buffer))])
    (%change-marks! buffer entries
      (lambda (e)
        (case (document:node-attribute e 'mark)
          [(#f) #\*]
          [(#\*) #f]
          [else (document:node-attribute e 'mark)])))
    (void)))

(define (%mark-telling! buffer entries mark kind)
  (let ([mark (if (commands:prefix-argument) #f mark)])
    (file-operations:tell-marked (%change-marks! buffer entries (lambda (e) mark)) kind mark)))

(define (%mark-kind! who buffer predicate kind)
  (%check-listing who buffer)
  (%mark-telling! buffer (filter (lambda (e) (predicate (document:node-attribute e 'attributes))) (%entries buffer)) #\* kind))

(commands:define-command (mark-folders [buffer (buffers:current)])
  "Marks every folder of BUFFER with *; with a prefix argument, unmarks them."
  (%mark-kind! 'dired:mark-folders buffer
    (lambda (a) (eq? (file-attributes-type a) (file-type folder)))
    "folder"))

(commands:define-command (mark-links [buffer (buffers:current)])
  "Marks every symbolic link of BUFFER with *; with a prefix argument, unmarks them."
  (%mark-kind! 'dired:mark-links buffer
    (lambda (a) (eq? (file-attributes-type a) (file-type link)))
    "symbolic link"))

(commands:define-command (mark-executables [buffer (buffers:current)])
  "Marks every file of BUFFER that some user may execute, folders left out, with *; with a prefix argument, unmarks them."
  (%mark-kind! 'dired:mark-executables buffer
    (lambda (a) (and (not (eq? (file-attributes-type a) (file-type folder)))
                     (not (fx= 0 (fxand (file-attributes-mode a) #o111)))))
    "executable file"))

;; As Emacs's dired-mark-if, only the region's entries when there is one.
(define (%mark-matching! who buffer pattern mark)
  (%check-listing who buffer)
  (let* ([view (views:current)]
         [entries (remp %trivial? (or (and view (eq? (views:buffer view) buffer) (%region-entries view)) (%entries buffer)))]
         [matching (make-hashtable string-hash string=?)])
    (for-each (lambda (path) (hashtable-set! matching path #t))
              (file-operations:matching-paths pattern (map entry-path entries)))
    (%mark-telling! buffer (filter (lambda (e) (hashtable-contains? matching (entry-path e))) entries) mark "matching file")))

(commands:define-command (mark-matching [pattern (file-operations:read-marking-pattern "Mark files (regexp): ")] [buffer (buffers:current)])
  "Marks with * each entry of BUFFER, or of the region, whose name the regexp PATTERN matches; with a prefix argument, unmarks them."
  (%mark-matching! 'dired:mark-matching buffer pattern #\*))

(commands:define-command (flag-matching [pattern (file-operations:read-marking-pattern "Flag for deletion (regexp): ")] [buffer (buffers:current)])
  "Flags with D each entry of BUFFER, or of the region, whose name the regexp PATTERN matches; with a prefix argument, unmarks them."
  (%mark-matching! 'dired:flag-matching buffer pattern #\D))

(define (%count-prefix prefix)
  (and (fixnum? prefix) (not (fx= prefix 0)) prefix))

(define operation-paths
  (case-lambda
    [(view) (operation-paths view (commands:prefix-argument))]
    [(view prefix)
     (%check-view 'dired:operation-paths view)
     (let* ([b (views:buffer view)] [doc (buffers:document b)]
            [at (%entry-containing doc (views:point view))]
            [chosen
             (cond
               [(%count-prefix prefix) (%entries-from doc at prefix)]
               [(or (pair? prefix) (eq? prefix '-)) (if at (list at) '())]
               [else
                (let ([marked (filter (lambda (e) (eqv? (document:node-attribute e 'mark) #\*)) (%entries b))])
                  (cond
                    [(pair? marked) marked]
                    [at (list at)]
                    [else '()]))])]
            [paths (map (lambda (e) (document:node-attribute e 'path)) (remp %trivial? chosen))])
       (cond
         [(pair? paths) paths]
         [(null? chosen) (error 'dired:operation-paths "no file on this line")]
         [else (error 'dired:operation-paths "Cannot operate on . or ..")]))]))

(define (%count-text n) (if (= n 1) "1 file" (format "~a files" n)))

(define (%named-path who path)
  (unless (string? path)
    (assertion-violation who "not a string" path))
  (%without-slash (files:expanded-path path (files:directory))))

(commands:define-command (delete-flagged [buffer (buffers:current)])
  "Deletes the entries of the listing BUFFER flagged D."
  (%check-listing 'dired:delete-flagged buffer)
  (let ([paths (map (lambda (e) (document:node-attribute e 'path))
                    (filter (lambda (e) (eqv? (document:node-attribute e 'mark) #\D)) (%entries buffer)))])
    (if (null? paths)
        (ask:message "(No deletions requested)")
        (file-operations:delete paths #\D))))

(define (%mark-of path)
  (let* ([b (%listing-of (%parent-folder path))]
         [e (and b (find (lambda (e) (equal? (document:node-attribute e 'path) path)) (%entries b)))])
    (if e (document:node-attribute e 'mark) (hashtable-ref %dropped-marks path #f))))

;; A listing may be read again while an operation still runs, as
;; auto-revert reads it, and then no longer lists the files moved so far,
;; so each mark is taken as its file moves.
(define %moved-marks (make-hashtable string-hash string=?))

(define (%note-moved-mark! from to)
  (let ([mark (%mark-of from)])
    (if mark
        (hashtable-set! %moved-marks to mark)
        (hashtable-delete! %moved-marks to))))

(define (%take-moved-mark! to)
  (let ([mark (hashtable-ref %moved-marks to #f)])
    (hashtable-delete! %moved-marks to)
    mark))

(define (%carried-marks operation pairs)
  (let ([carried (%no-carried-marks)])
    (for-each
      (lambda (pair)
        (let ([mark (and (car pair) (cdr pair)
                         (case operation [(copy) #\C] [(link) #\Y] [else (%take-moved-mark! (cdr pair))]))])
          (when mark (hashtable-set! carried (cdr pair) mark))))
      pairs)
    carried))

(define (%landed operation pairs)
  (if (eq? operation (file-operations:operation make))
      (cdar pairs)
      (let ([last (car (last-pair pairs))])
        (and (car last) (cdr last)))))

(define (%follow-operation operation pairs)
  (%refresh-folders! (map %parent-folder (filter values (append (map car pairs) (map cdr pairs))))
                     (%carried-marks operation pairs))
  (hashtable-clear! %dropped-marks)
  (let ([view (views:current)] [landed (%landed operation pairs)])
    (when (and view landed (views:buffer view) (equal? (folder (views:buffer view)) (%parent-folder landed)))
      (%point-on! view landed))))

(define (%read-sorting)
  (if (pair? (commands:prefix-argument))
      (string->symbol (ask:line "Sort by (name, time, size or extension): "))
      (if (eq? (buffers:with-buffer (buffers:current) (sort)) (sorting name)) (sorting time) (sorting name))))

(commands:define-command (sort-by [buffer (buffers:current)] [order (%read-sorting)])
  "Sets dired:sort to ORDER in the listing BUFFER and orders its entries again."
  (%check-listing 'dired:sort-by buffer)
  (unless ((%one-of (%sortings)) order)
    (assertion-violation 'dired:sort-by "not a dired:sorting name" order))
  (buffers:with-buffer buffer (options:set-local! sort order))
  (refresh buffer))

(commands:define-command (toggle-details [buffer (buffers:current)])
  "Shows or hides every column but marks and names in the listing BUFFER."
  (%check-listing 'dired:toggle-details buffer)
  (buffers:with-buffer buffer (options:set-local! hide-details? (not (hide-details?)))))

(commands:define-command (toggle-omit [buffer (buffers:current)])
  "Sets dired:omit? in the listing BUFFER to the opposite of its value there, which reads the folder again."
  (%check-listing 'dired:toggle-omit buffer)
  (buffers:with-buffer buffer (options:set-local! omit? (not (omit?)))))

(define (%path-at-mark view)
  (let* ([mark (views:mark view)] [entry (and mark (%entry-containing (buffers:document (views:buffer view)) mark))])
    (and entry (not (%trivial? entry)) (entry-path entry))))

(define (%read-compared path)
  (file-operations:refuse-another-computer 'dired:compare (list path))
  (let* ([original (diff-mode:backup-original path)]
         [candidate (or (%path-at-mark (views:current))
                        (if original (and (file-exists? original) original) (diff-mode:latest-backup path)))]
         [question (format "Diff ~a with: " (path-last path))])
    (if (and candidate (not (string=? candidate path)))
        (ask:file-name question (%parent-folder candidate) (path-last candidate))
        (ask:file-name question (file-operations:target-folder (list path))))))

(define (%read-comparison)
  (let ([path (%path-of-point 'dired:compare)])
    (when (%trivial-name? (path-last path))
      (error 'dired:compare "Cannot operate on . or .."))
    (values path (%read-compared path))))

(commands:define-command (compare [(path other) (%read-comparison)])
  "Shows what the program diff finds different between OTHER, the old file, and PATH, the new; of a file and its backup, the backup is the old. A prefix argument asks for the program's switches."
  (let* ([path (%named-path 'dired:compare path)] [other (%named-path 'dired:compare other)])
    (file-operations:refuse-another-computer 'dired:compare (list path other))
    (if (equal? (diff-mode:backup-original path) other)
        (diff-mode:compare-files path other)
        (diff-mode:compare-files other path))))

(define (size-text size)
  (unless (and (integer? size) (exact? size) (>= size 0))
    (assertion-violation 'dired:size-text "not a size" size))
  (number->string size))

;; As ls: a time more than six months ago, or in the future, gives its
;; year in place of the hour.
(define %half-year 15778476)

(define (time-text seconds)
  (unless (and (integer? seconds) (exact? seconds))
    (assertion-violation 'dired:time-text "not a time in seconds" seconds))
  (let ([now (time-second (current-time 'time-utc))])
    (format-date-time (if (and (<= seconds now) (> seconds (- now %half-year))) "%b %e %H:%M" "%b %e %_5Y")
      (instant->zoned-date-time (make-instant seconds 0) (local-time-zone)))))

(define (%owner-text a) (or (file-attributes-owner a) (number->string (file-attributes-uid a))))

(define (%group-text a) (or (file-attributes-group a) (number->string (file-attributes-gid a))))

(define (%mode-text a)
  (let ([mode (file-attributes-mode a)] [type (file-attributes-type a)])
    (define (bit? b) (not (fx= 0 (fxand mode b))))
    (define (special x special-bit lower upper)
      (cond
        [(and (bit? special-bit) (bit? x)) lower]
        [(bit? special-bit) upper]
        [(bit? x) #\x]
        [else #\-]))
    (string (case type [(folder) #\d] [(link) #\l] [(file) #\-] [else #\?])
            (if (bit? #o400) #\r #\-) (if (bit? #o200) #\w #\-) (special #o100 #o4000 #\s #\S)
            (if (bit? #o40) #\r #\-) (if (bit? #o20) #\w #\-) (special #o10 #o2000 #\s #\S)
            (if (bit? #o4) #\r #\-) (if (bit? #o2) #\w #\-) (special #o1 #o1000 #\t #\T))))

(define (%column-text c a)
  (case c
    [(mode) (%mode-text a)]
    [(links) (number->string (file-attributes-links a))]
    [(owner) (%owner-text a)]
    [(group) (%group-text a)]
    [(size) (size-text (file-attributes-size a))]
    [(time) (time-text (file-attributes-modified a))]))

(define (%column-width c widths) (cdr (assq c widths)))

(define (%shown-columns) (if (hide-details?) '() (columns)))

(define (%draw-listing node view)
  (haml (:div.dired (views:draw-children view node))))

(define (%draw-folder node view)
  (let ([widths (document:node-attribute node 'widths)])
    (haml (:div.dired-folder
            ([style "--dired-columns:1ch "
                    (apply string-append (map (lambda (c) (format "~ach " (%column-width c widths))) (%shown-columns)))
                    "auto 1fr"])
            (views:draw-children view node)))))

(define (%sort-text)
  (string-append "by " (symbol->string (sort)) (if (reverse-sort?) ", reversed" "")
                 (if (folders-first?) ", folders first" "")))

(define (%draw-header node view)
  (let ([used (document:node-attribute node 'used)] [available (document:node-attribute node 'available)]
        [hidden (document:node-attribute node 'hidden)])
    (haml (:div.dired-header
            (:div ([data-face "dired.header"]) (views:draw-children view node))
            (:div.dired-summary
              (unless (hide-details?)
                (:span "total used in directory " (size-text used)))
              (when (and (not (hide-details?)) (free-space?) available)
                (:span " available " (size-text available)))
              (when (fx> hidden 0)
                (:span.dired-hidden (format "~a hidden" (%count-text hidden))))
              (:span.dired-sort (%sort-text)))))))

(define (%name-face entry a)
  (case (document:node-attribute entry 'mark)
    [(#\D) "dired.flagged"]
    [(#f) (cond
            [(document:node-attribute entry 'broken) "dired.broken-link"]
            [(eq? (file-attributes-type a) (file-type link)) "dired.link"]
            [(eq? (file-attributes-type a) (file-type folder)) "dired.folder"]
            [else #f])]
    [else "dired.marked"]))

;; An empty box, where no loaded set draws the icon, keeps the names in
;; one column.
(define (%draw-icon node)
  (let* ([path (document:node-attribute node 'path)] [folder? (document:node-attribute node 'folder)]
         [icon (if folder? (file-icons:for-folder path #f) (file-icons:for-file path))])
    (haml (:span.dired-icon ([aria-hidden "true"])
            (if icon (icons:file-icon icon) (icons:icon (if folder? 'folder 'file)))))))

(define (%draw-entry node view)
  (let ([a (document:node-attribute node 'attributes)] [mark (document:node-attribute node 'mark)])
    (haml (:div.dired-entry ([data-mark (and mark (string mark))])
            (:div.dired-mark ([data-face "dired.mark"]) (if mark (string mark) " "))
            (map (lambda (c) (haml (:div ([class "dired-" (symbol->string c)]) (%column-text c a))))
                 (%shown-columns))
            (:div.dired-name ([data-tuna-at (views:keymap-mark name-keymap)] [data-landing])
              (when (icons?) (%draw-icon node))
              (:div ([data-face (%name-face node a)]) (views:draw-children view node)))
            (when (and (not (hide-details?)) (file-attributes-target a))
              (:div.dired-target "-> " (file-attributes-target a)))))))

(buffers:define-kind %listing (content nodes) (draw %draw-listing))
(buffers:define-kind %folder (content nodes) (draw %draw-folder))
(buffers:define-kind %header (stops none) (draw %draw-header))
(buffers:define-kind %entry (draw %draw-entry))
(ui:define-link %folder-link %follow-folder-link)

;; The header's links take typed text by their kind, so one read-only span
;; over the whole listing refuses every edit; the plugin writes with
;; reconcile! and splice!, which ask no layer.
(buffers:define-layer %read-only (read-only) (sticky both))

(define (%move-listing! b new-folder)
  (let* ([old (%listing-of new-folder)] [node (%folder-node (buffers:document b))]
         [datum (car (document:datums (document:slice (buffers:document b) (document:node-start node) (document:node-end node))))]
         [attributes (cadr datum)])
    (when old
      (for-each (lambda (view) (views:set-buffer! view b)) (views:showing old))
      (buffers:kill! old))
    (buffers:rename! b (files:abbreviated-path new-folder))
    (buffers:with-silent-edits b
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (list
          (apply %folder (map (lambda (a) (if (eq? (car a) 'path) (cons 'path new-folder) a)) attributes)
            (map (lambda (child)
                   (cond
                     [(not (pair? child)) child]
                     [(eq? (car child) %entry-kind)
                      (let ([name (cdr (assq 'key (cadr child)))])
                        (cons* (car child)
                               (map (lambda (a) (if (eq? (car a) 'path) (cons 'path (string-append new-folder name)) a))
                                    (cadr child))
                               (cddr child)))]
                     [else
                      (let ([a (cadr child)])
                        (%header-datum new-folder (cdr (assq 'used a)) (cdr (assq 'available a)) (cdr (assq 'hidden a))))]))
                 (cddr datum))))))
    (%protect! b)
    (when old
      (spawn-task (lambda (restore) (when (buffers:live? b) (refresh b)))))))

(define (%follow-rename from to)
  (%note-moved-mark! from to)
  (for-each
    (lambda (b)
      (let* ([listed (folder b)] [new (and listed (files:renamed-path listed from to))])
        (when new (%move-listing! b new))))
    (%listings))
  (%remember-folders!))

(define (%forget-killed b)
  (when (folder b)
    (%save-folders! (remq b (%listings)))))

;; A folder gone since the last run is left out, as Emacs's desktop
;; leaves out a missing folder.
(define (%reopen! folders)
  (for-each
    (lambda (f)
      (unless (%listing-of f)
        (guard (c [(and (i/o-error? c) (not (cancelled? c)))
                   (ask:message (format "Folder ~a no longer exists" (files:abbreviated-path f)))])
          (visit f)))
      (set! %unopened (remove f %unopened))
      ;; One now listed under another name, or gone, leaves its own free.
      (buffers:withdraw-promise! (files:abbreviated-path f)))
    folders)
  (%remember-folders!))

;; In a task for each computer, so one that does not answer holds back no
;; other's folders.
(define (%reopen-saved!)
  (let loop ([left %unopened])
    (unless (null? left)
      (let*-values ([(computer) (paths:computer (car left))]
                    [(these others) (partition (lambda (f) (string=? (paths:computer f) computer)) left)])
        ;; Another computer's may be listed long after the start.
        (unless (string=? computer "/")
          (for-each (lambda (f) (buffers:promise! (files:abbreviated-path f))) these))
        (spawn-task (lambda (restore) (%reopen! these)))
        (loop others)))))

(define (%entry-target view)
  (let ([entry (entry-at view)])
    (and entry
         (let ([path (entry-path entry)])
           (completion:make-target completion:file-category path (files:abbreviated-path path)
                                   (document:node-start entry) (document:node-end entry))))))

;; An entry's line never wraps, and a long link target can take it past
;; the length at which a view that wraps counts a line as many rows.
(define (%set-local-options)
  (options:set-local! files:offer-save? #f buffers:revert-function refresh buffers:stale-function %stale?
                      views:wrap-lines #f)
  (hooks:add-local! completion:target-finders %entry-target -20))

(hooks:add! mode-hook %set-local-options)
(hooks:add! files:folder-visitors visit)
(hooks:add! files:directory-finders folder)
(hooks:add! files:after-rename %follow-rename)
(tables:set! file-operations:path-finders mode operation-paths)
(hooks:add! file-operations:after-operation %follow-operation)
(hooks:add! buffers:killed %forget-killed)
(hooks:add! omitted default-omitted?)
(tables:set! mode-icons:icons mode 'folder)
(tables:set! web:stylesheets 'dired "dired/dired.css")
(keys:bind! keys:global "C-x d" open)
(keys:bind! keys:global "C-x C-j" jump)
(keys:bind! keymap "RET" find-file)
(keys:bind! keymap "f" find-file)
(keys:bind! keymap "e" find-file)
(keys:bind! keymap "o" find-file-other-view)
(keys:bind! keymap "C-o" display-file)
(keys:bind! keymap "^" up)
(keys:bind! keymap "n" next-line)
(keys:bind! keymap "SPC" next-line)
(keys:bind! keymap "p" previous-line)
(keys:bind! keymap "S-SPC" previous-line)
(keys:remap! keymap editing:next-line next-line)
(keys:remap! keymap editing:previous-line previous-line)
(tables:set! views:previews next-line "landing-down")
(tables:set! views:previews previous-line "landing-up")
(keys:bind! keymap "m" mark)
(keys:bind! keymap "* m" mark)
(keys:bind! keymap "u" unmark)
(keys:bind! keymap "* u" unmark)
(keys:bind! keymap "DEL" unmark-backward)
(keys:bind! keymap "* DEL" unmark-backward)
(keys:bind! keymap "d" flag-deletion)
(keys:bind! keymap "U" unmark-all)
(keys:bind! keymap "* !" unmark-all)
(keys:bind! keymap "t" toggle-marks)
(keys:bind! keymap "* t" toggle-marks)
(keys:bind! keymap "* /" mark-folders)
(keys:bind! keymap "* @" mark-links)
(keys:bind! keymap "* *" mark-executables)
(keys:bind! keymap "x" delete-flagged)
(keys:bind! keymap "D" file-operations:delete)
(keys:bind! keymap "S-<delete>" file-operations:delete-permanently)
(keys:bind! keymap "R" file-operations:rename)
(keys:bind! keymap "C" file-operations:copy)
(keys:bind! keymap "S" file-operations:make-symbolic-link)
(keys:bind! keymap "+" file-operations:make-folder)
(keys:bind! keymap "w" file-operations:copy-names-as-kill)
(keys:bind! keymap "!" shell-commands:shell-command-on-files)
(keys:bind! keymap "&" shell-commands:async-shell-command-on-files)
(keys:bind! keymap "=" compare)
(keys:bind! keymap "% m" mark-matching)
(keys:bind! keymap "* %" mark-matching)
(keys:bind! keymap "% d" flag-matching)
(keys:bind! keymap "% R" file-operations:rename-matching)
(keys:bind! keymap "s" sort-by)
(keys:bind! keymap "(" toggle-details)
(keys:bind! keymap "C-x M-o" toggle-omit)
(keys:bind! name-keymap "<mouse-1>" mouse-find-file)
(keys:bind! name-keymap "<mouse-2>" mouse-find-file)
(keys:bind! name-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! name-keymap "<drag-mouse-1>" keys:ignore)
(keys:bind! completion:file-action-keymap "j" jump-to-file)
(%reopen-saved!)
(for-each (lambda (command) (tables:set! commands:region-commands command #t))
          (list mark unmark flag-deletion toggle-marks))
(tables:set! commands:command-modes refresh (list mode))
(tables:set! commands:command-modes mouse-find-file '())
(tables:set! commands:command-modes jump-to-file #t)
