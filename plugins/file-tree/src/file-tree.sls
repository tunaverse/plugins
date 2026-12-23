#!tuna
(import (ui) (layout-split) (file-operations) (shell-commands) (file-watch) (file-icons) (icons) (projects) (files) (files attributes) (files reading)
        (buffers key-hash) (completion) (ask) (layout) (views) (buffers) (document) (modes) (mode-icons) (commands) (keys) (jobs)
        (saved) (web) (haml) (hooks) (options) (tables))

(define %self (current-owner))

(tables:define-table keymap "Keys in file trees, on every row.")

(tables:define-table file-keymap "Keys and clicks on a file's row, looked up before file-tree:keymap.")

(tables:define-table folder-keymap "Keys and clicks on a folder's row, looked up before file-tree:keymap.")

(tables:define-table root-keymap "Keys and clicks on the row of a top folder, or on the one that stands for an only one, looked up before file-tree:keymap.")

(tables:define-table %drag-keymap)

(hooks:define-hook mode-hook "Called in each file tree when its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Files")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(hooks:define-hook omitted
  "Called with a path and its attributes as a tree with file-tree:omit? true reads a folder; an entry that returns true leaves the path out of the tree, unless its row is marked.")

(hooks:define-hook follow-excluded
  "Called with the path of the file the user turned to; a tree does not reveal a path an entry returns true for.")

(hooks:define-hook after-read
  "Called with a tree, current, and the path of a folder each time the tree has read the folder, before it shows the folder's rows.")

(hooks:define-hook decorators
  "Called with the path of a row and whether it is a folder, at each draw; an entry returns a file-tree:decoration or #f, and must not pause.")

(define-enumeration sorting (name time size extension) %sortings)

(define (%folder? v)
  (or (and (string? v) (not (string=? v "")))
      (and (pair? v) (string? (car v)) (string? (cdr v)) (not (string=? (cdr v) "")))))

(define (%folders? v) (and (list? v) (for-all %folder? v)))

(define (%folder-path folder) (if (pair? folder) (cdr folder) folder))

(define (%folders-with change)
  (lambda (folders) (map (lambda (f) (if (pair? f) (cons (car f) (change (cdr f))) (change f))) folders)))

(saved:define-saved pinned-folders '() %folders?
  (%folders-with files:portable-path) (%folders-with files:expanded-path))

(define (%folds-with change)
  (lambda (trees)
    (map (lambda (tree) (cons (car tree) (map (lambda (f) (cons (change (car f)) (cdr f))) (cdr tree)))) trees)))

;; For each tree's name, a list of pairs of a path and whether it is
;; open: the open folders and the closed roots, those shown last first.
(saved:define-saved %folds '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (tree)
                    (and (pair? tree) (string? (car tree)) (list? (cdr tree))
                         (for-all (lambda (f) (and (pair? f) (string? (car f)) (boolean? (cdr f)))) (cdr tree))))
                  v)))
  (%folds-with files:portable-path) (%folds-with files:expanded-path))

(define (%with-slash folder)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/)) folder (string-append folder "/"))))

(define (%without-slash path)
  (let ([n (string-length path)])
    (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/)) (substring path 0 (fx- n 1)) path)))

(define (%path-table) (make-hashtable key-hash string=?))

;;; Trees

;; roots is the list last given, root-paths the true paths of those shown,
;; new-roots those that have just taken the place of others, and title
;; what the tree is called once it shows their rows. links are the
;; folders read whose true path is another, as below a link, each with
;; it, and told those whose failure has been told of. missed is a file
;; still to be revealed, and asking the task that asks for the roots.
;; keep-in-sight? is true while folders still to be read may push a file
;; revealed out of sight.
(define-record-type %state
  (sealed #t)
  (fields tree name watches links told initial-folds (mutable roots) (mutable root-paths) (mutable new-roots) (mutable title)
          (mutable shown-title) (mutable drop-in-root?) (mutable missed) (mutable reveal) (mutable keep-in-sight?)
          (mutable reads) (mutable reveals) (mutable asking) (mutable roots-failed?) (mutable decorator-failed?))
  (protocol
    (lambda (new)
      (lambda (tree name folds)
        (let ([initial (%path-table)])
          (for-each (lambda (f) (hashtable-set! initial (car f) (cdr f))) folds)
          (new tree name (%path-table) (%path-table) (%path-table) initial '() '() '() name name #f #f #f #f 0 0 #f #f #f))))))

(define %states '())

(define (%state-of b) (find (lambda (s) (eq? (%state-tree s) b)) %states))

(define (%check-string who v)
  (unless (string? v)
    (assertion-violation who "not a string" v)))

(define buffer
  (case-lambda
    [() (buffer "Files")]
    [(name)
     (%check-string 'file-tree:buffer name)
     (cond
       [(find (lambda (s) (string=? (%state-name s) name)) %states) => %state-tree]
       [else (call-as-owner %self (lambda () (%make-tree! name)))])]))

(define (%make-tree! name)
  (let* ([tree (ui:make-tree (if (string=? name "Files") " *Files*" (string-append " *Files: " name "*")) %rows %draw-row path-parent)]
         [saved (assoc name (%folds))] [s (make-%state tree name (if saved (cdr saved) '()))])
    (set! %states (append %states (list s)))
    (modes:set-major-mode mode tree)
    (buffers:with-buffer tree
      (options:set-local! layout:view-title name layout-split:header-actions %header-actions buffers:revert-function refresh
                          ui:tree-level-opens? %leads-on?)
      (hooks:add-local! completion:target-finders %row-target -20))
    (let* ([view (%users-view)] [path (and view (files:path (views:buffer view)))])
      (%ask-roots! s view)
      (when (and path (%follows? s path)) (%state-missed-set! s path)))
    tree))

(define (%forget-killed b)
  (let ([s (%state-of b)])
    (when s
      (set! %states (remq s %states))
      (%cancel-reveal! s)
      (%cancel-asking! s)
      (%unwatch-all! s))))

(define (%check-tree who b)
  (or (%state-of b) (assertion-violation who "not a file tree" b)))

;;; Roots

(define (%users-view) (layout:users-view (lambda (view) (not (%state-of (views:buffer view))))))

;; files:directory gives a buffer that belongs to no folder the home
;; folder, which may be a project the user has not turned to.
(define (%project-of b)
  (let ([folder (exists (lambda (folder-of) (folder-of b)) (hooks:entries files:directory-finders))])
    (and folder (projects:find folder))))

(define (project-root view roots)
  (unless (and (views:view? view) (views:buffer view))
    (assertion-violation 'file-tree:project-root "not a view showing a buffer" view))
  (let* ([b (views:buffer view)] [project (%project-of b)])
    (cond
      [project (list (%without-slash (projects:root project)))]
      [(pair? roots) roots]
      [else (list (%without-slash (files:directory b)))])))

(define (pinned-roots view roots)
  (if (null? (pinned-folders)) (project-root view roots) (pinned-folders)))

(options:define-option roots pinned-roots (lambda (v) (or (procedure? v) (%folders? v)))
  "The top folders of a file tree: a list of paths, each alone or in a pair after a name, or a procedure of the view the user works in and the list shown that returns such a list, and may wait."
  (lambda (v)
    (for-each (lambda (s) (%state-roots-failed?-set! s #f)) %states)
    (%ask-every-tree!)))

(options:define-option follow? #t boolean?
  "Whether a file tree reveals the file the user turns to.")

(options:define-option sort (sorting name) (lambda (v) (and (memq v (enum-set->list (enum-set-universe (%sortings)))) #t))
  "How a folder's rows are ordered: name, time, size or extension, given with file-tree:sorting."
  (lambda (v) (%refresh-every-tree!)))

(options:define-option folders-first? #t boolean?
  "When true, folders come before files."
  (lambda (v) (%refresh-every-tree!)))

(options:define-option omit? #t boolean?
  "When true, a file tree leaves out the paths an entry of file-tree:omitted returns true for."
  (lambda (v) (%refresh-every-tree!)))

(define (%refresh-every-tree!) (for-each (lambda (s) (ui:refresh-tree! (%state-tree s))) %states))

(define (%ask-every-tree!)
  (let ([view (%users-view)]) (for-each (lambda (s) (%ask-roots! s view)) %states)))

(define (%answer s choose view)
  (guard (c [(not (or (cancelled? c) (warning-only? c)))
             (unless (%state-roots-failed? s)
               (%state-roots-failed?-set! s #t)
               (call-as-owner %self (lambda () (report c))))
             (%state-roots s)])
    (let ([folders (views:with-view view (choose view (%state-roots s)))])
      (unless (%folders? folders)
        (assertion-violation 'file-tree:roots "the procedure returned what is not a list of folders" folders))
      (%state-roots-failed?-set! s #f)
      folders)))

(define (%cancel-asking! s)
  (when (%state-asking s)
    (cancel-task (%state-asking s) 'superseded)
    (%state-asking-set! s #f)))

;; A procedure may wait, as it does for a project, and this runs at a
;; batch's end too, so it is asked in a task. Only the new roots may hold
;; the file missed, so it is revealed once they are known.
(define (%ask-roots! s view)
  (let ([choice (buffers:with-buffer (%state-tree s) (roots))])
    (%cancel-asking! s)
    (if (procedure? choice)
        (%state-asking-set! s
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (let ([folders (%chosen-roots s choice view)])
                    (when (%state-of (%state-tree s))
                      (%state-asking-set! s #f)
                      (%take-roots! s folders))))))))
        (%take-roots! s choice))))

;; With no view of the user's to ask about, as when a tree is in the only
;; one, the folders pinned are still known.
(define (%chosen-roots s choice view)
  (cond
    [(and view (layout:view-node view) (views:buffer view) (not (%state-of (views:buffer view)))) (%answer s choice view)]
    [(and (eq? choice pinned-roots) (pair? (pinned-folders))) (pinned-folders)]
    [else (%state-roots s)]))

(define (%take-roots! s folders)
  (unless (equal? folders (%state-roots s))
    (%state-roots-set! s folders)
    (unless (views:drawn? (%state-tree s))
      (%name-from-roots! s))
    (ui:refresh-tree! (%state-tree s) #f))
  (%reveal-missed! s))

(commands:define-command (refresh [tree (buffers:current)])
  "Asks for the top folders of TREE again and reads every open folder again."
  (%ask-roots! (%check-tree 'file-tree:refresh tree) (%users-view))
  (ui:refresh-tree! tree))

(define (%only-root s)
  (let ([paths (%state-root-paths s)]) (and (pair? paths) (null? (cdr paths)) (car paths))))

(define (shown-roots tree) (%state-root-paths (%check-tree 'file-tree:shown-roots tree)))

(define (%refresh-rows! s folder)
  (ui:refresh-tree! (%state-tree s) (if (equal? folder (%only-root s)) #f folder)))

(define (%root-name folder path)
  (let ([name (if (pair? folder) (car folder) (path-last path))]) (%one-line (if (string=? name "") path name))))

(define (%title-of s folders paths)
  (if (and (pair? folders) (null? (cdr folders))) (%root-name (car folders) (car paths)) (%state-name s)))

(define (%show-title! s)
  (%state-shown-title-set! s (%state-title s))
  (buffers:with-buffer (%state-tree s)
    (call-as-owner %self (lambda () (options:set-local! layout:view-title (%state-title s))))))

;; A header may name a tree no view draws, and which reads nothing.
(define (%name-from-roots! s)
  (let ([folders (%state-roots s)])
    (%state-title-set! s (%title-of s folders (map (lambda (f) (%without-slash (files:expanded-path (%folder-path f)))) folders)))
    (%show-title! s)))

;; Rows held back until a file is found in them show some draws after they
;; were read, and until then the tree is still the one before.
(define (%show-title-of-rows! s)
  (unless (or (string=? (%state-title s) (%state-shown-title s)) (not (%shows-roots? s)))
    (%show-title! s)))

(define (%shows-roots? s)
  (let ([rows (ui:tree-rows (%state-tree s))] [only (%only-root s)])
    (or (null? rows)
        (let ([key (ui:tree-row-key (car rows))] [value (ui:tree-row-value (car rows))])
          (cond
            [(not value) (not only)]
            [(eq? value 'stand-in) (equal? key only)]
            [else (equal? (path-parent key) only)])))))

;;; Rows

(jobs:define-worker (%resolver paths emit)
  (import (files paths))
  (emit (map true-path paths)))

(jobs:define-worker (%reader request emit)
  (import (files paths) (files reading) (files order))
  (let-values ([(folder sorting folders-first?) (apply values request)])
    (let ([read (read-folder folder)])
      (emit (if (failure? read)
                read
                (cons (true-path folder)
                      (ordered (remp (lambda (e) (member (listed-name e) '("." ".."))) (vector->list (folder-read-entries read)))
                               sorting #f (and folders-first? listed-folder?) numbered-name<?)))))))

(define (%rows row)
  (let ([s (%state-of (buffers:current))])
    (if row (%folder-rows s (ui:tree-row-key row)) (%root-rows s))))

(define (%above? above path)
  (and (not (string=? above path)) (files:renamed-path path above above) #t))

(define (%root-rows s)
  (let* ([folders (%state-roots s)]
         [paths (if (null? folders)
                    '()
                    (jobs:call %resolver (map (lambda (f) (files:expanded-path (%folder-path f))) folders)))]
         [shown (let loop ([folders folders] [paths* paths] [seen '()])
                  (cond
                    [(null? folders) '()]
                    [(or (member (car paths*) seen) (exists (lambda (p) (%above? p (car paths*))) paths))
                     (loop (cdr folders) (cdr paths*) seen)]
                    [else (cons (cons (car paths*) (car folders)) (loop (cdr folders) (cdr paths*) (cons (car paths*) seen)))]))])
    (let ([before (remove (%only-root s) (%state-root-paths s))])
      (unless (null? (%state-root-paths s))
        (%state-new-roots-set! s (remp (lambda (path) (member path before)) (map car shown)))))
    (%state-root-paths-set! s (map car shown))
    (%state-title-set! s (%title-of s (map cdr shown) (map car shown)))
    (if (%only-root s)
        (%only-root-rows s (%only-root s))
        (map (lambda (root)
               (let ([path (car root)] [opened (%state-initial-folds s)])
                 (hashtable-set! opened path (hashtable-ref opened path #t))
                 (%branch s path (%root-name (cdr root) path) root-keymap #f #t)))
             shown))))

;; One row stands for a root with no row to show, so that a command, a
;; click and a drop have a place, and its key is the root's.
(define (%stand-in path text) (list (ui:tree-leaf path text root-keymap 'stand-in)))

;; The root was seen open, so it is when it has a row again.
(define (%only-root-rows s path)
  (%state-new-roots-set! s '())
  (hashtable-set! (%state-initial-folds s) path #t)
  (guard (c [(%unreadable-folder? c)
             (%report-once! s c)
             (%stand-in path (let ([why (%unreadable-folder-why c)]) (string-append (string-upcase (substring why 0 1)) (substring why 1 (string-length why)))))])
    (let ([rows (%folder-rows s path)])
      (if (null? rows) (%stand-in path "No files") rows))))

(define (%root? s path) (and (member path (%state-root-paths s)) #t))

;; A folder open when Tuna last ran, or shown as a root before, is open
;; when its row first appears; after that ui keeps what the user opened
;; and closed.
(define (%branch s path name keymap entry open?)
  ((if (hashtable-ref (%state-initial-folds s) path open?) ui:tree-open-branch ui:tree-branch)
   path (%one-line (if (string=? name "") path name)) keymap entry))

;; As ls -b writes a line break in a name.
(define (%one-line name)
  (if (exists (lambda (c) (char=? c #\newline)) (string->list name))
      (apply string-append (map (lambda (c) (if (char=? c #\newline) "\\n" (string c))) (string->list name)))
      name))

;; Names the folder, so that what the user did not ask for tells of it
;; once.
(define-condition-type &unreadable-folder &condition
  %make-unreadable-folder %unreadable-folder? (path %unreadable-folder-path) (why %unreadable-folder-why))

(define (%failure-condition path f)
  (let* ([irritants (failure-irritants f)]
         [why (cond
                [(i/o-file-does-not-exist-error? (failure-base-condition f values)) "no such folder"]
                [(and (failure-format? f) (pair? irritants) (pair? (cdr irritants)) (string? (cadr irritants)))
                 (string-downcase (cadr irritants))]
                [(failure-format? f) (apply format (failure-message f) irritants)]
                [else (failure-message f)])])
    (condition (failure-base-condition f values) (%make-unreadable-folder path why) (make-who-condition 'file-tree)
               (make-message-condition (format "Cannot read ~a: ~a" (files:abbreviated-path path) why)))))

(define (%report-once! s c)
  (unless (hashtable-contains? (%state-told s) (%unreadable-folder-path c))
    (hashtable-set! (%state-told s) (%unreadable-folder-path c) #t)
    (report c)))

;; ui shows the rows a read returned in a task it starts then, so the read
;; is over only in the task after that one.
(define (%read s request)
  (define (count! n) (%state-reads-set! s (fx+ (%state-reads s) n)))
  (define (end!)
    (spawn-task
      (lambda (restore)
        (spawn-task
          (lambda (restore)
            (count! -1)
            (unless (%reading? s) (%state-keep-in-sight?-set! s #f))
            (when (%state-of (%state-tree s)) (%show-title-of-rows! s))
            (%rest-undrawn! s))))))
  (count! 1)
  (let ([read (guard (c [#t (end!) (raise c)]) (jobs:call %reader request))])
    (end!)
    read))

;; The watch starts before the read, so no change falls between them. One
;; that began while the folder was missing tells of the folder alone.
(define (%folder-rows s path)
  (let ([tree (%state-tree s)])
    (when (hashtable-contains? (%state-told s) path)
      (%unwatch! s path))
    (%watch! s path)
    (let ([read (%read s (list (%with-slash path) (sort) (folders-first?)))])
      (cond
        [(not (%state-of tree)) '()]
        [(not (failure? read))
         (hashtable-delete! (%state-told s) path)
         (if (string=? (car read) path)
             (hashtable-delete! (%state-links s) path)
             (hashtable-set! (%state-links s) path (car read)))
         (%state-decorator-failed?-set! s #f)
         (after-read tree path)
         (map (lambda (e) (%entry-row s path e)) (%shown-entries s path (cdr read)))]
        ;; Its row goes with the rows of the folder above, so a folder
        ;; deleted while it was open is no failure.
        [(and (not (%root? s path)) (i/o-file-does-not-exist-error? (failure-base-condition read values)))
         (%refresh-rows! s (path-parent path))
         '()]
        [else (raise (%failure-condition path read))]))))

(define (%entry-row s folder e)
  (let* ([name (listed-name e)] [path (string-append (%with-slash folder) name)])
    (if (listed-folder? e)
        (%branch s path name folder-keymap e #f)
        (ui:tree-leaf path (%one-line name) file-keymap e))))

(define (%shown-entries s folder entries)
  (let ([omitters (if (omit?) (hooks:entries omitted) '())] [tree (%state-tree s)])
    (if (null? omitters)
        entries
        (let ([marked (%path-table)])
          (for-each
            (lambda (mark) (for-each (lambda (row) (hashtable-set! marked (ui:tree-row-key row) #t)) (ui:tree-marked-rows tree mark)))
            '(#\* #\D))
          (remp (lambda (e)
                  (let ([path (string-append (%with-slash folder) (listed-name e))])
                    (and (not (hashtable-contains? marked path))
                         (exists (lambda (omitter) (omitter path (listed-attributes e))) omitters))))
                entries)))))

(define (default-omitted? path attributes)
  (%check-string 'file-tree:default-omitted? path)
  (let* ([name (path-last path)] [n (string-length name)])
    (or (and (member name '(".git" ".hg" ".svn" ".DS_Store")) #t)
        (and (fx> n 2) (string=? (substring name 0 2) ".#"))
        (and (fx> n 2) (char=? (string-ref name 0) #\#) (char=? (string-ref name (fx- n 1)) #\#)))))

;;; Watching the open folders

(define (%watch! s path)
  (let* ([watches (%state-watches s)] [w (hashtable-ref watches path #f)] [tree (%state-tree s)])
    (unless (and w (file-watch:active? w))
      (%unwatch! s path)
      (hashtable-set! watches path
        (call-as-owner %self
          (lambda ()
            (file-watch:watch! path
              (lambda (entry kind) (when (%state-of tree) (%refresh-rows! s path))))))))))

(define (%unwatch! s path)
  (let ([w (hashtable-ref (%state-watches s) path #f)])
    (when w
      (hashtable-delete! (%state-watches s) path)
      (file-watch:unwatch! w))))

(define (%watched s) (vector->list (hashtable-keys (%state-watches s))))

(define (%unwatch-all! s) (for-each (lambda (path) (%unwatch! s path)) (%watched s)))

;; What changes while no view draws the tree is not heard, so the tree
;; reads its open folders again when one does.
(define (%rest-undrawn! s)
  (unless (or (fx= (hashtable-size (%state-watches s)) 0) (views:drawn? (%state-tree s)))
    (%unwatch-all! s)
    (ui:refresh-tree! (%state-tree s))))

;; A folder read on the way to a file is watched though still closed, as
;; it opens with the rows it had then.
(define (%unwatch-closed! s open?)
  (when (fx= (%state-reveals s) 0)
    (for-each (lambda (path) (unless (open? path) (%unwatch! s path))) (%watched s))))

(define (%follow-rows tree)
  (let ([s (%state-of tree)])
    (when s
      (let ([open (%path-table)] [paths (map ui:tree-row-key (ui:tree-expanded-rows tree))] [only (%only-root s)])
        (for-each (lambda (path) (hashtable-set! open path #t)) (if only (cons only paths) paths))
        (%show-title-of-rows! s)
        (%save-folds! s paths (lambda (path) (hashtable-contains? open path)))
        (%unwatch-closed! s (lambda (path) (hashtable-contains? open path)))
        (%open-new-roots! s (lambda (path) (hashtable-contains? open path)))
        (when (%state-keep-in-sight? s)
          (for-each (lambda (view) (views:set-point! view (views:point view))) (%views-of tree)))))))

;; A root that was closed as a folder further down would stay closed,
;; though it was made the root to see what is in it.
(define (%open-new-roots! s open?)
  (let ([new (%state-new-roots s)] [tree (%state-tree s)])
    (unless (null? new)
      (let ([shown (filter (lambda (path) (member path new)) (map ui:tree-row-key (ui:tree-rows tree)))])
        (unless (null? shown)
          (%state-new-roots-set! s '())
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (for-each
                    (lambda (path) (when (%root? s path) (ui:expand-tree-row! tree path)))
                    (remp open? shown)))))))))))

;; A folder is watched from its first read on.
(define (%reading? s)
  (or (fx> (%state-reads s) 0)
      (and (buffers:live? (%state-tree s))
           (exists (lambda (row) (not (hashtable-contains? (%state-watches s) (ui:tree-row-key row))))
                   (ui:tree-expanded-rows (%state-tree s))))))

(define %most-hidden-folds 1000)

;; A saved folder is closed only when its own row shows it so: the folder
;; above it may be open and its rows still be read.
(define (%save-folds! s open-paths open?)
  (let* ([saved (assoc (%state-name s) (%folds))] [before (if saved (cdr saved) '())] [roots (%state-root-paths s)]
         [others (remp (lambda (f) (or (open? (car f)) (member (car f) roots))) before)] [shown (%path-table)]
         [out-of-sight
          (begin
            (when (exists (lambda (f) (open? (path-parent (car f)))) others)
              (for-each (lambda (row) (hashtable-set! shown (ui:tree-row-key row) #t)) (ui:tree-rows (%state-tree s))))
            (remp (lambda (f) (hashtable-contains? shown (car f))) others))]
         [now (append (map (lambda (path) (cons path #f)) (remp open? roots))
                      (map (lambda (path) (cons path #t)) (remp (lambda (path) (member path roots)) open-paths))
                      (if (fx> (length out-of-sight) %most-hidden-folds) (list-head out-of-sight %most-hidden-folds) out-of-sight))])
    (unless (equal? now before)
      (saved:set! %folds (cons (cons (%state-name s) now) (remp (lambda (t) (string=? (car t) (%state-name s))) (%folds)))))))

;;; Following the user and the files

(define %turned-to #f)

(define (%follow-user!)
  (let ([view (and (pair? %states) (%users-view))])
    (when (and view (eq? view (layout:selected-view)))
      (let* ([b (views:buffer view)] [path (files:path b)] [now (list view b path)])
        (unless (equal? now %turned-to)
          (set! %turned-to now)
          (for-each
            (lambda (s)
              (%ask-roots! s view)
              (when (and path (%follows? s path))
                (%state-missed-set! s path)
                (%reveal-missed! s)))
            %states))))))

(define (%follows? s path)
  (and (buffers:with-buffer (%state-tree s) (follow?))
       (not (exists (lambda (excluded?) (excluded? path)) (hooks:entries follow-excluded)))))

(define (default-follow-excluded? path)
  (%check-string 'file-tree:default-follow-excluded? path)
  (let loop ([folder (path-parent path)])
    (cond
      [(member (path-last folder) '("node_modules" "bower_components")) #t]
      [(string=? folder (path-parent folder)) #f]
      [else (loop (path-parent folder))])))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)]) (call-as-owner %self %follow-user!))
  (ended))

(define (%views-of tree) (filter (lambda (v) (eq? (views:buffer v) tree)) (layout:views)))

(define (%cancel-reveal! s)
  (when (%state-reveal s)
    (cancel-task (%state-reveal s) 'superseded)
    (%state-reveal-set! s #f)))

(define (%reveal-missed! s)
  (let ([path (%state-missed s)] [tree (%state-tree s)])
    (when (and path (views:drawn? tree) (not (%state-asking s)))
      (%state-missed-set! s #f)
      (%cancel-reveal! s)
      (%state-reveal-set! s
        (call-as-owner %self
          (lambda ()
            (spawn-task
              (lambda (restore)
                (for-each (lambda (view) (%reveal-unasked! s view path)) (%views-of tree))
                (%state-keep-in-sight?-set! s (%reading? s))))))))))

;; A file under a folder a link leads to is in the tree under the link.
(define (%keys-of s path)
  (let-values ([(keys folders) (hashtable-entries (%state-links s))])
    (fold-right
      (lambda (key folder names) (let ([name (files:renamed-path path folder key)]) (if name (cons name names) names)))
      '() (vector->list keys) (vector->list folders))))

;; ui knows a file by the top row above it, and one made in the root since
;; its rows were read is in none.
(define (%reveal-row! s view path)
  (or (ui:reveal-tree-row! view path)
      (let ([only (%only-root s)])
        (and only (%above? only path)
             (not (exists (lambda (row) (let ([key (ui:tree-row-key row)]) (or (string=? key path) (%above? key path)))) (ui:tree-rows (%state-tree s))))
             (begin
               (%refresh-rows! s only)
               (ui:reveal-tree-row! view path))))))

(define (%reveal! s view path)
  (define (count! n) (%state-reveals-set! s (fx+ (%state-reveals s) n)))
  (define (end!)
    (count! -1)
    (when (%state-of (%state-tree s))
      (let ([open (cons (%only-root s) (map ui:tree-row-key (ui:tree-expanded-rows (%state-tree s))))])
        (%unwatch-closed! s (lambda (path) (member path open))))))
  (count! 1)
  (let ([found? (guard (c [#t (end!) (raise c)])
                  (or (%reveal-row! s view path)
                      (exists (lambda (key) (%reveal-row! s view key)) (%keys-of s path))))])
    (end!)
    found?))

(define (%reveal-unasked! s view path)
  (guard (c [(%unreadable-folder? c) (%report-once! s c)])
    (%reveal! s view path)))

;; Point stays where a command in the tree leaves it.
(define (%before-command command)
  (let* ([b (buffers:current)] [s (and b (%state-of b))])
    (when s
      (when (and (eq? command keys:keyboard-quit) (%pending-cut?))
        (set! %pending #f))
      (%state-keep-in-sight?-set! s #f)
      (%cancel-reveal! s))))

(define (%follow-drawing view b)
  (let ([s (%state-of b)])
    (when s
      (%rest-undrawn! s)
      (%reveal-missed! s))))

(define (%refresh-folder! s folder)
  (for-each (lambda (key) (%refresh-rows! s key)) (cons folder (%keys-of s folder))))

(define (%rename-in table new-key)
  (let-values ([(keys values) (hashtable-entries table)])
    (let ([renamed (filter car (map (lambda (key value) (cons* (new-key key) key value)) (vector->list keys) (vector->list values)))])
      (for-each (lambda (r) (hashtable-delete! table (cadr r))) renamed)
      (for-each (lambda (r) (hashtable-set! table (car r) (cddr r))) renamed))))

(define (%follow-rename from to)
  (%rename-pending! from to)
  (for-each
    (lambda (s)
      (when (or (exists (lambda (root) (%above? root from)) (%state-root-paths s)) (pair? (%keys-of s from)))
        (let-values ([(links folders) (hashtable-entries (%state-links s))])
          (define (through-link key)
            (exists (lambda (link folder)
                      (let* ([path (files:renamed-path key link folder)] [new (and path (files:renamed-path path from to))])
                        (and new (files:renamed-path new folder link))))
                    (vector->list links) (vector->list folders)))
          (define (new-key key) (or (files:renamed-path key from to) (through-link key)))
          (let ([moved (filter values
                         (map (lambda (path) (let ([new (new-key path)]) (when new (%unwatch! s path)) new)) (%watched s)))])
            (%rename-in (%state-initial-folds s) new-key)
            (%rename-in (%state-links s) new-key)
            (for-each (lambda (path) (%watch! s path)) moved)
            (ui:rekey-tree! (%state-tree s) new-key)))
        (%refresh-folder! s (path-parent from))
        (%refresh-folder! s (path-parent to))))
    %states))

(define (%follow-operation operation pairs)
  (let ([folders (fold-left (lambda (folders path) (let ([f (path-parent path)]) (if (member f folders) folders (cons f folders))))
                            '() (filter values (append (map car pairs) (map cdr pairs))))]
        [last (car (last-pair pairs))] [view (views:current)])
    (for-each (lambda (s) (for-each (lambda (folder) (%refresh-folder! s folder)) folders)) %states)
    (let ([s (and view (views:buffer view) (%state-of (views:buffer view)))]
          [landed (and (or (car last) (eq? operation (file-operations:operation make))) (cdr last))])
      (when (and s landed) (%reveal! s view landed)))))

;;; Drawing

(define-record-type %decoration (sealed #t) (fields face letter title))

(define (decoration face letter title)
  (unless (or (not face) (symbol? face))
    (assertion-violation 'file-tree:decoration "neither a face nor #f" face))
  (for-each
    (lambda (v)
      (unless (or (not v) (string? v))
        (assertion-violation 'file-tree:decoration "neither a string nor #f" v)))
    (list letter title))
  (make-%decoration face letter title))

(define (%decorations s path folder?)
  (fold-right
    (lambda (decorator decorations)
      (let ([d (guard (c [(not (or (cancelled? c) (warning-only? c)))
                          (unless (%state-decorator-failed? s)
                            (%state-decorator-failed?-set! s #t)
                            (report c))
                          #f])
                 (let ([d (decorator path folder?)])
                   (unless (or (not d) (%decoration? d))
                     (assertion-violation 'file-tree:decorators "an entry returned neither a decoration nor #f" d))
                   d))])
        (if d (cons d decorations) decorations)))
    '() (hooks:entries decorators)))

(define (%title path entry decorations)
  (let ([target (and entry (file-attributes-target (listed-attributes entry)))])
    (fold-left (lambda (title more) (string-append title " • " more))
               (string-append (files:abbreviated-path path) (if target (string-append " → " target) ""))
               (filter values (map %decoration-title decorations)))))

(define (%face entry decorations)
  (cond
    [(find %decoration-face decorations) => (lambda (d) (symbol->string (%decoration-face d)))]
    [(and entry (listed-broken? entry)) "file-tree.broken-link"]
    [else #f]))

;; A link that leads back to a folder above it would open the same folders
;; again inside themselves.
(define (%leads-on? row)
  (let ([entry (ui:tree-row-value row)] [s (%state-of (buffers:current))])
    (or (not (and entry (eq? (file-attributes-type (listed-attributes entry)) (file-type link))))
        (let* ([path (ui:tree-row-key row)] [target (car (jobs:call %resolver (list path)))])
          (let loop ([above (path-parent path)])
            (let ([shown (%resolved-folder s above)])
              (cond
                [(or (string=? shown target) (%above? target shown)) #f]
                [(or (%root? s above) (string=? above (path-parent above))) #t]
                [else (loop (path-parent above))])))))))

(define (%entry row) (let ([value (ui:tree-row-value row)]) (and (not (eq? value 'stand-in)) value)))

(define (%folder-row? row) (let ([entry (%entry row)]) (or (not entry) (listed-folder? entry))))

;; The view that holds a row of this class is marked, since a root with no
;; row has none to mark.
(define (%drop-class s) (if (%state-drop-in-root? s) " file-tree-drop-in-root" ""))

(define (%draw-row row view label open?)
  (let ([s (%state-of (views:buffer view))])
    (if (eq? (ui:tree-row-value row) 'stand-in)
        (list (haml (:div.file-tree-stand-in ([class (%drop-class s)] [title (files:abbreviated-path (ui:tree-row-key row))]) label)))
        (%draw-file-row s row label open?))))

(define (%draw-file-row s row label open?)
  (let* ([path (ui:tree-row-key row)] [entry (ui:tree-row-value row)] [folder? (%folder-row? row)]
         [icon (if folder? (file-icons:for-folder path open?) (file-icons:for-file path))]
         [decorations (%decorations s path folder?)] [cut (string-append (if (%cut? s path) " file-tree-cut" "") (%drop-class s))])
    (cons*
      (haml (:span ([class "file-tree-icon" cut] [aria-hidden "true"])
              (if icon (icons:file-icon icon) (icons:icon (if folder? 'folder 'file)))))
      (haml (:div ([class (if entry "file-tree-name" "file-tree-name file-tree-root") cut]
                   [title (%title path entry decorations)]
                   [data-face (%face entry decorations)])
              label))
      (map (lambda (d)
             (haml (:span.file-tree-letter ([data-face (and (%decoration-face d) (symbol->string (%decoration-face d)))])
                     (%decoration-letter d))))
           (filter %decoration-letter decorations)))))

;;; What the commands act on

(define (%chosen-path) (ui:tree-row-key (ui:chosen-tree-row)))

(define (%operable-rows rows)
  (let ([rows (filter %entry rows)])
    (when (null? rows)
      (error 'file-tree "Cannot operate on a root folder"))
    rows))

(define (%path-set paths)
  (let ([set (%path-table)])
    (for-each (lambda (path) (hashtable-set! set path #t)) paths)
    set))

(define (%folder-above-in? set path)
  (let up ([folder (path-parent path)])
    (or (hashtable-contains? set folder)
        (let ([above (path-parent folder)]) (and (not (string=? above folder)) (up above))))))

(define (%outermost paths)
  (let ([chosen (%path-set paths)]) (remp (lambda (path) (%folder-above-in? chosen path)) paths)))

(define (%row-paths rows) (%outermost (map ui:tree-row-key rows)))

(define (%operation-paths view prefix) (%row-paths (%operable-rows (ui:tree-operation-rows view prefix))))

(define (%view-of tree)
  (let ([view (views:current)])
    (if (and view (eq? (views:buffer view) tree)) view (find values (views:showing tree)))))

(define (%row-folder row)
  (if (%folder-row? row) (ui:tree-row-key row) (path-parent (ui:tree-row-key row))))

(define (%folder-at tree)
  (let ([s (%state-of tree)])
    (and s
         (let* ([view (%view-of tree)] [row (and view (ui:tree-row-at view))] [tops (%state-root-paths s)])
           (cond
             [row (%with-slash (%row-folder row))]
             [(pair? tops) (%with-slash (car tops))]
             [else #f])))))

(define (%node-at doc p) (let ([at (document:token doc p)]) (if (document:node? at) at (document:enclosing doc p))))

(define (%row-target view)
  (let ([row (ui:tree-row-at view)])
    (and row (not (eq? (ui:tree-row-value row) 'stand-in))
         (let ([node (%node-at (buffers:document (views:buffer view)) (views:point view))] [path (ui:tree-row-key row)])
           (completion:make-target completion:file-category path (files:abbreviated-path path)
                                   (document:node-start node) (document:node-end node))))))

;;; Commands

(define (%select-tree! tree)
  (let ([view (layout:display-buffer tree)])
    (layout:select! view)
    view))

(commands:define-command (show)
  "Shows the file tree and selects it."
  (%select-tree! (buffer)))

(define (%users-file)
  (let* ([view (%users-view)] [path (and view (files:path (views:buffer view)))])
    (or path (error 'file-tree:reveal-file "The current buffer visits no file"))))

(commands:define-command (reveal-file [path (%users-file)])
  "Shows the file tree and selects it, with point on PATH, by default the current file."
  (%check-string 'file-tree:reveal-file path)
  (let* ([tree (buffer)] [s (%state-of tree)] [view (%select-tree! tree)])
    (%state-missed-set! s #f)
    (%cancel-reveal! s)
    (unless (%reveal! s view path)
      (error 'file-tree:reveal-file (format "~a is not in the file tree" (files:abbreviated-path path))))))

;; A switch from a float, whose view is locked, may split a view rather
;; than show the file in the one beneath.
(commands:define-command (find-file [path (%chosen-path)])
  "Opens PATH, by default the row's at point or clicked, in the selected view, or from a sidebar in the user's window; a folder shows its listing."
  (%check-string 'file-tree:find-file path)
  (let ([b (files:visit path)])
    (if (layout:popup-node (layout:selected-view))
        (layout:select! (layout:display-buffer b layout:use-other-view))
        (layout:switch-to-buffer b))))

(commands:define-command (find-file-other-view [path (%chosen-path)])
  "Opens PATH, by default the row's at point or clicked, in another view and selects that view."
  (%check-string 'file-tree:find-file-other-view path)
  (layout:select! (layout:display-buffer (files:visit path))))

(commands:define-command (display-file [path (%chosen-path)])
  "Shows PATH, by default the row's at point or clicked, in another view, leaving the tree selected."
  (%check-string 'file-tree:display-file path)
  (layout:display-buffer (files:visit path) layout:use-other-view))

(define (%check-pinning who)
  (let* ([b (buffers:current)] [s (and b (%state-of b))])
    (unless (eq? (if s (roots) (options:setting roots)) pinned-roots)
      (error who "This tree does not show the pinned folders: file-tree:roots gives its folders"))))

(define (%true-folder path)
  (car (jobs:call %resolver (list (files:expanded-path path (files:directory))))))

(define (%read-pin)
  (%check-pinning 'file-tree:pin-folder)
  (let ([folder (ask:file-name "Pin folder: " (files:directory))])
    (values folder (and (commands:prefix-argument) (ask:line "Name: " (path-last (%without-slash folder)))))))

(commands:define-command (pin-folder [(folder name) (%read-pin)])
  "Adds FOLDER to the folders pinned in the file tree, shown under NAME, a string, or with #f under its own name; C-u asks for the name."
  (%check-string 'file-tree:pin-folder folder)
  (unless (or (not name) (string? name))
    (assertion-violation 'file-tree:pin-folder "neither a string nor #f" name))
  (%check-pinning 'file-tree:pin-folder)
  (let ([path (%true-folder folder)] [pinned (map (lambda (f) (%true-folder (%folder-path f))) (pinned-folders))])
    (define (refuse message . paths)
      (error 'file-tree:pin-folder (apply format message (map files:abbreviated-path paths))))
    (unless (file-directory? path)
      (refuse "~a is not a folder" path))
    (when (member path pinned)
      (refuse "~a is already pinned" path))
    (cond
      [(find (lambda (above) (%above? above path)) pinned)
       => (lambda (above) (refuse "~a is under ~a, which is pinned" path above))])
    (saved:set! pinned-folders (append (pinned-folders) (list (if (and name (not (string=? name ""))) (cons name path) path))))
    (%ask-every-tree!)))

(define (%root-at-point)
  (let ([path (%chosen-path)])
    (or (find (lambda (root) (or (string=? root path) (%above? root path))) (shown-roots (buffers:current))) path)))

(commands:define-command (unpin-folder [folder (%root-at-point)])
  "Takes FOLDER, by default the top folder the row at point is in, out of the folders pinned in the file tree."
  (%check-string 'file-tree:unpin-folder folder)
  (%check-pinning 'file-tree:unpin-folder)
  (let* ([path (%true-folder folder)] [kept (remp (lambda (f) (string=? (%true-folder (%folder-path f)) path)) (pinned-folders))])
    (when (fx= (length kept) (length (pinned-folders)))
      (error 'file-tree:unpin-folder (format "~a is not pinned" (files:abbreviated-path path))))
    (saved:set! pinned-folders kept)
    (%ask-every-tree!)))

;;; Moving and copying by key and by mouse

;; The paths C-w or M-w took, with the links above them resolved, as
;; files:after-rename names files.
(define-record-type %pending-files
  (sealed #t)
  (fields cut? (mutable paths) set)
  (protocol (lambda (new) (lambda (cut? paths) (new cut? paths (%path-set paths))))))

(define %pending #f)

(define (%pending-cut?) (and %pending (%pending-files-cut? %pending)))

(define (%resolved s path)
  (let ([folder (hashtable-ref (%state-links s) (path-parent path) #f)])
    (if folder (string-append (%with-slash folder) (path-last path)) path)))

(define (%resolved-folder s folder)
  (hashtable-ref (%state-links s) folder (%resolved s folder)))

(define (%cut? s path)
  (and (%pending-cut?)
       (let ([path (%resolved s path)] [set (%pending-files-set %pending)])
         (or (hashtable-contains? set path) (%folder-above-in? set path)))))

(define (%rename-pending! from to)
  (when %pending
    (let* ([set (%pending-files-set %pending)]
           [moves (map (lambda (path) (cons path (files:renamed-path path from to))) (%pending-files-paths %pending))]
           [moved (filter cdr moves)])
      (unless (null? moved)
        (for-each (lambda (m) (hashtable-delete! set (car m))) moved)
        (for-each (lambda (m) (hashtable-set! set (cdr m) #t)) moved)
        (%pending-files-paths-set! %pending (map (lambda (m) (or (cdr m) (car m))) moves))))))

(define (%files-text paths)
  (if (null? (cdr paths)) (path-last (car paths)) (format "~a files" (length paths))))

(define (%check-paths who paths)
  (unless (and (list? paths) (pair? paths) (for-all string? paths))
    (assertion-violation who "not a list of paths" paths)))

(define (%take! who cut? paths)
  (%check-paths who paths)
  (let ([s (%check-tree who (buffers:current))])
    (set! %pending (make-%pending-files cut? (map (lambda (path) (%resolved s path)) paths)))
    (ask:message (format "Paste to ~a ~a" (if cut? "move" "copy") (%files-text paths)))))

(commands:define-command (cut-files [paths (file-operations:chosen-paths)])
  "Takes PATHS, by default the marked files or the one at point, for file-tree:paste-files to move; their rows are faded until then, or until C-g."
  (%take! 'file-tree:cut-files #t paths))

(commands:define-command (copy-files [paths (file-operations:chosen-paths)])
  "Takes PATHS, by default the marked files or the one at point, for file-tree:paste-files to copy."
  (%take! 'file-tree:copy-files #f paths))

;; The disk lets a link go into the folder it leads to, where its row would
;; be inside itself, so the rows above FOLDER's are looked at too.
(define (%holds? s path folder)
  (let ([to (%resolved-folder s folder)])
    (or (string=? path to) (%above? path to)
        (let up ([folder folder])
          (or (string=? path (%resolved s folder))
              (let ([above (path-parent folder)]) (and (not (string=? above folder)) (up above))))))))

(define (%in? folder) (lambda (path) (string=? (path-parent path) folder)))

;; A quit part way leaves some files moved, and the next paste would move
;; those again were they still cut.
(define (%paste-cut! pending paths folder)
  (define (keep-moved!)
    (let ([moved (let ([before (%path-set paths)])
                   (remp (lambda (path) (hashtable-contains? before path)) (%pending-files-paths pending)))])
      (when (and (eq? %pending pending) (pair? moved))
        (set! %pending (make-%pending-files #f moved)))))
  (let ([elsewhere (remp (%in? folder) paths)])
    (unless (null? elsewhere)
      (guard (c [(not (warning-only? c)) (keep-moved!) (raise c)])
        (file-operations:rename elsewhere folder))
      (keep-moved!))))

(define (%paste-copies! paths folder)
  (let-values ([(here elsewhere) (partition (%in? folder) paths)])
    (unless (null? elsewhere)
      (file-operations:copy elsewhere folder))
    (for-each
      (lambda (path)
        (let ([name (path-last path)])
          (file-operations:copy (list path) (ask:new-file-name (format "Copy ~a to: " name) (%with-slash folder) name))))
      here)))

(commands:define-command (paste-files [folder (files:directory)])
  "Moves the files file-tree:cut-files took into FOLDER, by default the one at point or holding the file at point, or copies those of file-tree:copy-files or of an earlier paste; asks for a name for a copy beside its original."
  (%check-string 'file-tree:paste-files folder)
  (let* ([s (%check-tree 'file-tree:paste-files (buffers:current))] [shown (%without-slash folder)]
         [folder (%resolved-folder s shown)] [pending %pending])
    (unless pending
      (error 'file-tree:paste-files "No files have been cut or copied"))
    (let ([paths (%pending-files-paths pending)])
      (cond
        [(find (lambda (path) (%holds? s path shown)) paths)
         => (lambda (path) (error 'file-tree:paste-files (format "Cannot paste ~a into itself" (path-last path))))])
      (if (%pending-files-cut? pending)
          (%paste-cut! pending paths folder)
          (%paste-copies! paths folder)))))

(options:define-option confirm-drags? #t boolean?
  "Whether a drag asks before it moves or copies files.")

(define-record-type %drag (sealed #t) (fields view tree paths end))

(define %drags (make-eq-hashtable))

(define (%current-drag) (eq-hashtable-ref %drags (web:current-client) #f))

(define (%check-event who event)
  (unless (keys:event? event)
    (assertion-violation who "not an event" event)))

(define (%draggable-paths tree row)
  (let ([marked (ui:tree-marked-rows tree #\*)])
    (map (lambda (path) (%resolved (%state-of tree) path))
         (%row-paths (filter %entry (if (memq row marked) marked (list row)))))))

(define (%start-drag! view row)
  (let ([client (web:current-client)] [tree (views:buffer view)])
    (when client
      (let* ([paths (%draggable-paths tree row)]
             [end (keys:push-keymap! client %drag-keymap
                    (lambda (found command) (memq command (list %drag-over mouse-move mouse-copy)))
                    (lambda ()
                      (eq-hashtable-delete! %drags client)
                      (let ([s (%state-of tree)]) (when s (%mark-drop! s #f)))))])
        (eq-hashtable-set! %drags client (make-%drag view tree paths end))))))

(commands:define-command (mouse-press [event (keys:command-event)])
  "Selects the tree pressed in, unless it is locked, and puts point on the row pressed, which file-tree:mouse-move and file-tree:mouse-copy can then drop; shift-translated, extends the region to the row."
  (%check-event 'file-tree:mouse-press event)
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [p (views:posn-point posn)] [row (and view p (ui:tree-row-at view p))])
    (when row
      (let ([node (layout:view-node view)] [mark (and (keys:shift-translated?) (or (views:mark view) (views:point view)))])
        (when (and node (not (layout:locked? node)))
          (layout:select! view))
        (views:set-point! view p)
        (views:set-mark! view mark)
        (unless mark (%start-drag! view row))))))

;; Below the last row the position is still in it, but no row's keys are
;; there.
(define (%row-under posn)
  (let ([view (views:posn-view posn)] [p (views:posn-point posn)])
    (and view p (memq ui:tree-row-keys (keys:active-keymaps (web:current-client) posn))
         (ui:tree-row-at view p))))

(define (%below-rows? posn tree)
  (let ([p (views:posn-point posn)] [rows (ui:tree-rows tree)])
    (and p (pair? rows) (eq? (ui:tree-row-at (views:posn-view posn) p) (car (last-pair rows))))))

(define (%mark-drop! s folder)
  (let ([in-root? (and folder (equal? folder (%only-root s)))])
    (%state-drop-in-root?-set! s in-root?)
    (ui:set-tree-drop-row! (%state-tree s) (if in-root? #f folder))))

(define (%drop-at drag posn)
  (let* ([view (%drag-view drag)] [tree (%drag-tree drag)] [s (%state-of tree)] [paths (%drag-paths drag)]
         [folder (and (eq? (views:posn-view posn) view) (eq? (views:buffer view) tree)
                      (cond
                        [(%row-under posn) => %row-folder]
                        [(%below-rows? posn tree) (%only-root s)]
                        [else #f]))]
         [paths (if (or (not folder) (exists (lambda (path) (%holds? s path folder)) paths))
                    '()
                    (remp (%in? (%resolved-folder s folder)) paths))])
    (values paths (and (pair? paths) folder))))

(commands:define-command (%drag-over [event (keys:command-event)])
  "Marks the folder that would take the files dragged, were they dropped where the pointer is."
  (let ([drag (%current-drag)])
    (when drag
      (let-values ([(paths folder) (%drop-at drag (keys:event-end event))])
        (%mark-drop! (%state-of (%drag-tree drag)) folder)))))

;; The button is still to come up after a C-g has ended the drag, so there
;; may be none here.
(define (%drop! who event verb operate!)
  (%check-event who event)
  (let ([drag (%current-drag)])
    (when drag
      (let-values ([(paths folder) (%drop-at drag (keys:event-end event))])
        ((%drag-end drag))
        (when (and folder
                   (or (not (buffers:with-buffer (%drag-tree drag) (confirm-drags?)))
                       (ask:y-or-n? (format "~a ~a to ~a? " verb (%files-text paths) (%with-slash (files:abbreviated-path folder))))))
          (operate! paths folder))))))

(commands:define-command (mouse-move [event (keys:command-event)])
  "Moves the file dragged, or the marked files when it is marked, into the folder it is dropped on, or the one holding the file it is dropped on, or below the rows into an only top folder, asking first when file-tree:confirm-drags? is true."
  (%drop! 'file-tree:mouse-move event "Move" file-operations:rename))

(commands:define-command (mouse-copy [event (keys:command-event)])
  "Copies the file dragged, or the marked files, as file-tree:mouse-move moves them."
  (%drop! 'file-tree:mouse-copy event "Copy" file-operations:copy))

(define (%read-sorting)
  (if (pair? (commands:prefix-argument))
      (string->symbol (ask:line "Sort by (name, time, size or extension): "))
      (if (eq? (sort) (sorting name)) (sorting time) (sorting name))))

(commands:define-command (sort-by [order (%read-sorting)] [tree (buffers:current)])
  "Sets file-tree:sort to ORDER in TREE: by default time, or name when it is not name now; C-u asks."
  (%check-tree 'file-tree:sort-by tree)
  (buffers:with-buffer tree (options:set-local! sort order)))

(commands:define-command (toggle-omit [tree (buffers:current)])
  "Shows the files file-tree:omitted names in TREE, or leaves them out again."
  (%check-tree 'file-tree:toggle-omit tree)
  (buffers:with-buffer tree (options:set-local! omit? (not (omit?)))))

(commands:define-command (flag-deletion [n (commands:prefix-number)])
  "Flags the row at point with D and moves to the next, N times, or every row in the region; file-tree:delete-flagged deletes them."
  (%check-tree 'file-tree:flag-deletion (buffers:current))
  (ui:mark-tree-rows! n #\D %operable-rows))

(commands:define-command (delete-flagged [tree (buffers:current)])
  "Deletes the files and folders of TREE flagged D."
  (%check-tree 'file-tree:delete-flagged tree)
  (let ([rows (ui:tree-marked-rows tree #\D)])
    (if (null? rows)
        (ask:message "(No deletions requested)")
        (file-operations:delete (%row-paths rows) #\D))))

(define (%rows-to-change tree rows mark)
  (let ([marked (%path-table)])
    (for-each (lambda (row) (hashtable-set! marked (ui:tree-row-key row) #t))
              (if mark (ui:tree-marked-rows tree mark) (append (ui:tree-marked-rows tree #\*) (ui:tree-marked-rows tree #\D))))
    (filter (lambda (row) (eq? (hashtable-contains? marked (ui:tree-row-key row)) (not mark))) rows)))

(define (%mark-telling! tree rows mark kind)
  (let* ([mark (if (commands:prefix-argument) #f mark)] [rows (%rows-to-change tree rows mark)])
    (for-each (lambda (row) (ui:set-tree-mark! tree (ui:tree-row-key row) mark)) rows)
    (file-operations:tell-marked (length rows) kind mark)))

(define (%mark-kind! who tree kind of-kind?)
  (%check-tree who tree)
  (%mark-telling! tree
    (filter (lambda (row) (let ([entry (%entry row)]) (and entry (of-kind? (listed-attributes entry))))) (ui:tree-rows tree))
    #\* kind))

(define (%of-type? type) (lambda (a) (eq? (file-attributes-type a) type)))

(commands:define-command (mark-folders [tree (buffers:current)])
  "Marks every folder TREE shows with *, its top folders left out; with a prefix argument, unmarks them."
  (%mark-kind! 'file-tree:mark-folders tree "folder" (%of-type? (file-type folder))))

(commands:define-command (mark-links [tree (buffers:current)])
  "Marks every symbolic link TREE shows with *; with a prefix argument, unmarks them."
  (%mark-kind! 'file-tree:mark-links tree "symbolic link" (%of-type? (file-type link))))

(commands:define-command (mark-executables [tree (buffers:current)])
  "Marks every file TREE shows that some user may execute with *; with a prefix argument, unmarks them."
  (%mark-kind! 'file-tree:mark-executables tree "executable file"
    (lambda (a) (and ((%of-type? (file-type file)) a) (not (fx= 0 (fxand (file-attributes-mode a) #o111)))))))

(define (%matching-rows pattern rows)
  (let ([rows (filter %entry rows)] [matching (%path-table)])
    (for-each (lambda (path) (hashtable-set! matching path #t))
              (file-operations:matching-paths pattern (map ui:tree-row-key rows)))
    (filter (lambda (row) (hashtable-contains? matching (ui:tree-row-key row))) rows)))

(define (%mark-matching! who tree pattern mark)
  (%check-tree who tree)
  (let ([view (views:current)])
    (if (and view (eq? (views:buffer view) tree) (pair? (views:region-bounds view)))
        (let ([mark (if (commands:prefix-argument) #f mark)] [n 0])
          (ui:mark-tree-rows! 1 mark
            (lambda (rows) (let ([matching (%rows-to-change tree (%matching-rows pattern rows) mark)]) (set! n (length matching)) matching)))
          (file-operations:tell-marked n "matching file" mark))
        (%mark-telling! tree (%matching-rows pattern (ui:tree-rows tree)) mark "matching file"))))

(commands:define-command (mark-matching [pattern (file-operations:read-marking-pattern "Mark files (regexp): ")] [tree (buffers:current)])
  "Marks with * each file and folder TREE shows, or the region holds, whose name the regexp PATTERN matches; with a prefix argument, unmarks them."
  (%mark-matching! 'file-tree:mark-matching tree pattern #\*))

(commands:define-command (flag-matching [pattern (file-operations:read-marking-pattern "Flag for deletion (regexp): ")] [tree (buffers:current)])
  "Flags with D each file and folder TREE shows, or the region holds, whose name the regexp PATTERN matches; with a prefix argument, unmarks them."
  (%mark-matching! 'file-tree:flag-matching tree pattern #\D))

;;; The header

(ui:define-action %new-file-action (title "New file") (icon 'new-file "+") (command file-operations:make-file))
(ui:define-action %new-folder-action (title "New folder") (icon 'new-folder "+/") (command file-operations:make-folder))
(ui:define-action %refresh-action (title "Refresh") (icon 'refresh "↻") (command buffers:revert-buffer))
(ui:define-action %collapse-action (title "Collapse all") (icon 'collapse-all "−") (command ui:tree-cycle-all))

(define %actions (list %new-file-action %new-folder-action %refresh-action %collapse-action))

;; A tree in a closed section reads nothing, so its header may name a
;; project while its rows and point are still another's.
(define (%header-actions view) (if (layout-split:collapsed? (layout:view-node view)) '() %actions))

(hooks:add! omitted default-omitted?)
(hooks:add! follow-excluded default-follow-excluded?)
(hooks:add! ui:tree-rows-changed %follow-rows)
(hooks:add! views:drawn-ranges-changed %follow-drawing)
(hooks:add! buffers:killed %forget-killed)
(hooks:add! commands:before-command %before-command)
(hooks:add! files:after-rename %follow-rename)
(hooks:add! files:directory-finders %folder-at)
(hooks:add! file-operations:after-operation %follow-operation)
(tables:set! file-operations:path-finders mode %operation-paths)
(tables:set! mode-icons:icons mode 'folder)
(tables:set! web:stylesheets 'file-tree "file-tree/file-tree.css")
(advice-add! batch-ended %end-batch)
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  `(("f" . ,find-file) ("e" . ,find-file) ("o" . ,find-file-other-view) ("C-o" . ,display-file) ("SPC" . ,display-file)
    ("D" . ,file-operations:delete) ("S-<delete>" . ,file-operations:delete-permanently) ("R" . ,file-operations:rename) ("C" . ,file-operations:copy)
    ("+" . ,file-operations:make-folder) ("c f" . ,file-operations:make-file) ("w" . ,file-operations:copy-names-as-kill)
    ("d" . ,flag-deletion) ("x" . ,delete-flagged) ("s" . ,sort-by) ("C-x M-o" . ,toggle-omit)
    ("!" . ,shell-commands:shell-command-on-files) ("&" . ,shell-commands:async-shell-command-on-files)
    ("S" . ,file-operations:make-symbolic-link)
    ("% m" . ,mark-matching) ("* %" . ,mark-matching) ("% d" . ,flag-matching) ("% R" . ,file-operations:rename-matching)
    ("* /" . ,mark-folders) ("* @" . ,mark-links) ("* *" . ,mark-executables) ("C-c C-p a" . ,pin-folder) ("C-c C-p d" . ,unpin-folder)))
(keys:bind! file-keymap "RET" find-file)
(keys:bind! file-keymap "<mouse-1>" display-file)
(keys:bind! file-keymap "<double-mouse-1>" find-file)
(keys:bind! file-keymap "<mouse-2>" find-file)
(keys:bind! keymap "C-w" cut-files)
(keys:bind! keymap "M-w" copy-files)
(keys:bind! keymap "C-y" paste-files)
(for-each
  (lambda (row-keymap)
    (for-each (lambda (binding) (keys:bind! row-keymap (car binding) (cdr binding)))
      `(("<down-mouse-1>" . ,mouse-press) ("C-<down-mouse-1>" . ,mouse-press) ("M-<down-mouse-1>" . ,mouse-press)
        ("<drag-mouse-1>" . ,mouse-move) ("C-<drag-mouse-1>" . ,mouse-copy) ("M-<drag-mouse-1>" . ,mouse-copy))))
  (list file-keymap folder-keymap root-keymap))
(for-each (lambda (key) (keys:bind! %drag-keymap key %drag-over)) '("<mouse-movement>" "C-<mouse-movement>" "M-<mouse-movement>"))
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list refresh find-file find-file-other-view display-file unpin-folder sort-by toggle-omit flag-deletion delete-flagged mark-folders
        mark-links mark-executables mark-matching flag-matching cut-files copy-files paste-files mouse-press mouse-move mouse-copy))
(tables:set! commands:region-commands flag-deletion #t)
