#!tuna
(import (git) (git-mode) (git-apply) (git-diff) (git-commit) (git-branches) (git-remotes) (git-stash) (git-tags) (git-log) (git-sequence)
        (git-status) (ui) (file-icons) (icons) (files) (file-watch) (layout) (layout-split) (layout-tabs) (views) (buffers) (modes) (commands) (keys)
        (transient) (ask) (editing) (completion) (document) (haml) (web) (hooks) (options) (tables) (git-changes paths) (only (files order) numbered-name<?))

(define %self (current-owner))

(define-enumeration arrangement (list tree) %arrangements)

(define-enumeration sorting (path name status) %sortings)

(define (%one-of names) (lambda (v) (and (memq v (enum-set->list (enum-set-universe names))) #t)))

(options:define-option shown-as (arrangement list) (%one-of (%arrangements))
  "How the panel shows the files of a group, a git-changes:arrangement: list, or tree, a tree of their folders."
  (lambda (v) (%arrange-again!)))

(options:define-option sort (sorting path) (%one-of (%sortings))
  "The order of the panel's files, a git-changes:sorting: path, a folder's own files before those of its folders; name; or status, the word for what happened to the file."
  (lambda (v) (%arrange-again!)))

(options:define-option untracked (git:untracked-listing all) (lambda (v) (or (not v) (and (memq v '(normal all no)) #t)))
  "How the panel lists untracked files, a value of git:untracked-listing; #f follows git's status.showUntrackedFiles."
  (lambda (v) (%read!)))

(options:define-option show-count? #t boolean?
  "Whether the panel's icon in the sidebar shows how many changes there are; git is then asked for them while the panel is closed too."
  (lambda (v) (%count!)))

(tables:define-table keymap "Keys in the source-control panel.")

(tables:define-table file-keymap "Keys on a changed file's row, looked up before git-changes:keymap.")

(tables:define-table group-keymap "Keys on a group's row, looked up before git-changes:keymap.")

(tables:define-table %no-repository-keys)
(tables:define-table %initialize-button-keys)

(hooks:define-hook mode-hook "Called in the source-control panel as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Source Control")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(define-record-type %file
  (sealed #t)
  (fields group repository entry path-bytes original-path-bytes state path parts))

(define-record-type %group (sealed #t) (fields name files))

(define-record-type %changes (sealed #t) (fields repository status sequence files))

(define %panel #f)

(define %current #f)

(define %written? #f)

(define (%live-panel) (and %panel (buffers:live? %panel) %panel))

(define (%repository) (and %current (%changes-repository %current)))

(define (%files) (if %current (%changes-files %current) '()))

(define (%starts? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%repository-there? repository)
  (and (file-directory? (git:repository-root repository)) (file-directory? (git:repository-git-folder repository))))

(define (%set-in-panel! option v)
  (buffers:with-buffer %panel (call-as-owner %self (lambda () (options:set-local! option v)))))

(define (%in-panel option) (buffers:with-buffer %panel (option)))

(define (%shown? b)
  (exists (lambda (view) (let ([node (layout:view-node view)]) (and node (layout:shown? node)))) (views:showing b)))

;;; What git says

(define (%changed-file group repository entry path-bytes original-path-bytes state)
  (let ([path (utf8->string path-bytes)])
    (make-%file group repository entry path-bytes original-path-bytes state path (path-parts path))))

(define (%entry-files repository entry)
  (define (file group change)
    (%changed-file group repository entry (git:entry-path-bytes entry)
           (and (memq change '(renamed copied)) (git:entry-original-path-bytes entry))
           (case change [(unmerged) 'conflict] [(copied) 'added] [else change])))
  (let ([index (git:entry-index entry)] [worktree (git:entry-worktree entry)])
    (if (eq? index 'unmerged)
        (list (file 'merge index))
        (append
          (if (eq? index 'unmodified) '() (list (file 'staged index)))
          (if (eq? worktree 'unmodified) '() (list (file 'changes worktree)))))))

(define (%changed-files repository status)
  (list-sort (lambda (a b) (parts<? (%file-parts a) (%file-parts b)))
    (fold-right (lambda (entry files) (append (%entry-files repository entry) files))
                (map (lambda (path) (%changed-file 'untracked repository #f path #f 'untracked)) (git:status-untracked status))
                (git:status-entries status))))

;; A repository deleted while git reads it is no failure to report.
(define (%changes-in repository)
  (or (and repository
           (guard (c [(and (not (cancelled? c)) (not (%repository-there? repository))) #f])
             (let ([status (git:status repository (%in-panel untracked))])
               (make-%changes repository status (git:sequence-state repository) (%changed-files repository status)))))
      (make-%changes #f #f #f '())))

;;; Reading

(define (%of-users-windows? view)
  (let ([atom (layout:view-node view)])
    (and atom (not (layout:locked? atom)) (not (layout:dedicated? (layout:region-of atom))))))

;; files:directory gives a buffer with no folder of its own the home
;; folder, which may be a repository the user is not looking at.
(define (%current-folder)
  (let* ([view (find (lambda (v) (and (%of-users-windows? v) (views:buffer v) (not (eq? (views:buffer v) %panel)))) (layout:selection-order))]
         [b (and view (views:buffer view))])
    (and b (exists (lambda (folder-of) (folder-of b)) (hooks:entries files:directory-finders)))))

(define %followed-folder #f)

(define %stale? #t)

;; A read asked for while one runs is one read after it, and next holds
;; the tasks that wait for that one, #f while none is asked for.
(define-record-type %reader
  (sealed #t)
  (fields (mutable started?) (mutable waiters) (mutable next)))

(define %under-way #f)

(define %read-began (current-time 'time-utc))

;; The graph shows the repository the list has chosen, so the list
;; chooses one while its own section is closed.
(define (%wanted?) (or (%in-panel show-count?) (%shown? %panel) (and (%live-graph) (%shown? %graph))))

(define (%read!)
  (set! %stale? #t)
  (%ask!))

;; A cancel between the two steps would leave a reader that never runs,
;; and a task spawned under a mask starts masked.
(define (%ask!)
  (when (and (%live-panel) (%wanted?))
    (cond
      [(not %under-way)
       (call-with-cancellation-masked
         (lambda (restore)
           (let ([r (make-%reader #f '() #f)])
             (set! %under-way r)
             (call-as-owner %self
               (lambda () (spawn-task (lambda (restore) (restore (lambda () (%run-reader! r))))))))))]
      [(not (%reader-started? %under-way)) (void)]
      [(not (%reader-next %under-way)) (%reader-next-set! %under-way '())])))

(define (%resume-all! waiters) (for-each (lambda (resume) (resume void)) waiters))

(define (%run-reader! r)
  (define (end!)
    (set! %under-way #f)
    (%resume-all! (append (%reader-waiters r) (or (%reader-next r) '()))))
  (guard (c [#t (end!) (raise c)])
    (let loop ()
      (%reader-started?-set! r #t)
      (guard (c [(not (cancelled? c)) (report c)]) (%read-changes!))
      (%resume-all! (%reader-waiters r))
      (let ([next (%reader-next r)])
        (%reader-waiters-set! r (or next '()))
        (%reader-next-set! r #f)
        (when next (loop)))))
  (end!))

(define (%wait-for-read!)
  (when %under-way
    (suspend
      (lambda (resume)
        (let ([r %under-way])
          (if (%reader-next r)
              (%reader-next-set! r (cons resume (%reader-next r)))
              (%reader-waiters-set! r (cons resume (%reader-waiters r)))))))))

(define (%read-changes!)
  (let ([folder (%current-folder)] [shown (%repository)])
    (set! %followed-folder folder)
    (let ([repository (or (and folder (git:find-repository folder)) (and shown (%repository-there? shown) shown))])
      (cond
        [(not (equal? folder %followed-folder)) (%read-changes!)]
        [(or %stale? (not (equal? repository shown)))
         (set! %stale? #f)
         (set! %read-began (current-time 'time-utc))
         (let ([changes (%changes-in repository)])
           (when (%live-panel) (%show-changes! changes)))]))))

;; Everything drawn from one read changes together, with no pause between.
(define (%show-changes! changes)
  (set! %current changes)
  (%set-in-panel! git-mode:repository (%changes-repository changes))
  (%count!)
  (%watch!)
  (set! %written? #f)
  (when (%shown? %panel) (%write-rows!)))

(define (%count!)
  (when (%live-panel)
    (let ([n (length (%files))])
      (%set-in-panel! layout-tabs:badge
        (and (%in-panel show-count?) (fx> n 0) (if (fx> n 99) "99+" (number->string n)))))))

(define (%write-rows!)
  (set! %written? #t)
  (ui:set-tree-rows! %panel #f (%top-rows)))

(define (%arrange-again!) (set! %written? #f))

;;; Changes on disk

;; macOS makes its one stream anew at each folder added, so a thousand
;; would hold Tuna up for seconds.
(define %most-folders 200)

(define %folder-watches (make-hashtable string-hash string=?))

(define %git-watch #f)

(define (%folders-with-changes)
  (let ([folders (make-hashtable string-hash string=?)])
    (for-each
      (lambda (f)
        (when (fx< (hashtable-size folders) %most-folders)
          (let-values ([(name folder) (%name+folder f)])
            (hashtable-set! folders (string-append (git:repository-root (%repository)) folder) #t))))
      (%files))
    folders))

(define (%unwatch-folder! path)
  (file-watch:unwatch! (hashtable-ref %folder-watches path #f))
  (hashtable-delete! %folder-watches path))

(define (%watch!)
  (let ([repository (%repository)] [folders (%folders-with-changes)])
    (unless (and %git-watch (equal? repository (car %git-watch)))
      (%unwatch-git!)
      (when repository
        (set! %git-watch
          (cons repository (call-as-owner %self (lambda () (git:watch! repository (lambda (parts time) (%hear! time)))))))))
    (vector-for-each
      (lambda (path)
        (unless (and (hashtable-contains? folders path) (file-watch:active? (hashtable-ref %folder-watches path #f)))
          (%unwatch-folder! path)))
      (hashtable-keys %folder-watches))
    (vector-for-each
      (lambda (path)
        (unless (hashtable-contains? %folder-watches path)
          (hashtable-set! %folder-watches path
            (call-as-owner %self (lambda () (file-watch:watch! path (lambda (entry kind) (%hear! (%changed-at entry)))))))))
      (hashtable-keys folders))))

(define (%unwatch-git!)
  (when %git-watch
    (git:unwatch! (cdr %git-watch))
    (set! %git-watch #f)))

(define (%stop-watching!)
  (%unwatch-git!)
  (vector-for-each %unwatch-folder! (hashtable-keys %folder-watches)))

(define (%later a b) (if (and a (or (not b) (time<? b a))) a b))

;; A file renamed into place keeps the time it was written and one that
;; went has none, so its folder's time counts too.
(define (%changed-at path)
  (define (time-of time path) (guard (c [(i/o-error? c) #f]) (time path)))
  (or (%later (time-of file-change-time path) (time-of file-modification-time (path-parent path)))
      (current-time 'time-utc)))

(define %heard #f)

;; While a git command of Tuna's own runs, the read that follows it is
;; the one that shows what it did.
(define (%hear! time)
  (let ([waiting? (and %heard #t)])
    (set! %heard (%later time %heard))
    (unless waiting?
      (spawn-task
        (lambda (restore)
          (git-mode:wait-until-current %panel)
          (let ([time %heard])
            (set! %heard #f)
            (unless (time<? time %read-began) (%read!))))))))

;;; Rows

(define %groups '((merge . "Merge") (staged . "Staged") (changes . "Changes") (untracked . "Untracked")))

(define (%in-group? . groups) (lambda (f) (and (memq (%file-group f) groups) #t)))

(define (%any? . groups) (exists (apply %in-group? groups) (%files)))

(define (%utf8-bytes? path) (equal? path (string->utf8 (utf8->string path))))

(define (%utf8? f) (%utf8-bytes? (%file-path-bytes f)))

;; The root keeps a mark on a file from passing to another repository's
;; file of the same path, and the bytes keep apart two names that are not
;; UTF-8.
(define (%file-key f)
  (list (%file-group f) (git:repository-root (%file-repository f)) (if (%utf8? f) (%file-path f) (%file-path-bytes f))))

(define (%name f) (car (reverse (%file-parts f))))

(define (%name+folder f)
  (let* ([name (%name f)] [path (%file-path f)] [end (fx- (string-length path) (string-length name))])
    (values name (if (fx= end 0) "" (substring path 0 (fx- end 1))))))

(define (%one-line s)
  (apply string-append (map (lambda (c) (if (char=? c #\newline) "\\n" (string c))) (string->list s))))

(define (%state-word state)
  (case state
    [(conflict) "Conflicted"] [(added) "Added"] [(deleted) "Deleted"] [(renamed) "Renamed"] [(type-changed) "Type changed"]
    [(untracked) "Untracked"] [else "Modified"]))

;; list-sort is stable, and the files come in the order of their paths.
(define (%ordered files)
  (define (by key before?) (list-sort (lambda (a b) (before? (key a) (key b))) files))
  (case (sort)
    [(name) (by %name numbered-name<?)]
    [(status) (by (lambda (f) (%state-word (%file-state f))) string<?)]
    [else files]))

(define (%file-row f) (ui:tree-leaf (%file-key f) (%one-line (%name f)) file-keymap f))

(define (%rows-in group nodes)
  (map (lambda (n) (if (folder? n) (%folder-row group n) (%file-row n))) nodes))

(define (%folder-row group folder)
  (ui:tree-open-branch (list group (git:repository-root (%repository)) (folder-path folder)) (%one-line (folder-name folder))
                       #f folder (%rows-in group (folder-rows folder))))

(define (%rows-of-group group)
  (let ([files (%group-files group)])
    (if (eq? (shown-as) 'tree)
        (%rows-in (%group-name group) (tree-of files %file-parts %ordered))
        (map %file-row (%ordered files)))))

(define (%group-rows)
  (fold-right
    (lambda (group rows)
      (let ([value (make-%group (car group) (filter (%in-group? (car group)) (%files)))])
        (if (null? (%group-files value))
            rows
            (cons (ui:tree-open-branch (car group) (cdr group) group-keymap value (%rows-of-group value)) rows))))
    '() %groups))

(define (%top-rows)
  (buffers:with-buffer %panel
    (cond
      [(not %current) '()]
      [(not (%repository))
       (list (ui:tree-leaf 'message "Not in a Git repository" %no-repository-keys 'message)
             (ui:tree-leaf 'initialize "Initialize" %no-repository-keys 'initialize))]
      [(null? (%files)) (list (ui:tree-leaf 'message "No changes" #f 'message))]
      [else (%group-rows)])))

(define (%rows row)
  (let ([value (and row (ui:tree-row-value row))])
    (cond
      [(folder? value) (%rows-in (car (ui:tree-row-key row)) (folder-rows value))]
      [(%group? value) (%rows-of-group value)]
      [else
       (unless (and (not %current) %under-way) (%read!))
       (%wait-for-read!)
       (%top-rows)])))

;;; Drawing

;; git-mode gives a deletion no letter and no face, since a folder's
;; listing has no row for a deleted file.
(define (%letter state) (if (eq? state 'deleted) "D" (git-mode:state-letter state)))

(define (%face state) (if (eq? state 'deleted) "git-changes.deleted" (symbol->string (git-mode:state-face state))))

(define (%description f)
  (string-append (if (%file-original-path-bytes f) (string-append (utf8->string (%file-original-path-bytes f)) " → ") "")
                 (%file-path f) " • " (%state-word (%file-state f)) (if (eq? (%file-group f) 'staged) ", staged" "")))

(define (%file-actions f)
  (case (%file-group f)
    [(staged) (list %open-action %unstage-action)]
    [(merge) (list %open-action %stage-action)]
    [else (list %open-action %discard-action %stage-action)]))

(define (%actions-on group)
  (case group
    [(staged) (list %unstage-action)]
    [(merge) (list %stage-action)]
    [else (list %discard-action %stage-action)]))

(define (%draw-file f view label)
  (let-values ([(name folder) (%name+folder f)])
    (let ([path (%file-path f)] [state (%file-state f)] [description (%description f)])
      (list
        (haml (:div.git-changes-file ([title description] [data-state (symbol->string state)])
                (icons:icon (if (%folder-path? path) (file-icons:for-folder path #f) (file-icons:for-file path)))
                (:div.git-changes-name
                  label
                  (when (and (eq? (shown-as) 'list) (not (string=? folder "")))
                    (:span.git-changes-folder (%one-line folder))))))
        (ui:draw-actions view (%file-actions f))
        (haml (:span.git-changes-letter ([data-face (%face state)] [title description]) (%letter state)))))))

(define (%folder-path? path) (char=? (string-ref path (fx- (string-length path) 1)) #\/))

(define (%draw row view label open?)
  (let ([value (ui:tree-row-value row)])
    (cond
      [(%file? value) (%draw-file value view label)]
      [(folder? value)
       (list (haml (:div.git-changes-directory label))
             (ui:draw-actions view (%actions-on (car (ui:tree-row-key row))))
             (if open? '() (haml (:span.git-changes-hidden (length (folder-files value))))))]
      [(%group? value)
       (list label
             (ui:draw-actions view
               (if (eq? (%group-name value) 'untracked) (%actions-on 'untracked) (cons %show-action (%actions-on (%group-name value)))))
             (haml (:span.git-changes-count (length (%group-files value)))))]
      [(eq? value 'initialize)
       (list (haml (:button.ui-button.git-changes-initialize ([type "button"] [tabindex "-1"] [title (%initialize-title)]
                                                              [data-tuna-at (views:keymap-mark %initialize-button-keys)])
                     label)))]
      [else (list (haml (:div.git-changes-message label)))])))

(define (%initialize-title)
  (if %followed-folder
      (string-append "Make a repository in " (files:abbreviated-path %followed-folder))
      "Make a repository"))

(define (%branch status)
  (or (git:status-branch status)
      (let ([head (git:status-head status)]) (substring head 0 (fxmin 7 (string-length head))))))

(define (%distance status)
  (let ([ahead (git:status-ahead status)] [behind (git:status-behind status)])
    (string-append (if (> ahead 0) (format "↑~a" ahead) "") (if (and (> ahead 0) (> behind 0)) " " "")
                   (if (> behind 0) (format "↓~a" behind) ""))))

(define (%operation sequence)
  (case (git:sequence-kind sequence)
    [(merge) "merging"]
    [(rebase rebase-apply) "rebasing"]
    [(cherry-pick) "cherry-picking"]
    [(revert) "reverting"]
    [else "applying patches"]))

(define (%place-in-words status)
  (let ([branch (git:status-branch status)] [upstream (git:status-upstream status)]
        [ahead (git:status-ahead status)] [behind (git:status-behind status)])
    (define (commits n) (if (= n 1) "1 commit" (format "~a commits" n)))
    (cond
      [(not branch) (string-append "No branch is checked out, but the commit " (%branch status))]
      [(not upstream) (string-append branch " has no remote branch")]
      [(= 0 ahead behind) (format "~a is level with ~a" branch upstream)]
      [(= 0 behind) (format "~a is ~a ahead of ~a" branch (commits ahead) upstream)]
      [(= 0 ahead) (format "~a is ~a behind ~a" branch (commits behind) upstream)]
      [else (format "~a is ~a ahead of ~a and ~a behind" branch (commits ahead) upstream (commits behind))])))

;; While nothing is read the user may have left the repository read last.
(define (%draw-title view)
  (and (%repository) (%wanted?)
       (let ([status (%changes-status %current)] [sequence (%changes-sequence %current)])
         (haml (:span.git-changes-title ([title (string-append (files:abbreviated-path (git:repository-root (%repository))) " • "
                                                               (%place-in-words status))])
                 (:span.git-changes-repository (git:repository-name (%repository)))
                 (:span.git-changes-branch (%branch status))
                 (:span.git-changes-distance (%distance status))
                 (when sequence (:span.git-changes-operation (%operation sequence))))))))

;; As VS Code's closed sections have none.
(define (%collapsed? view) (layout-split:collapsed? (layout:view-node view)))

(define (%header-actions view)
  (if (%collapsed? view)
      '()
      (list (if (eq? (shown-as) 'tree) %as-list-action %as-tree-action) %refresh-action %menu-action)))

(define (buffer)
  (or (%live-panel)
      (begin
        (set! %panel (call-as-owner %self (lambda () (ui:make-tree " *Source Control*" %rows %draw))))
        (set! %current #f)
        (set! %stale? #t)
        (modes:set-major-mode mode %panel)
        (buffers:with-buffer %panel
          (call-as-owner %self
            (lambda ()
              (options:set-local! layout:view-title "Source Control" buffers:revert-function refresh
                                  layout-split:header-title %draw-title layout-split:header-actions %header-actions)
              (hooks:add-local! completion:target-finders %file-target -20))))
        %panel)))

;;; Keeping up

;; A command inside a submodule changes the state of the repository
;; around it, and git init can make one around the folder followed.
(define (%before-refresh repository)
  (let ([shown (%repository)] [root (git:repository-root repository)])
    (when (or (not shown) (%starts? root (git:repository-root shown)) (and %followed-folder (%starts? %followed-folder root)))
      (%read!))))

(define (%after-save b)
  (let ([shown (%repository)] [path (files:path b)])
    (when (and shown path (%starts? path (git:repository-root shown)))
      (%read!))))

;; A panel about to be drawn gets its rows here, so that its first frame
;; has them.
(define (%keep-up!)
  (when (%live-panel)
    (cond
      [(%wanted?)
       (let ([folder (%current-folder)])
         (when (or (and %stale? (not %under-way)) (and folder (not (equal? folder %followed-folder))))
           (set! %followed-folder folder)
           (%ask!))
         (when (and %current (not %written?) (%shown? %panel)) (%write-rows!)))]
      [(not %stale?)
       (set! %stale? #t)
       (%stop-watching!)])))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)]) (%keep-up!) (%follow-graph!))
  (ended))

(define (%panel-directory b)
  (and (eq? b %panel) (let ([repository (%repository)]) (and repository (git:repository-root repository)))))

;; As every Git buffer's keys, after the panel's own and the tree's.
(define (%git-keymaps client posn)
  (let ([view (and (not posn) (views:current))])
    (if (and view (%live-panel) (eq? (views:buffer view) %panel)) (list git-mode:keymap) '())))

;;; Commands

(commands:define-command (show)
  "Shows the source-control panel and selects it."
  (layout:select! (layout:display-buffer (buffer))))

(define (%panel-view who)
  (let ([view (views:current)])
    (unless (and view (%live-panel) (eq? (views:buffer view) %panel))
      (error who "Not in the source-control panel"))
    view))

(commands:define-command (refresh)
  "Reads the state of the panel's repository again."
  (%read!))

(define %last-task #f)

;; A key typed while git still runs for the one before it means the rows
;; that one leaves, so each command waits for the end of the one before
;; and for the panel to show what it did.
(define (%wait-until-current!)
  (let ([before %last-task])
    (set! %last-task (current-task))
    (when (and before (not (eq? before (current-task))))
      (join-task before)))
  (git-mode:wait-until-current %panel)
  (%wait-for-read!))

(define (%files-of who rows)
  (unless (list? rows)
    (assertion-violation who "not a list of rows" rows))
  (let ([seen (make-eq-hashtable)])
    (define (row-files row)
      (let ([value (ui:tree-row-value row)])
        (cond [(%file? value) (list value)] [(folder? value) (folder-files value)] [(%group? value) (%group-files value)] [else '()])))
    (define (add files f)
      (if (eq-hashtable-contains? seen f) files (begin (eq-hashtable-set! seen f #t) (cons f files))))
    (let ([files (reverse (fold-left (lambda (files row) (fold-left add files (row-files row))) '() rows))])
      (when (null? files)
        (error who "No change at point"))
      files)))

;; A click names its row whatever the keys before it did.
(define (%clicked?) (keys:event? (keys:command-event)))

(define (%chosen-rows who)
  (let ([view (%panel-view who)] [prefix (commands:prefix-argument)])
    (unless (%clicked?) (%wait-until-current!))
    (ui:tree-operation-rows view prefix)))

(define (%change! who repository change!)
  (unless (%repository-there? repository)
    (%read!)
    (error who (string-append (git:repository-root repository) " is no longer a repository")))
  (git-mode:call-with-failures-reported repository change!))

;; Git's index holds a rename as two paths, and naming one of them would
;; stage or unstage half of it. A copy's original has a change of its own
;; or none.
(define (%paths files)
  (fold-right
    (lambda (f paths)
      (cons (%file-path-bytes f) (if (eq? (%file-state f) 'renamed) (cons (%file-original-path-bytes f) paths) paths)))
    '() files))

(commands:define-command (stage [rows (%chosen-rows 'git-changes:stage)])
  "Stages the files of ROWS, those marked, or the file, or those of the folder or group, at point."
  (let ([files (remp (%in-group? 'staged) (%files-of 'git-changes:stage rows))])
    (when (null? files)
      (error 'git-changes:stage "Already staged"))
    (let ([repository (%file-repository (car files))])
      (%change! 'git-changes:stage repository (lambda () (git:stage repository (%paths files)))))))

;; git add --intent-to-add puts a file with no content in the index, so
;; it is listed among the changes and leaves the index as a staged one.
(define (%in-index? f)
  (or (eq? (%file-group f) 'staged) (and (eq? (%file-group f) 'changes) (eq? (%file-state f) 'added))))

(commands:define-command (unstage [rows (%chosen-rows 'git-changes:unstage)])
  "Unstages the files of ROWS, those marked, or the file, or those of the folder or group, at point."
  (let* ([files (%files-of 'git-changes:unstage rows)] [staged (filter %in-index? files)])
    (when (null? staged)
      (error 'git-changes:unstage
             (if (for-all (%in-group? 'untracked) files) "Cannot unstage untracked changes" "Already unstaged")))
    (let ([repository (%file-repository (car staged))])
      (%change! 'git-changes:unstage repository (lambda () (git:unstage repository (%paths staged)))))))

;;; Discarding

(define (%discards)
  (list (cons 'trash (if (files:delete-by-moving-to-trash?) (git-mode:confirmation trash) (git-mode:confirmation delete)))
        (cons 'discard (git-mode:confirmation discard))
        (cons 'restore (git-mode:confirmation resurrect))
        (cons 'rename (git-mode:confirmation rename))))

;; A conflicted file has a question of its own in git-apply:discard-files.
;; A file added and then changed keeps its content, unless the change goes
;; first.
(define (%discard-of f unstaged-too?)
  (case (%file-group f)
    [(untracked) 'trash]
    [(merge) 'resolve]
    [else
     (case (%file-state f)
       [(modified) 'discard]
       [(deleted) 'restore]
       [(renamed) (and (eq? (%file-group f) 'staged) 'rename)]
       [(added)
        (and (eq? (%file-group f) 'staged)
             (if (and (eq? (git:entry-worktree (%file-entry f)) 'modified) (not unstaged-too?)) 'discard 'trash))]
       [else #f])]))

(define (%type-changed? f)
  (or (eq? (%file-state f) 'type-changed)
      (and (eq? (%file-group f) 'staged) (eq? (git:entry-worktree (%file-entry f)) 'type-changed))))

;; Checked here though git-apply:discard-files refuses them too: it is
;; called once for each side, and by the later sides files are gone.
(define (%check-discard! f kind)
  (define (refuse! reason) (error 'git-changes:discard (format "Cannot discard \"~a\": ~a" (%file-path f) reason)))
  (cond
    [(%type-changed? f) (refuse! "its type changed")]
    [(not kind) (refuse! "it is added with intent to add")]
    [(and (memq kind '(trash rename resolve))
          (not (and (%utf8? f) (let ([original (%file-original-path-bytes f)]) (or (not original) (%utf8-bytes? original))))))
     (refuse! "its name is not UTF-8")]
    [(and (eq? kind 'trash) (%starts? (%file-path f) "~")) (refuse! "its name starts with ~, too dangerous to delete")]))

;; The rows of one path are one file, on one side or on both.
(define-record-type %discard (sealed #t) (fields sides kinds))

(define (%discards-of files)
  (let ([by-path (make-hashtable equal-hash equal?)])
    (for-each (lambda (f) (hashtable-update! by-path (%file-path-bytes f) (lambda (sides) (cons f sides)) '())) files)
    (fold-right
      (lambda (f discards)
        (let ([sides (hashtable-ref by-path (%file-path-bytes f) '())])
          (if (eq? f (car sides)) (cons (%discard-both sides) discards) discards)))
      '() files)))

;; A file trashed takes its other changes with it. One restored and then
;; discarded loses a staged change, which the word restore would hide.
(define (%discard-both sides)
  (let ([kinds (map (lambda (f) (%discard-of f (exists (%in-group? 'changes) sides))) sides)])
    (for-each %check-discard! sides kinds)
    (make-%discard sides
      (cond
        [(memq 'trash kinds) '(trash)]
        [else (filter (lambda (kind) (memq kind (if (memq 'discard kinds) (remq 'restore kinds) kinds))) '(discard restore rename))]))))

(define (%discard-question-for-one d)
  (let* ([sides (%discard-sides d)] [kinds (%discard-kinds d)] [f (car sides)] [path (%file-path f)]
         [renamed (find %file-original-path-bytes sides)] [original (and renamed (utf8->string (%file-original-path-bytes renamed)))]
         [what (cond
                 [(memq 'trash kinds) (format "~a \"~a\"" (if (files:delete-by-moving-to-trash?) "Trash" "Delete") path)]
                 [(memq 'restore kinds) (format "Restore \"~a\"" path)]
                 [(memq 'discard kinds)
                  (format "Discard ~a changes in \"~a\""
                          (cond [(pair? (cdr sides)) "all"] [(eq? (%file-group f) 'staged) "staged"] [else "unstaged"]) path)]
                 [else #f])])
    (string-append
      (cond
        [(not (memq 'rename kinds)) what]
        [what (format "~a and undo its rename from \"~a\"" what original)]
        [else (format "Undo the rename of \"~a\" to \"~a\"" original path)])
      "? ")))

(define (%listed-in-words parts)
  (cond
    [(null? (cdr parts)) (car parts)]
    [(null? (cddr parts)) (string-append (car parts) " and " (cadr parts))]
    [else (string-append (car parts) ", " (%listed-in-words (cdr parts)))]))

(define (%discard-question kinds)
  (define (count kind) (length (filter (lambda (k) (eq? k kind)) kinds)))
  (let loop ([left (list (cons 'discard "discard") (cons 'restore "restore")
                         (cons 'trash (if (files:delete-by-moving-to-trash?) "trash" "delete")))]
             [parts '()])
    (cond
      [(null? left)
       (let* ([renames (count 'rename)]
              [parts (append (reverse parts) (if (= renames 0) '() (list (format "undo ~a ~a" renames (if (= renames 1) "rename" "renames")))))]
              [sentence (%listed-in-words parts)])
         (string-append (string (char-upcase (string-ref sentence 0))) (substring sentence 1 (string-length sentence)) "? "))]
      [else
       (let ([n (count (caar left))])
         (loop (cdr left)
               (cond
                 [(= n 0) parts]
                 [(null? parts) (list (format "~a ~a ~a" (cdar left) n (if (= n 1) "file" "files")))]
                 [else (cons (format "~a ~a" (cdar left) n) parts)])))])))

(define (%ask-to-discard! files)
  (let* ([discards (%discards-of files)] [plain (remp (lambda (d) (null? (%discard-kinds d))) discards)]
         [kinds (apply append (map %discard-kinds plain))]
         [asked (filter (lambda (d) (and (memq (car d) kinds) (not (memq (cdr d) (git-mode:no-confirm))))) (%discards))])
    (unless (null? asked)
      (git-mode:confirm (cdar asked)
        (if (null? (cdr plain)) (%discard-question-for-one (car plain)) (%discard-question kinds))))))

;; The answer was about the files as the question had them.
(define (%check-unchanged! files)
  (define (state-of f)
    (list (%file-state f) (%file-original-path-bytes f) (and (%file-entry f) (git:entry-worktree (%file-entry f)))))
  (%read!)
  (%wait-for-read!)
  (let ([states (make-hashtable equal-hash equal?)])
    (for-each (lambda (f) (hashtable-set! states (%file-key f) (state-of f))) (%files))
    (for-each
      (lambda (f)
        (unless (equal? (state-of f) (hashtable-ref states (%file-key f) #f))
          (error 'git-changes:discard (format "\"~a\" has changed since it was listed" (%file-path f)))))
      files)))

;; The unstaged side goes before the staged one, so a file on both sides
;; matches the index by the time its staged change is reversed, and it
;; goes first since a conflict's question may be cancelled. Untracked files
;; go before the staged side, since a file whose deletion is unstaged is
;; tracked again.
(commands:define-command (discard [rows (%chosen-rows 'git-changes:discard)])
  "Discards the changes of the files of ROWS, those marked, or the file, or those of the folder or group, at point, asking once for all of them."
  (let* ([files (%files-of 'git-changes:discard rows)] [repository (%file-repository (car files))])
    (%change! 'git-changes:discard repository
      (lambda ()
        (%ask-to-discard! files)
        (%check-unchanged! files)
        (for-each
          (lambda (side in-side?)
            (let ([its (filter in-side? files)])
              (unless (null? its)
                (git-apply:discard-files repository side (map %file-path-bytes its) #f))))
          '(unstaged untracked staged)
          (list (%in-group? 'merge 'changes) (%in-group? 'untracked) (%in-group? 'staged)))))))

;;; Everything at once

(define (%repository-or-raise who)
  (or (%repository) (error who "Not in a Git repository")))

(commands:define-command (stage-all [untracked (commands:prefix-argument)])
  "Stages every change to tracked files, and with C-u untracked files too, asking first when something is staged."
  (%panel-view 'git-changes:stage-all)
  (%wait-until-current!)
  (let ([repository (%repository-or-raise 'git-changes:stage-all)])
    (unless (or (%any? 'merge 'changes) (and untracked (%any? 'untracked)))
      (error 'git-changes:stage-all "Nothing to stage"))
    (when (%any? 'staged)
      (git-mode:confirm (git-mode:confirmation stage-all-changes) "Stage all changes? "))
    (%change! 'git-changes:stage-all repository
      (lambda () (if untracked (git:stage-all repository #f) (git:stage-tracked repository #f))))))

(commands:define-command (unstage-all)
  "Unstages everything, asking first when there are also unstaged or untracked changes."
  (%panel-view 'git-changes:unstage-all)
  (%wait-until-current!)
  (let ([repository (%repository-or-raise 'git-changes:unstage-all)])
    (unless (%any? 'staged)
      (error 'git-changes:unstage-all "Nothing to unstage"))
    (when (%any? 'merge 'changes 'untracked)
      (git-mode:confirm (git-mode:confirmation unstage-all-changes) "Unstage all changes? "))
    (%change! 'git-changes:unstage-all repository (lambda () (git:unstage repository #f)))))

(commands:define-command (%initialize)
  "Makes a repository in the user's folder, or asks for the folder when his buffer has none."
  (if %followed-folder
      (git-status:init %followed-folder)
      (commands:run git-status:init)))

;;; Showing a file or a group

(define (%chosen-row who)
  (%panel-view who)
  (unless (%clicked?) (%wait-until-current!))
  (ui:chosen-tree-row))

;; Files are opened, and git is given paths, by strings, which a name
;; that is not UTF-8 does not survive.
(define (%check-utf8 who f)
  (unless (%utf8? f)
    (error who (string-append "\"" (%file-path f) "\" has a name that is not UTF-8"))))

(define (%chosen-file who row)
  (let ([f (ui:tree-row-value row)])
    (unless (%file? f)
      (error who "No file at point"))
    (%check-utf8 who f)
    f))

(define (%absolute-path f) (string-append (git:repository-root (%file-repository f)) (%file-path f)))

(define (%file-target view)
  (let* ([row (ui:tree-row-at view)] [f (and row (ui:tree-row-value row))])
    (and (%file? f) (%utf8? f)
         (let* ([doc (buffers:document (views:buffer view))] [p (views:point view)] [at (document:token doc p)]
                [node (if (document:node? at) at (document:enclosing doc p))] [path (%absolute-path f)])
           (completion:make-target completion:file-category path (files:abbreviated-path path)
                                   (document:node-start node) (document:node-end node))))))

(define (%visit who f)
  (let ([path (%absolute-path f)])
    (unless (or (file-exists? path) (file-directory? path))
      (error who (string-append "\"" (%file-path f) "\" is not in the working tree")))
    (files:visit path)))

(define (%paths-in-diff f)
  (let ([original (%file-original-path-bytes f)]) (append (if original (list (utf8->string original)) '()) (list (%file-path f)))))

(define (%show-diff! repository spec)
  (layout:display-buffer (git-diff:show repository spec (git:diff-arguments)) layout:use-other-view))

;; The unstaged diff of a whole repository holds its conflicted files, so
;; beside any of those each group's files are named.
(define (%group-spec who group)
  (define (paths)
    (for-each (lambda (f) (%check-utf8 who f)) (%group-files group))
    (apply append (map %paths-in-diff (%group-files group))))
  (cond
    [(eq? (%group-name group) 'staged) (git-diff:staged-spec)]
    [(%any? 'merge) (git-diff:unstaged-spec (paths))]
    [else (git-diff:unstaged-spec)]))

(commands:define-command (show-diff [row (%chosen-row 'git-changes:show-diff)])
  "Shows the staged or unstaged changes, as its group says, of the file at point or clicked, or of every file of the group there, or an untracked or conflicted file itself, in another view, leaving the panel selected. Opens or closes the group of untracked files, which git compares with nothing."
  (let ([group (ui:tree-row-value row)])
    (cond
      [(not (%group? group))
       (let ([f (%chosen-file 'git-changes:show-diff row)])
         (case (%file-group f)
           [(merge untracked) (layout:display-buffer (%visit 'git-changes:show-diff f) layout:use-other-view)]
           [(staged) (%show-diff! (%file-repository f) (git-diff:staged-spec #f (%paths-in-diff f)))]
           [else (%show-diff! (%file-repository f) (git-diff:unstaged-spec (%paths-in-diff f)))]))]
      [(eq? (%group-name group) 'untracked) (ui:tree-toggle row)]
      [else (%show-diff! (%repository-or-raise 'git-changes:show-diff) (%group-spec 'git-changes:show-diff group))])))

(commands:define-command (find-file [row (%chosen-row 'git-changes:find-file)])
  "Opens the file at point or clicked."
  (layout:switch-to-buffer (%visit 'git-changes:find-file (%chosen-file 'git-changes:find-file row))))

;;; The arrangement and the menu

(commands:define-command (toggle-tree)
  "Shows the panel's files as a tree of their folders, or as a list."
  (buffer)
  (%set-in-panel! shown-as (if (eq? (%in-panel shown-as) 'tree) (arrangement list) (arrangement tree))))

(define (%read-sorting)
  (ask:choice "Sort by: " (list (cons "path" (sorting path)) (cons "name" (sorting name)) (cons "status" (sorting status)))))

(commands:define-command (sort-by [order (%read-sorting)])
  "Sorts the panel's files by ORDER, a git-changes:sorting."
  (buffer)
  (%set-in-panel! sort order))

(transient:define-menu menu "The source-control panel's menu." (title "Source control"))

;; A header's button is no place in its view, so its menu opens at the
;; first line in sight, right under the header.
(define (%call-under-header view thunk)
  (if (%clicked?)
      (transient:call-at view (or (views:edges-start (views:edges view (web:current-client))) (views:point view)) thunk)
      (thunk)))

(commands:define-command (show-menu)
  "Shows the panel's menu, under the panel's header when run from its button there."
  (%call-under-header (%panel-view 'git-changes:show-menu) (lambda () (transient:show! menu))))

(ui:define-action %open-action (title "Open file") (icon 'go-to-file "→") (command find-file))
(ui:define-action %show-action (title "Show changes") (icon 'diff-multiple "±") (command show-diff))
(ui:define-action %stage-action (title "Stage") (icon 'add "+") (command stage))
(ui:define-action %unstage-action (title "Unstage") (icon 'remove "−") (command unstage))
(ui:define-action %discard-action (title "Discard changes") (icon 'discard "⟲") (command discard))
(ui:define-action %as-tree-action (title "Show as a tree") (icon 'list-tree "⊢") (command toggle-tree))
(ui:define-action %as-list-action (title "Show as a list") (icon 'list-flat "≡") (command toggle-tree))
(ui:define-action %refresh-action (title "Refresh") (icon 'refresh "↻") (command buffers:revert-buffer))
(ui:define-action %menu-action (title "Git commands") (icon 'ellipsis "…") (command show-menu))

;;; The graph

(options:define-option graph-revisions '("HEAD" "@{upstream}") (lambda (v) (and (list? v) (for-all string? v)))
  "The revisions whose commits git-changes:graph shows; one that names no commit is left out."
  (lambda (v) (when (%live-graph) (%show-in-graph! (%repository)))))

(tables:define-table %graph-keymap)

(modes:define-minor-mode %graph-mode "Whether a buffer is the source-control panel's graph." (keymap %graph-keymap))

(define %graph #f)

(define (%live-graph) (and %graph (buffers:live? %graph) %graph))

(define (%show-in-graph! repository) (git-log:show-in! %graph repository (graph-revisions)))

(define (%follow-graph!)
  (when (and (%live-graph) (%live-panel) %current)
    (let ([repository (%repository)])
      (unless (equal? repository (buffers:with-buffer %graph (git-mode:repository)))
        (%show-in-graph! repository)))))

(define (graph)
  (or (%live-graph)
      (begin
        (buffer)
        (set! %graph (git-log:panel-buffer " *Graph*"))
        (buffers:with-buffer %graph
          (call-as-owner %self
            (lambda () (options:set-local! layout:view-title "Graph" layout-split:header-actions %graph-actions %graph-mode #t))))
        %graph)))

(define (%show-at-header! command)
  (%call-under-header (views:current) (lambda () (commands:run command))))

(commands:define-command (%fetch) "Shows the fetch menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:fetch))

(commands:define-command (%pull) "Shows the pull menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:pull))

(commands:define-command (%push) "Shows the push menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:push))

(ui:define-action %fetch-action (title "Fetch") (icon 'repo-fetch "↓") (command %fetch))
(ui:define-action %pull-action (title "Pull") (icon 'repo-pull "⇣") (command %pull))
(ui:define-action %push-action (title "Push") (icon 'repo-push "⇡") (command %push))

(define (%graph-actions view)
  (if (%collapsed? view) '() (list %fetch-action %pull-action %push-action)))

(transient:add! menu "Remote"
  (transient:command "f" "Fetch" git-remotes:fetch)
  (transient:command "F" "Pull" git-remotes:pull)
  (transient:command "P" "Push" git-remotes:push))
(transient:add! menu "Repository"
  (transient:command "c" "Commit" git-commit:show-menu)
  (transient:command "b" "Branch" git-branches:show-menu)
  (transient:command "m" "Merge" git-sequence:show-merge-menu)
  (transient:command "r" "Rebase" git-sequence:show-rebase-menu)
  (transient:command "z" "Stash" git-stash:show-menu)
  (transient:command "t" "Tag" git-tags:show-menu)
  (transient:command "l" "Log" git-log:show-menu))
(transient:add! menu "Changes"
  (transient:command "S" "Stage all" stage-all)
  (transient:command "U" "Unstage all" unstage-all)
  (transient:command "v" (lambda () (if (eq? (%in-panel shown-as) 'tree) "Show as a list" "Show as a tree")) toggle-tree)
  (transient:command "o" (lambda () (format "Sort (by ~a)" (%in-panel sort))) sort-by))
(transient:add! menu "More"
  (transient:command "?" "Every Git menu" git-mode:dispatch)
  (transient:command "$" "Git's output" git-mode:show-commands))

(for-each (lambda (from to) (keys:remap! %graph-keymap from to))
  (list git-remotes:fetch git-remotes:pull git-remotes:push) (list %fetch %pull %push))
(for-each (lambda (command) (tables:set! commands:command-modes command (list git-log:panel-mode))) (list %fetch %pull %push))

(keys:bind! file-keymap "RET" show-diff)
(keys:bind! file-keymap "<mouse-1>" show-diff)
(keys:bind! group-keymap "RET" show-diff)
(keys:bind! %no-repository-keys "RET" %initialize)
(keys:bind! %initialize-button-keys "<mouse-1>" %initialize)
(for-each (lambda (key) (keys:bind! %initialize-button-keys key keys:ignore))
          '("<down-mouse-1>" "<drag-mouse-1>" "<double-mouse-1>" "<double-down-mouse-1>"))
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "s" stage) (cons "u" unstage) (cons "k" discard) (cons "S" stage-all) (cons "U" unstage-all)
        (cons "o" find-file) (cons "v" toggle-tree) (cons "c" git-commit:show-menu) (cons "$" git-mode:show-commands)
        (cons "?" show-menu) (cons "h" git-mode:dispatch)
        ;; git-mode:keymap leaves it undefined.
        (cons "M-w" editing:kill-ring-save)))
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list stage unstage discard stage-all unstage-all show-diff find-file toggle-tree sort-by show-menu refresh %initialize))
;; Before each refresh of Git's buffers and not after each command, since
;; reading between two steps of one piece of work can fail.
(hooks:add! git-mode:before-refresh %before-refresh)
(hooks:add! files:after-save %after-save)
(hooks:add! files:directory-finders %panel-directory)
(hooks:add! keys:find-keymaps %git-keymaps 60)
(advice-add! batch-ended %end-batch)
(tables:set! web:stylesheets 'git-changes "git-changes/git-changes.css")
