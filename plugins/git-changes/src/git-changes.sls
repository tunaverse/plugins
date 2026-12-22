#!tuna
(import (git) (git-mode) (git-apply) (git-diff) (git-commit) (git-branches) (git-remotes) (git-stash) (git-tags) (git-log) (git-sequence)
        (git-status) (ui) (file-icons) (icons) (files) (file-watch) (layout) (layout-split) (layout-tabs) (status-line) (views) (buffers) (modes) (text) (undo)
        (commands) (keys) (transient) (ask) (editing) (completion) (document) (haml) (web) (hooks) (options) (tables) (saved) (git-changes paths)
        (only (files order) numbered-name<?))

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

;; message is what git holds for the commit under way, and template
;; commit.template's text, "" for none, or #f when nothing asked for it.
(define-record-type %changes
  (sealed #t)
  (fields repository status sequence files staged changed conflicted message template publishable?))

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
             (let* ([status (git:status repository (%in-panel untracked))] [sequence (git:sequence-state repository)]
                    [files (%changed-files repository status)] [staged (filter (%in-group? 'staged) files)]
                    [changed (filter (%in-group? 'changes) files)] [message (and (%live-box) sequence (git:pending-message repository))])
               (make-%changes repository status sequence files staged changed (filter (%in-group? 'merge) files) message
                              (and (%live-box) (not message) (%wants-template? (%draft-of repository)) (or (git:message-template repository) ""))
                              (and (%live-box) (null? staged) (null? changed) (git:status-branch status) (git:status-head status)
                                   (not (git:status-upstream status)) (pair? (git:remotes repository)))))))
      (make-%changes #f #f #f '() '() '() '() #f #f #f)))

;;; Reading

(define (%of-users-windows? view)
  (let ([atom (layout:view-node view)])
    (and atom (not (layout:locked? atom)) (not (layout:dedicated? (layout:region-of atom))))))

;; files:directory gives a buffer with no folder of its own the home
;; folder, which may be a repository the user is not looking at.
(define (%current-folder)
  (let* ([view (find (lambda (v) (and (%of-users-windows? v) (views:buffer v) (not (memq (views:buffer v) (list %panel %box))))) (layout:selection-order))]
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

(define %reads 0)

;; The graph shows the repository the list has chosen, so the list
;; chooses one while its own section is closed.
(define (%wanted?)
  (or (%in-panel show-count?) (%shown? %panel) (and (%live-box) (%shown? %box)) (and (%live-graph) (%shown? %graph))))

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
         (set! %reads (+ %reads 1))
         (let ([changes (%changes-in repository)])
           (when (%live-panel) (%show-changes! changes)))]))))

;; Everything drawn from one read changes together, with no pause between.
(define (%show-changes! changes)
  (set! %current changes)
  (%set-in-panel! git-mode:repository (%changes-repository changes))
  (%show-in-box!)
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
      (list (if (eq? (%in-panel shown-as) 'tree) %as-list-action %as-tree-action) %refresh-action %menu-action)))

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
        (when (%live-box)
          (%set-in-panel! git-commit:composer %compose))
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
  (%keep-drafts!)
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
  (and (memq b (list %panel %box)) (let ([repository (%repository)]) (and repository (git:repository-root repository)))))

;; As every Git buffer's keys, after the panel's own and the tree's.
(define (%git-keymaps client posn)
  (let ([view (and (not posn) (views:current))])
    (if (and view (%live-panel) (eq? (views:buffer view) %panel)) (list git-mode:keymap) '())))

;;; Commands

(commands:define-command (show)
  "Shows the source-control panel and selects it."
  (layout:select! (layout:display-buffer (buffer))))

(define (%current-view-of who . buffers)
  (let ([view (views:current)])
    (unless (and view (views:buffer view) (memq (views:buffer view) buffers))
      (error who "Not in the source-control panel"))
    view))

(define (%panel-view who) (%current-view-of who %panel))

;; The header over the box and the list is the box's, and so are the menus
;; it opens.
(define (%view-of-panel-or-box who) (%current-view-of who %panel %box))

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
  (%view-of-panel-or-box 'git-changes:stage-all)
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
  (%view-of-panel-or-box 'git-changes:unstage-all)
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
  (%display-diff! (lambda () (layout:display-buffer (git-diff:show repository spec (git:diff-arguments)) layout:use-other-view))))

(define-record-type %shown-diff (sealed #t) (fields view made? buffer))

(define %shown-diffs '())

(define (%display-diff! display)
  (let* ([before (layout:views)] [view (display)] [known (find (lambda (shown) (eq? (%shown-diff-view shown) view)) %shown-diffs)])
    (set! %shown-diffs
      (cons (make-%shown-diff view (if known (%shown-diff-made? known) (not (memq view before))) (views:buffer view)) (remq known %shown-diffs)))))

(define (%shows-diff? shown)
  (and (memq (%shown-diff-view shown) (layout:views)) (buffers:live? (%shown-diff-buffer shown))
       (eq? (views:buffer (%shown-diff-view shown)) (%shown-diff-buffer shown))))

(define (%close-diff! shown)
  (if (%shown-diff-made? shown)
      (layout:delete-part! (layout:view-node (%shown-diff-view shown)))
      (views:replace-buffer! (%shown-diff-view shown))))

(define (%close-emptied-diffs!)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (for-each
            (lambda (shown)
              (when (%shows-diff? shown)
                (git-mode:wait-until-current (%shown-diff-buffer shown))
                (when (and (%shows-diff? shown)
                           (not (exists (lambda (s) (eq? (ui:section-type s) 'file)) (ui:top-sections (%shown-diff-buffer shown)))))
                  (%close-diff! shown))))
            %shown-diffs)
          (set! %shown-diffs (filter %shows-diff? %shown-diffs)))))))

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
  (%call-under-header (%view-of-panel-or-box 'git-changes:show-menu) (lambda () (transient:show! menu))))

(ui:define-action %open-action (title "Open file") (icon 'go-to-file "→") (command find-file))
(ui:define-action %show-action (title "Show changes") (icon 'diff-multiple "±") (command show-diff))
(ui:define-action %stage-action (title "Stage") (icon 'add "+") (command stage))
(ui:define-action %unstage-action (title "Unstage") (icon 'remove "−") (command unstage))
(ui:define-action %discard-action (title "Discard changes") (icon 'discard "⟲") (command discard))
(ui:define-action %as-tree-action (title "Show as a tree") (icon 'list-tree "⊢") (command toggle-tree))
(ui:define-action %as-list-action (title "Show as a list") (icon 'list-flat "≡") (command toggle-tree))
(ui:define-action %refresh-action (title "Refresh") (icon 'refresh "↻") (command buffers:revert-buffer))
(ui:define-action %menu-action (title "Git commands") (icon 'ellipsis "…") (command show-menu))

;;; The message box

(define-record-type %amending (sealed #t) (fields composition head name subject message))

;; The draft an amend set aside, with the arguments chosen for it.
(define-record-type %aside (sealed #t) (fields text arguments))

;; What the box was given to start from: the message git holds for an
;; operation under way, or the template.
(define-record-type %given (sealed #t) (fields operation? text))

;; The outcome waits for a read that began after it, so that the box, the
;; button and the rows change together.
(define-record-type %commit
  (sealed #t)
  (fields text continues? label head message (mutable command) (mutable outcome)))

(define-record-type %outcome (sealed #t) (fields message-used? failure shown-by-read))

;; commit is #f, a %commit, or asking while the commit's questions are.
;; arguments is #f until some are chosen in the menu, or none are.
(define-record-type %draft
  (sealed #t)
  (fields repository (mutable text) (mutable aside) (mutable amending) (mutable arguments) (mutable given) (mutable commit) (mutable failure)))

(define (%new-draft repository) (make-%draft repository "" #f #f #f #f #f #f))

(define (%draft-root d) (let ([repository (%draft-repository d)]) (and repository (git:repository-root repository))))

(define (%saved-draft? v)
  (define (arguments? v) (or (not v) (and (list? v) (for-all string? v))))
  (and (list? v) (fx= (length v) 6)
       (let-values ([(root text aside amending arguments given) (apply values v)])
         (and (string? root) (string? text) (or (not aside) (and (pair? aside) (string? (car aside)) (arguments? (cdr aside))))
              (or (not amending) (and (list? amending) (fx= (length amending) 5) (symbol? (car amending)) (for-all string? (cdr amending))))
              (arguments? arguments)
              (or (not given) (and (pair? given) (boolean? (car given)) (string? (cdr given))))))))

(define (%drafts-with change) (lambda (drafts) (map (lambda (d) (cons (change (car d)) (cdr d))) drafts)))

(saved:define-saved drafts '() (lambda (v) (and (list? v) (for-all %saved-draft? v)))
  (%drafts-with files:portable-path) (%drafts-with files:expanded-path))

(define (%draft->datum d)
  (let ([aside (%draft-aside d)] [amending (%draft-amending d)] [given (%draft-given d)])
    (list (%draft-root d) (%draft-text d) (and aside (cons (%aside-text aside) (%aside-arguments aside)))
          (and amending (list (%amending-composition amending) (%amending-head amending) (%amending-name amending)
                              (%amending-subject amending) (%amending-message amending)))
          (%draft-arguments d) (and given (cons (%given-operation? given) (%given-text given))))))

(define (%datum->draft repository datum)
  (let-values ([(root text aside amending arguments given) (apply values datum)])
    (make-%draft repository text (and aside (make-%aside (car aside) (cdr aside))) (and amending (apply make-%amending amending)) arguments
                 (and given (make-%given (car given) (cdr given))) #f #f)))

(define %drafts (make-hashtable string-hash string=?))

(define (%draft-of repository)
  (let ([root (git:repository-root repository)])
    (or (hashtable-ref %drafts root #f)
        (let* ([kept (assoc root (drafts))] [d (if kept (%datum->draft repository kept) (%new-draft repository))])
          (hashtable-set! %drafts root d)
          d))))

(define (%blank? text) (for-all char-whitespace? (string->list text)))

(define (%template-text d)
  (let ([given (%draft-given d)]) (if (and given (not (%given-operation? given))) (%given-text given) "")))

(define (%empty? d) (or (%blank? (%draft-text d)) (string=? (%draft-text d) (%template-text d))))

(define (%worth-keeping? d) (or (not (%empty? d)) (%draft-amending d) (%draft-arguments d)))

(define (%default-arguments) (remove "--verbose" (git-commit:arguments)))

(define (%arguments-of d) (or (%draft-arguments d) (%default-arguments)))

(define %changed-drafts '())

(define (%note-draft! d)
  (when (and (%draft-root d) (not (memq d %changed-drafts)))
    (set! %changed-drafts (cons d %changed-drafts))))

(define (%keep-drafts!)
  (unless (null? %changed-drafts)
    (let ([changed %changed-drafts])
      (set! %changed-drafts '())
      (saved:set! drafts
        (append (map %draft->datum (filter %worth-keeping? changed))
                (remp (lambda (datum) (exists (lambda (d) (string=? (car datum) (%draft-root d))) changed)) (drafts)))))))

;; Another repository may be made where one was, and a draft for the one
;; that went would come back in it.
(define (%drop-drafts-of-gone-repositories!)
  (let ([gone (filter (lambda (datum) (not (file-directory? (car datum)))) (drafts))])
    (unless (null? gone)
      (for-each
        (lambda (datum)
          (hashtable-delete! %drafts (car datum))
          (for-each (lambda (text) (when (and text (not (%blank? text))) (git-commit:remember-message! text)))
                    (list (and (caddr datum) (car (caddr datum))) (cadr datum))))
        gone)
      (saved:set! drafts (remp (lambda (datum) (member datum gone)) (drafts))))))

(define %box #f)

(define (%live-box) (and %box (buffers:live? %box) %box))

(define %shown-draft (%new-draft #f))

(define (%box-text) (let ([doc (buffers:document %box)]) (document:text doc 0 (document:length doc))))

(define (%write-in-box! text at-end?)
  (unless (string=? text (%box-text))
    (buffers:replace! %box 1 (fx- (document:length (buffers:document %box)) 1) text))
  (let ([at (if at-end? (fx- (document:length (buffers:document %box)) 1) 1)])
    (for-each (lambda (view) (views:set-point! view at)) (views:showing %box))
    (views:set-last-point! %box at)))

(define (%fill! d text at-end?)
  (%draft-text-set! d text)
  (%note-draft! d)
  (when (and (%live-box) (eq? d %shown-draft))
    (%write-in-box! text at-end?)))

(define (%forget-undo! d)
  (when (and (%live-box) (eq? d %shown-draft))
    (undo:forget! %box)))

;; A text the box was filled with is its draft's already.
(define (%box-edited b edit)
  (when (and (eq? b %box) (not (string=? (%box-text) (%draft-text %shown-draft))))
    (%draft-text-set! %shown-draft (%box-text))
    (%draft-failure-set! %shown-draft #f)
    (%note-draft! %shown-draft)))

;; What is typed before the first repository is read is for that one.
(define (%turn-box-to! d)
  (let ([before %shown-draft])
    (unless (eq? d before)
      (let ([typed (and (not (%draft-root before)) (not (%blank? (%draft-text before))) (%draft-text before))])
        (set! %shown-draft d)
        (cond
          [(and typed (%draft-root d) (not (%draft-amending d)) (%empty? d)) (%fill! d typed #t)]
          [else
           (when typed (git-commit:remember-message! typed))
           (%write-in-box! (%draft-text d) #t)])
        (undo:forget! %box)))))

(define (%wants-template? d)
  (let ([given (%draft-given d)])
    (if (or (not given) (%given-operation? given))
        (or (%blank? (%draft-text d)) (and given (string=? (%draft-text d) (%given-text given))))
        #f)))

(define (%give! d text operation?)
  (%draft-given-set! d (make-%given operation? text))
  (%note-draft! d))

;; An operation that ended takes its message with it, unless it was
;; edited.
(define (%take-back! d message)
  (let ([given (%draft-given d)])
    (when (and given (%given-operation? given) (not (equal? message (%given-text given))))
      (%draft-given-set! d #f)
      (when (and (%draft-aside d) (string=? (%aside-text (%draft-aside d)) (%given-text given)))
        (%draft-aside-set! d (make-%aside "" (%aside-arguments (%draft-aside d)))))
      (when (and (not (%draft-amending d)) (string=? (%draft-text d) (%given-text given)))
        (%fill! d "" #t))
      (%note-draft! d))))

(define (%offer! d)
  (let ([message (%changes-message %current)] [template (%changes-template %current)])
    (%take-back! d message)
    (cond
      [(%draft-amending d) (void)]
      [(and message (not (and (%draft-given d) (%given-operation? (%draft-given d)))))
       (when (%empty? d)
         (%fill! d message #f))
       (%give! d message #t)]
      [(and template (not (%draft-given d)))
       (when (%blank? (%draft-text d))
         (%fill! d template #f))
       (%give! d template #f)])))

(define (%show-in-box!)
  (when (%live-box)
    (let ([repository (%repository)])
      (when repository
        (%drop-drafts-of-gone-repositories!))
      (%set-in-box! git-mode:repository repository)
      (%turn-box-to! (if repository (%draft-of repository) (%new-draft #f)))
      (if repository
          (let ([commit (%draft-commit %shown-draft)])
            (when (and (%commit? commit) (%commit-outcome commit) (<= (%outcome-shown-by-read (%commit-outcome commit)) %reads))
              (%settle! %shown-draft commit))
            (%offer! %shown-draft))
          (%leave-box!)))))

(define (%leave-box!)
  (let ([list-view (find (lambda (v) (eq? (views:buffer v) %panel)) (layout:views))])
    (when (and list-view (eq? (views:buffer (layout:selected-view)) %box))
      (layout:select! list-view))))

(define (%set-in-box! option v)
  (buffers:with-buffer %box (call-as-owner %self (lambda () (options:set-local! option v)))))

(define (message)
  (or (%live-box)
      (begin
        (buffer)
        (set! %box (call-as-owner %self (lambda () (buffers:make "*commit message*" ""))))
        (set! %shown-draft (%new-draft #f))
        (modes:set-major-mode text:mode %box)
        (buffers:with-buffer %box
          (call-as-owner %self
            (lambda ()
              (options:set-local! layout:view-title "Commit message" buffers:revert-function refresh git-commit:mode #t message-mode #t
                                  status-line:visible #f git-commit:composer %compose layout-split:header-title %draw-title layout-split:header-actions %header-actions))))
        (%set-in-panel! git-commit:composer %compose)
        (when %current (%read!))
        %box)))

(define (%go-to-box!) (layout:select! (layout:display-buffer (message))))

;;; Making the commit

(define (%files-in-words n) (if (= n 1) "1 file" (format "~a files" n)))

(define (%operation-name sequence)
  (case (git:sequence-kind sequence) [(rebase-apply) "rebase"] [(am) "applying patches"] [else (symbol->string (git:sequence-kind sequence))]))

;; What the button says is what it does, so one value holds both.
;; Without an action the button is greyed and why is the reason.
(define-record-type %step (sealed #t) (fields label icon why action))

(define (%commit-step d label why)
  (make-%step label 'check why (lambda () (%commit-draft! d))))

(define (%refused-step label why) (make-%step label 'check why #f))

(define (%step-of d)
  (let ([commit (%draft-commit d)] [amending (%draft-amending d)])
    (cond
      [(not (%repository)) (%refused-step "Commit" "Not in a Git repository")]
      [(%commit? commit) (make-%step (%commit-label commit) 'sync "Git is running" #f)]
      [amending (%amend-step d amending)]
      [(%changes-sequence %current) => (lambda (sequence) (%operation-step d sequence))]
      [else (%commit-or-next-step d)])))

(define (%amend-step d amending)
  (let ([label (if (eq? (%amending-composition amending) 'reword) "Reword" "Amend")])
    (if (equal? (%amending-head amending) (git:status-head (%changes-status %current)))
        (%commit-step d label (string-append label " " (%amending-name amending)))
        (%refused-step label (%moved-reason amending)))))

(define (%moved-reason amending) (string-append (%amending-name amending) " is no longer the last commit. Cancel, and amend again"))

;; A rebase stopped at an edit, or a pick whose commit the user made, has
;; no commit waiting for a message, so what is there is committed first.
(define (%operation-step d sequence)
  (let* ([kind (git:sequence-kind sequence)] [label (string-append "Continue " (%operation-name sequence))]
         [conflicted (%changes-conflicted %current)])
    (cond
      [(pair? conflicted)
       (%refused-step label (string-append "Conflicts in " (%listed-in-words (map %file-path conflicted)) ". Resolve and stage first"))]
      [(eq? kind 'am) (%refused-step label "Patches are being applied. The menu of git am, w, continues")]
      [(or (eq? kind 'rebase-apply) (%changes-message %current)
           (and (null? (%changes-staged %current)) (null? (%changes-changed %current))))
       (make-%step label 'check (string-append label " on " (%branch (%changes-status %current))) (lambda () (%continue! d sequence)))]
      [else (%commit-or-next-step d)])))

(define (%commit-or-next-step d)
  (let ([staged (%changes-staged %current)] [changed (%changes-changed %current)] [on (string-append " on " (%branch (%changes-status %current)))])
    (cond
      [(and (member "--all" (%arguments-of d)) (or (pair? staged) (pair? changed)))
       (%commit-step d "Commit all" (string-append "Commit " (%files-in-words (%count-of-paths (append staged changed))) on))]
      [(pair? staged) (%commit-step d "Commit" (string-append "Commit " (%files-in-words (length staged)) on))]
      [(pair? changed)
       (%commit-step d "Commit all" (string-append "Nothing is staged. Commit " (%files-in-words (length changed)) on))]
      [(member "--allow-empty" (%arguments-of d)) (%commit-step d "Commit" (string-append "Commit" on))]
      [else (%next-step)])))

(define (%count-of-paths files)
  (let ([paths (make-hashtable equal-hash equal?)])
    (for-each (lambda (f) (hashtable-set! paths (%file-path-bytes f) #t)) files)
    (hashtable-size paths)))

(define (%next-step)
  (let* ([status (%changes-status %current)] [branch (%branch status)] [ahead (git:status-ahead status)] [behind (git:status-behind status)]
         [running (git:running (%repository))] [verb (and running (pair? (git:command-arguments running)) (car (git:command-arguments running)))])
    (define (remote-step label icon why command) (make-%step label icon why (lambda () (commands:run command))))
    (cond
      [(equal? verb "push") (make-%step "Pushing…" 'sync "Git is running" #f)]
      [(equal? verb "pull") (make-%step "Pulling…" 'sync "Git is running" #f)]
      [(> behind 0)
       (remote-step (format "Pull ~a" behind) 'repo-pull (%place-in-words status) git-remotes:pull-from-upstream)]
      [(> ahead 0) (remote-step (format "Push ~a" ahead) 'repo-push (%place-in-words status) git-remotes:push-to-upstream)]
      [(%changes-publishable? %current)
       (remote-step (string-append "Publish " branch) 'cloud-upload (%place-in-words status) git-remotes:push-to-upstream)]
      [(pair? (%files)) (%refused-step "Commit" "Only untracked files. Stage those to commit")]
      [else (%refused-step "Commit" "No changes")])))

(define (%while-asking d thunk)
  (%draft-commit-set! d 'asking)
  (let ([done! (lambda () (when (eq? (%draft-commit d) 'asking) (%draft-commit-set! d #f)))])
    (guard (c [#t (done!) (raise c)])
      (thunk)
      (done!))))

(define (%start-commit! d continues? label begin!)
  (let* ([repository (%draft-repository d)] [text (%draft-text d)] [amending (%draft-amending d)] [message (git:pending-message repository)]
         [head (git:resolve-commit repository "HEAD")])
    (when (and amending (not (equal? head (%amending-head amending))))
      (%read!)
      (error 'git-changes:commit (%moved-reason amending)))
    (let* ([commit (make-%commit text continues? label head message #f #f)]
           [command (begin! repository text (lambda (command) (%commit-ended! d commit command)))])
      (when command
        (%draft-failure-set! d #f)
        (%commit-command-set! commit command)
        (%draft-commit-set! d commit)))))

(define (%commit-draft! d)
  (let ([arguments (%arguments-of d)] [amending (%draft-amending d)])
    (if (and (%empty? d) (not amending))
        (options:with ([git-commit:composer #f])
          (commands:run git-commit:create (append (filter (lambda (a) (string=? a "--verbose")) (git-commit:arguments)) arguments)))
        (%start-commit! d #f (case (and amending (%amending-composition amending)) [(amend) "Amending…"] [(reword) "Rewording…"] [else "Committing…"])
          (lambda (repository text on-end) (git-commit:commit-message! repository text arguments on-end))))))

;; Without a text the operation's own command has git ask for one, and git
;; am's kind of rebase never does.
(define (%continue! d sequence)
  (let ([kind (git:sequence-kind sequence)])
    (cond
      [(eq? kind 'merge) (%commit-draft! d)]
      [(and (%changes-message %current) (not (%empty? d)))
       (%start-commit! d #t "Continuing…" git-sequence:continue-with-message!)]
      [(memq kind '(rebase rebase-apply)) (commands:run git-sequence:rebase-continue)]
      [else (commands:run git-sequence:sequencer-continue)])))

(define (%output-lines command)
  (let ([lines (remp %blank? (git:output-lines (string->utf8 (git:command-output command))))])
    (cond
      [(null? lines) '("Git made no commit and printed nothing")]
      [(fx> (length lines) 3) (list-head lines 3)]
      [else lines])))

;; A git commit that fails made none, whatever else moved HEAD meanwhile.
;; One that was stopped may have made it, and so may a rebase or a row of
;; picks that failed at a later step. Where nothing was left to commit
;; HEAD stays, but git holds another message.
(define (%commit-ended! d commit command)
  (let ([repository (%draft-repository d)])
    (git-mode:handle-failure! command)
    (cond
      [(eqv? (git:command-exit command) 0) (%note-outcome! d commit command #t)]
      [(and (not (git:command-canceled? command)) (string=? (car (git:command-arguments command)) "commit"))
       (%note-outcome! d commit command #f)]
      [else
       (git-mode:continue repository
         (lambda ()
           (%note-outcome! d commit command
             (not (and (equal? (%commit-head commit) (git:resolve-commit repository "HEAD"))
                       (equal? (%commit-message commit) (git:pending-message repository)))))))])))

(define (%note-outcome! d commit command message-used?)
  (%commit-outcome-set! commit
    (make-%outcome message-used? (and (not (eqv? (git:command-exit command) 0)) (not (git:command-canceled? command)) (%output-lines command))
                   (+ %reads 1)))
  (if (and (eq? d %shown-draft) (%live-panel) (%wanted?))
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (git-mode:wait-until-current %panel)
              (%wait-for-read!)
              (%settle! d commit)))))
      (%settle! d commit)))

;; The next step of a rebase or of a row of picks that stops at a conflict
;; is told by the rows and the header.
(define (%settle! d commit)
  (when (eq? (%draft-commit d) commit)
    (let ([outcome (%commit-outcome commit)])
      (%draft-commit-set! d #f)
      (when (%outcome-message-used? outcome)
        (%commit-made! d commit))
      (%draft-failure-set! d (if (and (eq? d %shown-draft) (pair? (%changes-conflicted %current))) #f (%outcome-failure outcome))))))

(define (%commit-made! d commit)
  (let ([aside (%draft-aside d)] [given (%draft-given d)])
    (when (and given (%given-operation? given))
      (%draft-given-set! d #f))
    (unless (%commit-continues? commit)
      (%draft-arguments-set! d (and aside (%aside-arguments aside))))
    (%draft-amending-set! d #f)
    (%draft-aside-set! d #f)
    (cond
      [(string=? (%draft-text d) (%commit-text commit))
       (%fill! d (if aside (%aside-text aside) (%template-text d)) #t)
       (when aside (%forget-undo! d))]
      [(and aside (not (%blank? (%aside-text aside)))) (git-commit:remember-message! (%aside-text aside))])
    (%note-draft! d)
    (%close-emptied-diffs!)))

(define (%offer-to-stop! d commit)
  (when (and (not (%commit-outcome commit)) (git-mode:confirmed? (git-mode:confirmation kill-process) "Git is making the commit.  Stop it? "))
    (let ([command (if (git:command-exit (%commit-command commit)) (git:running (%draft-repository d)) (%commit-command commit))])
      (when (and command (not (git:command-exit command)) (not (%commit-outcome commit)))
        (git:set-command-canceled! command)
        (git:stop! command)
        (ask:message "Commit stopped")))))

(commands:define-command (commit)
  "Does what the button under the message box says: commits with the message there, amends, or continues a merge, a rebase, a cherry-pick or a revert; with an empty box, opens git's message buffer beside the diff; with nothing to commit, pulls, pushes or publishes the branch. While git makes the commit, offers to stop it."
  (unless (%live-box)
    (error 'git-changes:commit "There is no message box"))
  (let* ([d %shown-draft] [commit (%draft-commit d)])
    (cond
      [(%commit? commit) (%offer-to-stop! d commit)]
      [commit (%check-no-commit! 'git-changes:commit d)]
      [else
       (%while-asking d
         (lambda ()
           (%wait-until-current!)
           (unless (eq? d %shown-draft)
             (error 'git-changes:commit "The panel went to another repository"))
           (let ([step (%step-of d)])
             (if (%step-action step)
                 ((%step-action step))
                 (error 'git-changes:commit (%step-why step))))))])))

(define (%check-no-commit! who d)
  (when (%draft-commit d)
    (error who (if (%commit? (%draft-commit d)) "Git is making a commit" "The last C-c C-c waits, for git or for an answer to its question"))))

(define (%compose repository composition arguments)
  (let ([d (%draft-of repository)])
    (%check-no-commit! 'git-changes:message d)
    (cond
      [(memq composition '(amend reword)) (%begin-amend! d repository composition arguments)]
      [(%draft-amending d) (error 'git-changes:message "The box holds a message to amend. C-c C-k brings the draft back")]
      [else
       (%draft-arguments-set! d (and (not (equal? arguments (%default-arguments))) arguments))
       (%note-draft! d)
       (if (or (%empty? d) (not (%live-box)) (not (%shown? %box))) (%go-to-box!) (%while-asking d (lambda () (%commit-draft! d))))])))

(define (%fields text)
  (let loop ([i 0] [start 0] [fields '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text start i) fields))]
      [(char=? (string-ref text i) #\nul) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) fields))]
      [else (loop (fx+ i 1) start fields)])))

(define (%head-to-amend repository composition)
  (let-values ([(head name subject body)
                (apply values (%fields (utf8->string (git:query repository '("show" "-s" "--format=%H%x00%h%x00%s%x00%B" "HEAD")))))])
    (make-%amending composition head name subject (%without-last-newlines body))))

(define (%without-last-newlines s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (char=? (string-ref s (fx- end 1)) #\newline)) (loop (fx- end 1)) (substring s 0 end))))

(define (%remember-edited-amend! d)
  (unless (or (%blank? (%draft-text d)) (string=? (%draft-text d) (%amending-message (%draft-amending d))))
    (git-commit:remember-message! (%draft-text d))))

(define (%begin-amend! d repository composition arguments)
  (let ([before (%draft-amending d)] [amending (%head-to-amend repository composition)])
    (cond
      [(not before) (%draft-aside-set! d (make-%aside (%draft-text d) (%draft-arguments d)))]
      [(not (equal? (%amending-head before) (%amending-head amending))) (%remember-edited-amend! d)])
    (%draft-arguments-set! d arguments)
    (%draft-failure-set! d #f)
    (%draft-amending-set! d amending)
    (%note-draft! d)
    (unless (and before (equal? (%amending-head before) (%amending-head amending)))
      (%fill! d (%amending-message amending) #t)
      (%forget-undo! d))
    (%go-to-box!)))

(commands:define-command (cancel)
  "Gives up the amend in the message box and brings the draft back. With no amend, empties the box and goes to the list. What was typed goes to the message history, git-commit:messages."
  (unless (%live-box)
    (error 'git-changes:cancel "There is no message box"))
  (let ([d %shown-draft])
    (%check-no-commit! 'git-changes:cancel d)
    (%draft-failure-set! d #f)
    (%note-draft! d)
    (cond
      [(%draft-amending d)
       (%remember-edited-amend! d)
       (let ([aside (%draft-aside d)])
         (%draft-amending-set! d #f)
         (%draft-aside-set! d #f)
         (%draft-arguments-set! d (%aside-arguments aside))
         (%fill! d (%aside-text aside) #t))
       (%forget-undo! d)]
      [else
       (%draft-arguments-set! d #f)
       (unless (%empty? d)
         (git-commit:remember-message! (%draft-text d))
         (%fill! d (%template-text d) #t))
       (layout:select! (layout:display-buffer %panel))])))

(commands:define-command (%drop-arguments)
  "Drops the arguments chosen in the commit menu for the commit in the message box."
  (%check-no-commit! 'git-changes:cancel %shown-draft)
  (%draft-arguments-set! %shown-draft '())
  (%note-draft! %shown-draft))

(commands:define-command (%show-commit-diff)
  "Shows the diff of what the commit in the message box will hold."
  (let* ([d %shown-draft] [repository (%repository-or-raise 'git-changes:commit)] [arguments (%arguments-of d)])
    (%display-diff!
      (lambda ()
        (git-commit:display-diff repository
          (if (or (%draft-amending d) (pair? (%changes-staged %current)) (member "--all" arguments)) arguments (cons "--all" arguments)))
        (layout:find-view (git-mode:unlocked-buffer repository git-diff:mode))))))

(commands:define-command (%show-commit-menu)
  "Shows the commit menu, or, during a merge, a rebase, a cherry-pick or a revert, the menu that continues, skips and aborts it."
  (let ([sequence (and %current (%changes-sequence %current))] [list-view (find (lambda (v) (eq? (views:buffer v) %panel)) (layout:views))])
    (%call-under-header (or list-view (views:current))
      (lambda ()
        (commands:run
          (case (and sequence (git:sequence-kind sequence))
            [(merge) git-sequence:show-merge-menu]
            [(rebase rebase-apply) git-sequence:show-rebase-menu]
            [(cherry-pick) git-sequence:show-cherry-pick-menu]
            [(revert) git-sequence:show-revert-menu]
            [else git-commit:show-menu]))))))

;;; Drawing the box

(tables:define-table message-keymap "Keys in the message box of the source-control panel.")

(modes:define-minor-mode message-mode "Whether a buffer is the source-control panel's message box." (keymap message-keymap))

;; The field and what is under it are drawn around the box's view and not
;; in it, so a click there is none in that view until it is made one.
(define %buttons
  (list (cons "commit" commit) (cons "menu" %show-commit-menu) (cons "output" git-mode:show-commands) (cons "cancel" cancel)
        (cons "drop-arguments" %drop-arguments)))

(commands:define-command (%press-button [event (keys:command-event)])
  "Runs the command of the button or the link clicked beside the message box, in the box's view."
  (let ([button (assoc (views:posn-part (keys:event-start event)) %buttons)] [view (layout:find-view %box)])
    (when (and button view)
      (views:call-with-view view (lambda () (commands:run (cdr button)))))))

(tables:define-table %button-keys)
(tables:define-table %greyed-keys)

(define (%button-mark name) (views:keymap-mark %button-keys name))

(define (%keys-of command)
  (let ([binding (find (lambda (binding) (eq? (cdr binding) command)) (apply append (map cdr (keys:bindings-in (list message-keymap)))))])
    (and binding (car binding))))

(define (%draw-link text title button)
  (haml (:a.ui-link ([role "link"] [title title] [data-tuna-at (%button-mark button)]) text)))

(define (%draw-failure d)
  (if (%draft-failure d)
      (list (haml (:div.git-changes-failure ([role "status"])
                    (:div.git-changes-output (map (lambda (line) (haml (:div.git-changes-output-line line))) (%draft-failure d)))
                    (%draw-link "Show output" "Show git's output" "output"))))
      '()))

;; --amend and what a reword adds to it are said by the note's words, and
;; a rebase or a row of picks goes on without the commit's arguments.
(define (%noted-arguments d)
  (let ([sequence (%changes-sequence %current)])
    (cond
      [(%draft-amending d) (remp (lambda (a) (member a '("--amend" "--only" "--allow-empty"))) (%draft-arguments d))]
      [(and sequence (not (eq? (git:sequence-kind sequence) 'merge)) (%changes-message %current)) '()]
      [(%draft-arguments d)]
      [(or (pair? (%changes-staged %current)) (pair? (%changes-changed %current))) (%default-arguments)]
      [else '()])))

(define (%draw-note d)
  (let* ([amending (%draft-amending d)] [arguments (%noted-arguments d)]
         [chosen (fold-right (lambda (a rest) (string-append a (if (string=? rest "") "" " ") rest)) "" arguments)]
         [text (cond
                 [amending
                  (string-append (if (eq? (%amending-composition amending) 'reword) "Rewording " "Amending ") (%amending-name amending) " "
                                 (%amending-subject amending))]
                 [(pair? arguments) "With"]
                 [else #f])])
    (if text
        (list (haml (:div.git-changes-note ([title (if (string=? chosen "") text (string-append text " " chosen))])
                      (:span.git-changes-note-text text)
                      (when (pair? arguments) (:span.git-changes-arguments chosen))
                      (if amending
                          (%draw-link "Cancel" "Bring the draft back" "cancel")
                          (%draw-link "Cancel" "Commit without these arguments" "drop-arguments")))))
        '())))

(define (%icon-text icon)
  (case icon [(sync) "↻"] [(repo-pull) "⇣"] [(repo-push) "⇡"] [(cloud-upload) "☁"] [else "✓"]))

(define (%draw-buttons d)
  (let* ([step (%step-of d)] [does? (and (%step-action step) #t)] [keys (%keys-of commit)])
    (list
      (haml (:div.git-changes-buttons
              (:button.ui-button.git-changes-commit
                ([type "button"] [tabindex "-1"] [title (if (and does? keys) (string-append (%step-why step) "  " keys) (%step-why step))]
                 [aria-disabled (if does? "false" "true")] [data-tuna-at (if does? (%button-mark "commit") (views:keymap-mark %greyed-keys))])
                (icons:icon (%step-icon step) (%icon-text (%step-icon step)))
                (:span.git-changes-step (%step-label step))
                (when (and does? keys) (:kbd keys)))
              (:button.ui-button.git-changes-commit-menu
                ([type "button"] [tabindex "-1"] [title "More ways to commit"] [aria-label "More ways to commit"]
                 [data-tuna-at (%button-mark "menu")])
                (icons:icon 'chevron-down "▾")))))))

(define (%placeholder)
  (and (string=? (%box-text) "")
       (if (%repository) (string-append "Message for " (%branch (%changes-status %current))) "Message")))

;; What other plugins draw around a view comes nested in lists.
(define (%one-list drawn) (if (html? drawn) (list drawn) (apply append (map %one-list drawn))))

(define (%draw-box draw node view client)
  (cond
    [(not (and (%live-box) (eq? (views:buffer view) %box))) (draw node view client)]
    [(and %current (not (%repository)) (%blank? (%box-text))) '()]
    [else
     (list (ui:draw-field (%one-list (draw node view client)) (%placeholder)
             (if (%repository)
                 (append (%draw-failure %shown-draft) (%draw-note %shown-draft) (%draw-buttons %shown-draft))
                 '())))]))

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
(keys:bind! message-keymap "C-c C-c" commit)
(keys:bind! message-keymap "C-RET" commit)
(keys:bind! message-keymap "C-c C-k" cancel)
(keys:remap! message-keymap git-commit:diff %show-commit-diff)
(for-each
  (lambda (keymap command)
    (keys:bind! keymap "<mouse-1>" command)
    (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<drag-mouse-1>" "<double-mouse-1>" "<double-down-mouse-1>")))
  (list %button-keys %greyed-keys) (list %press-button keys:ignore))
(tables:set! commands:command-modes commit (list mode message-mode))
(for-each (lambda (command) (tables:set! commands:command-modes command (list message-mode)))
  (list cancel %drop-arguments %show-commit-diff %show-commit-menu %press-button))
(hooks:add! buffers:after-edit %box-edited)
(advice-add! layout:draw-view-atom %draw-box)
;; Before each refresh of Git's buffers and not after each command, since
;; reading between two steps of one piece of work can fail.
(hooks:add! git-mode:before-refresh %before-refresh)
(hooks:add! files:after-save %after-save)
(hooks:add! files:directory-finders %panel-directory)
(hooks:add! keys:find-keymaps %git-keymaps 60)
(advice-add! batch-ended %end-batch)
(tables:set! web:stylesheets 'git-changes "git-changes/git-changes.css")
