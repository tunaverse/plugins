#!tuna
(import (git) (git-mode) (git-apply) (git-diff) (git-commit) (git-log) (git-remotes) (transient) (layout-split) (ui) (file-icons) (icons)
        (files) (layout) (views) (buffers) (modes) (commands) (keys) (completion) (document) (header-line) (haml) (web) (hooks) (options) (tables))

(define %self (current-owner))

(tables:define-table keymap "Keys in the source-control panel.")

(tables:define-table file-keymap "Keys on a changed file's row, looked up before git-changes:keymap.")

(tables:define-table group-keymap "Keys on a group's row, looked up before git-changes:keymap.")

(tables:define-table %stage-button-keys)
(tables:define-table %unstage-button-keys)
(tables:define-table %discard-button-keys)

(hooks:define-hook mode-hook "Called in the source-control panel as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Source Control")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(define-record-type %file
  (sealed #t)
  (fields group repository path-bytes original-path-bytes state))

(define %panel #f)

(define %followed-folder #f)

(define-record-type %shown (sealed #t) (fields repository branch))

(define %current #f)

(define (%live-panel) (and %panel (buffers:live? %panel) %panel))

(define (%repository) (let ([b (%live-panel)]) (and b (buffers:with-buffer b (git-mode:repository)))))

(define (%starts? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%repository-there? repository)
  (and (file-directory? (git:repository-root repository)) (file-directory? (git:repository-git-folder repository))))

;;; What the panel shows

(define (%of-users-windows? view)
  (let ([atom (layout:view-node view)])
    (and atom (not (layout:locked? atom)) (not (layout:dedicated? (layout:region-of atom))))))

;; files:directory gives a buffer with no folder of its own the home
;; folder, which may be a repository the user is not looking at.
(define (%current-folder)
  (let* ([view (find (lambda (v) (and (%of-users-windows? v) (views:buffer v) (not (eq? (views:buffer v) %panel)))) (layout:selection-order))]
         [b (and view (views:buffer view))])
    (and b (exists (lambda (folder-of) (folder-of b)) (hooks:entries files:directory-finders)))))

(define (%choose-repository!)
  (let ([shown (%repository)] [folder (%current-folder)])
    (set! %followed-folder folder)
    (let ([repository (or (and folder (git:find-repository folder)) (and shown (%repository-there? shown) shown))])
      ;; Two lookups may run at once, and that of a folder left since may
      ;; end last.
      (cond
        [(equal? folder %followed-folder)
         (call-as-owner %self (lambda () (options:set-local! git-mode:repository repository)))
         repository]
        [else (%choose-repository!)]))))

(define (%entry-files repository entry)
  (define (file group change)
    (make-%file group repository (git:entry-path-bytes entry)
                (and (memq change '(renamed copied)) (git:entry-original-path-bytes entry))
                (case change [(unmerged) 'conflict] [(copied) 'added] [else change])))
  (let ([index (git:entry-index entry)] [worktree (git:entry-worktree entry)])
    (if (eq? index 'unmerged)
        (list (file 'merge index))
        (append
          (if (eq? index 'unmodified) '() (list (file 'staged index)))
          (if (eq? worktree 'unmodified) '() (list (file 'changes worktree)))))))

;; A repository deleted while git reads it is no failure to report.
(define (%status repository)
  (guard (c [(and (not (cancelled? c)) (not (%repository-there? repository))) #f])
    (git:status repository)))

(define (%changed-files repository status)
  (append (apply append (map (lambda (entry) (%entry-files repository entry)) (git:status-entries status)))
          (map (lambda (path) (make-%file 'untracked repository path #f 'untracked)) (git:status-untracked status))))

(define (%branch status)
  (or (git:status-branch status)
      (let ([head (git:status-head status)]) (substring head 0 (fxmin 7 (string-length head))))))

(define %groups '((merge . "Merge") (staged . "Staged") (changes . "Changes") (untracked . "Untracked")))

(define (%group-rows files)
  (fold-right
    (lambda (group rows)
      (let ([its (filter (lambda (f) (eq? (%file-group f) (car group))) files)])
        (if (null? its) rows (cons (ui:tree-open-branch (car group) (cdr group) group-keymap its (map %file-row its)) rows))))
    '() %groups))

(define (%path f) (utf8->string (%file-path-bytes f)))

(define (%utf8? f) (equal? (%file-path-bytes f) (string->utf8 (%path f))))

;; The root keeps a mark on a file from passing to another repository's
;; file of the same path, and the bytes keep apart two names that are not
;; UTF-8.
(define (%file-key f)
  (list (%file-group f) (git:repository-root (%file-repository f)) (if (%utf8? f) (%path f) (%file-path-bytes f))))

(define (%key-above key) (and (pair? key) (car key)))

(define (%folder? path) (char=? (string-ref path (fx- (string-length path) 1)) #\/))

(define (%name+folder path)
  (let loop ([i (fx- (string-length path) (if (%folder? path) 2 1))])
    (cond
      [(fx< i 0) (values path "")]
      [(char=? (string-ref path i) #\/) (values (substring path (fx+ i 1) (string-length path)) (substring path 0 i))]
      [else (loop (fx- i 1))])))

(define (%one-line s)
  (apply string-append (map (lambda (c) (if (char=? c #\newline) "\\n" (string c))) (string->list s))))

(define (%file-row f)
  (let-values ([(name folder) (%name+folder (%path f))])
    (ui:tree-leaf (%file-key f) (%one-line name) file-keymap f)))

(define (%message-rows text) (list (ui:tree-leaf 'message text #f)))

(define (%top-rows)
  (let* ([repository (%choose-repository!)] [status (and repository (%status repository))])
    (set! %current (and status (make-%shown repository (%branch status))))
    (if status
        (let ([files (%changed-files repository status)])
          (if (null? files) (%message-rows "No changes") (%group-rows files)))
        (%message-rows "Not in a Git repository"))))

(define (%rows row) (if row (map %file-row (ui:tree-row-value row)) (%top-rows)))

;;; Drawing

;; git-mode gives a deletion no letter and no face, since a folder's
;; listing has no row for a deleted file.
(define (%letter state) (if (eq? state 'deleted) "D" (git-mode:state-letter state)))

(define (%face state) (if (eq? state 'deleted) "git-changes.deleted" (symbol->string (git-mode:state-face state))))

(define (%button keymap icon text title)
  (haml (:button.ui-button.git-changes-button ([type "button"] [tabindex "-1"] [title title] [aria-label title]
                                               [data-tuna-at (views:keymap-mark keymap)])
          (icons:icon icon text))))

(define (%draw-file f label)
  (let*-values ([(path) (values (%path f))] [(name folder) (%name+folder path)] [(original) (values (%file-original-path-bytes f))]
                [(state) (values (%file-state f))])
    (list
      (icons:icon (if (%folder? path) (file-icons:for-folder path #f) (file-icons:for-file path)))
      (haml (:div.git-changes-name ([data-face (%face state)]
                                    [title (if original (string-append (utf8->string original) " → " path) path)])
              label))
      (haml (:span.git-changes-folder (%one-line folder)))
      (haml (:span.git-changes-buttons
              (if (eq? (%file-group f) 'staged)
                  (%button %unstage-button-keys 'remove "−" "Unstage")
                  (%button %stage-button-keys 'add "+" "Stage"))
              (%button %discard-button-keys 'discard "⟲" "Discard")))
      (haml (:span.git-changes-letter ([data-face (%face state)] [title (symbol->string state)]) (%letter state))))))

(define (%draw row view label open?)
  (let ([value (ui:tree-row-value row)])
    (cond
      [(%file? value) (%draw-file value label)]
      [value (list label (haml (:span.git-changes-count (length value))))]
      [else (list label)])))

(define (show-heading view)
  (unless (views:view? view)
    (assertion-violation 'git-changes:show-heading "not a view" view))
  (and %current (%live-panel) (eq? (views:buffer view) %panel)
       (haml (:span.git-changes-heading ([title (git:repository-root (%shown-repository %current))])
               (:span.git-changes-repository (git:repository-name (%shown-repository %current))) " " (%shown-branch %current)))))

(ui:define-segment heading (show show-heading))

(define (buffer)
  (or (%live-panel)
      (begin
        (set! %panel (call-as-owner %self (lambda () (ui:make-tree " *Source Control*" %rows %draw %key-above))))
        (modes:set-major-mode mode %panel)
        (buffers:with-buffer %panel
          (call-as-owner %self
            (lambda ()
              (options:set-local! layout:view-title "Source Control")
              (hooks:add-local! completion:target-finders %file-target -20))))
        %panel)))

;;; Keeping up

(define (%refresh!) (when (%live-panel) (ui:refresh-tree! %panel)))

;; A command inside a submodule changes the state of the repository
;; around it, and git init can make one around the folder followed.
(define (%before-refresh repository)
  (let ([shown (%repository)] [root (git:repository-root repository)])
    (when (or (not shown) (%starts? root (git:repository-root shown)) (and %followed-folder (%starts? %followed-folder root)))
      (%refresh!))))

(define (%after-save b)
  (let ([shown (%repository)] [path (files:path b)])
    (when (and shown path (%starts? path (git:repository-root shown)))
      (%refresh!))))

(define (%follow!)
  (let ([list-drawn? (and (%live-panel) (views:drawn? %panel))])
    (when (or list-drawn? (%graph-drawn?))
      (let ([folder (%current-folder)])
        (unless (or (not folder) (equal? folder %followed-folder))
          (set! %followed-folder folder)
          (%refresh!)
          ;; With its own section closed the list reads nothing, and the
          ;; graph shows the repository the list has chosen.
          (unless list-drawn?
            (call-as-owner %self
              (lambda () (spawn-task (lambda (restore) (when (%live-panel) (buffers:with-buffer %panel (%choose-repository!)))))))))))))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)]) (%follow!) (%follow-graph!))
  (ended))

(define (%panel-directory b)
  (and (eq? b %panel) (let ([repository (%repository)]) (and repository (git:repository-root repository)))))

;;; Commands

(commands:define-command (show)
  "Shows the source-control panel and selects it."
  (layout:select! (layout:display-buffer (buffer))))

(define (%panel-view who)
  (let ([view (views:current)])
    (unless (and view (%live-panel) (eq? (views:buffer view) %panel))
      (error who "Not in the source-control panel"))
    view))

(define %last-task #f)

;; A key typed while git still runs for the one before it means the rows
;; that one leaves, so each command waits for the end of the one before
;; and for the panel to show what it did. Revealing the row at point
;; waits for the reads under way.
(define (%wait-until-current! view)
  (let ([before %last-task])
    (set! %last-task (current-task))
    (when (and before (not (eq? before (current-task))))
      (join-task before)))
  (git-mode:wait-until-current %panel)
  (let ([row (ui:tree-row-at view)])
    (when row (ui:reveal-tree-row! view (ui:tree-row-key row)))))

(define (%files-of who rows)
  (unless (list? rows)
    (assertion-violation who "not a list of rows" rows))
  (let ([seen (make-eq-hashtable)])
    (define (row-files row)
      (let ([value (ui:tree-row-value row)]) (cond [(%file? value) (list value)] [value value] [else '()])))
    (define (add files f)
      (if (eq-hashtable-contains? seen f) files (begin (eq-hashtable-set! seen f #t) (cons f files))))
    (let ([files (reverse (fold-left add '() (apply append (map row-files rows))))])
      (when (null? files)
        (error who "No change at point"))
      files)))

(define (%chosen-rows who)
  (let ([view (%panel-view who)] [prefix (commands:prefix-argument)])
    (%wait-until-current! view)
    (ui:tree-operation-rows view prefix)))

(define (%change! who repository change!)
  (unless (%repository-there? repository)
    (%refresh!)
    (error who (string-append (git:repository-root repository) " is no longer a repository")))
  (git-mode:call-with-failures-reported repository change!))

(define (%in-group? . groups) (lambda (f) (and (memq (%file-group f) groups) #t)))

;; Git's index holds a rename as two paths, and naming one of them would
;; stage or unstage half of it. A copy's original has a change of its own
;; or none.
(define (%paths files)
  (fold-right
    (lambda (f paths)
      (cons (%file-path-bytes f) (if (eq? (%file-state f) 'renamed) (cons (%file-original-path-bytes f) paths) paths)))
    '() files))

(commands:define-command (stage [rows (%chosen-rows 'git-changes:stage)])
  "Stages the files of ROWS, those marked, or the file or group at point."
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
  "Unstages the files of ROWS, those marked, or the file or group at point."
  (let* ([files (%files-of 'git-changes:unstage rows)] [staged (filter %in-index? files)])
    (when (null? staged)
      (error 'git-changes:unstage
             (if (for-all (%in-group? 'untracked) files) "Cannot unstage untracked changes" "Already unstaged")))
    (let ([repository (%file-repository (car staged))])
      (%change! 'git-changes:unstage repository (lambda () (git:unstage repository (%paths staged)))))))

;; The unstaged side goes first, so a file on both sides matches the
;; index by the time its staged change is reversed.
(commands:define-command (discard [rows (%chosen-rows 'git-changes:discard)])
  "Discards the changes of the files of ROWS, those marked, or the file or group at point, asking once for each kind of discard."
  (let* ([files (%files-of 'git-changes:discard rows)] [repository (%file-repository (car files))])
    (%change! 'git-changes:discard repository
      (lambda ()
        (for-each
          (lambda (side its)
            (unless (null? its)
              (git-apply:discard-files repository side (map %file-path-bytes its))))
          '(untracked unstaged staged)
          (list (filter (%in-group? 'untracked) files) (filter (%in-group? 'merge 'changes) files) (filter (%in-group? 'staged) files)))))))

(define (%repository-or-raise who)
  (or (%repository) (error who "Not in a Git repository")))

(define (%group-shown? group) (exists (lambda (row) (eq? (ui:tree-row-key row) group)) (ui:tree-rows %panel)))

(commands:define-command (stage-all [untracked (commands:prefix-argument)])
  "Stages every change to tracked files, and with C-u untracked files too, asking first when something is staged."
  (%wait-until-current! (%panel-view 'git-changes:stage-all))
  (let ([repository (%repository-or-raise 'git-changes:stage-all)])
    (unless (or (%group-shown? 'merge) (%group-shown? 'changes) (and untracked (%group-shown? 'untracked)))
      (error 'git-changes:stage-all "Nothing to stage"))
    (when (%group-shown? 'staged)
      (git-mode:confirm (git-mode:confirmation stage-all-changes) "Stage all changes? "))
    (%change! 'git-changes:stage-all repository
      (lambda () (if untracked (git:stage-all repository #f) (git:stage-tracked repository #f))))))

(commands:define-command (unstage-all)
  "Unstages everything, asking first when there are also unstaged or untracked changes."
  (%wait-until-current! (%panel-view 'git-changes:unstage-all))
  (let ([repository (%repository-or-raise 'git-changes:unstage-all)])
    (unless (%group-shown? 'staged)
      (error 'git-changes:unstage-all "Nothing to unstage"))
    (when (exists %group-shown? '(merge changes untracked))
      (git-mode:confirm (git-mode:confirmation unstage-all-changes) "Unstage all changes? "))
    (%change! 'git-changes:unstage-all repository (lambda () (git:unstage repository #f)))))

;; A click names its row whatever the keys before it did.
(define (%chosen-row who)
  (unless (keys:event? (keys:command-event))
    (%wait-until-current! (%panel-view who)))
  (ui:chosen-tree-row))

(define (%chosen-file who row)
  (let ([f (ui:tree-row-value row)])
    (unless (%file? f)
      (error who "No file at point"))
    ;; Files are opened, and git is given paths, by strings, which a name
    ;; that is not UTF-8 does not survive.
    (unless (%utf8? f)
      (error who (string-append "\"" (%path f) "\" has a name that is not UTF-8")))
    f))

(define (%absolute-path f) (string-append (git:repository-root (%file-repository f)) (%path f)))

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
      (error who (string-append "\"" (%path f) "\" is not in the working tree")))
    (files:visit path)))

(define (%diff f)
  (let ([paths (append (let ([original (%file-original-path-bytes f)]) (if original (list (utf8->string original)) '())) (list (%path f)))])
    (git-diff:show (%file-repository f)
                   (if (eq? (%file-group f) 'staged) (git-diff:staged-spec #f paths) (git-diff:unstaged-spec paths))
                   (git:diff-arguments))))

(commands:define-command (show-diff [row (%chosen-row 'git-changes:show-diff)])
  "Shows the staged or unstaged changes, as its group says, of the file at point or clicked, or an untracked or conflicted file itself, in another view, leaving the panel selected."
  (let* ([f (%chosen-file 'git-changes:show-diff row)]
         [b (if (memq (%file-group f) '(merge untracked)) (%visit 'git-changes:show-diff f) (%diff f))])
    (layout:display-buffer b layout:use-other-view)))

(commands:define-command (find-file [row (%chosen-row 'git-changes:find-file)])
  "Opens the file at point or clicked."
  (layout:switch-to-buffer (%visit 'git-changes:find-file (%chosen-file 'git-changes:find-file row))))

(commands:define-command (%stage-clicked [row (ui:chosen-tree-row)])
  "Stages the file whose button was clicked."
  (stage (list row)))

(commands:define-command (%unstage-clicked [row (ui:chosen-tree-row)])
  "Unstages the file whose button was clicked."
  (unstage (list row)))

(commands:define-command (%discard-clicked [row (ui:chosen-tree-row)])
  "Discards the changes of the file whose button was clicked, asking first."
  (discard (list row)))

;;; The graph

(options:define-option graph-revisions '("HEAD" "@{upstream}") (lambda (v) (and (list? v) (for-all string? v)))
  "The revisions whose commits git-changes:graph shows; one that names no commit is left out."
  (lambda (v) (when (%live-graph) (%show-in-graph! (%repository)))))

(tables:define-table %graph-keymap)

(modes:define-minor-mode %graph-mode "Whether a buffer is the source-control panel's graph." (keymap %graph-keymap))

(define %graph #f)

(define (%live-graph) (and %graph (buffers:live? %graph) %graph))

(define (%graph-drawn?) (and (%live-graph) (views:drawn? %graph)))

(define (%show-in-graph! repository) (git-log:show-in! %graph repository (graph-revisions)))

(define (%follow-graph!)
  (when (and (%live-graph) (%live-panel))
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
  (let ([view (views:current)])
    (if (keys:event? (keys:command-event))
        (transient:call-at view (or (views:edges-start (views:edges view (web:current-client))) (views:point view)) (lambda () (commands:run command)))
        (commands:run command))))

(commands:define-command (%fetch) "Shows the fetch menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:fetch))

(commands:define-command (%pull) "Shows the pull menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:pull))

(commands:define-command (%push) "Shows the push menu, under the graph's header when run from its button there." (%show-at-header! git-remotes:push))

(ui:define-action %fetch-action (title "Fetch") (icon 'repo-fetch "↓") (command %fetch))
(ui:define-action %pull-action (title "Pull") (icon 'repo-pull "⇣") (command %pull))
(ui:define-action %push-action (title "Push") (icon 'repo-push "⇡") (command %push))

;; With both sections closed nothing follows the user, so the graph may be
;; of a repository he has left.
(define (%graph-actions view)
  (if (layout-split:collapsed? (layout:view-node view)) '() (list %fetch-action %pull-action %push-action)))

(for-each (lambda (from to) (keys:remap! %graph-keymap from to))
  (list git-remotes:fetch git-remotes:pull git-remotes:push) (list %fetch %pull %push))
(for-each (lambda (command) (tables:set! commands:command-modes command (list git-log:panel-mode))) (list %fetch %pull %push))

(for-each
  (lambda (button-keys command)
    (keys:bind! button-keys "<mouse-1>" command)
    (for-each (lambda (key) (keys:bind! button-keys key keys:ignore))
              '("<down-mouse-1>" "<drag-mouse-1>" "<double-mouse-1>" "<double-down-mouse-1>")))
  (list %stage-button-keys %unstage-button-keys %discard-button-keys)
  (list %stage-clicked %unstage-clicked %discard-clicked))
(keys:bind! file-keymap "RET" show-diff)
(keys:bind! file-keymap "<mouse-1>" show-diff)
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "s" stage) (cons "u" unstage) (cons "k" discard) (cons "S" stage-all) (cons "U" unstage-all)
        (cons "o" find-file) (cons "c" git-commit:show-menu) (cons "$" git-mode:show-commands)))
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list stage unstage discard stage-all unstage-all show-diff find-file %stage-clicked %unstage-clicked %discard-clicked))
;; Before each refresh of Git's buffers and not after each command, since
;; reading between two steps of one piece of work can fail.
(hooks:add! git-mode:before-refresh %before-refresh)
(hooks:add! files:after-save %after-save)
(hooks:add! files:directory-finders %panel-directory)
(advice-add! batch-ended %end-batch)
(tables:set! header-line:segments heading 50)
(tables:set! web:stylesheets 'git-changes "git-changes/git-changes.css")
