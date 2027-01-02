#!tuna
(import (tuna) (test) (test-runner)
        (acp) (actions) (activities) (activities-fit) (activities-garmin) (activities-gpx) (activities-tcx) (agent-list) (agent-picker) (agents) (ansi-colors) (ask)
        (askpass) (at-syntax) (auto-mode) (auto-revert) (automation-list) (automations) (breadcrumb) (brouter) (browse-url) (buffer-picker) (buffers) (c) (calendar)
        (chai) (chat) (chez-scheme) (chez-scheme-completion)
        (clipboard) (clojure) (codicons) (command-line) (command-picker) (commands) (comment) (comment-syntax)
        (commit-graph) (compilation-errors) (completion) (completion-annotations) (completion-list)
        (completion-popup) (completion-popup-docs) (conflicts) (connection) (cpp) (css) (d2) (dabbrev) (database) (dates) (denote)
        (design-tokens) (diagnostic-picker) (diagnostics) (diagnostics-list) (diff) (diff-gutter) (diff-mode)
        (diff-sections) (difftastic) (dingo) (dired) (djot) (dockerfile) (docs-at-point) (docs-at-point-display) (document) (dotenv)
        (downloads) (dust) (echo-area) (editing) (editorconfig) (electric-pair) (emacs-lisp) (ending) (eval) (exit-errors) (faces)
        (file-icons) (file-operations) (file-picker) (file-tree) (file-watch) (files) (fira-code) (fira-sans) (fish) (flash)
        (folding) (forges) (geist) (geist-mono) (git) (git-apply) (git-bisect) (git-blame) (git-branches)
        (git-changes) (git-clone) (git-commit) (git-diff) (git-dired) (git-file) (git-file-tree) (git-forge) (git-ignore)
        (git-links) (git-log) (git-mode) (git-notes) (git-patches) (git-remotes) (git-sequence) (git-sparse-checkout)
        (git-stash) (git-status) (git-submodules) (git-subtree) (git-tags) (git-worktrees) (gitattributes) (gitignore)
        (go) (grep) (hcl) (header-line) (health) (health-life-dashboard) (help) (hooks) (houses) (html) (icons) (indentation) (ini) (inter) (ion) (isearch)
        (javascript) (jetbrains-mono) (jobs) (json-language) (jsonrpc) (jump-history) (kdl) (key-bar) (keys) (kill-ring)
        (languages) (layout) (layout-float) (layout-split) (layout-tabs) (layout-tree) (lilex) (line-picker) (lisp-indentation) (lossage)
        (lsp) (lua) (lucide) (machine) (mail) (makefile) (map) (markdown) (markdown-completion) (material-icons) (metrics)
        (minibuffer) (mode-icons) (modes) (modus) (native) (next-error) (nix) (occur) (on-thread) (options) (org) (outline)
        (outline-list) (outline-picker) (owned) (paths) (persist-text-scale) (pi) (plain-data)
        (plex-sans) (plugin-commands) (proced) (processes) (profiler) (profiler-commands) (profiler-report) (prog)
        (program-requests) (project-commands) (projects) (pulse) (python) (racket) (rainbow-delimiters) (recent-views) (remote)
        (repeat) (replace) (rich-text) (ron) (routes) (runs) (rust) (sampler) (save-place) (saved) (scopes) (scratch) (scribble) (search)
        (sensors)
        (server) (sexp) (sh-script) (shell-commands) (show-paren) (sidebar) (sql) (ssh-config) (stardust)
        (status-bar) (status-line) (strict-balance) (swift) (syntax) (syntax-highlighting) (syntax-tree) (syntax-tree-panel)
        (system-processes) (tables) (templ) (terminal) (terminal-agents) (text) (timers) (timings) (title-bar) (toml) (top) (training)
        (transient) (treesit) (treesit-install) (typescript) (typst) (ui) (undo) (undo-log) (views) (voice)
        (voice-dictation) (web) (which-key) (with-editor) (xml) (xref) (xref-picker) (yaml) (zig))

(test "every plugin is loaded here, but for those that serve tests and console, which reads this Tuna's input"
  (let ([loaded (map car (filter (lambda (spec) (and (pair? spec) (null? (cdr spec))))
                                 (cdr (call-with-input-file (string-append (path-parent (test-runner:plugins-folder)) "/tests/previews.ss")
                                        (lambda (p) (get-line p) (read p))))))]
        [folder (test-runner:plugins-folder)])
    (check-equal? '(console test-browser test-pi test-remote test-user)
      (filter (lambda (plugin) (and (file-exists? (format "~a/~a/src/~a.sls" folder plugin plugin)) (not (memq plugin loaded))))
              (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (map string->symbol (directory-list folder)))))))

(define looked-at '("<up>" "<down>" "<left>" "<right>" "DEL" "<delete>" "<printing-char>" "n" "p"))

(define tables (vector->list (let-values ([(names tables) (eval-in-module '(hashtable-entries %tables) '(tables))]) tables)))

;; A keymap bound under a key is read only for the keys after it.
(define prefix-keymaps
  (apply append (map (lambda (t) (map cdr (filter (lambda (entry) (and (string? (car entry)) (tables:table? (cdr entry)))) (tables:entries t)))) tables)))

(define (kind-listed? command) (not (eq? (tables:ref views:previews command 'none) 'none)))

;; What a keymap binds itself to one of the keys, all of which show at
;; once by the global keymap, and does not say how to show. A command
;; that keys:remap! puts in the place of another shows as that does.
(define found
  (fold-left
    (lambda (acc keymap)
      (fold-left
        (lambda (acc entry)
          (if (and (string? (car entry)) (commands:command? (cdr entry)) (member (car entry) looked-at) (not (kind-listed? (cdr entry))))
              (let ([name (commands:command-name (cdr entry))])
                (if (assq name acc) acc (cons (list name (tables:owner keymap (car entry)) (tables:name keymap) (car entry)) acc)))
              acc))
        acc (tables:entries keymap)))
    '() (remp (lambda (t) (memq t prefix-keymaps)) tables)))

(define waiting
  '(("It answers, picks or searches: the character typed is no text."
     minibuffer:%reject-y-or-n-answer minibuffer:answer-no minibuffer:answer-multiple-choice chat/questions:answer-by-key transient:press
     chat/tree:search-typed isearch:printing-char isearch:delete-char flash:type flash:delete-char completion:narrow completion:widen replace:skip calendar:%page-n)
    ("It asks a question."
     mail:change-password denote:new routes:name-point)
    ("The program in the terminal shows what it makes of the key."
     terminal:send-key)
    ("It changes which buffer or part is shown or selected."
     layout:history-back layout:history-forward layout:previous-buffer layout:next-buffer
     layout:select-parent layout:select-child layout:select-previous layout:select-next git-file:next-blob git-file:previous-blob)
    ("It scrolls, or shows another view what the row stands for, as well as any move."
     views:scroll-down git-blame:show-or-scroll-down git-diff:show-or-scroll-down git-sequence:todo-show-or-scroll-down
     git-stash:show-or-scroll-down compilation-errors:show-next-error compilation-errors:show-previous-error
     diagnostics-list:next-diagnostic diagnostics-list:previous-diagnostic occur:show-next occur:show-previous
     outline-list:next-entry outline-list:previous-entry next-error:next-error next-error:previous-error
     houses:next-home houses:previous-home)
    ("It goes to a place only the text's structure tells, often one not drawn."
     chat:next-message chat:previous-message mail:next-message mail:previous-message conflicts:next conflicts:previous conflicts:merge-next conflicts:merge-previous
     diff-mode:hunk-next diff-mode:hunk-previous git-blame:next-chunk git-blame:previous-chunk
     git-mode:next-reference git-mode:previous-reference sexp:forward-list sexp:backward-list
     activities-garmin:%next activities-garmin:%previous
     calendar:previous-day calendar:next-day calendar:previous-event calendar:next-event calendar:previous-in-day calendar:next-in-day)
    ("It changes the buffer or a row's mark."
     diff-gutter:revert-hunk editing:indent-rigidly-left editing:indent-rigidly-right
     dired:unmark-backward proced:unmark-backward ui:tree-unmark-backward denote/list:unmark-backward calendar:delete training:give-effort)
    ("It opens or closes a branch, whose rows only Tuna has, or selects a row of a list, which is no text to put a cursor in."
     ui:tree-expand ui:tree-collapse ui:next-row ui:previous-row top:next-process top:previous-process top:previous-page
     calendar:%next-row calendar:%previous-row training:next-row training:previous-row health:next-strip health:previous-strip
     routes:next-point routes:previous-point routes:find-next routes:find-previous)
    ("It marks a place on a drawing, which has no text."
     activities:cursor-forward activities:cursor-backward activities:next-lap activities:previous-lap
     training:cursor-forward training:cursor-backward)
    ("It goes to a cell, a field or a choice, whose extent only Tuna has."
     database/moving:next-cell database/moving:previous-cell database/moving:next-row database/moving:previous-row
     database/row:next-field database/row:previous-field database/row:act-on-rows database/arranging:next-choice database/arranging:previous-choice
     database/structure:next-line database/structure:previous-line
     database/editing:previous-choice database/editing:next-choice database/editing:move-left database/editing:move-right
     database/editing:forward-delete database/editing:backward-delete houses:column-left houses:column-right)))

(define (by-name names) (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) names))

(test "what waits for Tuna on the arrows, DEL, Delete, a character, n and p is known: another command there is one to give a kind in views:previews, or to list here with the reason it waits"
  (let ([known (apply append (map cdr waiting))])
    (check-equal? '() (remp (lambda (f) (memq (car f) known)) found))
    (check-equal? '() (by-name (remp (lambda (name) (assq name found)) known)))))
