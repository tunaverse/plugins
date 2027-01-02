#!tuna
(source plugins (git "https://github.com/tunaverse/plugins"))
(source kernel (git "https://github.com/tunaverse/kernel"))
(import (tuna) (tables))

;;; Core
(use-plugin jobs)
(use-plugin document)
(use-plugin commands)
(use-plugin buffers)
(use-plugin web)
(use-plugin keys)
(use-plugin ending)
(use-plugin faces)
(use-plugin views)
(use-plugin modes)
(use-plugin processes)
(use-plugin files)

;;; Display
(use-plugin design-tokens)
(use-plugin inter)
(use-plugin jetbrains-mono)
(use-plugin icons)
(use-plugin codicons)
(use-plugin material-icons)
(use-plugin ui)
(use-plugin layout)
(use-plugin layout-split)
(use-plugin layout-tabs)
(use-plugin layout-float)
(use-plugin map)
(use-plugin echo-area)
(use-plugin status-bar)
(use-plugin connection
  (config
    (tables:set! status-bar:segments connection:status (status-bar:right 30))))
(use-plugin mode-icons)
(use-plugin status-line)
(use-plugin title-bar)
(use-plugin key-bar
  (config
    (tables:set! status-bar:segments key-bar:toggle (status-bar:right 40))))
(use-plugin repeat)
(use-plugin transient)
(use-plugin browse-url)

;;; Editing
(use-plugin kill-ring)
(use-plugin undo)
(use-plugin undo-log)
(use-plugin syntax)
(use-plugin indentation)
(use-plugin jump-history)
(use-plugin editing)
(use-plugin clipboard)
(use-plugin scratch)
(use-plugin command-line)

;;; Completion
(use-plugin minibuffer)
(use-plugin completion)
(use-plugin completion-list)
(use-plugin completion-popup)
(use-plugin completion-popup-docs)
(use-plugin completion-annotations)
(use-plugin file-picker)
(use-plugin buffer-picker)
(use-plugin command-picker)
(use-plugin dabbrev)
(use-plugin actions)

;;; Search
(use-plugin isearch)
(use-plugin replace)
(use-plugin occur)
(use-plugin line-picker)
(use-plugin grep)

;;; Navigation
(use-plugin recent-views)
(use-plugin flash)
(use-plugin outline-picker)
(use-plugin outline-list)
(use-plugin layout-tree
  (config
    (buffers:with-buffer (layout-tree:buffer "Windows")
      (options:set-local! layout-tree:root layout-tree:windows))))
(use-plugin file-tree)
(use-plugin syntax-tree-panel)
(use-plugin sidebar
  (config
    (sidebar:add! "Explorer" 'files file-tree:buffer (sidebar:collapsed outline-list:buffer))
    (sidebar:add! "Windows" 'layout (lambda () (layout-tree:buffer "Windows")))))
(use-plugin breadcrumb
  (config
    (tables:set! status-line:segments breadcrumb:path (status-line:left 40))))

;;; Files
(use-plugin auto-mode)
(use-plugin auto-revert)
(use-plugin save-place)
(use-plugin persist-text-scale)
(use-plugin editorconfig)
(use-plugin file-icons)
(use-plugin file-operations)
(use-plugin dired)
(use-plugin remote)
(use-plugin denote
  (config
    ;; Notes go to ~/Documents/notes/ unless denote/notes:folders says otherwise.
    (keys:bind! keys:global "C-c n" denote:keymap)
    (sidebar:add! "Links" 'references denote/panel:buffer)
    (options:set! buffer-picker:sources (append (buffer-picker:sources) (list denote/picker:buffer-source)))))

;;; Processes
(use-plugin ansi-colors)
(use-plugin runs
  (config
    (tables:set! status-bar:segments runs:going (status-bar:right 10))))
(use-plugin shell-commands)
(use-plugin terminal)
(use-plugin project-commands)
(use-plugin server)
(use-plugin proced)
(use-plugin top)
(use-plugin database
  (config
    (sidebar:add! "Databases" 'database database/tree:buffer)))

;;; Programming
(use-plugin prog)
(use-plugin text)
(use-plugin treesit)
(use-plugin show-paren)
(use-plugin electric-pair)
(use-plugin strict-balance)
(use-plugin rainbow-delimiters)

;;; Languages
;; Before the languages, so a language's config clause can start it in its mode hook.
(use-plugin lsp)
(use-plugin treesit-install)
(use-plugin c)
(use-plugin clojure)
(use-plugin cpp)
(use-plugin css)
(use-plugin d2)
(use-plugin diff-mode)
(use-plugin dingo)
(use-plugin djot)
(use-plugin dockerfile)
(use-plugin dotenv)
(use-plugin dust)
(use-plugin emacs-lisp)
(use-plugin fish)
(use-plugin gitattributes)
(use-plugin gitignore)
(use-plugin go)
(use-plugin hcl)
(use-plugin html)
(use-plugin ini)
(use-plugin ion
  (config
    ;; (options:set! ion:program '("/opt/ion/bin/ion"))
    (hooks:add! ion:mode-hook lsp:ensure)))
(use-plugin javascript)
(use-plugin json-language)
(use-plugin kdl)
(use-plugin lua)
(use-plugin makefile)
(use-plugin rich-text)
(use-plugin markdown
  (config
    (hooks:add! markdown:mode-hook lsp:ensure)))
(use-plugin markdown-completion)
(use-plugin nix)
(use-plugin org)
(use-plugin python)
(use-plugin racket)
(use-plugin ron)
(use-plugin rust)
(use-plugin scribble)
(use-plugin sql)
(use-plugin ssh-config)
(use-plugin swift)
(use-plugin templ)
(use-plugin toml)
(use-plugin typescript)
(use-plugin typst)
(use-plugin xml)
(use-plugin yaml)
(use-plugin zig)

;;; Scheme
(use-plugin chez-scheme)
(use-plugin chez-scheme-completion)
(use-plugin eval)
(use-plugin profiler-commands)
(use-plugin profiler-report)

;;; Help
(use-plugin lossage)
(use-plugin help)
(use-plugin which-key)
(use-plugin exit-errors)
(use-plugin plugin-commands)

;;; Code tools
(use-plugin docs-at-point)
(use-plugin docs-at-point-display)
(use-plugin diagnostics)
(use-plugin diagnostics-list)
(use-plugin diagnostic-picker)
(use-plugin xref)
(use-plugin xref-picker)
(use-plugin stardust
  (config
    ;; (options:set! stardust:program '("/opt/stardust/bin/stardust"))
    ))

;;; Git
(use-plugin git-status)
(use-plugin git-commit)
(use-plugin git-changes
  (config
    (sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer) (sidebar:collapsed git-changes:graph))))
(use-plugin git-remotes)
(use-plugin git-blame)
(use-plugin git-dired)
(use-plugin git-file-tree)
(use-plugin git-sequence)
(use-plugin git-stash)
(use-plugin git-tags)
(use-plugin git-notes)
(use-plugin git-patches)
(use-plugin git-links)
(use-plugin git-worktrees)
(use-plugin git-submodules)
(use-plugin git-bisect)
(use-plugin git-subtree)
(use-plugin git-sparse-checkout)
(use-plugin git-ignore)
(use-plugin git-clone)
(use-plugin git-forge)
(use-plugin difftastic)
(use-plugin askpass)

;;; Mail
(use-plugin mail
  (config
    ;; M-x mail, then a, adds an account.
    (sidebar:add! "Mail" 'mail mail/folders:buffer)
    ;; Turning to a mail buffer from another opens the panel.
    (hooks:add! mail:entered mail:show-folders)))

;;; Calendar
(use-plugin calendar
  (config
    ;; M-x calendar:accounts adds an account.
    (sidebar:add! "Calendar" 'calendar calendar/panel:buffer)))

;;; Workouts
(use-plugin activities)
(use-plugin activities-fit)
(use-plugin activities-gpx)
(use-plugin activities-tcx)
(use-plugin activities-garmin)
(use-plugin training)
;; Plans routes to hike or ride; it asks before it downloads anything.
(use-plugin routes)
;; Health data from your phone: M-x health:pair-phone, then M-x health:show.
(use-plugin health)
(use-plugin health-life-dashboard)
;; Homes for sale in Spokane, with what you decide about them: M-x houses.
(use-plugin houses)

;;; Chats
(use-plugin pi)
(use-plugin chai)
(use-plugin chat)
(use-plugin terminal-agents)
(use-plugin agent-picker)
(use-plugin agent-list
  (config
    (sidebar:add! "Agents" 'robot agent-list:buffer)
    (tables:set! status-bar:segments agent-list:attention (status-bar:right 20))))
(use-plugin acp)
;; M-x automations: prompts to Pi and commands that run at set times.
(use-plugin automation-list)

;;; Voice
(use-plugin voice)
(use-plugin voice-dictation)
