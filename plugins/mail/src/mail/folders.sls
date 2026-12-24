#!tuna
(plugin (mail folders))
(import (buffers) (views) (modes) (ui) (layout) (commands) (plugins) (hooks) (options) (tables) (web) (haml)
        (mail store) (mail send) (mail refresher) (mail list) (mail compose) (only (mail html) clean-text))

(define %self (current-owner))

(tables:define-table keymap "Keys in the panel of mail's lists.")

(tables:define-table row-keymap "Keys and clicks on a list's row in the panel of mail's lists, looked up before mail/folders:keymap.")

(hooks:define-hook mode-hook "Called in the panel of mail's lists when its mode is set.")

(modes:define-major-mode mode (parent ui:tree-mode) (lighter "Mail") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%rows row)
  (map (lambda (entry) (ui:tree-leaf (car entry) (clean-text (mail/list:saved-search-name (cdr entry))) row-keymap (cdr entry)))
       (tables:entries mail/list:saved-searches)))

;; A draft is read by who wrote it, so a count of the unread ones would say
;; nothing.
(define (%draft-list? search) (eq? search mail/list:drafts))

;; Opening the list says why it cannot be read.
(define (%count search)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) 0])
    (let* ([query (mail/list:saved-search-query search)] [query (if (procedure? query) (query) query)] [hidden? (mail/list:saved-search-hidden? search)])
      (cond
        [(%draft-list? search) (+ (length (mail/send:items)) (length (mail/compose:drafts)) (mail/store:count query hidden?))]
        [else (mail/store:count (if (string=? query "*") "tag:unread" (format "tag:unread and (~a)" query)) hidden?)]))))

(define (%count-title search n) (if (%draft-list? search) (format "~:d draft~a" n (if (= n 1) "" "s")) (format "~:d unread" n)))

(define %selected-list #f)

(define (%selected? search) (and %selected-list (eq? (mail/list:open-buffer search) %selected-list)))

(define %counts '())

(define (%draw-row row view label open?)
  (let* ([found (assoc (ui:tree-row-key row) %counts)] [count (if found (cdr found) 0)])
    (cons (haml (:div.mail-folder ([aria-current (and (%selected? (ui:tree-row-value row)) "true")]) label))
          (if (fx= count 0)
              '()
              (list (haml (:span.mail-folder-unread ([title (%count-title (ui:tree-row-value row) count)]) (format "~:d" count))))))))

(define %panel #f)

(define (%live-panel) (and %panel (buffers:live? %panel) %panel))

(define (%read!)
  (when (%live-panel)
    (ui:set-tree-rows! %panel #f (%rows #f))
    (set! %counts (map (lambda (entry) (cons (car entry) (%count (cdr entry)))) (tables:entries mail/list:saved-searches)))))

(define %refresher (mail/refresher:make %self %read!))

(commands:define-command (%refresh)
  "Counts the unread messages of every list, and the drafts, again."
  (mail/refresher:request! %refresher))

;; Each count is a run of notmuch, which a panel out of sight can wait for.
(define %behind? #t)

(define (%catch-up!)
  (when (and %behind? (%live-panel) (views:drawn? %panel))
    (set! %behind? #f)
    (%refresh)))

(define (%note-change!)
  (set! %behind? #t)
  (%catch-up!))

(define (%make-panel!)
  (let ([b (ui:make-tree " *mail folders*" %rows %draw-row (lambda (key) #f))])
    (modes:set-major-mode mode b)
    (buffers:with-buffer b (options:set-local! layout:view-title "Mail" buffers:revert-function %refresh))
    (ui:set-tree-rows! b #f (%rows #f))
    b))

(define (buffer)
  (unless (%live-panel) (set! %panel (call-as-owner %self %make-panel!)))
  %panel)

(define (chosen-search) (ui:tree-row-value (ui:chosen-tree-row)))

;; Scrolling the panel moves its point, so a view is taken to the marked
;; row once, or it could not be scrolled while mail is read.
(define %views-taken '())

(define (select! list-buffer)
  (unless (buffers:buffer? list-buffer) (assertion-violation 'mail/folders:select! "not a buffer" list-buffer))
  (unless (eq? list-buffer %selected-list)
    (set! %selected-list list-buffer)
    (set! %views-taken '()))
  (let* ([b (%live-panel)] [showing (if b (views:showing b) '())] [to-take (remp (lambda (view) (memq view %views-taken)) showing)]
         [row (and (pair? to-take) (find (lambda (row) (%selected? (ui:tree-row-value row))) (ui:tree-rows b)))])
    (set! %views-taken (if row showing (remp (lambda (view) (memq view to-take)) showing)))
    (when row
      (for-each (lambda (view) (ui:reveal-tree-row! view (ui:tree-row-key row))) to-take))))

(tables:set! commands:command-modes %refresh (list mode))
(for-each (lambda (hook) (hooks:add! hook %note-change!)) (list mail/store:changed mail/send:changed mail/compose:changed))
(hooks:add! views:drawn-ranges-changed (lambda (view b) (%catch-up!)))
;; init.ss may place the panel before it names the accounts and the
;; user's own lists.
(advice-add! plugins:configuration-loaded (lambda (next) (next) (%note-change!)))
(tables:set! web:stylesheets 'mail-folders "folders.css")
