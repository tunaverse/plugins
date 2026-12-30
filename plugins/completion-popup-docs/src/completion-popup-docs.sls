#!tuna
(plugin completion-popup-docs)
(import (completion) (completion-popup) (markdown) (rich-text) (syntax-highlighting) (layout) (layout-float) (buffers)
        (document) (views) (modes) (commands) (keys) (editing) (ask) (web) (haml) (hooks) (options) (tables) (timers))

(define %self (current-owner))

(options:define-option shown? #t boolean?
  "Whether the selected suggestion's documentation shows beside the popup by itself; completion-popup-docs:toggle turns it on or off for the session at point.")

(options:define-option delay 0.5 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds the selection rests before its documentation is asked for and shown.")

(tables:define-table mode-keymap "Keys in the documentation's buffer. Its view is never selected, so keys reach it only as mouse keys, as on a link.")

(hooks:define-hook mode-hook "Called with the documentation's buffer current when its mode is set.")

(modes:define-major-mode mode
  (parent modes:special)
  (lighter "Completion docs")
  (keymap mode-keymap)
  (hook mode-hook)
  (plugin-only #t))

(define (%draw-page node view) (haml (:div.completion-popup-docs (views:draw-children view node))))

(buffers:define-kind %page (content nodes) (draw %draw-page))

(define %buffer #f)

(define (%docs-buffer)
  (unless (and %buffer (buffers:live? %buffer))
    (let ([b (or (buffers:find " *Completion docs*") (buffers:make " *Completion docs*" (%page '())))])
      (modes:set-major-mode mode b)
      (set! %buffer b)))
  %buffer)

;; One session at point is shown at a time. The record lasts as long as
;; the session, so what completion-popup-docs:toggle chose does too.
(define-record-type %panel
  (sealed #t)
  (fields session (mutable on?) (mutable match) (mutable task) (mutable view-id)))

(define %current #f)

(define (%panel-of s) (and %current (eq? (%panel-session %current) s) %current))

(define (%cancel-ask! p)
  (let ([t (%panel-task p)])
    (when t
      (%panel-task-set! p #f)
      (unless (eq? (task-state t) 'done) (cancel-task t)))))

;; layout-float drops the panel's view once it removes it, as when the
;; completed text's view goes, so it is kept by number.
(define (%view-of p)
  (let* ([id (%panel-view-id p)] [v (and id (views:find id))])
    (and v (layout:popup-node v) v)))

(define (%close! p)
  (let ([v (%view-of p)])
    (%panel-view-id-set! p #f)
    (when v (layout-float:close! v))))

(define (%place! p)
  (let ([s (%panel-session p)])
    (call-as-owner %self
      (lambda ()
        (%panel-view-id-set! p
          (views:id (layout-float:show-at! (completion:session-view s) (completion:session-start s) (%docs-buffer)
                                           'content 'content)))))))

(define (%blank? text) (for-all char-whitespace? (string->list text)))

;; Read as Markdown, plain text would lose its line breaks and the
;; indentation a docstring makes its lists with.
(define (%blocks found)
  (cond
    [(not found) '()]
    [(pair? found) (markdown:blocks (cdr found))]
    [(%blank? found) '()]
    [else (list (rich-text:paragraph '() (string-append found "\n")))]))

(define (%show! p found)
  (let ([blocks (%blocks found)])
    (if (or (null? blocks) (not (completion-popup:shown-view (%panel-session p))))
        (%close! p)
        (let* ([b (%docs-buffer)] [doc (buffers:document b)])
          (buffers:splice! b 0 (document:length doc) (document:from-datum (apply %page '() blocks)))
          (%place! p)
          (views:set-point! (%view-of p) 0)))
    (pair? blocks)))

(define (%ask! p match seconds found-nothing)
  (let ([s (%panel-session p)])
    (%panel-task-set! p
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (guard (c [(not (cancelled? c)) (report c) (%close! p)])
                (when (> seconds 0) (timers:sleep seconds))
                (unless (%show! p (completion:documentation s match))
                  (found-nothing))))))))))

;; The panel is placed beside the popup by CSS, which can anchor it only
;; from after the popup in the page, and a popup whose size changes goes
;; to the end.
(define (%keep-after-popup! p popup)
  (let ([v (%view-of p)])
    (when (and v (fx< (document:node-start (layout:popup-node v)) (document:node-start (layout:popup-node popup))))
      (%close! p)
      (%place! p))))

(define (%select! p match)
  (%cancel-ask! p)
  (%panel-match-set! p match)
  (cond
    [(not match) (%close! p)]
    [(%panel-on? p) (%ask! p match (delay) void)]))

(define (%drop!)
  (when %current
    (%cancel-ask! %current)
    (%close! %current)
    (set! %current #f)))

(define (%updated s)
  (let ([popup (completion-popup:shown-view s)])
    (when (and popup (not (%panel-of s)))
      (%drop!)
      (set! %current (make-%panel s (shown?) #f #f #f)))
    (let ([p (%panel-of s)])
      (when p
        (let ([match (and popup (completion:selected s))])
          ;; The panel keeps showing the last match's documentation until
          ;; the next is ready, so that moving through rows does not flash.
          (unless (eqv? match (%panel-match p)) (%select! p match))
          (when popup (%keep-after-popup! p popup)))))))

(define (%ended s)
  (when (%panel-of s) (%drop!)))

(commands:define-command (toggle)
  "Hides the documentation of the selected suggestion for the rest of the session at point, or shows it at once."
  (let* ([s (completion:current-session)] [p (and s (%panel-of s))])
    (unless (and p (%panel-match p))
      (error 'completion-popup-docs:toggle "No suggestion selected"))
    (%cancel-ask! p)
    (if (%view-of p)
        (begin (%panel-on?-set! p #f) (%close! p))
        (begin
          (%panel-on?-set! p #t)
          (%ask! p (%panel-match p) 0 (lambda () (ask:message "No documentation")))))))

(define (%showing-view) (and %current (%view-of %current)))

(define (%in-panel command otherwise)
  (let ([v (%showing-view)])
    (if v
        (views:call-with-view v (lambda () (commands:run command)))
        (commands:run otherwise))))

(define (%to-edge end? otherwise)
  (let ([v (%showing-view)])
    (if v
        (views:set-point! v (if end? (document:length (buffers:document (views:buffer v))) 0))
        (commands:run otherwise))))

(commands:define-command (scroll-up)
  "Scrolls the documentation beside the popup forward, as layout:scroll-other-view does; with none shown, runs that."
  (%in-panel views:scroll-up layout:scroll-other-view))

(commands:define-command (scroll-down)
  "Scrolls the documentation beside the popup back; with none shown, runs layout:scroll-other-view-down."
  (%in-panel views:scroll-down layout:scroll-other-view-down))

(commands:define-command (scroll-to-beginning)
  "Scrolls the documentation beside the popup to its start; with none shown, runs editing:beginning-of-buffer-other-view."
  (%to-edge #f editing:beginning-of-buffer-other-view))

(commands:define-command (scroll-to-end)
  "Scrolls the documentation beside the popup to its end; with none shown, runs editing:end-of-buffer-other-view."
  (%to-edge #t editing:end-of-buffer-other-view))

(define (%page-settings)
  (options:set-local! views:cursor-visible #f)
  (options:set-local! views:scroll-margin 0))

(keys:bind! completion:region-selected-keymap "M-t" toggle)
(keys:remap! completion:region-selected-keymap layout:scroll-other-view scroll-up)
(keys:remap! completion:region-selected-keymap layout:scroll-other-view-down scroll-down)
(keys:remap! completion:region-selected-keymap editing:beginning-of-buffer-other-view scroll-to-beginning)
(keys:remap! completion:region-selected-keymap editing:end-of-buffer-other-view scroll-to-end)
(tables:set! syntax-highlighting:highlighters mode rich-text:highlighter)
(tables:set! web:stylesheets 'completion-popup-docs "completion-popup-docs/completion-popup-docs.css")
(hooks:add! mode-hook %page-settings)
;; After completion-popup's entries, which place the popup the panel goes
;; beside.
(hooks:add! completion:updated %updated 10)
(hooks:add! completion:ended %ended)

(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list scroll-down scroll-to-beginning scroll-to-end scroll-up toggle))
