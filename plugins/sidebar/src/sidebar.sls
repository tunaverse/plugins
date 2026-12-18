#!tuna
(import (layout) (layout-tabs) (status-line) (views) (buffers) (commands) (keys) (options) (tables))

(options:define-option side (layout:direction left)
  (lambda (v) (and (symbol? v) (enum-set-member? v (enum-set-universe (layout:directions)))))
  "The side of the screen the sidebar is made at, a layout:direction.")

(options:define-option size '(columns 40) layout-tabs:side-size?
  "The sidebar's width or height when it is made, strip and panel together: (columns n), (lines n) or an exact fraction in (0, 1].")

(define %depth 50)

;; views saves only its own options with a view, so the status line is
;; hidden again at every show, a restart's included.
(define (%show b title name)
  (let* ([made? (not (layout:find-view b))]
         [view ((layout-tabs:display-in-side-tabs (side) %depth (size) '((unsplittable . #t) (dedicated . #t))
                  `((strip . ,(side)) (labels . ,(layout-tabs:labels icon)) (collapsible . #t) (collapsed . #t)))
                b)])
    (when made?
      (layout:set-part-attribute! (layout:view-node view) 'title title)
      (layout:set-part-attribute! (layout:view-node view) 'icon name))
    (views:set-option! view status-line:visible #f)
    view))

(define %buffers '())

(define (add! buffer title name)
  (unless (procedure? buffer)
    (assertion-violation 'sidebar:add! "not a procedure" buffer))
  (unless (string? title)
    (assertion-violation 'sidebar:add! "not a string" title))
  (unless (symbol? name)
    (assertion-violation 'sidebar:add! "not a symbol" name))
  (let ([b (buffer)])
    (unless (buffers:buffer? b)
      (assertion-violation 'sidebar:add! "not a procedure that returns a buffer" buffer))
    (when (exists (lambda (registered) (eq? b (registered))) %buffers)
      (error 'sidebar:add! "already in the sidebar" (buffers:name b)))
    (tables:set! layout:display-rules (lambda (v) (eq? v (buffer))) (lambda (v) (%show v title name)))
    ;; The configuration's options reach a module after its body has run,
    ;; so the tab is placed in a task, which runs after them.
    (spawn-task (lambda (restore) (%show (buffer) title name)))
    (set! %buffers (append %buffers (list buffer)))))

(commands:define-command (toggle)
  "Collapses the sidebar to its strip, or expands it."
  (layout-tabs:toggle-side! (side) %depth))

(commands:define-command (focus)
  "Selects the sidebar's open panel, expanding the sidebar, or, from inside it, the view selected before."
  (layout-tabs:focus-side! (side) %depth))

(keys:bind! keys:global "C-x w s" toggle)
