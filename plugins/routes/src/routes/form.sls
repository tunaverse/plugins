#!tuna
(plugin (routes form))
(import (routes model) (ui form) (buffers) (views) (layout) (commands) (modes) (keys) (hooks) (tables) (options) (ask))

(define %self (current-owner))

(tables:define-table keymap "Keys in the form of a point.")
(hooks:define-hook mode-hook "Called in the form of a point when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Point") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %name "*Name a point*")

;; The index of the point each open form is of.
(define %points (make-ephemeron-eq-hashtable))

(define (%get alist key) (cdr (assq key alist)))

(define (show! index)
  "Shows the form that names the point INDEX of the route being planned and writes its note."
  (let* ([p (list-ref (routes/model:points) index)]
         [values (list (cons 'name (or (%get p 'name) "")) (cons 'note (or (%get p 'note) "")))]
         [open (buffers:find %name)])
    (when open (buffers:kill! open))
    (let ([form (call-as-owner %self
                  (lambda ()
                    (ui/form:make %name mode values
                      (lambda (form)
                        (list (ui/form:title (format "Point ~a" (+ index 1)))
                              (ui/form:row "Name" (ui/form:text 'name "16rem" "such as Faulhorn"))
                              (ui/form:row "Note" (ui/form:lines 'note "anything to remember there"))
                              (ui/form:row "" (ui/form:button save "Save" "C-c C-c" #t) (ui/form:button cancel "Cancel" "C-c C-k")))))))])
      (eq-hashtable-set! %points form index)
      (buffers:with-buffer (ui/form:buffer form)
        (options:set-local! layout:view-title "Name a point"))
      (layout:select! (layout:display-buffer (ui/form:buffer form) layout:display-in-selected-view))
      (ui/form:go-to! form 'name))))

(define (%here who)
  (or (let ([form (ui/form:in (views:current))]) (and form (eq-hashtable-ref %points form #f) form))
      (error who "Not in the form of a point")))

(define (%close! form)
  (commands:run layout:quit-view)
  (ui/form:close! form))

(define (%given form field)
  (let ([text (ui/form:value form field)]) (and (not (string=? text "")) text)))

(commands:define-command (save)
  "Names the point and keeps its note, and leaves the form."
  (let* ([form (%here 'routes/form:save)] [index (eq-hashtable-ref %points form #f)]
         [name (%given form 'name)] [note (%given form 'note)])
    (%close! form)
    (when (< index (length (routes/model:points)))
      (routes/model:describe-point! index name note))))

(commands:define-command (cancel)
  "Leaves the form, asking first where that loses what was typed."
  (let ([form (%here 'routes/form:cancel)])
    (when (or (not (ui/form:changed? form)) (ask:y-or-n? "Leave the form, and lose what you filled in? "))
      (%close! form))))

(keys:bind! keymap "C-c C-c" save)
(keys:bind! keymap "C-c C-k" cancel)
(keys:remap! keymap ui/form:cancel cancel)
(keys:remap! keymap keys:keyboard-quit cancel)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list save cancel))
