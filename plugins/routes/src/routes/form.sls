#!tuna
(plugin (routes form))
(import (ui form) (buffers) (document) (views) (layout) (layout-float) (commands) (modes) (keys) (hooks) (tables) (haml))

(define %self (current-owner))

(tables:define-table keymap "Keys in the card that asks for a name.")
(hooks:define-hook mode-hook "Called in the card that asks for a name when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Name") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; One card at a time, over the view BACK. KEEP takes what it holds.
(define-record-type %card
  (sealed #t)
  (fields form popup back keep))

(define %open #f)

;; Marks the form as a card for the style sheet, which puts one opened by key
;; beside what it names.
(define (%draw-place node view)
  (haml (:span.routes-card ([data-for (symbol->string (document:node-attribute node 'for))]
                            [data-by (symbol->string (document:node-attribute node 'by))]))))

(buffers:define-kind %mark (content atom) (inline) (draw %draw-place))

(define (%live? card)
  (and card (buffers:live? (ui/form:buffer (%card-form card)))))

(define (open?)
  "Returns whether the card is open."
  (%live? %open))

(define (%close!)
  (let ([card %open])
    (set! %open #f)
    (when card
      (let ([popup (%card-popup card)] [back (%card-back card)])
        (when (layout:popup-node popup) (layout-float:close! popup))
        (ui/form:close! (%card-form card))
        (when (layout:view-node back) (layout:select! back))))))

(define (show! view posn for title name note keep)
  "Opens a small card over VIEW that asks for a name: at the pointer when POSN tells where it was, else beside what it names, FOR a point or the route. TITLE heads it, NAME is the text the field starts with, selected, and NOTE that of a note, or #f for a card without one. KEEP is called with the name and the note, each a string or #f, when the card is kept."
  (%close!)
  (let* ([at (and posn (views:posn-window posn) posn)]
         [form (call-as-owner %self
                 (lambda ()
                   (ui/form:make (buffers:free-name " *name*") mode
                     (if note (list (cons 'note note)) '())
                     (lambda (form)
                       (append
                         (list (ui/form:title title)
                               (ui/form:row "Name" (ui/form:text 'name "14rem" "such as Royal Arch")))
                         (if note
                             (list (ui/form:row "Note" (ui/form:lines 'note "anything to remember there"))
                                   (ui/form:row "" (ui/form:note "S-RET starts a new line")))
                             '())
                         (list (ui/form:row "" (ui/form:button save "Save" "RET" #t) (ui/form:button cancel "Cancel" "Esc")
                                 (%mark (list (cons 'for for) (cons 'by (if at 'pointer 'key)))))))))))]
         [b (ui/form:buffer form)])
    ;; The page is drawn whole by its kind, so no position in its text can
    ;; anchor a popup; one asked for by key is placed by the style sheet.
    (let ([popup (if at
                     (layout-float:show-at! at b '(columns 44) 'content)
                     (layout-float:display-palette b 'content))])
      (set! %open (make-%card form popup view keep))
      (layout:select! popup)
      (ui/form:offer! form 'name name)
      ;; go-to! selects what the field shows, so the offer has to be drawn.
      (ui/form:update! form)
      (ui/form:go-to! form 'name))))

(define (dismiss!)
  "Closes the card, unless something was typed in it, which a press elsewhere must not lose."
  (when (and (%live? %open) (not (ui/form:changed? (%card-form %open))))
    (%close!)))

(define (close!)
  "Closes the card without keeping what it holds."
  (%close!))

(define (%here who)
  (unless (and (%live? %open) (eq? (ui/form:in (views:current)) (%card-form %open)))
    (error who "Not in the card that asks for a name"))
  %open)

(commands:define-command (save)
  "Keeps what the card holds and closes it."
  (let* ([card (%here 'routes/form:save)] [form (%card-form card)]
         [name (ui/form:given form 'name)] [note (ui/form:given form 'note)]
         [keep (%card-keep card)])
    (%close!)
    (keep name note)))

(commands:define-command (cancel)
  "Closes the card and keeps nothing of it."
  (%here 'routes/form:cancel)
  (%close!))

(commands:define-command (accept)
  "Keeps what the card holds, or on Cancel gives it up."
  (let ([card (%here 'routes/form:accept)])
    (commands:run (if (eq? (ui/form:field-at (%card-form card) (views:current)) (commands:command-name cancel)) cancel save))))

(keys:bind! keymap "RET" accept)
(keys:bind! keymap "ESC" cancel)
(keys:remap! keymap ui/form:cancel cancel)
(keys:remap! keymap ui/form:quit cancel)
(keys:remap! keymap keys:keyboard-quit cancel)
(keys:bind! keymap "S-RET" ui/form:enter)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list save cancel accept))
