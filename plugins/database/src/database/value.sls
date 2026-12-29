#!tuna
(plugin (database value))
(import (buffers) (document) (editing) (kill-ring) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (undo) (files) (ask) (faces)
        (database shown) (database catalogue) (database driver) (database pages) (database connections) (database session)
        (database table) (database grid) (database look) (database going) (database row))

(define %self (current-owner))

(tables:define-table keymap "Keys in the buffer of one whole value.")
(hooks:define-hook mode-hook "Called in the buffer of one whole value when its mode is set.")
(modes:define-major-mode mode (parent modes:special) (lighter "Value") (keymap keymap) (hook mode-hook) (plugin-only #t))

(tables:define-table edit-keymap "Keys in the buffer of a value that is being edited.")
(hooks:define-hook edit-mode-hook "Called in the buffer of a value that is edited when its mode is set.")
(modes:define-major-mode edit-mode (parent modes:fundamental) (lighter "Value") (keymap edit-keymap) (hook edit-mode-hook) (plugin-only #t))

(define-record-type (%value %make-value value?) (sealed #t) (fields grid column type kind row text size keep))

(define %values (make-ephemeron-eq-hashtable))
(define (in view) (and view (views:buffer view) (eq-hashtable-ref %values (views:buffer view) #f)))
(define (value-grid v) (%value-grid v))
(define (value-column v) (%value-column v))
(define (about-text v) (format "~a, ~a, ~a" (%value-row v) (%value-type v) (size-text (%value-size v))))
(define (editing? v) (and (%value-keep v) #t))

;; A part of a value is never shown as if it were the whole, and one that has
;; to be read may be long, so it is laid out on the session's thread.
(define (%whole t i index kind)
  (define (shown v)
    (let ([text (whole-text kind v)]) (values text (if (eq? kind 'json) (json-layout text) text) (bytevector-length (string->utf8 text)))))
  (let ([cut (database/table:cut t i index)])
    (if (not cut)
        (shown (database/table:value t i index))
        (let ([key (database/table:row-key t i)] [relation (database/table:relation t)])
          (database/going:needs-connection! t)
          (ask:message (format "Reading ~a" (size-text cut)))
          (let-values ([(there? text laid-out size)
                        (database/table:while-waiting t (string-append "Reading " (size-text cut))
                          (lambda ()
                            (database/session:call (database/connections:lookups (database/table:connection t)) 'value
                              (lambda (link tell)
                                (let-values ([(there? v) (read-value link relation key index)])
                                  (if there? (let-values ([(text laid-out size) (shown v)]) (values #t text laid-out size)) (values #f #f #f #f)))))))])
            (unless there? (raise (failure-of 'missing #f "The row is not there any more" #f #f #f)))
            (values text laid-out size))))))

(define (whole-text-of t i index kind)
  (let-values ([(text laid-out size) (%whole t i index kind)]) text))

;; index counts the table's columns.
(define (show-value! index)
  (let* ([g (database/grid:here 'database/value:show)] [t (database/grid:grid-table g)] [view (views:current)])
    (unless (database/grid:some-row? g) (error 'database/value:show "There is no row"))
    (let*-values ([(i k) (database/grid:point-cell g view)] [(f) (values (relation-column (database/grid:relation g) index))])
      (let* ([kind (field-kind (database/table:dialect t) f)] [held (database/table:value t i index)] [row (database/going:row-text g i)])
        (cond
          [(not held) (error 'database/value:show (string-append (field-name f) " is NULL here"))]
          [(bytevector? held)
           (error 'database/value:show (format "~a is binary, ~a: there is nothing to read here" (field-name f) (size-text (or (database/table:cut t i index) (bytevector-length held)))))])
        (let-values ([(text laid-out size) (%whole t i index kind)])
          (when (database/going:shows? view g)
            (let* ([name (format "*value: ~a ~a*" (buffers:name (database/grid:grid-buffer g)) (field-name f))] [old (buffers:find name)])
              (when old (buffers:kill! old))
              (let ([b (call-as-owner %self (lambda () (%make-buffer! name laid-out)))])
                (eq-hashtable-set! %values b (%make-value g (field-name f) (field-short-type f) kind row text size #f))
                (layout:select! (layout:display-buffer b (if (database/row:room-beside? view) layout-split:display-below layout:display-in-selected-view)))
                (ask:message "q closes")))))))))

(define (%make-buffer! name text)
  (let ([b (buffers:make name text)])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:with-buffer b (options:set-local! files:offer-save? #f undo:limit 0))
    (buffers:set-read-only! b #t)
    b))

(define (edit! g index text row keep)
  (let* ([t (database/grid:grid-table g)] [view (views:current)] [f (relation-column (database/grid:relation g) index)]
         [kind (field-kind (database/table:dialect t) f)] [name (format "*value: ~a ~a*" (buffers:name (database/grid:grid-buffer g)) (field-name f))]
         [old (buffers:find name)])
    (when (and old (not (buffers:kill! old))) (error 'database/value:edit "The value is still being edited"))
    (let ([b (call-as-owner %self
               (lambda ()
                 (let ([b (buffers:make name text)])
                   (buffers:set-silent! b #t)
                   (modes:set-major-mode edit-mode b)
                   (buffers:with-buffer b (options:set-local! files:offer-save? #f))
                   (undo:forget! b)
                   (buffers:set-modified! b #f)
                   b)))])
      (eq-hashtable-set! %values b (%make-value g (field-name f) (field-short-type f) kind row text (bytevector-length (string->utf8 text)) keep))
      (let ([v (layout:display-buffer b (if (database/row:room-beside? view) layout-split:display-below layout:display-in-selected-view))])
        (layout:select! v)
        (views:set-point! v 0))
      (ask:message "C-c C-c keeps it as a change that waits, C-c C-k leaves it as it was"))))

(define (%done! b)
  ;; Apply keeps a value from another view.
  (let ([view (layout:find-view b)] [selected (layout:selected-view)])
    (when view
      (layout:select! view)
      (layout:quit-view)
      (when (and (not (eq? selected view)) (memq selected (layout:views))) (layout:select! selected))))
  (buffers:set-modified! b #f)
  (eq-hashtable-delete! %values b)
  (buffers:kill! b))

(define (%text b) (let ([doc (buffers:document b)]) (document:text doc 0 (document:length doc))))

(define (%unkept-buffers subject)
  (filter (lambda (b)
            (let ([v (eq-hashtable-ref %values b #f)])
              (and v (%value-keep v) (buffers:live? b) (not (string=? (%value-text v) (%text b)))
                   (or (not subject) (equal? subject (database/table:subject (database/grid:grid-table (%value-grid v))))))))
    (vector->list (hashtable-keys %values))))

(define (%open-words b) (format "~a is still being edited" (buffers:name b)))

(define (unkept subject) (let ([found (%unkept-buffers subject)]) (and (pair? found) (%open-words (car found)))))
(define (unkept-count) (length (%unkept-buffers #f)))

(define (keep-all! subject)
  (let next ([found (%unkept-buffers subject)])
    (cond
      [(null? found) #f]
      [((%value-keep (eq-hashtable-ref %values (car found) #f)) (%text (car found))) (%done! (car found)) (next (cdr found))]
      [else (%open-words (car found))])))

(define (%edited) (let ([v (in (views:current))]) (if (and v (%value-keep v)) v (error 'database/value:keep "No value is being edited here"))))

(commands:define-command (keep)
  "Keeps the text of the value as a change that waits."
  (let ([v (%edited)] [b (buffers:current)])
    (when ((%value-keep v) (%text b)) (%done! b))))

(commands:define-command (leave-edit)
  "Leaves the value as it was."
  (%edited)
  (%done! (buffers:current)))

;; Text that was typed is not thrown away unasked.
(define (%keep-buffer b)
  (let ([v (eq-hashtable-ref %values b #f)])
    (or (not v) (not (%value-keep v))
        (string=? (%value-text v) (%text b))
        (ask:yes-or-no? (format "~a has text that was not kept. Discard it? " (buffers:name b))))))

;; Longer than anybody reads of one string.
(define %longest-coloured 20000)

;; Laid out, no string of JSON goes on in another line, so each line drawn
;; can be read by itself.
(define (%json-spans view client start end)
  (let ([v (in view)])
    (if (or (not v) (not (eq? 'json (%value-kind v))))
        '()
        (let ([doc (buffers:document (views:buffer view))])
          (let loop ([line (document:line doc end)] [spans '()])
            (if (fx< line (document:line doc start))
                spans
                (let* ([a (document:line-start doc line)] [z (if (fx< line (document:line doc (document:length doc))) (fx- (document:line-start doc (fx+ line 1)) 1) (fx- (document:length doc) 1))])
                  (loop (fx- line 1) (if (fx<= 0 (fx- z a) %longest-coloured) (append (database/row:json-spans (document:text doc a z) a) spans) spans)))))))))

(commands:define-command (copy)
  "Copies the region, or with none the whole value."
  (if (pair? (views:region-bounds (views:current)))
      (commands:run editing:kill-ring-save)
      (let ([v (in (views:current))])
        (unless v (error 'database/value:copy "No value is here"))
        (kill-ring:push! (list (%value-text v)))
        (ask:message (string-append "Copied the whole value, " (size-text (%value-size v)))))))

(commands:define-command (show)
  "Shows the whole of the value at point in a buffer of its own."
  (let ([g (database/grid:here 'database/value:show)])
    (unless (database/grid:some-row? g) (error 'database/value:show "There is no row"))
    (let-values ([(i k) (database/grid:point-cell g (views:current))]) (show-value! (database/grid:column-index g k)))))

(commands:define-command (close)
  "Closes the buffer of a value and goes back."
  (let ([b (buffers:current)])
    (layout:quit-view)
    (buffers:kill! b)))

(options:set! database/row:value-reader show-value!)
(tables:set! mode-icons:icons mode '(interface list-flat))
(tables:set! mode-icons:icons edit-mode '(interface edit))
(tables:set! views:span-sources %json-spans 0)
(hooks:add! buffers:kill-queries %keep-buffer)
(keys:bind! edit-keymap "C-c C-c" keep)
(keys:bind! edit-keymap "C-c C-k" leave-edit)
