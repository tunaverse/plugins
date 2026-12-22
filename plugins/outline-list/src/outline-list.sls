#!tuna
(import (outline) (ui) (icons) (jump-history) (pulse) (files) (buffers) (views) (layout) (modes) (commands) (keys) (hooks)
        (options) (tables) (web) (haml))

(tables:define-table keymap "Keys in outline lists.")

(tables:define-table name-keymap "Clicks on an entry's row, looked up before outline-list:keymap.")

(hooks:define-hook mode-hook "Called in each outline list as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Outline")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(options:define-option follow? #f boolean?
  "Whether the selected row of an outline list follows point in the buffer it lists.")

;; places is by path, a row's key, since a remade outline has new entries
;; under the old rows: each entry in a pair with the path of the one
;; around it, or #f.
(define-record-type %list
  (sealed #t)
  (fields (mutable listed) (mutable outline) (mutable paths) (mutable places) (mutable changed?))
  (protocol (lambda (new) (lambda (listed) (new listed #f #f (make-hashtable string-hash string=?) #f)))))

(define %lists (make-weak-eq-hashtable))

(define %follower #f)

(define (%list-of b) (eq-hashtable-ref %lists b #f))

(define (%listed-buffer l) (let ([b (%list-listed l)]) (and b (buffers:live? b) b)))

(define (%one-line name)
  (list->string (map (lambda (c) (if (char=? c #\newline) #\space c)) (string->list name))))

(define (%rows-for l entries)
  (map (lambda (e)
         (let ([path (eq-hashtable-ref (%list-paths l) e #f)] [name (%one-line (outline:entry-name e))] [children (outline:entry-children e)])
           (if (null? children)
               (ui:tree-leaf path name name-keymap e)
               (ui:tree-open-branch path name name-keymap e (%rows-for l children)))))
       entries))

(define (%rows row)
  (let* ([l (%list-of (buffers:current))] [o (and l (%list-outline l))])
    (cond
      [(not o) '()]
      [row
       (let ([place (hashtable-ref (%list-places l) (ui:tree-row-key row) #f)])
         (if place (%rows-for l (outline:entry-children (car place))) '()))]
      [else (%rows-for l (outline:roots o))])))

(define (%path-above path)
  (let ([place (hashtable-ref (%list-places (%list-of (buffers:current))) path #f)]) (and place (cdr place))))

(define (%draw-row row view label open?)
  (let* ([kind (outline:entry-kind (ui:tree-row-value row))] [k (tables:ref outline:kinds kind #f)]
         [face (and k (symbol->string (outline:kind-face k)))] [icon (and k (outline:kind-icon k))]
         [name (haml (:div.outline-list-name ([data-kind (symbol->string kind)] [data-face face]) label))])
    (if (and icon (icons:has? icon))
        (list (haml (:span.outline-list-icon ([data-face face]) (icons:icon icon))) name)
        (list name))))

(define (%take! l o)
  (let ([paths (and o (outline:paths o))] [places (%list-places l)])
    (hashtable-clear! places)
    (when o
      (let loop ([entries (outline:roots o)] [above #f])
        (for-each (lambda (e)
                    (let ([path (eq-hashtable-ref paths e #f)])
                      (hashtable-set! places path (cons e above))
                      (loop (outline:entry-children e) path)))
                  entries)))
    (%list-outline-set! l o)
    (%list-paths-set! l paths)))

(define (%show! tree o)
  (let ([l (%list-of tree)])
    (%take! l o)
    (%list-changed?-set! l #f)
    (ui:set-tree-rows! tree #f (if o (%rows-for l (outline:roots o)) '()))))

(define (%views-of tree) (filter (lambda (v) (eq? (views:buffer v) tree)) (layout:views)))

(define (%select-entry-at! tree list-view position)
  (let* ([l (%list-of tree)] [o (%list-outline l)] [entries (and o (outline:path o position))])
    (when (and entries (pair? entries))
      (ui:reveal-tree-row! list-view (eq-hashtable-ref (%list-paths l) (car (last-pair entries)) #f)))))

(define (%list-directory b)
  (let* ([l (%list-of b)] [listed (and l (%listed-buffer l))])
    (and listed (files:directory listed))))

(define (%make-list! name listed)
  (let ([tree (ui:make-tree name %rows %draw-row %path-above)])
    (eq-hashtable-set! %lists tree (make-%list listed))
    (modes:set-major-mode mode tree)
    tree))

(define (%live-lists) (filter buffers:live? (vector->list (hashtable-keys %lists))))

(define (%list-buffer b)
  (or (find (lambda (tree) (and (not (eq? tree %follower)) (eq? (%list-listed (%list-of tree)) b))) (%live-lists))
      (%make-list! (buffers:free-name (string-append "*Outline " (buffers:name b) "*")) b)))

(define %self (current-owner))

(define (buffer)
  (unless (and %follower (buffers:live? %follower))
    (set! %follower (%make-list! " *Outline*" #f))
    (buffers:with-buffer %follower (options:set-local! layout:view-title "Outline")))
  %follower)

(define (%users-view)
  (find (lambda (v)
          (let ([atom (layout:view-node v)])
            (and atom (not (layout:locked? atom)) (not (layout:dedicated? (layout:region-of atom))))))
        (layout:selection-order)))

(define (%may-follow? b)
  (and b (not (buffers:internal-name? (buffers:name b))) (not (%list-of b))))

(define (%buffer-to-list tree)
  (let* ([v (and (eq? tree %follower) (%users-view))] [shown (and v (views:buffer v))])
    (if (%may-follow? shown) shown (%listed-buffer (%list-of tree)))))

;; outline makes the first outline of a buffer only read once Tuna is
;; idle; asked for, it comes at once and is listed by outline:updated.
(define (%ask-outline! b)
  (call-as-owner %self
    (lambda () (spawn-task (lambda (restore) (when (buffers:live? b) (outline:get b)))))))

(define (%follows-point? tree) (buffers:with-buffer tree (follow?)))

;; outline makes again only an outline read since it was last made, so a
;; list reads its buffer's in every batch, and takes the new one also
;; where its rows are the same: a jump maps a place through the edits
;; since the outline was made, which go back only so far.
(define (%keep-up! tree list-views)
  (let* ([l (%list-of tree)] [b (%buffer-to-list tree)] [o (and b (outline:cached b))] [turned? (not (eq? b (%list-listed l)))]
         [first? (or turned? (not (%list-outline l)))])
    (cond
      [(or turned? (%list-changed? l) (if o first? (%list-outline l)))
       (%list-listed-set! l b)
       (%show! tree o)
       (let ([v (%users-view)])
         (when (and o v (eq? (views:buffer v) b) (or first? (%follows-point? tree)))
           (for-each (lambda (list-view) (%select-entry-at! tree list-view (views:point v))) list-views)))
       (when (and b (not o)) (%ask-outline! b))]
      [(not (eq? o (%list-outline l))) (%take! l o)])))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)])
    (for-each (lambda (tree) (let ([list-views (%views-of tree)]) (when (pair? list-views) (%keep-up! tree list-views)))) (%live-lists)))
  (ended))

(commands:define-command (show)
  "Shows the current buffer's outline in a list in another view and selects it, with the row of the entry holding point selected."
  (let* ([view (layout:selected-view)] [b (views:buffer view)])
    (unless (outline:get b) (error 'outline-list:show "This buffer has no outline"))
    (let ([tree (%list-buffer b)])
      (%show! tree (outline:cached b))
      (let ([list-view (layout:display-buffer tree layout:display-in-other-view)])
        (layout:select! list-view)
        (%select-entry-at! tree list-view (views:point view))))))

(define (%selected who)
  (let* ([view (views:current)] [l (%list-of (views:buffer view))] [row (and l (ui:tree-row-at view))]
         [place (and row (hashtable-ref (%list-places l) (ui:tree-row-key row) #f))])
    (unless place (error who "Nothing at point"))
    (values l view (car place))))

(define (%view-of-listed list-view b)
  (let ([v (and (eq? (views:buffer list-view) %follower) (%users-view))])
    (if (and v (eq? (views:buffer v) b)) v (layout:display-buffer b layout:display-in-other-view))))

;; jump-history:push! records in the selected view's history, so the
;; place is recorded once the view it was left in is selected, and
;; selected again when the list stays.
(define (%go! who stay? record?)
  (let-values ([(l list-view e) (%selected who)])
    (let* ([b (%list-listed l)] [at (and (buffers:live? b) (outline:map (%list-outline l) (outline:entry-point e)))])
      (unless at (error who "The listed buffer changed too much since its outline was made; press g"))
      (let* ([view (%view-of-listed list-view b)] [left (views:point view)])
        (views:set-point! view at)
        (cond
          [record?
           (layout:select! view)
           (jump-history:push! b left view)
           (jump-history:after-jump view)
           (when stay? (layout:select! list-view))]
          [else (pulse:highlight-line! view)])
        (values view list-view)))))

(commands:define-command (go-to-entry)
  "Goes to the selected row's entry in the view showing the listed buffer, or another view, recording the place left in jump-history."
  (%go! 'outline-list:go-to-entry #f #t))

(commands:define-command (mouse-go-to-entry [event (keys:command-event)])
  "Selects the row clicked and goes to its entry, as outline-list:go-to-entry does."
  (unless (keys:event? event)
    (assertion-violation 'outline-list:mouse-go-to-entry "not a mouse event" event))
  (let* ([posn (keys:event-end event)] [view (views:posn-view posn)] [p (views:posn-point posn)])
    (unless (and view p (%list-of (views:buffer view)))
      (error 'outline-list:mouse-go-to-entry "Nothing at point"))
    (layout:select! view)
    (views:set-point! view p)
    (%go! 'outline-list:mouse-go-to-entry #f #t)))

(commands:define-command (show-entry)
  "Goes to the selected row's entry as outline-list:go-to-entry does, leaving the list's view selected."
  (%go! 'outline-list:show-entry #t #t))

(commands:define-command (next-entry [n (commands:prefix-number)])
  "Selects the row N after the selected one and shows its entry in the view of the listed buffer."
  (ui:tree-next-row n)
  (%go! 'outline-list:next-entry #t #f))

(commands:define-command (previous-entry [n (commands:prefix-number)])
  "Selects the row N before the selected one and shows its entry in the view of the listed buffer."
  (ui:tree-previous-row n)
  (%go! 'outline-list:previous-entry #t #f))

(commands:define-command (visit-and-quit)
  "Goes to the selected row's entry as outline-list:go-to-entry does, then quits the list's view."
  (let-values ([(view list-view) (%go! 'outline-list:visit-and-quit #f #t)])
    (layout:select! list-view)
    (layout:quit-view)
    (layout:select! view)))

(commands:define-command (refresh)
  "Forgets the listed buffer's outline and makes the list again from a new one."
  (let* ([tree (views:buffer (views:current))] [l (%list-of tree)])
    (unless l (error 'outline-list:refresh "Not an outline list"))
    (let ([b (%listed-buffer l)])
      (unless b (error 'outline-list:refresh "No buffer is listed"))
      (outline:forget! b)
      (unless (outline:get b) (error 'outline-list:refresh "This buffer has no outline"))
      (%show! tree (outline:cached b)))))

(define (%updated b o)
  (for-each (lambda (tree) (let ([l (%list-of tree)]) (when (eq? (%list-listed l) b) (%list-changed?-set! l #t)))) (%live-lists)))

(define (%after-command command)
  (let* ([view (layout:selected-view)] [b (and view (views:buffer view))])
    (for-each
      (lambda (tree)
        (when (and (eq? (%list-listed (%list-of tree)) b) (%follows-point? tree))
          (for-each (lambda (v) (%select-entry-at! tree v (views:point view))) (%views-of tree))))
      (%live-lists))))

(keys:bind! keymap "RET" go-to-entry)
(keys:bind! keymap "SPC" show-entry)
(keys:bind! keymap "M-RET" visit-and-quit)
(keys:bind! keymap "n" next-entry)
(keys:bind! keymap "p" previous-entry)
(keys:bind! keymap "g" refresh)
(keys:bind! name-keymap "<mouse-1>" mouse-go-to-entry)
(keys:bind! name-keymap "<mouse-2>" mouse-go-to-entry)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list go-to-entry mouse-go-to-entry show-entry next-entry previous-entry visit-and-quit refresh))
(hooks:add! outline:updated %updated)
(hooks:add! commands:after-command %after-command)
(hooks:add! files:directory-finders %list-directory)
(tables:set! web:stylesheets 'outline-list "outline-list/outline-list.css")
(advice-add! batch-ended %end-batch)
