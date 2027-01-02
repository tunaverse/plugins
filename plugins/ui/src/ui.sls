#!tuna
(plugin ui)
(import (buffers) (document) (views) (keys) (commands) (modes) (icons) (web) (haml) (hooks) (options) (tables) (plain-data)
        (buffers key-hash) (prefix (ui tree) tree:))

;; This module defines list as a kind constructor, so its own code builds
;; lists with cons and quasiquote.

(tables:define-table %buttons)

(tables:define-table list-keys "Keys that move through a list and choose its row.")

(tables:define-table list-click-keys "Clicks on a list whose click chooses: off a row, they run nothing.")

(tables:define-table row-keys "Clicks on a row of a list whose click chooses: a click chooses the row.")

(tables:define-table disabled-keys "Keys that do nothing on a disabled button or link.")

(module %internals
  (aria-disabled button-at disabled? list-node? row-atom? list-state set-list-state! rows-count rows-count-set! rows-draw
   rows-choose rows-generation rows-failed? rows-failed?-set! failure? heading-of row-count selected-index view-selected-index index-position
   row-datum list-at chooses? drawing-rows drawing-selected drawing-start drawing-row-mark drawing-last drawing-last-set!
   drawing-last-heading drawing-last-heading-set! current-drawing with-drawing place clicked-posn posn-or-point
   forget-buffer!)

  (define (disabled? node) (and (document:node-attribute node 'disabled #f) #t))

  ;; Not the disabled attribute, with which the browser drops the press
  ;; and release of the mouse on the button, so a drag that ends there
  ;; would end only at the next move.
  (define (aria-disabled node) (and (disabled? node) "true"))

  (define (button-at v p)
    (let ([b (views:buffer v)])
      (and b
           (let ([doc (buffers:document b)])
             (and (fx<= p (document:length doc))
                  (let loop ([n (document:enclosing doc p)])
                    (cond
                      [(not n) #f]
                      [(tables:ref %buttons (document:node-kind n) #f) n]
                      [else (loop (document:enclosing doc (document:node-start n)))])))))))

  (define (list-node? n)
    (and n (not (document:atom? n)) (eq? (document:node-kind n) %list-kind)))

  (define (row-atom? t)
    (and (document:node? t) (document:atom? t) (eq? (document:node-kind t) %row-kind)))

  ;; The rows of one call to set-rows! carry one generation, so they
  ;; differ from every earlier call's at the first row, and a click on a
  ;; screen drawn before them is stale rather than choosing whatever row
  ;; took its index. A list whose draw, heading or choose procedure raised
  ;; stays failed until its rows are set again, so a procedure whose
  ;; module is gone is not called, and its error not reported, on every
  ;; draw.
  (define-record-type rows
    (sealed #t)
    (fields (mutable count) (mutable draw) (mutable heading) (mutable choose) (mutable generation) (mutable failed?)))

  ;; Only an anchor right after a node's opening reports the node's deletion.
  (define lists (make-eq-hashtable))

  (define (entries-of b)
    (let ([live (filter (lambda (e) (not (buffers:anchor-deleted? (car e)))) (eq-hashtable-ref lists b '()))])
      (eq-hashtable-set! lists b live)
      live))

  (define (list-state b node)
    (let ([at (fx+ (document:node-start node) 1)])
      (let loop ([es (entries-of b)])
        (cond
          [(null? es) #f]
          [(fx= (buffers:anchor-position (caar es)) at) (cdar es)]
          [else (loop (cdr es))]))))

  (define (first-generation doc node)
    (and (fx> (row-count node) 0)
         (let ([t (document:token doc (fx+ (document:node-start node) 1))])
           (and (row-atom? t)
                (let ([g (document:node-attribute t 'generation)])
                  (and (fixnum? g) g))))))

  (define (set-list-state! b node count draw heading choose)
    (let ([state (list-state b node)])
      (if state
          (begin
            (rows-count-set! state count)
            (rows-draw-set! state draw)
            (rows-heading-set! state heading)
            (rows-choose-set! state choose)
            (rows-generation-set! state (fx+ (rows-generation state) 1))
            (rows-failed?-set! state #f)
            state)
          (let* ([g (first-generation (buffers:document b) node)]
                 [state (make-rows count draw heading choose (if g (fx+ g 1) 0) #f)])
            (eq-hashtable-set! lists b
              (cons (cons (buffers:anchor b (fx+ (document:node-start node) 1)) state) (entries-of b)))
            state))))

  (define (forget-buffer! b) (eq-hashtable-delete! lists b))

  (define (row-datum generation) (%list-row `((generation . ,generation))))

  (define (row-count node) (fx- (fx- (document:node-end node) (document:node-start node)) 2))

  (define (row-index node p) (fx- p (fx+ (document:node-start node) 1)))

  (define (index-position node i) (fx+ (document:node-start node) 1 i))

  ;; The row at a point after the last row is the last row, so a list
  ;; whose rows shrink keeps a row selected.
  (define (selected-index node p)
    (let ([n (row-count node)])
      (and (fx> n 0) (fx< (document:node-start node) p (document:node-end node))
           (fxmin (row-index node p) (fx- n 1)))))

  ;; A view may select no row of a list, as Vertico's prompt is selected
  ;; while its index is -1: the view's point stays on a row, which is not
  ;; the selected one until a row is selected again.
  (define (view-selected-index node view)
    (and (not (eq? (views:node-state view node #f) 'none))
         (selected-index node (views:point view))))

  (define (failure? c)
    (not (or (cancelled? c) (warning-only? c))))

  (define (heading-of state i)
    (and (not (rows-failed? state))
         (guard (c [(failure? c) (rows-failed?-set! state #t) (report c) #f])
           (let ([h ((rows-heading state) i)])
             (unless (or (not h) (string? h))
               (assertion-violation 'ui:set-rows! "a heading procedure returned neither a string nor #f" h))
             h))))

  (define (chooses? node) (not (eq? (document:node-attribute node 'click #f) 'select)))

  (define (list-at v p)
    (let ([b (views:buffer v)])
      (and b
           (let ([doc (buffers:document b)])
             (let loop ([n (document:enclosing doc p)])
               (cond
                 [(not n) #f]
                 [(list-node? n) n]
                 [else (loop (document:enclosing doc (document:node-start n)))]))))))

  ;; The last row drawn and its heading, so that a row's heading is
  ;; compared with the row before's without calling the heading procedure
  ;; for that row again.
  (define-record-type drawing
    (sealed #t)
    (fields rows selected start row-mark (mutable last) (mutable last-heading)))

  (define current-drawing (make-thread-parameter #f))

  (define (with-drawing node view thunk)
    (let ([b (views:buffer view)])
      (parameterize ([current-drawing (make-drawing (list-state b node) (view-selected-index node view)
                                                    (document:node-start node)
                                                    (and (chooses? node) (views:keymap-mark row-keys)) #f #f)])
        (thunk))))

  (define (place posn)
    (if posn
        (values (views:posn-view posn) (views:posn-point posn))
        (let ([v (views:current)]) (values v (and v (views:buffer v) (views:point v))))))

  (define (clicked-posn)
    (let ([e (keys:command-event)])
      (and (keys:event? e) (keys:event-start e))))

  (define (posn-or-point) (place (clicked-posn))))

(import %internals)

(define (%draw-button node view)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [aria-disabled (aria-disabled node)])
          (views:draw-children view node))))

;; An override would show the title, often an address, with its letters in
;; another order.
(define (%without-overrides s)
  (list->string (remp (lambda (c) (memv c '(#\x202D #\x202E))) (string->list s))))

;; Not a button, which a browser never breaks across lines, so a long
;; link would take a line of its own. An href would have the browser
;; follow the link beside the command.
(define (%draw-link node view)
  (let ([title (document:node-attribute node 'title #f)])
    (haml (:a.ui-link ([role "link"] [aria-disabled (aria-disabled node)] [title (and (string? title) (%without-overrides title))])
            (views:draw-children view node)))))

(define (%bind-button! who keymap kind command)
  (unless (commands:command? command)
    (assertion-violation who "not a command" command))
  (keys:bind! keymap "<mouse-1>" command)
  (keys:bind! keymap "<mouse-2>" command)
  (keys:bind! keymap "RET" command)
  (keys:bind! keymap "<down-mouse-1>" keys:ignore)
  (keys:bind! keymap "<drag-mouse-1>" keys:ignore)
  (keys:bind! keymap "<drag-mouse-2>" keys:ignore)
  (tables:set! %buttons kind))

(define-syntax %define-labelled-kind
  (lambda (x)
    (syntax-case x ()
      [(_ who id command-expr drawer)
       (with-syntax ([id-keys (datum->syntax #'id (string->symbol (string-append (symbol->string (syntax->datum #'id)) "-keys")))])
         #'(begin
             (tables:define-table id-keys "The keys of a button kind.")
             (buffers:define-kind id (inline) (draw drawer) (keymap id-keys))
             (define-values () (begin (%bind-button! 'who id-keys (buffers:kind-name (buffers:constructor-kind id)) command-expr) (values)))))])))

(define-syntax define-button
  (lambda (x)
    (syntax-case x ()
      [(_ id command-expr)
       (identifier? #'id)
       #'(%define-labelled-kind ui:define-button id command-expr %draw-button)]
      [_ (syntax-violation 'ui:define-button "expected (ui:define-button id command)" x)])))

(define-syntax define-link
  (lambda (x)
    (syntax-case x ()
      [(_ id command-expr)
       (identifier? #'id)
       #'(%define-labelled-kind ui:define-link id command-expr %draw-link)]
      [_ (syntax-violation 'ui:define-link "expected (ui:define-link id command)" x)])))

(define (pushed-button)
  (let-values ([(v p) (posn-or-point)])
    (or (and v p (button-at v p))
        (assertion-violation 'ui:pushed-button "no button is at the click or at point"))))

(define-record-type (%action %make-action action?)
  (sealed #t)
  (fields (immutable title action-title) (immutable icon %action-icon) (immutable text %action-text)
          (immutable command action-command) (immutable keymap %action-keymap)))

;; A double click runs the command twice, as a browser's button does: the
;; tap that shows a row's actions and the tap on one of them come as a
;; double click.
(define (%bound-action title icon text command keymap)
  (unless (string? title)
    (assertion-violation 'ui:define-action "a title that is not a string" title))
  (unless (symbol? icon)
    (assertion-violation 'ui:define-action "not an icon's name" icon))
  (unless (string? text)
    (assertion-violation 'ui:define-action "an icon's text that is not a string" text))
  (unless (commands:command? command)
    (assertion-violation 'ui:define-action "not a command" command))
  (for-each (lambda (key) (keys:bind! keymap key command))
            '("<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore))
            '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>"))
  (%make-action title icon text command keymap))

(define-syntax define-action
  (lambda (x)
    (syntax-case x ()
      [(_ id clause ...)
       (identifier? #'id)
       (let loop ([clauses #'(clause ...)] [found '()])
         (if (null? clauses)
             (let ([given (lambda (name)
                            (cond
                              [(assq name found) => cdr]
                              [else (syntax-violation 'ui:define-action "a title, an icon and a command clause are required" x)]))])
               (with-syntax ([id-keys (datum->syntax #'id (string->symbol (string-append (symbol->string (syntax->datum #'id)) "-keys")))]
                             [title (given 'title)] [(icon text) (given 'icon)] [command (given 'command)])
                 #'(begin
                     (tables:define-table id-keys "The keys of an action's button.")
                     (define-public id (%bound-action title icon text command id-keys)))))
             (let* ([c (car clauses)]
                    [entry (syntax-case c ()
                             [(k e) (memq (syntax->datum #'k) '(title command)) (cons (syntax->datum #'k) #'e)]
                             [(k name text) (eq? (syntax->datum #'k) 'icon) (cons 'icon #'(name text))]
                             [_ (syntax-violation 'ui:define-action "invalid clause" x c)])])
               (when (assq (car entry) found)
                 (syntax-violation 'ui:define-action "clause given twice" x c))
               (loop (cdr clauses) (cons entry found)))))]
      [_ (syntax-violation 'ui:define-action "expected (ui:define-action id (title string) (icon name text) (command command))" x)])))

(define (%mouse-key? key)
  (let ([n (string-length key)])
    (and (fx> n 3) (char=? (string-ref key (fx- n 1)) #\>) (char-numeric? (string-ref key (fx- n 2)))
         (char=? (string-ref key (fx- n 3)) #\-))))

;; The keymaps of the view itself, not those in force for the client,
;; which are the selected view's and an open menu's or prompt's.
(define (%keymaps-in view)
  (append (views:with-view view (append (%tree-row-keymaps #f #f) (views:keymaps view) (modes:active-keymaps #f #f)))
          (cons keys:global '())))

(define (%with-prefix-keymaps keymaps)
  (let walk ([keymaps keymaps] [found '()])
    (fold-left
      (lambda (found keymap)
        (if (memq keymap found)
            found
            (walk (filter tables:table? (map cdr (keys:bindings keymap))) (cons keymap found))))
      found keymaps)))

(define (%key-of-each-command keymaps)
  (let ([found (make-eq-hashtable)])
    (for-each
      (lambda (decided)
        (for-each
          (lambda (binding)
            (let* ([keys (keys:sequence-keys (car binding))] [n (length keys)] [old (eq-hashtable-ref found (cdr binding) #f)])
              (unless (or (exists %mouse-key? keys) (and old (fx<= (cdr old) n)))
                (eq-hashtable-set! found (cdr binding) (cons (car binding) n)))))
          (cdr decided)))
      (keys:bindings-in keymaps))
    found))

(define-record-type %known-keys
  (sealed #t)
  (fields keymaps versions table))

(define %known (make-weak-eq-hashtable))

(define (%current? known keymaps)
  (and (let same ([a (%known-keys-keymaps known)] [b keymaps])
         (if (or (null? a) (null? b)) (and (null? a) (null? b)) (and (eq? (car a) (car b)) (same (cdr a) (cdr b)))))
       (for-all (lambda (v) (fx= (tables:version (car v)) (cdr v))) (%known-keys-versions known))))

;; Kept until a keymap changes: the walk through every binding of every
;; keymap took half of each screen's draw with a panel open.
(define (%typed-keys view)
  (let ([keymaps (%keymaps-in view)] [known (eq-hashtable-ref %known view #f)])
    (if (and known (%current? known keymaps))
        (%known-keys-table known)
        (let ([table (%key-of-each-command keymaps)])
          (eq-hashtable-set! %known view
            (make-%known-keys keymaps (map (lambda (k) (cons k (tables:version k))) (%with-prefix-keymaps keymaps)) table))
          table))))

(define (%draw-action action keys mark)
  (let* ([title (action-title action)] [key (eq-hashtable-ref keys (action-command action) #f)])
    (haml (:button.ui-action ([type "button"] [tabindex "-1"] [aria-label title]
                              [title (if key (string-append title "  " (car key)) title)] [data-tuna-at mark])
            (icons:icon (%action-icon action) (%action-text action))))))

;; The part tells a click on an action from any other click on its row.
(define %action-part "ui:action")

(define draw-actions
  (case-lambda
    [(view actions) (draw-actions view actions #f)]
    [(view actions mark)
     (%check-view 'ui:draw-actions view)
     (unless (and (list? actions) (for-all action? actions))
       (assertion-violation 'ui:draw-actions "not a list of actions" actions))
     (unless (or (not mark) (procedure? mark))
       (assertion-violation 'ui:draw-actions "not a procedure or #f" mark))
     (let* ([d (let ([d (%current-tree-drawing)]) (and d (eq? (%tree-drawing-view d) view) d))]
            [keys (cond
                    [(null? actions) #f]
                    [(not d) (%typed-keys view)]
                    [else
                     (or (%tree-drawing-typed-keys d)
                         (let ([keys (%typed-keys view)]) (%tree-drawing-typed-keys-set! d keys) keys))])]
            [mark (cond
                    [mark]
                    [d (lambda (a) (%keymap-mark-once d (%action-keymap a) %action-part))]
                    [else (lambda (a) (views:keymap-mark (%action-keymap a) %action-part))])])
       (haml (:span.ui-actions (map (lambda (a) (%draw-action a keys (mark a))) actions))))]))

(define (draw-field content placeholder below)
  (unless (or (html? content) (and (list? content) (for-all html? content)))
    (assertion-violation 'ui:draw-field "not HTML" content))
  (unless (or (not placeholder) (string? placeholder))
    (assertion-violation 'ui:draw-field "not a string or #f" placeholder))
  (unless (and (list? below) (for-all html? below))
    (assertion-violation 'ui:draw-field "not a list of HTML" below))
  (haml (:div.ui-field-area
          (:div.ui-field
            content
            (when placeholder (:span.ui-field-placeholder placeholder)))
          below)))

;; A list whose click selects leaves every click to the keymaps around it,
;; so the global map's press selects the view and moves point to the row.
(define (%choosing-keymaps client posn)
  (if posn
      (let-values ([(v p) (place posn)])
        (let ([node (and v p (list-at v p))])
          (cond
            [(not (and node (chooses? node))) '()]
            [(row-atom? (views:posn-node posn)) `(,row-keys ,list-click-keys)]
            [else `(,list-click-keys)])))
      '()))

(define (%disabled-keymaps client posn)
  (let-values ([(v p) (place posn)])
    (let ([button (and v p (button-at v p))])
      (if (and button (disabled? button)) (cons disabled-keys '()) '()))))

(define label
  (case-lambda
    [(text) (label text "")]
    [(text class)
     (unless (string? text)
       (assertion-violation 'ui:label "not a string" text))
     (unless (string? class)
       (assertion-violation 'ui:label "not a string" class))
     (haml (:span.ui-label ([class (and (not (string=? class "")) class)]) text))]))

(define (row . items)
  (for-each (lambda (item) (unless (html? item) (assertion-violation 'ui:row "not HTML" item))) items)
  (haml (:div.ui-row items)))

(define marked-button
  (case-lambda
    [(keymap text) (marked-button keymap text #f)]
    [(keymap text part)
     (unless (tables:table? keymap)
       (assertion-violation 'ui:marked-button "not a keymap" keymap))
     (unless (string? text)
       (assertion-violation 'ui:marked-button "not a string" text))
     (unless (or (not part) (string? part))
       (assertion-violation 'ui:marked-button "not a string or #f" part))
     (haml (:button.ui-button ([type "button"] [tabindex "-1"]
                               [data-tuna-at (if part (views:keymap-mark keymap part) (views:keymap-mark keymap))])
             text))]))

(define (choices keymap label on entries)
  "Returns a group of buttons named LABEL, of which the one whose part is ON is pressed, or none for #f. ENTRIES are lists of a part and its text, and of a title where there is one; a click on a button runs what KEYMAP binds to it, and the part names which."
  (unless (tables:table? keymap)
    (assertion-violation 'ui:choices "not a keymap" keymap))
  (unless (and (string? label) (or (not on) (string? on)))
    (assertion-violation 'ui:choices "not a label and a part or #f" label on))
  (unless (and (list? entries) (for-all (lambda (e) (and (list? e) (memv (length e) '(2 3)) (for-all string? e))) entries))
    (assertion-violation 'ui:choices "not lists of a part, a text and perhaps a title" entries))
  (haml (:span.ui-choices ([role "group"] [aria-label label])
          (map (lambda (entry)
                 (haml (:button ([type "button"] [tabindex "-1"] [title (and (pair? (cddr entry)) (caddr entry))]
                                 [aria-pressed (if (equal? on (car entry)) "true" "false")]
                                 [data-tuna-at (views:keymap-mark keymap (car entry))])
                         (cadr entry))))
               entries))))

(define (button-row . arguments)
  (let-values ([(column items) (if (and (pair? arguments) (fixnum? (car arguments)))
                                   (values (car arguments) (cdr arguments))
                                   (values 0 arguments))])
    (unless (fx>= column 0)
      (assertion-violation 'ui:button-row "not a column" column))
    (for-each (lambda (item) (unless (html? item) (assertion-violation 'ui:button-row "not HTML" item))) items)
    (let ([separated (if (null? items)
                         items
                         (cons (car items)
                               (map (lambda (item) `(,(haml (:span.ui-button-row-separator ([aria-hidden "true"]) "|")) ,item))
                                    (cdr items))))])
      (haml (:div.ui-button-row ([style (and (fx> column 0) (string-append "--ui-button-row-indent:" (number->string column)))])
              separated)))))

;; A heading goes beside its row's element, not inside it: that element
;; carries the row's position, so a click on the heading would choose the
;; row, the cursor's outline would surround the heading too, and a sticky
;; heading could not outlast its own row. The first row drawn gets its
;; heading whatever the row before it, so a run that starts inside a
;; group still names it.
(define (%with-heading child html)
  (let* ([d (current-drawing)] [state (and d (drawing-rows d))])
    (if (and state (row-atom? child) (not (rows-failed? state)))
        (let* ([i (fx- (document:node-start child) (drawing-start d) 1)] [h (heading-of state i)]
               [shown? (and h (not (and (eqv? (drawing-last d) (fx- i 1))
                                        (drawing-last-heading d) (string=? (drawing-last-heading d) h))))])
          (drawing-last-set! d i)
          (drawing-last-heading-set! d h)
          (if (and shown? (not (rows-failed? state)))
              `(,(haml (:li.ui-list-heading (:span h))) ,html)
              html))
        html)))

;; Rows drawn before one that raised are drawn again, as nothing, so the
;; list is drawn empty from the draw that failed.
(define (%draw-list node view)
  (define (draw)
    (with-drawing node view
      (lambda ()
        (haml (:ul.ui-list ([data-tuna-at (and (chooses? node) (views:keymap-mark list-click-keys))])
                (views:draw-children view node %with-heading))))))
  (let* ([state (list-state (views:buffer view) node)] [failed? (and state (rows-failed? state))] [html (draw)])
    (if (and state (not failed?) (rows-failed? state)) (draw) html)))

(define (%draw-list-row node view)
  (let* ([d (current-drawing)] [state (and d (drawing-rows d))]
         [i (and d (fx- (document:node-start node) (drawing-start d) 1))])
    (if (and state (not (rows-failed? state)) (fx< i (rows-count state)))
        (guard (c [(failure? c) (rows-failed?-set! state #t) (report c) '()])
          (haml (:li.ui-list-row ([aria-current (and (eqv? i (drawing-selected d)) "true")] [data-tuna-at (drawing-row-mark d)])
                  ((rows-draw state) i))))
        '())))

;; Rows go only when ui writes them, which asks no kind. Text, which the
;; list's content refuses anyway, is consented to: refusing it would also
;; refuse the probe that makes the place before a row a stop, and point
;; could not rest on the first row of a list inside other text.
(define (%keep-rows node edit)
  (and (fx= (buffers:piece-length (buffers:edit-removed edit)) 0)
       (let ([inserted (buffers:piece-document (buffers:edit-inserted edit))])
         (let loop ([p 0])
           (or (fx= p (document:length inserted))
               (and (char? (document:token inserted p)) (loop (fx+ p 1))))))))

(buffers:define-kind list (content nodes) (consent %keep-rows) (keymap list-keys) (draw %draw-list))

(buffers:define-kind %list-row (content atom) (draw %draw-list-row))

(define %list-kind (buffers:kind-name (buffers:constructor-kind list)))

(define %row-kind (buffers:kind-name (buffers:constructor-kind %list-row)))

(define (%check-list who b node)
  (let ([current (and (document:node? node)
                      (let ([doc (buffers:document b)] [s (document:node-start node)])
                        (and (fx< s (document:length doc)) (document:token doc s))))])
    (unless (and (list-node? current) (fx= (document:node-end current) (document:node-end node)))
      (assertion-violation who "not a list of the buffer" node))
    (unless (memq (document:node-attribute current 'click 'choose) '(choose select))
      (assertion-violation who "a list's click is neither choose nor select" (document:node-attribute current 'click #f)))
    current))

(define (%check-view who view)
  (unless (views:view? view)
    (assertion-violation who "not a view" view))
  (or (views:buffer view)
      (assertion-violation who "the view shows no buffer" view)))

(define (%check-count who n)
  (unless (and (fixnum? n) (fx>= n 0))
    (assertion-violation who "not a count" n)))

(define (%no-heading i) #f)

;; The rows are not the buffer's text, so writing them is silent.
(define (%write-rows! b node start end count generation)
  (buffers:with-silent-edits b
    (buffers:splice! b start end (document:repeat (document:from-datum (row-datum generation)) count))))

;; Each view selecting a row keeps its index, clamped to the new rows, and
;; shows it, rather than whatever row took its place.
(define set-rows!
  (case-lambda
    [(buffer node count draw-row choose) (set-rows! buffer node count draw-row choose %no-heading)]
    [(buffer node count draw-row choose heading)
     (unless (buffers:buffer? buffer)
       (assertion-violation 'ui:set-rows! "not a buffer" buffer))
     (%check-count 'ui:set-rows! count)
     (unless (procedure? draw-row)
       (assertion-violation 'ui:set-rows! "not a procedure" draw-row))
     (unless (procedure? choose)
       (assertion-violation 'ui:set-rows! "not a procedure" choose))
     (unless (procedure? heading)
       (assertion-violation 'ui:set-rows! "not a procedure" heading))
     (let* ([node (%check-list 'ui:set-rows! buffer node)]
            [state (set-list-state! buffer node count draw-row heading choose)]
            [s (document:node-start node)]
            [selections (fold-left (lambda (acc v)
                                     (let ([i (selected-index node (views:point v))])
                                       (if i (cons (cons v i) acc) acc)))
                                   '() (views:showing buffer))])
       (%write-rows! buffer node (fx+ s 1) (fx- (document:node-end node) 1) count (rows-generation state))
       (unless (fx= count 0)
         (let ([node (document:token (buffers:document buffer) s)])
           (for-each (lambda (sel) (views:set-point! (car sel) (index-position node (fxmin (cdr sel) (fx- count 1)))))
                     selections))))]))

(define (add-rows! buffer node count)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'ui:add-rows! "not a buffer" buffer))
  (%check-count 'ui:add-rows! count)
  (let* ([node (%check-list 'ui:add-rows! buffer node)]
         [state (or (list-state buffer node) (assertion-violation 'ui:add-rows! "the list has no rows set" node))]
         [end (fx- (document:node-end node) 1)])
    (unless (fx= count 0)
      (%write-rows! buffer node end end count (rows-generation state))
      (rows-count-set! state (fx+ (rows-count state) count)))))

(define (selected-row node view)
  (let ([b (%check-view 'ui:selected-row view)])
    (view-selected-index (%check-list 'ui:selected-row b node) view)))

(define (select-row! node view index)
  (let ([b (%check-view 'ui:select-row! view)])
    (unless (or (not index) (and (fixnum? index) (fx>= index 0)))
      (assertion-violation 'ui:select-row! "not a row index or #f" index))
    ;; With no row selected point rests on the first, so the view shows
    ;; the list's start, as Vertico shows it while its prompt is selected,
    ;; and follows point as it does with a row selected.
    (let* ([node (%check-list 'ui:select-row! b node)] [n (row-count node)])
      (views:set-node-state! view node (and (not index) 'none))
      (cond
        [(not index) (views:set-point! view (index-position node 0))]
        [(fx> n 0) (views:set-point! view (index-position node (fxmin index (fx- n 1))))]))))

(define (describe-list node view)
  (let* ([b (%check-view 'ui:describe-list view)] [node (%check-list 'ui:describe-list b node)]
         [i (view-selected-index node view)])
    (and i (format "row ~a of ~a" (fx+ i 1) (row-count node)))))

(define (%list-here who)
  (let ([v (views:current)])
    (unless v
      (assertion-violation who "no view is current"))
    (let ([node (list-at v (views:point v))])
      (unless node
        (assertion-violation who "the cursor is in no list"))
      (values v node))))

(define (%move-row who n)
  (unless (fixnum? n)
    (assertion-violation who "not a count" n))
  (let-values ([(v node) (%list-here who)])
    (let ([i (selected-row node v)])
      (cond
        [i (select-row! node v (fxmax 0 (fx+ i n)))]
        [(fx> n 0) (select-row! node v (fx- n 1))]))))

(commands:define-command (next-row [n (commands:prefix-number)])
  "Selects the row n after the selected one in the list holding the cursor, stopping at the last."
  (%move-row 'ui:next-row n))

(commands:define-command (previous-row [n (commands:prefix-number)])
  "Selects the row n before the selected one in the list holding the cursor, stopping at the first."
  (%move-row 'ui:previous-row (fx- 0 n)))

(define (%choose! v node i)
  (let ([state (list-state (views:buffer v) node)])
    (when (and state (not (rows-failed? state)) (fx< i (rows-count state)))
      (with-exception-handler
        (lambda (c)
          (when (failure? c) (rows-failed?-set! state #t))
          (raise-continuable c))
        (lambda () ((rows-choose state) i))))))

;; A click on a heading names the list's own node, whose position views
;; gives as its first row's, so the clicked node, not the position, tells
;; a row from a heading.
(commands:define-command (choose-row)
  "Calls the list's choose procedure with its selected row; run by a click, selects and chooses the row clicked, and does nothing for a click on no row, such as on a heading."
  (let ([posn (clicked-posn)])
    (if posn
        (let* ([v (views:posn-view posn)] [p (views:posn-point posn)] [b (views:buffer v)]
               [node (and b p (row-atom? (views:posn-node posn)) (list-at v p))]
               [i (and node (selected-index node p))])
          (when i
            (views:set-node-state! v node #f)
            (views:set-point! v p)
            (%choose! v node i)))
        (let-values ([(v node) (%list-here 'ui:choose-row)])
          (let ([i (selected-row node v)])
            (when i (%choose! v node i)))))))

(tables:define-table section-initial-visibility
  "Section types, as keys, to show or hide: the visibility a section of that type starts with in a view when it has no hidden attribute.")

(hooks:define-hook section-visibility-choosers
  "Called with a view and a section; the first entry that returns show or hide, not #f, decides the visibility the view first gives the section.")

(hooks:define-hook section-moved
  "Called with the view and the section at point, or #f, after each section motion command and each other command that changed the section at point.")

(options:define-option highlight-current-section? #t boolean? "Whether the section at point is highlighted.")

(hooks:define-hook section-shown
  "Called with a view and a section after a command or a search shows the section in the view, which hid it.")

(hooks:define-hook section-heading-adornments
  "Called with a view and a section as its heading is drawn; each entry returns HTML drawn after the heading, which is no text of the buffer, or #f.")

(tables:define-table section-keymap "Keys in buffers of ui:section-mode and of the modes derived from it.")

(tables:define-table %section-chevron-keys)

(hooks:define-hook section-mode-hook "Called in each buffer that turns on ui:section-mode.")

(modes:define-major-mode section-mode
  (parent modes:special)
  (lighter "Sections")
  (keymap section-keymap)
  (hook section-mode-hook)
  (plugin-only #t))

(module %sections
  (section-node? section-at-position enclosing-section heading-node heading-start heading-end section-sections
   top-sections-of next-sibling previous-sibling identity-of walk-sections folded-at? hidden-in? hide! show!
   settle-visibility! repair-after-edit! opened! in-heading? empty-body? record-section! current-section-of)

  (define (section-node? n)
    (and (document:node? n) (not (document:atom? n))
         (let ([kind (document:node-kind n)])
           (or (eq? kind %section-kind) (tables:ref %section-kinds kind #f)))))

  (define (enclosing-section doc p)
    (let loop ([n (and (fx< p (document:length doc)) (document:enclosing doc p))])
      (cond
        [(not n) #f]
        [(section-node? n) n]
        [else (loop (document:enclosing doc (document:node-start n)))])))

  ;; A position before a section's opening is its parent's, so the
  ;; innermost section holding a position is the one whose content does.
  (define (section-at-position doc p) (enclosing-section doc p))

  (define (heading-node section)
    (let ([first #f] [at (fx+ (document:node-start section) 1)])
      (document:for-each-child section at (fx+ at 1) (lambda (child at) (set! first child)))
      first))

  (define (heading-start section) (fx+ (document:node-start (heading-node section)) 1))

  ;; The heading's line break, where a hidden section's fold starts, so
  ;; the cursor can rest at the end of the heading and nowhere in the
  ;; body.
  (define (heading-end section) (fx- (document:node-end (heading-node section)) 2))

  (define (in-heading? section p)
    (fx<= (heading-start section) p (heading-end section)))

  (define (empty-body? section)
    (fx= (document:node-end (heading-node section)) (fx- (document:node-end section) 1)))

  ;; A section is a block, and a node holding text holds no block, so a
  ;; walk leaves a node at its first text.
  (define (for-each-block n start end proc)
    (call/1cc
      (lambda (k)
        (document:for-each-child n start end
          (lambda (child at)
            (cond
              [(string? child) (k (void))]
              [(not (document:atom? child)) (proc child)]))))))

  (define (sections-below node)
    (let ([found '()])
      (let walk ([n node])
        (for-each-block n (document:node-start n) (document:node-end n)
          (lambda (child)
            (if (section-node? child)
                (set! found (cons child found))
                (walk child)))))
      (reverse found)))

  (define (section-sections section) (sections-below section))

  (define (top-sections-of doc)
    (if (fx= (document:length doc) 0) '() (sections-below (document:token doc 0))))

  (define (siblings doc section)
    (let ([parent (enclosing-section doc (document:node-start section))])
      (if parent (section-sections parent) (top-sections-of doc))))

  (define (same? a b) (fx= (document:node-start a) (document:node-start b)))

  (define (next-sibling doc section)
    (let loop ([ss (siblings doc section)])
      (cond
        [(null? ss) #f]
        [(same? (car ss) section) (and (pair? (cdr ss)) (cadr ss))]
        [else (loop (cdr ss))])))

  (define (previous-sibling doc section)
    (let loop ([ss (siblings doc section)] [before #f])
      (cond
        [(null? ss) #f]
        [(same? (car ss) section) before]
        [else (loop (cdr ss) (car ss))])))

  (define (key-of section)
    (cons (document:node-attribute section 'type) (document:node-attribute section 'value)))

  (define (identity-of doc section)
    (let loop ([s section] [acc '()])
      (if s
          (loop (enclosing-section doc (document:node-start s)) (cons (key-of s) acc))
          (reverse acc))))

  (define (walk-below node identity proc)
    (let walk ([n node] [identity identity])
      (for-each-block n (document:node-start n) (document:node-end n)
        (lambda (child)
          (if (section-node? child)
              (let ([identity (cons (key-of child) identity)])
                (proc child identity)
                (walk child identity))
              (walk child identity))))))

  (define (walk-sections doc proc)
    (when (fx> (document:length doc) 0)
      (walk-below (document:token doc 0) '() proc)))

  (define (folds-of view section) (views:folds-at view (heading-end section)))

  (define (own-fold? section folds)
    (let ([start (heading-end section)])
      (exists (lambda (f) (fx= (car f) start)) folds)))

  (define (folded-at? view section) (own-fold? section (folds-of view section)))

  ;; A section with no body has nothing to hide, as in Magit; a fold
  ;; there would hold only the heading's line break.
  (define (add-fold! view section)
    (unless (empty-body? section)
      (let ([start (heading-end section)] [end (fx- (document:node-end section) 1)])
        (when (fx< start (views:point view) end)
          (views:set-point! view (heading-start section)))
        (views:fold! view start end))))

  (define (remove-fold! view section)
    (let ([start (heading-end section)])
      (views:replace-folds! view (filter (lambda (f) (fx= (views:fold-start f) start)) (views:folds view)) '())))

  ;; Each view's visibility of each section of a buffer, by identity, as
  ;; Magit keeps it: folds alone lose it, since a refresh that replaces a
  ;; heading's line break or a closing moves or drops the fold, and a
  ;; section that goes and comes back has none. The version is the
  ;; buffer's, once the view's folds follow the record.
  (define-record-type visibilities
    (sealed #t)
    (fields table (mutable version)))

  (define records (make-weak-eq-hashtable))

  (define (visibilities-of view buffer)
    (let ([buffers (or (eq-hashtable-ref records view #f)
                       (let ([t (make-weak-eq-hashtable)]) (eq-hashtable-set! records view t) t))])
      (or (eq-hashtable-ref buffers buffer #f)
          (let ([r (make-visibilities (make-hashtable equal-hash equal?) #f)])
            (eq-hashtable-set! buffers buffer r)
            r))))

  (define (first-visibility view section)
    (or (exists (lambda (entry)
                  (let ([v (entry view section)])
                    (and (memq v '(show hide)) v)))
                (hooks:entries section-visibility-choosers))
        (let ([hidden (document:node-attribute section 'hidden 'none)])
          (cond
            [(eq? hidden 'none) (tables:ref section-initial-visibility (document:node-attribute section 'type) 'show)]
            [hidden 'hide]
            [else 'show]))))

  ;; A section with no record keeps a fold the view already has, as one
  ;; views restores with a buffer it showed before.
  (define (visibility view record section identity folds)
    (let ([table (visibilities-table record)])
      (or (hashtable-ref table identity #f)
          (let ([v (if (own-fold? section (or folds (folds-of view section))) 'hide (first-visibility view section))])
            (hashtable-set! table identity v)
            v))))

  (define (record! view section v)
    (let ([b (views:buffer view)])
      (hashtable-set! (visibilities-table (visibilities-of view b)) (identity-of (buffers:document b) section) v)))

  ;; Folds inside a hidden section are left as they are: showing it
  ;; derives them again.
  (define (derive! view record section identity hidden-above?)
    (if hidden-above?
        (begin (visibility view record section identity #f) #t)
        (let* ([folds (folds-of view section)] [folded? (own-fold? section folds)]
               [hidden? (eq? (visibility view record section identity folds) 'hide)])
          (cond
            [(and hidden? (not folded?)) (add-fold! view section)]
            [(and folded? (not hidden?)) (remove-fold! view section)])
          hidden?)))

  (define (derive-below! view record node identity)
    (let walk ([n node] [identity identity])
      (for-each-block n (document:node-start n) (document:node-end n)
        (lambda (child)
          (if (section-node? child)
              (let ([identity (cons (key-of child) identity)])
                (unless (derive! view record child identity #f)
                  (walk child identity)))
              (walk child identity))))))

  ;; A view's fold answers for what it shows, since views opens a fold
  ;; that holds a cursor; the record answers inside a hidden section.
  (define (hidden-in? view section)
    (or (folded-at? view section)
        (let* ([b (views:buffer view)] [doc (buffers:document b)])
          (and (eq? (visibility view (visibilities-of view b) section (identity-of doc section) #f) 'hide)
               (let up ([s (enclosing-section doc (document:node-start section))])
                 (and s (or (hidden-in? view s) (up (enclosing-section doc (document:node-start s))))))))))

  (define (hide! view section)
    (record! view section 'hide)
    (unless (folded-at? view section)
      (add-fold! view section)))

  ;; As magit-section-show, the children take the visibility the view
  ;; recorded for them.
  (define (show! view section)
    (let* ([b (views:buffer view)] [record (visibilities-of view b)] [table (visibilities-table record)]
           [identity (identity-of (buffers:document b) section)] [folds (folds-of view section)]
           [folded? (own-fold? section folds)]
           [hidden? (or folded? (eq? (hashtable-ref table identity #f) 'hide))])
      (hashtable-set! table identity 'show)
      (when hidden?
        (when folded? (remove-fold! view section))
        (derive-below! view record section identity)
        (section-shown view section))))

  ;; As magit-section-show when a search or motion opens a section, so
  ;; a refresh keeps it open. A cursor's opening is told after the draw,
  ;; and a refresh in between may have hidden the section again.
  (define (opened! view start)
    (let* ([b (views:buffer view)] [s (section-at-position (buffers:document b) start)])
      (when (and s (fx= (heading-end s) start) (not (folded-at? view s)))
        (let ([record (visibilities-of view b)] [identity (identity-of (buffers:document b) s)])
          (hashtable-set! (visibilities-table record) identity 'show)
          (settle-visibility! view)
          (derive-below! view record s identity)
          (section-shown view s)))))

  ;; An edit moves or strands folds only where it begins and ends. A
  ;; section whose opening it inserted has new identities inside it; a
  ;; section it only enters keeps its own.
  (define (repair! view record doc start end same-key?)
    (let ([n (document:length doc)])
      (views:unfold! view start)
      (views:unfold! view end)
      (when (fx< start n)
        (let walk ([node (document:token doc 0)] [identity '()] [hidden-above? #f])
          (for-each-block node start (fxmin n (fxmax end (fx+ start 1)))
            (lambda (child)
              (let ([at (document:node-start child)])
                (cond
                  [(fx>= at end) (void)]
                  [(not (section-node? child)) (walk child identity hidden-above?)]
                  [(fx< at start)
                   (let ([identity (cons (key-of child) identity)])
                     (walk child identity (derive! view record child identity hidden-above?)))]
                  [else
                   (let ([identity (cons (key-of child) identity)])
                     (unless (or (derive! view record child identity hidden-above?) same-key?)
                       (derive-below! view record child identity)))]))))))))

  ;; An edit that replaces only a section's opening, keeping its type and
  ;; value, changes no identity inside it.
  (define (same-key-opening? edit)
    (let ([removed (buffers:piece-document (buffers:edit-removed edit))]
          [inserted (buffers:piece-document (buffers:edit-inserted edit))])
      (and (fx= (document:length removed) 1) (fx= (document:length inserted) 1)
           (let ([old (document:token removed 0)] [new (document:token inserted 0)])
             (and (section-node? old) (section-node? new) (equal? (key-of old) (key-of new)))))))

  (define (repair-after-edit! view buffer edit)
    (let ([record (visibilities-of view buffer)] [version (buffers:edit-version edit)])
      (when (eqv? (visibilities-version record) (fx- version 1))
        (when (buffers:edit-moves? edit)
          (let ([start (buffers:edit-start edit)])
            (repair! view record (buffers:document buffer) start
                     (fx+ start (buffers:piece-length (buffers:edit-inserted edit)))
                     (same-key-opening? edit))))
        (visibilities-version-set! record version))))

  ;; views keeps the folds of a buffer a view showed before, moved by the
  ;; edits made since, so those edits can have stranded them as any edit
  ;; can.
  (define (settle-visibility! view)
    (let ([b (views:buffer view)])
      (when b
        (let ([record (visibilities-of view b)] [now (buffers:version b)])
          (unless (eqv? (visibilities-version record) now)
            (let ([doc (buffers:document b)]
                  [missed (and (visibilities-version record) (buffers:edits-since b (visibilities-version record)))])
              (cond
                [missed
                 (for-each
                   (lambda (e)
                     (when (buffers:edit-moves? e)
                       (let ([start (buffers:edit-start e)] [version (buffers:edit-version e)])
                         (repair! view record doc (buffers:map-position b start version)
                                  (buffers:map-position b (fx+ start (buffers:piece-length (buffers:edit-inserted e))) version)
                                  #f))))
                   missed)]
                [(fx> (document:length doc) 0) (derive-below! view record (document:token doc 0) '())]))
            (visibilities-version-set! record now))))))

  (define last-sections (make-weak-eq-hashtable))

  (define (current-section-of view)
    (let ([b (views:buffer view)])
      (and b (section-at-position (buffers:document b) (views:point view)))))

  (define (record-section! view)
    (let* ([b (views:buffer view)] [s (current-section-of view)]
           [identity (and s (identity-of (buffers:document b) s))]
           [changed? (not (equal? identity (eq-hashtable-ref last-sections view 'none)))])
      (eq-hashtable-set! last-sections view identity)
      changed?)))

(import %sections)

(define (%section-buffer? b)
  (and b (buffers:live? b) (modes:derived? (modes:major-mode b) section-mode)))

(define (%draw-section node view)
  (let* ([b (views:buffer view)]
         [current? (and (highlight-current-section?) b
                        (let ([s (section-at-position (buffers:document b) (views:point view))])
                          (and s (fx= (document:node-start s) (document:node-start node)))))]
         [hidden? (folded-at? view node)])
    (haml (:section ([class (string-append "ui-section" (if current? " current" "") (if hidden? " hidden" ""))]
                     [data-type (symbol->string (document:node-attribute node 'type))])
            (views:draw-children view node)))))

(define (%draw-section-heading node view)
  (let* ([b (views:buffer view)]
         [section (and b (enclosing-section (buffers:document b) (document:node-start node)))]
         [hidden? (and section (folded-at? view section))]
         [chevron (if (and section (empty-body? section))
                      '()
                      (haml (:span.ui-section-chevron ([data-tuna-at (views:keymap-mark %section-chevron-keys)] [aria-hidden "true"])
                              (if hidden? (icons:icon 'chevron-right "▸") (icons:icon 'chevron-down "▾")))))]
         [ellipsis (if hidden? (haml (:span.ui-section-ellipsis "…")) '())]
         [adornments (if section
                         (fold-right (lambda (entry acc) (let ([h (entry view section)]) (if h (cons h acc) acc)))
                                     '() (hooks:entries section-heading-adornments))
                         '())])
    (haml (:div.ui-section-heading ([data-landing])
            chevron
            (views:draw-children view node)
            ellipsis
            adornments))))

(buffers:define-kind %section (content nodes) (draw %draw-section))

(buffers:define-kind %section-heading (draw %draw-section-heading))

(buffers:define-kind %section-text)

(define %section-kind (buffers:kind-name (buffers:constructor-kind %section)))

(define (%with-newline s)
  (if (and (fx> (string-length s) 0) (char=? (string-ref s (fx- (string-length s) 1)) #\newline))
      s
      (string-append s "\n")))

(define (%make-section who node attributes heading body)
  (unless (and (list? attributes) (for-all (lambda (a) (and (pair? a) (symbol? (car a)))) attributes))
    (assertion-violation who "not an association list of attributes" attributes))
  (let ([type (assq 'type attributes)])
    (unless (and type (symbol? (cdr type)))
      (assertion-violation who "a section's type is not a symbol" (and type (cdr type))))
    (unless (or (string? heading) (list? heading))
      (assertion-violation who "not a heading's text or inline content" heading))
    (let* ([value (cond [(assq 'value attributes) => cdr] [else #f])]
           [attributes (if (assq 'value attributes) attributes (append attributes '((value . #f))))]
           [attributes (if (assq 'key attributes) attributes (append attributes `((key . (,(cdr type) . ,value)))))])
      (apply node attributes
             (apply %section-heading '() (append (if (string? heading) `(,heading) heading) '("\n")))
             (map (lambda (item) (if (string? item) (%section-text '() (%with-newline item)) item)) body)))))

(define (section attributes heading . body) (%make-section 'ui:section %section attributes heading body))

(tables:define-table %section-kinds)

(define (%add-section-kind! node)
  (tables:set! %section-kinds (buffers:kind-name (buffers:constructor-kind node))))

(define-syntax define-section-kind
  (lambda (x)
    (syntax-case x ()
      [(_ id)
       (identifier? #'id)
       (let ([name (symbol->string (syntax->datum #'id))])
         (with-syntax ([id-keys (datum->syntax #'id (string->symbol (string-append name "-keys")))]
                       [node (datum->syntax #'id (string->symbol (string-append "%" name "-node")))])
           #'(begin
               (tables:define-table id-keys "The keys of a section kind.")
               (buffers:define-kind node (content nodes) (draw %draw-section) (keymap id-keys))
               (define-values () (begin (%add-section-kind! node) (values)))
               (define-public id (lambda (attributes heading . body) (%make-section 'ui:define-section-kind node attributes heading body))))))]
      [_ (syntax-violation 'ui:define-section-kind "expected (ui:define-section-kind id)" x)])))

(define (%check-view-buffer who view)
  (unless (views:view? view)
    (assertion-violation who "not a view" view))
  (or (views:buffer view)
      (assertion-violation who "the view shows no buffer" view)))

(define (%check-section who section)
  (unless (section-node? section)
    (assertion-violation who "not a section" section)))

(define section-at
  (case-lambda
    [(view)
     (%check-view-buffer 'ui:section-at view)
     (section-at view (views:point view))]
    [(view position)
     (let ([b (%check-view-buffer 'ui:section-at view)])
       (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document b))))
         (assertion-violation 'ui:section-at "not a position of the buffer" position))
       (section-at-position (buffers:document b) position))]))

(define (section-type section)
  (%check-section 'ui:section-type section)
  (document:node-attribute section 'type))

(define (section-value section)
  (%check-section 'ui:section-value section)
  (document:node-attribute section 'value))

(define (section-parent section buffer)
  (%check-section 'ui:section-parent section)
  (enclosing-section (buffers:document buffer) (document:node-start section)))

(define (section-children section)
  (%check-section 'ui:section-children section)
  (section-sections section))

(define (top-sections buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'ui:top-sections "not a buffer" buffer))
  (top-sections-of (buffers:document buffer)))

(define (section-identity section buffer)
  (%check-section 'ui:section-identity section)
  (identity-of (buffers:document buffer) section))

(define (find-section buffer identity)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'ui:find-section "not a buffer" buffer))
  (call/1cc
    (lambda (k)
      (walk-sections (buffers:document buffer)
        (lambda (section found) (when (equal? found identity) (k section))))
      #f)))

(define (section-heading-start section)
  (%check-section 'ui:section-heading-start section)
  (heading-start section))

;; As Magit's magit-region-sections: the region starts in one section's
;; heading and ends in a later sibling's.
(define (section-selection view)
  (let* ([b (%check-view-buffer 'ui:section-selection view)] [doc (buffers:document b)]
         [ranges (views:region-bounds view)])
    (and (pair? ranges)
         (let* ([start (caar ranges)] [end (cdar ranges)]
                [first (section-at-position doc start)] [last (section-at-position doc end)])
           (and first last (not (fx= (document:node-start first) (document:node-start last)))
                (in-heading? first start) (in-heading? last end)
                (let loop ([s first] [acc '()])
                  (cond
                    [(not s) #f]
                    [(fx= (document:node-start s) (document:node-start last)) (reverse (cons s acc))]
                    [else (loop (next-sibling doc s) (cons s acc))])))))))

(define (section-hidden? view section)
  (%check-view-buffer 'ui:section-hidden? view)
  (%check-section 'ui:section-hidden? section)
  (settle-visibility! view)
  (hidden-in? view section))

(define (hide-section! view section)
  (%check-view-buffer 'ui:hide-section! view)
  (%check-section 'ui:hide-section! section)
  (settle-visibility! view)
  (hide! view section))

(define (show-section! view section)
  (%check-view-buffer 'ui:show-section! view)
  (%check-section 'ui:show-section! section)
  (settle-visibility! view)
  (show! view section))

;; A view's folds follow its record from its first draw of the buffer,
;; so a command or a question before then settles them first.
(define (%section-view who)
  (let ([v (views:current)])
    (unless (and v (views:buffer v))
      (assertion-violation who "no view is current"))
    (settle-visibility! v)
    v))

(define (%moved! view)
  (record-section! view)
  (section-moved view (current-section-of view)))

(define (%goto! view section) (views:set-point! view (heading-start section)))

(define (%last-shown view section)
  (let loop ([s section])
    (let ([children (section-sections s)])
      (if (or (null? children) (hidden-in? view s))
          s
          (loop (car (reverse children)))))))

(define (%forward-target view doc)
  (let* ([p (views:point view)] [s (section-at-position doc p)])
    (or (if s
            (let ([children (section-sections s)])
              (or (and (pair? children) (not (hidden-in? view s)) (car children))
                  (let up ([s s])
                    (and s (or (next-sibling doc s) (up (enclosing-section doc (document:node-start s))))))))
            (find (lambda (t) (fx> (heading-start t) p)) (top-sections-of doc)))
        (error 'ui:section-forward "No next section"))))

;; Point rests at the stop of the heading's start, which is past it when
;; the heading starts with a node, so the two are compared as places.
(define (%backward-target view doc)
  (let* ([b (views:buffer view)] [p (views:point view)] [s (section-at-position doc p)])
    (cond
      [(and s (not (eqv? (buffers:stop b p) (buffers:stop b (heading-start s))))) s]
      [else
       (let ([previous (if s
                           (previous-sibling doc s)
                           (let ([before (filter (lambda (t) (fx< (heading-start t) p)) (top-sections-of doc))])
                             (and (pair? before) (car (reverse before)))))])
         (cond
           [previous (%last-shown view previous)]
           [(and s (enclosing-section doc (document:node-start s)))]
           [else (error 'ui:section-backward "No previous section")]))])))

;; Each step moves point, so a count that runs past the last section
;; stops there with the error.
(define (%move-sections! who n forward backward)
  (unless (fixnum? n)
    (assertion-violation who "not a count" n))
  (let ([v (%section-view who)] [moved? #f])
    (dynamic-wind
      void
      (lambda ()
        (let loop ([k (fxabs n)])
          (unless (fx= k 0)
            (let ([doc (buffers:document (views:buffer v))])
              (%goto! v ((if (fx>= n 0) forward backward) v doc))
              (set! moved? #t)
              (loop (fx- k 1))))))
      (lambda () (when moved? (%moved! v))))))

(define (%forward-sibling-target view doc)
  (let ([s (section-at-position doc (views:point view))])
    (or (and s (next-sibling doc s)) (%forward-target view doc))))

(define (%backward-sibling-target view doc)
  (let ([s (section-at-position doc (views:point view))])
    (or (and s (previous-sibling doc s)) (%backward-target view doc))))

(commands:define-command (section-forward [n (commands:prefix-number)])
  "Moves point to the next visible section's heading: the first child of a shown section, else the next sibling, else the parent's next sibling; n times."
  (%move-sections! 'ui:section-forward n %forward-target %backward-target))

(commands:define-command (section-backward [n (commands:prefix-number)])
  "Moves point to the start of the section holding it; at that start, to the previous visible section; n times."
  (%move-sections! 'ui:section-backward n %backward-target %forward-target))

(commands:define-command (section-forward-sibling [n (commands:prefix-number)])
  "Moves point to the next sibling section's heading, or as ui:section-forward when there is none; n times."
  (%move-sections! 'ui:section-forward-sibling n %forward-sibling-target %backward-sibling-target))

(commands:define-command (section-backward-sibling [n (commands:prefix-number)])
  "Moves point to the previous sibling section's heading, or as ui:section-backward when there is none; n times."
  (%move-sections! 'ui:section-backward-sibling n %backward-sibling-target %forward-sibling-target))

(commands:define-command (section-up)
  "Moves point to the parent section's heading; from a top-level section, to the start of the buffer."
  (let* ([v (%section-view 'ui:section-up)] [doc (buffers:document (views:buffer v))]
         [s (section-at-position doc (views:point v))])
    (unless s
      (error 'ui:section-up "No parent section"))
    (let ([parent (enclosing-section doc (document:node-start s))])
      (if parent
          (%goto! v parent)
          (views:set-point! v 0)))
    (%moved! v)))

(define (%section-here who)
  (let* ([v (%section-view who)] [s (section-at-position (buffers:document (views:buffer v)) (views:point v))])
    (values v s)))

(commands:define-command (section-toggle)
  "Shows the section at point when hidden, else hides it."
  (let-values ([(v s) (%section-here 'ui:section-toggle)])
    (cond
      [(not s) (error 'ui:section-toggle "Cannot hide root section")]
      [(hidden-in? v s) (show! v s)]
      [else (hide! v s)])))

(define (%show-children! v children depth)
  (for-each
    (lambda (child)
      (show! v child)
      (cond
        [(not depth) (%show-children! v (section-sections child) #f)]
        [(fx> depth 0) (%show-children! v (section-sections child) (fx- depth 1))]
        [else (hide! v child)]))
    children))

(define (%show-headings! v children)
  (for-each
    (lambda (child)
      (show! v child)
      (when (or (pair? (section-sections child)) (not (%has-body? child)))
        (%show-headings! v (section-sections child))))
    children))

(define (%has-body? section)
  (fx> (fx- (document:node-end section) 1) (fx+ (heading-end section) 2)))

(define (%hidden-body? v section)
  (let ([children (section-sections section)])
    (if (pair? children)
        (exists (lambda (c) (%hidden-body? v c)) children)
        (and (%has-body? section) (hidden-in? v section)))))

(define (%cycle-children! v children hide-all!)
  (cond
    [(and (exists (lambda (c) (hidden-in? v c)) children)
          (exists (lambda (c) (pair? (section-sections c))) children))
     (%show-headings! v children)]
    [(exists (lambda (c) (%hidden-body? v c)) children)
     (%show-children! v children #f)]
    [else (hide-all!)]))

(define (%cycle-global! v)
  (let ([tops (top-sections-of (buffers:document (views:buffer v)))])
    (%cycle-children! v tops (lambda () (for-each (lambda (s) (hide! v s)) tops)))))

(commands:define-command (section-cycle)
  "Cycles the section at point: hidden, then shown with its children hidden, then its children's headings shown, then everything shown."
  (let-values ([(v s) (%section-here 'ui:section-cycle)])
    (cond
      [(not s) (%cycle-global! v)]
      [(hidden-in? v s)
       (show! v s)
       (for-each (lambda (c) (hide! v c)) (section-sections s))]
      [else (%cycle-children! v (section-sections s) (lambda () (hide! v s)))])))

(commands:define-command (section-cycle-global)
  "Cycles every top-level section: their headings shown, everything shown, or all hidden, as Magit's rule picks."
  (%cycle-global! (%section-view 'ui:section-cycle-global)))

(define (%typed-level who)
  (let* ([key (keys:command-event)]
         [c (and (string? key) (fx> (string-length key) 0) (string-ref key (fx- (string-length key) 1)))])
    (or (and c (char<=? #\1 c #\9) (fx- (char->integer c) (char->integer #\0)))
        (assertion-violation who "no digit typed" key))))

(define (%level-of doc section) (length (identity-of doc section)))

(define (%check-level who level)
  (unless (and (fixnum? level) (fx> level 0))
    (assertion-violation who "not a level" level)))

(commands:define-command (section-show-level [level (%typed-level 'ui:section-show-level)])
  "Shows the sections around point down to LEVEL and hides deeper ones; point moves to the enclosing section of that level."
  (%check-level 'ui:section-show-level level)
  (let-values ([(v s) (%section-here 'ui:section-show-level)])
    (let ([doc (buffers:document (views:buffer v))])
      (let loop ([s s] [i (if s (%level-of doc s) 0)])
        (cond
          [(not s)
           (%show-children! v (top-sections-of doc) (fx- level 1))
           (views:set-point! v 0)]
          [(fx< i level)
           (show! v s)
           (%show-children! v (section-sections s) (fx- (fx- level i) 1))
           (%goto! v s)]
          [(fx= i level) (hide! v s) (%goto! v s)]
          [else (loop (enclosing-section doc (document:node-start s)) (fx- i 1))])))))

(commands:define-command (section-show-level-everywhere [level (%typed-level 'ui:section-show-level-everywhere)])
  "Shows every section of the buffer down to LEVEL and hides deeper ones; point moves to the enclosing section of that level."
  (%check-level 'ui:section-show-level-everywhere level)
  (let-values ([(v s) (%section-here 'ui:section-show-level-everywhere)])
    (let ([doc (buffers:document (views:buffer v))])
      (let loop ([s s])
        (when (and s (fx> (%level-of doc s) level))
          (let ([parent (enclosing-section doc (document:node-start s))])
            (%goto! v parent)
            (loop parent))))
      (%show-children! v (top-sections-of doc) (fx- level 1)))))

(commands:define-command (section-mouse-toggle [event (keys:command-event)])
  "Toggles the section whose heading's chevron was clicked."
  (let* ([posn (and (keys:event? event) (keys:event-start event))]
         [v (and posn (views:posn-view posn))] [p (and posn (views:posn-point posn))]
         [b (and v (views:buffer v))]
         [s (and b p (section-at-position (buffers:document b) p))])
    (when s
      (settle-visibility! v)
      (views:set-point! v (heading-start s))
      (if (hidden-in? v s) (show! v s) (hide! v s)))))

(define (%settle-after-edit buffer edit)
  (when (%section-buffer? buffer)
    (for-each (lambda (v) (repair-after-edit! v buffer edit)) (views:showing buffer))))

(define (%note-opened view fold)
  (when (%section-buffer? (views:buffer view))
    (opened! view (views:fold-start fold))))

(define %section-buffers (make-weak-eq-hashtable))

;; A dropped view is no longer among the views showing a buffer, so the
;; views a hook is handed are looked for there, never asked for their
;; buffer.
(define (%settle-when-drawn view buffer)
  (when (and (%section-buffer? buffer) (memq view (views:showing buffer)))
    (settle-visibility! view)))

(define (%settle-on-mode)
  (let ([b (buffers:current)])
    (when b
      (eq-hashtable-set! %section-buffers b #t)
      (for-each settle-visibility! (views:showing b)))))

(define (%note-section-change command)
  (let ([v (views:current)])
    (when v
      (vector-for-each
        (lambda (b)
          (when (and (%section-buffer? b) (memq v (views:showing b)) (record-section! v))
            (section-moved v (current-section-of v))))
        (hashtable-keys %section-buffers)))))

(tables:define-table tree-keymap "Keys in trees, whose major modes are ui:tree-mode or derived from it.")

(options:define-option tree-level-opens? (lambda (row) #t) procedure?
  "A procedure of a row, a branch, that returns whether ui:tree-show-level may open it. It may pause.")

(tables:define-table tree-row-keys "Clicks on a row of a tree, looked up after the row's own keymap.")

(tables:define-table %tree-chevron-keys)

(hooks:define-hook tree-mode-hook "Called in each buffer that turns on ui:tree-mode.")

(hooks:define-hook tree-rows-changed
  "Called with a tree, current, after the rows it shows, or which of them are open, change. An entry may pause, and the command that changed them waits for it.")

(modes:define-major-mode tree-mode
  (parent modes:special)
  (lighter "Tree")
  (keymap tree-keymap)
  (hook tree-mode-hook)
  (plugin-only #t))

(define (%tree-rows? v) (and (list? v) (for-all tree:row? v)))

(define (%make-tree-row who key label keymap value branch? open? rows)
  (unless (and key (plain-data:plain-data? key))
    (assertion-violation who "a row's key is #f or not plain data" key))
  (unless (string? label)
    (assertion-violation who "a row's label is not a string" label))
  (when (exists (lambda (c) (char=? c #\newline)) (string->list label))
    (assertion-violation who "a row's label holds a line break" label))
  (unless (or (not keymap) (tables:table? keymap))
    (assertion-violation who "a row's keymap is neither a keymap nor #f" keymap))
  (unless (or (not rows) (%tree-rows? rows))
    (assertion-violation who "the rows below a row are neither a list of rows nor #f" rows))
  (tree:make-row key label keymap value branch? open? rows))

(define tree-leaf
  (case-lambda
    [(key label keymap) (tree-leaf key label keymap #f)]
    [(key label keymap value) (%make-tree-row 'ui:tree-leaf key label keymap value #f #f #f)]))

(define tree-branch
  (case-lambda
    [(key label keymap) (tree-branch key label keymap #f)]
    [(key label keymap value) (tree-branch key label keymap value #f)]
    [(key label keymap value rows) (%make-tree-row 'ui:tree-branch key label keymap value #t #f rows)]))

(define tree-open-branch
  (case-lambda
    [(key label keymap) (tree-open-branch key label keymap #f)]
    [(key label keymap value) (tree-open-branch key label keymap value #f)]
    [(key label keymap value rows) (%make-tree-row 'ui:tree-open-branch key label keymap value #t #t rows)]))

(define (%check-tree-row who row)
  (unless (tree:row? row)
    (assertion-violation who "not a row of a tree" row)))

(define (tree-row-key row)
  (%check-tree-row 'ui:tree-row-key row)
  (tree:row-key row))

(define (tree-row-value row)
  (%check-tree-row 'ui:tree-row-value row)
  (tree:row-value row))

(module %trees
  (state-of open-tree! close-tree! tree-state-buffer tree-state-model tree-state-parent tree-state-owner tree-state-draw-row
   tree-state-draw-failed? tree-state-draw-failed?-set! tree-state-drop-key tree-state-drop-key-set!
   refresh-all! refresh-below! give-rows! run-asked! expand! collapse! collapse-all! cycle! cycle-all! show-level! reveal! rename-rows!
   row-index-at label-start)

  ;; Reads are kept by key, not by node, so a branch that goes and comes
  ;; back while it is read is not read twice at once. asked are the reads
  ;; put off until a view draws the tree, each with whether it is deep.
  (define-record-type tree-state
    (sealed #t)
    (fields buffer model children draw-row parent owner reads asked
            (mutable landed) (mutable settling?) (mutable moved-points) (mutable draw-failed?) (mutable changed?) (mutable drop-key)
            (mutable reveals))
    (protocol
      (lambda (new)
        (lambda (buffer children draw-row parent)
          (new buffer (tree:make-tree) children draw-row parent (current-owner)
               (make-hashtable key-hash equal?) (make-hashtable key-hash equal?) '() #f '() #f #f #f '())))))

  ;; keys are the closed branches being read on the way to a row. They are
  ;; opened together once it is found, since each opened as it is read
  ;; would push the rows about before the user's eyes. One that waits for
  ;; the top rows holds back every change of the rows shown, since new top
  ;; rows come with nothing below them yet.
  (define-record-type reveal
    (sealed #t)
    (fields (mutable keys) (mutable holds?))
    (protocol (lambda (new) (lambda (holds?) (new '() holds?)))))

  ;; A deep reading is followed by one of each open branch it finds. The
  ;; rows of an outdated one, which found its branch closed, or began
  ;; before keys changed or rows were given, would bring old rows back. A
  ;; dropped one, whose branch was given its rows meanwhile, runs on, since
  ;; reads of one branch never overlap, and only holds up the next.
  (define-record-type reading
    (sealed #t)
    (fields key (mutable deep?) (mutable waiters) (mutable next) (mutable outdated?) (mutable dropped?) (mutable result))
    (protocol (lambda (new) (lambda (key deep? waiters) (new key deep? waiters #f #f #f #f)))))

  (define-record-type failure (sealed #t) (fields condition))

  (define-record-type waiter (sealed #t) (fields task resume))

  ;; An ephemeron table, since a state holds its buffer.
  (define states (make-ephemeron-eq-hashtable))

  (define (state-of b) (eq-hashtable-ref states b #f))

  (define (node-of s key) (tree:tree-node (tree-state-model s) key))

  (define (key-of n) (let ([r (tree:node-row n)]) (and r (tree:row-key r))))

  (define (open? s n) (tree:node-open? (tree-state-model s) n))

  (define (to-read? s n)
    (or (open? s n) (exists (lambda (r) (member (key-of n) (reveal-keys r))) (tree-state-reveals s))))

  (define (alive? s) (eq? (state-of (tree-state-buffer s)) s))

  (define (being-read? s key)
    (let ([r (hashtable-ref (tree-state-reads s) key #f)])
      (and r (or (not (reading-dropped? r)) (reading-next r)) #t)))

  (define (out-of-date? s n)
    (let ([key (key-of n)])
      (or (tree:node-out-of-date? n)
          (being-read? s key)
          (hashtable-contains? (tree-state-asked s) key))))

  (define (given-rows? n) (let ([r (tree:node-row n)]) (and r (tree:row-rows r) #t)))

  (define (open-tree! b children draw-row parent)
    (let ([s (make-tree-state b children draw-row parent)])
      (eq-hashtable-set! states b s)
      (refresh-all! s)))

  (define (close-tree! b)
    (let ([s (state-of b)])
      (when s
        (eq-hashtable-delete! states b)
        (vector-for-each
          (lambda (r)
            (resume-all! (reading-waiters r) void)
            (when (reading-next r) (resume-all! (reading-waiters (reading-next r)) void)))
          (hashtable-values (tree-state-reads s))))))

  (define (resume-all! waiters thunk)
    (for-each (lambda (w) ((waiter-resume w) thunk)) waiters))

  ;; Each read is a task of its own, so a cancel of the command that waits
  ;; for it ends the command and not the read. A task spawned under a mask
  ;; starts masked, and the mask is not the read's.
  (define (start-reading! s r)
    (hashtable-set! (tree-state-reads s) (reading-key r) r)
    (call-as-owner (tree-state-owner s)
      (lambda ()
        (spawn-task (lambda (restore) (restore (lambda () (read-rows! s r))))))))

  (define (read-rows! s r)
    (let ([n (and (alive? s) (node-of s (reading-key r)))])
      (reading-outdated?-set! r (not (and n (to-read? s n))))
      (unless (or (reading-outdated? r) (reading-dropped? r))
        (reading-result-set! r
          (guard (c [(not (warning-only? c)) (make-failure c)])
            (buffers:with-buffer (tree-state-buffer s) ((tree-state-children s) (tree:node-row n))))))
      (land! s r)))

  (define (land! s r)
    (tree-state-landed-set! s (cons r (tree-state-landed s)))
    (unless (tree-state-settling? s)
      (tree-state-settling?-set! s #t)
      (spawn-task (lambda (restore) (settle! s)))))

  (define (read-after! r deep? waiters)
    (let ([next (reading-next r)])
      (if next
          (begin
            (reading-deep?-set! next (or deep? (reading-deep? next)))
            (reading-waiters-set! next (append waiters (reading-waiters next))))
          (reading-next-set! r (make-reading (reading-key r) deep? waiters)))))

  ;; Masked, since a cancel that landed once the read was recorded and
  ;; before its task was spawned would leave its branch being read for
  ;; good.
  (define (read-now! s key deep? waiters)
    (call-with-cancellation-masked
      (lambda (restore)
        (let* ([asked (tree-state-asked s)] [deep? (or deep? (hashtable-ref asked key #f))]
               [r (hashtable-ref (tree-state-reads s) key #f)])
          (hashtable-delete! asked key)
          (if r
              (read-after! r deep? waiters)
              (start-reading! s (make-reading key deep? waiters)))))))

  ;; A deep read of the top reaches every branch, so with one put off no
  ;; other is needed.
  (define (read-when-drawn! s key deep?)
    (let ([asked (tree-state-asked s)])
      (cond
        [(views:drawn? (tree-state-buffer s)) (read-now! s key deep? '())]
        [(not (hashtable-ref asked #f #f)) (hashtable-set! asked key (or deep? (hashtable-ref asked key #f)))])))

  (define (run-asked! b)
    (let ([s (state-of b)])
      (when (and s (views:drawn? b))
        (let-values ([(keys deep) (hashtable-entries (tree-state-asked s))])
          (vector-for-each (lambda (key deep?) (read-now! s key deep? '())) keys deep)))))

  (define (refresh-all! s)
    (call-with-cancellation-masked
      (lambda (restore)
        (hashtable-clear! (tree-state-asked s))
        (read-when-drawn! s #f #t))))

  (define (refresh-below! s key)
    (let ([n (node-of s key)])
      (when n
        (if (and (open? s n) (tree:node-in-sight? (tree-state-model s) n))
            (read-when-drawn! s key #f)
            (tree:set-out-of-date! n)))))

  ;; It runs after the reads that ended with the one that spawned it, so
  ;; two thousand folders read at once are one edit, not two thousand.
  (define (settle! s)
    (let ([landed (reverse (tree-state-landed s))])
      (tree-state-landed-set! s '())
      (tree-state-settling?-set! s #f)
      (when (alive? s)
        (let ([failures (change-rows! s (lambda () (map (lambda (r) (take-rows! s r)) landed)))])
          (for-each
            (lambda (r c)
              (tell-waiters! s r c)
              (read-on! s r))
            landed failures)
          (forget-moved! s)))))

  (define (forget-moved! s)
    (when (up-to-date? s)
      (tree-state-moved-points-set! s '())
      (tree:forget-dropped! (tree-state-model s))))

  (define (up-to-date? s)
    (and (fx= (hashtable-size (tree-state-reads s)) 0) (fx= (hashtable-size (tree-state-asked s)) 0)
         (null? (tree-state-landed s))))

  (define (take-rows! s r)
    (let* ([t (tree-state-model s)] [n (node-of s (reading-key r))] [result (reading-result r)])
      (define (leave-to-next!)
        (read-after! r (reading-deep? r) (reading-waiters r))
        (reading-waiters-set! r '())
        #f)
      (define (fail c)
        (cond
          [(reading-next r) (leave-to-next!)]
          [else
           (when (reading-key r)
             (tree:set-open! t n #f)
             (tree:set-out-of-date! n))
           c]))
      (hashtable-delete! (tree-state-reads s) (reading-key r))
      (cond
        [(reading-dropped? r) #f]
        [(not (and n (to-read? s n)))
         (when n (tree:set-out-of-date! n))
         #f]
        [(reading-outdated? r) (leave-to-next!)]
        [(failure? result) (fail (failure-condition result))]
        [else
         (tree-state-draw-failed?-set! s #f)
         (guard (c [(assertion-violation? c) (fail c)])
           (unless (%tree-rows? result)
             (assertion-violation 'ui:make-tree "children returned what is not a list of rows" result))
           (tree:set-children! 'ui:make-tree t n result (lambda (p) (out-of-date? s p)))
           (for-each-with-rows (lambda (key) (outdate-reading! s key)) result)
           #f)])))

  (define (for-each-with-rows proc rows)
    (tree:for-each-row (lambda (row) (when (tree:row-rows row) (proc (tree:row-key row)))) rows))

  (define (outdate-reading! s key)
    (let ([r (hashtable-ref (tree-state-reads s) key #f)])
      (when r (reading-outdated?-set! r #t))))

  ;; A cancelled command no longer waits, and its read's failure is still
  ;; told to someone.
  (define (tell-waiters! s r c)
    (let ([waiting (filter (lambda (w) (eq? (task-state (waiter-task w)) 'paused)) (reading-waiters r))])
      (cond
        [(not c) (resume-all! waiting void)]
        [(pair? waiting) (resume-all! waiting (lambda () (raise c)))]
        [(not (cancelled? c)) (call-as-owner (tree-state-owner s) (lambda () (report c)))])))

  (define (read-on! s r)
    (let ([n (node-of s (reading-key r))] [next (reading-next r)])
      (cond
        [(not (and n (to-read? s n))) (when next (resume-all! (reading-waiters next) void))]
        [(and next (null? (reading-waiters next))) (read-when-drawn! s (reading-key r) (or (reading-deep? r) (reading-deep? next)))]
        [next (read-now! s (reading-key r) (or (reading-deep? r) (reading-deep? next)) (reading-waiters next))]
        [(not (reading-dropped? r))
         (when (reading-deep? r) (tree:outdate-below! n))
         (read-below! s n)])))

  (define (read-below! s n)
    (for-each
      (lambda (c)
        (when (open? s c)
          (if (tree:node-out-of-date? c)
              (read-when-drawn! s (key-of c) #t)
              (read-below! s c))))
      (tree:live-children n)))

  (define (drop-reading! s n)
    (let* ([key (key-of n)] [r (hashtable-ref (tree-state-reads s) key #f)] [next (and r (reading-next r))])
      (when (or (hashtable-ref (tree-state-asked s) key #f) (and r (reading-deep? r)) (and next (reading-deep? next)))
        (tree:outdate-below! n))
      (hashtable-delete! (tree-state-asked s) key)
      (when r
        (resume-all! (reading-waiters r) void)
        (when next (resume-all! (reading-waiters next) void))
        (reading-waiters-set! r '())
        (reading-next-set! r #f)
        (reading-deep?-set! r #f)
        (reading-dropped?-set! r #t))))

  ;; Rows given are the newest word on every branch below N. A read under
  ;; way of one that got rows is dropped, and one of another is made again,
  ;; since it may claim a row that has moved.
  (define (give-rows! s n rows)
    (call-with-cancellation-masked
      (lambda (restore)
        (tree:set-children! 'ui:set-tree-rows! (tree-state-model s) n rows (lambda (p) (and (not (eq? p n)) (out-of-date? s p))))
        (tree-state-draw-failed?-set! s #f)
        (drop-reading! s n)
        (for-each-with-rows (lambda (key) (drop-reading! s (node-of s key))) rows)
        (vector-for-each
          (lambda (key)
            (let ([c (node-of s key)]) (when (and c (tree:above? n c)) (outdate-reading! s key))))
          (hashtable-keys (tree-state-reads s)))
        (when (and (open? s n) (tree:node-in-sight? (tree-state-model s) n))
          (read-below! s n))
        (write-rows! s)
        (forget-moved! s)))
    (tell-changed! s))

  (define (row-node doc p)
    (define (row? n) (and (document:node? n) (eq? (document:node-kind n) %tree-row-kind)))
    (and (fx< p (document:length doc))
         (let ([at (document:token doc p)] [around (document:enclosing doc p)])
           (cond [(row? at) at] [(row? around) around] [else #f]))))

  (define (row-index-at b p)
    (let* ([doc (buffers:document b)] [n (row-node doc p)])
      (and n (fx- (document:line doc (fx+ (document:node-start n) 1)) 1))))

  (define (label-start b index)
    (if (fx= index 0) 2 (fx+ (document:line-start (buffers:document b) (fx+ index 1)) 2)))

  (define (row-datum n)
    (let ([r (tree:node-row n)])
      (%tree-row `((key . ,(tree:row-key r))) (string-append (tree:row-label r) "\n"))))

  (define (label-length n) (string-length (tree:row-label (tree:node-row n))))

  ;; A row that goes may come back with a read still to be done, as the
  ;; rows of a folder do when the folder above it takes its place. Until
  ;; then the views whose points it held are kept with its key and the
  ;; row they were put on.
  (define (place-of-point! s view before index)
    (let* ([t (tree-state-model s)] [n (vector-ref before index)] [key (key-of n)] [place (tree:place-for t before index)])
      (when (and place (not (eq? (node-of s key) n)))
        (tree-state-moved-points-set! s
          (cons (vector view key (key-of (vector-ref (tree:tree-shown t) place)))
                (remp (lambda (m) (eq? (vector-ref m 0) view)) (tree-state-moved-points s)))))
      place))

  (define (index-of-moved-point s view n)
    (let ([m (find (lambda (m) (eq? (vector-ref m 0) view)) (tree-state-moved-points s))])
      (and m (equal? (vector-ref m 2) (key-of n))
           (let ([back (node-of s (vector-ref m 1))]) (and back (tree:node-index back))))))

  (define (write-rows! s)
    (unless (exists reveal-holds? (tree-state-reveals s))
      (write-held-rows! s)))

  (define (write-held-rows! s)
    (let* ([b (tree-state-buffer s)] [t (tree-state-model s)] [version (buffers:version b)] [before (tree:tree-shown t)]
           [points (map (lambda (view) (let ([p (views:point view)]) (cons* view (row-index-at b p) p))) (views:showing b))]
           [offsets (map (lambda (point) (if (cadr point) (fx- (cddr point) (label-start b (cadr point))) 0)) points)]
           [changed? (tree:arrange! t)] [shown (tree:tree-shown t)])
      (buffers:reconcile! b (document:token (buffers:document b) 0) (map row-datum (vector->list shown)))
      (for-each
        (lambda (point offset)
          (let* ([view (car point)]
                 [index (cond
                          [(not (cadr point)) (and (fx> (vector-length shown) 0) 0)]
                          [(index-of-moved-point s view (vector-ref before (cadr point)))]
                          [else (place-of-point! s view before (cadr point))])])
            (unless (or (not index) (eqv? index (row-index-at b (views:point view))))
              (views:set-point! view (fx+ (label-start b index) (fxmin offset (label-length (vector-ref shown index))))))))
        points offsets)
      (when (or changed? (not (eqv? version (buffers:version b))))
        (tree-state-changed?-set! s #t))))

  ;; A cancel lands as the mask ends, when the rows are written and every
  ;; read they need is asked for. The hook is called outside it, since the
  ;; tasks its entries spawn would start masked; when a cancel skips the
  ;; call, the next change makes it.
  (define (change-rows! s change!)
    (let ([result (call-with-cancellation-masked
                    (lambda (restore)
                      (let ([result (change!)])
                        (write-rows! s)
                        result)))])
      (tell-changed! s)
      result))

  (define (tell-changed! s)
    (when (tree-state-changed? s)
      (tree-state-changed?-set! s #f)
      (buffers:with-buffer (tree-state-buffer s) (tree-rows-changed (tree-state-buffer s)))))

  (define (wait-for start!)
    (suspend (lambda (resume) (start! (cons (make-waiter (current-task) resume) '())))))

  ;; Waits for the read asked for last, which began after every change its
  ;; caller knows of. An entry of ui:tree-rows-changed that paused may have
  ;; outlasted it.
  (define (wait-for-reading s key)
    (wait-for
      (lambda (waiters)
        (let ([r (hashtable-ref (tree-state-reads s) key #f)])
          (cond
            [(not (and r (alive? s))) (resume-all! waiters void)]
            [(reading-next r) (read-after! r #f waiters)]
            [else (reading-waiters-set! r (append waiters (reading-waiters r)))])))))

  (define (deep-read-above? s n)
    (let loop ([n (tree:node-parent n)])
      (and n
           (let* ([key (key-of n)] [r (hashtable-ref (tree-state-reads s) key #f)])
             (or (hashtable-ref (tree-state-asked s) key #f)
                 (and r (or (reading-deep? r) (and (reading-next r) (reading-deep? (reading-next r)))))
                 (loop (tree:node-parent n)))))))

  (define (open-branches! s nodes)
    (define (node-open? n) (open? s n))
    (define (read! n) (read-now! s (key-of n) #t '()))
    (let-values ([(current stale)
                  (partition (lambda (n) (and (not (out-of-date? s n)) (or (given-rows? n) (and (open? s n) (not (deep-read-above? s n))))))
                             nodes)])
      (let ([to-show (remp node-open? current)] [to-read (remp node-open? stale)] [keys (map key-of stale)])
        (for-each (lambda (n) (unless (being-read? s (key-of n)) (read! n))) (filter node-open? stale))
        (unless (and (null? to-show) (null? to-read))
          (change-rows! s
            (lambda ()
              (for-each (lambda (n) (tree:set-open! (tree-state-model s) n #t)) (append to-show to-read))
              (for-each (lambda (n) (read-below! s n)) to-show)
              (for-each read! to-read))))
        keys)))

  (define (expand! s n)
    (for-each (lambda (key) (wait-for-reading s key)) (open-branches! s (cons n '()))))

  (define (collapse! s n)
    (when (open? s n)
      (change-rows! s (lambda () (tree:set-open! (tree-state-model s) n #f)))))

  (define (collapse-all! s)
    (change-rows! s (lambda () (tree:close-all! (tree-state-model s)))))

  (define (branches-below n) (filter (lambda (c) (tree:row-branch? (tree:node-row c))) (tree:live-children n)))

  (define (close-below! s n)
    (for-each (lambda (c) (when (open? s c) (tree:set-open! (tree-state-model s) c #f))) (branches-below n)))

  (define (given-branches-below n)
    (fold-right (lambda (c found) (if (given-rows? c) (cons c (append (given-branches-below c) found)) found)) '() (branches-below n)))

  (define (open-given-below! s n)
    (open-branches! s (remp (lambda (c) (open? s c)) (given-branches-below n))))

  (define (cycle-all! s)
    (if (exists tree:node-expanded? (vector->list (tree:tree-shown (tree-state-model s))))
        (collapse-all! s)
        (open-given-below! s (node-of s #f))))

  (define (cycle! s n)
    (cond
      [(not (open? s n))
       (change-rows! s (lambda () (close-below! s n)))
       (expand! s n)
       (when (alive? s)
         (change-rows! s (lambda () (close-below! s n))))]
      [(for-all (lambda (c) (open? s c)) (given-branches-below n)) (collapse! s n)]
      [else (open-given-below! s n)]))

  ;; The branches of a level open together, so that their reads run side
  ;; by side and show in few edits. One that cannot be read is told of
  ;; and leaves the others to go on.
  (define (show-level! s level opens?)
    (define (wait! key)
      (guard (c [(not (or (cancelled? c) (warning-only? c))) (call-as-owner (tree-state-owner s) (lambda () (report c)))])
        (wait-for-reading s key)))
    (define (may-open? n)
      (and (alive? s)
           (call-as-owner (tree-state-owner s) (lambda () (buffers:with-buffer (tree-state-buffer s) (opens? (tree:node-row n)))))))
    (define (in-tree? n) (and (alive? s) (tree:above? (node-of s #f) n)))
    (let ([top (node-of s #f)])
      (when (out-of-date? s top) (expand! s top))
      (let loop ([nodes (cons top '())] [depth 1])
        (let ([above (filter in-tree? nodes)])
          (cond
            [(null? above) (void)]
            [(fx= depth level) (change-rows! s (lambda () (for-each (lambda (n) (close-below! s n)) above)))]
            [else
             (let ([opening (filter may-open? (apply append (map branches-below above)))])
               (for-each wait! (open-branches! s (filter in-tree? opening)))
               (loop opening (fx+ depth 1)))])))))

  ;; A key met again ends the walk: the root folder is its own parent.
  (define (path-from-top s key)
    (let ([top (node-of s #f)])
      (let loop ([key key] [path '()])
        (cond
          [(or (not key) (member key path)) #f]
          [(child-of s top key) (cons key path)]
          [else
           (loop (call-as-owner (tree-state-owner s)
                   (lambda () (buffers:with-buffer (tree-state-buffer s) ((tree-state-parent s) key))))
                 (cons key path))]))))

  (define (child-of s n key)
    (let ([c (node-of s key)]) (and c (eq? (tree:node-parent c) n) c)))

  (define (read-closed! s r n)
    (let ([key (key-of n)])
      (reveal-keys-set! r (cons key (reveal-keys r)))
      (unless (being-read? s key) (read-now! s key #t '()))
      (wait-for-reading s key)))

  ;; The rows a branch was known to have are read again when they lack KEY,
  ;; which may name something made since they were read or given.
  (define (find-below! s r n key)
    (let ([known? (and (or (open? s n) (given-rows? n)) (not (out-of-date? s n)))])
      (cond
        [known? (void)]
        [(open? s n) (expand! s n)]
        [else (read-closed! s r n)])
      (or (child-of s n key)
          (and known?
               (begin
                 (reveal-keys-set! r (cons (key-of n) (reveal-keys r)))
                 (wait-for (lambda (waiters) (read-now! s (key-of n) #f waiters)))
                 (child-of s n key))))))

  ;; What changed below a closed branch while it was closed was only noted.
  (define (read-stale-below! s n)
    (cond
      [(being-read? s (key-of n)) (void)]
      [(tree:node-out-of-date? n) (read-when-drawn! s (key-of n) #t)]
      [else (for-each (lambda (c) (when (open? s c) (read-stale-below! s c))) (tree:live-children n))]))

  (define (branches-above s n)
    (let loop ([p (tree:node-parent n)] [above '()])
      (if (eq? p (node-of s #f)) above (loop (tree:node-parent p) (cons p above)))))

  ;; Point moves before anything can pause, so that the rows and the
  ;; scroll to the row found are one draw.
  (define (show-row! s view n)
    (let ([b (tree-state-buffer s)])
      (and (memq view (views:showing b))
           (begin
             (call-with-cancellation-masked
               (lambda (restore)
                 (let ([closed (remp (lambda (p) (open? s p)) (branches-above s n))])
                   (for-each (lambda (p) (tree:set-open! (tree-state-model s) p #t)) closed)
                   (when (pair? closed) (read-stale-below! s (car closed)))
                   (for-each (lambda (r) (reveal-holds?-set! r #f)) (tree-state-reveals s))
                   (write-rows! s)
                   (views:set-point! view (label-start b (tree:node-index n))))))
             (tell-changed! s)
             #t))))

  ;; The rows held back are told of in a task, as a cancelled one must not
  ;; pause.
  (define (end-reveal! s r)
    (tree-state-reveals-set! s (remq r (tree-state-reveals s)))
    (when (and (reveal-holds? r) (alive? s))
      (call-with-cancellation-masked (lambda (restore) (write-rows! s)))
      (when (tree-state-changed? s)
        (call-as-owner (tree-state-owner s) (lambda () (spawn-task (lambda (restore) (when (alive? s) (tell-changed! s)))))))))

  (define (reveal! s view key)
    (let* ([top (node-of s #f)] [unread? (out-of-date? s top)] [r (make-reveal unread?)])
      (tree-state-reveals-set! s (cons r (tree-state-reveals s)))
      (guard (c [#t (end-reveal! s r) (raise c)])
        (when unread? (expand! s top))
        (let* ([path (path-from-top s key)]
               [found? (and path
                            (let loop ([n (node-of s (car path))] [keys (cdr path)])
                              (cond
                                [(not (and n (alive? s) (tree:above? top n))) #f]
                                [(null? keys) (show-row! s view n)]
                                [(tree:row-branch? (tree:node-row n)) (loop (find-below! s r n (car keys)) (cdr keys))]
                                [else #f])))])
          (end-reveal! s r)
          found?))))

  ;; A read under way will give rows their old keys, so it is made again,
  ;; under the branch's new key when it has one.
  (define (rename-rows! s new-key)
    (change-rows! s
      (lambda ()
        (tree:rename! (tree-state-model s) new-key)
        (vector-for-each
          (lambda (r)
            (let ([key (and (reading-key r) (new-key (reading-key r)))] [next (reading-next r)])
              (reading-outdated?-set! r #t)
              (when (and key (or next (not (reading-dropped? r))))
                (read-now! s key #t (append (reading-waiters r) (if next (reading-waiters next) '())))
                (reading-waiters-set! r '())
                (reading-next-set! r #f))))
          (hashtable-values (tree-state-reads s)))
        (when (fx> (hashtable-size (tree-state-asked s)) 0)
          (refresh-all! s))))
    (void)))

(import %trees)

(define (%check-tree who tree)
  (or (and (buffers:buffer? tree) (state-of tree))
      (assertion-violation who "not a tree" tree)))

(define make-tree
  (case-lambda
    [(name children) (make-tree name children %draw-label-alone)]
    [(name children draw-row) (%make-tree name children draw-row #f)]
    [(name children draw-row parent)
     (unless (procedure? parent)
       (assertion-violation 'ui:make-tree "not a procedure" parent))
     (%make-tree name children draw-row parent)]))

(define (%draw-label-alone row view text open?) (cons text '()))

(define (%make-tree name children draw-row parent)
  (unless (procedure? children)
    (assertion-violation 'ui:make-tree "not a procedure" children))
  (unless (procedure? draw-row)
    (assertion-violation 'ui:make-tree "not a procedure" draw-row))
  (let ([b (buffers:make name (%tree '()))])
    (buffers:set-silent! b #t)
    (buffers:add-span! (buffers:layer b %tree-text) 0 (document:length (buffers:document b)) '())
    (open-tree! b children draw-row parent)
    (modes:set-major-mode tree-mode b)
    b))

(define refresh-tree!
  (case-lambda
    [(tree) (refresh-all! (%check-tree 'ui:refresh-tree! tree))]
    [(tree key) (refresh-below! (%check-tree 'ui:refresh-tree! tree) key)]))

(define (set-tree-rows! tree key rows)
  (let ([s (%check-tree 'ui:set-tree-rows! tree)])
    (unless (%tree-rows? rows)
      (assertion-violation 'ui:set-tree-rows! "not a list of rows" rows))
    (give-rows! s (if key (%check-branch 'ui:set-tree-rows! s key) (tree:tree-root (tree-state-model s))) rows)))

(define (%check-branch who s key)
  (let ([n (and key (tree:tree-node (tree-state-model s) key))])
    (unless (and n (tree:row-branch? (tree:node-row n)))
      (assertion-violation who "no branch of the tree has the key" key))
    n))

(define (expand-tree-row! tree key)
  (let ([s (%check-tree 'ui:expand-tree-row! tree)])
    (expand! s (%check-branch 'ui:expand-tree-row! s key))))

(define (collapse-tree-row! tree key)
  (let ([s (%check-tree 'ui:collapse-tree-row! tree)])
    (collapse! s (%check-branch 'ui:collapse-tree-row! s key))))

(define (reveal-tree-row! view key)
  (let ([s (%check-tree 'ui:reveal-tree-row! (%check-view 'ui:reveal-tree-row! view))])
    (unless (tree-state-parent s)
      (assertion-violation 'ui:reveal-tree-row! "the tree was made without a parent procedure" (buffers:name (tree-state-buffer s))))
    (reveal! s view key)))

(define (rekey-tree! tree new-key)
  (let ([s (%check-tree 'ui:rekey-tree! tree)])
    (unless (procedure? new-key)
      (assertion-violation 'ui:rekey-tree! "not a procedure" new-key))
    (rename-rows! s
      (lambda (key)
        (let ([new (new-key key)])
          (unless (plain-data:plain-data? new)
            (assertion-violation 'ui:rekey-tree! "a row's key is not plain data" new))
          new)))))

(define (%shown s) (tree:tree-shown (tree-state-model s)))

(define (%shown-row s index) (tree:node-row (vector-ref (%shown s) index)))

(define (%index-at view p)
  (let ([b (views:buffer view)]) (and b (state-of b) (row-index-at b p))))

(define tree-row-at
  (case-lambda
    [(view)
     (%check-view 'ui:tree-row-at view)
     (tree-row-at view (views:point view))]
    [(view position)
     (let ([b (%check-view 'ui:tree-row-at view)])
       (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document b))))
         (assertion-violation 'ui:tree-row-at "not a position of the buffer" position))
       (let ([index (%index-at view position)])
         (and index (%shown-row (state-of b) index))))]))

(define (chosen-tree-row)
  (let-values ([(view p) (posn-or-point)])
    (or (and view p (tree-row-at view p))
        (assertion-violation 'ui:chosen-tree-row "no row of a tree is at the click or at point"))))

(define (tree-rows tree)
  (map tree:node-row (vector->list (%shown (%check-tree 'ui:tree-rows tree)))))

(define (tree-expanded-rows tree)
  (map tree:node-row (filter tree:node-expanded? (vector->list (%shown (%check-tree 'ui:tree-expanded-rows tree))))))

(define (%check-mark who mark)
  (unless (char? mark)
    (assertion-violation who "not a mark character" mark)))

(define (tree-marked-rows tree mark)
  (let ([s (%check-tree 'ui:tree-marked-rows tree)])
    (%check-mark 'ui:tree-marked-rows mark)
    (map tree:node-row (tree:shown-marked (tree-state-model s) mark))))

(define (set-tree-mark! tree key mark)
  (let* ([s (%check-tree 'ui:set-tree-mark! tree)] [n (and key (tree:tree-node (tree-state-model s) key))])
    (when mark (%check-mark 'ui:set-tree-mark! mark))
    (unless n
      (assertion-violation 'ui:set-tree-mark! "no row of the tree has the key" key))
    (tree:set-mark! (tree-state-model s) n mark)))

(define (set-tree-drop-row! tree key)
  (let ([s (%check-tree 'ui:set-tree-drop-row! tree)])
    (unless (or (not key) (tree:tree-node (tree-state-model s) key))
      (assertion-violation 'ui:set-tree-drop-row! "no row of the tree has the key" key))
    (tree-state-drop-key-set! s key)))

;; A negative count leaves the row at point out, as Dired's repeated
;; commands do, so DEL unmarks the row above and not the one at point.
(define (%rows-from s index n)
  (if index
      (let ([shown (%shown s)] [lo (if (fx> n 0) index (fxmax 0 (fx+ index n)))])
        (let loop ([i (fx- (if (fx> n 0) (fxmin (vector-length shown) (fx+ index n)) index) 1)] [nodes '()])
          (if (fx< i lo) nodes (loop (fx- i 1) (cons (vector-ref shown i) nodes)))))
      '()))

(define (%acted-index view)
  (let ([posn (clicked-posn)])
    (and posn (eq? (views:posn-view posn) view) (equal? (views:posn-part posn) %action-part)
         (views:posn-point posn) (%index-at view (views:posn-point posn)))))

(define tree-operation-rows
  (case-lambda
    [(view) (tree-operation-rows view (commands:prefix-argument))]
    [(view prefix)
     (let* ([s (%check-tree 'ui:tree-operation-rows (%check-view 'ui:tree-operation-rows view))] [index (%index-at view (views:point view))]
            [marked (tree:shown-marked (tree-state-model s) #\*)]
            [nodes (cond
                     [(%acted-index view)
                      => (lambda (index)
                           (let ([rows (%rows-from s index 1)]) (if (memq (car rows) marked) marked rows)))]
                     [(and (fixnum? prefix) (not (fx= prefix 0))) (%rows-from s index prefix)]
                     [(or (pair? prefix) (eq? prefix '-) (null? marked)) (%rows-from s index 1)]
                     [else marked])])
       (when (null? nodes)
         (error 'ui:tree-operation-rows "no row at point"))
       (map tree:node-row nodes))]))

(define (%tree-row-keymaps client posn)
  (let* ([view (and (not posn) (views:current))] [index (and view (%index-at view (views:point view)))]
         [keymap (and index (tree:row-keymap (%shown-row (state-of (views:buffer view)) index)))])
    (if keymap (cons keymap '()) '())))

(define (%tree-here who)
  (let ([view (views:current)])
    (unless (and view (views:buffer view) (state-of (views:buffer view)))
      (error who "not in a tree"))
    (values view (state-of (views:buffer view)))))

(define (%go-to-row! view index)
  (views:set-point! view (label-start (views:buffer view) index)))

(define (%move-tree-rows who n)
  (unless (fixnum? n)
    (assertion-violation who "not a count" n))
  (let*-values ([(view s) (%tree-here who)] [(index) (values (%index-at view (views:point view)))])
    (when index
      (%go-to-row! view (fxmax 0 (fxmin (fx+ index n) (fx- (vector-length (%shown s)) 1)))))))

(commands:define-command (tree-next-row [n (commands:prefix-number)])
  "Moves point N rows down, to the start of the row's label, stopping at the last."
  (%move-tree-rows 'ui:tree-next-row n))

(commands:define-command (tree-previous-row [n (commands:prefix-number)])
  "Moves point N rows up, to the start of the row's label, stopping at the first."
  (%move-tree-rows 'ui:tree-previous-row (fx- 0 n)))

(define (%node-here who)
  (let*-values ([(view s) (%tree-here who)] [(index) (values (%index-at view (views:point view)))])
    (values view (and index (vector-ref (%shown s) index)))))

(define (%move-siblings who n)
  (unless (fixnum? n)
    (assertion-violation who "not a count" n))
  (let-values ([(view here) (%node-here who)])
    (when here
      (let ([place (fxmax 0 (fxmin (fx+ (tree:node-place here) n) (fx- (tree:node-siblings here) 1)))])
        (%go-to-row! view (tree:node-index (tree:sibling here place)))))))

(commands:define-command (tree-next-sibling [n (commands:prefix-number)])
  "Moves point to the Nth row after its own among those below the same branch, stopping at the last."
  (%move-siblings 'ui:tree-next-sibling n))

(commands:define-command (tree-previous-sibling [n (commands:prefix-number)])
  "Moves point to the Nth row before its own among those below the same branch, stopping at the first."
  (%move-siblings 'ui:tree-previous-sibling (fx- 0 n)))

(commands:define-command (tree-up)
  "Moves point to the branch above its row."
  (let-values ([(view here) (%node-here 'ui:tree-up)])
    (let ([above (and here (tree:node-index (tree:node-parent here)))])
      (unless above
        (error 'ui:tree-up "No row above"))
      (%go-to-row! view above))))

(define (%row-place who row)
  (%check-tree-row who row)
  (let*-values ([(view s) (%tree-here who)] [(n) (values (tree:tree-node (tree-state-model s) (tree:row-key row)))])
    (unless n
      (assertion-violation who "the row is gone" (tree:row-key row)))
    (values view s n)))

(commands:define-command (tree-toggle [row (chosen-tree-row)])
  "Opens the branch at point or clicked, or closes it when it is open; does nothing on another row."
  (let-values ([(view s n) (%row-place 'ui:tree-toggle row)])
    (when (tree:row-branch? row)
      (if (tree:node-expanded? n) (collapse! s n) (expand! s n)))))

(commands:define-command (tree-expand [row (chosen-tree-row)])
  "Opens the branch at point; when it is open, moves point to the first row below it."
  (let-values ([(view s n) (%row-place 'ui:tree-expand row)])
    (cond
      [(not (tree:row-branch? row)) (void)]
      [(not (tree:node-expanded? n)) (expand! s n)]
      [(tree:first-child n) => (lambda (c) (%go-to-row! view (tree:node-index c)))])))

(commands:define-command (tree-collapse [row (chosen-tree-row)])
  "Closes the branch at point when it is open; on another row, moves point to the branch above."
  (let-values ([(view s n) (%row-place 'ui:tree-collapse row)])
    (cond
      [(tree:node-expanded? n) (collapse! s n)]
      [(tree:node-index (tree:node-parent n)) => (lambda (above) (%go-to-row! view above))])))

(commands:define-command (tree-collapse-all [tree (buffers:current)])
  "Closes every branch of TREE, those below closed branches too."
  (collapse-all! (%check-tree 'ui:tree-collapse-all tree)))

(commands:define-command (tree-cycle-all [tree (buffers:current)])
  "Closes every branch of TREE; when none is open, opens those whose rows are at hand, however deep."
  (cycle-all! (%check-tree 'ui:tree-cycle-all tree)))

(commands:define-command (tree-cycle [row (chosen-tree-row)])
  "Cycles the branch at point: closed, then open with the branches below it closed, then those whose rows are at hand open too."
  (let-values ([(view s n) (%row-place 'ui:tree-cycle row)])
    (when (tree:row-branch? row) (cycle! s n))))

(commands:define-command (tree-show-level [level (%typed-level 'ui:tree-show-level)] [tree (buffers:current)])
  "Shows the rows of TREE down to LEVEL and closes the branches at that level, 1 being the top rows."
  (let ([s (%check-tree 'ui:tree-show-level tree)])
    (%check-level 'ui:tree-show-level level)
    (show-level! s level (buffers:with-buffer tree (tree-level-opens?)))))

(commands:define-command (tree-refresh [tree (buffers:current)])
  "Reads the rows of TREE again, below every open branch, keeping open branches, marks and points."
  (refresh-tree! tree))

(define (%set-marks! s nodes mark-of)
  (let ([t (tree-state-model s)])
    (for-each (lambda (n) (tree:set-mark! t n (mark-of (tree:node-mark t n)))) nodes)))

(define (%clicked-in? view)
  (let ([posn (clicked-posn)]) (and posn (eq? (views:posn-view posn) view))))

;; A row the region ends at the start of is left out, as in Dired. A click
;; that ends the region is on its row wherever it falls, a row's icon
;; being at its label's start, so the row clicked is always in.
(define (%region-rows view s clicked?)
  (let ([ranges (views:region-bounds view)] [b (views:buffer view)])
    (cond
      [(pair? ranges)
       (let* ([start (caar ranges)] [end (cdr (car (reverse ranges)))]
              [first (row-index-at b start)] [last (row-index-at b end)])
         (%rows-from s first (fx- (if (and (fx= end (label-start b last)) (not clicked?)) last (fx+ last 1)) first)))]
      [clicked? (%rows-from s (%index-at view (views:point view)) 1)]
      [else #f])))

(define (%mark-rows! who n mark choose)
  (unless (fixnum? n)
    (assertion-violation who "not a count" n))
  (let*-values ([(view s) (%tree-here who)] [(region) (values (%region-rows view s (%clicked-in? view)))])
    (let ([nodes (or region (%rows-from s (%index-at view (views:point view)) n))] [chosen (make-eq-hashtable)])
      (unless (null? nodes)
        (for-each (lambda (row) (eq-hashtable-set! chosen row #t)) (choose (map tree:node-row nodes))))
      (%set-marks! s (filter (lambda (n) (eq-hashtable-contains? chosen (tree:node-row n))) nodes) (lambda (old) mark)))
    (if region
        (views:set-mark! view #f)
        (%move-tree-rows who n))))

(define mark-tree-rows!
  (case-lambda
    [(n mark) (mark-tree-rows! n mark values)]
    [(n mark choose)
     (when mark (%check-mark 'ui:mark-tree-rows! mark))
     (unless (procedure? choose)
       (assertion-violation 'ui:mark-tree-rows! "not a procedure" choose))
     (%mark-rows! 'ui:mark-tree-rows! n mark choose)]))

(commands:define-command (tree-mark [n (commands:prefix-number)])
  "Marks the row at point with * and moves to the next, N times, or every row in the region."
  (%mark-rows! 'ui:tree-mark n #\* values))

(commands:define-command (tree-unmark [n (commands:prefix-number)])
  "Removes the mark of the row at point and moves to the next, N times, or of every row in the region."
  (%mark-rows! 'ui:tree-unmark n #f values))

(commands:define-command (tree-unmark-backward [n (commands:prefix-number)])
  "Moves to the row above and removes its mark, N times."
  (%mark-rows! 'ui:tree-unmark-backward (fx- 0 n) #f values))

(commands:define-command (tree-unmark-all [tree (buffers:current)])
  "Removes every mark in TREE, those of rows below closed branches too."
  (tree:clear-marks! (tree-state-model (%check-tree 'ui:tree-unmark-all tree))))

(define (%toggled mark)
  (case mark [(#f) #\*] [(#\*) #f] [else mark]))

(commands:define-command (tree-toggle-marks [tree (buffers:current)])
  "Marks with * the unmarked rows TREE shows and unmarks those marked *, or only the rows in the region."
  (let* ([s (%check-tree 'ui:tree-toggle-marks tree)] [view (views:current)]
         [region (and view (eq? (views:buffer view) tree) (%region-rows view s #f))])
    (%set-marks! s (or region (vector->list (%shown s))) %toggled)
    (when region (views:set-mark! view #f))))

(commands:define-command (tree-toggle-mark [row (chosen-tree-row)])
  "Marks the row at point or clicked with *, or removes its *, and leaves point on it."
  (let-values ([(view s n) (%row-place 'ui:tree-toggle-mark row)])
    (%set-marks! s (cons n '()) %toggled)
    (when (tree:node-index n) (%go-to-row! view (tree:node-index n)))))

;; The rows of one draw share the marks of their keymaps, since finding a
;; mark runs every entry of keys:find-keymaps.
(define-record-type %tree-drawing
  (sealed #t)
  (fields view state point-index keymap-marks (mutable typed-keys)))

(define %current-tree-drawing (make-thread-parameter #f))

(define %keymap-mark-once
  (case-lambda
    [(d keymap) (%keymap-mark-once d keymap #f)]
    [(d keymap part)
     (let ([marks (%tree-drawing-keymap-marks d)])
       (or (eq-hashtable-ref marks keymap #f)
           (let ([mark (if part (views:keymap-mark keymap part) (views:keymap-mark keymap))])
             (eq-hashtable-set! marks keymap mark)
             mark)))]))

(define (%draw-tree node view)
  (let ([s (state-of (views:buffer view))])
    (haml (:div.ui-tree ([role "tree"] [aria-multiselectable "true"])
            (parameterize ([%current-tree-drawing
                            (and s (make-%tree-drawing view s (%index-at view (views:point view)) (make-eq-hashtable) #f))])
              (views:draw-children view node))))))

(define (%draw-tree-row node view)
  (let* ([d (%current-tree-drawing)] [index (and d (row-index-at (views:buffer view) (document:node-start node)))]
         [text (haml (:div.ui-tree-label (views:draw-children view node)))])
    (if index
        (%draw-shown-row d index view text)
        text)))

(define (%draw-shown-row d index view text)
  (let* ([s (%tree-drawing-state d)] [n (vector-ref (%shown s) index)] [row (tree:node-row n)]
         [branch? (tree:row-branch? row)] [open? (tree:node-expanded? n)] [mark (tree:node-mark (tree-state-model s) n)])
    (haml
      (:div.ui-tree-row ([role "treeitem"] [data-landing]
                         [aria-level (fx+ (tree:node-depth n) 1)]
                         [aria-setsize (tree:node-siblings n)]
                         [aria-posinset (fx+ (tree:node-place n) 1)]
                         [aria-expanded (and branch? (if open? "true" "false"))]
                         [aria-selected (if (eqv? mark #\*) "true" "false")]
                         [aria-current (and (eqv? index (%tree-drawing-point-index d)) "true")]
                         [aria-busy (and open? (not (tree:node-children n)) "true")]
                         [data-ui-drop (and (tree-state-drop-key s) (equal? (tree-state-drop-key s) (tree:row-key row)) "true")]
                         [style "--ui-tree-depth:" (tree:node-depth n)]
                         [data-tuna-at (%keymap-mark-once d tree-row-keys)])
        (:div.ui-tree-row-content ([data-tuna-at (and (tree:row-keymap row) (%keymap-mark-once d (tree:row-keymap row)))])
          (:span.ui-tree-chevron ([aria-hidden "true"] [data-tuna-at (and branch? (%keymap-mark-once d %tree-chevron-keys))])
            (when branch? (if open? (icons:icon 'chevron-down "▾") (icons:icon 'chevron-right "▸"))))
          (when (and mark (not (eqv? mark #\*)))
            (:span.ui-tree-mark (string mark)))
          (%draw-row-parts s row view text open?))))))

;; The element is made inside the guard, since haml refuses what is not
;; HTML only then.
(define (%draw-row-parts s row view text open?)
  (guard (c [(failure? c)
             (unless (tree-state-draw-failed? s)
               (tree-state-draw-failed?-set! s #t)
               (call-as-owner (tree-state-owner s) (lambda () (report c))))
             (haml (:div.ui-tree-row-parts text))])
    (let ([parts (call-as-owner (tree-state-owner s) (lambda () ((tree-state-draw-row s) row view text open?)))])
      (unless (list? parts)
        (assertion-violation 'ui:make-tree "draw-row returned what is not a list of HTML" parts))
      (haml (:div.ui-tree-row-parts parts)))))

(buffers:define-kind %tree (content nodes) (draw %draw-tree))

(buffers:define-kind %tree-row (draw %draw-tree-row))

(buffers:define-layer %tree-text (read-only) (sticky both))

(define %tree-row-kind (buffers:kind-name (buffers:constructor-kind %tree-row)))

(define (%set-up-tree)
  (options:set-local! buffers:revert-function tree-refresh views:wrap-lines #f views:cursor-visible #f views:sideways-margin 0))

(define (%read-when-tree-drawn view buffer) (run-asked! buffer))

(define (%draw-showcase node view)
  (haml (:article (views:draw-children view node))))

(define (%draw-showcase-heading node view)
  (haml (:div.ui-showcase-heading (views:draw-children view node))))

;; Hover and pressed last only while the pointer is on a real button or
;; link, so a sample holds one.
(define (%draw-state-sample node view)
  (let ([state (symbol->string (document:node-attribute node 'state))] [label (document:node-attribute node 'label)])
    (if (eq? (document:node-attribute node 'of) 'link)
        (haml (:a.ui-link ([role "link"] [data-ui-state state]) label))
        (haml (:button.ui-button ([type "button"] [tabindex "-1"] [data-ui-state state]) label)))))

(define (%draw-helper-sample node view)
  (case (document:node-attribute node 'of)
    [(label) (label "A label")]
    [(label-class) (label "A label with a class" "ui-showcase-muted")]
    [(row) (row (label "notes.org") (label "~/notes" "ui-showcase-muted") (label "2 KB" "ui-showcase-faint"))]
    [(button-row)
     (button-row (marked-button %sample-row-keys "Run") (marked-button %sample-row-keys "Debug")
                 (label (%times "Pushed" (document:node-attribute node 'n 0)) "ui-showcase-muted"))]
    [(actions)
     (row (draw-actions view (cons %sample-action '())) (label (%times "Run" (document:node-attribute node 'n 0)) "ui-showcase-muted"))]
    [(keys) (row (key "C-") (key "ESC") (key "C-x C-s" "save"))]
    [(choices)
     (choices %sample-choice-keys "Along" (document:node-attribute node 'on "distance")
       '(("distance" "Distance") ("time" "Time")))]
    [(field) (draw-field (label "Text" "ui-showcase-field-text") #f '())]
    [(empty-field) (draw-field (haml (:br)) "A placeholder" (cons (label "Below the field" "ui-showcase-muted") '()))]))

(define (%draw-chosen node view)
  (label (document:node-attribute node 'name "nothing yet")))

(buffers:define-kind %showcase (content nodes) (draw %draw-showcase))
(buffers:define-kind %showcase-heading (draw %draw-showcase-heading))
(buffers:define-kind %showcase-text)
(buffers:define-kind %state-sample (content atom) (draw %draw-state-sample))
(buffers:define-kind %helper-sample (content atom) (draw %draw-helper-sample))
(buffers:define-kind %chosen (content atom) (draw %draw-chosen))
(buffers:define-layer %read-only (read-only))

(define %showcase-kind (buffers:kind-name (buffers:constructor-kind %showcase)))
(define %chosen-kind (buffers:kind-name (buffers:constructor-kind %chosen)))

(define (%times verb n)
  (string-append verb " " (number->string n) (if (= n 1) " time" " times")))

(commands:define-command (%count-push [button (pushed-button)])
  "Counts a push of a showcase button or link in its label."
  (let ([n (+ (document:node-attribute button 'n 0) 1)] [verb (document:node-attribute button 'verb)])
    (buffers:splice! (buffers:current) (document:node-start button) (document:node-end button)
      (document:from-datum `(,(document:node-kind button) ((n . ,n) (verb . ,verb)) ,(%times verb n))))))

(define-button %sample-button %count-push)

(tables:define-table showcase-pages "Maps a command that shows a component in a buffer of its own to its title in ui:showcase.")

(commands:define-command (%show-page [button (pushed-button)])
  "Shows the component of the button pushed."
  (commands:run (commands:command-named (document:node-attribute button 'page))))

(define-button %page-button %show-page)

(define (%page-datums)
  (apply append
    (map (lambda (entry)
           (cons* (%showcase-heading '() (string-append (cdr entry) "\n"))
             (%showcase-text '() (%page-button `((page . ,(commands:command-name (car entry)))) "Show it") "\n\n") '()))
      (list-sort (lambda (a b) (string<? (cdr a) (cdr b))) (tables:entries showcase-pages)))))

(define %sample-tree
  '(("Fruit" ("Apple") ("Citrus" ("Lemon") ("Lime") ("Orange" ("Blood orange") ("Navel"))) ("Pear"))
    ("Vegetables" ("Carrot") ("Leek") ("Squash" ("Courgette") ("Pumpkin")))
    ("Slow to read" ("Parsnip") ("Turnip"))
    ("Fails to read" ("Nothing"))
    ("Water")))

(define (%pause seconds)
  (suspend
    (lambda (resume)
      (fork-task (lambda (restore) (sleep (make-time 'time-duration 0 seconds)) (resume void))))))

(define (%sample-tree-rows row)
  (when (and row (string=? (tree-row-key row) "Slow to read"))
    (%pause 2))
  (when (and row (string=? (tree-row-key row) "Fails to read"))
    (error 'ui:showcase "This branch cannot be read"))
  (map (lambda (item)
         ((cond [(null? (cdr item)) tree-leaf] [(member (car item) '("Fruit" "Vegetables")) tree-open-branch] [else tree-branch])
          (car item) (car item) #f (cdr item)))
       (if row (tree-row-value row) %sample-tree)))

(define (%draw-sample-tree-row row view text open?)
  (let ([count (length (tree-row-value row))])
    (cons* text (draw-actions view (cons %mark-action '()))
      (if (fx= count 0) '() (cons (label (number->string count) "ui-showcase-muted") '())))))

(define-action %mark-action (title "Mark") (icon 'check "*") (command tree-toggle-mark))

(commands:define-command (%show-sample-tree)
  "Shows a sample tree in the current view."
  (let ([view (views:current)])
    (views:set-buffer! view
      (or (buffers:find "*Showcase Tree*") (make-tree "*Showcase Tree*" %sample-tree-rows %draw-sample-tree-row)))))

(define-button %tree-button %show-sample-tree)

(define-link %sample-link %count-push)

(tables:define-table %sample-row-keys)

(commands:define-command (%count-row-push)
  "Counts a push of a showcase marked button or action in the label beside it."
  (let-values ([(v p) (posn-or-point)])
    (let* ([b (views:buffer v)] [sample (document:token (buffers:document b) p)]
           [n (+ (document:node-attribute sample 'n 0) 1)])
      (buffers:splice! b p (document:node-end sample)
        (document:from-datum (%helper-sample `((of . ,(document:node-attribute sample 'of)) (n . ,n))))))))

(define-action %sample-action (title "Count a run") (icon 'add "+") (command %count-row-push))

(tables:define-table %sample-choice-keys)

(commands:define-command (%choose-sample [event (keys:command-event)])
  "Presses the showcase choice that was clicked."
  (let-values ([(v p) (posn-or-point)])
    (let ([sample (document:token (buffers:document (views:buffer v)) p)])
      (buffers:splice! (views:buffer v) p (document:node-end sample)
        (document:from-datum (%helper-sample `((of . choices) (on . ,(views:posn-part (keys:event-start event))))))))))

(define %short-rows
  '#(("init.ss" . "configuration") ("notes.org" . "outline") ("todo.txt" . "text") ("ui.sls" . "plugin")
     ("ui.css" . "stylesheet") ("README.md" . "markdown") ("Makefile" . "build") ("build.ss" . "scheme")))

(define %long-rows
  (let ([v (make-vector 300)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 300) v)
      (vector-set! v i (cons (string-append "Row " (number->string (fx+ i 1)))
                             (string-append (number->string (fx+ i 1)) " of 300"))))))

(define (%showcase-group i)
  (if (fx< i 3) "Notes" "Project"))

(define (%draw-showcase-row r)
  (row (label (car r)) (label (cdr r) "ui-showcase-muted")))

(define (%showcase-node b match?)
  (call/1cc
    (lambda (k)
      (let walk ([n (document:token (buffers:document b) 0)])
        (document:for-each-child n 0 (document:length (buffers:document b))
          (lambda (child at)
            (when (document:node? child)
              (when (match? child) (k child))
              (unless (document:atom? child) (walk child))))))
      #f)))

(define (%showcase-list b rows)
  (%showcase-node b (lambda (n) (and (list-node? n) (eq? (document:node-attribute n 'rows) rows)))))

(define (%show-chosen! b r)
  (let ([chosen (%showcase-node b (lambda (n) (eq? (document:node-kind n) %chosen-kind)))])
    (buffers:splice! b (document:node-start chosen) (document:node-end chosen)
      (document:from-datum (%chosen `((name . ,(car r))))))))

(define (%fill-showcase! b)
  (define (fill! rows name heading)
    (set-rows! b (%showcase-list b name) (vector-length rows)
               (lambda (i) (%draw-showcase-row (vector-ref rows i)))
               (lambda (i) (%show-chosen! b (vector-ref rows i)))
               heading))
  (fill! %short-rows 'short %showcase-group)
  (fill! %long-rows 'long %no-heading))

(define (%showcase-datum)
  (apply %showcase '()
    (%showcase-text '()
      "Every component and helper of the ui plugin, in each of its states.\n"
      "The buffer is read-only.\n\n")
    (%showcase-heading '() "Buttons: ui:define-button\n")
    (%showcase-text '()
      "normal    " (%sample-button '((n . 0) (verb . "Pushed")) "Push me") "  a click or RET counts\n"
      "hover     " (%state-sample '((of . button) (state . hover) (label . "Push me"))) "\n"
      "pressed   " (%state-sample '((of . button) (state . pressed) (label . "Push me"))) "\n"
      "disabled  " (%sample-button '((n . 0) (verb . "Pushed") (disabled . #t)) "Push me")
      "  a click or RET does nothing\n\n")
    (%showcase-heading '() "Links: ui:define-link\n")
    (%showcase-text '()
      "normal    " (%sample-link '((n . 0) (verb . "Followed")) "Follow me") "  a click or RET counts\n"
      "hover     " (%state-sample '((of . link) (state . hover) (label . "Follow me"))) "\n"
      "disabled  " (%sample-link '((n . 0) (verb . "Followed") (disabled . #t)) "Follow me")
      "  a click or RET does nothing\n\n")
    (%showcase-heading '() "Labels and rows: ui:label, ui:row\n")
    (%showcase-text '()
      "label     " (%helper-sample '((of . label))) "\n"
      "class     " (%helper-sample '((of . label-class))) "\n"
      "A row of three labels, the second muted and the third faint:\n"
      (%helper-sample '((of . row))) "\n\n")
    (%showcase-heading '() "Button rows: ui:button-row, ui:marked-button\n")
    (%showcase-text '()
      "Buttons drawn in a datum, each marked with a keymap; a click counts:\n"
      (%helper-sample '((of . button-row) (n . 0))) "\n")
    (%showcase-heading '() "\nActions: ui:define-action, ui:draw-actions\n")
    (%showcase-text '()
      "A click runs its command. In a tree's row they wait for the pointer:\n"
      (%helper-sample '((of . actions) (n . 0))) "\n")
    (%showcase-heading '() "\nChoices: ui:choices\n")
    (%showcase-text '()
      "A click presses one and lets the other go:\n"
      (%helper-sample '((of . choices))) "\n")
    (%showcase-heading '() "\nKeys: ui:key\n")
    (%showcase-text '()
      "A click types the key; ctrl goes on the next one:\n"
      (%helper-sample '((of . keys))) "\n")
    (%showcase-heading '() "\nFields: ui:draw-field\n")
    (%showcase-text '()
      (%helper-sample '((of . field))) "\n"
      (%helper-sample '((of . empty-field))) "\n")
    (%showcase-heading '() "\nTrees: ui:make-tree\n")
    (%showcase-text '()
      "TAB, RET or a click opens and closes a branch, m or a row's action\n"
      "marks a row, g reads again. One branch takes two seconds to read, and\n"
      "one fails.\n"
      (%tree-button '() "Show a tree") "\n\n")
    (%showcase-heading '() "Lists: ui:list\n")
    (%showcase-text '()
      "C-n and C-p move, RET or a click chooses. Eight rows under two\n"
      "headings. Each window on this buffer selects its own row; split the\n"
      "window to see a list in a window without focus.\n")
    (list '((rows . short)))
    (%showcase-text '() "chosen    " (%chosen '()) "\n\n")
    (%showcase-text '()
      "Three hundred rows: the window scrolls through them and draws only\n"
      "those near what it shows.\n")
    (list '((rows . long)))
    (%page-datums)))

(tables:define-table showcase-keymap "Keys in *Showcase*.")

(hooks:define-hook showcase-mode-hook "Called in each buffer that turns on ui:showcase-mode.")

(modes:define-major-mode showcase-mode
  (parent modes:special)
  (lighter "Showcase")
  (keymap showcase-keymap)
  (hook showcase-mode-hook)
  (plugin-only #t))

(define (%showcase-buffer)
  (let ([b (buffers:find "*Showcase*")])
    (and b (eq? (document:node-kind (document:token (buffers:document b) 0)) %showcase-kind) b)))

;; Read-only, so every edit is this plugin's, and it holds nothing to
;; save.
(define (%make-showcase)
  (let ([b (buffers:make "*Showcase*" (%showcase-datum))])
    (buffers:set-silent! b #t)
    (buffers:add-span! (buffers:layer b %read-only) 0 (document:length (buffers:document b)) '())
    (modes:set-major-mode showcase-mode b)
    (%fill-showcase! b)
    b))

;; Point starts on the first list's first row, so the showcase opens with
;; a selected row and the list's keys active; a view with no measurements
;; would centre that point and hide the buttons above it.
(commands:define-command (showcase)
  "Shows every component and helper of the ui plugin, in each of its states, in the read-only buffer *Showcase*."
  (let ([v (views:current)])
    (unless v
      (assertion-violation 'ui:showcase "no view is current"))
    (let ([b (or (%showcase-buffer) (%make-showcase))])
      (unless (eq? (views:buffer v) b)
        (views:set-buffer! v b)
        (select-row! (%showcase-list b 'short) v 0)
        (views:place! v 0 (views:edge start))))))

(define %key-labels
  '(("C-" . "ctrl") ("M-" . "meta") ("s-" . "super") ("ESC" . "esc") ("TAB" . "tab") ("RET" . "return") ("DEL" . "delete")
    ("SPC" . "space") ("<left>" . "←") ("<down>" . "↓") ("<up>" . "↑") ("<right>" . "→")))

(define key
  (case-lambda
    [(name) (key name (cond [(assoc name %key-labels) => cdr] [else name]))]
    [(name label) (key name label #f)]
    [(name label title)
     (unless (or (string? label) (html? label))
       (assertion-violation 'ui:key "not a string or HTML" label))
     (unless (or (not title) (string? title))
       (assertion-violation 'ui:key "not a string or #f" title))
     (let* ([modifier? (member name '("C-" "M-" "s-"))] [one? (and (not modifier?) (null? (cdr (keys:sequence-keys name))))])
       (haml (:button.ui-key ([type "button"] [tabindex "-1"] [data-key name] [aria-label title]
                              [aria-pressed (and modifier? "false")] [data-key-repeats (and one? "")])
               label)))]))

;; A segment is a name, as a mode is, so it stays the same key of the
;; tables that place it when its definition is evaluated again.
(tables:define-table %segment-shows)

(tables:define-table %segment-keymaps)

(define (%segment-name owner id)
  (if (member owner '((init) (repl)))
      id
      (string->symbol (format "~{~a~^/~}:~a" owner id))))

(define (%define-segment! id show keymap)
  (unless (procedure? show)
    (assertion-violation 'ui:define-segment "not a procedure" show))
  (unless (or (not keymap) (tables:table? keymap))
    (assertion-violation 'ui:define-segment "not a keymap or #f" keymap))
  (let ([name (%segment-name (current-owner) id)])
    (tables:set! %segment-shows name show)
    (if keymap (tables:set! %segment-keymaps name keymap) (tables:remove! %segment-keymaps name))
    name))

(define-syntax define-segment
  (lambda (x)
    (define (invalid c) (syntax-violation 'ui:define-segment "invalid clause" x c))
    (syntax-case x ()
      [(_ id clause ...)
       (identifier? #'id)
       (let loop ([clauses #'(clause ...)] [seen '()] [show #f] [keymap #'#f])
         (if (null? clauses)
             (begin
               (unless show
                 (syntax-violation 'ui:define-segment "a show clause is required" x))
               #`(define-public id (%define-segment! 'id #,show #,keymap)))
             (let* ([c (car clauses)]
                    [name (syntax-case c () [(k . _) (identifier? #'k) (syntax->datum #'k)] [_ (invalid c)])])
               (when (memq name seen)
                 (syntax-violation 'ui:define-segment "clause given twice" x c))
               (let ([e (syntax-case c () [(_ e) #'e] [_ (invalid c)])])
                 (case name
                   [(show) (loop (cdr clauses) (cons name seen) e keymap)]
                   [(keymap) (loop (cdr clauses) (cons name seen) show e)]
                   [else (invalid c)])))))]
      [_ (syntax-violation 'ui:define-segment "expected (ui:define-segment id clause ...)" x)])))

(define (segment? v) (and (symbol? v) (tables:ref %segment-shows v #f) #t))

(define (%check-segment who segment)
  (unless (segment? segment)
    (assertion-violation who "not a segment" segment)))

(define (segment-keymap segment)
  (%check-segment 'ui:segment-keymap segment)
  (tables:ref %segment-keymaps segment #f))

(define (segment-element segment class content)
  (%check-segment 'ui:segment-element segment)
  (unless (string? class)
    (assertion-violation 'ui:segment-element "not a string" class))
  (let ([keymap (tables:ref %segment-keymaps segment #f)] [content (or content '())])
    (if keymap
        (haml (:button ([class class] [type "button"] [tabindex "-1"] [data-segment (symbol->string segment)]
                        [data-tuna-at (views:keymap-mark keymap)])
                content))
        (haml (:span ([class class] [data-segment (symbol->string segment)]) content)))))

;; A show procedure that raises is reported once for its view or client,
;; until it shows again without raising, rather than at every draw.
(define %failing (make-weak-eq-hashtable))

(define (%segment-failed! name place c)
  (let ([names (eq-hashtable-ref %failing place '())])
    (unless (memq name names)
      (eq-hashtable-set! %failing place (cons name names))
      (report c)))
  #f)

(define (segment-content segment place)
  (%check-segment 'ui:segment-content segment)
  (unless (or (views:view? place) (web:client? place))
    (assertion-violation 'ui:segment-content "not a view or a client" place))
  (guard (c [(not (cancelled? c)) (%segment-failed! segment place c)])
    (let* ([show (tables:ref %segment-shows segment #f)]
           [r (if (views:view? place) (views:with-view place (show place)) (show place))])
      (cond
        [(or (not r) (string? r) (html? r))
         (let ([names (eq-hashtable-ref %failing place '())])
           (when (memq segment names)
             (eq-hashtable-set! %failing place (remq segment names))))
         r]
        [else
         (%segment-failed! segment place
           (condition (make-assertion-violation) (make-who-condition segment)
             (make-message-condition "a show procedure returned what is not HTML, a string or #f")
             (make-irritants-condition (cons r '()))))]))))

;; Only the entries misplaced now are kept, so each is reported once
;; while it stays and the record does not grow.
(define %misplaced (make-weak-eq-hashtable))

(define (placed-segments table place?)
  (unless (tables:table? table)
    (assertion-violation 'ui:placed-segments "not a table" table))
  (unless (procedure? place?)
    (assertion-violation 'ui:placed-segments "not a procedure" place?))
  (let-values ([(placed bad) (partition (lambda (e) (place? (cdr e)))
                                        (filter (lambda (e) (segment? (car e))) (tables:entries table)))])
    (let ([before (eq-hashtable-ref %misplaced table '())])
      (for-each
        (lambda (e)
          (unless (exists (lambda (m) (and (eq? (car m) (car e)) (eqv? (cdr m) (cdr e)))) before)
            (report (condition (make-assertion-violation) (make-who-condition (tables:name table))
                      (make-message-condition "not a place") (make-irritants-condition (cons (cdr e) '()))))))
        bad)
      (eq-hashtable-set! %misplaced table bad))
    placed))

(keys:bind! section-keymap "n" section-forward)
(keys:bind! section-keymap "p" section-backward)
(keys:bind! section-keymap "^" section-up)
(keys:bind! section-keymap "M-n" section-forward-sibling)
(keys:bind! section-keymap "M-p" section-backward-sibling)
(keys:bind! section-keymap "TAB" section-toggle)
(keys:bind! section-keymap "C-TAB" section-cycle)
(keys:bind! section-keymap "C-c TAB" section-cycle)
(keys:bind! section-keymap "M-TAB" section-cycle)
(keys:bind! section-keymap "S-TAB" section-cycle-global)
(for-each (lambda (digit)
            (keys:bind! section-keymap digit section-show-level)
            (keys:bind! section-keymap (string-append "M-" digit) section-show-level-everywhere))
          '("1" "2" "3" "4"))
(keys:bind! %section-chevron-keys "<mouse-1>" section-mouse-toggle)
(tables:set! section-initial-visibility 'stashes 'hide)
(hooks:add! section-mode-hook %settle-on-mode)
(hooks:add! buffers:after-edit %settle-after-edit)
(hooks:add! views:drawn-ranges-changed %settle-when-drawn)
(hooks:add! views:fold-opened %note-opened)
(hooks:add! commands:after-command %note-section-change)
(for-each (lambda (binding) (keys:bind! tree-keymap (car binding) (cdr binding)))
  `(("n" . ,tree-next-row) ("C-n" . ,tree-next-row) ("<down>" . ,tree-next-row)
    ("p" . ,tree-previous-row) ("C-p" . ,tree-previous-row) ("<up>" . ,tree-previous-row)
    ("M-n" . ,tree-next-sibling) ("M-p" . ,tree-previous-sibling) ("^" . ,tree-up)
    ("TAB" . ,tree-toggle) ("RET" . ,tree-toggle) ("<right>" . ,tree-expand) ("<left>" . ,tree-collapse)
    ("S-TAB" . ,tree-cycle-all) ("C-TAB" . ,tree-cycle) ("C-c TAB" . ,tree-cycle) ("M-TAB" . ,tree-cycle)
    ("1" . ,tree-show-level) ("2" . ,tree-show-level) ("3" . ,tree-show-level) ("4" . ,tree-show-level)
    ("m" . ,tree-mark) ("* m" . ,tree-mark) ("u" . ,tree-unmark) ("* u" . ,tree-unmark)
    ("DEL" . ,tree-unmark-backward) ("* DEL" . ,tree-unmark-backward) ("U" . ,tree-unmark-all) ("* !" . ,tree-unmark-all)
    ("t" . ,tree-toggle-marks) ("* t" . ,tree-toggle-marks)))
(keys:bind! tree-row-keys "<mouse-1>" tree-toggle)
;; A second press would select a word, and a second click toggle again.
(for-each (lambda (keymap)
            (keys:bind! keymap "<double-mouse-1>" keys:ignore)
            (keys:bind! keymap "<double-down-mouse-1>" keys:ignore))
  (cons* tree-row-keys %tree-chevron-keys '()))
(keys:bind! tree-row-keys "C-<mouse-1>" tree-toggle-mark)
(keys:bind! tree-row-keys "s-<mouse-1>" tree-toggle-mark)
(keys:bind! tree-row-keys "S-<mouse-1>" tree-mark)
(keys:bind! %tree-chevron-keys "<mouse-1>" tree-toggle)
(for-each (lambda (command) (tables:set! commands:command-modes command (cons tree-mode '())))
  (cons* tree-collapse-all tree-toggle-mark tree-refresh '()))
(for-each (lambda (command) (tables:set! commands:region-commands command #t))
  (cons* tree-mark tree-unmark tree-toggle-marks '()))
(hooks:add! tree-mode-hook %set-up-tree)
(hooks:add! views:drawn-ranges-changed %read-when-tree-drawn)
(hooks:add! buffers:killed close-tree!)
;; Ahead of the cursor's keymaps and the modes'.
(hooks:add! keys:find-keymaps %tree-row-keymaps -5)
(keys:bind! showcase-keymap "g" keys:undefined)
(keys:bind! %sample-choice-keys "<mouse-1>" %choose-sample)
(keys:bind! %sample-choice-keys "<down-mouse-1>" keys:ignore)
(keys:bind! %sample-choice-keys "<drag-mouse-1>" keys:ignore)
(keys:bind! %sample-row-keys "<mouse-1>" %count-row-push)
(keys:bind! %sample-row-keys "<mouse-2>" %count-row-push)
(keys:bind! %sample-row-keys "<down-mouse-1>" keys:ignore)
(keys:bind! %sample-row-keys "<drag-mouse-1>" keys:ignore)
(keys:bind! %sample-row-keys "<drag-mouse-2>" keys:ignore)
(keys:bind! list-keys "C-n" next-row)
(keys:bind! list-keys "<down>" next-row)
(keys:bind! list-keys "C-p" previous-row)
(keys:bind! list-keys "<up>" previous-row)
(keys:bind! list-keys "RET" choose-row)
(keys:bind! list-click-keys "<mouse-1>" keys:ignore)
(keys:bind! list-click-keys "<mouse-2>" keys:ignore)
;; A press would move point where it lands, and a press on a heading
;; lands on the list's first row, so the release alone selects.
(keys:bind! list-click-keys "<down-mouse-1>" keys:ignore)
(keys:bind! list-click-keys "<drag-mouse-1>" keys:ignore)
(keys:bind! list-click-keys "<drag-mouse-2>" keys:ignore)
(keys:bind! row-keys "<mouse-1>" choose-row)
(keys:bind! row-keys "<mouse-2>" choose-row)
(keys:bind! disabled-keys "<mouse-1>" keys:ignore)
(keys:bind! disabled-keys "<mouse-2>" keys:ignore)
(keys:bind! disabled-keys "RET" keys:ignore)
(keys:bind! disabled-keys "<down-mouse-1>" keys:ignore)
(keys:bind! disabled-keys "<drag-mouse-1>" keys:ignore)
(keys:bind! disabled-keys "<drag-mouse-2>" keys:ignore)
;; Ahead of the entries that find the button kind's own keymap.
(hooks:add! keys:find-keymaps %disabled-keymaps -10)
;; Ahead of the keymaps found by place, which the list's rows and text sit in.
(hooks:add! keys:find-keymaps %choosing-keymaps -5)
(tables:set! views:position-describers list describe-list)
(tables:set! web:stylesheets 'ui "ui/ui.css")
(tables:set! web:scripts 'ui-cursor "ui/cursor.js")
(tables:set! views:previews section-forward "landing-down")
(tables:set! views:previews section-backward "section-back")
(tables:set! views:previews tree-next-row "landing-down")
(tables:set! views:previews tree-previous-row "landing-up")
(hooks:add! buffers:killed forget-buffer!)
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list section-mouse-toggle choose-row next-row previous-row))
(tables:set! commands:command-modes showcase #t)
