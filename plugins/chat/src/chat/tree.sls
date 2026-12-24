#!tuna
(plugin (chat tree))
(import (agents) (ask) (minibuffer) (completion) (buffers) (document) (views) (layout) (layout-split) (modes) (ui) (kill-ring) (commands) (keys) (timers)
        (hooks) (options) (tables) (saved) (web) (haml)
        (chat source) (chat rows) (chat looking) (chat moves) (chat conversation) (chat branches) (chat text))

(define %self (current-owner))

(options:define-option start-view 'last (lambda (v) (or (eq? v 'last) (chat/rows:view? v)))
  "The view a conversation's tree opens in: last, as the one before was left, or one of the five of chat/rows:view.")

(options:define-option times 'last (lambda (v) (and (memq v '(last none labels all)) #t))
  "Which times a tree shows as it opens: last, as the one before was left, none, those of labels, or all.")

(options:define-option follow? #t boolean?
  "Whether a chat shows the place at point in its tree; F changes it for one tree.")

(options:define-option back-on-quit? #t boolean?
  "Whether chat/tree:quit shows again what the chat showed before; off, the chat stays where the tree led it.")

(options:define-option type-to-search? #f boolean?
  "Whether a letter typed in a tree searches; each command is then on C-c and its letter.")

(saved:define-saved %last '(default none)
  (lambda (v) (and (list? v) (fx= (length v) 2) (chat/rows:view? (car v)) (and (memq (cadr v) '(none labels all)) #t))))

(tables:define-table keymap "Keys in a conversation's tree.")

(tables:define-table row-keymap "Clicks on a row of a conversation's tree.")

(tables:define-table typing-keymap "Looked up before chat/tree:keymap while chat/tree:type-to-search? is on.")

(hooks:define-hook mode-hook "Called in each conversation's tree as its mode is set.")

(modes:define-major-mode mode (parent ui:tree-mode) (lighter "Chat tree") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define-record-type (%state %make-state %state?)
  (sealed #t)
  (fields conversation chat-buffer (mutable view) (mutable times) (mutable follows?) (mutable words) (mutable folded)
          (mutable tree) (mutable rows) (mutable places) (mutable shown-key) (mutable points))
  (protocol
    (lambda (new)
      (lambda (c chat-buffer view times follows?)
        (new c chat-buffer view times follows? '() '() #f '() (make-hashtable equal-hash equal?) 'here #f)))))

(define %states (make-weak-eq-hashtable))

(define (%state-of b) (hashtable-ref %states b #f))

(define (%trees) (filter (lambda (b) (and (buffers:live? b) (%state-of b))) (vector->list (hashtable-keys %states))))

(define (%tree-of c) (find (lambda (b) (eq? (%state-conversation (%state-of b)) c)) (%trees)))

(define (%here who)
  (let* ([b (views:buffer (views:current))] [s (%state-of b)])
    (unless s (error who "not in a conversation's tree"))
    (values b s)))

(define (%entry s)
  (or (chat/source:entry-of (%state-conversation s)) (error 'chat/tree "the chat has ended")))

(define (%views-of b) (filter (lambda (v) (eq? (views:buffer v) b)) (layout:views)))

;;; Rows

(define (%who s n)
  (let ([kind (chat/source:node-kind-of n)])
    (cond
      [(eq? kind (chat/source:node-kind message)) "you"]
      [(eq? kind (chat/source:node-kind reply)) (string-downcase (chat/source:title (%entry s) (%state-conversation s)))]
      [else ""])))

(define (%node-words n)
  (let ([text (chat/source:node-text n)] [ended (chat/source:node-ended n)])
    (cond
      [(not (string=? text "")) (one-line text 200)]
      [(eq? ended (agents:outcome cancelled)) "stopped"]
      [(eq? ended (agents:outcome failed)) "failed"]
      [(eq? (chat/source:node-kind-of n) (chat/source:node-kind reply)) "tool calls"]
      [else "empty"])))

(define (%match s)
  (let ([words (%state-words s)])
    (and (pair? words)
         (lambda (n)
           (let ([text (string-downcase (string-append (%who s n) " " (chat/source:node-text n) " " (or (chat/source:node-label n) "")))])
             (for-all (lambda (word) (%contains? text word)) words))))))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i m) n)
           (or (let same ([j 0]) (or (fx= j m) (and (char=? (string-ref s (fx+ i j)) (string-ref part j)) (same (fx+ j 1)))))
               (loop (fx+ i 1)))))))

(define-record-type (%shown %make-shown %shown?)
  (sealed #t)
  (fields row hidden))

(define (%fold s rows)
  (let loop ([rows rows] [acc '()])
    (cond
      [(null? rows) (reverse acc)]
      [(member (chat/rows:row-key (car rows)) (%state-folded s))
       (let-values ([(hidden rest) (%until-fork (cdr rows))])
         (loop rest (cons (%make-shown (car rows) (length hidden)) acc)))]
      [else (loop (cdr rows) (cons (%make-shown (car rows) #f) acc))])))

(define (%until-fork rows)
  (let loop ([rows rows] [hidden '()])
    (if (or (null? rows) (pair? (chat/rows:row-ways (car rows))) (not (chat/rows:row-node (car rows))))
        (values (reverse hidden) rows)
        (loop (cdr rows) (cons (car rows) hidden)))))

(define (%ui-rows s rows above)
  (map (lambda (shown)
         (let* ([r (%shown-row shown)] [n (chat/rows:row-node r)] [key (chat/rows:row-key r)]
                [label (if n (%node-words n) "you are here")])
           (hashtable-set! (%state-places s) key (cons above rows))
           (cond
             [(pair? (chat/rows:row-ways r)) (ui:tree-open-branch key label row-keymap shown (%ui-rows s (chat/rows:row-ways r) key))]
             [(pair? (chat/rows:row-inside r))
              ((if (pair? (%state-words s)) ui:tree-open-branch ui:tree-branch)
               key label row-keymap shown (%ui-rows s (chat/rows:row-inside r) key))]
             [else (ui:tree-leaf key label row-keymap shown)])))
       (%fold s rows)))

(define (%rows-below row)
  (let ([s (%state-of (buffers:current))])
    (cond
      [(not s) '()]
      [(not row) (%ui-rows s (%state-rows s) #f)]
      [else
       (let ([r (%shown-row (ui:tree-row-value row))])
         (%ui-rows s (append (chat/rows:row-inside r) (chat/rows:row-ways r)) (ui:tree-row-key row)))])))

(define (%key-above key)
  (let ([p (hashtable-ref (%state-places (%state-of (buffers:current))) key #f)]) (and p (car p))))

(define (%view-name v)
  (case v [(default) "default"] [(no-tools) "no tools"] [(yours) "yours"] [(labelled) "labelled"] [else "all"]))

(define (show-view view)
  (let ([s (and (views:buffer view) (%state-of (views:buffer view)))])
    (and s (string-append (%view-name (%state-view s)) (if (pair? (%state-words s)) (string-append " · " (joined (%state-words s) " ")) "")))))

(ui:define-segment view-segment (show show-view))

(define (%title s)
  (let* ([entry (%entry s)] [c (%state-conversation s)] [name-of (chat/source:session-name (cdr entry))]
         [name (or (and name-of (name-of c)) (chat/conversation:first-message entry c) (chat/source:title entry c))])
    (shortened (one-line name 60) 40)))

;; ROWS are made anew from the tree. Point keeps its row or, when this
;; view leaves it out, goes to the nearest above it.
(define (%make-rows! b)
  (let* ([s (%state-of b)] [t (%state-tree s)] [before (%keys-in-order (%state-rows s))])
    (%state-rows-set! s (chat/rows:rows t (%state-view s) (%match s)))
    (hashtable-clear! (%state-places s))
    (let ([keys (map (lambda (v) (let ([row (ui:tree-row-at v)]) (cons v (and row (ui:tree-row-key row))))) (%views-of b))])
      (buffers:with-buffer b
        (ui:set-tree-rows! b #f (%ui-rows s (%state-rows s) #f))
        (call-as-owner %self (lambda () (options:set-local! layout:view-title (%title s)))))
      (for-each
        (lambda (p)
          (let ([key (and (cdr p) (%nearest s before (cdr p)))])
            (when key (ui:reveal-tree-row! (car p) key))))
        keys))))

(define (%keys-in-order rows)
  (fold-right (lambda (r keys) (cons (chat/rows:row-key r) (append (%keys-in-order (chat/rows:row-inside r)) (%keys-in-order (chat/rows:row-ways r)) keys))) '() rows))

(define (%nearest s before key)
  (let ([places (%state-places s)])
    (if (hashtable-contains? places key)
        key
        (let loop ([keys before] [near #f])
          (cond
            [(null? keys) near]
            [(equal? (car keys) key) near]
            [else (loop (cdr keys) (if (hashtable-contains? places (car keys)) (car keys) near))])))))

;;; Drawing

(define (%inside-count r) (chat/rows:count-rows (chat/rows:row-inside r)))

(define (%time-of s n)
  (case (%state-times s)
    [(none) #f]
    [(labels) (chat/source:node-label-time n)]
    [else (or (chat/source:node-label-time n) (chat/source:node-time n))]))

(define (%draw-row row view label open?)
  (let* ([s (%state-of (views:buffer view))] [shown (ui:tree-row-value row)] [r (%shown-row shown)] [n (chat/rows:row-node r)])
    (if (not n)
        (list (haml (:div.chat-tree-row.chat-tree-here label)))
        (let* ([ways (length (filter chat/rows:row-node (chat/rows:row-ways r)))] [inside (if open? 0 (%inside-count r))] [time (%time-of s n)]
               [note (cond
                       [(%shown-hidden shown) => (lambda (hidden) (format "+~a" hidden))]
                       [(fx> ways 0) (format "~a ways" (fx+ ways 1))]
                       [(fx> inside 0) (format "~a more" inside)]
                       [else #f])])
          (list
            (haml (:div.chat-tree-row ([data-kind (symbol->string (chat/source:node-kind-of n))])
                    (:span.chat-tree-who (%who s n))
                    label
                    (ui:draw-actions view (list %go-action %label-action))
                    (when (chat/source:node-label n) (:span.chat-label (chat/source:node-label n)))
                    (when time (:span.chat-tree-note (completion:age-text time)))
                    (when note (:span.chat-tree-note note)))))))))

;;; Following

(define (%row-here who)
  (let*-values ([(b s) (%here who)] [(row) (values (ui:tree-row-at (views:current)))])
    (unless row (error who "no row is at point"))
    (values b s (%shown-row (ui:tree-row-value row)))))

(define (%chat-views s) (%views-of (%state-chat-buffer s)))

(define (%show-row! b s key)
  (let* ([entry (%entry s)] [c (%state-conversation s)] [t (%state-tree s)]
         [wanted? (lambda () (and (equal? key (%state-shown-key s)) (%leads? b s)))])
    (cond
      [(eq? key 'here)
       (chat/branches:show-in-passing! entry c #f wanted?)
       (when (wanted?) (chat/branches:go-to-end! entry c))]
      [else
       (chat/branches:show-in-passing! entry c key wanted?)
       ;; Not every node is an item of its own: a tool's result is drawn in
       ;; the reply that called it.
       (let loop ([id key])
         (let ([n (and id (chat/rows:node-of t id))])
           (when (and n (wanted?) (not (chat/branches:go-to-message! entry c id)))
             (loop (chat/source:node-parent n)))))])))

;; Another branch of a long conversation takes a tenth of a second or more
;; to write, so a key held down passes over those it does not stop at.
(define %rest-seconds 0.06)

(define (%rest) (suspend (lambda (resume) (timers:run-after %rest-seconds (lambda () (resume void))))))

(define (%another-branch? s key)
  (let* ([t (%state-tree s)] [l (chat/looking:look-of (%state-conversation s))]
         [end (and (string? key) (not (chat/rows:current? t key)) (chat/rows:newest t key))])
    (not (equal? end (and l (chat/looking:look-place l))))))

(define (%leads? b s)
  (let ([v (layout:selected-view)])
    (and v (buffers:live? b) (eq? (views:buffer v) b) (%state-follows? s))))

;; Every way that moves point leads the chat, so what is compared is the
;; row and not the command.
(define (%after-command command)
  (%drop-ended!)
  (let* ([v (layout:selected-view)] [b (and v (views:buffer v))] [s (and b (%state-of b))] [row (and s (ui:tree-row-at v))]
         [key (and row (ui:tree-row-key row))])
    (when (and key (%leads? b s) (not (equal? key (%state-shown-key s))) (pair? (%chat-views s)))
      (%state-shown-key-set! s key)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (when (%another-branch? s key) (%rest))
              (when (and (equal? key (%state-shown-key s)) (%leads? b s) (chat/source:entry-of (%state-conversation s)))
                (%show-row! b s key)))))))))

(commands:define-command (toggle-follow)
  "Makes the chat stay where it is as point moves in its tree, or follow it again."
  (let-values ([(b s) (%here 'chat/tree:toggle-follow)])
    (%state-follows?-set! s (not (%state-follows? s)))
    (%state-shown-key-set! s #f)
    (ask:message (if (%state-follows? s) "The chat follows" "The chat stays"))))

;;; Showing and leaving

(define (%name entry c) (buffers:free-name (string-append "*" (string-downcase (chat/source:title entry c)) " tree*")))

(define (%make-tree! entry c name)
  (let ([b (ui:make-tree name %rows-below %draw-row %key-above)] [last (%last)])
    (hashtable-set! %states b
      (%make-state c (chat/conversation:buffer-of entry c) (if (eq? (start-view) 'last) (car last) (start-view)) (if (eq? (times) 'last) (cadr last) (times)) (follow?)))
    (modes:set-major-mode mode b)
    b))

(define (%columns view)
  (let ([client (web:current-client)])
    (and client (let-values ([(columns lines) (views:body-size view client)]) columns))))

;; Half a chat is wide enough for a tree sooner than for code, and half a
;; phone's screen is too little for either.
(define (%display-beside b)
  (let ([columns (%columns (layout:selected-view))] [width (layout-split:split-width-threshold)])
    (if (and columns (< columns 70))
        (layout:display-in-selected-view b)
        (options:with ([layout-split:split-width-threshold (and width (min width 100))])
          (layout:display-in-other-view b)))))

(define (show! entry c)
  (unless (chat/source:tree-nodes (cdr entry))
    (error 'chat/tree:show (string-append (chat/source:title entry c) " has no tree of its conversation")))
  (let* ([t (chat/looking:read-tree! entry c)] [b (or (%tree-of c) (%make-tree! entry c (%name entry c)))] [s (%state-of b)])
    (%remember-open!)
    (%state-tree-set! s t)
    (%state-points-set! s (map (lambda (v) (cons v (views:point v))) (%chat-views s)))
    (%make-rows! b)
    (let ([v (layout:display-buffer b %display-beside)])
      (layout:select! v)
      (%state-shown-key-set! s 'here)
      (ui:reveal-tree-row! v 'here))))

(commands:define-command (show)
  "Shows the tree of the conversation: the branch the agent is on, and the ways it left."
  (let ([c (chat/conversation:current-conversation 'chat/tree:show)])
    (show! (chat/source:entry-of c) c)))

(define (%close! b)
  (let ([v (find (lambda (v) (eq? v (layout:selected-view))) (%views-of b))])
    (when v (layout:quit-view))
    (buffers:kill! b)))

(define (%select-chat! c)
  (let* ([b (chat/conversation:buffer c)] [v (find (lambda (v) (eq? (views:buffer v) b)) (layout:views))])
    (if v (layout:select! v) (layout:switch-to-buffer b))))

(define (leave-for-prompt! b c)
  (%close! b)
  (%select-chat! c)
  (views:set-point! (layout:selected-view) (chat/conversation:prompt-end c)))

(define (%put-back! s)
  (chat/looking:end-passing! (%state-conversation s))
  (let ([b (%state-chat-buffer s)])
    (chat/conversation:rewrite! (%entry s) (%state-conversation s) b)
    (for-each (lambda (p) (when (and (eq? (views:buffer (car p)) b) (fx<= (cdr p) (document:length (buffers:document b)))) (views:set-point! (car p) (cdr p))))
              (or (%state-points s) '()))))

(commands:define-command (quit)
  "Closes the tree and shows again what the chat showed before, unless chat/tree:back-on-quit? is off."
  (let-values ([(b s) (%here 'chat/tree:quit)])
    (%state-shown-key-set! s #f)
    (if (back-on-quit?)
        (%put-back! s)
        (chat/looking:settle-passing! (%entry s) (%state-conversation s)))
    (%close! b)
    (%select-chat! (%state-conversation s))))

(commands:define-command (go [stay? (and (commands:prefix-argument) #t)])
  "Goes on from the row at point: a message of yours comes to the prompt to be said again, and at another row the agent goes on after it. With C-u, the tree stays."
  (let-values ([(b s r) (%row-here 'chat/tree:go)])
    (let* ([entry (%entry s)] [c (%state-conversation s)] [n (chat/rows:row-node r)] [t (%state-tree s)])
      (unless (chat/moves:move-of c) (chat/looking:end-passing! c))
      (chat/branches:check-free 'chat/tree:go entry c)
      (%state-shown-key-set! s #f)
      (when (cond
              [(not n) (chat/branches:go-on-from! 'chat/tree:go entry c (chat/rows:current t))]
              [(eq? (chat/source:node-kind-of n) (chat/source:node-kind message))
               (chat/branches:edit! 'chat/tree:go entry c (chat/source:node-id n))
               #t]
              [else
               (let ([last (chat/rows:last-result t (chat/source:node-id n))])
                 (unless (string=? last (chat/source:node-id n)) (ask:message "After the last result of that reply"))
                 (chat/branches:go-on-from! 'chat/tree:go entry c last))])
        (unless stay?
          (leave-for-prompt! b c))))))

;;; Views

(define (%keep-look! s) (saved:set! %last (list (%state-view s) (%state-times s))))

(define (%set-view! who v)
  (let-values ([(b s) (%here who)])
    (%state-view-set! s v)
    (%state-folded-set! s '())
    (%keep-look! s)
    (%make-rows! b)
    (when (and (eq? v 'labelled) (null? (cdr (%state-rows s))))
      (ask:message "No labels: L gives one, and d shows the default view"))))

(define (%toggle-view! who v)
  (let-values ([(b s) (%here who)]) (%set-view! who (if (eq? (%state-view s) v) 'default v))))

(define %in-order '(default no-tools yours labelled all))

(define (%turn-view! who n)
  (let*-values ([(b s) (%here who)] [(at) (values (fx- 5 (length (memq (%state-view s) %in-order))))])
    (%set-view! who (list-ref %in-order (fxmod (fx+ at n) 5)))))

(commands:define-command (default-view) "Shows messages, replies, tools and summaries." (%set-view! 'chat/tree:default-view 'default))
(commands:define-command (without-tools) "Leaves out the results of tools, or shows them again." (%toggle-view! 'chat/tree:without-tools 'no-tools))
(commands:define-command (yours) "Shows your messages alone, or everything said again." (%toggle-view! 'chat/tree:yours 'yours))
(commands:define-command (labelled) "Shows what has a label alone, or everything said again." (%toggle-view! 'chat/tree:labelled 'labelled))
(commands:define-command (everything) "Shows the agent's own notes too, or the default view again." (%toggle-view! 'chat/tree:everything 'all))
(commands:define-command (next-view) "Shows the next of the five views." (%turn-view! 'chat/tree:next-view 1))
(commands:define-command (previous-view) "Shows the view before of the five." (%turn-view! 'chat/tree:previous-view -1))

(commands:define-command (next-times)
  "Shows the times of labels, then those of every row, then none."
  (let-values ([(b s) (%here 'chat/tree:next-times)])
    (%state-times-set! s (case (%state-times s) [(none) 'labels] [(labels) 'all] [else 'none]))
    (%keep-look! s)
    (ask:message (case (%state-times s) [(none) "No times"] [(labels) "Times of labels"] [else "Times of every row"]))))

(commands:define-command (refresh)
  "Reads the tree from the agent again."
  (let-values ([(b s) (%here 'chat/tree:refresh)])
    (chat/looking:read-tree! (%entry s) (%state-conversation s))))

;;; Stretches

(define (%level s key)
  (let ([p (hashtable-ref (%state-places s) key #f)]) (if p (cdr p) '())))

(define (%go-to-key! b key)
  (ui:reveal-tree-row! (views:current) key))

(commands:define-command (fold)
  "Goes to the first row of the stretch between two forks that point is in and, from there, folds the stretch."
  (let*-values ([(b s r) (%row-here 'chat/tree:fold)])
    (let* ([key (chat/rows:row-key r)] [level (%level s key)] [start (chat/rows:stretch-start level key)])
      (cond
        [(not (equal? key start)) (%go-to-key! b start)]
        [(let-values ([(hidden rest) (%until-fork (cdr (memp (lambda (r) (equal? (chat/rows:row-key r) key)) level)))]) (pair? hidden))
         (%state-folded-set! s (cons key (remove key (%state-folded s))))
         (%make-rows! b)]
        [else (void)]))))

(commands:define-command (unfold)
  "Unfolds the stretch at point or, when it is not folded, goes to the next."
  (let*-values ([(b s r) (%row-here 'chat/tree:unfold)])
    (let ([key (chat/rows:row-key r)])
      (cond
        [(member key (%state-folded s))
         (%state-folded-set! s (remove key (%state-folded s)))
         (%make-rows! b)]
        [(chat/rows:next-stretch (%level s key) key) => (lambda (next) (%go-to-key! b next))]))))

;;; Search

(define (%narrow! b words)
  (let ([s (%state-of b)])
    (unless (equal? words (%state-words s))
      (%state-words-set! s words)
      (%state-folded-set! s '())
      (%make-rows! b))))

(define (%words text)
  (let loop ([cs (string->list (string-downcase text))] [word '()] [words '()])
    (let ([ended (lambda () (if (null? word) words (cons (list->string (reverse word)) words)))])
      (cond
        [(null? cs) (reverse (ended))]
        [(char-whitespace? (car cs)) (loop (cdr cs) '() (ended))]
        [else (loop (cdr cs) (cons (car cs) word) words)]))))

(define %searching #f)

(define (%search! b input)
  (guard (c [(cancelled? c) (%narrow! b '()) (raise c)])
    (minibuffer:call-with-setup
      (lambda (p)
        (set! %searching (cons p b))
        (minibuffer:set-input! p input)
        (%narrow! b (%words input)))
      (lambda () (minibuffer:read "Search the tree: " #f)))))

(define (%input-changed p)
  (when (and %searching (eq? p (car %searching)) (buffers:live? (cdr %searching)))
    (%narrow! (cdr %searching) (%words (minibuffer:input p)))))

(commands:define-command (search)
  "Narrows the tree, as you type, to the rows that hold every word, in what was said, its label and who said it."
  (let-values ([(b s) (%here 'chat/tree:search)])
    (%search! b (joined (%state-words s) " "))))

(commands:define-command (search-typed [text (keys:command-keys)])
  "Searches the tree, beginning with the key typed."
  (let-values ([(b s) (%here 'chat/tree:search-typed)])
    (%search! b (if (string=? text "SPC") "" text))))

(commands:define-command (show-all)
  "Ends a search that was kept, and shows every row of the view."
  (let-values ([(b s) (%here 'chat/tree:show-all)])
    (if (pair? (%state-words s)) (%narrow! b '()) (commands:run keys:keyboard-quit))))

;;; On a row

(define (%node-here who)
  (let*-values ([(b s r) (%row-here who)])
    (unless (chat/rows:row-node r) (error who "nothing said is on this row"))
    (values s (chat/rows:row-node r))))

(commands:define-command (label)
  "Reads a label for the row at point; an empty one removes it."
  (let-values ([(s n) (%node-here 'chat/tree:label)])
    (chat/branches:label-node! (%entry s) (%state-conversation s) (chat/source:node-id n))))

(commands:define-command (copy)
  "Copies the whole of what the row at point says to the kill ring."
  (let*-values ([(s n) (%node-here 'chat/tree:copy)] [(entry) (values (%entry s))] [(c) (values (%state-conversation s))])
    (let* ([node-of (chat/source:tree-node-of (cdr entry))] [id (chat/source:node-id n)]
           [item (find (lambda (i) (equal? (node-of c i) id)) ((chat/source:tree-items-at (cdr entry)) c id))]
           [text (if item (chat/branches:message-text entry c item) "")] [text (if (string=? text "") (chat/source:node-text n) text)])
      (when (string=? text "") (error 'chat/tree:copy "nothing to copy"))
      (kill-ring:push! (list text)))))

(define (chosen-node who)
  (let-values ([(s n) (%node-here who)]) (values (%entry s) (%state-conversation s) n)))

(commands:define-command (select-clicked [event (keys:command-event)])
  "Selects the row clicked, and shows its place in the chat."
  (let* ([posn (keys:event-end event)] [view (views:posn-view posn)] [p (views:posn-point posn)])
    (when (and view p)
      (layout:select! view)
      (views:set-point! view p))))

(ui:define-action %go-action (title "Go on from here") (icon 'go-to-file "→") (command go))
(ui:define-action %label-action (title "Label") (icon 'tag "#") (command label))

;;; Keeping up

;; A window comes back after a restart by its buffer's name, so a tree
;; that was open is made again under it: its name, its source and its
;; session.
(saved:define-saved %open '()
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (list? e) (fx= (length e) 3) (string? (car e)) (symbol? (cadr e)) (string? (caddr e)))) v))))

(define (%remember-open!)
  (let ([now (filter values
               (map (lambda (b)
                      (let* ([c (%state-conversation (%state-of b))] [entry (chat/source:entry-of c)] [id (and entry (chat/source:id entry c))])
                        (and id (list (buffers:name b) (car entry) id))))
                    (%trees)))])
    (unless (equal? now (%open)) (saved:set! %open now))))

(define (%reopen! source)
  (let ([entry (assq source (chat/source:source-entries))])
    (for-each
      (lambda (e)
        (let ([c (and (eq? (cadr e) source) (not (buffers:find (car e)))
                      (find (lambda (c) (equal? (chat/source:id entry c) (caddr e))) ((chat/source:session-conversations (cdr entry)))))])
          (when c (%make-tree! entry c (car e)))))
      (%open))))

(define (%changed c)
  (let* ([b (%tree-of c)] [s (and b (%state-of b))] [t (and s (chat/looking:tree c))])
    (when (and t (not (eq? t (%state-tree s))))
      (let ([here? (map (lambda (v) (let ([row (ui:tree-row-at v)]) (and row (eq? (ui:tree-row-key row) 'here)))) (%views-of b))])
        (%state-tree-set! s t)
        (%make-rows! b)
        (for-each (lambda (v here?) (when here? (ui:reveal-tree-row! v 'here))) (%views-of b) here?)))))

;; A chat may be killed, or go on in another conversation.
(define (%ended? s)
  (let ([b (%state-chat-buffer s)])
    (not (and (buffers:live? b) (eq? (chat/conversation:conversation-of b) (%state-conversation s))))))

(define (%drop-ended!)
  (for-each (lambda (b) (when (%ended? (%state-of b)) (buffers:kill! b))) (%trees)))

(define (%buffer-killed b)
  (when (%state-of b) (call-as-owner %self %remember-open!))
  (unless (%state-of b)
    (when (exists (lambda (tree) (eq? (%state-chat-buffer (%state-of tree)) b)) (%trees))
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%drop-ended!))))))))

(define (showing? c) (let ([b (%tree-of c)]) (and b (pair? (%views-of b)))))

(define (%typing-keymaps client posn)
  (let* ([v (and (not posn) (views:current))] [b (and v (views:buffer v))])
    (if (and b (%state-of b) (buffers:with-buffer b (type-to-search?))) (list typing-keymap) '())))

(tables:set! chat/conversation:tree-watchers 'tree showing?)
(hooks:add! keys:find-keymaps %typing-keymaps -5)
(hooks:add! chat/looking:changed %changed)
(hooks:add! chat/source:source-defined %reopen!)
(hooks:add! commands:after-command %after-command)
(hooks:add! minibuffer:input-changed %input-changed)
(hooks:add! buffers:killed %buffer-killed)
