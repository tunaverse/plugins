#!tuna
(plugin chat)
(import (agents) (ask) (buffers) (document) (views) (layout) (keys) (commands) (modes) (files) (editing) (jump-history) (kill-ring) (rich-text) (syntax-highlighting)
        (status-line) (ui) (web) (browse-url) (hooks) (options) (tables) (transient) (completion)
        (chat source) (chat looking) (chat moves) (chat drawing) (chat pictures) (chat conversation) (chat branches) (chat tree) (chat questions) (chat picker) (chat slash) (chat menu) (chat scrolled) (chat launches) (chat text))

(define %self (current-owner))

(options:define-option default-source #f (lambda (v) (or (not v) (symbol? v)))
  "The source chat:toggle and chat:add-region start a conversation with when the project has no chat; #f for the source of the chat used last.")

(tables:define-table keymap "Keys anywhere in a chat.")

(tables:define-table status-keymap "Clicks on a chat's status segment.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (lighter "Chat") (keymap keymap) (hook %mode-hook) (plugin-only #t))

(define (%attach-media! media)
  (let ([b (chat/conversation:buffer (chat/conversation:current-conversation 'chat:attach))])
    (for-each
      (lambda (m ticket)
        (guard (e [#t
                   (chat/conversation:picture-came! b ticket #f)
                   (when (cancelled? e) (ask:message "The image on its way was given up; paste it again"))
                   (raise e)])
          (chat/conversation:picture-came! b ticket
            (chat/pictures:keep! (chat/pictures:from-bytes (editing:media-bytes m)) (string-append "\"" (editing:media-name m) "\"")))))
      media (map (lambda (m) (chat/conversation:picture-coming! b)) media))))

(define (%media-handler type) (and (prefix? "image/" type) %attach-media!))

(define (%set-up-buffer)
  (options:set-local! views:tail #t views:wrap-lines #t views:hand-scroll-moves-point #f views:foot-start chat/conversation:foot-position)
  (hooks:add-local! editing:media-handlers %media-handler))

(define %history-place (make-eq-hashtable))

(define (%start-choices folder)
  (fold-right
    (lambda (entry choices)
      (let ([title #f])
        (chat/conversation:reporting (lambda () (set! title (chat/source:title entry #f))))
        (if title
            (cons (cons (string-append title " chat") (lambda () (chat/conversation:show! ((chat/source:session-start (cdr entry)) folder)))) choices)
            choices)))
    '() (chat/source:source-entries)))

(define (%default-source-name)
  (let ([chosen (default-source)])
    (cond
      [(and chosen (tables:ref chat/source:sources chosen #f)) chosen]
      [(let ([c (chat/conversation:last-used)]) (and c (chat/source:entry-of c))) => car]
      [(pair? (chat/source:source-entries)) (car (car (chat/source:source-entries)))]
      [else (error 'chat "no chat source is loaded")])))

(define (%stop-showing! v)
  (if (layout:deletion-refusal (layout:view-node v))
      (let ([skip? (views:skipped-buffer-predicate)])
        (options:with ([views:skipped-buffer-predicate (lambda (view o reason) (or (skip? view o reason) (chat/conversation:shown-in o)))])
          (views:replace-buffer! v)
          (void)))
      (layout:delete-part! (layout:view-node v))))

;; The selected view goes last, so it is kept when it is the last view
;; its region has.
(commands:define-command (toggle)
  "Shows the chat used last in the current buffer's project, or stops showing it in every view that shows it."
  (let* ([b (chat/conversation:current-buffer)] [last (chat/conversation:last-in b #f)]
         [shown (if last
                    (let ([chat-buffer (chat/conversation:buffer-of (car last) (cdr last))])
                      (filter (lambda (v) (eq? (views:buffer v) chat-buffer)) (layout:views)))
                    '())]
         [selected (layout:selected-view)])
    (if (null? shown)
        (chat/conversation:show! (if last (cdr last) (chat/conversation:start! (%default-source-name) (chat/conversation:folder-for b))))
        (for-each %stop-showing! (append (remq selected shown) (if (memq selected shown) (list selected) '()))))))

(commands:define-command (add-region)
  "Adds the region to the prompt of the chat used last in its project, and shows the chat; asks to start one when there is none."
  (let-values ([(b start end) (chat/picker:region 'chat:add-region)])
    (let ([c (cond
               [(chat/conversation:last-in b #f) => cdr]
               [else
                (let* ([name (%default-source-name)] [folder (chat/conversation:folder-for b)])
                  (and (ask:y-or-n? (string-append "Start a " (chat/source:title (cons name (tables:ref chat/source:sources name #f)) #f)
                                                   " chat in " (files:abbreviated-path folder) "? "))
                       (chat/conversation:start! name folder)))])])
      (when c (%add-region! c b start end)))))

(define (%add-region! c b start end)
  (chat/conversation:add-to-prompt! c (chat/conversation:region-text c b start end))
  (editing:clear-marks! (views:current))
  (chat/conversation:show! c))

(commands:define-command (add-region-to [c (chat/picker:read-region-chat 'chat:add-region-to)])
  "Adds the region to the prompt of C, as chat:add-region does, clears the mark, and shows the chat."
  (chat/source:check-conversation 'chat:add-region-to c)
  (let-values ([(b start end) (chat/picker:region 'chat:add-region-to)])
    (%add-region! c b start end)))

(define (%go-to-end! b)
  (let ([v (views:current)])
    (when (and v (eq? (views:buffer v) b))
      (chat/scrolled:show-end! v))))

(define (%condition-text c) (if (message-condition? c) (condition-message c) ""))

(define (%give! entry c content deliver)
  (define (back! why)
    (chat/conversation:put-back! c content)
    (when (chat/source:live? entry c) (chat/conversation:add-notice! entry c (chat/source:level warning) why)))
  (guard (e [(chat/source:refused? e) (back! (%condition-text e))]
            [(chat/conversation:refused? entry e)
             (back! (string-append (chat/source:title entry c) " refused the prompt: " (%condition-text e)))])
    (deliver)))

;; What is said goes to the branch the chat shows.
(define (%submit! who deliver)
  (let* ([c (chat/conversation:current-conversation who)] [entry (chat/source:entry-of c)] [b (chat/conversation:buffer-of entry c)]
         [text (chat/conversation:prompt-text b)] [content (chat/conversation:prompt-content b)])
    (define (take! left)
      (chat/conversation:leave-ended! c)
      (unless (string=? (trimmed text) "") (chat/conversation:remember! entry text))
      (hashtable-delete! %history-place b)
      (buffers:with-silent-edits b (chat/conversation:set-prompt-content! b left))
      (chat/conversation:use! c)
      (%go-to-end! b))
    (when (chat/conversation:holding? b) (error who "a message waits for its image; C-g gives it back"))
    (unless (or (and (chat/source:empty-content? content) (not (chat/conversation:coming? b))) (%shows-edit-first? who entry c))
      (let ([command (chat/slash:command-in entry c text)])
        (cond
          [command
           (take! (chat/source:content "" (chat/source:content-pictures content)))
           (%give! entry c text command)]
          [(chat/conversation:coming? b)
           (%check-takes-pictures who entry c content)
           (let ([place (%place-shown c)])
             (take! "")
             (let ([content (chat/conversation:with-coming! entry c b content)])
               (when content (%send-held! who entry c content place deliver))))]
          [else
           (%check-takes-pictures who entry c content)
           (cond
             [(chat/looking:look-of c) (chat/branches:send-from-place! who entry c content (lambda () (take! "")))]
             [else
              (take! "")
              (%give! entry c content (lambda () (deliver (cdr entry) c content)))])])))))

(define (%place-shown c) (let ([l (chat/looking:look-of c)]) (and l (chat/looking:look-place l))))

;; Its image has come; meanwhile the chat may have been closed, or may
;; show another place, where the message was not meant for.
(define (%send-held! who entry c content place deliver)
  (define (back! why)
    (chat/conversation:put-back! c content)
    (when why (error who why)))
  (let ([refusal (chat/pictures:refusal entry c (chat/source:content-pictures content))])
    (cond
      [(not (chat/source:live? entry c)) (back! #f)]
      [refusal (back! refusal)]
      [(or (chat/moves:move-of c) (not (equal? place (%place-shown c)))) (back! "nothing was sent, as the chat has moved to another place since")]
      [place (chat/branches:send-from-place! who entry c content void)]
      [else (%give! entry c content (lambda () (deliver (cdr entry) c content)))])))

;; What the tree shows in passing over an edit is not where the edit goes.
(define (%shows-edit-first? who entry c)
  (let ([over? (chat/looking:over-an-edit? c)])
    (chat/branches:check-free who entry c)
    (when over?
      (chat/conversation:rewrite! entry c (chat/conversation:buffer-of entry c))
      (ask:message "This is where your edit goes; the same key again sends it"))
    over?))

(define (%check-takes-pictures who entry c content)
  (let ([refusal (chat/pictures:refusal entry c (chat/source:content-pictures content))])
    (when refusal (error who refusal))))

(commands:define-command (send)
  "Moves the prompt's text into the prompt history and sends it to the agent; while the agent works, it reads the text at its next step."
  (%submit! 'chat:send (lambda (s c content) ((chat/source:prompt-send! s) c content))))

(commands:define-command (follow-up)
  "Moves the prompt's text into the prompt history and sends it to the agent; while the agent works, held until its turn ends."
  (%submit! 'chat:follow-up (lambda (s c content) ((or (chat/source:prompt-follow-up! s) (chat/source:prompt-send! s)) c content))))

(commands:define-command (send-now)
  "Moves the prompt's text into the prompt history and sends it to the agent; while the agent works, into its running turn at once."
  (let* ([c (chat/conversation:current-conversation 'chat:send-now)] [entry (chat/source:entry-of c)] [s (cdr entry)])
    (chat/branches:check-free 'chat:send-now entry c)
    (when (and (chat/conversation:working? entry c) (not (chat/source:prompt-send-now! s))
               (not (chat/source:empty-content? (chat/conversation:prompt-content (chat/conversation:buffer-of entry c)))))
      (error 'chat:send-now (string-append (chat/source:title entry c) " takes no text into a running turn")))
    (%submit! 'chat:send-now
      (lambda (s c content)
        ((if (chat/conversation:working? entry c) (chat/source:prompt-send-now! s) (chat/source:prompt-send! s)) c content)))))

(commands:define-command (remove-picture)
  "Takes the last picture out of the prompt."
  (let ([b (chat/conversation:buffer (chat/conversation:current-conversation 'chat:remove-picture))])
    (chat/conversation:remove-picture! b (fx- (length (chat/conversation:prompt-pictures b)) 1))))

(commands:define-command (cancel)
  "Stops the agent's turn and its questions; what was queued comes back to the prompt."
  (chat/conversation:cancel! (chat/conversation:current-conversation 'chat:cancel)))

(commands:define-command (take-queue)
  "Brings what the agent has queued back to the prompt."
  (let* ([c (chat/conversation:current-conversation 'chat:take-queue)] [entry (chat/source:entry-of c)] [take (chat/source:prompt-take-queue! (cdr entry))])
    (when take
      (chat/conversation:put-back-all! entry c (take c)))))

(define-enumeration escape-choice (tree fork none) %escape-choices)

(options:define-option double-escape (escape-choice tree) (lambda (v) (and (symbol? v) (enum-set-member? v (enum-set-universe (%escape-choices)))))
  "What ESC pressed twice in an empty prompt does: shows the conversation's tree, forks from a message of yours that is chosen, or none.")

(define (%escaped-twice! entry c)
  (let ([does (double-escape)])
    (cond
      [(and (eq? does (escape-choice tree)) (chat/source:tree-nodes (cdr entry))) (chat/tree:show! entry c)]
      [(and (eq? does (escape-choice fork)) (%forks? (cdr entry))) (%fork-from! entry c #f)]
      [else (void)])))

(commands:define-command (escape)
  "Quits, as ESC does elsewhere; pressed again in an empty prompt, does what chat:double-escape says."
  (let ([again? (eq? (commands:last-command) escape)] [c (chat/conversation:current)])
    (keys:keyboard-quit)
    (when (and again? c (string=? (chat/conversation:prompt-text (chat/conversation:buffer c)) ""))
      (%escaped-twice! (chat/source:entry-of c) c))))

(define (%recall! who step)
  (let* ([c (chat/conversation:current-conversation who)] [entry (chat/source:entry-of c)] [b (chat/conversation:buffer-of entry c)]
         [history ((chat/source:prompt-history (cdr entry)))]
         [place (if (memq (commands:last-command) (list previous-prompt next-prompt))
                    (hashtable-ref %history-place b #f)
                    #f)]
         [index (fx+ (if place (car place) -1) step)]
         [typed (if place (cdr place) (chat/conversation:prompt-text b))])
    (cond
      [(fx< index -1) (error who "no later prompt")]
      [(fx>= index (length history)) (error who "no earlier prompt")]
      [else
       (hashtable-set! %history-place b (cons index typed))
       (chat/conversation:set-prompt-text! b (if (fx= index -1) typed (list-ref history index)))
       (views:set-point! (views:current) (chat/conversation:buffer-prompt-end b))])))

(commands:define-command (previous-prompt)
  "Puts an earlier prompt from the prompt history in the prompt."
  (%recall! 'chat:previous-prompt 1))

(commands:define-command (next-prompt)
  "Puts a later prompt from the prompt history in the prompt, and at the end what was typed."
  (%recall! 'chat:next-prompt -1))

(define (%block-kind-names)
  (map (lambda (e) (buffers:kind-name (buffers:constructor-kind (car e)))) (tables:entries chat/drawing:block-kinds)))

(define (%item-node-of b node)
  (let ([doc (buffers:document b)])
    (let loop ([n node])
      (let ([parent (document:enclosing doc (document:node-start n))])
        (cond
          [(not parent) #f]
          [(eq? (document:node-kind parent) 'chat/drawing:item) n]
          [else (loop parent)])))))

(define (%fold-place b block)
  (let ([item (%item-node-of b block)])
    (cond
      [(not item)
       (cons (chat/conversation:parts-key (chat/drawing:attribute (chat/conversation:enclosing-of b (document:node-start block) '(chat/drawing:source-parts)) 'placement))
             (chat/drawing:attribute block 'key))]
      [(eq? item block) (cons (chat/drawing:attribute block 'key) 0)]
      [else (cons (chat/drawing:attribute item 'key) (chat/drawing:attribute block 'key))])))

(define (%group-block? block) (eq? (document:node-kind block) 'chat/drawing:group))

(define (%set-block-fold! entry c b block open?)
  (for-each (lambda (place) (chat/conversation:set-fold! entry c (car place) (cdr place) open?))
    (cond
      [(%group-block? block)
       (map (lambda (m) (cons (car m) (chat/conversation:group-part-key (cdr m)))) (chat/drawing:attribute block 'members))]
      [(eq? (document:node-kind block) 'chat/drawing:subagents) (list (cons '%subagents 'block))]
      [else (list (%fold-place b block))])))

;; A block of subagents nobody has folded or unfolded shows its rows where
;; its view has the room, which its page alone knows.
(define (%unfolded? block v)
  (let ([client (web:current-client)])
    (if (and client (eq? (document:node-kind block) 'chat/drawing:subagents) (not (chat/drawing:attribute block 'chosen)))
        (member '("shown" . #t)
          (web:await client 'chat:toggle-block
            (lambda (q) (web:call-page! client "tunaSubagentsShown" (list (cons "q" q) (cons "view" (views:id v)))))))
        (chat/drawing:attribute block 'open))))

(commands:define-command (toggle-block)
  "Folds or unfolds the block at point, or the one whose header was clicked."
  (let*-values ([(c) (chat/conversation:current-shown 'chat:toggle-block)] [(entry) (chat/source:entry-of c)] [(v position) (chat/conversation:place)]
                [(b) (views:buffer v)])
    (let ([block (chat/conversation:enclosing-of b position (%block-kind-names))])
      (unless block
        (error 'chat:toggle-block "no block is at point"))
      (let ([group (chat/conversation:enclosing-of b (document:node-start block) '(chat/drawing:group))]
            [open? (not (%unfolded? block v))])
        ;; The chat may be closed while the page answers.
        (when (and (buffers:live? b) (chat/conversation:shown-in b))
          ;; A group open only for a block in it would else close as that
          ;; block folds.
          (when group (%set-block-fold! entry c b group #t))
          (%set-block-fold! entry c b block open?)
          (chat/conversation:rewrite! entry c b))))))

(define (%children-of-part b . part)
  (let ([node (apply chat/conversation:part b part)])
    (if node (chat/conversation:children node) '())))

(define (%blocks b)
  (let ([kinds (%block-kind-names)])
    (let walk ([nodes (append (%children-of-part b 'chat/drawing:transcript)
                              (%children-of-part b 'chat/drawing:source-parts '(placement . above))
                              (%children-of-part b 'chat/drawing:source-parts '(placement . below))
                              (%children-of-part b 'chat/drawing:subagent-list))])
      (apply append
        (map (lambda (n)
               (append (if (memq (document:node-kind n) kinds) (list n) '())
                       (if (document:atom? n) '() (walk (chat/conversation:children n)))))
             nodes)))))

(commands:define-command (toggle-all-blocks)
  "Folds every block when any is unfolded, else unfolds every one."
  (let* ([c (chat/conversation:current-shown 'chat:toggle-all-blocks)] [entry (chat/source:entry-of c)] [b (chat/conversation:buffer-of entry c)]
         ;; The block of subagents is open unless folded by hand, so it
         ;; says nothing of the conversation beside it.
         [told (remp (lambda (n) (eq? (document:node-kind n) 'chat/drawing:subagents)) (%blocks b))]
         [open? (not (exists (lambda (n) (chat/drawing:attribute n 'open)) (if (null? told) (%blocks b) told)))]
         [groups (filter %group-block? (%blocks b))])
    (define (set-folds! blocks open?)
      (for-each (lambda (block) (%set-block-fold! entry c b block open?)) blocks)
      (chat/conversation:rewrite! entry c b))
    ;; A folded group's calls are not in the buffer to be found.
    (unless (null? groups) (set-folds! groups #t))
    (set-folds! (%blocks b) open?)))

(commands:define-command (%press [event (keys:command-event)])
  "Selects the view pressed in and leaves point, as a press on what acts does."
  (let ([v (views:posn-view (keys:event-start event))])
    (when (and v (views:buffer v) (not (layout:locked? (layout:view-node v))))
      (layout:select! v))))

(commands:define-command (open-subagent)
  "Opens the subagent whose row or call is at point or was clicked; a row that shows what is known of its subagent closes."
  (let*-values ([(c) (chat/conversation:current-shown 'chat:open-subagent)] [(v position) (chat/conversation:place)])
    (let* ([b (views:buffer v)]
           [row (chat/conversation:enclosing-of b position '(chat/drawing:subagent))]
           [call (and (not row) (chat/conversation:enclosing-of b position '(chat/drawing:tool-call)))]
           [started (and call (chat/drawing:attribute call 'subagent))])
      (cond
        [row (chat/conversation:open-row! c (chat/drawing:attribute row 'key))]
        [started (chat/conversation:open-started! c started)]
        [else (error 'chat:open-subagent "no subagent's row is at point")]))))

(commands:define-command (show-all-subagents)
  "Shows the rest of the subagents."
  (chat/conversation:show-all-subagents! (chat/conversation:current-conversation 'chat:show-all-subagents)))

(commands:define-command (retry)
  "Does what the chat offers when its agent cannot go on, such as starting it again."
  (chat/conversation:settle! 'chat:retry))

(commands:define-command (toggle-thinking)
  "Shows the agents' finished thinking in every chat, or folds it."
  (options:set! chat/drawing:thinking-shown? (not (chat/drawing:thinking-shown?)))
  (ask:message (if (chat/drawing:thinking-shown?) "Finished thinking is shown" "Finished thinking is folded")))

(define (%path-line-at b position)
  (let* ([doc (buffers:document b)] [line (document:line doc position)]
         [start (document:line-start doc line)]
         [end (let loop ([p position]) (if (or (fx>= p (document:length doc)) (eqv? (document:token doc p) #\newline)) p (loop (fx+ p 1))))]
         [text (document:text doc start end)] [at (string-length (document:text doc start position))])
    (let* ([word-start (let loop ([i at]) (if (and (fx> i 0) (not (char-whitespace? (string-ref text (fx- i 1))))) (loop (fx- i 1)) i))]
           [word-end (let loop ([i at]) (if (and (fx< i (string-length text)) (not (char-whitespace? (string-ref text i)))) (loop (fx+ i 1)) i))]
           [word (%strip-punctuation (substring text word-start word-end))]
           [colon (let loop ([i 0]) (cond [(fx= i (string-length word)) #f] [(char=? (string-ref word i) #\:) i] [else (loop (fx+ i 1))]))])
      (and colon (fx> colon 0)
           (let ([n (let loop ([i (fx+ colon 1)])
                      (if (and (fx< i (string-length word)) (char-numeric? (string-ref word i))) (loop (fx+ i 1)) i))])
             (and (fx> n (fx+ colon 1))
                  (cons (substring word 0 colon) (string->number (substring word (fx+ colon 1) n)))))))))

(define (%strip-punctuation word)
  (let loop ([s word])
    (cond
      [(and (fx> (string-length s) 0) (memv (string-ref s 0) '(#\( #\[ #\` #\" #\')))
       (loop (substring s 1 (string-length s)))]
      [(and (fx> (string-length s) 0) (memv (string-ref s (fx- (string-length s) 1)) '(#\) #\] #\` #\" #\' #\. #\, #\;)))
       (loop (substring s 0 (fx- (string-length s) 1)))]
      [else s])))

(define (%visit! entry c path line same-view?)
  (let ([b (files:visit (absolute-path (chat/conversation:folder entry c) path))])
    (if same-view?
        (begin
          (layout:switch-to-buffer b)
          (let ([v (layout:selected-view)])
            (views:set-point! v (editing:line-position b line))
            (jump-history:after-jump v)))
        (layout:call-with-overriding-action layout:display-in-other-view
          (lambda () (jump-history:jump-to b (editing:line-position b line)))))))

(define (%picture-address b position)
  (let ([node (document:token (buffers:document b) position)])
    (and (document:node? node) (eq? (document:node-kind node) 'rich-text:image) (chat/drawing:attribute node 'src))))

(commands:define-command (visit [same-view? (and (commands:prefix-argument) #t)])
  "Opens the file of the tool call at point at its line, or the path:line at point, in another view, the chat kept; with C-u, in the chat's view. A picture opens in a tab of the browser."
  (let*-values ([(c) (chat/conversation:current-shown 'chat:visit)] [(entry) (chat/source:entry-of c)] [(v position) (chat/conversation:place)]
                [(b) (views:buffer v)])
    (let ([location (chat/source:transcript-location (cdr entry))] [block (chat/conversation:enclosing-of b position (%block-kind-names))])
      (cond
        [(%picture-address b position) => (lambda (address) (browse-url:open-published address (web:current-client)))]
        [(and location block
              (let ([item (chat/conversation:item-at entry c b position)])
                (and item (location c item (chat/drawing:attribute block 'key)))))
         => (lambda (place) (%visit! entry c (car place) (cdr place) same-view?))]
        [(%path-line-at b position) => (lambda (p) (%visit! entry c (car p) (cdr p) same-view?))]
        [else (error 'chat:visit "no file is at point")]))))

(define (describe-message transcript view)
  (unless (and (views:view? view) (views:buffer view))
    (assertion-violation 'chat:describe-message "not a view showing a buffer" view))
  (unless (and (document:node? transcript) (eq? (document:node-kind transcript) 'chat/drawing:transcript))
    (assertion-violation 'chat:describe-message "not a chat's conversation" transcript))
  (let* ([p (views:point view)] [starts (chat/conversation:message-starts (views:buffer view) transcript)]
         [k (length (filter (lambda (s) (fx<= s p)) starts))])
    (and (fx> k 0) (format "message ~a of ~a" k (length starts)))))

(define (%describe-nothing node view) #f)

(commands:define-command (next-message)
  "Moves point to your next message, and that message to the top of the view."
  (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)]
         [next (find (lambda (s) (fx> s p)) (chat/conversation:message-starts b (chat/conversation:part b 'chat/drawing:transcript)))])
    (unless next (error 'chat:next-message "no later message"))
    (views:set-point! v (fx+ next 1))
    (views:place! v (views:point v) (views:edge start))))

(commands:define-command (previous-message)
  "Moves point to your previous message, and that message to the top of the view."
  (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)]
         [here (chat/conversation:enclosing-of b p '(chat/drawing:user-message))]
         [before (filter (lambda (s) (fx< s (if here (document:node-start here) p))) (chat/conversation:message-starts b (chat/conversation:part b 'chat/drawing:transcript)))])
    (when (null? before) (error 'chat:previous-message "no earlier message"))
    (views:set-point! v (fx+ (car (last-pair before)) 1))
    (views:place! v (views:point v) (views:edge start))))

(define (%here who)
  (let ([c (chat/conversation:current-conversation who)]) (values (chat/source:entry-of c) c)))

(define (%check-can who entry c clause what)
  (unless clause
    (error who (string-append (chat/source:title entry c) " cannot " what))))

(define (%busy? entry c) (or (chat/conversation:working? entry c) (chat/conversation:subagents-busy? entry c)))

(define (%may-let-go? entry c what)
  (or (not (%busy? entry c))
      (ask:y-or-n? (string-append (chat/source:title entry c) " is working; stop it and " what "? "))))

(define (%fork! who entry c place)
  (chat/branches:check-free who entry c)
  (cond
    [(chat/source:session-fork! (cdr entry))
     => (lambda (fork!)
          (let-values ([(new content) (fork! c place)])
            (chat/conversation:set-prompt! new content)
            (chat/conversation:show! new)
            new))]
    [(%may-let-go? entry c "fork")
     (let-values ([(new content) ((chat/source:session-fork-here! (cdr entry)) c place)])
       (chat/conversation:leave-place! entry c)
       (chat/conversation:go-on-in! c new)
       (chat/conversation:put-back! new content)
       (when (eq? (chat/conversation:current) new)
         (views:set-point! (views:current) (chat/conversation:prompt-end new)))
       new)]
    [else #f]))

(commands:define-command (fork-at-row)
  "Goes on in a copy of the conversation from the row at point of its tree."
  (let-values ([(entry c node) (chat/tree:chosen-node 'chat:fork-at-row)] [(tree) (views:buffer (views:current))])
    (%check-can 'chat:fork-at-row entry c (%forks? (cdr entry)) "fork")
    (unless (chat/moves:move-of c) (chat/looking:end-passing! c))
    (let ([new (%fork! 'chat:fork-at-row entry c node)])
      (when new (chat/tree:leave-for-prompt! tree new)))))

(commands:define-command (fork)
  "Goes on in a copy of the conversation before your message at or before point."
  (let*-values ([(entry c) (%here 'chat:fork)] [(v position) (chat/conversation:place)])
    (%check-can 'chat:fork entry c (%forks? (cdr entry)) "fork")
    (let ([message (chat/conversation:own-message-at entry c position)])
      (unless message
        (error 'chat:fork "no message of yours is at point"))
      (%fork! 'chat:fork entry c message))))

(define (%fork-from! entry c input)
  (%check-can 'chat:fork-from entry c (%forks? (cdr entry)) "fork")
  (%fork! 'chat:fork-from entry c
    (chat/picker:read-own-message 'chat:fork-from entry c (views:point (views:current)) input)))

(commands:define-command (fork-from)
  "Goes on in a copy of the conversation before a message of yours that is chosen, as chat:fork does before the one at point."
  (let-values ([(entry c) (%here 'chat:fork-from)])
    (%fork-from! entry c #f)))

;;; Sessions

(define (%new-session! entry c)
  (chat/branches:check-free 'chat:new-session entry c)
  (when (%may-let-go? entry c "start a new session")
    (chat/conversation:leave-place! entry c)
    (let ([new! (chat/source:session-new! (cdr entry))])
      (chat/conversation:go-on-in! c
        (if new! (new! c) ((chat/source:session-start (cdr entry)) (chat/conversation:folder entry c)))))))

(commands:define-command (new-session)
  "Goes on in a new session in this chat, the prompt kept; asks first while the agent works."
  (let-values ([(entry c) (%here 'chat:new-session)])
    (%new-session! entry c)))

(define (%name! entry c name)
  (let ([set-name! (chat/source:session-set-name! (cdr entry))])
    (%check-can 'chat:rename-session entry c set-name! "name a session")
    (set-name! c name)))

(define (%name-of entry c)
  (let ([name (chat/source:session-name (cdr entry))]) (and name (name c))))

(define (%read-name)
  (let-values ([(entry c) (%here 'chat:rename-session)])
    (%check-can 'chat:rename-session entry c (chat/source:session-set-name! (cdr entry)) "name a session")
    (ask:line "Session name: " (%name-of entry c))))

(commands:define-command (rename-session [name (%read-name)])
  "Names the session."
  (let-values ([(entry c) (%here 'chat:rename-session)])
    (%name! entry c name)))

(define (%clone! entry c)
  (let ([clone! (chat/source:session-clone! (cdr entry))])
    (%check-can 'chat:clone entry c clone! "clone a session")
    (chat/branches:check-free 'chat:clone entry c)
    (when (%may-let-go? entry c "clone the session")
      (chat/conversation:leave-place! entry c)
      (chat/conversation:go-on-in! c (clone! c)))))

(commands:define-command (clone)
  "Goes on in a copy of the session in this chat; the one before stays as it is."
  (let-values ([(entry c) (%here 'chat:clone)])
    (%clone! entry c)))

(define (%compact! entry c instructions)
  (let ([compact! (chat/source:session-compact! (cdr entry))])
    (%check-can 'chat:compact entry c compact! "compact a session")
    (chat/branches:check-free 'chat:compact entry c)
    (when (chat/looking:look-of c)
      (error 'chat:compact (string-append (chat/source:title entry c) " compacts the branch it is on, which this is not; go on from here first, or back")))
    (compact! c (and (not (string=? instructions "")) instructions))))

(define (%read-instructions)
  (let-values ([(entry c) (%here 'chat:compact)])
    (%check-can 'chat:compact entry c (chat/source:session-compact! (cdr entry)) "compact a session")
    (ask:line "Compaction instructions (empty for none): ")))

(commands:define-command (compact [instructions (%read-instructions)])
  "Summarises the conversation, with INSTRUCTIONS for the summary."
  (let-values ([(entry c) (%here 'chat:compact)])
    (%compact! entry c instructions)))

(define (%sessions-source)
  (let ([c (chat/conversation:current)])
    (if c
        (let ([entry (chat/source:entry-of c)])
          (%check-can 'chat:resume entry c (chat/source:saved-sessions-in-folder (cdr entry)) "resume a session")
          (values entry c (chat/conversation:folder entry c)))
        (let ([entries (filter (lambda (entry) (chat/source:saved-sessions-in-folder (cdr entry))) (chat/source:source-entries))])
          (when (null? entries)
            (error 'chat:resume "no agent keeps sessions"))
          (values
            (if (null? (cdr entries))
                (car entries)
                (ask:choice "Agent: " (map (lambda (entry) (cons (chat/source:title entry #f) entry)) entries)))
            #f
            (chat/conversation:folder-for (chat/conversation:current-buffer)))))))

;; Two of an agent's programs on one session would each write their own
;; branch, so a session that has a chat is shown there. An agent says
;; beside? of a session its conversation c cannot go on in, which then
;; takes a conversation of its own.
(define (%resume! entry c folder saved)
  (when c (chat/branches:check-free 'chat:resume entry c))
  (let* ([s (cdr entry)] [resume! (chat/source:saved-sessions-resume! s)]
         [beside? (chat/source:saved-sessions-beside? s)] [value (chat/source:saved-session-value saved)]
         [open (find (lambda (o) (equal? (chat/source:id entry o) (chat/source:saved-session-id saved))) ((chat/source:session-conversations s)))])
    (cond
      [open (chat/conversation:show! open)]
      [(or (not c) (and beside? (beside? c value))) (chat/conversation:show! (resume! #f folder value))]
      [(%may-let-go? entry c "resume another session")
       (chat/conversation:leave-place! entry c)
       (chat/conversation:go-on-in! c (resume! c folder value))])))

(commands:define-command (resume)
  "Goes on in a saved session of the chat's folder; outside a chat, starts a chat on it."
  (let-values ([(entry c folder) (%sessions-source)])
    (when c (chat/branches:check-free 'chat:resume entry c))
    (%resume! entry c folder (chat/picker:read-session 'chat:resume entry c folder #f))))

;;; Settings and the agent's commands

(define (%setting who entry c id)
  (or (chat/source:setting-of entry c id)
      (error who (format "~a offers no ~a" (chat/source:title entry c) id))))

(commands:define-command (select-model)
  "Reads the model that answers in this chat."
  (let-values ([(entry c) (%here 'chat:select-model)])
    (chat/picker:choose-setting! 'chat:select-model entry c (%setting 'chat:select-model entry c 'model) #f)))

(commands:define-command (select-setting)
  "Reads one of the settings of this chat's agent, and then its choice."
  (let-values ([(entry c) (%here 'chat:select-setting)])
    (chat/picker:choose-setting! 'chat:select-setting entry c (chat/picker:read-setting 'chat:select-setting entry c) #f)))

(commands:define-command (cycle-mode)
  "Sets the agent's next mode, after the last the first."
  (let-values ([(entry c) (%here 'chat:cycle-mode)])
    (chat/picker:step-setting! 'chat:cycle-mode entry c (%setting 'chat:cycle-mode entry c 'mode))))

(define (%check-no-edit entry c)
  (chat/branches:check-free 'chat:run-command entry c)
  (let ([l (chat/looking:look-of c)])
    (when (and l (chat/looking:look-edit l)) (error 'chat:run-command "send the message you edit, or go back first"))))

(commands:define-command (run-command)
  "Reads one of the agent's own commands and its arguments, and sends it to the agent."
  (let*-values ([(entry c) (%here 'chat:run-command)] [(command) (begin (%check-no-edit entry c) (chat/picker:read-agent-command 'chat:run-command entry c))])
    (let* ([name (string-append "/" (chat/source:slash-command-name command))]
           [arguments (ask:line (string-append "Arguments for " name " (empty for none): "))])
      (%check-no-edit entry c)
      (chat/conversation:leave-ended! c)
      (%go-to-end! (chat/conversation:buffer c))
      (let ([text (if (string=? arguments "") name (string-append name " " arguments))])
        (if (chat/looking:look-of c)
            (chat/branches:send-from-place! 'chat:run-command entry c text void)
            (%give! entry c text (lambda () ((chat/source:prompt-send! (cdr entry)) c text))))))))

(commands:define-command (menu)
  "Shows the chat's menu."
  (chat/conversation:current-conversation 'chat:menu)
  (transient:show! chat/menu:menu))

(commands:define-command (copy-message)
  "Copies the message at point, as Markdown, to the kill ring."
  (let*-values ([(c) (chat/conversation:current-shown 'chat:copy-message)] [(entry) (chat/source:entry-of c)] [(v position) (chat/conversation:place)])
    (let ([item-text (chat/source:transcript-text (cdr entry))])
      (unless item-text (error 'chat:copy-message "nothing to copy"))
      (let* ([item (chat/conversation:item-at entry c (views:buffer v) position)] [text (and item (item-text item))])
        (unless (string? text) (error 'chat:copy-message "no message is at point"))
        (kill-ring:push! (list text))))))

(define (%last-drawn-reply entry c item-text)
  (let loop ([items (reverse (chat/looking:items entry c))])
    (cond
      [(null? items) #f]
      [(let ([d (chat/conversation:cached-item-datum entry c (car items))]) (and (pair? d) (eq? (car d) 'chat/drawing:reply)))
       (item-text (car items))]
      [else (loop (cdr items))])))

(commands:define-command (copy-last-reply)
  "Copies the agent's last reply to the kill ring."
  (let* ([c (chat/conversation:current-shown 'chat:copy-last-reply)] [entry (chat/source:entry-of c)]
         [last-reply (chat/source:transcript-last-reply (cdr entry))] [item-text (chat/source:transcript-text (cdr entry))]
         [text (cond
                 [(and last-reply (not (chat/looking:look-of c)) (not (chat/conversation:watched? c))) (last-reply c)]
                 [item-text (%last-drawn-reply entry c item-text)]
                 [else (error 'chat:copy-last-reply "nothing to copy")])])
    (unless text (error 'chat:copy-last-reply (string-append (chat/source:title entry c) " has not replied yet")))
    (kill-ring:push! (list text))))

(define (show-status view)
  (let* ([b (views:buffer view)] [c (and b (chat/conversation:conversation-of b))])
    (and c
         (let* ([entry (chat/source:entry-of c)] [s (cdr entry)] [status (chat/source:status-fields s)])
           (let ([queued (length (chat/conversation:queued-texts entry c))])
             (joined (filter values
                        (append (cond
                                  [status (status c)]
                                  [(chat/conversation:subagents-busy? entry c) (list (agents:status-text (chat/conversation:agent-of c)))]
                                  [else (list (symbol->string ((chat/source:session-state s) c)))])
                                (list (and (fx> queued 0) (string-append (number->string queued) " queued")))))
                      " · "))))))

(commands:define-command (status-menu [event (keys:command-event)])
  "Selects the view whose status segment was clicked and shows its chat's menu."
  (unless (keys:event? event)
    (assertion-violation 'chat:status-menu "not an event" event))
  (let* ([node (views:posn-node (keys:event-end event))] [v (and node (layout:part-view node))]
         [b (and v (views:buffer v))])
    ;; This binding shadows layout's left click, which selects the clicked
    ;; window, so it selects the window too, as a click elsewhere on the
    ;; line does.
    (when (and v (not (layout:locked? (layout:view-node v))))
      (layout:select! v))
    (when (and b (chat/conversation:conversation-of b))
      (views:call-with-view v (lambda () (commands:run menu))))))

(ui:define-segment status (show show-status) (keymap status-keymap))

(define (%confirm-kill b)
  (let ([c (chat/conversation:conversation-of b)])
    (or (not c) (chat/conversation:closing-unasked? c)
        ;; Closing a subagent's chat ends nothing.
        (chat/conversation:subagent? c)
        (let ([entry (chat/source:entry-of c)])
          (or (not (%busy? entry c))
              (ask:y-or-n? (string-append (chat/source:title entry c) (if (chat/conversation:working? entry c) " is working" "'s subagents are at work")
                                          "; stop it and kill the chat? ")))))))

(commands:define-command (stop)
  "Stops the agent and kills the chat, asking first while the agent works."
  (let-values ([(entry c) (%here 'chat:stop)])
    (when (%may-let-go? entry c "end the chat")
      (when (chat/conversation:subagent? c) (chat/conversation:cancel! c))
      (chat/conversation:end! c))))

(define (%option-changed option value)
  (when (memq option (list chat/drawing:thinking-shown? chat/drawing:group-calls?))
    (for-each (lambda (p) (chat/conversation:mark-dirty! (cdr p))) (chat/source:live-entries))))

(define (%forks? s) (or (chat/source:session-fork! s) (chat/source:session-fork-here! s)))

(define %needs
  (list
    (cons take-queue chat/source:prompt-take-queue!)
    (cons retry chat/source:status-trouble)
    (cons fork %forks?)
    (cons fork-from (lambda (s) (and (chat/source:transcript-text s) (%forks? s))))
    (cons chat/branches:edit chat/source:tree-nodes)
    (cons chat/branches:earlier-version chat/source:tree-nodes)
    (cons chat/branches:later-version chat/source:tree-nodes)
    (cons chat/branches:go-on chat/source:tree-nodes)
    (cons chat/branches:back chat/source:tree-nodes)
    (cons chat/branches:label chat/source:tree-nodes)
    (cons chat/tree:show chat/source:tree-nodes)
    (cons clone chat/source:session-clone!)
    (cons rename-session chat/source:session-set-name!)
    (cons compact chat/source:session-compact!)
    (cons select-model chat/source:settings-entries)
    (cons select-setting chat/source:settings-entries)
    (cons cycle-mode chat/source:settings-entries)
    (cons run-command chat/source:prompt-commands)
    (cons chat/questions:answer chat/source:questions-waiting)
    (cons chat/questions:answer-by-key chat/source:questions-waiting)
    (cons chat/questions:cancel-question chat/source:questions-waiting)
    (cons chat/questions:go-to-answer chat/source:questions-waiting)
    (cons chat/questions:indent-or-go-to-answer chat/source:questions-waiting)))

(define (%mark-commands! name)
  (call-as-owner %self
    (lambda ()
      (for-each
        (lambda (need)
          (tables:set! commands:command-modes (car need)
            (map (lambda (entry) (chat/source:session-mode (cdr entry)))
                 (filter (lambda (entry) ((cdr need) (cdr entry))) (chat/source:source-entries)))))
        %needs))))

(define (%has test) (lambda (entry c) (test (cdr entry))))

(define (%slash! name description run needs)
  (tables:set! chat/slash:names name
    (chat/slash:entry description
      (lambda (c argument) (run (chat/source:entry-of c) c argument))
      (lambda (entry) (and (needs (cdr entry)) #t)))))

(define (%always s) #t)

(keys:bind! status-keymap "<mouse-1>" status-menu)

(tables:set! status-line:segments status (status-line:right 30))

(tables:set! status-line:segments chat/tree:view-segment (status-line:right 30))

(keys:bind! chat/drawing:prompt-keymap "RET" send)
(keys:bind! chat/drawing:prompt-keymap "C-c C-c" send)
(keys:bind! chat/drawing:prompt-keymap "M-RET" follow-up)
(keys:bind! chat/drawing:prompt-keymap "C-RET" send-now)
(keys:bind! chat/drawing:prompt-keymap "S-RET" editing:newline)
(keys:bind! chat/drawing:prompt-keymap "M-p" previous-prompt)
(keys:bind! chat/drawing:prompt-keymap "M-n" next-prompt)
(keys:bind! chat/drawing:prompt-keymap "M-<up>" take-queue)
(keys:bind! chat/drawing:prompt-keymap "ESC" escape)
(keys:bind! chat/drawing:transcript-keymap "TAB" toggle-block)
(keys:bind! chat/drawing:transcript-keymap "RET" visit)
(keys:bind! chat/drawing:transcript-keymap "n" next-message)
(keys:bind! chat/drawing:transcript-keymap "p" previous-message)
(keys:bind! chat/drawing:transcript-keymap "f" fork)
(keys:bind! chat/drawing:transcript-keymap "w" copy-message)
(keys:bind! chat/drawing:transcript-keymap "c" rich-text:copy-block)
(keys:bind! chat/drawing:transcript-keymap "e" chat/branches:edit)
(keys:bind! chat/drawing:transcript-keymap "[" chat/branches:earlier-version)
(keys:bind! chat/drawing:transcript-keymap "]" chat/branches:later-version)
(keys:bind! chat/drawing:transcript-keymap "g" chat/branches:go-on)
(for-each
  (lambda (keymap command)
    (keys:bind! keymap "<mouse-1>" command)
    (keys:bind! keymap "<double-mouse-1>" command)
    (keys:bind! keymap "<down-mouse-1>" keys:ignore)
    (keys:bind! keymap "<double-down-mouse-1>" keys:ignore)
    (keys:bind! keymap "<drag-mouse-1>" keys:ignore))
  (list chat/drawing:earlier-keymap chat/drawing:later-keymap) (list chat/branches:earlier-version chat/branches:later-version))
(keys:bind! chat/drawing:subagent-call-keymap "RET" open-subagent)
(keys:bind! chat/conversation:watch-keymap "C-c C-o" toggle-all-blocks)
(keys:bind! chat/drawing:subagent-list-keymap "TAB" toggle-block)
(keys:bind! chat/drawing:subagent-keymap "RET" open-subagent)
(keys:bind! chat/drawing:more-subagents-keymap "RET" show-all-subagents)
;; A press moves point to where it lands, which would take the cursor out
;; of the prompt; a drag from what acts still selects.
(for-each
  (lambda (keymap command)
    (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
    (for-each (lambda (key) (keys:bind! keymap key %press)) '("<down-mouse-1>" "<double-down-mouse-1>")))
  (list chat/drawing:fold-header-keymap chat/drawing:subagent-call-keymap chat/drawing:subagent-keymap chat/drawing:more-subagents-keymap)
  (list toggle-block open-subagent open-subagent show-all-subagents))
(for-each (lambda (key) (keys:bind! chat/drawing:empty-header-keymap key keys:ignore)) '("<mouse-1>" "<double-mouse-1>"))
(for-each (lambda (key) (keys:bind! chat/drawing:empty-header-keymap key %press)) '("<down-mouse-1>" "<double-down-mouse-1>"))
(keys:bind! chat/drawing:pictures-keymap "<mouse-1>" visit)
(keys:bind! chat/drawing:pictures-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! chat/drawing:pictures-keymap "<drag-mouse-1>" keys:ignore)
(keys:bind! chat/drawing:question-keymap "RET" chat/questions:answer)
(keys:bind! chat/drawing:question-keymap "TAB" chat/questions:go-to-answer)
(keys:bind! chat/drawing:question-keymap "S-RET" editing:newline)
(keys:bind! chat/drawing:question-keymap "<printing-char>" chat/questions:answer-by-key)
(keys:bind! chat/drawing:question-keymap "SPC" chat/questions:answer-by-key)
(keys:bind! chat/drawing:field-keymap "TAB" chat/questions:indent-or-go-to-answer)
(keys:bind! chat/drawing:field-keymap "<printing-char>" editing:self-insert)
(keys:bind! chat/drawing:field-keymap "SPC" editing:self-insert)
(keys:bind! chat/drawing:question-keymap "C-c C-k" chat/questions:cancel-question)
(keys:bind! chat/drawing:answers-keymap "<printing-char>" chat/questions:answer-by-key)
(keys:bind! chat/drawing:option-keymap "<mouse-1>" chat/questions:answer)
(keys:bind! chat/drawing:option-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! chat/drawing:option-keymap "<drag-mouse-1>" keys:ignore)
(keys:bind! chat/drawing:prompt-keymap "TAB" completion:complete-at-point)
(keys:bind! chat/picker:session-keymap "C-c C-s" chat/picker:toggle-order)
(keys:bind! chat/picker:session-keymap "C-c C-n" chat/picker:toggle-named)
(keys:bind! keymap "M->" chat/scrolled:latest)
(keys:bind! chat/conversation:watch-keymap "M->" chat/scrolled:latest)
(keys:bind! keymap "C-c C-q" chat/scrolled:go-to-question)
(keys:bind! keymap "C-c C-k" cancel)
(keys:bind! keymap "C-c C-n" new-session)
(keys:bind! keymap "C-c C-r" resume)
(keys:bind! keymap "C-c C-m" select-model)
(keys:bind! keymap "C-c C-a" cycle-mode)
(keys:bind! keymap "C-c C-s" select-setting)
(keys:bind! keymap "C-c C-p" menu)
(keys:bind! keymap "C-c C-o" toggle-all-blocks)
(keys:bind! keymap "C-c C-x" retry)
(keys:bind! keymap "C-c C-t" chat/tree:show)
(keys:bind! keymap "C-c C-b" chat/branches:back)
(keys:bind! keymap "C-c C-l" chat/branches:label)
(keys:bind! chat/drawing:source-parts-keymap "TAB" toggle-block)

;; Each letter is also on C-c, where chat/tree:type-to-search? leaves it.
(for-each
  (lambda (binding)
    (keys:bind! chat/tree:keymap (car binding) (cdr binding))
    (keys:bind! chat/tree:keymap (string-append "C-c " (car binding)) (cdr binding)))
  (list (cons "d" chat/tree:default-view) (cons "t" chat/tree:without-tools) (cons "u" chat/tree:yours) (cons "l" chat/tree:labelled)
        (cons "a" chat/tree:everything) (cons "o" chat/tree:next-view) (cons "O" chat/tree:previous-view) (cons "T" chat/tree:next-times)
        (cons "F" chat/tree:toggle-follow) (cons "L" chat/tree:label) (cons "w" chat/tree:copy) (cons "f" fork-at-row)
        (cons "g" chat/tree:refresh) (cons "q" chat/tree:quit)))
(keys:bind! chat/tree:keymap "RET" chat/tree:go)
(keys:bind! chat/tree:keymap "/" chat/tree:search)
(keys:bind! chat/tree:keymap "C-g" chat/tree:show-all)
(keys:bind! chat/tree:keymap "ESC" chat/tree:show-all)
(keys:bind! chat/tree:keymap "C-<left>" chat/tree:fold)
(keys:bind! chat/tree:keymap "M-<left>" chat/tree:fold)
(keys:bind! chat/tree:keymap "C-<right>" chat/tree:unfold)
(keys:bind! chat/tree:keymap "M-<right>" chat/tree:unfold)
(keys:bind! chat/tree:typing-keymap "<printing-char>" chat/tree:search-typed)
(keys:bind! chat/tree:row-keymap "<mouse-1>" chat/tree:select-clicked)
(keys:bind! chat/tree:row-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! chat/tree:row-keymap "<drag-mouse-1>" keys:ignore)

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list send follow-up send-now remove-picture cancel previous-prompt next-prompt toggle-thinking stop
        new-session menu show-all-subagents chat/branches:step-summary escape))

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode chat/conversation:watch-mode)))
  (list toggle-block toggle-all-blocks open-subagent visit next-message previous-message copy-message copy-last-reply
        chat/scrolled:latest chat/scrolled:go-to-message))

(tables:set! commands:command-modes chat/scrolled:go-to-question (list mode))

(tables:set! commands:command-modes chat/conversation:back (list chat/conversation:watch-mode))

(for-each (lambda (command) (tables:set! commands:command-modes command (list chat/tree:mode)))
  (list chat/tree:default-view chat/tree:without-tools chat/tree:yours chat/tree:labelled chat/tree:everything chat/tree:next-view chat/tree:previous-view
        chat/tree:next-times chat/tree:toggle-follow chat/tree:label chat/tree:copy chat/tree:refresh chat/tree:quit chat/tree:go chat/tree:search
        chat/tree:search-typed chat/tree:show-all chat/tree:fold chat/tree:unfold chat/tree:select-clicked fork-at-row))

(%mark-commands! #f)

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list resume add-region add-region-to toggle))

(transient:add! chat/menu:menu "Session"
  (transient:command "n" "New" new-session)
  (chat/menu:shown-while (%has chat/source:saved-sessions-in-folder) (transient:command "r" "Resume" resume))
  (chat/menu:shown-while (%has %forks?) (transient:command "f" "Fork" fork-from))
  (chat/menu:shown-while (%has chat/source:session-clone!) (transient:command "C" "Clone" clone))
  (chat/menu:shown-while (%has chat/source:session-set-name!) (transient:command "N" "Name" rename-session))
  (chat/menu:shown-while (%has chat/source:session-compact!) (transient:command "c" "Compact" compact))
  (chat/menu:shown-while chat/conversation:trouble-of (transient:command "R" chat/menu:trouble-label retry))
  (transient:command "Q" "Stop it and close the chat" stop))
(transient:add! chat/menu:menu "Branches"
  (chat/menu:shown-while (%has chat/source:tree-nodes) (transient:command "B" "Tree" chat/tree:show))
  (chat/menu:shown-while (%has chat/source:tree-nodes) (transient:staying-command "W" chat/branches:summary-text chat/branches:step-summary)))
(transient:add-computed-groups! chat/menu:menu chat/menu:source-groups)
(transient:add! chat/menu:menu "More"
  (chat/menu:shown-while (lambda (entry c) (pair? (chat/source:agent-commands entry c)))
    (transient:command "/" (chat/menu:with-count "Command" (lambda (entry c) (length (chat/source:agent-commands entry c)))) run-command))
  (chat/menu:shown-while (lambda (entry c) (pair? (chat/source:settings entry c))) (transient:command "," "Any setting" select-setting)))
(transient:add! chat/menu:menu "Display"
  (transient:staying-command "T" chat/menu:thinking-shown toggle-thinking)
  (transient:staying-command "o" "Fold or unfold every block" toggle-all-blocks)
  (transient:command "y" "Copy the last reply" copy-last-reply))

(%slash! "/new" "Goes on in a new session" (lambda (entry c argument) (%new-session! entry c)) %always)
(%slash! "/name" "Names the session"
  (lambda (entry c argument)
    (if (string=? argument "")
        (ask:message (or (%name-of entry c) "The session has no name"))
        (%name! entry c argument)))
  chat/source:session-set-name!)
(%slash! "/compact" "Summarises the conversation, with instructions for the summary" %compact! chat/source:session-compact!)
(%slash! "/clone" "Goes on in a copy of the session" (lambda (entry c argument) (%clone! entry c)) chat/source:session-clone!)
(%slash! "/tree" "Shows the conversation's tree, to go on from an earlier place" (lambda (entry c argument) (chat/tree:show! entry c)) chat/source:tree-nodes)
(%slash! "/copy" "Copies the last reply" (lambda (entry c argument) (copy-last-reply)) %always)
(%slash! "/fork" "Goes on in a copy of the conversation before one of your messages"
  (lambda (entry c argument) (%fork-from! entry c (and (not (string=? argument "")) argument)))
  %forks?)
(%slash! "/resume" "Goes on in another session"
  (lambda (entry c argument)
    (let ([folder (chat/conversation:folder entry c)])
      (%resume! entry c folder
        (chat/picker:read-session 'chat:resume entry c folder (and (not (string=? argument "")) argument)))))
  chat/source:saved-sessions-in-folder)

(for-each (lambda (m) (tables:set! syntax-highlighting:highlighters m rich-text:highlighter)) (list mode chat/conversation:watch-mode))

(tables:set! views:position-describers chat/drawing:conversation %describe-nothing)
(tables:set! views:position-describers chat/drawing:transcript describe-message)
(tables:set! views:position-describers chat/drawing:prompt views:describe-line)

(hooks:add! chat/source:source-defined %mark-commands!)
(hooks:add! %mode-hook %set-up-buffer)
(hooks:add! buffers:kill-queries %confirm-kill)
(hooks:add! options:changed %option-changed)
(hooks:add! agents:starters %start-choices)

(tables:set! commands:region-commands add-region #t)
(tables:set! commands:region-commands add-region-to #t)
(tables:set! web:scripts 'chat-subagents "chat/subagents.js")

(tables:set! commands:command-modes status-menu '())
