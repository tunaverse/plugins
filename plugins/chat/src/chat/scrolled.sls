#!tuna
(plugin (chat scrolled))
(import (buffers) (document) (views) (layout) (web) (haml) (keys) (commands) (hooks) (ui) (tables)
        (chat source) (chat drawing) (chat conversation) (chat questions) (chat text))

(tables:define-table message-keymap "Clicks on the row that shows your message at the top of a chat.")

(tables:define-table latest-keymap "Clicks on the button that goes to a chat's end.")

(tables:define-table question-keymap "Clicks on the button that goes to a question out of sight.")

;; Pages mirror one view, so one that is scrolled back says where the
;; reader is.
(define (%back view)
  (find %scrolled-back? (map (lambda (c) (views:edges view c)) (web:clients))))

(define (%scrolled-back? edges)
  (and (views:edges-first edges) (not (views:edges-at-end? edges))))

;; What floats would cover text on a page at the end, which cannot be
;; scrolled out from under it.
(define (%floats-on? view client)
  (%scrolled-back? (views:edges view client)))

(define (%end b)
  (if (chat/conversation:conversation-of b)
      (chat/conversation:buffer-prompt-end b)
      (document:length (buffers:document b))))

(define (show-end! view)
  (let ([b (views:buffer view)])
    (unless (and b (chat/conversation:shown-in b))
      (assertion-violation 'chat/scrolled:show-end! "not a view showing a chat" view))
    (views:set-point! view (%end b))
    (views:place! view (%end b) (views:edge end))))

(define (%command-view who)
  (let-values ([(v position) (chat/conversation:place)])
    (unless (and v (views:buffer v) (chat/conversation:shown-in (views:buffer v)))
      (error who "not in a chat"))
    (unless (layout:locked? (layout:view-node v))
      (layout:select! v))
    v))

;; A click on what floats over a chat leaves the cursor in the prompt: the
;; view alone goes.
(define (%clicked-from-prompt? v)
  (and (keys:event? (keys:command-event)) (chat/conversation:point-in-prompt? v)))

(define (%go! v point top edge lines)
  (unless (%clicked-from-prompt? v)
    (views:set-point! v point))
  (views:place! v top edge lines))

(commands:define-command (latest)
  "Goes to the chat's end, point to the end of the prompt and the view with it; a click leaves point that is in the prompt where it is."
  (let* ([v (%command-view 'chat/scrolled:latest)] [b (views:buffer v)])
    (if (%clicked-from-prompt? v)
        (views:place! v (%end b) (views:edge end))
        (show-end! v))))

(define (%questions b)
  (let ([node (chat/conversation:part b 'chat/drawing:questions)])
    (if node (chat/conversation:children node) '())))

(define (%in-sight? node edges)
  (and (fx<= (document:node-start node) (views:edges-last edges))
       (fx> (document:node-end node) (views:edges-first edges))))

(commands:define-command (go-to-question)
  "Goes to a question that waits for your answer, one out of sight first."
  (let* ([v (%command-view 'chat/scrolled:go-to-question)] [questions (%questions (views:buffer v))] [edges (%back v)]
         [node (or (and edges (find (lambda (q) (not (%in-sight? q edges))) questions))
                   (and (pair? questions) (car questions)))])
    (unless node
      (error 'chat/scrolled:go-to-question "no question waits for an answer"))
    (%go! v (chat/questions:first-answer-place node) (document:node-start node) (views:edge start)
      (chat/conversation:lines-under-message (views:buffer v)))))

(define (%message-above b edges)
  (let ([transcript (chat/conversation:part b 'chat/drawing:transcript)] [doc (buffers:document b)]
        [top (views:edges-start edges)])
    (let loop ([starts (chat/conversation:message-starts b transcript)] [last #f])
      (if (and (pair? starts) (fx<= (document:node-start (document:token doc (car starts))) top))
          (loop (cdr starts) (car starts))
          (and last (fx<= (document:node-end (document:token doc last)) top) last)))))

;; The message's own text where its source gives it, since as drawn the
;; lines of one paragraph are one.
(define (%message-text b start)
  (let* ([c (chat/conversation:shown-in b)] [entry (chat/source:entry-of c)]
         [item-text (chat/source:transcript-text (cdr entry))]
         [item (and item-text (chat/conversation:item-at entry c b start))]
         [text (and item (item-text item))])
    (if (string? text)
        text
        (let* ([doc (buffers:document b)] [node (document:token doc start)])
          (buffers:text-between doc (document:node-start node) (document:node-end node))))))

(define (%first-line b start)
  (let loop ([rest (lines (%message-text b start))])
    (cond
      [(null? rest) ""]
      [(string=? (trimmed (car rest)) "") (loop (cdr rest))]
      [else (trimmed (car rest))])))

(commands:define-command (go-to-message)
  "Goes to your message whose turn is in view, the one shown at the top."
  (let* ([v (%command-view 'chat/scrolled:go-to-message)] [edges (%back v)] [start (and edges (%message-above (views:buffer v) edges))])
    (unless start
      (error 'chat/scrolled:go-to-message "your message is in sight"))
    (%go! v (fx+ start 1) (fx+ start 1) (views:edge start) #f)))

;; Each view's message at the top, kept while the view is where it was:
;; finding it reads the whole conversation, and a reply streams below.
(define %above (make-weak-eq-hashtable))

(define-record-type (%found %make-found %found?)
  (sealed #t)
  (fields buffer start first text))

(define (%note-message! view b edges)
  (if (not edges)
      (hashtable-delete! %above view)
      (let ([kept (hashtable-ref %above view #f)])
        (unless (and kept (eq? (%found-buffer kept) b)
                     (fx= (%found-start kept) (views:edges-start edges)) (fx= (%found-first kept) (views:edges-first edges)))
          (let ([start (%message-above b edges)])
            (hashtable-set! %above view
              (%make-found b (views:edges-start edges) (views:edges-first edges) (and start (%first-line b start)))))))))

(define (%draw-message view client)
  (let ([found (and (%floats-on? view client) (hashtable-ref %above view #f))])
    (and found (eq? (%found-buffer found) (views:buffer view)) (%found-text found)
         (haml (:button.chat-message-above ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark message-keymap)])
                 (:span.chat-column (:span (string-append "↑ " (%found-text found)))))))))

(define %left (make-weak-eq-hashtable))

(define (%added? b)
  (let ([now (chat/conversation:contents b)] [left (hashtable-ref %left b #f)])
    (cond
      [(not left)
       (hashtable-set! %left b (cons now #f))
       #f]
      [(cdr left) #t]
      [(not (eqv? (vector-ref now 0) (vector-ref (car left) 0)))
       (set-car! left now)
       #f]
      [(equal? now (car left)) #f]
      [else (set-cdr! left #t) #t])))

(define %ways (make-weak-eq-hashtable))

(define-record-type (%way %make-way %way?)
  (sealed #t)
  (fields question? new?))

(define (%note-buffer! b edges)
  (cond
    [edges
     (hashtable-set! %ways b
       (%make-way
         (let ([questions (%questions b)])
           (and (pair? questions) (not (exists (lambda (q) (%in-sight? q edges)) questions))))
         (%added? b)))]
    [else
     (hashtable-delete! %left b)
     (hashtable-delete! %ways b)]))

(define (%draw-ways view client)
  (let ([way (and (%floats-on? view client) (hashtable-ref %ways (views:buffer view) #f))])
    (and way
         (haml (:div.chat-column
                 (:div.chat-ways
                   (when (%way-question? way) (ui:marked-button question-keymap "Waits for your answer"))
                   (ui:marked-button latest-keymap (if (%way-new? way) "↓ Latest · new" "↓ Latest"))))))))

;; The selected view comes first, so it says where the reader of a chat
;; shown twice is.
(define (%follow!)
  (let* ([selected (layout:selected-view)]
         [views (filter (lambda (v) (let ([b (views:buffer v)]) (and b (chat/conversation:shown-in b)))) (layout:views))])
    (let loop ([views (if (memq selected views) (cons selected (remq selected views)) views)] [noted '()])
      (unless (null? views)
        (let* ([v (car views)] [b (views:buffer v)] [edges (%back v)])
          (%note-message! v b edges)
          (unless (memq b noted) (%note-buffer! b edges))
          (loop (cdr views) (cons b noted)))))))

(for-each
  (lambda (keymap command)
    (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
    (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))
  (list message-keymap latest-keymap question-keymap) (list go-to-message latest go-to-question))
(tables:set! views:floats %draw-message (views:edge start))
(tables:set! views:floats %draw-ways (views:edge end))
(hooks:add! chat/conversation:redrawn %follow!)
