#!tuna
(plugin (chat-test fake-trees))
(import (agents) (chat) (chat conversation) (chat drawing) (chat pictures) (chat source) (hooks) (modes) (saved) (tables))

;; A source whose agent keeps its conversations as a tree on its own side
;; of a connection: every clause of the group pauses, and it refuses when
;; something came meanwhile.
(tables:define-table keymap "Keys in a chat with a grower.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Grower") (keymap keymap) (hook %mode-hook))

(saved:define-saved history '() list?)

(saved:define-saved drafts '() list?)

(define-record-type talk
  (sealed #t)
  (fields session folder (mutable nodes) (mutable at) (mutable working?) (mutable waiting) (mutable log) (mutable refusal)
          (mutable unreachable?) (mutable held) (mutable keeps-working?) (mutable after-move)))

(define-record-type said (sealed #t) (fields id kind text))

(define %talks '())

(define (%pause) (suspend (lambda (resume) (spawn-task (lambda (restore) (resume void))))))

(define (add! t id parent kind text . rest)
  (let ([given (lambda (i) (and (> (length rest) i) (list-ref rest i)))])
    (talk-nodes-set! t
      (append (talk-nodes t)
        (list (chat/source:node [id id] [parent parent] [kind kind] [text text] [ended (given 0)]))))
    (talk-at-set! t id)))

(define (grow! t . specs)
  (for-each (lambda (s) (apply add! t s)) specs)
  (chat/conversation:changed! t))

(define (at! t id)
  (talk-at-set! t id)
  (chat/conversation:changed! t))

(define (work! t working?)
  (talk-working?-set! t working?)
  (chat/conversation:changed! t))

;; BEFORE runs as the agent refuses.
(define refuse-next!
  (case-lambda
    [(t message) (refuse-next! t message void)]
    [(t message before) (talk-refusal-set! t (lambda () (before) (chat/source:refuse message)))]))

(define (%refuse-if-told! t) (let ([refuse (talk-refusal t)]) (when refuse (talk-refusal-set! t #f) (refuse))))

(define (start folder . session)
  (let ([t (make-talk (if (pair? session) (car session) (format "grower-~a" (length %talks))) folder '() #f #f #f '() #f #f #f #f #f)])
    (set! %talks (append %talks (list t)))
    t))

(define (note! t . what) (talk-log-set! t (append (talk-log t) (list what))))

(define (log! t) (let ([log (talk-log t)]) (talk-log-set! t '()) log))

(define (%node t id)
  (or (find (lambda (n) (equal? (chat/source:node-id n) id)) (talk-nodes t)) (chat/source:refuse "no such place")))

(define (%path t id)
  (let loop ([id id] [acc '()])
    (if id (let ([n (%node t id)]) (loop (chat/source:node-parent n) (cons n acc))) acc)))

(define (%items t id)
  (map (lambda (n) (make-said (chat/source:node-id n) (chat/source:node-kind-of n) (chat/source:node-text n)))
       (filter (lambda (n) (memq (chat/source:node-kind-of n) '(message reply summary))) (%path t id))))

(define %kept-items (make-weak-eq-hashtable))

(define (items t)
  (let ([kept (hashtable-ref %kept-items t #f)] [now (cons (talk-at t) (talk-nodes t))])
    (if (and kept (equal? (car kept) now))
        (cdr kept)
        (let ([items (%items t (talk-at t))]) (hashtable-set! %kept-items t (cons now items)) items))))

;; While held, the agent answers nobody who asks for its tree; one that is
;; not reachable refuses at once.
(define (hold! t) (talk-held-set! t '()))

(define (tell! t)
  (let ([waiting (or (talk-held t) '())])
    (talk-held-set! t #f)
    (for-each (lambda (resume) (resume void)) (reverse waiting))))

(define (reachable! t reachable?)
  (talk-unreachable?-set! t (not reachable?))
  (chat/conversation:changed! t))

(define (%nodes t)
  (%pause)
  (when (talk-unreachable? t) (chat/source:refuse "not connected"))
  (when (talk-held t) (suspend (lambda (resume) (talk-held-set! t (cons resume (talk-held t))))))
  (values (talk-nodes t) (talk-at t)))

(define (end! t)
  (set! %talks (remq t %talks))
  (chat/conversation:mark-dirty! t))

;; The same session in another chat, as after a restart.
(define (again! t)
  (let ([new (start (talk-folder t) (talk-session t))])
    (talk-nodes-set! new (talk-nodes t))
    (talk-at-set! new (talk-at t))
    new))

(define (%items-at t id) (%pause) (%items t id))

(define %pictures (make-weak-eq-hashtable))

(define (pictures! t id givens) (hashtable-set! %pictures t (cons (cons id givens) (hashtable-ref %pictures t '()))))

(define (%pictures-of t item) (cond [(assoc (said-id item) (hashtable-ref %pictures t '())) => cdr] [else '()]))

(define (send! t content)
  (%refuse-if-told! t)
  (note! t 'send content)
  (let ([id (format "n~a" (length (talk-nodes t)))])
    (pictures! t id (map chat/pictures:from-kept (chat/source:content-pictures content)))
    (grow! t (list id (talk-at t) 'message (chat/source:content-text content)))))

;; A summary takes until summarised! says that it is made, or a cancel.
(define (%send-from! t id content summary from)
  (%pause)
  (when (talk-working? t) (chat/source:refuse "at work"))
  (%refuse-if-told! t)
  (unless (equal? from (talk-at t)) (chat/source:refuse "the session went on elsewhere"))
  (note! t 'move id summary)
  (when summary
    (unless (suspend (lambda (resume) (talk-waiting-set! t resume)))
      (chat/source:refuse "stopped")))
  (let ([n (%node t id)])
    (talk-at-set! t (if (eq? (chat/source:node-kind-of n) 'message) (chat/source:node-parent n) id)))
  (when summary (add! t (format "n~a" (length (talk-nodes t))) (talk-at t) 'summary "[branch summary]"))
  (when (talk-after-move t)
    (let ([message (talk-after-move t)])
      (talk-after-move-set! t #f)
      (chat/conversation:changed! t)
      (chat/source:refuse-after-move message)))
  (if content (send! t content) (chat/conversation:changed! t)))

(define (summarised! t made?)
  (let ([resume (talk-waiting t)])
    (talk-waiting-set! t #f)
    (resume (lambda () made?))))

(define (%cancel! t)
  (note! t 'cancel)
  (when (talk-waiting t) (summarised! t #f))
  (unless (talk-keeps-working? t) (work! t #f))
  '())

(define (%label! t id text)
  (%pause)
  (talk-nodes-set! t
    (map (lambda (n)
           (if (equal? (chat/source:node-id n) id)
               (chat/source:node [id id] [parent (chat/source:node-parent n)] [kind (chat/source:node-kind-of n)] [text (chat/source:node-text n)]
                 [ended (chat/source:node-ended n)] [label text] [label-time (current-time 'time-utc)])
               n))
         (talk-nodes t))))

(define (%draw t item open?)
  (let ([attributes (list (cons 'key (said-id item)))] [blocks (chat/drawing:markdown-blocks (said-text item) (chat/drawing:text-state live) 0)])
    (case (said-kind item)
      [(message)
       (apply chat/drawing:user-message attributes
         (append blocks (let ([pictures (%pictures-of t item)]) (if (null? pictures) '() (list (chat/pictures:figures t 'pictures pictures))))))]
      [else (apply chat/drawing:reply attributes blocks)])))

(chat/source:define-source grower
  (session
    [title "Grower"]
    [mode mode]
    [conversation? talk?]
    [conversations (lambda () %talks)]
    [start start]
    [id talk-session]
    [folder talk-folder]
    [state (lambda (t) (if (talk-working? t) (agents:activity working) (agents:activity idle)))]
    [close! end!]
    [compact! (lambda (t instructions) (note! t 'compact))]
    [fork-here! (lambda (t place) (note! t 'fork (if (chat/source:node? place) (chat/source:node-id place) (said-id place))) (values t "forked"))])
  (transcript
    [items items]
    [item-key said-id]
    [draw %draw]
    [text said-text]
    [pictures %pictures-of])
  (prompt
    [history history]
    [drafts drafts]
    [send! send!]
    [cancel! %cancel!]
    [takes-pictures (lambda (t pictures) #t)]
    [commands (lambda (t) (list (chat/source:slash-command "review" "Reviews")))])
  (tree
    [nodes %nodes]
    [items-at %items-at]
    [node-of (lambda (t item) (said-id item))]
    [send-from! %send-from!]
    [label! %label!]))
