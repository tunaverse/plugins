#!tuna
(plugin (chat source))
(import (agents) (commands) (hooks) (tables) (saved) (chat text))

(tables:define-table sources "Each source's name to its description, from chat/source:define-source.")

(hooks:define-hook source-defined "Called with a source's name once it is defined.")

(define-condition-type &refused &error %make-refused refused?)

(define (refuse message)
  (unless (string? message)
    (assertion-violation 'chat/source:refuse "not a string" message))
  (raise (condition (%make-refused) (make-message-condition message))))

;; For a source that sends in two steps, when only the first was done: the
;; agent has moved, and what was said comes back to go on from there.
(define-condition-type &refused-after-move &refused %make-refused-after-move refused-after-move?)

(define (refuse-after-move message)
  (unless (string? message)
    (assertion-violation 'chat/source:refuse-after-move "not a string" message))
  (raise (condition (%make-refused-after-move) (make-message-condition message))))

;; A picture kept among chat/pictures' files. It and content are plain
;; data, as drafts and moves hold them.
(define (picture name width height size)
  (let ([p (vector name width height size)])
    (unless (picture? p)
      (assertion-violation 'chat/source:picture "not a file's name, a width and a height or #f, and a size" name width height size))
    p))

(define (picture? v)
  (define (length? n) (or (not n) (and (fixnum? n) (fx> n 0))))
  (and (vector? v) (fx= (vector-length v) 4) (string? (vector-ref v 0)) (exists (lambda (end) (suffix? end (vector-ref v 0))) '(".png" ".jpg" ".gif" ".webp"))
       (not (memv #\/ (string->list (vector-ref v 0)))) (length? (vector-ref v 1)) (length? (vector-ref v 2)) (fixnum? (vector-ref v 3))))

(define (%picture-field who i)
  (lambda (p)
    (unless (picture? p) (assertion-violation who "not a picture" p))
    (vector-ref p i)))

(define picture-name (%picture-field 'chat/source:picture-name 0))
(define picture-width (%picture-field 'chat/source:picture-width 1))
(define picture-height (%picture-field 'chat/source:picture-height 2))
(define picture-size (%picture-field 'chat/source:picture-size 3))

;; What is said to an agent: a string or, with pictures, a list of the
;; words and each picture.
(define (content? v) (or (string? v) (and (pair? v) (list? v) (string? (car v)) (pair? (cdr v)) (for-all picture? (cdr v)))))

(define (%check-content who v) (unless (content? v) (assertion-violation who "not content" v)))

(define (content text pictures)
  (let ([v (if (null? pictures) text (cons text pictures))])
    (%check-content 'chat/source:content v)
    v))

(define (content-text v)
  (%check-content 'chat/source:content-text v)
  (if (string? v) v (car v)))

(define (content-pictures v)
  (%check-content 'chat/source:content-pictures v)
  (if (string? v) '() (cdr v)))

(define (empty-content? v)
  (%check-content 'chat/source:empty-content? v)
  (and (string? v) (string=? (trimmed v) "")))

(define (joined-content contents separator)
  (content (joined (remp (lambda (text) (string=? text "")) (map content-text contents)) separator)
           (apply append (map content-pictures contents))))

(define (drafts? v)
  (and (list? v) (for-all (lambda (d) (and (pair? d) (string? (car d)) (content? (cdr d)))) v)))

;;; Sources

;; restoring? says whether a conversation that a start opened again has
;; yet to be told what was said in it, and may still be. Its buffer takes
;; its name only once it has been, as a view waiting for the name keeps its
;; place only in a buffer with its text.
;;
;; parent gives what c is a subagent of: the nearest conversation above it
;; that has a chat, or else the one above it; #f when c is no subagent. status
;; subagents of the chat above has to tell of c, at any depth, under c's id,
;; as c is listed there and not on its own.
;;
;; launch is for work given from code, by one of the agents of the source, each a
;; pair of a name and a title. start gives a conversation with an access,
;; read-only or full, before the agent may be ready. ready! pauses until it is, with
;; the model and the level of thinking given or its own for #f, and raises
;; where it would work with others. send! gives a prompt as it is, no command of the
;; chat's, and returns #f when no turn follows. goes-on? tells whether
;; what the last turn left going will begin another. read! pauses until what was
;; said is here in a conversation that was open as Tuna stopped, for a
;; source without restoring?.
;;
;; A source's procedures are called through the expressions that name
;; them, so advice on a source plugin's definitions reaches every chat.
(define-record-type (%source %make-source %source?)
  (sealed #t)
  (fields (immutable session-title session-title) (immutable session-mode session-mode)
          (immutable session-conversation? session-conversation?)
          (immutable session-conversations session-conversations) (immutable session-start session-start)
          (immutable session-id session-id) (immutable session-folder session-folder)
          (immutable session-state session-state) (immutable session-close! session-close!)
          (immutable session-name session-name) (immutable session-set-name! session-set-name!)
          (immutable session-new! session-new!) (immutable session-clone! session-clone!)
          (immutable session-fork! session-fork!) (immutable session-fork-here! session-fork-here!)
          (immutable session-compact! session-compact!) (immutable session-restoring? session-restoring?)
          (immutable session-parent session-parent) (immutable transcript-items transcript-items)
          (immutable transcript-item-key transcript-item-key) (immutable transcript-draw transcript-draw)
          (immutable transcript-text transcript-text) (immutable transcript-pictures transcript-pictures) (immutable transcript-location transcript-location)
          (immutable transcript-last-reply transcript-last-reply) (immutable prompt-history prompt-history)
          (immutable prompt-drafts prompt-drafts) (immutable prompt-send! prompt-send!)
          (immutable prompt-cancel! prompt-cancel!) (immutable prompt-follow-up! prompt-follow-up!)
          (immutable prompt-send-now! prompt-send-now!) (immutable prompt-queue prompt-queue)
          (immutable prompt-take-queue! prompt-take-queue!) (immutable prompt-refused? prompt-refused?)
          (immutable prompt-takes-pictures prompt-takes-pictures) (immutable prompt-holds prompt-holds)
          (immutable prompt-commands prompt-commands) (immutable questions-waiting questions-waiting)
          (immutable questions-id questions-id) (immutable questions-draw questions-draw)
          (immutable questions-answer! questions-answer!) (immutable questions-cancel! questions-cancel!)
          (immutable settings-entries settings-entries) (immutable actions-entries actions-entries)
          (immutable saved-sessions-in-folder saved-sessions-in-folder)
          (immutable saved-sessions-resume! saved-sessions-resume!)
          (immutable saved-sessions-beside? saved-sessions-beside?)
          (immutable launch-agents launch-agents) (immutable launch-offered launch-offered)
          (immutable launch-unheld launch-unheld) (immutable launch-start launch-start)
          (immutable launch-ready! launch-ready!) (immutable launch-send! launch-send!)
          (immutable launch-reopen launch-reopen) (immutable launch-goes-on? launch-goes-on?) (immutable launch-read! launch-read!)
          (immutable tree-nodes tree-nodes)
          (immutable tree-items-at tree-items-at) (immutable tree-node-of tree-node-of)
          (immutable tree-send-from! tree-send-from!) (immutable tree-label! tree-label!)
          (immutable status-fields status-fields)
          (immutable status-doing status-doing) (immutable status-last-turn status-last-turn)
          (immutable status-subagents status-subagents) (immutable status-above status-above)
          (immutable status-below status-below) (immutable status-trouble status-trouble)
          (immutable status-subagent status-subagent)))

(define (%checked-source s)
  (unless (symbol? (session-mode s))
    (assertion-violation 'chat/source:define-source "not a mode" (session-mode s)))
  (unless (saved:saved? (prompt-history s))
    (assertion-violation 'chat/source:define-source "not saved data" (prompt-history s)))
  (unless (saved:saved? (prompt-drafts s))
    (assertion-violation 'chat/source:define-source "not saved data" (prompt-drafts s)))
  s)

(define (%check-clause group clause v)
  (unless (procedure? v)
    (assertion-violation 'chat/source:define-source (format "not a procedure for the ~a clause of ~a" clause group) v)))

(define (%check-title v)
  (unless (or (string? v) (procedure? v))
    (assertion-violation 'chat/source:define-source "not a string or a procedure for the title clause" v)))

;; Groups and clauses are compared as symbols, so a source plugin whose
;; own definitions are named drafts or settings can still give them.
(define-syntax %description
  (lambda (x)
    (define who 'chat/source:define-source)
    ;; Each group with its required and its optional clauses, in the order
    ;; of %source's fields, as they are given by place.
    (define groups
      '((session (title mode conversation? conversations start id folder state close!) (name set-name! new! clone! fork! fork-here! compact! restoring? parent))
        (transcript (items item-key draw) (text pictures location last-reply))
        (prompt (history drafts send! cancel!) (follow-up! send-now! queue take-queue! refused? takes-pictures holds commands))
        (questions (waiting id draw answer! cancel!) ())
        (settings (entries) ())
        (actions (entries) ())
        (saved-sessions (in-folder resume!) (beside?))
        (launch (agents offered unheld start ready! send! reopen) (goes-on? read!))
        (tree (nodes items-at node-of send-from! label!) ())
        (status () (fields doing last-turn subagents above below trouble subagent))))
    (define (group-of g)
      (syntax-case g ()
        [(name [clause e] ...)
         (and (identifier? #'name) (for-all identifier? #'(clause ...)))
         (or (assq (syntax->datum #'name) groups) (syntax-violation who "unknown group" x g))]
        [_ (syntax-violation who "expected (group [clause expression] ...)" x g)]))
    (define (check-group group g)
      (syntax-case g ()
        [(name [clause e] ...)
         (let loop ([clauses #'(clause ...)] [seen '()])
           (if (null? clauses)
               (let ([missing (find (lambda (n) (not (memq n seen))) (cadr group))])
                 (when missing
                   (syntax-violation who (format "the ~a clause of ~a is required" missing (car group)) x g)))
               (let ([n (syntax->datum (car clauses))])
                 (unless (or (memq n (cadr group)) (memq n (caddr group)))
                   (syntax-violation who "unknown clause" x (car clauses)))
                 (when (memq n seen)
                   (syntax-violation who "clause given twice" x (car clauses)))
                 (loop (cdr clauses) (cons n seen)))))]))
    (define (value group n e)
      (with-syntax ([e e] [group group] [n (datum->syntax #'%description n)])
        (cond
          [(memq (syntax->datum #'n) '(mode history drafts)) #'e]
          [(eq? (syntax->datum #'n) 'title)
           #'(begin
               (%check-title e)
               (lambda (c) (let ([t e]) (if (procedure? t) (t c) t))))]
          [else
           #'(begin
               (%check-clause 'group 'n e)
               (lambda arguments (apply e arguments)))])))
    (define (group-values group given)
      (let ([found (find (lambda (g) (eq? (syntax->datum (car (syntax->list g))) (car group))) given)])
        (when (and (not found) (memq (car group) '(session transcript prompt)))
          (syntax-violation who (format "the ~a group is required" (car group)) x))
        (when found (check-group group found))
        (map (lambda (n)
               (or (and found
                        (syntax-case found ()
                          [(name [clause e] ...)
                           (exists (lambda (c e) (and (eq? (syntax->datum c) n) (value (datum->syntax #'%description (car group)) n e)))
                                   #'(clause ...) #'(e ...))]))
                   #'#f))
             (append (cadr group) (caddr group)))))
    (syntax-case x ()
      [(_ group ...)
       (let loop ([given #'(group ...)] [seen '()])
         (unless (null? given)
           (let ([name (car (group-of (car given)))])
             (when (memq name seen)
               (syntax-violation who "group given twice" x (car given)))
             (loop (cdr given) (cons name seen)))))
       (with-syntax ([(field ...) (apply append (map (lambda (g) (group-values g #'(group ...))) groups))])
         #'(%checked-source (%make-source field ...)))])))

(define-syntax define-source
  (lambda (x)
    (syntax-case x ()
      [(_ id group ...)
       (identifier? #'id)
       #'(define-public id (%define-source! 'id (%description group ...)))]
      [_ (syntax-violation 'chat/source:define-source "expected (chat/source:define-source id (group [clause expression] ...) ...)" x)])))

(define (%exported-symbol id)
  (let ([owner (current-owner)])
    (if (member owner '((init) (repl)))
        id
        (string->symbol (format "~{~a~^/~}:~a" owner id)))))

(define (%define-source! id s)
  (let ([name (%exported-symbol id)])
    (tables:set! sources name s)
    (source-defined name)
    name))

(define (source-entries) (tables:entries sources))

(define (entry-of c)
  (find (lambda (entry) ((session-conversation? (cdr entry)) c)) (source-entries)))

(define (check-conversation who c)
  (or (entry-of c) (assertion-violation who "not a chat" c)))

(define (conversation? v) (and (entry-of v) #t))

(define (live? entry c)
  (and (memq c ((session-conversations (cdr entry)))) #t))

(define (live-entries)
  (apply append
    (map (lambda (entry) (map (lambda (c) (cons entry c)) ((session-conversations (cdr entry)))))
         (source-entries))))

(define (title entry c) ((session-title (cdr entry)) c))

(define (id entry c) ((session-id (cdr entry)) c))

;;; What a source's procedures give

(define-enumeration level (info warning error) %levels)

(define (%check-level who v)
  (unless (and (symbol? v) (enum-set-member? v (enum-set-universe (%levels))))
    (assertion-violation who "not a level" v)))

(define-record-type (%trouble %make-trouble trouble?)
  (sealed #t)
  (fields (immutable text trouble-text) (immutable label trouble-label) (immutable settle! trouble-settle!) (immutable level trouble-level)))

(define trouble
  (case-lambda
    [(text label settle!) (trouble text label settle! (level error))]
    [(text label settle! level)
     (unless (or (not text) (string? text))
       (assertion-violation 'chat/source:trouble "neither a string nor #f" text))
     (unless (string? label)
       (assertion-violation 'chat/source:trouble "not a string" label))
     (unless (procedure? settle!)
       (assertion-violation 'chat/source:trouble "not a procedure" settle!))
     (%check-level 'chat/source:trouble level)
     (%make-trouble text label settle! level)]))

(define-enumeration delivery (next-step turn-end held unsent) %deliveries)

(define-record-type (%queued %make-queued queued?)
  (sealed #t)
  (fields (immutable delivery queued-delivery) (immutable content queued-content)))

(define (queued delivery content)
  (unless (and (symbol? delivery) (enum-set-member? delivery (enum-set-universe (%deliveries))))
    (assertion-violation 'chat/source:queued "not a delivery" delivery))
  (unless (content? content)
    (assertion-violation 'chat/source:queued "not content" content))
  (%make-queued delivery content))

(define-record-type (%slash-command %make-slash-command slash-command?)
  (sealed #t)
  (fields (immutable name slash-command-name) (immutable description slash-command-description) (immutable group slash-command-group)))

(define slash-command
  (case-lambda
    [(name description) (slash-command name description #f)]
    [(name description group)
     (unless (string? name)
       (assertion-violation 'chat/source:slash-command "not a string" name))
     (unless (or (not description) (string? description))
       (assertion-violation 'chat/source:slash-command "neither a string nor #f" description))
     (unless (or (not group) (string? group))
       (assertion-violation 'chat/source:slash-command "neither a string nor #f" group))
     (%make-slash-command name description group)]))

(define-record-type (%choice %make-choice choice?)
  (sealed #t)
  (fields (immutable text choice-text) (immutable value choice-value) (immutable description choice-description)))

(define choice
  (case-lambda
    [(text value) (choice text value #f)]
    [(text value description)
     (unless (string? text)
       (assertion-violation 'chat/source:choice "not a string" text))
     (unless (or (not description) (string? description))
       (assertion-violation 'chat/source:choice "neither a string nor #f" description))
     (%make-choice text value description)]))

(meta define (%arguments who x names values fields required)
  (let ([given (map cons (map syntax->datum names) values)])
    (let loop ([names names] [seen '()])
      (unless (null? names)
        (let ([n (syntax->datum (car names))])
          (unless (memq n fields)
            (syntax-violation who "unknown clause" x (car names)))
          (when (memq n seen)
            (syntax-violation who "clause given twice" x (car names)))
          (loop (cdr names) (cons n seen)))))
    (map (lambda (n)
           (cond
             [(assq n given) => cdr]
             [(memq n required) (syntax-violation who (format "the ~a clause is required" n) x)]
             [else #'#f]))
         fields)))

(define (%check-key who v)
  (unless (or (not v) (and (string? v) (fx= (string-length v) 1)))
    (assertion-violation who "neither a key of one character nor #f" v)))

(define (%check-slash who v)
  (unless (or (not v) (and (string? v) (fx> (string-length v) 1) (char=? (string-ref v 0) #\/)))
    (assertion-violation who "neither a name that starts with / nor #f" v)))

(define (%check-string who v)
  (unless (string? v) (assertion-violation who "not a string" v)))

(define (%check-string-or-false who v)
  (unless (or (not v) (string? v)) (assertion-violation who "neither a string nor #f" v)))

;; choices is a procedure, since asking an agent for them may pause, which
;; a draw of the menu must not.
(define-record-type (%setting %make-setting setting?)
  (sealed #t)
  (fields (immutable id setting-id) (immutable label setting-label) (immutable value setting-value) (immutable now setting-now)
          (immutable choices setting-choices) (immutable set! setting-set!) (immutable key setting-key)
          (immutable slash setting-slash) (immutable steps? setting-steps?)))

(define (%checked-setting id label value now choices set key slash steps?)
  (define who 'chat/source:setting)
  (unless (or (symbol? id) (string? id)) (assertion-violation who "neither a symbol nor a string" id))
  (%check-string who label)
  (%check-string-or-false who now)
  (unless (procedure? choices) (assertion-violation who "not a procedure" choices))
  (unless (procedure? set) (assertion-violation who "not a procedure" set))
  (%check-key who key)
  (%check-slash who slash)
  (%make-setting id label value now choices set key slash (and steps? #t)))

(define-syntax setting
  (lambda (x)
    (syntax-case x ()
      [(_ [name e] ...)
       (for-all identifier? #'(name ...))
       (with-syntax ([(argument ...) (%arguments 'chat/source:setting x #'(name ...) #'(e ...)
                                       '(id label value now choices set! key slash steps?) '(id label choices set!))])
         #'(%checked-setting argument ...))]
      [_ (syntax-violation 'chat/source:setting "expected (chat/source:setting [clause expression] ...)" x)])))

(define-record-type (%action %make-action action?)
  (sealed #t)
  (fields (immutable group action-group) (immutable label action-label) (immutable command action-command) (immutable key action-key)
          (immutable slash action-slash) (immutable stays? action-stays?)))

(define (%checked-action group label command key slash stays?)
  (define who 'chat/source:action)
  (%check-string who group)
  (%check-string who label)
  (unless (commands:command? command) (assertion-violation who "not a command" command))
  (%check-key who key)
  (%check-slash who slash)
  (%make-action group label command key slash (and stays? #t)))

(define-syntax action
  (lambda (x)
    (syntax-case x ()
      [(_ [name e] ...)
       (for-all identifier? #'(name ...))
       (with-syntax ([(argument ...) (%arguments 'chat/source:action x #'(name ...) #'(e ...)
                                       '(group label command key slash stays?) '(group label command))])
         #'(%checked-action argument ...))]
      [_ (syntax-violation 'chat/source:action "expected (chat/source:action [clause expression] ...)" x)])))

(define-record-type (%saved-session %make-saved-session saved-session?)
  (sealed #t)
  (fields (immutable id saved-session-id) (immutable title saved-session-title) (immutable value saved-session-value)
          (immutable updated saved-session-updated) (immutable named? saved-session-named?) (immutable messages saved-session-messages)))

(define (%checked-saved-session id title value updated named? messages)
  (define who 'chat/source:saved-session)
  (%check-string who id)
  (%check-string who title)
  (unless (or (not updated) (time? updated)) (assertion-violation who "neither a time nor #f" updated))
  (%make-saved-session id title value updated (and named? #t) messages))

(define-syntax saved-session
  (lambda (x)
    (syntax-case x ()
      [(_ [name e] ...)
       (for-all identifier? #'(name ...))
       (with-syntax ([(argument ...) (%arguments 'chat/source:saved-session x #'(name ...) #'(e ...)
                                       '(id title value updated named? messages) '(id title value))])
         #'(%checked-saved-session argument ...))]
      [_ (syntax-violation 'chat/source:saved-session "expected (chat/source:saved-session [clause expression] ...)" x)])))

;; A node of a conversation's tree: something said, done or noted, which
;; hangs from what came before it.
(define-enumeration node-kind (message reply tool summary note other) %node-kinds)

(define-record-type (%node %make-node node?)
  (sealed #t)
  (fields (immutable id node-id) (immutable parent node-parent) (immutable kind node-kind-of) (immutable text node-text)
          (immutable ended node-ended) (immutable time node-time)
          (immutable label node-label) (immutable label-time node-label-time)))

(define (%check-time-or-false who v)
  (unless (or (not v) (time? v)) (assertion-violation who "neither a time nor #f" v)))

(define (%checked-node id parent kind text ended time label label-time)
  (define who 'chat/source:node)
  (%check-string who id)
  (%check-string-or-false who parent)
  (unless (and (symbol? kind) (enum-set-member? kind (enum-set-universe (%node-kinds))))
    (assertion-violation who "not a kind of node" kind))
  (%check-string who text)
  (unless (or (not ended) (memq ended (list (agents:outcome finished) (agents:outcome failed) (agents:outcome cancelled))))
    (assertion-violation who "neither an outcome nor #f" ended))
  (%check-time-or-false who time)
  (%check-string-or-false who label)
  (%check-time-or-false who label-time)
  (%make-node id parent kind text ended time label label-time))

(define-syntax node
  (lambda (x)
    (syntax-case x ()
      [(_ [name e] ...)
       (for-all identifier? #'(name ...))
       (with-syntax ([(argument ...) (%arguments 'chat/source:node x #'(name ...) #'(e ...)
                                       '(id parent kind text ended time label label-time) '(id parent kind text))])
         #'(%checked-node argument ...))]
      [_ (syntax-violation 'chat/source:node "expected (chat/source:node [clause expression] ...)" x)])))

;; What is known of a subagent whose conversation cannot be shown.
(define-record-type (%summary %make-summary subagent-summary?)
  (sealed #t)
  (fields (immutable task subagent-summary-task) (immutable tools subagent-summary-tools) (immutable output subagent-summary-output)))

(define (subagent-summary task tools output)
  (unless (and (or (not task) (string? task)) (list? tools) (for-all string? tools) (or (not output) (string? output)))
    (assertion-violation 'chat/source:subagent-summary "not a task, a list of tools' names and an output" task tools output))
  (%make-summary task tools output))

(define (pictures-refusal entry c pictures)
  (let* ([takes (prompt-takes-pictures (cdr entry))] [answer (and takes (takes c pictures))])
    (cond
      [(eq? answer #t) #f]
      [(string? answer) answer]
      [else (string-append (title entry c) " takes no images")])))

(define (settings entry c)
  (let ([entries (settings-entries (cdr entry))]) (if entries (entries c) '())))

(define (setting-of entry c id)
  (find (lambda (s) (equal? (setting-id s) id)) (settings entry c)))

(define (actions entry c)
  (let ([entries (actions-entries (cdr entry))]) (if entries (entries c) '())))

(define (agent-commands entry c)
  (let ([commands (prompt-commands (cdr entry))]) (if commands (commands c) '())))
