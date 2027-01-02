#!tuna
(plugin chai)
(import (agents) (agents launchers) (ask) (buffers) (views) (commands) (keys) (modes) (hooks) (tables) (saved) (timers) (ui)
        (chat) (chat source) (chat conversation) (chat drawing) (chat questions) (chat pictures) (chat slash) (chat text)
        (chai records) (chai client) (chai drawing) (chai accounts))

(saved:define-saved prompt-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved drafts '() chat/source:drafts?)

(tables:define-table keymap "Keys anywhere in a chat with Chai.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Chai") (keymap keymap) (hook %mode-hook) (plugin-only #t))

(tables:define-table tool-drawings
  "Maps a tool's name to a procedure that draws its calls. It gets the call, of (chai records), the session's folder and
whether the call is unfolded, and gives the subject of the header, a string or a chat/drawing:path-subject, and the
datums below it. A tool with none is drawn as its name, main argument and folded result.")

(define (%drawing-of name) (tables:ref tool-drawings name #f))

;;; The session

(define (%log s) (chai/client:session-log s))

(define (%state s)
  (cond
    [(chai/client:session-busy? s) (agents:activity working)]
    [(and (chai/client:session-created? s) (not (chai/client:session-state s)) (not (chai/client:session-gone? s))
          (not (chai/client:trouble)))
     (agents:activity starting)]
    [else (agents:activity idle)]))

(define (%step s) (chai/records:ref (chai/client:session-state s) "step"))

(define (%running-call s) (chai/records:log-running-call (%log s)))

(define (%doing s)
  (let ([call (and (chai/client:session-busy? s) (%running-call s))])
    (cond
      [call (string-append (chai/records:call-name call) ": " (first-line (chai/records:main-argument call)))]
      [(equal? (%step s) "make-room") "Compacting its context"]
      [else #f])))

(define (%activity-text s)
  (cond
    [(chai/client:trouble) "not connected"]
    [(and (or (chai/client:session-created? s) (pair? (chai/client:session-outbox s))) (not (chai/client:connected?)))
     "connecting"]
    [(not (chai/client:session-busy? s)) (chat/conversation:idle-text s)]
    [else
     (let ([step (%step s)] [call (%running-call s)])
       (cond
         [call (string-append "running " (chai/records:call-name call))]
         [(equal? step "make-room") "compacting"]
         [(chai/client:session-live s) "replying"]
         [(equal? step "ask") "thinking"]
         [else "working"]))]))

(define (%model-entry model)
  (find (lambda (m) (equal? (chai/records:ref m "model") model)) (chai/client:models)))

(define (%fields s)
  (let* ([state (chai/client:session-state s)] [model (chai/client:model-of s)] [entry (and model (%model-entry model))]
         [window (chai/records:ref entry "window")] [tokens (chai/records:ref state "tokens")] [cost (chai/records:ref state "cost")])
    (list (and model (chai/drawing:model-name model))
          (chai/client:effort-of s)
          (%activity-text s)
          (and tokens window (chat/drawing:share-text (/ tokens window)))
          (and cost (> cost 0) (chat/drawing:cost-text cost)))))

(define (%turn s)
  (let ([r (chai/records:log-turn-ended (%log s))])
    (and r
         (let* ([why (chai/records:ref (chai/records:ref r "body") "why")] [ended (chai/records:record-time r)]
                [reply (chai/records:log-last-reply (%log s))])
           (cond
             [(equal? why "done") (agents:turn (agents:outcome finished) ended (and reply (chat/drawing:plain-first-line reply)))]
             [(equal? why "stopped") (agents:turn (agents:outcome cancelled) ended)]
             [else (agents:turn (agents:outcome failed) ended why)])))))

(define (%last-turn s) (and (not (chai/client:session-busy? s)) (%turn s)))

;;; Its questions and its subagents

(define-record-type (%question %make-question question?)
  (sealed #t)
  (fields session n call text choices))

(define (%own-questions s)
  (map (lambda (q) (%make-question s (chai/records:ref q "n") (chai/records:ref q "call") (or (chai/records:ref q "text") "") (chai/records:elements (chai/records:ref q "choices"))))
       (chai/records:elements (chai/records:ref (chai/client:session-state s) "questions"))))

(define (%family s) (cons s (apply append (map %family (chai/client:session-children s)))))

(define (%waiting s) (apply append (map %own-questions (%family s))))

(define (%question-id q) (list (chai/client:session-id (%question-session q)) (%question-n q)))

;; A question with choices has no field, so that the agents list can answer
;; it too; words of the user's own are asked for by a button.
(define (%draw-question s q)
  (let ([text (%question-text q)] [choices (%question-choices q)])
    (apply chat/drawing:question '()
      (append
        (if (eq? (%question-session q) s) '() (list (chat/drawing:asker '() "A subagent asks\n")))
        (list (chat/drawing:header '() (ended-line (first-line text))))
        (let ([rest (after-first-line text)])
          (if (string=? (trimmed rest) "") '() (list (chat/drawing:message '() (ended-line rest)))))
        (if (null? choices)
            (list (chat/drawing:field '((key . field)) "\n")
                  (chat/drawing:actions '()
                    (chat/questions:answer-button '((value . field)) "Answer") " " (chat/questions:cancel-button '() "Cancel") "\n"))
            (list (chat/drawing:answers
                    (list '(key . answers)
                          (cons 'answers (map (lambda (c) (list (cons 'label c) (cons 'key #f) (cons 'value c))) choices))))
                  (chat/drawing:actions '()
                    (chat/questions:answer-button '((value . own)) "In your own words") " " (chat/questions:cancel-button '() "Cancel") "\n")))))))

(define (%answer! s q value)
  (let ([text (if (eq? value 'own) (ask:line "Answer: ") value)])
    (unless (and (string? text) (not (string=? (trimmed text) "")))
      (chat/source:refuse "type an answer first"))
    (chai/client:answer! (%question-session q) (%question-n q) text)))

;; A question has no refusal of its own, so its call is stopped, and the
;; model is told so and goes on.
(define (%cancel-question! s q)
  (chai/client:stop-call! (%question-session q) (%question-call q)))

;; The session's name, when somebody named it: Chai keeps one for its list
;; also where it is only the beginning of the first message.
(define (%name s)
  (let ([title (chai/client:session-title s)] [first (chai/records:log-first-message (%log s))])
    (and (not (string=? title ""))
         (not (and first (string=? title (chai/client:title-of first))))
         title)))

(define (%title s)
  (let ([title (chai/client:session-title s)])
    (if (string=? title "")
        (let ([first (chai/records:log-first-message (%log s))]) (and first (chat/drawing:plain-first-line first)))
        title)))

(define (%facts s question-for)
  (agents:facts
    [title (%title s)]
    [program "Subagent"]
    [folder (chai/client:session-folder s)]
    [activity (%state s)]
    [doing (%doing s)]
    [turn (%last-turn s)]
    [questions (map question-for (%own-questions s))]
    [subagents (%subagent-facts s question-for)]))

(define (%subagent-facts s question-for)
  (map (lambda (c) (cons (chai/client:session-id c) (%facts c question-for))) (chai/client:session-children s)))

;; Made a chat, where a subagent's conversation would else be shown to read,
;; so that the user can write in it.
(define (%subagent s keys)
  (let ([c (chai/client:session (car (last-pair keys)))])
    (and c (chai/client:show! c))))

(define (%chat-above s)
  (let up ([p (chai/client:session-parent s)])
    (cond
      [(not p) #f]
      [(chai/client:session-chat? p) p]
      [else (up (chai/client:session-parent p))])))

(define (%parent s) (or (%chat-above s) (chai/client:session-parent s)))

;;; The transcript

;; What a call shows of its subagent, and the reply that comes in, are put on
;; the item, which stays eq? while neither changes.
(define %with-children (make-weak-eq-hashtable))

(define %with-live (make-weak-eq-hashtable))

(define (%shown-item s children item)
  (cond
    [(not (chai/records:reply? item)) item]
    [(let ([live (chai/client:session-live s)])
       (and live (eq? (chai/records:reply-stop item) 'pending) (eqv? (chai/records:reply-asked item) (car live)) (cdr live)))
     => (lambda (text)
          (let ([made (hashtable-ref %with-live item #f)])
            (if (and made (eq? (car made) text))
                (cdr made)
                (let ([shown (chai/records:reply-with-live item text)])
                  (hashtable-set! %with-live item (cons text shown))
                  shown))))]
    [(null? children) item]
    [else
     (let ([made (hashtable-ref %with-children item #f)])
       (if (and made (equal? (car made) children))
           (cdr made)
           (let ([shown (chai/records:reply-with-children item (lambda (call) (cond [(assoc call children) => cadr] [else #f])))])
             (hashtable-set! %with-children item (cons children shown))
             shown)))]))

;; A child's model and effort stand in its call, which is drawn again only as a new item.
(define (%child s)
  (let ([state (chai/client:session-state s)])
    (list (chai/client:session-call-id s) (chai/client:session-id s) (chai/records:ref state "model") (chai/records:ref state "effort"))))

(define (%items s)
  (let ([children (map %child (chai/client:session-children s))])
    (map (lambda (item) (%shown-item s children item)) (chai/records:log-items (%log s)))))

(define (%item-datum s item open?) (chai/drawing:item s item open? %drawing-of %sign-in-button))

(define (%pictures-of s item)
  (if (chai/records:message? item) (%files->pictures (chai/records:message-images item)) '()))

(define (%location s item part-key) (chai/drawing:location item part-key))

;;; Signing in

(commands:define-command (accounts)
  "Shows the accounts of Chai, to sign in to them and out."
  (chai/accounts:show! #f #f))

(commands:define-command (%sign-in)
  "Shows the account that the message whose button was pushed needs."
  (chai/accounts:show! (chat/drawing:attribute (ui:pushed-button) 'vendor) (chat/drawing:attribute (ui:pushed-button) 'account)))

(ui:define-button %sign-in-button %sign-in)

;;; What a command that goes on has written

(define %self (current-owner))

;; Its block stands above the prompt, so only its last lines show.
(define %lines-shown 20)

(define %outputs (make-hashtable equal-hash equal?))

(define %unfolded (make-weak-eq-hashtable))

(define %reading #f)

(define (%newest text)
  (let ([all (lines text)])
    (if (> (length all) %lines-shown)
        (joined (list-tail all (- (length all) %lines-shown)) "\n")
        text)))

(define (%read-output! s call)
  (let ([key (list (chai/client:session-id s) call)])
    (let next ([from (car (hashtable-ref %outputs key '(0 . "")))])
      (let-values ([(text to done?) (chai/client:output! s call from)])
        (unless (string=? text "")
          (hashtable-set! %outputs key (cons to (%newest (string-append (cdr (hashtable-ref %outputs key '(0 . ""))) text))))
          (chat/conversation:changed! s))
        (when (> to (+ from 32000)) (next to))))))

(define (%reading-loop restore)
  (let loop ()
    (let-values ([(sessions calls) (hashtable-entries %unfolded)])
      (vector-for-each
        (lambda (s calls)
          (if (chai/client:session-chat? s)
              (for-each
                (lambda (call)
                  (guard (c [(chai/client:refused? c) (void)])
                    (%read-output! s call)))
                calls)
              (hashtable-delete! %unfolded s)))
        sessions calls))
    (timers:sleep 1)
    (unless (= (hashtable-size %unfolded) 0) (loop))))

(define (%read-unfolded! s calls)
  (if (null? calls) (hashtable-delete! %unfolded s) (hashtable-set! %unfolded s calls))
  (when (and (pair? calls) (not (and %reading (not (eq? (task-state %reading) 'done)))))
    (set! %reading (call-as-owner %self (lambda () (spawn-task %reading-loop))))))

(define (%clock time)
  (let ([d (time-utc->date time)]) (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d))))

(commands:define-command (%stop-call)
  "Stops the command whose button was pushed."
  (chai/client:stop-call! (chat/conversation:current-conversation 'chai:stop-call)
                          (chat/drawing:attribute (ui:pushed-button) 'call)))

(ui:define-button %stop-button %stop-call)

(commands:define-command (%back)
  "Goes from a subagent's chat to its agent's."
  (let* ([s (chat/conversation:current-conversation 'chai:back)] [p (%chat-above s)])
    (unless p (error 'chai:back "its agent has no chat"))
    (chat/conversation:show! p)))

(ui:define-button %back-button %back)

(define (%above s open?)
  (append
    (let ([p (%chat-above s)])
      (if p
          (list (chat/drawing:place '((key . parent)) (string-append "A subagent of " (shortened (or (%title p) "another chat") 40) " ") (%back-button '() "Back") "\n"))
          '()))
    (let* ([ids (chai/records:elements (chai/records:ref (chai/client:session-state s) "background"))]
           [shown (map (lambda (id) (cons id (open? id #f))) ids)])
      (%read-unfolded! s (map car (filter cdr shown)))
      (filter values
        (map (lambda (p)
               (let ([call (chai/records:log-call (%log s) (car p))]
                     [output (cdr (hashtable-ref %outputs (list (chai/client:session-id s) (car p)) '(0 . "")))])
                 (and call
                      (chai/drawing:command-block call (cdr p) output
                        (if (chai/records:call-started call) (%clock (chai/records:call-started call)) "")
                        (%stop-button (list (cons 'call (car p))) "Stop")))))
             shown)))))

;; The chat stays, and so what is in its prompt.
(define (%renew! s)
  (chat/conversation:go-on-in! s (chai/client:start (chai/client:session-folder s))))

(define (%trouble s)
  (let ([t (chai/client:trouble)])
    (cond
      [(chai/client:session-gone? s)
       (chat/source:trouble "Chai no longer has this session." "New chat" (lambda () (%renew! s)))]
      [t (chat/source:trouble (cdr t) "Try again" chai/client:connect!)]
      [(and (chai/client:session-created? s) (not (chai/client:connected?)))
       (chat/source:trouble "Connecting to Chai…" "Try again" chai/client:connect! (chat/source:level info))]
      [(and (chai/client:models-loaded?) (null? (chai/client:models)) (not (chai/client:model-of s)))
       (chat/source:trouble "Chai has no model. Sign in to a vendor, or set an API key in Chai's init.ss and restart Chai."
         "Sign in" (lambda () (commands:run accounts)))]
      [(and (chai/client:models-loaded?) (not (chai/client:model-of s)))
       (chat/source:trouble "No model is set. Choose one, or set models:model in Chai's init.ss and restart Chai."
         "Choose a model" (lambda () (commands:run chat:select-model)))]
      [else #f])))

;;; What is said to it

(define (%teller after?)
  (lambda (s content)
    (chai/client:send! s (chat/source:content-text content) after?
      (chat/pictures:encoded (chat/source:content-pictures content))
      content)))

;; A prompt file can have the name of one of the chat's commands, such as "model", which the chat keeps.
(define (%commands s)
  (let ([e (chat/source:entry-of s)])
    (filter values
      (map (lambda (command)
             (let ([name (chai/records:ref command "name")]
                   [description (chai/records:ref command "description")]
                   [hint (chai/records:ref command "hint")])
               (and (not (chat/slash:own-name? e s (string-append "/" name)))
                    (chat/source:slash-command name (if hint (format "~a — ~a" hint description) description)
                      (if (equal? (chai/records:ref command "kind") "skill") "Skills" "Prompts")))))
        (chai/client:slash-commands s)))))

(define (%files->pictures files)
  (map (lambda (file) (chat/pictures:from-file (chai/client:picture-path file))) files))

(define (%content-of message)
  (chat/pictures:content (car message) (%files->pictures (cdr message))))

(define (%given-back s content why)
  (chat/conversation:put-back! s content)
  (when (and why (chai/client:session-chat? s))
    (chat/conversation:add-notice! (chat/source:entry-of s) s (chat/source:level warning) (string-append "Not sent: " why))))

(define (%take-back-all! s ids)
  (filter values
    (map (lambda (id)
           (let ([taken (chai/client:take-back! s id)])
             (and taken (%content-of taken))))
         ids)))

;; What cannot be asked of Chai now stays in the list of what waits. The
;; outbox is taken last, as the asking may take long enough for it to be sent.
(define (%take-queue! s)
  (let* ([ids (filter values (map (lambda (w) (vector-ref w 1)) (chai/records:log-waiting (%log s))))]
         [taken (guard (c [(chai/client:refused? c) '()]) (%take-back-all! s ids))])
    (append taken (map chai/client:entry-held (chai/client:take-unsent! s)))))

(define (%cancel! s)
  (let ([taken (guard (c [(chai/client:refused? c) '()]) (%take-back-all! s (filter string? (chai/client:stop! s))))])
    (append taken (map chai/client:entry-held (chai/client:take-unsent! s)))))

(define (%with-images text n)
  (joined (remp (lambda (part) (string=? part ""))
            (list text (case n [(0) ""] [(1) "[1 image]"] [else (format "[~a images]" n)])))
          " "))

;; The records say what waits, so that a message is listed until the moment
;; the transcript has it. State says only which of them are held.
(define (%queue s)
  (let ([held (map (lambda (w) (chai/records:ref w "n"))
                   (filter (lambda (w) (chai/records:ref w "held"))
                           (chai/records:elements (chai/records:ref (chai/client:session-state s) "waiting"))))])
    (append
      (map (lambda (w)
             (chat/source:queued
               (cond
                 [(memv (vector-ref w 0) held) (chat/source:delivery held)]
                 [(vector-ref w 4) (chat/source:delivery turn-end)]
                 [else (chat/source:delivery next-step)])
               (%with-images (vector-ref w 2) (vector-ref w 3))))
           (chai/records:log-waiting (%log s)))
      (map (lambda (e)
             (chat/source:queued (chat/source:delivery unsent)
               (%with-images (chai/client:entry-text e) (length (chai/client:entry-images e)))))
           (remp (lambda (e) (chai/records:log-has-key? (%log s) (string-append "client:" (chai/client:entry-id e))))
                 (chai/client:session-outbox s))))))

;; Where Chai does not know whether the model takes pictures they are sent,
;; and the model is told of one that it cannot be shown.
(define (%takes-pictures s pictures)
  (let* ([model (chai/client:model-of s)] [entry (and model (%model-entry model))] [state (chai/client:session-state s)]
         [told (or (and state (assoc "pictures" state)) (and entry (assoc "images" entry)))])
    (if (and told (eq? (cdr told) #f))
        (string-append (if model (chai/drawing:model-name model) "This model") " takes no images")
        #t)))

;;; Settings and actions

;; The account that NAME, chatgpt/ID@ACCOUNT, asks with, or #f.
(define (%account name)
  (and (prefix? "chatgpt/" name)
       (let loop ([i (- (string-length name) 1)])
         (cond
           [(< i 0) #f]
           [(char=? (string-ref name i) #\@) (substring name (+ i 1) (string-length name))]
           [else (loop (- i 1))]))))

;; Chai lists a ChatGPT model both bare and with each account. A choice of the only account keeps its name in its value,
;; which is what a session then asks with.
(define (%model-choices)
  (let* ([all (chai/client:models)]
         [names (map (lambda (m) (chai/records:ref m "model")) all)]
         [accounts (fold-left (lambda (found name) (let ([a (%account name)]) (if (and a (not (member a found))) (cons a found) found))) '() names)])
    (filter values
      (map (lambda (m name)
             (let* ([account (%account name)] [window (chai/records:ref m "window")]
                    [shown (cond
                             [(null? accounts) name]
                             [(null? (cdr accounts))
                              (cond
                                [account (substring name 0 (- (string-length name) (string-length account) 1))]
                                [(prefix? "chatgpt/" name) #f]
                                [else name])]
                             [(and (prefix? "chatgpt/" name) (not account)) #f]
                             [else name])])
               (and shown (chat/source:choice shown name (and window (chat/drawing:tokens-text window))))))
        all names))))

(define (%effort-choices s)
  (let ([entry (%model-entry (chai/client:model-of s))])
    (cons (chat/source:choice "default" "" "what the model does without a choice")
          (map (lambda (e) (chat/source:choice e e)) (chai/records:elements (chai/records:ref entry "efforts"))))))

(define (%settings s)
  (let ([model (chai/client:model-of s)] [effort (chai/client:effort-of s)])
    (list
      (chat/source:setting
        [id 'model] [label "Model"] [key "m"] [slash "/model"]
        [value model] [now (and model (chai/drawing:model-name model))]
        [choices (lambda () (chai/client:ready!) (chai/client:load-models!) (%model-choices))]
        [set! (lambda (v) (chai/client:set-model! s v))])
      (chat/source:setting
        [id 'effort] [label "Effort"] [key "t"] [slash "/effort"]
        [value (or effort "")] [now (or effort "default")]
        [choices (lambda () (chai/client:ready!) (%effort-choices s))]
        [set! (lambda (v) (chai/client:set-effort! s v))]))))

(commands:define-command (restart)
  "Restarts Chai, which reads its configuration again; the replies that come in end first."
  (chai/client:restart!)
  (ask:message "Chai restarts once its replies are in"))

(define (%actions s)
  (list (chat/source:action [group "Chai"] [label "Accounts"] [key "a"] [slash "/login"] [command accounts])
        (chat/source:action [group "Chai"] [label "Restart Chai"] [key "X"] [command restart])))

(define (%saved-sessions folder)
  (map (lambda (saved) (chat/source:saved-session [id (vector-ref saved 0)] [title (vector-ref saved 1)] [value saved]))
       (chai/client:saved-sessions folder)))

(define (%resume! s folder saved) (chai/client:open (vector-ref saved 0) (without-slash folder) (vector-ref saved 1)))

;;; The tree

(define (%node-kind kind)
  (case kind
    [(message) (chat/source:node-kind message)]
    [(reply) (chat/source:node-kind reply)]
    [(tool) (chat/source:node-kind tool)]
    [(summary) (chat/source:node-kind summary)]
    [else (chat/source:node-kind note)]))

(define (%outcome o)
  (case o
    [(finished) (agents:outcome finished)]
    [(failed) (agents:outcome failed)]
    [(cancelled) (agents:outcome cancelled)]
    [else #f]))

(define (%nodes s)
  (chai/client:read! s)
  (let-values ([(nodes at) (chai/records:log-tree (%log s))])
    (values
      (map (lambda (n)
             (let ([label (assv (chai/records:node-record (chai/records:node-id n)) (chai/records:log-labels (%log s)))])
               (chat/source:node
                 [id (chai/records:node-id n)]
                 [parent (chai/records:node-parent n)]
                 [kind (%node-kind (chai/records:node-kind n))]
                 [text (one-line (chai/records:node-text n) 200)]
                 [ended (%outcome (chai/records:node-outcome n))]
                 [time (chai/records:node-time n)]
                 [label (and label (cadr label))]
                 [label-time (and label (caddr label))])))
           nodes)
      at)))

;; Messages that one request took together are all behind the place a move
;; before one of them goes to. Those before the one edited are said again
;; before it, and the rest go to the prompt.
(define (%send-from! s id content summary from)
  (let-values ([(nodes at) (chai/records:log-tree (%log s))])
    (unless (equal? at from) (chat/source:refuse "the conversation has gone on")))
  (let* ([to (chai/records:node-record id)]
         [with (chai/records:log-taken-with (%log s) to)]
         [messages (chai/client:move! s (chai/records:log-end (%log s)) to summary)]
         [before (if (and content (memv to with)) (list-head messages (- (length with) (length (memv to with)))) '())]
         [after (cond
                  [(not content) messages]
                  [(memv to with) (list-tail messages (+ (length before) 1))]
                  [else messages])])
    (define (to-prompt! messages)
      (unless (null? messages)
        (chat/conversation:put-back! s (chat/source:joined-content (map %content-of messages) "\n"))))
    (let again ([left before])
      (when (pair? left)
        (guard (c [(chai/client:refused? c)
                   (to-prompt! (append left after))
                   (chat/source:refuse-after-move (condition-message c))])
          ((%teller #f) s (%content-of (car left))))
        (again (cdr left))))
    (to-prompt! after)
    (when content
      (guard (c [(chai/client:refused? c) (chat/source:refuse-after-move (condition-message c))])
        ((%teller #f) s content)))))

(define (%label! s id text) (chai/client:label! s (chai/records:node-record id) text))

(define (%record-of place)
  (let ([id (if (chat/source:node? place) (chat/source:node-id place) (chai/records:item-node place))])
    (unless id (error 'chat:fork "Chai has not saved this message yet"))
    (chai/records:node-record id)))

;; The copy is made a chat last, as nothing may pause between that and the
;; chat's taking it.
(define (%copy! s at)
  (let-values ([(copy messages) (chai/client:fork! s at)])
    (let ([content (chat/source:joined-content (map %content-of messages) "\n")])
      (chai/client:show! copy)
      (values copy content))))

(define (%fork! s place) (%copy! s (%record-of place)))

(define (%clone! s)
  (let-values ([(copy content) (%copy! s (chai/records:log-end (%log s)))])
    copy))

(define (%offered agent folder model)
  (chai/client:ready!)
  (chai/client:load-models!)
  (let* ([own (chai/client:default-model)] [entry (%model-entry (or model own))])
    (agents/launchers:offers (map (lambda (c) (cons (chat/source:choice-value c) (chat/source:choice-text c))) (%model-choices)) own
      (map (lambda (e) (cons e e)) (chai/records:elements (chai/records:ref entry "efforts"))) #f)))

(define %reading-tools '("read" "grep" "find"))

(chat/source:define-source source
  (session
    [title "Chai"]
    [mode mode]
    [conversation? chai/client:session?]
    [conversations chai/client:chats]
    [start (lambda (folder) (chai/client:start (without-slash folder)))]
    [id chai/client:session-id]
    [folder chai/client:session-folder]
    [state %state]
    [close! chai/client:close!]
    [name %name]
    [parent %parent]
    [set-name! chai/client:name!]
    [fork-here! %fork!]
    [clone! %clone!]
    [compact! chai/client:make-room!])
  (transcript
    [items %items]
    [item-key chai/records:item-key]
    [draw %item-datum]
    [text chai/drawing:text]
    [pictures %pictures-of]
    [location %location])
  (prompt
    [history prompt-history]
    [drafts drafts]
    [send! (%teller #f)]
    [follow-up! (%teller #t)]
    [cancel! %cancel!]
    [queue %queue]
    [take-queue! %take-queue!]
    [takes-pictures %takes-pictures]
    [holds chai/client:held]
    [commands %commands]
    [refused? chai/client:refused?])
  (questions
    [waiting %waiting]
    [id %question-id]
    [draw %draw-question]
    [answer! %answer!]
    [cancel! %cancel-question!])
  (settings [entries %settings])
  (actions [entries %actions])
  (saved-sessions
    [in-folder (lambda (s folder) (%saved-sessions (without-slash folder)))]
    [resume! %resume!])
  (launch
    [agents (lambda () '((chai . "Chai")))]
    [offered %offered]
    [unheld (lambda (agent) #f)]
    [start (lambda (agent folder access)
             (let ([s (chai/client:start (without-slash folder))])
               (when (eq? access 'read-only) (chai/client:hold-to! s %reading-tools))
               s))]
    [ready! chai/client:begin!]
    [send! (lambda (s text) (chai/client:send! s text #f '() text) #t)]
    [goes-on? (lambda (s) (chai/records:log-waits? (%log s)))]
    [reopen (lambda (agent session folder) (chai/client:open session (without-slash folder) ""))]
    [read! chai/client:read!])
  (tree
    [nodes %nodes]
    [items-at (lambda (s id) (chai/records:log-items-at (%log s) id))]
    [node-of (lambda (s item) (chai/records:item-node item))]
    [send-from! %send-from!]
    [label! %label!])
  (status
    [fields %fields]
    [doing %doing]
    [last-turn %last-turn]
    [subagents %subagent-facts]
    [subagent %subagent]
    [above %above]
    [trouble %trouble]))

(commands:define-command (open [new? (and (commands:prefix-argument) #t)])
  "Shows the chat with Chai used last in the current buffer's project, point in its prompt, starting one when there is none; with C-u, always a new one."
  (chat/conversation:open! source new?))

;;; Those that work without a chat, in the agents list

(define (%show-unshown! id)
  (let ([s (chai/client:session id)])
    (and s (begin (chat/conversation:show! (chai/client:show! s)) #t))))

(agents:define-source %unshown
  (open %show-unshown!)
  (answer (lambda (id question value) (%answer-unshown! id question value)))
  (stop (lambda (id) (let ([s (chai/client:session id)]) (when s (chai/client:stop! s))))))

(define (%answer-unshown! id question value)
  (let ([s (chai/client:session id)])
    (when s
      (let ([q (find (lambda (q) (equal? (%question-id q) question)) (%waiting s))])
        (when q (%answer! s q value))))))

(define %told (make-hashtable string-hash string=?))

(define (%unshown-facts s)
  (agents:facts
    [title (%title s)]
    [program "Chai"]
    [folder (chai/client:session-folder s)]
    [activity (agents:activity working)]
    [doing (%doing s)]
    [questions (map (lambda (q)
                      (agents:question (%question-id q) (%question-text q)
                        (map (lambda (c i) (ask:option (number->string i) c c)) (%question-choices q)
                             (map add1 (iota (length (%question-choices q)))))))
                    (%waiting s))]
    [endable? #f]))

(define (%tell-unshown!)
  (let ([unshown (chai/client:unshown)])
    (vector-for-each
      (lambda (id)
        (let ([s (chai/client:session id)])
          (unless (memq s unshown)
            (hashtable-delete! %told id)
            (agents:gone! %unshown id (and (not (chai/client:session-chat? s)) (%turn s))))))
      (hashtable-keys %told))
    (for-each
      (lambda (s)
        (hashtable-set! %told (chai/client:session-id s) #t)
        (agents:tell! %unshown (chai/client:session-id s) (%unshown-facts s)))
      unshown)))

;;; What the connection tells

(define (%redraw! s)
  (let up ([x s])
    (when x
      (when (chai/client:session-chat? x) (chat/conversation:changed! x))
      (up (chai/client:session-parent x)))))

(define (%session-changed s)
  (%redraw! s)
  (%tell-unshown!))

(define (%all-changed)
  (for-each chat/conversation:changed! (chai/client:chats))
  (%tell-unshown!))

(define (%file-changed s path)
  (let up ([x s])
    (when x
      (if (chai/client:session-chat? x)
          (chat/conversation:files-edited! x (list path))
          (up (chai/client:session-parent x))))))

(define (%noticed text) (ask:message (string-append "Chai: " text)))

(define (%not-set s why)
  (if (chai/client:session-chat? s)
      (chat/conversation:add-notice! (chat/source:entry-of s) s (chat/source:level warning) (string-append "Not set: " why))
      (%noticed why)))

(tables:set! tool-drawings "edit" chai/drawing:edit-drawing)
(tables:set! tool-drawings "write" chai/drawing:write-drawing)
(tables:set! tool-drawings "read" chai/drawing:result-drawing)
(tables:set! tool-drawings "bash" chai/drawing:command-drawing)
(tables:set! tool-drawings "grep" chai/drawing:result-drawing)
(tables:set! tool-drawings "find" chai/drawing:result-drawing)
(tables:set! tool-drawings "subagent" chai/drawing:agent-drawing)
(tables:set! tool-drawings "web_search" chai/drawing:result-drawing)
(tables:set! tool-drawings "fetch" chai/drawing:result-drawing)
(tables:set! tool-drawings "recall" chai/drawing:result-drawing)

(tables:set! commands:command-modes restart (list mode))
(tables:set! commands:command-modes accounts #t)
(tables:set! commands:command-modes open #t)

(hooks:add! chai/client:session-changed %session-changed)
(hooks:add! chai/client:listed %all-changed)
(hooks:add! chai/client:connection-changed %all-changed)
(hooks:add! chai/client:models-changed %all-changed)
(hooks:add! chai/client:file-changed %file-changed)
(hooks:add! chai/client:noticed %noticed)
(hooks:add! chai/client:not-set %not-set)
(hooks:add! chai/client:given-back %given-back)

(%tell-unshown!)
