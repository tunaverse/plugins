#!tuna
(plugin (chat branches))
(import (agents) (ask) (minibuffer) (hooks) (views) (layout) (ui) (commands) (options) (tables) (saved)
        (chat source) (chat rows) (chat looking) (chat moves) (chat drawing) (chat pictures) (chat conversation) (chat text))

(define %self (current-owner))

(define-enumeration summary-choice (ask always-ask never always) %summary-choices)

(define (%summary-choice? v) (and (symbol? v) (enum-set-member? v (enum-set-universe (%summary-choices)))))

(options:define-option summary (summary-choice ask) %summary-choice?
  "Whether a branch is summarised for the agent when it is left: ask, once finished work is left; always-ask; never; or always. A choice made in the question or the chat's menu wins.")

(saved:define-saved %summary-chosen #f (lambda (v) (or (not v) (%summary-choice? v))))

(define (%summary-now) (or (%summary-chosen) (summary)))

(define (%here who)
  (let* ([c (chat/conversation:current-conversation who)] [entry (chat/source:entry-of c)])
    (unless (chat/source:tree-nodes (cdr entry))
      (error who (string-append (chat/source:title entry c) " has no tree of its conversation")))
    (values entry c)))

(define (%node-id-at entry c item)
  (or ((chat/source:tree-node-of (cdr entry)) c item)
      (error 'chat/branches "this message is not saved yet")))

;; While a move stands, what it began from must stay, so whatever would
;; change the place, the session or the agent's turn asks here first.
(define (check-free who entry c)
  (let ([m (chat/moves:move-of c)])
    (when m
      (error who
        (cond
          [(eq? (chat/moves:move-state m) (chat/moves:state waiting)) "a message from before waits until the agent tells its conversation; C-c C-k gives it back"]
          [(chat/moves:move-content m) "a message is on its way; C-c C-k stops it"]
          [else "a move is under way; C-c C-k stops it"]))))
  (chat/looking:settle-passing! entry c))

(define (%tree-of entry c) (or (chat/looking:tree c) (chat/looking:read-tree! entry c)))

(define (%same-place? t a b) (equal? (chat/rows:standing t a) (chat/rows:standing t b)))

;; Drawn at once, since point goes to a message that may be new.
(define (%redraw! entry c) (chat/conversation:rewrite! entry c (chat/conversation:buffer-of entry c)))

(define (%views-of b) (filter (lambda (v) (eq? (views:buffer v) b)) (layout:views)))

;;; Looking

(define (go-to-message! entry c id)
  (let* ([b (chat/conversation:buffer-of entry c)] [item (chat/conversation:item-of-node entry c id)]
         [at (and item (chat/conversation:item-start entry c b item))])
    (when at
      (for-each (lambda (v) (views:set-point! v (fx+ at 1))) (%views-of b)))
    at))

(define (go-to-end! entry c)
  (let ([b (chat/conversation:buffer-of entry c)])
    (for-each (lambda (v) (views:set-point! v (chat/conversation:buffer-prompt-end b))) (%views-of b))))

(define (%show-place! entry c id)
  (let* ([t (%tree-of entry c)] [end (chat/rows:newest t id)]
         [items (and (not (chat/rows:current? t id)) ((chat/source:tree-items-at (cdr entry)) c end))])
    (check-free 'chat/branches entry c)
    (chat/conversation:leave-place! entry c)
    (when items (chat/looking:look! entry c (chat/looking:look end #f (chat/rows:current t) items)))
    (%redraw! entry c)))

;; WANTED? is asked again once the agent has answered, since point may
;; have gone on. A move goes from the place shown, which stays.
(define (show-in-passing! entry c id wanted?)
  (let* ([t (%tree-of entry c)] [l (chat/looking:look-of c)] [end (and id (not (chat/rows:current? t id)) (chat/rows:newest t id))])
    (unless (and l (chat/looking:look-passing? l) (equal? (chat/looking:look-place l) end))
      (let ([items (and end ((chat/source:tree-items-at (cdr entry)) c end))])
        (when (and (wanted?) (not (chat/moves:move-of c)))
          (chat/looking:show-in-passing! c end (chat/rows:current t) items)
          (%redraw! entry c))))))

(define (%step-version! who n)
  (let-values ([(entry c) (%here who)])
    (check-free who entry c)
    (let*-values ([(v position) (chat/conversation:place)] [(item) (values (chat/conversation:own-message-at entry c position))])
      (unless item (error who "no message of yours is at point"))
      (let* ([t (%tree-of entry c)] [id (%node-id-at entry c item)] [all (list->vector (chat/rows:versions t id))]
             [at (let loop ([i 0]) (cond [(fx= i (vector-length all)) #f] [(string=? (vector-ref all i) id) i] [else (loop (fx+ i 1))]))]
             [next (and at (fx+ at n))])
        (unless (and next (fx<= 0 next (fx- (vector-length all) 1)))
          (error who (if (fx< n 0) "no earlier version" "no later version")))
        (%show-place! entry c (vector-ref all next))
        (go-to-message! entry c (vector-ref all next))))))

(commands:define-command (earlier-version)
  "Shows the version before of your message at or before point, with what followed it; the agent stays where it is."
  (%step-version! 'chat/branches:earlier-version -1))

(commands:define-command (later-version)
  "Shows the version after of your message at or before point, with what followed it; the agent stays where it is."
  (%step-version! 'chat/branches:later-version 1))

(commands:define-command (back)
  "Shows the conversation where the agent is, and gives the prompt back what was in it before an edit."
  (let-values ([(entry c) (%here 'chat/branches:back)])
    (check-free 'chat/branches:back entry c)
    (unless (chat/looking:look-of c) (error 'chat/branches:back "the chat shows where the agent is"))
    (chat/conversation:leave-place! entry c)
    (%redraw! entry c)))

;;; Editing

(define (message-text entry c item)
  (let ([text (chat/source:transcript-text (cdr entry))]) (or (and text (text item)) "")))

(define (%message-pictures entry c item)
  (let ([pictures (chat/source:transcript-pictures (cdr entry))]) (if pictures (pictures c item) '())))

(define (edit! who entry c id)
  (check-free who entry c)
  (let* ([t (chat/looking:read-tree! entry c)] [n (chat/rows:node-of t id)])
    (unless (and n (eq? (chat/source:node-kind-of n) (chat/source:node-kind message)))
      (error who "only a message of yours can be edited"))
    (let* ([items ((chat/source:tree-items-at (cdr entry)) c id)]
           [said (find (lambda (i) (equal? ((chat/source:tree-node-of (cdr entry)) c i) id)) items)]
           [given (chat/pictures:content (message-text entry c said) (%message-pictures entry c said))])
      (check-free who entry c)
      (chat/conversation:leave-place! entry c)
      (let ([b (chat/conversation:buffer-of entry c)])
        (chat/looking:look! entry c
          (chat/looking:look id (chat/looking:edit given (chat/conversation:prompt-content b)) (chat/rows:current t)
            (chat/looking:items-before entry c items id)))
        (chat/conversation:set-prompt-content! b given)
        (%redraw! entry c)
        (go-to-end! entry c)))))

(define (%check-edits who)
  (let* ([c (chat/conversation:current-conversation who)] [entry (chat/source:entry-of c)] [s (cdr entry)])
    (unless (chat/source:tree-nodes s)
      (error who
        (string-append (chat/source:title entry c) " cannot take back what was said"
          (cond
            [(chat/source:session-fork! s) "; f goes on before this message in a new chat"]
            [(chat/source:session-fork-here! s) "; f goes on before this message in a copy"]
            [else ""]))))))

(commands:define-command (edit)
  "Puts your message at or before point in the prompt, to say it again in other words; what was said stays as another version."
  (%check-edits 'chat/branches:edit)
  (let*-values ([(entry c) (%here 'chat/branches:edit)] [(v position) (chat/conversation:place)]
                [(item) (values (chat/conversation:own-message-at entry c position))])
    (unless item (error 'chat/branches:edit "no message of yours is at point"))
    (edit! 'chat/branches:edit entry c (%node-id-at entry c item))))

;;; Going there

(define (%read-summary)
  (let* ([none (ask:option "n" "no summary" 'none)]
         [answer (ask:multiple-choice "Summarise the branch you leave? "
                   (list none (ask:option "s" "summarise" 'plain) (ask:option "i" "instructions first" 'instructions) (ask:option "N" "Never ask" 'never))
                   none)])
    (case answer
      [(plain) #t]
      [(instructions) (let ([text (trimmed (ask:line "What should the summary mind? "))]) (if (string=? text "") #t text))]
      [(never) (saved:set! %summary-chosen (summary-choice never)) #f]
      [else #f])))

(define (%summary-for t from place)
  (let ([choice (%summary-now)] [left? (not (%same-place? t from place))])
    (cond
      [(or (not left?) (eq? choice (summary-choice never))) #f]
      [(eq? choice (summary-choice always)) #t]
      [(or (eq? choice (summary-choice always-ask)) (chat/rows:leaves-finished-turn? t from place)) (%read-summary)]
      [else #f])))

(define (%check-place who t place edits?)
  (let ([n (chat/rows:node-of t place)])
    (unless n (error who "the conversation has no such place any more"))
    (when (and (not edits?) (eq? (chat/source:node-kind-of n) (chat/source:node-kind message)))
      (error who "this branch ends with a message of yours that has no answer; e edits it"))))

(define (%went-on-text entry c)
  (string-append (chat/source:title entry c) " has gone on where it is since you came here. Do it again to go on from here all the same, or Back shows what is new."))

(define (%not-sent content text) (if content (string-append "Nothing was sent. " text) text))

(define (%give-back! entry c m text)
  (chat/conversation:conclude! entry c m (chat/conversation:outcome refused) (chat/source:level warning) (and text (%not-sent (chat/moves:move-content m) text))))

(define (%refusal entry c e) (string-append (chat/source:title entry c) " refused: " (condition-message e)))

;; A quit, a stop or a fault gives the content back as a refusal does.
(define (%guarded entry c m step)
  (guard (e [(chat/source:refused-after-move? e)
             (chat/conversation:conclude! entry c m (chat/conversation:outcome moved) (chat/source:level warning)
               (string-append (chat/source:title entry c) " is at this place, but did not take what you sent: " (condition-message e)))]
            [(chat/conversation:refused? entry e)
             (%give-back! entry c m (and (not (chat/moves:move-stopped? m)) (%refusal entry c e)))
             (%look-for-news! entry c m)]
            [else (%give-back! entry c m #f) (raise e)])
    (step)))

;; The agent may have refused since something was said there meanwhile. It
;; may also not answer, so the content is back before it is asked.
(define (%look-for-news! entry c m)
  (spawn-task
    (lambda (restore)
      (when (and (chat/moves:move-from m) (chat/source:live? entry c))
        (guard (e [(chat/conversation:refused? entry e) (void)])
          (let ([t (chat/looking:read-tree! entry c)])
            (unless (or (chat/moves:move-of c) (%same-place? t (chat/moves:move-from m) (chat/rows:current t)))
              (when (chat/looking:look-of c) (chat/looking:set-from! entry c (chat/rows:current t)))
              (chat/conversation:add-notice! entry c (chat/source:level warning) (%went-on-text entry c)))))))))

;; CONTENT is #f to move alone; TAKE! takes it from the prompt, before
;; anything here pauses. Nothing is asked of the agent until every
;; question has its answer.
(define (go! who entry c place content take!)
  (check-free who entry c)
  (let* ([l (chat/looking:look-of c)] [m (chat/moves:begin! entry c place content)])
    (take!)
    (%guarded entry c m
      (lambda ()
        (let* ([t (chat/looking:read-tree! entry c)] [from (if l (chat/looking:look-from l) (chat/rows:current t))]
               [working? (chat/conversation:agent-working? entry c)])
          (%check-place who t place (and l (chat/looking:look-edit l) content))
          (chat/moves:set-from! entry m (chat/rows:current t))
          (cond
            [(and (not working?) from (chat/rows:node-of t from) (not (%same-place? t from (chat/rows:current t))))
             (when l (chat/looking:set-from! entry c (chat/rows:current t)))
             (%give-back! entry c m (%went-on-text entry c))
             #f]
            [(or (not working?)
                 (ask:y-or-n? (string-append (chat/source:title entry c) " is working where it is; stop it and go on from here? ")))
             (let ([summary (%summary-for t (chat/rows:current t) place)])
               (spawn-task (lambda (restore) (%guarded entry c m (lambda () (%move! entry c m summary working?)))))
               #t)]
            [else (%give-back! entry c m #f) #f]))))))

(define (%move! entry c m summary stop?)
  (unless (chat/source:live? entry c) (chat/source:refuse "its chat was closed"))
  (when stop?
    (chat/moves:go-on! entry c m (chat/moves:state stopping) #f)
    (chat/conversation:cancel-turn! c)
    (chat/conversation:await-rest! c)
    (chat/moves:set-from! entry m (chat/rows:current (chat/looking:read-tree! entry c))))
  (chat/moves:go-on! entry c m (chat/moves:state moving) (and summary #t))
  ((chat/source:tree-send-from! (cdr entry)) c (chat/moves:move-place m) (chat/moves:move-content m) summary (chat/moves:move-from m))
  (let ([mine? (eq? (chat/moves:move-of c) m)])
    (chat/conversation:conclude! entry c m (chat/conversation:outcome done) #f #f)
    (when mine?
      ;; The stop came before there was a turn to stop.
      (when (and (chat/moves:move-stopped? m) (chat/moves:move-content m))
        (guard (e [(chat/conversation:refused? entry e) (void)]) (chat/conversation:cancel-turn! c)))
      (chat/looking:read-tree! entry c)
      (unless (chat/moves:move-content m)
        (%redraw! entry c)
        (go-to-end! entry c)))))

(define (send-from-place! who entry c content take!)
  (go! who entry c (chat/looking:look-place (chat/looking:look-of c)) content take!))

;; An agent that has not said yet that it rests may still be at the move.
(define (%settle-waiting! c)
  (let* ([entry (chat/source:entry-of c)] [m (and entry (chat/moves:move-of c))])
    (when (and m (eq? (chat/moves:move-state m) (chat/moves:state waiting))
               (eq? ((chat/source:session-state (cdr entry)) c) (agents:activity idle)))
      (let* ([t (chat/looking:tree c)] [from (chat/moves:move-from m)] [place (chat/moves:move-place m)])
        (define (conclude! result text) (chat/conversation:conclude! entry c m result (chat/source:level warning) text))
        (cond
          [(and from (chat/rows:said-since? t from place (chat/source:content-text (chat/moves:move-content m)))) (conclude! (chat/conversation:outcome done) #f)]
          [(and from (not (%same-place? t from (chat/rows:current t))) (chat/rows:at-place? t place))
           (conclude! (chat/conversation:outcome moved) (string-append chat/conversation:not-sure " " (chat/source:title entry c) " is at the place it was meant for."))]
          [else (conclude! (chat/conversation:outcome refused) chat/conversation:not-sure)])))))

(define (go-on-from! who entry c id)
  (let* ([t (chat/looking:read-tree! entry c)] [id (chat/rows:last-result t id)])
    (cond
      [(%same-place? t id (chat/rows:current t))
       (check-free who entry c)
       (chat/conversation:leave-place! entry c)
       (ask:message "You are here")
       #t]
      [else (go! who entry c id #f void)])))

(commands:define-command (go-on)
  "Takes the agent to the end of the branch shown or, on the branch it is on, to the reply at point, to go on from there; your message at point is edited."
  (let*-values ([(entry c) (%here 'chat/branches:go-on)] [(l) (begin (check-free 'chat/branches:go-on entry c) (chat/looking:look-of c))])
    (cond
      [(and l (chat/looking:look-edit l)) (error 'chat/branches:go-on "send the message you edit, or go back first")]
      [l (go-on-from! 'chat/branches:go-on entry c (chat/looking:look-place l))]
      [else
       (let*-values ([(v position) (chat/conversation:place)] [(item) (values (chat/conversation:item-at entry c (chat/conversation:buffer-of entry c) position))])
         (unless item (error 'chat/branches:go-on "nothing said is at point"))
         (let* ([id (%node-id-at entry c item)] [n (chat/rows:node-of (%tree-of entry c) id)])
           (if (and n (eq? (chat/source:node-kind-of n) (chat/source:node-kind message)))
               (edit! 'chat/branches:go-on entry c id)
               (go-on-from! 'chat/branches:go-on entry c id))))])))

;;; Labels

;; The old label is typed text and not a default, which an empty answer
;; would take.
(define (%read-label old)
  (minibuffer:call-with-setup (lambda (p) (when old (minibuffer:set-input! p old)))
    (lambda () (minibuffer:read "Label (empty for none): " #f))))

(define (label-node! entry c id)
  (let* ([n (chat/rows:node-of (%tree-of entry c) id)]
         [text (trimmed (%read-label (and n (chat/source:node-label n))))])
    ((chat/source:tree-label! (cdr entry)) c id (and (not (string=? text "")) text))
    (chat/looking:read-tree! entry c)))

(commands:define-command (label)
  "Reads a label for the message at point or, in the prompt, for where the conversation stands; an empty one removes it."
  (let*-values ([(entry c) (%here 'chat/branches:label)] [(v position) (chat/conversation:place)]
                [(item) (values (chat/conversation:item-at entry c (chat/conversation:buffer-of entry c) position))])
    (let ([id (if item (%node-id-at entry c item) (let ([t (%tree-of entry c)]) (chat/rows:standing t (chat/rows:current t))))])
      (unless id (error 'chat/branches:label "nothing is said yet"))
      (label-node! entry c id))))

;;; The question about a summary, in the menu

(define (summary-text)
  (string-append "Summary of a branch left ("
    (case (%summary-now) [(ask) "asked when finished work is left"] [(always-ask) "always asked"] [(never) "never"] [else "always made"])
    ")"))

(commands:define-command (step-summary)
  "Changes what becomes of a branch that is left: asked about when finished work is left, always asked about, never summarised, always summarised."
  (saved:set! %summary-chosen
    (case (%summary-now)
      [(ask) (summary-choice always-ask)]
      [(always-ask) (summary-choice never)]
      [(never) (summary-choice always)]
      [else (summary-choice ask)])))

;;; The line above the prompt

(ui:define-button %go-on-button go-on)
(ui:define-button %back-button back)

(define (%move-words title m)
  (let ([message? (chat/moves:move-content m)])
    (case (chat/moves:move-state m)
      [(asking) (if message? "Your message is about to go from here…" "About to go there…")]
      [(stopping) (string-append "Stopping " title "…")]
      [(moving) (if (chat/moves:move-summary? m) "Summarising what you leave…" "Going there…")]
      [else "A message from before waits until the agent tells its conversation; C-c C-k gives it back"])))

(define (%place-line c)
  (let* ([l (chat/looking:look-of c)] [e (and l (chat/looking:look-edit l))] [under (and l (chat/looking:look-under l))] [entry (chat/source:entry-of c)]
         [title (chat/source:title entry c)] [m (chat/moves:move-of c)])
    (define (line words . buttons)
      (apply chat/drawing:place '((key . place)) words (append (apply append (map (lambda (b) (list " " b)) buttons)) '("\n"))))
    (cond
      [m (line (%move-words title m))]
      [(not l) #f]
      [(and under (chat/looking:look-edit under)) (line "Looking about, the message you edit kept")]
      [(not (chat/looking:look-place l)) #f]
      [else
       (let ([words (joined
                      (filter values
                        (list (if e "Editing what you said" "Another branch")
                              (and (not (chat/looking:look-items l)) (string-append "shown once " title " tells its conversation"))
                              (cond
                                [(pair? (chat/conversation:questions-of entry c)) (string-append title " asks on the branch it is on")]
                                [(chat/conversation:agent-working? entry c) (string-append title " is working on the branch it is on")]
                                [else #f])))
                      " · ")])
         (if e
             (line words (%back-button '() "Back"))
             (line words (%go-on-button '() "Go on from here") (%back-button '() "Back"))))])))


(define (%tree-read c)
  (when (chat/moves:move-of c)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%settle-waiting! c)))))))

(tables:set! chat/conversation:above-prompt 'place %place-line)
(hooks:add! chat/looking:tree-read %tree-read)
