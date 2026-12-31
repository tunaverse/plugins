#!tuna
(plugin acp)
(import (agents) (agents launchers) (browse-url) (completion) (layout) (keys) (commands) (modes) (faces) (jsonrpc) (web) (hooks) (options) (tables) (saved)
        (chat) (chat source) (chat conversation) (chat drawing) (chat pictures) (chat text) (acp client) (acp drawing))

(options:define-option agent acp/client:claude symbol? "The agent a new chat starts, a name in acp/client:agents.")

(saved:define-saved prompt-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved drafts '() chat/source:drafts?)

(tables:define-table keymap "Keys anywhere in an ACP chat.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Agent") (keymap keymap) (hook %mode-hook) (plugin-only #t))

(define (%title s) (acp/client:agent-title (if s (acp/client:session-agent s) (agent))))

;; A session the agent never made has no id to load again.
(define (%trouble s)
  (and (eq? (acp/client:session-activity s) (acp/client:activity exited)) (acp/client:session-id s) (memq s (acp/client:sessions))
       (chat/source:trouble #f (string-append "Restart " (%title s)) (lambda () (acp/client:restart! s)))))

(define %said (make-weak-eq-hashtable))

(define (%said-of content)
  (let ([pictures (chat/source:content-pictures content)])
    (if (null? pictures)
        content
        (let ([v (acp/client:said (chat/source:content-text content) (map (lambda (i) (acp/client:image (car i) (cdr i))) (chat/pictures:encoded pictures)))])
          (hashtable-set! %said v content)
          v))))

(define (%content-of v) (if (string? v) v (hashtable-ref %said v (acp/client:said-text v))))

(define (%giving-back take!) (lambda (s) (map %content-of (take! s))))

(define (%takes-pictures s pictures) (or (acp/client:session-takes-images? s) (string-append (%title s) " takes no images")))

(define (%pictures-of s x)
  (let ([item (acp/drawing:item-of x)])
    (if (acp/client:user-message? item) (map (lambda (i) (chat/pictures:from-base64 (acp/client:image-data i))) (acp/client:user-message-images item)) '())))

;; An agent that has not started takes no text yet, whatever the text is
;; to be then.
(define (%queue s)
  (let-values ([(steering follow-ups) (acp/client:session-queue s)])
    (let ([starting? (eq? (acp/client:session-activity s) (acp/client:activity starting))])
      (define (queued-as delivery)
        (lambda (v) (chat/source:queued (if starting? (chat/source:delivery held) delivery) (%content-of v))))
      (append (map (queued-as (chat/source:delivery next-step)) steering) (map (queued-as (chat/source:delivery turn-end)) follow-ups)))))

(define (%location s x part-key)
  (let ([item (acp/drawing:item-of x)])
    (and (acp/client:tool-call? item) (pair? (acp/client:tool-call-locations item))
         (let ([l (car (acp/client:tool-call-locations item))])
           (cons (car l) (or (cdr l) 1))))))

;; An answer is drawn in the buffer, which holds plain data only, so it
;; carries its option's place among the permission's options.
(define (%answer! s q value)
  (let ([asker (acp/client:question-session q)])
    (cond
      [(acp/client:permission? q) (acp/client:answer-permission! asker q (list-ref (acp/client:permission-options q) value))]
      [(eq? value 'decline) (acp/client:answer-form! asker q #f)]
      [(acp/client:visit? q)
       (browse-url:open (acp/client:visit-url q))
       (acp/client:answer-form! asker q '())]
      [else (acp/client:answer-form! asker q (%form-content q (if (list? value) value '())))])))

;; What JSON writes of a number, and no more: string->number takes #xff.
(define (%decimal? s)
  (let ([n (string-length s)])
    (define (digits i) (let loop ([j i]) (if (and (fx< j n) (char<=? #\0 (string-ref s j) #\9)) (loop (fx+ j 1)) (and (fx> j i) j))))
    (define (at? i . chars) (and (fx< i n) (memv (string-ref s i) chars)))
    (let* ([i (digits (if (at? 0 #\-) 1 0))] [i (and i (if (at? i #\.) (digits (fx+ i 1)) i))]
           [i (and i (if (at? i #\e #\E) (digits (if (at? (fx+ i 1) #\+ #\-) (fx+ i 2) (fx+ i 1))) i))])
      (eqv? i n))))

(define (%number-in f words)
  (let ([n (and (%decimal? words) (string->number words))])
    (cond
      [(not n) (error 'chat/questions:answer (string-append "not a number: " words))]
      [(and (flonum? n) (infinite? n)) (error 'chat/questions:answer (string-append "too large a number: " words))]
      [(and (eq? (acp/client:field-kind-of f) (acp/client:field-kind integer)) (not (and (integer? n) (exact? n))))
       (error 'chat/questions:answer (string-append "not a whole number: " words))]
      [(or (integer? n) (flonum? n)) n]
      [else (inexact n)])))

(define (%field-content f answer)
  (let ([kind (acp/client:field-kind-of f)] [name (acp/client:field-name f)] [picks (if answer (cadr answer) '())] [words (if answer (caddr answer) "")])
    (append
      (cond
        ;; None is an answer to several, but of Claude's own questions, which
        ;; have a field for other words, it is none.
        [(null? picks)
         (if (and (eq? kind (acp/client:field-kind several)) (or (acp/client:field-begins? f) (not (acp/client:field-companion f)))) (list (cons name '#())) '())]
        [(eq? kind (acp/client:field-kind several)) (list (cons name (list->vector picks)))]
        [else (list (cons name (car picks)))])
      (cond
        [(string=? words "") (if (and (eq? kind (acp/client:field-kind text)) (acp/client:field-begins? f)) (list (cons name "")) '())]
        [(memq kind (list (acp/client:field-kind number) (acp/client:field-kind integer))) (list (cons name (%number-in f words)))]
        [else (list (cons (or (acp/client:field-companion f) name) words))]))))

(define (%form-content q answers)
  (let* ([fields (acp/client:form-fields q)]
         [content (apply append (map (lambda (f) (%field-content f (assoc (acp/client:field-name f) answers))) fields))]
         [missing (find (lambda (f) (and (acp/client:field-required? f) (not (assoc (acp/client:field-name f) content)))) fields)])
    (when missing
      (error 'chat/questions:answer (string-append (or (acp/client:field-title missing) (acp/client:field-name missing)) " has no answer yet")))
    (when (and (null? content) (pair? fields))
      (error 'chat/questions:answer "nothing is answered yet; Decline goes on without"))
    content))

(define (%cancel-question! s q) (acp/client:cancel-question! (acp/client:question-session q) q))

(define (%activity-text s)
  (let ([activity (acp/client:session-activity s)])
    (cond
      [(eq? (acp/client:agent-login (acp/client:session-agent s)) (acp/client:login logged-out)) "logged out"]
      [(eq? activity (acp/client:activity working))
       (let ([running (filter (lambda (i) (and (acp/client:tool-call? i) (eq? (acp/client:tool-call-status i) (acp/client:tool-status running))))
                              (acp/client:session-transcript s))])
         (if (or (null? running) (eq? (acp/client:tool-call-kind (car (last-pair running))) (acp/client:tool-kind other)))
             "working"
             (let ([kind (symbol->string (acp/client:tool-call-kind (car (last-pair running))))])
               (string-append "running " (string (char-upcase (string-ref kind 0))) (substring kind 1 (string-length kind))))))]
      [(eq? activity (acp/client:activity idle)) (chat/conversation:idle-text s)]
      [else (symbol->string activity)])))

(define (%state s)
  (let ([activity (acp/client:session-activity s)])
    (cond
      [(eq? activity (acp/client:activity starting)) (agents:activity starting)]
      [(eq? activity (acp/client:activity exited)) (agents:activity stopped)]
      [(eq? activity (acp/client:activity idle)) (agents:activity idle)]
      [(eq? activity (acp/client:activity unknown)) (agents:activity unknown)]
      [else (agents:activity working)])))

(define (%last-item s of-kind?)
  (let loop ([items (acp/client:session-transcript s)] [last #f])
    (if (null? items) last (loop (cdr items) (if (of-kind? (car items)) (car items) last)))))

(define (%unfinished? item)
  (and (acp/client:tool-call? item) (memq (acp/client:tool-call-status item) (list (acp/client:tool-status pending) (acp/client:tool-status running)))))

(define (%doing s)
  (let ([call (%last-item s %unfinished?)])
    (and call (chat/drawing:subject-text (acp/drawing:header-subject s call)))))

(define (%last-turn s)
  (let ([stop (acp/client:session-last-stop s)] [ended (acp/client:session-stopped-at s)])
    (define (failed message) (agents:turn (agents:outcome failed) ended message))
    (cond
      [(not ended) #f]
      [(eq? stop (acp/client:stop end-turn))
       (let ([reply (%last-item s acp/client:reply?)])
         (agents:turn (agents:outcome finished) ended (and reply (chat/drawing:plain-first-line (acp/client:reply-text reply)))))]
      [(eq? stop (acp/client:stop cancelled)) (agents:turn (agents:outcome cancelled) ended)]
      [(eq? stop (acp/client:stop refusal)) (failed "The model refused")]
      [(eq? stop (acp/client:stop error))
       (let ([notice (%last-item s acp/client:notice?)]) (failed (and notice (acp/client:notice-text notice))))]
      [(eq? stop (acp/client:stop interrupted)) (failed "Tuna ended in the middle of its turn")]
      [else (failed "The turn was cut short")])))

(define (%subagents s question-for)
  (map (lambda (c)
         (cons (acp/client:session-id c)
           (agents:facts
             [title (acp/client:session-title c)]
             [program "Subagent"]
             [folder (acp/client:session-directory c)]
             [activity (%state c)]
             [doing (%doing c)]
             [questions (map question-for (acp/client:session-questions c))]
             [turn (%last-turn c)]
             [subagents (%subagents c question-for)])))
       (acp/client:session-subagents s)))

;; A subagent is a session with its own transcript, shown as a chat that
;; takes nothing.
(define (%subagent-view s keys)
  (if (null? keys)
      s
      (let ([c (acp/client:session-subagent s (car keys))])
        (and c (%subagent-view c (cdr keys))))))

(define (%chat-of s) (if (acp/client:session-parent s) (%chat-of (acp/client:session-parent s)) s))

;; A read reports where it read too, so only a call that changes files
;; names its locations as edited: a read's would warn of an unsaved
;; buffer the agent never touched.
(define (%tool-call-ended s call)
  (when (eq? (acp/client:tool-call-status call) (acp/client:tool-status done))
    (let ([paths (append (map acp/client:diff-path (acp/drawing:diffs call))
                         (if (memq (acp/client:tool-call-kind call) (list (acp/client:tool-kind edit) (acp/client:tool-kind delete) (acp/client:tool-kind move)))
                             (map car (acp/client:tool-call-locations call))
                             '()))])
      (chat/conversation:files-edited! (%chat-of s)
        (fold-right (lambda (path acc) (if (member path acc) acc (cons path acc)))
                    '()
                    (map (lambda (path) (absolute-path (acp/client:session-directory s) path)) (filter (lambda (path) (not (string=? path ""))) paths)))))))

(define (fields s)
  (let ([usage (acp/client:session-usage s)] [mode (acp/client:session-mode s)] [model (acp/client:session-model s)])
    (list (%title s)
          (and model (acp/client:config-option-value-name model))
          (and mode (acp/client:mode-name mode))
          (%activity-text s)
          (and usage (chat/drawing:share-text (/ (acp/client:usage-used usage) (acp/client:usage-size usage))))
          (and usage (acp/client:usage-cost usage) (chat/drawing:cost-text (acp/client:usage-cost usage))))))

(define (commands s)
  (map (lambda (c) (chat/source:slash-command (acp/client:slash-command-name c) (acp/client:slash-command-description c)))
       (acp/client:session-commands s)))

(define (%option-setting s o)
  (let ([model? (eq? o (acp/client:session-model s))])
    (chat/source:setting
      [id (if model? 'model (acp/client:config-option-id o))] [label (if model? "Model" (acp/client:config-option-name o))] [key (and model? "m")]
      [value (acp/client:config-option-value o)] [now (acp/client:config-option-value-name o)]
      [choices (lambda ()
                 (map (lambda (c) (chat/source:choice (acp/client:config-choice-name c) (acp/client:config-choice-value c) (acp/client:config-choice-description c)))
                      (acp/client:config-option-choices o)))]
      [set! (lambda (v) (acp/client:set-config-option! s o v))])))

(define (settings s)
  (let ([modes (acp/client:session-modes s)] [mode (acp/client:session-mode s)])
    (append
      (map (lambda (o) (%option-setting s o))
           (remp (lambda (o) (and (pair? modes) (acp/client:config-option-of-modes? o))) (acp/client:session-config-options s)))
      (if (null? modes)
          '()
          (list
            (chat/source:setting
              [id 'mode] [label "Mode"] [key "M"]
              [value mode] [now (and mode (acp/client:mode-name mode))]
              [choices (lambda () (map (lambda (m) (chat/source:choice (acp/client:mode-name m) m (acp/client:mode-description m))) modes))]
              [set! (lambda (m) (acp/client:set-mode! s m))]))))))

(commands:define-command (show-events)
  "Shows the events log of the chat's agent in another view."
  (let ([s (chat/conversation:current)])
    (unless (acp/client:session? s)
      (error 'acp:show-events "not in an agent chat"))
    (let ([connection (acp/client:session-connection s)])
      (unless connection
        (error 'acp:show-events (string-append (%title s) " has exited")))
      (layout:display-buffer (jsonrpc:events-buffer connection))
      (void))))

(define (actions s)
  (append
    (if (null? (acp/client:session-modes s))
        '()
        (list (chat/source:action [group "Agent"] [label "Next mode"] [key "a"] [command chat:cycle-mode] [stays? #t])))
    (list (chat/source:action [group "Agent"] [label "Events log"] [key "e"] [command show-events]))))

(define (%teller tell!)
  (lambda (s content)
    (when (eq? (acp/client:session-activity s) (acp/client:activity exited))
      (let ([keys (keys:where-is (web:current-client) chat:retry)])
        (chat/source:refuse (string-append (%title s) " has exited; restart with " (if (pair? keys) (car keys) "M-x chat:retry")))))
    (tell! s (%said-of content))))

(define (%send-now! s v)
  (unless (acp/client:session-steers? s)
    (chat/source:refuse (string-append (%title s) " takes no text into a running turn")))
  (acp/client:send-now! s v))

(define (%fork! s message)
  (let ([content (chat/pictures:content (acp/client:user-message-text message) (%pictures-of s message))]) (values (acp/client:fork! s message) content)))

(define (%saved-session saved)
  (let ([id (acp/client:saved-session-id saved)])
    (chat/source:saved-session [id id] [title (or (acp/client:saved-session-title saved) id)] [value id] [updated (acp/client:saved-session-updated saved)])))

(define (%agent-of s) (if s (acp/client:session-agent s) (agent)))

(define (%choices-of option)
  (if option (map (lambda (c) (cons (acp/client:config-choice-value c) (acp/client:config-choice-name c))) (acp/client:config-option-choices option)) '()))

;; The value default stands for none chosen, and names nothing.
(define (%own-choice option)
  (let ([value (and option (acp/client:config-option-value option))]) (and (not (equal? value "default")) value)))

(define (%offered agent folder model)
  (let-values ([(models levels) (acp/client:offered agent folder model)])
    (agents/launchers:offers (%choices-of models) (%own-choice models)
      (remp (lambda (level) (string=? (car level) "default")) (%choices-of levels)) (%own-choice levels))))

(chat/source:define-source source
  (session
    [title %title]
    [mode mode]
    [conversation? acp/client:session?]
    [conversations acp/client:sessions]
    [start (lambda (folder) (acp/client:start (agent) folder))]
    [id acp/client:session-id]
    [folder acp/client:session-directory]
    [state %state]
    [close! acp/client:close!]
    [name acp/client:session-title]
    [new! (lambda (s) (acp/client:start (acp/client:session-agent s) (acp/client:session-directory s)))]
    [fork! %fork!]
    [restoring? acp/client:session-restoring?])
  (transcript
    [items acp/drawing:items]
    [item-key acp/drawing:item-key]
    [draw acp/drawing:item]
    [text acp/drawing:text]
    [pictures %pictures-of]
    [location %location])
  (prompt
    [history prompt-history]
    [drafts drafts]
    [send! (%teller acp/client:send!)]
    [follow-up! (%teller acp/client:follow-up!)]
    [send-now! (%teller %send-now!)]
    [cancel! (%giving-back acp/client:cancel!)]
    [queue %queue]
    [take-queue! (%giving-back acp/client:take-queue!)]
    [takes-pictures %takes-pictures]
    [refused? acp/client:refused?]
    [commands commands])
  (questions
    [waiting acp/client:waiting-questions]
    [id acp/client:question-id]
    [draw acp/drawing:question]
    [answer! %answer!]
    [cancel! %cancel-question!])
  (settings [entries settings])
  (actions [entries actions])
  (saved-sessions
    [in-folder (lambda (s folder) (map %saved-session (acp/client:saved-sessions (%agent-of s) folder)))]
    [resume! (lambda (s folder id) (acp/client:start (%agent-of s) folder id))])
  (launch
    [agents (lambda () (map (lambda (e) (cons (car e) (acp/client:agent-title (car e)))) (tables:entries acp/client:agents)))]
    [offered %offered]
    [unheld (lambda (agent)
              (and (not (acp/client:reads-only? agent))
                   (string-append "Nothing keeps " (acp/client:agent-title agent) " from changing files, so it is not offered to only read.")))]
    [start (lambda (agent folder access) (acp/client:start-unattended agent folder (eq? access 'read-only)))]
    [ready! acp/client:choose!]
    [send! (lambda (s text) (acp/client:send-unattended! s text) #t)]
    [reopen (lambda (agent session folder) (acp/client:start agent folder session))])
  (status
    [fields fields]
    [doing %doing]
    [last-turn %last-turn]
    [subagents %subagents]
    [subagent %subagent-view]
    [above acp/drawing:above]
    [trouble %trouble]))

(commands:define-command (open [new? (and (commands:prefix-argument) #t)])
  "Shows the ACP chat used last in the current buffer's project, point in its prompt, starting a session of acp:agent when there is none; with C-u, always a new one."
  (chat/conversation:open! source new?))

(completion:define-category agent-category "ACP agents, valued by the agent's name.")

(define (%read-agent)
  (let* ([names (map car (tables:entries acp/client:agents))] [ordered (if (memq (agent) names) (cons (agent) (remq (agent) names)) names)])
    (when (null? names)
      (error 'acp:start "no agent is in acp/client:agents"))
    (completion:read "Start a chat with: "
      (list (completion:source
              (candidates (list->vector (map (lambda (name) (cons (acp/client:agent-title name) name)) ordered)))
              (in-order)
              (category agent-category)))
      #f)))

(define (annotate-agent session)
  (lambda (name details)
    (list (cons faces:shadow (joined (acp/client:agent-command name) " ")))))

(commands:define-command (start [agent (%read-agent)])
  "Shows a new chat with AGENT, a name in acp/client:agents, in the current buffer's project."
  (unless (and (symbol? agent) (tables:ref acp/client:agents agent #f))
    (assertion-violation 'acp:start "not an agent of acp/client:agents" agent))
  (chat/conversation:show! (acp/client:start agent (chat/conversation:folder-for (chat/conversation:current-buffer)))))

(tables:set! completion:annotators agent-category annotate-agent)

(tables:set! commands:command-modes show-events (list mode))

(hooks:add! acp/client:session-changed chat/conversation:changed!)
(hooks:add! acp/client:tool-call-ended %tool-call-ended)
(hooks:add! acp/client:queue-returned
  (lambda (s waiting) (chat/conversation:put-back! s (chat/source:joined-content (map %content-of waiting) "\n"))))
(hooks:add! acp/client:prompt-refused (lambda (s v) (chat/conversation:put-back! s (%content-of v))))

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list open start))
