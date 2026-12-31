#!tuna
(plugin pi)
(import (agents) (agents launchers) (processes) (ask) (buffers) (views) (keys) (files) (commands) (modes) (hooks) (tables) (saved) (chat) (chat source) (chat conversation)
        (chat drawing) (chat pictures) (chat text) (pi client) (pi drawing))

(define %self (current-owner))

(saved:define-saved prompt-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved drafts '() chat/source:drafts?)

(tables:define-table keymap "Keys anywhere in a Pi chat.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Pi") (keymap keymap) (hook %mode-hook) (plugin-only #t))

(define (%location chat item part-key)
  (and (pi/client:reply? item) (fixnum? part-key) (fx< part-key (length (pi/client:reply-parts item)))
       (let ([part (list-ref (pi/client:reply-parts item) part-key)])
         (and (pi/client:tool-call? part)
              (let* ([arguments (pi/client:tool-call-arguments part)] [path (pi/drawing:argument arguments "path")]
                     [offset (and (pair? arguments) (assoc "offset" arguments))])
                (and path (cons path (if (and offset (fixnum? (cdr offset))) (cdr offset) 1))))))))

(define (%tool-calls chat)
  (apply append
    (map (lambda (item) (if (pi/client:reply? item) (filter pi/client:tool-call? (pi/client:reply-parts item)) '()))
         (pi/client:chat-transcript chat))))

(define (%activity-text chat)
  (let ([activity (pi/client:chat-activity chat)])
    (cond
      [(eq? activity (pi/client:activity running))
       (let ([running (filter (lambda (c) (eq? (pi/client:tool-call-state c) (pi/client:tool-state running))) (%tool-calls chat))])
         (if (null? running) "running" (string-append "running " (pi/client:tool-call-name (car (last-pair running))))))]
      [(and (eq? activity (pi/client:activity idle)) (pi/client:shell-running chat)) "running a command"]
      [(eq? activity (pi/client:activity idle)) (chat/conversation:idle-text chat)]
      [else (symbol->string activity)])))

;; Pi's terminal commands, which reach the model as text when sent
;; through a prompt.
(define %terminal-commands
  '("/settings" "/model" "/thinking" "/scoped-models" "/login" "/logout" "/llama" "/new" "/resume" "/name"
    "/session" "/tree" "/fork" "/clone" "/compact" "/import" "/copy" "/export" "/share" "/bug" "/trust" "/mcp"
    "/reload" "/hotkeys" "/changelog" "/quit"))

(define (%last-reply-item chat)
  (let loop ([items (pi/client:chat-transcript chat)] [last #f])
    (if (null? items) last (loop (cdr items) (if (pi/client:reply? (car items)) (car items) last)))))

;; Pi says that it rests before its session is read for the reply it has
;; saved, which tells when the turn ended.
(define (%state chat)
  (let ([activity (pi/client:chat-activity chat)])
    (cond
      [(eq? activity (pi/client:activity starting)) (agents:activity starting)]
      [(eq? activity (pi/client:activity exited)) (agents:activity stopped)]
      [(pi/client:shell-running chat) (agents:activity working)]
      [(and (eq? activity (pi/client:activity idle))
            (let ([reply (%last-reply-item chat)]) (or (not reply) (pi/client:item-entry-id reply))))
       (agents:activity idle)]
      [else (agents:activity working)])))

;; Pi runs the tools its last reply calls.
(define (%running-call chat)
  (let ([reply (%last-reply-item chat)])
    (and reply
         (find (lambda (p) (and (pi/client:tool-call? p) (eq? (pi/client:tool-call-state p) (pi/client:tool-state running)))) (pi/client:reply-parts reply)))))

(define (%doing chat)
  (let ([activity (pi/client:chat-activity chat)])
    (cond
      [(eq? activity (pi/client:activity running))
       (let ([call (%running-call chat)])
         (and call
              (let ([argument (chat/drawing:subject-text (pi/drawing:header-subject chat call))])
                (if (string=? argument "") (pi/client:tool-call-name call) (string-append (pi/client:tool-call-name call) ": " argument)))))]
      [(eq? activity (pi/client:activity compacting)) "Compacting its context"]
      [(eq? activity (pi/client:activity retrying)) "Trying again after an error"]
      [(and (eq? activity (pi/client:activity idle)) (pi/client:shell-running chat)) => (lambda (command) (string-append "!" (first-line command)))]
      [else #f])))

(define (%reply-text reply)
  (let ([text (find pi/client:text? (pi/client:reply-parts reply))]) (and text (chat/drawing:plain-first-line (pi/client:text-string text)))))

;; Pi's last reply tells how the turn ended only once Pi rests: it may
;; try again after an error.
(define (%last-turn chat)
  (let ([interrupted (pi/client:chat-interrupted-at chat)])
    (cond
      [(pi/client:chat-working? chat) #f]
      [interrupted (agents:turn (agents:outcome failed) interrupted "Pi ended in the middle of its turn")]
      [else (%turn-of-reply chat (%last-reply-item chat))])))

;; A turn whose last tool says that it is done stops with that call.
(define (%turn-of-reply chat reply)
  (let* ([ended (and reply (pi/client:item-time chat reply))] [stop (and ended (pi/client:reply-stop reply))])
    (cond
      [(not ended) #f]
      [(memq stop (list (pi/client:stop stop) (pi/client:stop tool-use))) (agents:turn (agents:outcome finished) ended (%reply-text reply))]
      [(eq? stop (pi/client:stop aborted)) (agents:turn (agents:outcome cancelled) ended)]
      [(eq? stop (pi/client:stop error))
       (agents:turn (agents:outcome failed) ended (or (pi/client:reply-error reply) "The model answered with an error"))]
      [(eq? stop (pi/client:stop length)) (agents:turn (agents:outcome failed) ended "The reply reached its greatest length")]
      [else #f])))

(define (%ref object key) (cond [(and (list? object) (assoc key object)) => cdr] [else #f]))

(define (%string object key) (let ([v (%ref object key)]) (and (string? v) v)))

(define (%time object key)
  (let ([ms (%ref object key)])
    (and (integer? ms) (exact? ms) (>= ms 0)
         (make-time 'time-utc (* 1000000 (mod ms 1000)) (div ms 1000)))))

(define (%run-turn run state)
  (let ([ended (or (%time run "endedAt") (%time run "updatedAt"))])
    (and ended
         (cond
           [(string=? state "complete") (agents:turn (agents:outcome finished) ended)]
           [(member state '("failed" "partial" "rejected")) (agents:turn (agents:outcome failed) ended)]
           [(member state '("paused" "stopped")) (agents:turn (agents:outcome cancelled) ended)]
           [else #f]))))

(define (%run-activity state)
  (cond
    [(member state '("queued" "running")) (agents:activity working)]
    [(member state '("complete" "failed" "partial" "rejected" "paused" "stopped")) (agents:activity idle)]
    [else (agents:activity unknown)]))

(define %longest-task 80)

;; Runs of one agent are told apart by what each was asked.
(define (%titled name task)
  (let ([asked (and task (one-line (chat/drawing:plain-first-line task) %longest-task))])
    (if (or (not asked) (string=? asked "")) name asked)))

;; pi-subagents tells a run's one subagent as a run below it, under the
;; same name or its task's, which is no subagent of a subagent.
(define (%itself run tasks)
  (let ([below (%ref run "children")])
    (and (vector? below) (fx= (vector-length below) 1)
         (let ([only (vector-ref below 0)])
           (and (or (equal? (%string only "label") (%string run "label"))
                    (and (fx= (length tasks) 1) (equal? (%string only "id") (car (car tasks)))))
                (not (vector? (%ref only "children")))
                only)))))

(define (%run-title run tasks)
  (case (length tasks)
    [(0) (%string run "label")]
    [(1) (%titled (%string run "label") (cdr (car tasks)))]
    [else (format "~a tasks" (length tasks))]))

(define (%run-facts chat run folder title tasks)
  (let ([state (or (%string run "state") "")] [itself (%itself run tasks)])
    (agents:facts
      [title title]
      [program (or (%string run "agent") "Subagent")]
      [folder folder]
      [activity (%run-activity state)]
      [doing (if (string=? state "queued")
                 "Queued"
                 (or (%string (%ref run "activity") "currentTool") (and itself (%string (%ref itself "activity") "currentTool"))))]
      [turn (%run-turn run state)]
      [started (%time run "startedAt")]
      [subagents (if itself '() (%steps->subagents chat tasks (%ref run "children") folder))])))

;; Two steps of a workflow may share an id. Each with its key and the
;; run as told.
(define (%keyed-runs runs)
  (let loop ([runs (if (vector? runs) (vector->list runs) '())] [keyed '()])
    (cond
      [(null? runs) (reverse keyed)]
      [(%string (car runs) "id")
       => (lambda (id)
            (let ([key (let next ([n 1]) (let ([key (if (fx= n 1) id (list id n))]) (if (assoc key keyed) (next (fx+ n 1)) key)))])
              (loop (cdr runs) (cons (cons key (car runs)) keyed))))]
      [else (loop (cdr runs) keyed)])))

(define (%runs->subagents chat runs folder)
  (map (lambda (keyed)
         (let* ([run (cdr keyed)] [tasks (pi/client:chat-run-tasks chat (%string run "id"))])
           (cons (car keyed) (%run-facts chat run folder (%run-title run tasks) tasks))))
       (%keyed-runs runs)))

(define (%nth-task tasks index) (and (fx< index (length tasks)) (cdr (list-ref tasks index))))

(define (%steps->subagents chat tasks steps folder)
  (let ([steps (%keyed-runs steps)])
    (map (lambda (keyed index)
           (let* ([step (cdr keyed)] [named (assoc (%string step "id") tasks)])
             (cons (car keyed) (%run-facts chat step folder (%titled (%string step "label") (if named (cdr named) (%nth-task tasks index))) '()))))
         steps (iota (length steps)))))

;; pi-subagents writes the state of its background runs for programs, about
;; once a second while one runs.
(define (%background-runs chat)
  (let ([snapshot (pi/client:chat-data chat "PI_SUBAGENT_ASYNC_JSON")])
    (if (and (equal? (%ref snapshot "kind") "pi-subagents.async-status-snapshot") (eqv? (%ref snapshot "version") 1))
        (let ([runs (%ref snapshot "runs")]) (if (vector? runs) runs '#()))
        '#())))

(define (%calls-since-you chat)
  (let loop ([items (reverse (pi/client:chat-transcript chat))] [ids '()])
    (cond
      [(or (null? items) (pi/client:user-message? (car items))) ids]
      [(pi/client:reply? (car items))
       (loop (cdr items) (append (map pi/client:tool-call-id (filter pi/client:tool-call? (pi/client:reply-parts (car items)))) ids))]
      [else (loop (cdr items) ids)])))

;; Two calls may tell of one run, which the agents must hear of once; the
;; later call tells the newer.
(define (%newest-runs runs)
  (let ([newest (make-hashtable equal-hash equal?)])
    (define (place run) (cons (pi/client:subagent-run-id run) (pi/client:subagent-run-index run)))
    (for-each (lambda (run) (hashtable-set! newest (place run) run)) runs)
    (filter (lambda (run) (eq? run (hashtable-ref newest (place run) #f))) runs)))

;; The subagents of calls that wait for them, but those the snapshot also
;; tells of. A finished one is told while its call follows your last
;; message, so the agents list does not gather every run of the session.
(define (%awaited-runs chat)
  (let ([runs (%newest-runs (pi/client:chat-subagent-runs chat))])
    (if (null? runs)
        '()
        (let ([background (map car (%keyed-runs (%background-runs chat)))] [recent (%calls-since-you chat)])
          (filter (lambda (run)
                    (and (not (member (pi/client:subagent-run-id run) background))
                         (or (memq (pi/client:subagent-run-state run)
                               (list (pi/client:subagent-state running) (pi/client:subagent-state failed)))
                             (member (pi/client:subagent-run-call run) recent))))
            runs)))))

(define (%awaited-key run runs)
  (let ([id (pi/client:subagent-run-id run)])
    (if (exists (lambda (other) (and (string=? (pi/client:subagent-run-id other) id)
                                     (not (fx= (pi/client:subagent-run-index other) (pi/client:subagent-run-index run)))))
          runs)
        (list id (pi/client:subagent-run-index run))
        id)))

(define (%awaited-facts run folder task exited?)
  (let* ([state (let ([state (pi/client:subagent-run-state run)])
                  (if (and exited? (eq? state (pi/client:subagent-state running))) (pi/client:subagent-state failed) state))]
         [ended (or (pi/client:subagent-run-ended run) (pi/client:subagent-run-started run))])
    (agents:facts
      [title (%titled (pi/client:subagent-run-agent run) task)]
      [program (let ([agent (pi/client:subagent-run-agent run)]) (if (string=? (trimmed agent) "") "Subagent" agent))]
      [folder folder]
      [activity (cond
                  [(eq? state (pi/client:subagent-state running)) (agents:activity working)]
                  [(eq? state (pi/client:subagent-state unknown)) (agents:activity unknown)]
                  [else (agents:activity idle)])]
      [doing (and (eq? state (pi/client:subagent-state running)) (pi/client:subagent-run-tool run))]
      [turn (cond
              [(eq? state (pi/client:subagent-state completed))
               (agents:turn (agents:outcome finished) ended (let ([output (pi/client:subagent-run-output run)]) (and output (chat/drawing:plain-first-line output))))]
              [(eq? state (pi/client:subagent-state failed))
               (agents:turn (agents:outcome failed) ended (or (pi/client:subagent-run-error run) (and exited? "Pi exited")))]
              [(eq? state (pi/client:subagent-state stopped)) (agents:turn (agents:outcome cancelled) ended)]
              [else #f])]
      [started (pi/client:subagent-run-started run)])))

(define (%subagents chat question-for)
  (let ([folder (pi/client:chat-directory chat)] [exited? (eq? (pi/client:chat-activity chat) (pi/client:activity exited))]
        [runs (%awaited-runs chat)])
    (append (%runs->subagents chat (%background-runs chat) folder)
            (map (lambda (run)
                   (let ([task (or (pi/client:subagent-run-task run)
                                   (%nth-task (pi/client:chat-run-tasks chat (pi/client:subagent-run-id run)) (pi/client:subagent-run-index run)))])
                     (cons (%awaited-key run runs) (%awaited-facts run folder task exited?))))
                 runs))))

(define (%shown-session chat id index)
  (let ([file (pi/client:run-session-file chat id index)]) (and file (pi/client:run-chat chat file))))

(define (%background-view chat run keys)
  (let ([steps (%keyed-runs (%ref run "children"))])
    (cond
      [(null? keys) (and (fx<= (length steps) 1) (%shown-session chat (%string run "id") 0))]
      [(null? (cdr keys))
       (let loop ([steps steps] [index 0])
         (cond
           [(null? steps) #f]
           [(equal? (car (car steps)) (car keys)) (%shown-session chat (%string run "id") index)]
           [else (loop (cdr steps) (fx+ index 1))]))]
      [else #f])))

(define (%current-tool run)
  (let ([tool (%string (%ref run "activity") "currentTool")]) (if tool (list tool) '())))

(define (%subagent-view chat keys)
  (let ([background (assoc (car keys) (%keyed-runs (%background-runs chat)))])
    (if background
        (or (%background-view chat (cdr background) (cdr keys))
            (let ([run (let below ([run (cdr background)] [keys (cdr keys)])
                         (cond
                           [(not run) #f]
                           [(null? keys) run]
                           [else (below (let ([found (assoc (car keys) (%keyed-runs (%ref run "children")))]) (and found (cdr found)))
                                        (cdr keys))]))])
              (and run (chat/source:subagent-summary #f (%current-tool run) #f))))
        (let* ([runs (%awaited-runs chat)]
               [run (and (null? (cdr keys)) (find (lambda (run) (equal? (%awaited-key run runs) (car keys))) runs))])
          (if run
              (let ([file (pi/client:subagent-run-session-file run)])
                (or (and file (pi/client:run-chat chat file))
                    (%shown-session chat (pi/client:subagent-run-id run) (pi/client:subagent-run-index run))
                    (chat/source:subagent-summary (pi/client:subagent-run-task run) (pi/client:subagent-run-tools run)
                      (or (pi/client:subagent-run-output run) (pi/client:subagent-run-error run)))))
              ;; One whose snapshot has gone may still have its session.
              (or (and (null? (cdr keys)) (%shown-session chat (car keys) 0))
                  (chat/source:subagent-summary #f '() #f)))))))

;; What waits in Pi's queue comes with what was sent as it. Where that
;; cannot be told apart it comes with the pictures of all it may be.
(define (%content-of queued)
  (let ([text (car queued)] [contents (cdr queued)])
    (cond
      [(null? contents) text]
      [(null? (cdr contents)) (car contents)]
      [else (chat/source:content text (apply append (map chat/source:content-pictures contents)))])))

(define (%giving-back take!)
  (lambda (chat) (map %content-of (take! chat))))

(define (%queue chat)
  (let-values ([(steering follow-ups) (pi/client:chat-queue chat)])
    (append (map (lambda (q) (chat/source:queued (chat/source:delivery next-step) (%content-of q))) steering)
            (map (lambda (q) (chat/source:queued (chat/source:delivery turn-end) (%content-of q))) follow-ups))))

(define (%trouble chat)
  (let ([restart! (lambda () (pi/client:restart! chat))])
    (cond
      [(eq? (pi/client:chat-activity chat) (pi/client:activity exited)) (chat/source:trouble #f "Restart Pi" restart!)]
      [(pi/client:tree-needs-restart? chat)
       (chat/source:trouble "An earlier Tuna started this Pi, so it cannot move in its tree or label it until it starts again; the session is kept."
         "Restart Pi" restart! (chat/source:level warning))]
      [else #f])))

(define (fields chat)
  (let ([model (pi/client:chat-model chat)] [usage (pi/client:chat-usage chat)])
    (append
      (list (and model (pi/client:model-name model))
            (pi/client:chat-thinking-level chat)
            (%activity-text chat)
            (and usage (pi/client:usage-context-share usage) (chat/drawing:share-text (pi/client:usage-context-share usage)))
            (and usage (chat/drawing:cost-text (pi/client:usage-cost usage))))
      (map cdr (pi/client:chat-statuses chat)))))

(define (commands chat)
  (apply append
    (map (lambda (kind)
           (map (lambda (c) (chat/source:slash-command (pi/client:slash-command-name c) (pi/client:slash-command-description c) (cdr kind)))
                (filter (lambda (c) (eq? (pi/client:slash-command-source c) (car kind))) (pi/client:chat-commands chat))))
         '((skill . "Skills") (prompt . "Prompt templates") (extension . "Extension commands")))))

(define (%model-choice m)
  (let ([window (pi/client:model-context-window m)])
    (chat/source:choice (string-append (pi/client:model-provider m) "/" (pi/client:model-id m)) (cons (pi/client:model-provider m) (pi/client:model-id m))
      (joined (filter values (list (pi/client:model-name m) (and window (chat/drawing:tokens-text window)))) " · "))))

(define (settings chat)
  (let ([model (pi/client:chat-model chat)] [level (pi/client:chat-thinking-level chat)] [compacts? (pi/client:chat-auto-compaction? chat)])
    (list
      (chat/source:setting
        [id 'model] [label "Model"] [key "m"] [slash "/model"]
        [value (and model (cons (pi/client:model-provider model) (pi/client:model-id model)))]
        [now (and model (pi/client:model-name model))]
        [choices (lambda () (map %model-choice (pi/client:models chat)))]
        [set! (lambda (v) (pi/client:set-model! chat (car v) (cdr v)))])
      (chat/source:setting
        [id 'effort] [label "Thinking level"] [key "t"] [slash "/thinking"]
        [value level] [now level]
        [choices (lambda () (map (lambda (level) (chat/source:choice level level)) (pi/client:thinking-levels chat)))]
        [set! (lambda (v) (pi/client:set-thinking-level! chat v))])
      (chat/source:setting
        [id 'auto-compaction] [label "Pi's own compaction"] [key "a"] [steps? #t]
        [value compacts?] [now (if compacts? "on" "off")]
        [choices (lambda () (list (chat/source:choice "on" #t) (chat/source:choice "off" #f)))]
        [set! (lambda (v) (pi/client:set-auto-compaction! chat v))]))))

(commands:define-command (export-html [path #f])
  "Writes the session as HTML, to PATH or where Pi puts it, and says where."
  (let ([chat (chat/conversation:current)])
    (unless (pi/client:chat? chat)
      (error 'pi:export-html "not in a Pi chat"))
    (ask:message (string-append "Exported the session to " (pi/client:export-html! chat path)))))

(define (actions chat)
  (list (chat/source:action [group "Pi"] [label "Export as HTML"] [key "e"] [slash "/export"] [command export-html])))

(define (%saved-session s)
  (let ([name (pi/client:session-name s)] [message (pi/client:session-first-message s)])
    (chat/source:saved-session
      [id (pi/client:session-id s)]
      [title (cond [name name] [(string=? message "") (pi/client:session-id s)] [else message])]
      [value s]
      [updated (pi/client:session-modified s)]
      [named? name]
      [messages (pi/client:session-message-count s)])))

;; An extension or a template may have a name of the terminal's.
(define (%refuse-terminal-command chat text)
  (let-values ([(name argument) (slash-name text)])
    (when (equal? name "/tuna-tree")
      (chat/source:refuse "/tuna-tree is for Tuna itself, which moves and labels with it"))
    (when (and name (member name %terminal-commands)
               (not (exists (lambda (c) (string=? (string-append "/" (pi/client:slash-command-name c)) name)) (pi/client:chat-commands chat))))
      (chat/source:refuse (string-append name " is a command of Pi's terminal, which a chat cannot run")))))

;; As in Pi's terminal, !COMMAND runs in a shell and the model is told of
;; it with the next message; it is not of !!COMMAND.
(define (%shell-command-in text)
  (let ([text (trimmed text)])
    (define (after n) (trimmed (substring text n (string-length text))))
    (cond
      [(prefix? "!!" text) (values (after 2) #f)]
      [(prefix? "!" text) (values (after 1) #t)]
      [else (values "" #f)])))

(define (%shell-command? text) (let-values ([(command told?) (%shell-command-in text)]) (not (string=? command ""))))

(define (%run-shell! chat content)
  (unless (null? (chat/source:content-pictures content))
    (chat/source:refuse "a shell command takes no images"))
  (let-values ([(command told?) (%shell-command-in (chat/source:content-text content))])
    (pi/client:run-shell! chat command told?)))

(define (%teller tell! waits?)
  (lambda (chat content)
    (let ([text (chat/source:content-text content)] [pictures (chat/source:content-pictures content)])
      (%refuse-terminal-command chat text)
      (cond
        [(%shell-command? text)
         (when (and waits? (not (eq? (pi/client:chat-activity chat) (pi/client:activity idle))))
           (chat/source:refuse "a shell command does not wait for the turn's end; RET runs it now"))
         (%run-shell! chat content)]
        [else (tell! chat text (chat/pictures:encoded pictures) content)]))))

(define (%takes-pictures chat pictures)
  (let ([model (pi/client:chat-model chat)])
    (or (not model) (string=? (pi/client:model-provider model) "unknown") (pi/client:model-takes-images? model) (string-append (pi/client:model-name model) " takes no images"))))

(define (%pictures-of chat item) (if (pi/client:user-message? item) (map chat/pictures:from-base64 (pi/client:user-message-images item)) '()))

;; While Pi works its newest messages have no entry here yet, though Pi
;; has saved them.
(define (%saved-entry-id chat item)
  (let ([found (and (pi/client:user-message? item)
                    (find (lambda (m) (string=? (cdr m) (pi/client:user-message-text item))) (reverse (pi/client:fork-messages chat))))])
    (and found (car found))))

(define (%fork! chat place)
  (let ([id (if (chat/source:node? place) (chat/source:node-id place) (or (pi/client:item-entry-id place) (%saved-entry-id chat place)))])
    (unless id
      (error 'chat:fork "Pi has not saved this message yet"))
    (when (and (chat/source:node? place) (not (eq? (chat/source:node-kind-of place) (chat/source:node-kind message))))
      (error 'chat:fork "Pi forks before a message of yours alone"))
    (let* ([images (pi/client:entry-images chat id)] [text (pi/client:fork! chat id)])
      (values chat (chat/pictures:content text (map chat/pictures:from-base64 images))))))

(define (%entry-kind e)
  (let ([kind (pi/client:entry-kind-of e)])
    (cond
      [(eq? kind (pi/client:entry-kind message)) (chat/source:node-kind message)]
      [(eq? kind (pi/client:entry-kind reply)) (chat/source:node-kind reply)]
      [(eq? kind (pi/client:entry-kind tool)) (chat/source:node-kind tool)]
      [(eq? kind (pi/client:entry-kind branch-summary)) (chat/source:node-kind summary)]
      [(eq? kind (pi/client:entry-kind other)) (chat/source:node-kind other)]
      [else (chat/source:node-kind note)])))

(define (%named name text) (string-append "[" name (if (string=? text "") "" ": ") text "]"))

(define (%entry-words chat e)
  (let ([kind (pi/client:entry-kind-of e)] [text (one-line (pi/client:entry-text e) 200)])
    (cond
      [(eq? kind (pi/client:entry-kind tool))
       (let ([call (pi/client:entry-call e)]) (%named text (if call (chat/drawing:subject-text (pi/drawing:header-subject chat call)) "")))]
      [(eq? kind (pi/client:entry-kind shell-command)) (%named "bash" text)]
      [(eq? kind (pi/client:entry-kind compaction)) (string-append "[compaction] " text)]
      [(eq? kind (pi/client:entry-kind branch-summary)) (string-append "[branch summary] " text)]
      [(eq? kind (pi/client:entry-kind other)) (%named text "")]
      [else text])))

(define (%entry-outcome e)
  (let ([stop (pi/client:entry-stop e)])
    (cond
      [(eq? stop (pi/client:stop stop)) (agents:outcome finished)]
      [(memq stop (list (pi/client:stop error) (pi/client:stop length))) (agents:outcome failed)]
      [(eq? stop (pi/client:stop aborted)) (agents:outcome cancelled)]
      [else #f])))

(define (%nodes chat)
  (let-values ([(entries leaf) (pi/client:chat-tree chat)])
    (values
      (map (lambda (e)
             (chat/source:node
               [id (pi/client:entry-id e)]
               [parent (pi/client:entry-parent e)]
               [kind (%entry-kind e)]
               [text (%entry-words chat e)]
               [ended (%entry-outcome e)]
               [time (pi/client:entry-time e)]
               [label (pi/client:entry-label e)]
               [label-time (pi/client:entry-label-time e)]))
           entries)
      leaf)))

;; Pi moves and takes the message in two steps.
(define (%send-from! chat id content summary from)
  (when content
    (%refuse-terminal-command chat (chat/source:content-text content))
    (when (%shell-command? (chat/source:content-text content))
      (chat/source:refuse "a shell command runs where Pi is; go back there first")))
  (let ([images (if content (chat/pictures:encoded (chat/source:content-pictures content)) '())])
    (pi/client:move! chat id from summary (not content))
    (when content
      (guard (c [(pi/client:refused? c) (chat/source:refuse-after-move (condition-message c))])
        (pi/client:send! chat (chat/source:content-text content) images content)))))

;; Pi's terminal marks its editor as soon as the text begins with !.
(define (%shell-line text)
  (let-values ([(command told?) (%shell-command-in text)])
    (cond
      [(string=? command "") #f]
      [told? "RET runs this in your shell; the model is told of it with your next message"]
      [else "RET runs this in your shell; the model is not told"])))

(define (%above chat open?)
  (let ([line (%shell-line (chat/conversation:prompt-text (chat/conversation:buffer chat)))])
    (append (pi/drawing:above chat open?)
            (if line (list (chat/drawing:place '((key . shell)) (string-append line "\n"))) '()))))

(define %shell-lines (make-weak-eq-hashtable))

(define (%prompt-edited b edit)
  (let ([chat (chat/conversation:conversation-of b)])
    (when (and chat (pi/client:chat? chat))
      (let ([line (%shell-line (chat/conversation:prompt-text b))])
        (unless (equal? line (hashtable-ref %shell-lines chat #f))
          (hashtable-set! %shell-lines chat line)
          (chat/conversation:changed! chat))))))

(commands:define-command (stop-command)
  "Stops the shell command that runs in this chat, or quits as C-g does elsewhere when there is none, or a region to let go first."
  (let ([chat (chat/conversation:current)] [v (views:current)])
    (if (and (pi/client:chat? chat) (pi/client:shell-running chat) (not (views:mark v)))
        (pi/client:stop-shell! chat)
        (commands:run keys:keyboard-quit))))

;; Pi goes on in another session itself, so the chat stays the same one.
(define (%staying act!) (lambda (chat) (act! chat) chat))

;; A model's id may have a / of its own.
(define (%model-named name)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length name)) (error 'pi (string-append "a model of Pi's is written PROVIDER/ID, not " name))]
      [(char=? (string-ref name i) #\/) (cons (substring name 0 i) (substring name (fx+ i 1) (string-length name)))]
      [else (loop (fx+ i 1))])))

(define (%model-name m) (string-append (pi/client:model-provider m) "/" (pi/client:model-id m)))

(define (%offered agent folder model)
  (let-values ([(models own levels level) (pi/client:offered folder (and model (%model-named model)))])
    (agents/launchers:offers (map (lambda (m) (cons (%model-name m) (pi/client:model-name m))) models) (and own (%model-name own))
      (map (lambda (level) (cons level level)) levels) level)))

(chat/source:define-source source
  (session
    [title "Pi"]
    [mode mode]
    [conversation? pi/client:chat?]
    [conversations pi/client:chats]
    [start pi/client:start]
    [id pi/client:chat-session-id]
    [folder pi/client:chat-directory]
    [state %state]
    [close! pi/client:stop!]
    [name pi/client:chat-session-name]
    [set-name! pi/client:set-session-name!]
    [new! (%staying pi/client:new-session!)]
    [clone! (%staying pi/client:clone!)]
    [fork-here! %fork!]
    [compact! pi/client:compact!]
    [restoring? pi/client:chat-restoring?])
  (transcript
    [items pi/client:chat-transcript]
    [item-key pi/client:item-key]
    [draw pi/drawing:item]
    [text pi/drawing:markdown]
    [pictures %pictures-of]
    [location %location]
    [last-reply pi/client:last-reply])
  (prompt
    [history prompt-history]
    [drafts drafts]
    [send! (%teller pi/client:send! #f)]
    [follow-up! (%teller pi/client:follow-up! #t)]
    [cancel! (%giving-back pi/client:abort!)]
    [queue %queue]
    [take-queue! (%giving-back pi/client:take-queue!)]
    [takes-pictures %takes-pictures]
    [holds pi/client:said-values]
    [refused? pi/client:refused?]
    [commands commands])
  (questions
    [waiting pi/client:chat-dialogs]
    [id pi/client:dialog-id]
    [draw pi/drawing:dialog]
    [answer! pi/client:answer!]
    [cancel! pi/client:cancel!])
  (settings [entries settings])
  (actions [entries actions])
  (saved-sessions
    [in-folder (lambda (chat folder) (map %saved-session (pi/client:sessions folder)))]
    [resume! (lambda (chat folder s)
               (cond
                 [chat (pi/client:switch-session! chat (pi/client:session-file s)) chat]
                 [else (pi/client:start folder (pi/client:session-id s))]))]
    ;; A switch keeps the Pi process, and so the access it was started with.
    [beside? (lambda (chat s)
               (and (eq? (pi/client:chat-access chat) (pi/client:access full))
                    (pi/client:read-only-session? (pi/client:session-id s))))])
  (launch
    [agents (lambda () '((pi . "Pi")))]
    [offered %offered]
    [unheld (lambda (agent) #f)]
    [start (lambda (agent folder access) (pi/client:start folder #f access))]
    [ready! (lambda (chat model level) (pi/client:choose! chat (and model (%model-named model)) level))]
    [send! pi/client:send!]
    [reopen (lambda (agent session folder) (pi/client:start folder session))])
  (tree
    [nodes %nodes]
    [items-at pi/client:branch-transcript]
    [node-of (lambda (chat item) (pi/client:item-entry-id item))]
    [send-from! %send-from!]
    [label! pi/client:label!])
  (status
    [fields fields]
    [doing %doing]
    [last-turn %last-turn]
    [subagents %subagents]
    [subagent %subagent-view]
    [above %above]
    [below pi/drawing:below]
    [trouble %trouble]))

(commands:define-command (open [new? (and (commands:prefix-argument) #t)])
  "Shows the Pi chat used last in the current buffer's project, point in its prompt, starting one when there is none; with C-u, always a new one."
  (chat/conversation:open! source new?))

(define %unfinished-tools (make-weak-eq-hashtable))

;; Only a call seen unfinished is an edit Pi makes now: one done when
;; first seen ended before this chat was followed, in an earlier Tuna, an
;; earlier load of pi, or a session opened again.
(define (%revert-edited! chat)
  (let ([unfinished (or (hashtable-ref %unfinished-tools chat #f)
                        (let ([h (make-hashtable string-hash string=?)])
                          (hashtable-set! %unfinished-tools chat h)
                          h))])
    (for-each
      (lambda (call)
        (when (member (pi/client:tool-call-name call) '("edit" "write"))
          (let ([id (pi/client:tool-call-id call)] [state (pi/client:tool-call-state call)])
            (cond
              [(memq state (list (pi/client:tool-state called) (pi/client:tool-state running)))
               (hashtable-set! unfinished id #t)]
              [(hashtable-contains? unfinished id)
               (hashtable-delete! unfinished id)
               (let ([path (pi/drawing:argument (pi/client:tool-call-arguments call) "path")])
                 (when (and path (eq? state (pi/client:tool-state done)))
                   (chat/conversation:files-edited! chat
                     (list (absolute-path (files:expanded-path (pi/client:chat-directory chat)) path)))))]))))
      (%tool-calls chat))))

;; Each chat's buffer is its process's, so killing it ends Pi at once. A
;; restarted Pi is a new process, so the link is made again on each change.
(define (%link-process! chat)
  (let ([process (pi/client:chat-process chat)])
    (when process
      (let ([b (chat/conversation:buffer chat)])
        (unless (eq? (processes:buffer process) b)
          (processes:set-buffer! process b))))))

(define %edited-unchecked '())

;; Finding an edit rebuilds and walks the whole transcript, and Pi sends
;; an event for every piece of a reply, so chats are checked once per
;; batch.
(define (%chat-changed chat)
  (chat/conversation:changed! chat)
  (when (memq chat (pi/client:chats))
    (%link-process! chat)
    (unless (memq chat %edited-unchecked)
      (set! %edited-unchecked (cons chat %edited-unchecked)))))

(define (%revert-edits!)
  (let ([chats %edited-unchecked])
    (set! %edited-unchecked '())
    (for-each (lambda (chat) (when (memq chat (pi/client:chats)) (%revert-edited! chat))) chats)))

(define (%editor-text chat text)
  (chat/conversation:set-prompt! chat text)
  (chat/conversation:changed! chat))

(tables:set! commands:command-modes export-html (list mode))

(tables:set! commands:command-modes stop-command (list mode))

(keys:bind! keymap "C-g" stop-command)

(for-each %link-process! (pi/client:chats))

(hooks:add! pi/client:chat-changed %chat-changed)
(hooks:add! pi/client:editor-text-requested %editor-text)
(hooks:add! pi/client:queue-returned
  (lambda (chat queued) (chat/conversation:put-back! chat (chat/source:joined-content (map %content-of queued) "\n"))))
(hooks:add! buffers:after-edit %prompt-edited)

;; Added after chat's advice, so it wraps it: a notice of an edit is drawn
;; in the batch that found it.
(advice-add! batch-ended
  (lambda (ended)
    (guard (c [#t (report c)])
      (call-as-owner %self (lambda () (%revert-edits!))))
    (ended)))

(tables:set! commands:command-modes open #t)
