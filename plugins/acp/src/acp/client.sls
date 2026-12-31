#!tuna
(plugin (acp client))
(import (paths) (jsonrpc) (processes) (downloads) (json-rpc) (files) (hooks) (tables) (saved)
        (only (datetime) rfc3339->instant instant->time-utc))

(define %self (current-owner))

(define-enumeration login (unknown logged-in logged-out) %logins)

(define-enumeration activity (starting idle working waiting unknown exited) %activities)

(define-enumeration stop (end-turn max-tokens max-turn-requests refusal cancelled error interrupted) %stops)

(define-enumeration plan-status (pending in-progress completed) %plan-statuses)

(define-enumeration tool-kind (read edit delete move search execute think fetch switch-mode other) %tool-kinds)

(define-enumeration tool-status (pending running done failed) %tool-statuses)

(define-enumeration content-kind (image audio link file terminal session other) %content-kinds)

(define-enumeration permission-kind (allow-once allow-always reject-once reject-always) %permission-kinds)

(define-condition-type &refused &error %make-refused refused?)

(hooks:define-hook session-changed
  "Called with a session, never a subagent's, whenever the agent's messages change it or a subagent of it, when it starts or ends, and when its agent's login changes.")

(hooks:define-hook activity-changed "Called with a session, its old activity and its new one.")

(hooks:define-hook tool-call-ended
  "Called with a session and a tool call when a call the session saw pending or running becomes done or failed, not for a loaded session's replay.")

(hooks:define-hook queue-returned "Called with a session whose agent has ended and what was said to it that it had not read.")

(hooks:define-hook prompt-refused "Called with a session and what was said in a prompt the agent answered with an error.")

(hooks:define-hook permission-responders
  "Called with a session and a permission before the permission waits, in order of depth, until an entry returns one of the permission's options, which answers it; an entry returns #f to pass.")

(tables:define-table agents "Maps an agent's name to its description, made with acp/client:agent.")

(define-record-type (%agent %make-agent agent?)
  (sealed #t)
  (fields title command environment config-options session-meta reading-meta reading-options full-meta full-options download))

(define (%config-options? v)
  (and (list? v) (for-all (lambda (pair) (and (pair? pair) (string? (car pair)) (string? (cdr pair)))) v)))

;; reading-meta is the session-meta that keeps a session from changing
;; anything, for an agent that has one, and reading-options go with it.
;; full-options let one use every tool without asking, and full-meta is the
;; session-meta of one that does so with nobody there.
(define (%check-and-make-agent title command environment config-options session-meta reading-meta reading-options full-meta full-options download)
  (define who 'acp/client:agent)
  (unless (string? title)
    (assertion-violation who "not a string" title))
  (unless (and (list? command) (pair? command) (for-all string? command))
    (assertion-violation who "not a list of a program and its arguments" command))
  (unless (processes:environment? environment)
    (assertion-violation who "not an association list of variable names and values" environment))
  (for-each
    (lambda (options)
      (unless (%config-options? options)
        (assertion-violation who "not an association list of configuration option ids and values" options)))
    (list config-options reading-options full-options))
  (unless (or (not download) (equal? (car command) (downloads:artifact-program download)))
    (assertion-violation who "the command's program is not the artifact's program" command download))
  (%make-agent title command environment config-options session-meta reading-meta reading-options full-meta full-options download))

(define-syntax agent
  (lambda (x)
    (define names '(environment config-options session-meta reading-meta reading-options full-meta full-options download))
    (syntax-case x ()
      [(_ title command [name value] ...)
       (for-all identifier? #'(name ...))
       (let loop ([given #'(name ...)] [seen '()])
         (cond
           [(pair? given)
            (let ([n (syntax->datum (car given))])
              (unless (memq n names)
                (syntax-violation 'acp/client:agent "unknown clause" x (car given)))
              (when (memq n seen)
                (syntax-violation 'acp/client:agent "clause given twice" x (car given)))
              (loop (cdr given) (cons n seen)))]
           [else
            (with-syntax ([(argument ...)
                           (let ([pairs (map cons (syntax->datum #'(name ...)) #'(value ...))])
                             (map (lambda (n)
                                    (cond
                                      [(assq n pairs) => cdr]
                                      [(memq n '(session-meta reading-meta full-meta download)) #'#f]
                                      [else #''()]))
                                  names))])
              #'(%check-and-make-agent title command argument ...))]))]
      [_ (syntax-violation 'acp/client:agent "expected (acp/client:agent title-expr command-expr [clause expr] ...)" x)])))

(define (%exported-name id)
  (let ([owner (current-owner)])
    (if (member owner '((init) (repl)))
        id
        (string->symbol (format "~{~a~^/~}:~a" owner id)))))

(define (%define-agent! id description)
  (let ([name (%exported-name id)])
    (tables:set! agents name description)
    name))

(define-syntax define-agent
  (lambda (x)
    (syntax-case x ()
      [(_ id title command clause ...)
       (identifier? #'id)
       #'(define-public id (%define-agent! 'id (agent title command clause ...)))]
      [_ (syntax-violation 'acp/client:define-agent "expected (acp/client:define-agent id title-expr command-expr clause ...)" x)])))

(define %claude-options '(("thinking" . (("type" . "adaptive") ("display" . "summarized")))))

(define (claude-session-meta) (list (cons "claudeCode" (list (cons "options" %claude-options)))))

;; Tools of MCP servers are no part of tools, so none of the servers in the
;; user's settings is taken.
(define (claude-reading-meta)
  (list (cons "claudeCode"
          (list (cons "options"
                  (append '(("tools" . #("Read" "Glob" "Grep")) ("allowedTools" . #("Read" "Glob" "Grep")) ("strictMcpConfig" . #t))
                    %claude-options))))))

;; What Claude leaves running in the background ends with its session, which
;; is closed as its work is done.
(define (claude-full-meta)
  (list (cons "claudeCode" (list (cons "options" (cons '("env" . (("CLAUDE_CODE_DISABLE_BACKGROUND_TASKS" . "1"))) %claude-options))))))

(downloads:define-artifact claude-adapter "Claude's ACP adapter and Claude Code" "0.114.0"
  [program "claude-agent-acp"]
  [linux-x86_64
   (downloads:archive "https://github.com/agentclientprotocol/claude-agent-acp/releases/download/v0.114.0/claude-agent-acp-linux-x64.tar.gz"
     "330fdfdccb85218f0d301589cb0743a40685578092b7fc67e21601bc6a017ad1" 240819985 526949096 "claude-agent-acp")]
  [linux-aarch64
   (downloads:archive "https://github.com/agentclientprotocol/claude-agent-acp/releases/download/v0.114.0/claude-agent-acp-linux-arm64.tar.gz"
     "bca4bd38c506ee625bb9b596c97cd943618ea242df36bd8d4a781b9c610379a0" 237010408 509850184 "claude-agent-acp")])

(define-agent claude "Claude" '("claude-agent-acp") [session-meta (claude-session-meta)] [reading-meta (claude-reading-meta)]
  [reading-options '(("mode" . "default"))] [full-meta (claude-full-meta)] [full-options '(("mode" . "bypassPermissions"))] [download claude-adapter])

(define-record-type (%mode %make-mode mode?)
  (sealed #t)
  (fields (immutable id mode-id) (immutable name mode-name) (immutable description mode-description)))

(define-record-type (%config-option %make-config-option config-option?)
  (sealed #t)
  (fields (immutable id config-option-id) (immutable name config-option-name) (immutable category %config-option-category)
          (immutable value config-option-value) (immutable choices config-option-choices)))

(define-record-type (%config-choice %make-config-choice config-choice?)
  (sealed #t)
  (fields (immutable value config-choice-value) (immutable name config-choice-name)
          (immutable description config-choice-description)))

(define-record-type (%slash-command %make-slash-command slash-command?)
  (sealed #t)
  (fields (immutable name slash-command-name) (immutable description slash-command-description)))

(define-record-type (%plan-entry %make-plan-entry plan-entry?)
  (sealed #t)
  (fields (immutable text plan-entry-text) (immutable status plan-entry-status)))

(define-record-type (%usage %make-usage usage?)
  (sealed #t)
  (fields (immutable used usage-used) (immutable size usage-size) (immutable cost usage-cost)))

(define-record-type (%saved-session %make-saved-session saved-session?)
  (sealed #t)
  (fields (immutable id saved-session-id) (immutable title saved-session-title)
          (immutable updated saved-session-updated)))

(define-record-type (%item %make-item %item?)
  (fields (immutable key item-key)))

(define-record-type (%user-message %make-user-message user-message?)
  (parent %item) (sealed #t)
  (fields (immutable text user-message-text) (immutable images user-message-images)))

(define-record-type (%reply %make-reply reply?)
  (parent %item) (sealed #t)
  (fields (immutable text reply-text) (immutable images reply-images)))

(define-record-type (%thought %make-thought thought?)
  (parent %item) (sealed #t)
  (fields (immutable text thought-text)))

(define-record-type (%tool-call %make-tool-call tool-call?)
  (parent %item) (sealed #t)
  (fields (immutable id tool-call-id) (immutable title tool-call-title) (immutable kind tool-call-kind)
          (immutable status tool-call-status) (immutable input tool-call-input) (immutable content tool-call-content)
          (immutable locations tool-call-locations) (immutable declined? tool-call-declined?)))

(define-record-type (%subagent-call %make-subagent-call subagent-call?)
  (parent %item) (sealed #t)
  (fields (immutable session subagent-call-session) (immutable title subagent-call-title)
          (immutable status subagent-call-status)))

(define-record-type (%notice %make-notice notice?)
  (parent %item) (sealed #t)
  (fields (immutable level notice-level) (immutable text notice-text)))

(define-record-type (%diff %make-diff diff?)
  (sealed #t)
  (fields (immutable path diff-path) (immutable old-text diff-old-text) (immutable new-text diff-new-text)))

;; data is base64, and name the address an agent gave with it, or #f.
(define-record-type (%image %make-image image?)
  (sealed #t)
  (fields (immutable type image-type) (immutable data image-data) (immutable name image-name)))

(define (image type data)
  (unless (and (string? type) (string? data))
    (assertion-violation 'acp/client:image "not a media type and base64" type data))
  (%make-image type data #f))

;; What is said with images, which is told of and given back as it was
;; given; what is said without any is a string.
(define-record-type (%said %make-said said?)
  (sealed #t)
  (fields (immutable text said-text) (immutable images said-images)))

(define (said text images)
  (unless (string? text)
    (assertion-violation 'acp/client:said "not a string" text))
  (unless (and (list? images) (for-all image? images))
    (assertion-violation 'acp/client:said "not a list of images" images))
  (%make-said text images))

(define-record-type (%omission %make-omission omission?)
  (sealed #t)
  (fields (immutable kind omission-kind) (immutable name omission-name)))

(define-record-type (%question %make-question question?)
  (fields (immutable number %question-number) (immutable session question-session) (immutable id question-id)
          (mutable resume %question-resume %question-resume-set!)))

(define-record-type (%permission %make-permission permission?)
  (parent %question) (sealed #t)
  (fields (immutable tool-call permission-tool-call) (immutable options permission-options)))

(define-record-type (%form %make-form form?)
  (parent %question) (sealed #t)
  (fields (immutable message form-message) (immutable fields form-fields)))

(define-record-type (%visit %make-visit visit?)
  (parent %question) (sealed #t)
  (fields (immutable message visit-message) (immutable url visit-url)))

(define-enumeration field-kind (one several text yes-no number integer) %field-kinds)

;; begins? says that the agent gave a default, which may be #f for a yes or
;; no.
(define-record-type (%field %make-field field?)
  (sealed #t)
  (fields (immutable name field-name) (immutable title field-title) (immutable description field-description) (immutable kind field-kind-of)
          (immutable choices field-choices) (immutable begins? field-begins?) (immutable default field-default) (immutable required? field-required?)
          (immutable companion field-companion)))

(define-record-type (%field-choice %make-field-choice field-choice?)
  (sealed #t)
  (fields (immutable value field-choice-value) (immutable title field-choice-title) (immutable description field-choice-description)
          (immutable preview field-choice-preview)))

(define-record-type (%permission-option %make-permission-option permission-option?)
  (sealed #t)
  (fields (immutable id %permission-option-id) (immutable name permission-option-name)
          (immutable kind permission-option-kind)))

(module %internals
  (make-link link? link-agent link-connection link-connection-set! link-ready? link-ready?-set!
   link-takes-prompts? link-takes-prompts?-set! link-steers? link-steers?-set! link-can-close? link-can-close?-set!
   link-can-fork? link-can-fork?-set! link-takes-images? link-takes-images?-set! link-login-text link-login-text-set!
   link-waiters link-waiters-set! link-holds link-holds-set! link-stopped? link-stopped?-set! link-ran link-ran-set!
   make-session session-record? %session-agent %session-directory %session-id %session-id-set!
   %session-title %session-title-set! %session-activity %session-activity-set!
   %session-last-stop %session-stopped-at %session-stop! %session-link %session-link-set!
   %session-set-up? %session-set-up?-set! %session-exited? %session-exited?-set!
   %session-modes %session-modes-set! %session-mode %session-mode-set!
   %session-options %session-options-set! %session-commands %session-commands-set! %session-plan %session-plan-set!
   %session-usage %session-usage-set! %session-user-config %session-user-config-set!
   %session-prompts %session-prompts-set! %session-follow-ups %session-follow-ups-set!
   %session-questions %session-questions-set! %session-entries %session-entries-set! %session-keys
   %session-pass %session-pass-set! %session-loading? %session-loading?-set! %session-cache %session-cache-set!
   %session-waiters %session-waiters-set! %session-cancelling? %session-cancelling?-set!
   %session-cursors %session-pending-cursors %session-pending-cursors-set! %session-steered
   %session-parent %session-announced %session-announced-set! %session-listed? %session-listed?-set!
   %session-subagents %session-subagents-set! %session-reads-only? %session-reads-only?-set!
   %session-unattended? %session-unattended?-set!
   make-prompt prompt-said
   make-entry entry-kind entry-key entry-pieces entry-pieces-set! entry-item entry-item-set!
   make-pass pass-last pass-last-set! pass-counters
   ref)

  (define-record-type (link make-link link?)
    (sealed #t)
    (fields agent (mutable connection) (mutable ready?) (mutable takes-prompts?) (mutable steers?)
            (mutable can-close?) (mutable can-fork?) (mutable takes-images?) (mutable login-text) (mutable waiters) (mutable holds)
            (mutable stopped?) (mutable ran))
    (protocol
      (lambda (new)
        (lambda (agent)
          (new agent #f #f #f #f #f #f #t #f '() 0 #f #f)))))

  (define-record-type (%session make-session session-record?)
    (sealed #t)
    (fields agent directory
            (mutable id) (mutable title) (mutable activity) (mutable last-stop) (mutable stopped-at) (mutable link)
            (mutable set-up?) (mutable exited?)
            (mutable modes) (mutable mode) (mutable options) (mutable commands) (mutable plan) (mutable usage)
            (mutable user-config) (mutable prompts) (mutable follow-ups) (mutable questions)
            (mutable entries) keys (mutable pass) (mutable loading?) (mutable cache) (mutable waiters)
            (mutable cancelling?) cursors (mutable pending-cursors) steered
            parent (mutable announced) (mutable listed?) (mutable subagents) (mutable reads-only?) (mutable unattended?))
    (protocol
      (lambda (new)
        (lambda (agent directory id parent)
          (new agent directory id #f (activity starting) #f #f #f #f #f '() #f '() '() '() #f '() '() '() '()
               '() (make-hashtable equal-hash equal?) (make-pass) #f #f '() #f (make-hashtable equal-hash equal?) '()
               (make-hashtable equal-hash equal?) parent '() #f '() #f #f)))))

  (define (%session-stop! s stop)
    (%session-last-stop-set! s stop)
    (%session-stopped-at-set! s (and stop (current-time 'time-utc))))

  ;; An answer finds its prompt by eq?, since two prompts may hold one
  ;; text.
  (define-record-type (prompt make-prompt prompt?)
    (sealed #t)
    (fields said))

  ;; A reply's or thought's pieces are kept newest first and joined when
  ;; its item is made, since joining them at each chunk would copy the
  ;; reply each time.
  (define-record-type (entry make-entry entry?)
    (sealed #t)
    (fields kind key (mutable pieces) (mutable item)))

  (define-record-type (pass make-pass pass?)
    (sealed #t)
    (fields (mutable last) counters)
    (protocol (lambda (new) (lambda () (new #f (make-hashtable equal-hash equal?))))))

  (define (ref object key)
    (let ([pair (and (pair? object) (assoc key object))])
      (and pair (not (eq? (cdr pair) 'null)) (cdr pair)))))

(import %internals)

(define %links '())

(define %sessions '())

(define %reopened (make-weak-eq-hashtable))

(define %agent-logins (make-eq-hashtable))

(define (%sessions-with change)
  (lambda (entries)
    (map (lambda (e) (let ([e (vector-copy e)]) (vector-set! e 1 (change (vector-ref e 1))) e)) entries)))

(saved:define-saved %saved-sessions '() (lambda (v) (and (list? v) (for-all vector? v)))
  (%sessions-with files:portable-path) (%sessions-with files:expanded-path))

;; A turn ends with Tuna, so the next Tuna has to know which sessions had
;; one: pairs of an agent's name and a session's id.
(saved:define-saved %interrupted-sessions '()
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (symbol? (car e)) (string? (cdr e)))) v))))

;; Kept apart from the open sessions, since a session loaded again after
;; it closed must start with the options set in it.
(saved:define-saved %chosen-options '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e) (fx= (vector-length e) 3) (symbol? (vector-ref e 0)) (string? (vector-ref e 1))
                         (%config-options? (vector-ref e 2))))
                  v))))

;; A session outlives the chat that made it, so one that is loaded again
;; gets no more access than it had: pairs of an agent's name and an id.
(saved:define-saved %reading-sessions '()
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (symbol? (car e)) (string? (cdr e)))) v))))

(define (%reading-session? agent-name id) (and (member (cons agent-name id) (%reading-sessions)) #t))

(define (%note-reading! s)
  (let ([e (cons (%session-agent s) (%session-id s))])
    (when (and (%session-reads-only? s) (not (member e (%reading-sessions))))
      (saved:set! %reading-sessions (cons e (%reading-sessions))))))

(define (%check-session who v)
  (unless (session-record? v)
    (assertion-violation who "not a session" v)))

(define (%check-agent-name who v)
  (unless (and (symbol? v) (tables:ref agents v #f))
    (assertion-violation who "not an agent of acp/client:agents" v)))

(define (%absolute? v) (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)))

(define (%check-directory who v)
  (unless (%absolute? v)
    (assertion-violation who "not an absolute path" v)))

(define (%check-here who directory)
  (unless (string=? (paths:computer directory) "/")
    (error who (string-append "An agent, not yet on another computer: " directory))))

(define (%refusal who message)
  (condition (%make-refused) (make-who-condition who) (make-message-condition message)))

(define (%refuse who message) (raise (%refusal who message)))

(define (%title-of agent-name)
  (let ([a (tables:ref agents agent-name #f)])
    (if a (%agent-title a) (symbol->string agent-name))))

(define (%title s) (%title-of (%session-agent s)))

(define (agent-title agent-name)
  (%check-agent-name 'acp/client:agent-title agent-name)
  (%title-of agent-name))

(define (agent-command agent-name)
  (%check-agent-name 'acp/client:agent-command agent-name)
  (%agent-command (tables:ref agents agent-name #f)))

(define (%message-of e)
  (cond
    [(not (message-condition? e)) "it gave no reason"]
    [(and (format-condition? e) (irritants-condition? e)) (apply format (condition-message e) (condition-irritants e))]
    [else (condition-message e)]))

(define (%chosen-options-of agent-name id)
  (let ([e (find (lambda (e) (and (eq? (vector-ref e 0) agent-name) (equal? (vector-ref e 1) id))) (%chosen-options))])
    (if e (vector-ref e 2) '())))

(define (%save-interrupted!)
  (let ([busy (map (lambda (s) (cons (%session-agent s) (%session-id s))) (filter %working? (filter %session-id %sessions)))])
    (unless (equal? busy (%interrupted-sessions))
      (saved:set! %interrupted-sessions busy))))

(define (%save!)
  (let ([open (filter %session-id %sessions)])
    (for-each %note-reading! open)
    (saved:set! %saved-sessions
      (map (lambda (s) (vector (%session-agent s) (%session-directory s) (%session-id s))) open))
    (%save-interrupted!)
    (saved:set! %chosen-options
      (append
        (map (lambda (s) (vector (%session-agent s) (%session-id s) (%session-user-config s)))
             (filter (lambda (s) (pair? (%session-user-config s))) open))
        (remp (lambda (e)
                (exists (lambda (s) (and (eq? (%session-agent s) (vector-ref e 0)) (equal? (%session-id s) (vector-ref e 1)))) open))
              (%chosen-options))))))

(define (%entry-text e) (apply string-append (reverse (filter string? (entry-pieces e)))))

(define (%entry-images e) (reverse (filter image? (entry-pieces e))))

(define (%entry-item e)
  (or (entry-item e)
      (let ([item (case (entry-kind e)
                    [(user) (%make-user-message (entry-key e) (%entry-text e) (%entry-images e))]
                    [(reply) (%make-reply (entry-key e) (%entry-text e) (%entry-images e))]
                    [else (%make-thought (entry-key e) (%entry-text e))])])
        (entry-item-set! e item)
        item)))

(define (%transcript s)
  (or (%session-cache s)
      (let ([items (reverse (map %entry-item (%session-entries s)))])
        (%session-cache-set! s items)
        items)))

(define (%place s) (length (%session-entries s)))

(define (%add-entry! s e)
  (%session-entries-set! s (cons e (%session-entries s)))
  (hashtable-set! (%session-keys s) (entry-key e) e)
  (%session-cache-set! s #f)
  (when (and (eq? (entry-kind e) 'user) (pair? (%session-pending-cursors s)))
    (%place-cursors! s)))

;; A cursor marks the place before one of your messages, where a fork can
;; start. A live prompt is never echoed, so its cursor follows the entity
;; before it instead of naming it, and a text sent while a turn runs shows
;; only once the prompt before it is answered, so the cursor may come
;; first. A turn that reports nothing leaves the next prompt's cursor on
;; the same entity, so the newest of your prompts after it is the one.
(define (%anchor-entry s anchor)
  (let ([type (ref anchor "type")])
    (cond
      [(equal? type "tool_call") (hashtable-ref (%session-keys s) (ref anchor "toolCallId") #f)]
      [(assoc type '(("agent_message" . reply) ("agent_thought" . thought) ("user_message" . user)))
       => (lambda (pair)
            (let ([id (ref anchor "messageId")])
              (find (lambda (e)
                      (let ([key (entry-key e)]) (and (pair? key) (eq? (car key) (cdr pair)) (equal? (cadr key) id))))
                    (%session-entries s))))]
      [else #f])))

(define (%cursor-message s anchor)
  (let ([e (%anchor-entry s anchor)])
    (and e
         (if (equal? (ref anchor "position") "before")
             (and (eq? (entry-kind e) 'user) e)
             (let loop ([entries (%session-entries s)])
               (let ([n (car entries)])
                 (cond
                   [(eq? n e) #f]
                   [(and (eq? (entry-kind n) 'user) (not (hashtable-contains? (%session-cursors s) (entry-key n)))
                         (not (hashtable-contains? (%session-steered s) (entry-key n))))
                    n]
                   [else (loop (cdr entries))])))))))

(define (%place-cursors! s)
  (%session-pending-cursors-set! s
    (reverse
      (fold-left (lambda (waiting pending)
                   (let ([message (%cursor-message s (cdr pending))])
                     (cond
                       [message (hashtable-set! (%session-cursors s) (entry-key message) (car pending)) waiting]
                       [else (cons pending waiting)])))
                 '() (%session-pending-cursors s)))))

(define (%touched! s e)
  (entry-item-set! e #f)
  (%session-cache-set! s #f))

(define (%notice! s level text)
  (let ([key (%place s)])
    (%add-entry! s (make-entry 'notice key '() (%make-notice key level text)))))

;; A steered text gets no cursor, so it is marked before it is added,
;; where a waiting cursor would otherwise take it.
(define (%user-message! s v steered?)
  (let ([key (%place s)])
    (if steered?
        (hashtable-set! (%session-steered s) key #t)
        (%unlist-resting! s))
    (%add-entry! s (make-entry 'user key (if (said? v) (append (reverse (said-images v)) (list (said-text v))) (list v)) #f))
    (pass-last-set! (%session-pass s) #f)))

(define (%clear-transcript! s)
  (%session-entries-set! s '())
  (hashtable-clear! (%session-keys s))
  (hashtable-clear! (%session-cursors s))
  (hashtable-clear! (%session-steered s))
  (%session-subagents-set! s '())
  (%session-pending-cursors-set! s '())
  (%session-pass-set! s (make-pass))
  (%session-cache-set! s #f))

;; A run of one kind of chunk in one message is one item, until another
;; item arrives; its key is its kind, the message's id and its place among
;; that message's runs of its kind, since Claude's thinking and the text
;; after it come in one API message and carry one id. An agent that sends
;; no message id has runs keyed by their place in the transcript.
(define (%run-key s kind message-id)
  (let* ([pass (%session-pass s)] [last (pass-last pass)])
    (cond
      [message-id
       (if (and (pair? last) (eq? (car last) kind) (equal? (cadr last) message-id))
           last
           (let* ([counter (cons kind message-id)] [n (hashtable-ref (pass-counters pass) counter 0)])
             (hashtable-set! (pass-counters pass) counter (fx+ n 1))
             (list kind message-id n)))]
      [(and (fixnum? last) (let ([e (hashtable-ref (%session-keys s) last #f)]) (and e (eq? (entry-kind e) kind)))) last]
      [else (%place s)])))

(define (%chunk! s kind message-id piece)
  (let* ([key (%run-key s kind message-id)] [e (hashtable-ref (%session-keys s) key #f)])
    (pass-last-set! (%session-pass s) key)
    (cond
      [e
       (entry-pieces-set! e (cons piece (entry-pieces e)))
       (%touched! s e)]
      [else (%add-entry! s (make-entry kind key (list piece) #f))])))

(define (%tool-status-of v)
  (cond
    [(equal? v "in_progress") (tool-status running)]
    [(equal? v "completed") (tool-status done)]
    [(equal? v "failed") (tool-status failed)]
    [else (tool-status pending)]))

(define (%tool-kind-of v)
  (cond
    [(and (string? v) (assoc v '(("read" . read) ("edit" . edit) ("delete" . delete) ("move" . move)
                                  ("search" . search) ("execute" . execute) ("think" . think) ("fetch" . fetch)
                                  ("switch_mode" . switch-mode))))
     => cdr]
    [else (tool-kind other)]))

(define (%content-of v)
  (if (vector? v)
      (map %content-part-of (vector->list v))
      (list (%make-omission (content-kind other) #f))))

(define (%content-part-of part)
  (let ([type (ref part "type")] [block (ref part "content")])
    (cond
      [(and (equal? type "diff") (string? (ref part "path")) (string? (ref part "newText"))
            (or (not (ref part "oldText")) (string? (ref part "oldText"))))
       (%make-diff (ref part "path") (ref part "oldText") (ref part "newText"))]
      [(not (equal? type "content")) (%omission-of part)]
      [(and (equal? (ref block "type") "text") (string? (ref block "text"))) (ref block "text")]
      [(%image-of block)]
      [else (%omission-of block)])))

(define (%string-or-false v) (and (string? v) v))

(define (%image-of block)
  (let ([data (and (equal? (ref block "type") "image") (ref block "data"))])
    (and (string? data) (not (string=? data ""))
         (%make-image (or (%string-or-false (ref block "mimeType")) "") data (%string-or-false (ref block "uri"))))))

(define (%omission-of part)
  (let ([type (ref part "type")])
    (let-values ([(kind name)
                  (cond
                    [(equal? type "image") (values (content-kind image) (ref part "uri"))]
                    [(equal? type "audio") (values (content-kind audio) #f)]
                    [(equal? type "resource_link") (values (content-kind link) (ref part "uri"))]
                    [(equal? type "resource") (values (content-kind file) (ref (ref part "resource") "uri"))]
                    [(equal? type "terminal") (values (content-kind terminal) (ref part "terminalId"))]
                    [(equal? type "session") (values (content-kind session) (ref part "sessionId"))]
                    [else (values (content-kind other) type)])])
      (%make-omission kind (and (string? name) name)))))

(define (%locations-of v)
  (if (vector? v)
      (map (lambda (l) (cons (let ([path (ref l "path")]) (if (string? path) path "")) (let ([line (ref l "line")]) (and (fixnum? line) line))))
           (vector->list v))
      '()))

(define (%merged-tool old update)
  (let ([field (lambda (key old-value convert)
                 (let ([pair (assoc key update)])
                   (if (and pair (not (eq? (cdr pair) 'null))) (convert (cdr pair)) old-value)))])
    (%make-tool-call (item-key old) (tool-call-id old)
      (field "title" (tool-call-title old) (lambda (v) (if (string? v) v (tool-call-title old))))
      (field "kind" (tool-call-kind old) %tool-kind-of)
      (field "status" (tool-call-status old) %tool-status-of)
      (field "rawInput" (tool-call-input old) values)
      (field "content" (tool-call-content old) %content-of)
      (field "locations" (tool-call-locations old) %locations-of)
      (tool-call-declined? old))))

(define (%new-tool id) (%make-tool-call id id "" (tool-kind other) (tool-status pending) '() '() '() #f))

;; An agent says of a call you declined only that it failed.
(define (%note-declined! s id)
  (let* ([e (hashtable-ref (%session-keys s) id #f)] [call (and e (entry-item e))])
    (when (tool-call? call)
      (entry-item-set! e
        (%make-tool-call (item-key call) id (tool-call-title call) (tool-call-kind call) (tool-call-status call) (tool-call-input call)
          (tool-call-content call) (tool-call-locations call) #t))
      (%session-cache-set! s #f))))

(define (%tool! s update)
  (let* ([id (or (ref update "toolCallId") "")] [e (hashtable-ref (%session-keys s) id #f)])
    (cond
      [e
       (let* ([old (entry-item e)] [new (%merged-tool old update)])
         (entry-item-set! e new)
         (%session-cache-set! s #f)
         (when (and (not (%session-loading? (%root s)))
                    (memq (tool-call-status old) (list (tool-status pending) (tool-status running)))
                    (memq (tool-call-status new) (list (tool-status done) (tool-status failed))))
           (tool-call-ended s new)))]
      [else
       (%add-entry! s (make-entry 'tool id '() (%merged-tool (%new-tool id) update)))
       (pass-last-set! (%session-pass s) id)])))

;; An image that an agent gives by its address is that address: it is
;; fetched for nobody.
(define (%piece-of content)
  (let ([type (ref content "type")])
    (cond
      [(equal? type "text") (or (ref content "text") "")]
      [(%image-of content)]
      [(member type '("resource_link" "image")) (or (ref content "uri") "")]
      [else ""])))

(define (%plan-status-of v)
  (cond
    [(equal? v "in_progress") (plan-status in-progress)]
    [(equal? v "completed") (plan-status completed)]
    [else (plan-status pending)]))

(define (%choices-of v)
  (if (vector? v)
      (apply append
        (map (lambda (c)
               (if (vector? (ref c "options"))
                   (%choices-of (ref c "options"))
                   (let ([value (ref c "value")])
                     (if (string? value)
                         (list (%make-config-choice value (or (ref c "name") value) (ref c "description")))
                         '()))))
             (vector->list v)))
      '()))

(define (%options-of v)
  (if (vector? v)
      (filter values
        (map (lambda (o)
               (and (vector? (ref o "options"))
                    (%make-config-option (or (ref o "id") "") (or (ref o "name") (ref o "id") "") (ref o "category")
                                         (let ([value (ref o "currentValue")]) (if (string? value) value ""))
                                         (%choices-of (ref o "options")))))
             (vector->list v)))
      '()))

(define (%modes-of v)
  (let ([available (and (pair? v) (ref v "availableModes"))])
    (if (vector? available)
        (map (lambda (m) (%make-mode (or (ref m "id") "") (or (ref m "name") (ref m "id") "") (ref m "description")))
             (vector->list available))
        '())))

(define (%mode-named s id)
  (find (lambda (m) (equal? (mode-id m) id)) (%session-modes s)))

(define (%apply-setup! s result)
  (let ([modes (ref result "modes")])
    (when (pair? modes)
      (%session-modes-set! s (%modes-of modes))
      (%session-mode-set! s (%mode-named s (ref modes "currentModeId")))))
  (when (vector? (ref result "configOptions"))
    (%session-options-set! s (%options-of (ref result "configOptions")))))

;; An update of a kind not named here is left alone, as ACP lets an agent
;; send kinds a client asked for, and Claude's adapter sends some unasked.
;; The agent echoes no prompt this plugin sends, so your messages come
;; from it only in a load's replay.
(define (%apply-update! s update)
  (let ([kind (ref update "sessionUpdate")])
    (cond
      [(equal? kind "agent_message_chunk")
       (%chunk! s 'reply (ref update "messageId") (%piece-of (ref update "content")))]
      [(equal? kind "agent_thought_chunk")
       (%chunk! s 'thought (ref update "messageId") (%piece-of (ref update "content")))]
      [(equal? kind "user_message_chunk")
       (when (%session-loading? s)
         (%chunk! s 'user (ref update "messageId") (%piece-of (ref update "content"))))]
      ;; What an agent tells its subagent is told in both their sessions,
      ;; and is the subagent's to answer, as your message is the agent's.
      [(equal? kind "session_message")
       (when (and (%session-parent s) (equal? (ref update "recipientSessionId") (%session-id s)) (vector? (ref update "content")))
         (vector-for-each (lambda (content) (%chunk! s 'user (ref update "messageId") (%piece-of content))) (ref update "content")))]
      [(or (equal? kind "tool_call") (equal? kind "tool_call_update")) (%tool! s update)]
      [(equal? kind "plan")
       (%session-plan-set! s
         (let ([entries (ref update "entries")])
           (if (vector? entries)
               (map (lambda (e) (%make-plan-entry (or (ref e "content") "") (%plan-status-of (ref e "status"))))
                    (vector->list entries))
               '())))]
      [(equal? kind "usage_update")
       (let ([used (ref update "used")] [size (ref update "size")] [cost (ref update "cost")])
         (when (and (integer? used) (integer? size) (> size 0))
           (%session-usage-set! s (%make-usage used size (let ([amount (and (pair? cost) (ref cost "amount"))])
                                                           (and (real? amount) amount))))))]
      [(equal? kind "cursor_update")
       (let ([id (ref update "cursorId")] [anchor (ref update "anchor")] [capabilities (ref update "capabilities")])
         (when (and (string? id) (pair? anchor) (pair? capabilities) (assoc "fork" capabilities))
           (%session-pending-cursors-set! s (append (%session-pending-cursors s) (list (cons id anchor))))
           (%place-cursors! s)))]
      [(equal? kind "session_info_update")
       (let ([title (ref update "title")])
         (when (string? title) (%session-title-set! s title)))]
      [(equal? kind "subagent_update") (%subagent-update! s update)]
      [(equal? kind "current_mode_update")
       (%session-mode-set! s (or (%mode-named s (ref update "currentModeId")) (%session-mode s)))]
      [(equal? kind "config_option_update")
       (when (vector? (ref update "configOptions"))
         (%session-options-set! s (%options-of (ref update "configOptions"))))]
      [(equal? kind "available_commands_update")
       (%session-commands-set! s
         (let ([commands (ref update "availableCommands")])
           (if (vector? commands)
               (map (lambda (c) (%make-slash-command (or (ref c "name") "") (or (ref c "description") "")))
                    (vector->list commands))
               '())))])))

;;; Subagents

;; What was announced of a subagent is kept as sent, since each update is a
;; patch: a field left out stays and null clears it.
(define (%patched announced update)
  (append (remp (lambda (field) (eq? (cdr field) 'null)) update)
          (remp (lambda (field) (assoc (car field) update)) announced)))

(define (%subagent-state s) (ref (%session-announced s) "state"))

(define (%state-is? state name) (equal? (ref state "state") name))

;; What arrives while a session loads is its history, which says nothing of
;; the state its subagents are in now.
(define (%subagent-update! parent update)
  (let* ([id (ref update "sessionId")] [link (%session-link parent)] [known (%session-on link id)]
         [history? (%session-loading? (%root parent))]
         [fields (filter (lambda (field) (member (car field) (if history? '("title" "cwd") '("title" "cwd" "state")))) update)])
    (when (and (string? id) (or (not known) (eq? (%session-parent known) parent)))
      (let* ([s (or known (%add-subagent! parent id (%turn-begun? (%root parent))))] [before (%subagent-state s)])
        (%session-announced-set! s (%patched (%session-announced s) fields))
        (unless (equal? before (%subagent-state s))
          (%subagent-state-changed! s before (%subagent-state s)))
        (%note-call! s)))))

;; An agent may keep the call that started a subagent to itself, as Claude
;; does, so the announcement is what says where it was made.
(define (%note-call! s)
  (let* ([parent (%session-parent s)] [key (list 'subagent (%session-id s))]
         [e (hashtable-ref (%session-keys parent) key #f)] [old (and e (entry-item e))]
         [title (let ([title (session-title s)]) (or title "Subagent"))]
         [status (%call-status s)])
    (cond
      [(not e)
       (%add-entry! parent (make-entry 'tool key '() (%make-subagent-call key s title status)))
       (pass-last-set! (%session-pass parent) key)]
      [(not (and (string=? title (subagent-call-title old)) (eq? status (subagent-call-status old))))
       (entry-item-set! e (%make-subagent-call key s title status))
       (%session-cache-set! parent #f)])))

(define (%call-status s)
  (let ([state (%subagent-state s)])
    (cond
      [(or (%state-is? state "running") (%state-is? state "requires_action"))
       (if (%session-exited? s) (tool-status failed) (tool-status running))]
      [(and (%state-is? state "idle") (member (ref state "stopReason") '("error" "cancelled"))) (tool-status failed)]
      [else (tool-status done)])))

(define (%add-subagent! parent id listed?)
  (let ([s (make-session (%session-agent parent) #f id parent)])
    (%session-link-set! s (%session-link parent))
    (%session-set-up?-set! s #t)
    (when listed? (%list! s))
    (%session-subagents-set! parent (append (%session-subagents parent) (list s)))
    s))

;; Before a turn, as after a load, an agent may tell of a subagent whose
;; work ended long ago, which is no end of anything.
(define (%turn-begun? s)
  (or (pair? (%session-prompts s)) (not (memq (%session-last-stop s) (list #f (stop interrupted))))))

(define (%subagent-state-changed! s before after)
  (let ([idle? (%state-is? after "idle")])
    (when (and after (or before (not idle?))) (%list! s))
    (%session-stop! s (and idle? (%session-listed? s) (%reported-stop (ref after "stopReason"))))
    (when (eq? (%session-last-stop s) (stop error))
      (%notice! s 'error (let ([message (ref (ref after "error") "message")]) (if (string? message) message "It gave no reason"))))
    (when (eq? (%session-last-stop s) (stop cancelled))
      (%cancel-questions! s))))

(define (%reported-stop v)
  (cond
    [(equal? v "error") (stop error)]
    [(member v '("end_turn" "max_tokens" "max_turn_requests" "refusal" "cancelled")) (%stop-of v)]
    [else #f]))

(define (%list! s)
  (when (%session-parent s)
    (%session-listed?-set! s #t)
    (%list! (%session-parent s))))

(define (%listed-subagents s) (filter %session-listed? (%session-subagents s)))

(define (%unlist-resting! s)
  (for-each
    (lambda (c)
      (%unlist-resting! c)
      (%session-listed?-set! c (or (%working? c) (pair? (%listed-subagents c)))))
    (%session-subagents s)))

(define (%activity-of s) (if (%session-parent s) (%activity-now s) (%session-activity s)))

(define (%working? s) (and (memq (%activity-of s) (list (activity working) (activity waiting))) #t))

(define (%any-working? s) (exists %working? (%family s)))

(define (session-working? s)
  (%check-session 'acp/client:session-working? s)
  (%working? s))

;; An idle session loses nothing at a quit, since it opens again on its
;; session, so a quit asks about the agent only while a turn or a subagent
;; runs.
(define (%refresh-query! link)
  (when (%link-running? link)
    (processes:set-query-on-exit! (jsonrpc:connection-process (link-connection link))
      (exists %any-working? (%sessions-of link)))))

(define (%activity-now s)
  (cond
    [(%session-exited? s) (activity exited)]
    [(not (%session-set-up? s)) (activity starting)]
    [(pair? (%session-questions s)) (activity waiting)]
    [(%session-parent s)
     (let ([state (%subagent-state s)])
       (cond
         [(%state-is? state "running") (activity working)]
         [(%state-is? state "requires_action") (activity waiting)]
         [(%state-is? state "idle") (activity idle)]
         [else (activity unknown)]))]
    [(pair? (%session-prompts s)) (activity working)]
    [else (activity idle)]))

(define (%refresh-activity! s)
  (let ([old (%session-activity s)] [new (%activity-now s)])
    (unless (eq? old new)
      (%session-activity-set! s new)
      (when (%session-link s) (%refresh-query! (%session-link s)))
      (%save-interrupted!)
      (activity-changed s old new))))

(define (%changed! s)
  (let ([root (%root s)])
    (%refresh-activity! root)
    (when (pair? (%session-subagents root)) (%refresh-query! (%session-link root)))
    (session-changed root)))

(define (%wake! s outcome)
  (let ([waiters (%session-waiters s)])
    (%session-waiters-set! s '())
    (for-each (lambda (resume) (resume outcome)) waiters)))

(define (%link-running? link)
  (and link (not (link-stopped? link)) (link-connection link) (jsonrpc:running? (link-connection link)) #t))

;; A link whose program is still being downloaded has no connection yet.
(define (%link-live? link)
  (and link (not (link-stopped? link)) (or (not (link-connection link)) (jsonrpc:running? (link-connection link))) #t))

(define (%running-link agent-name)
  (find (lambda (link) (and (eq? (link-agent link) agent-name) (not (link-stopped? link)))) %links))

(define (%sessions-of link) (filter (lambda (s) (eq? (%session-link s) link)) %sessions))

(define (%root s) (if (%session-parent s) (%root (%session-parent s)) s))

(define (%family s) (cons s (apply append (map %family (%session-subagents s)))))

(define (%session-on link id)
  (and (string? id)
       (find (lambda (s) (equal? (%session-id s) id)) (apply append (map %family (%sessions-of link))))))

(define (%handlers link)
  (jsonrpc:handlers
    [request (lambda (c method params) (%agent-request link method params))]
    [notification (lambda (c method params) (%notified link method params))]
    [exit (lambda (c status) (%link-exited! link status))]))

;; As acp, so what an answer's handler changes is acp's, not that of the
;; REPL, whose command sent the request.
(define (%send-async! link method params on-result on-error)
  (call-as-owner %self
    (lambda () (jsonrpc:request-async (link-connection link) method params on-result on-error))))

(define (%start-program! link a program directory)
  (link-connection-set! link
    (call-as-owner %self
      (lambda ()
        (jsonrpc:start (%agent-title a) (cons program (cdr (%agent-command a))) (%handlers link)
          (processes:options [directory directory] [environment (%agent-environment a)])
          (jsonrpc:framing lines)))))
  (%send-async! link "initialize"
    '(("protocolVersion" . 1)
      ("clientCapabilities" . (("elicitation" . (("form" . ()) ("url" . ()))) ("fs" . (("readTextFile" . #f) ("writeTextFile" . #f))) ("terminal" . #f)
                               ("session" . (("cursors" . ()))) ("subagents" . ())))
      ("clientInfo" . (("name" . "tuna") ("title" . "Tuna") ("version" . "1"))))
    (lambda (result) (%initialized! link result))
    (lambda (e) (unless (jsonrpc:ended? e) (%initialize-refused! link e)))))

;; Asking and downloading pause, so they run in a task of acp's; the
;; sessions may all close meanwhile, which stops the link.
(define (%fetch-and-start! link a directory)
  (let ([program (guard (c [(not (cancelled? c))
                            (%end-link! link (format "~a could not start: ~a" (%agent-title a) (%message-of c)))
                            #f])
                   (downloads:fetch! (%agent-download a)))])
    (when (and program (not (link-stopped? link)))
      (unless (equal? program (processes:program-path (car (%agent-command a))))
        (link-ran-set! link program))
      (%start-program! link a program directory))))

(define (%start-link! agent-name directory)
  (let* ([a (tables:ref agents agent-name #f)] [link (make-link agent-name)])
    (set! %links (cons link %links))
    (if (%agent-download a)
        (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%fetch-and-start! link a directory)))))
        (%start-program! link a (car (%agent-command a)) directory))
    link))

(define (%link-for! agent-name directory)
  (or (%running-link agent-name) (%start-link! agent-name directory)))

(define (%initialized! link result)
  (let* ([capabilities (or (ref result "agentCapabilities") '())]
         [sessions (or (ref capabilities "sessionCapabilities") '())]
         [methods (ref result "authMethods")])
    (link-takes-prompts?-set! link (eq? #t (ref (ref (ref capabilities "_meta") "claudeCode") "promptQueueing")))
    (link-steers?-set! link (eq? #t (ref (ref (ref result "_meta") "steering") "supported")))
    (link-can-close?-set! link (and (assoc "close" sessions) #t))
    (link-can-fork?-set! link (and (assoc "fork" sessions) #t))
    (link-takes-images?-set! link (eq? #t (ref (ref capabilities "promptCapabilities") "image")))
    (link-login-text-set! link
      (and (vector? methods) (fx> (vector-length methods) 0)
           (let ([m (vector-ref methods 0)]) (or (ref m "description") (ref m "name")))))
    (link-ready?-set! link #t)
    (let ([waiters (reverse (link-waiters link))])
      (link-waiters-set! link '())
      (for-each (lambda (thunk) (thunk)) waiters))))

(define (%end-link! link text)
  (let ([sessions (%sessions-of link)])
    (%stop-link! link)
    (for-each
      (lambda (s)
        (%exit-session! s)
        (%notice! s 'error text)
        (%changed! s))
      sessions)
    (%release-waiters! link)))

(define (%initialize-refused! link e)
  (%end-link! link (format "~a refused to start: ~a" (%title-of (link-agent link)) (%message-of e))))

;; A link that stops before it is ready still runs its waiters, each of
;; which checks that the link runs, so a task waiting for it is told.
(define (%release-waiters! link)
  (let ([waiters (reverse (link-waiters link))])
    (link-waiters-set! link '())
    (for-each (lambda (thunk) (thunk)) waiters)))

(define (%when-ready! link thunk)
  (if (link-ready? link)
      (thunk)
      (link-waiters-set! link (cons thunk (link-waiters link)))))

(define (%stop-link! link)
  (unless (link-stopped? link)
    (link-stopped?-set! link #t)
    (set! %links (remq link %links))
    (when (link-connection link) (jsonrpc:stop! (link-connection link)))))

(define (%maybe-stop-link! link)
  (when (and (null? (%sessions-of link)) (fx= (link-holds link) 0))
    (%stop-link! link)))

(define (%last-lines text n)
  (let* ([end (let loop ([end (string-length text)])
                (if (and (fx> end 0) (char=? (string-ref text (fx- end 1)) #\newline)) (loop (fx- end 1)) end))]
         [text (substring text 0 end)])
    (let loop ([i end] [count 0])
      (cond
        [(fx= i 0) text]
        [(char=? (string-ref text (fx- i 1)) #\newline)
         (if (fx= (fx+ count 1) n) (substring text i end) (loop (fx- i 1) (fx+ count 1)))]
        [else (loop (fx- i 1) count)]))))

(define (%exit-text link status)
  (let ([title (%title-of (link-agent link))]
        [ran (let ([program (link-ran link)]) (if program (format " It ran ~a." program) ""))])
    (cond
      [(condition? status)
       (format "~a could not start: ~a. Its command is ~s, in acp/client:agents.~a" title (%message-of status)
               (let ([a (tables:ref agents (link-agent link) #f)]) (and a (%agent-command a))) ran)]
      [(and (fixnum? status) (fx< status 0)) (format "~a was ended by signal ~a.~a" title (fx- 0 status) ran)]
      [else
       (let ([errors (processes:error-output (jsonrpc:connection-process (link-connection link)))])
         (string-append (format "~a exited with status ~a.~a" title status ran)
                        (if (and errors (fx> (bytevector-length errors) 0))
                            (string-append "\n" (%last-lines (utf8->string errors) 20))
                            "")))])))

;; The agent's children, one claude per session for Claude, live on in its
;; process group once it has ended, so the group is stopped before the
;; sessions are told.
(define (%link-exited! link status)
  (unless (link-stopped? link)
    (link-stopped?-set! link #t)
    (set! %links (remq link %links))
    (jsonrpc:stop! (link-connection link))
    (let ([text (%exit-text link status)])
      (for-each
        (lambda (s)
          (let ([waiting (append (if (pair? (%session-prompts s)) (map prompt-said (cdr (%session-prompts s))) '()) (%session-follow-ups s))])
            (%exit-session! s)
            (%notice! s 'error text)
            (%changed! s)
            (unless (null? waiting) (queue-returned s waiting))))
        (%sessions-of link)))
    (%release-waiters! link)))

(define (%exit-session! s)
  (for-each %exit-session! (%session-subagents s))
  (for-each (lambda (q) (let ([resume (%question-resume q)]) (when resume (resume (lambda () (%cancelled-answer q))))))
            (%session-questions s))
  (%session-questions-set! s '())
  (%session-prompts-set! s '())
  (%session-follow-ups-set! s '())
  (%session-cancelling?-set! s #f)
  (let ([link (%session-link s)])
    (%session-link-set! s #f)
    (when link (%refresh-query! link)))
  (%session-exited?-set! s #t)
  (%session-loading?-set! s #f)
  (when (%session-parent s) (%note-call! s))
  (%wake! s (let ([c (%refusal 'acp (format "~a has exited" (%title s)))]) (lambda () (raise c)))))

(define (%notified link method params)
  (cond
    [(equal? method "$/cancel_request") (jsonrpc:cancel-answer! (link-connection link) (ref params "requestId"))]
    [(equal? method "session/update")
     (let ([s (%session-on link (ref params "sessionId"))] [update (ref params "update")])
       (when (and s (pair? update))
         (%apply-update! s update)
         (%changed! s)))]
    [(equal? method "auth/status_update")
     (let ([state (ref params "state")])
       (%login! link (cond
                       [(equal? state "authenticated") (login logged-in)]
                       [(equal? state "unauthenticated") (login logged-out)]
                       [else (login unknown)])))]))

(define (%login! link state)
  (let ([agent-name (link-agent link)])
    (unless (eq? state (hashtable-ref %agent-logins agent-name (login unknown)))
      (hashtable-set! %agent-logins agent-name state)
      (for-each
        (lambda (s)
          (when (eq? state (login logged-out)) (%login-notice! s))
          (session-changed s))
        (filter (lambda (s) (eq? (%session-agent s) agent-name)) %sessions)))))

(define (%login-notice! s)
  (let ([link (or (%session-link s) (%running-link (%session-agent s)))])
    (%notice! s 'warning
      (string-append (%title s) " is not logged in"
                     (let ([text (and link (link-login-text link))]) (if text (string-append ": " text) ""))))))

(define (%agent-request link method params)
  (let ([s (%session-on link (ref params "sessionId"))])
    (cond
      [(and (equal? method "session/request_permission") s) (%permission! s params)]
      [(and (equal? method "elicitation/create") s) (%elicitation! s params)]
      [else (raise (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method)))])))

(define (%permission-kind-of v)
  (cond
    [(equal? v "allow_always") (permission-kind allow-always)]
    [(equal? v "reject_once") (permission-kind reject-once)]
    [(equal? v "reject_always") (permission-kind reject-always)]
    [else (permission-kind allow-once)]))

(define (%selected o) `(("outcome" . (("outcome" . "selected") ("optionId" . ,(%permission-option-id o))))))

(define %cancelled-outcome '(("outcome" . (("outcome" . "cancelled")))))

(define (%responder-answer s p)
  (exists (lambda (entry)
            (let ([o (entry s p)])
              (and o (memq o (permission-options p)) o)))
          (hooks:entries permission-responders)))

(define %questions-asked 0)

(define (%next-question!)
  (set! %questions-asked (fx+ %questions-asked 1))
  %questions-asked)

;; The agent may take a question back, which cancels the task that answers
;; it.
(define (%wait-for-answer! s q)
  (guard (c [(cancelled? c)
             (%session-questions-set! s (remq q (%session-questions s)))
             (%changed! s)
             (raise c)])
    (suspend
      (lambda (resume)
        (%question-resume-set! q resume)
        (%session-questions-set! s (append (%session-questions s) (list q)))
        (%list! s)
        (%changed! s)))))

(define (%allowing-option p)
  (exists (lambda (kind) (find (lambda (o) (eq? (permission-option-kind o) kind)) (permission-options p)))
    (list (permission-kind allow-once) (permission-kind allow-always))))

(define (%permission! s params)
  (let* ([update (or (ref params "toolCall") '())]
         [id (or (ref update "toolCallId") "")]
         [known (hashtable-ref (%session-keys s) id #f)]
         ;; An agent may ask twice about one call, so the call's id would
         ;; give two questions one name, and an answer to the one shown
         ;; could go to the other.
         [number (%next-question!)]
         [p (%make-permission number s (format "~a ~a" id number) #f
              (%merged-tool (if known (entry-item known) (%new-tool id)) update)
              (let ([options (ref params "options")])
                (if (vector? options)
                    (map (lambda (o) (%make-permission-option (or (ref o "optionId") "") (or (ref o "name") "")
                                                              (%permission-kind-of (ref o "kind"))))
                         (vector->list options))
                    '())))])
    (cond
      [(%session-cancelling? s) %cancelled-outcome]
      [(%responder-answer s p) => %selected]
      [(and (%session-unattended? (%root s)) (%allowing-option p)) => %selected]
      [else (%wait-for-answer! s p)])))

;;; Forms

(define (%listed v) (if (vector? v) (vector->list v) '()))

(define (%text-or-false v) (and (string? v) (not (string=? v "")) v))

;; Claude's adapter gives what shows a choice, such as a sketch of it, in
;; a place of its own.
(define (%titled-choice o)
  (%make-field-choice (ref o "const") (or (%text-or-false (ref o "title")) (ref o "const")) (%text-or-false (ref o "description"))
    (%text-or-false (ref (ref (ref o "_meta") "_claude/askUserQuestionOption") "preview"))))

(define (%plain-choice v) (%make-field-choice v v #f #f))

(define (%offered titled plain)
  (if titled (map %titled-choice (%listed titled)) (map %plain-choice (%listed plain))))

(define (%field-of name schema required companion)
  (define default (let ([d (and (pair? schema) (assoc "default" schema))]) (and d (not (eq? (cdr d) 'null)) d)))
  (define (field kind choices)
    (and (for-all (lambda (c) (string? (field-choice-value c))) choices)
         (%make-field name (%text-or-false (ref schema "title")) (%text-or-false (ref schema "description")) kind choices
           (and default #t) (and default (cdr default))
           (and (member name required) #t) companion)))
  (let ([type (ref schema "type")] [items (ref schema "items")])
    (cond
      [(and (equal? type "string") (or (ref schema "oneOf") (ref schema "enum")))
       (field (field-kind one) (%offered (ref schema "oneOf") (ref schema "enum")))]
      [(equal? type "string") (field (field-kind text) '())]
      [(equal? type "boolean") (field (field-kind yes-no) '())]
      [(equal? type "number") (field (field-kind number) '())]
      [(equal? type "integer") (field (field-kind integer) '())]
      [(and (equal? type "array") (or (ref items "anyOf") (ref items "enum")))
       (field (field-kind several) (%offered (ref items "anyOf") (ref items "enum")))]
      [else #f])))

(define (%named-schema? v) (and (pair? v) (string? (car v))))

;; A question of Claude's comes with a field for other words, named after
;; it. A server may name two fields of its own so.
(define (%fields-of schema)
  (let* ([properties (let ([p (ref schema "properties")]) (if (list? p) (filter %named-schema? p) '()))] [required (%listed (ref schema "required"))]
         [kind-of (lambda (p) (let ([f (and p (%field-of (car p) (cdr p) required #f))]) (and f (field-kind-of f))))]
         [companion-of (lambda (p)
                         (let ([other (assoc (string-append (car p) "_custom") properties)])
                           (and (memq (kind-of p) (list (field-kind one) (field-kind several))) (eq? (kind-of other) (field-kind text))
                                (not (member (car other) required)) (car other))))]
         [companions (filter values (map companion-of properties))])
    (map (lambda (p) (cons (car p) (%field-of (car p) (cdr p) required (companion-of p))))
         (remp (lambda (p) (member (car p) companions)) properties))))

(define (%elicitation! s params)
  (let* ([number (%next-question!)] [id (format "asked ~a" number)] [message (or (%text-or-false (ref params "message")) (string-append (%title s) " asks"))]
         [mode (ref params "mode")])
    (define (refuse! what)
      (%notice! (%root s) 'warning (string-append (%title s) " asked for " what ", which Tuna cannot show, and was told so"))
      (raise (make-json-rpc-error json-rpc-invalid-params-code (string-append "this client does not show " what))))
    (define (ask! q)
      (if (%session-cancelling? s) %cancelled-form (%wait-for-answer! s q)))
    (cond
      [(and (equal? mode "url") (string? (ref params "url"))) (ask! (%make-visit number s id #f message (ref params "url")))]
      [(equal? mode "form")
       (let* ([fields (%fields-of (ref params "requestedSchema"))] [unknown (find (lambda (f) (not (cdr f))) fields)])
         (if unknown
             (refuse! (string-append "something of a kind it does not know, " (car unknown)))
             (ask! (%make-form number s id #f message (map cdr fields)))))]
      [else (refuse! "something in a way it does not know")])))

(define %cancelled-form '(("action" . "cancel")))

(define (%cancelled-answer q) (if (permission? q) %cancelled-outcome %cancelled-form))

(define (%json-config-options alist)
  (list->vector (map (lambda (pair) (list (cons "configId" (car pair)) (cons "value" (cdr pair)))) alist)))

(define (%setup-params s options)
  (let* ([a (tables:ref agents (%session-agent s) #f)]
         [meta (and a
                    (cond
                      [(%session-reads-only? s) (%agent-reading-meta a)]
                      [(and (%session-unattended? s) (%agent-full-meta a))]
                      [else (%agent-session-meta a)]))])
    (append (list (cons "cwd" (%session-directory s)) '("mcpServers" . #()))
            (if meta (list (cons "_meta" meta)) '())
            (if (null? options) '() (list (cons "configOptions" (%json-config-options options)))))))

;; A loaded session starts with the options set in it, since an agent may
;; forget them; Claude's adapter goes back to the default model.
(define (%request-setup! s)
  (let ([link (%session-link s)])
    (%when-ready! link
      (lambda ()
        (when (and (eq? (%session-link s) link) (%link-running? link))
          (cond
            [(%session-id s)
             (%session-loading?-set! s #t)
             (%send-async! link "session/load"
               (append (%setup-params s (%session-user-config s)) (list (cons "sessionId" (%session-id s))))
               (lambda (result) (%set-up! s link result #f))
               (lambda (e) (unless (jsonrpc:ended? e) (%set-up! s link #f e))))]
            [else
             (%send-async! link "session/new"
               (%setup-params s
                 (let ([a (tables:ref agents (%session-agent s) #f)] [chosen (%session-user-config s)])
                   (append (remp (lambda (pair) (assoc (car pair) chosen)) (if a (%agent-config-options a) '())) chosen)))
               (lambda (result) (%set-up! s link result #f))
               (lambda (e) (unless (jsonrpc:ended? e) (%set-up! s link #f e))))]))))))

(define (%set-up! s link result error)
  (when (eq? (%session-link s) link)
    (cond
      [error
       (%exit-session! s)
       (%notice! s 'error (format "~a refused the session: ~a" (%title s) (%message-of error)))
       (%maybe-stop-link! link)]
      [else
       (unless (%session-id s)
         (%session-id-set! s (ref result "sessionId")))
       (%apply-setup! s result)
       (%session-set-up?-set! s #t)
       (%session-loading?-set! s #f)
       (%wake! s void)
       (%send-waiting! s)])
    (%save!)
    (%changed! s)))

(define (%send-waiting! s)
  (when (and (%session-set-up? s) (null? (%session-prompts s)) (pair? (%session-follow-ups s)) (not (%session-exited? s)))
    (let ([v (car (%session-follow-ups s))])
      (%session-follow-ups-set! s (cdr (%session-follow-ups s)))
      (%send-prompt! s v))))

(define (%make-session! agent-name directory id)
  (let ([s (make-session agent-name directory id #f)])
    (when id
      (%session-reads-only?-set! s (%reading-session? agent-name id))
      (%session-user-config-set! s (%chosen-options-of agent-name id)))
    (set! %sessions (append %sessions (list s)))
    (when (eq? (hashtable-ref %agent-logins agent-name (login unknown)) (login logged-out))
      (%login-notice! s))
    s))

(define (%open! s)
  (let ([link (%link-for! (%session-agent s) (%session-directory s))])
    (%session-link-set! s link)
    (%request-setup! s)))

(define start
  (case-lambda
    [(agent-name directory) (start agent-name directory #f)]
    [(agent-name directory session-id)
     (%check-agent-name 'acp/client:start agent-name)
     (%check-directory 'acp/client:start directory)
     (unless (or (not session-id) (string? session-id))
       (assertion-violation 'acp/client:start "not a session id" session-id))
     (%check-here 'acp/client:start directory)
     (or (and session-id
              (find (lambda (s) (and (equal? (%session-id s) session-id) (not (%session-exited? s)))) %sessions))
         (let ([s (%make-session! agent-name (files:expanded-path directory) session-id)])
           (%open! s)
           (%save!)
           (%changed! s)
           s))]))

;;; Work given from code

(define (reads-only? agent-name)
  "Returns whether sessions of the agent AGENT-NAME can be kept from changing anything."
  (%check-agent-name 'acp/client:reads-only? agent-name)
  (and (%agent-reading-meta (tables:ref agents agent-name #f)) #t))

;; A download is asked for, and there may be nobody to answer.
(define (%check-fetched who agent-name)
  (let ([artifact (%agent-download (tables:ref agents agent-name #f))])
    (when (and artifact (not (downloads:path artifact)))
      (%refuse who (format "~a is not downloaded yet: open a chat with ~a once" (downloads:artifact-title artifact) (%title-of agent-name))))))

(define (start-unattended agent-name directory reads-only)
  "A new session of the agent AGENT-NAME in DIRECTORY that asks for no permission: it only reads where READS-ONLY is true, and else may use every tool."
  (define who 'acp/client:start-unattended)
  (%check-agent-name who agent-name)
  (%check-directory who directory)
  (%check-here who directory)
  (when (and reads-only (not (reads-only? agent-name)))
    (%refuse who (format "~a cannot be held to reading" (%title-of agent-name))))
  (%check-fetched who agent-name)
  (let ([s (%make-session! agent-name (files:expanded-path directory) #f)] [a (tables:ref agents agent-name #f)])
    (%session-reads-only?-set! s (and reads-only #t))
    (%session-unattended?-set! s (not reads-only))
    (%session-user-config-set! s (if reads-only (%agent-reading-options a) (%agent-full-options a)))
    (%open! s)
    (%changed! s)
    s))

(define (%last-notice s)
  (let loop ([entries (%session-entries s)])
    (cond
      [(null? entries) #f]
      [(eq? (entry-kind (car entries)) 'notice) (notice-text (%entry-item (car entries)))]
      [else (loop (cdr entries))])))

(define (%await-set-up! who s)
  (let ([ended (lambda () (%refuse who (or (%last-notice s) (format "~a has exited" (%title s)))))])
    (cond
      [(%session-exited? s) (ended)]
      [(not (%session-set-up? s))
       (guard (c [(refused? c) (ended)])
         (suspend (lambda (resume) (%session-waiters-set! s (cons resume (%session-waiters s))))))
       (%await-set-up! who s)])))

(define %model-category "model")
(define %thinking-category "thought_level")

(define (%option-in options category) (find (lambda (o) (equal? (%config-option-category o) category)) options))

;; An agent may take no notice of a value that it does not have.
(define (%choose-in! who s category what value)
  (when value
    (let ([o (%option-in (%session-options s) category)])
      (unless o (%refuse who (format "~a offers no ~a here" (%title s) what)))
      (unless (find (lambda (c) (equal? (config-choice-value c) value)) (config-option-choices o))
        (%refuse who (format "~a has no ~a ~a" (%title s) what value)))
      (%set-config-option! s o value)
      (let ([now (%option-in (%session-options s) category)])
        (unless (and now (equal? (config-option-value now) value))
          (%refuse who (format "~a did not take the ~a ~a" (%title s) what value)))))))

(define (choose! s model thinking)
  "Pauses until the session S is ready, and set to MODEL and to THINKING, each #f for the agent's own. Raises where the agent does not have them or did not take them."
  (%check-session 'acp/client:choose! s)
  (%await-set-up! 'acp/client:choose! s)
  (%choose-in! 'acp/client:choose! s %model-category "model" model)
  (%choose-in! 'acp/client:choose! s %thinking-category "level of thinking" thinking))

;; An agent tells what it offers only of a session, so one is made that is
;; closed at once and is among no chats. The hold goes where the last answer
;; arrives, as in saved-sessions.
(define (offered agent-name directory model)
  "Pauses while the agent AGENT-NAME tells its models, as a configuration option or #f, and its levels of thinking with MODEL, or with its own for #f, likewise."
  (define who 'acp/client:offered)
  (%check-agent-name who agent-name)
  (%check-directory who directory)
  (%check-here who directory)
  (%check-fetched who agent-name)
  (let ([link (%link-for! agent-name directory)] [task (current-task)] [title (%title-of agent-name)]
        [meta (%agent-session-meta (tables:ref agents agent-name #f))])
    (link-holds-set! link (fx+ (link-holds link) 1))
    (let ([told
           (suspend
             (lambda (resume)
               (define (tell! thunk)
                 (%release-hold! link)
                 (unless (eq? (task-state task) 'done) (resume thunk)))
               (define (refused! e)
                 (let ([c (%refusal who (if (jsonrpc:ended? e) (format "~a has ended" title) (%message-of e)))])
                   (tell! (lambda () (raise c)))))
               (define (close-and-tell! id thunk)
                 (if (and id (link-can-close? link))
                     (%send-async! link "session/close" (list (cons "sessionId" id))
                       (lambda (result) (tell! thunk)) (lambda (e) (tell! thunk)))
                     (tell! thunk)))
               (%when-ready! link
                 (lambda ()
                   (if (%link-running? link)
                       (%send-async! link "session/new"
                         (append (list (cons "cwd" directory) '("mcpServers" . #())) (if meta (list (cons "_meta" meta)) '()))
                         (lambda (result)
                           (let* ([id (ref result "sessionId")] [options (%options-of (ref result "configOptions"))]
                                  [models (%option-in options %model-category)])
                             (define (tell-with! options)
                               (close-and-tell! id (lambda () (cons models (%option-in options %thinking-category)))))
                             (if (and model models)
                                 (%send-async! link "session/set_config_option"
                                   (list (cons "sessionId" id) (cons "configId" (config-option-id models)) (cons "value" model))
                                   (lambda (result) (tell-with! (%options-of (ref result "configOptions"))))
                                   ;; A model it lacks has no levels to tell.
                                   (lambda (e) (tell-with! '())))
                                 (tell-with! options))))
                         refused!)
                       (tell! (lambda () (%refuse who (format "~a has exited" title)))))))))])
      (values (car told) (cdr told)))))

(define (sessions) %sessions)

(define (session? v) (session-record? v))

(define (session-agent s)
  (%check-session 'acp/client:session-agent s)
  (%session-agent s))

(define (session-restoring? s)
  (%check-session 'acp/client:session-restoring? s)
  (and (hashtable-contains? %reopened s) (not (%session-set-up? s)) (not (%session-exited? s))))

(define (session-directory s)
  (%check-session 'acp/client:session-directory s)
  (%directory-of s))

(define (%directory-of s)
  (if (%session-parent s)
      (let ([cwd (ref (%session-announced s) "cwd")])
        (if (%absolute? cwd) cwd (%directory-of (%session-parent s))))
      (%session-directory s)))

(define (session-id s)
  (%check-session 'acp/client:session-id s)
  (%session-id s))

(define (session-title s)
  (%check-session 'acp/client:session-title s)
  (let ([title (ref (%session-announced s) "title")])
    (if (string? title) title (%session-title s))))

(define (session-parent s)
  (%check-session 'acp/client:session-parent s)
  (%session-parent s))

(define (session-subagents s)
  (%check-session 'acp/client:session-subagents s)
  (%listed-subagents s))

;; One no longer listed still has its transcript.
(define (session-subagent s id)
  (%check-session 'acp/client:session-subagent s)
  (find (lambda (c) (equal? (%session-id c) id)) (%session-subagents s)))

(define (session-activity s)
  (%check-session 'acp/client:session-activity s)
  (%activity-of s))

(define (session-last-stop s)
  (%check-session 'acp/client:session-last-stop s)
  (%session-last-stop s))

(define (session-stopped-at s)
  (%check-session 'acp/client:session-stopped-at s)
  (%session-stopped-at s))

(define (session-modes s)
  (%check-session 'acp/client:session-modes s)
  (%session-modes s))

(define (session-mode s)
  (%check-session 'acp/client:session-mode s)
  (%session-mode s))

(define (session-config-options s)
  (%check-session 'acp/client:session-config-options s)
  (%session-options s))

(define (session-commands s)
  (%check-session 'acp/client:session-commands s)
  (%session-commands s))

(define (session-plan s)
  (%check-session 'acp/client:session-plan s)
  (%session-plan s))

(define (session-usage s)
  (%check-session 'acp/client:session-usage s)
  (%session-usage s))

(define (session-questions s)
  (%check-session 'acp/client:session-questions s)
  (%session-questions s))

(define (waiting-questions s)
  (%check-session 'acp/client:waiting-questions s)
  (list-sort (lambda (p q) (< (%question-number p) (%question-number q)))
    (apply append (map %session-questions (%family s)))))

(define (session-transcript s)
  (%check-session 'acp/client:session-transcript s)
  (%transcript s))

(define (session-connection s)
  (%check-session 'acp/client:session-connection s)
  (let ([link (%session-link s)])
    (and (%link-running? link) (link-connection link))))

(define (session-model s)
  (%check-session 'acp/client:session-model s)
  (find (lambda (o) (equal? (%config-option-category o) "model")) (%session-options s)))

;; An agent may tell its modes twice, as modes and as an option.
(define (config-option-of-modes? o)
  (unless (config-option? o)
    (assertion-violation 'acp/client:config-option-of-modes? "not a configuration option" o))
  (equal? (%config-option-category o) "mode"))

(define (config-option-choice o)
  (unless (config-option? o)
    (assertion-violation 'acp/client:config-option-choice "not a configuration option" o))
  (find (lambda (c) (equal? (config-choice-value c) (config-option-value o))) (config-option-choices o)))

(define (config-option-value-name o)
  (unless (config-option? o)
    (assertion-violation 'acp/client:config-option-value-name "not a configuration option" o))
  (let ([c (config-option-choice o)])
    (if c (config-choice-name c) (config-option-value o))))

(define (session-takes-prompts? s)
  (%check-session 'acp/client:session-takes-prompts? s)
  (let ([link (%session-link s)]) (and link (link-takes-prompts? link) #t)))

;; One that has not started may take them.
(define (session-takes-images? s)
  (%check-session 'acp/client:session-takes-images? s)
  (let ([link (%session-link s)]) (or (not link) (link-takes-images? link))))

(define (session-steers? s)
  (%check-session 'acp/client:session-steers? s)
  (let ([link (%session-link s)]) (and link (link-steers? link) #t)))

(define (session-queue s)
  (%check-session 'acp/client:session-queue s)
  (values (map prompt-said (if (pair? (%session-prompts s)) (cdr (%session-prompts s)) '()))
          (%session-follow-ups s)))

(define (agent-login agent-name)
  (unless (symbol? agent-name)
    (assertion-violation 'acp/client:agent-login "not an agent's name" agent-name))
  (hashtable-ref %agent-logins agent-name (login unknown)))

(define (close! s)
  (%check-session 'acp/client:close! s)
  (when (memq s %sessions)
    (set! %sessions (remq s %sessions))
    (let ([link (%session-link s)])
      (when (and (%link-running? link) (%session-id s) (link-can-close? link))
        (%send-async! link "session/close" (list (cons "sessionId" (%session-id s)))
          (lambda (result) (void)) (lambda (e) (void))))
      (%exit-session! s)
      (when link (%maybe-stop-link! link)))
    (%save!)
    (%changed! s)))

(define (%check-takes-orders who s)
  (when (%session-parent s)
    (%refuse who (format "a subagent of ~a takes nothing from you" (%title s)))))

(define (%call s who method params)
  (%check-takes-orders who s)
  (let ([link (%session-link s)])
    (unless (%link-running? link)
      (%refuse who (format "~a has exited" (%title s))))
    (guard (e [(json-rpc-error? e) (raise (%refusal who (%message-of e)))]
              [(jsonrpc:ended? e) (raise (%refusal who (format "~a has ended" (%title s))))])
      (jsonrpc:request (link-connection link) method params #f))))

(define fork!
  (case-lambda
    [(s)
     (%check-session 'acp/client:fork! s)
     (%fork! s '() (%session-entries s))]
    [(s message)
     (%check-session 'acp/client:fork! s)
     (let ([e (and (user-message? message) (hashtable-ref (%session-keys s) (item-key message) #f))])
       (unless (and e (eq? (entry-kind e) 'user) (eq? (%entry-item e) message))
         (assertion-violation 'acp/client:fork! "not a message of yours in the session" message))
       (let ([cursor (hashtable-ref (%session-cursors s) (entry-key e) #f)] [before (cdr (memq e (%session-entries s)))])
         (cond
           [cursor (%fork! s (list (cons "cursorId" cursor)) before)]
           [(for-all (lambda (b) (eq? (entry-kind b) 'notice)) before) (%fresh-copy! s)]
           [else (%refuse 'acp/client:fork! (format "~a cannot fork before this message" (%title s)))])))]))

;; The agent gives no cursor before a session's first message, and the
;; conversation before it is empty, so the copy is a new session.
(define (%fresh-copy! s)
  (unless (%link-running? (%session-link s))
    (%refuse 'acp/client:fork! (format "~a has exited" (%title s))))
  (let ([copy (%make-session! (%session-agent s) (%session-directory s) #f)])
    (%session-reads-only?-set! copy (%session-reads-only? s))
    (%session-user-config-set! copy (%session-user-config s))
    (%open! copy)
    (%save!)
    (%changed! copy)
    copy))

(define (%fork! s params entries)
  (let ([link (%session-link s)])
    (unless (and (%link-running? link) (link-can-fork? link))
      (%refuse 'acp/client:fork! (format "~a cannot fork a session" (%title s))))
    (let* ([result (%call s 'acp/client:fork! "session/fork"
                     (append (%setup-params s '()) (list (cons "sessionId" (%session-id s))) params))]
           [copy (%make-session! (%session-agent s) (%session-directory s) (ref result "sessionId"))])
      (%session-reads-only?-set! copy (%session-reads-only? s))
      (%session-link-set! copy link)
      (for-each (lambda (e) (%add-entry! copy (make-entry (entry-kind e) (entry-key e) (entry-pieces e) (entry-item e))))
                (reverse entries))
      (%apply-setup! copy result)
      (%session-set-up?-set! copy #t)
      (%save!)
      (%changed! copy)
      copy)))

(define (restart! s)
  (%check-session 'acp/client:restart! s)
  (%check-takes-orders 'acp/client:restart! s)
  (when (%link-live? (%session-link s))
    (%refuse 'acp/client:restart! (format "~a is running" (%title s))))
  (unless (%session-id s)
    (%refuse 'acp/client:restart! (format "~a made no session to load" (%title s))))
  (%clear-transcript! s)
  (%session-exited?-set! s #f)
  (%session-set-up?-set! s #f)
  (%session-stop! s #f)
  (%open! s)
  (%changed! s))

(define (%time-of text)
  (let ([at (and (string? text) (rfc3339->instant text))])
    (and at (instant->time-utc at))))

(define (%release-hold! link)
  (link-holds-set! link (fx- (link-holds link) 1))
  (%maybe-stop-link! link))

;; The hold is released where the answer arrives, not as the task unwinds,
;; so a task stopped or cancelled while it waits still lets the program
;; stop once the listing is answered.
(define (saved-sessions agent-name directory)
  (%check-agent-name 'acp/client:saved-sessions agent-name)
  (%check-directory 'acp/client:saved-sessions directory)
  (%check-here 'acp/client:saved-sessions directory)
  (let ([link (%link-for! agent-name directory)] [task (current-task)] [title (%title-of agent-name)])
    (link-holds-set! link (fx+ (link-holds link) 1))
    (let ([result
           (suspend
             (lambda (resume)
               (define (tell! thunk)
                 (unless (eq? (task-state task) 'done) (resume thunk)))
               (define (refused! message)
                 (let ([c (%refusal 'acp/client:saved-sessions message)]) (tell! (lambda () (raise c)))))
               (%when-ready! link
                 (lambda ()
                   (if (%link-running? link)
                       (%send-async! link "session/list" (list (cons "cwd" directory))
                         (lambda (result) (%release-hold! link) (tell! (lambda () result)))
                         (lambda (e)
                           (%release-hold! link)
                           (refused! (if (jsonrpc:ended? e) (format "~a has ended" title) (%message-of e)))))
                       (begin
                         (%release-hold! link)
                         (refused! (format "~a has exited" title))))))))])
      (let ([found (ref result "sessions")])
        (if (vector? found)
            (list-sort %newer?
              (map (lambda (v) (%make-saved-session (or (ref v "sessionId") "") (ref v "title") (%time-of (ref v "updatedAt"))))
                   (vector->list found)))
            '())))))

;; ACP leaves the order of a list of sessions to the agent.
(define (%newer? a b)
  (let ([ta (saved-session-updated a)] [tb (saved-session-updated b)])
    (and ta (or (not tb) (time>? ta tb)))))

(define (%check-said who v)
  (unless (or (string? v) (said? v))
    (assertion-violation who "neither a string nor acp/client:said" v)))

(define (%check-live who s)
  (%check-takes-orders who s)
  (when (%session-exited? s)
    (%refuse who (format "~a has exited" (%title s)))))

(define (%blocks-of v)
  (define (text-block text) (list '("type" . "text") (cons "text" text)))
  (if (string? v)
      (vector (text-block v))
      (list->vector
        (append (if (string=? (said-text v) "") '() (list (text-block (said-text v))))
          (map (lambda (i) (list '("type" . "image") (cons "mimeType" (image-type i)) (cons "data" (image-data i)))) (said-images v))))))

(define (%send-prompt! s v)
  (let ([link (%session-link s)] [p (make-prompt v)] [first? (null? (%session-prompts s))])
    (%session-prompts-set! s (append (%session-prompts s) (list p)))
    (when first? (%user-message! s v #f))
    (%send-async! link "session/prompt"
      (list (cons "sessionId" (%session-id s)) (cons "prompt" (%blocks-of v)))
      (lambda (result) (%prompt-answered! s p result #f))
      (lambda (e) (unless (jsonrpc:ended? e) (%prompt-answered! s p #f e))))))

(define (%stop-of v)
  (cond
    [(equal? v "max_tokens") (stop max-tokens)]
    [(equal? v "max_turn_requests") (stop max-turn-requests)]
    [(equal? v "refusal") (stop refusal)]
    [(equal? v "cancelled") (stop cancelled)]
    [else (stop end-turn)]))

;; A text sent while a turn runs shows as your message once the prompt
;; before it is answered, when the agent has read it.
(define (%prompt-answered! s p result error)
  (when (memq p (%session-prompts s))
    (let ([head? (eq? p (car (%session-prompts s)))])
      (%session-prompts-set! s (remq p (%session-prompts s)))
      (cond
        [error
         (%session-stop! s (stop error))
         (%notice! s 'error (%message-of error))
         (prompt-refused s (prompt-said p))]
        [else (%session-stop! s (%stop-of (ref result "stopReason")))])
      (when (and head? (pair? (%session-prompts s)) (not (%session-cancelling? s)))
        (%user-message! s (prompt-said (car (%session-prompts s))) #f))
      (when (null? (%session-prompts s))
        (cond
          [(%session-cancelling? s)
           (%session-cancelling?-set! s #f)
           (%notice! s 'info "Cancelled")
           (%wake! s void)]
          [else (%send-waiting! s)])))
    (%changed! s)))

(define (send! s v)
  (%check-session 'acp/client:send! s)
  (%session-unattended?-set! s #f)
  (%send! s v))

(define (send-unattended! s v)
  "Says V in the session S, which goes on asking for no permission where it was started so. What the user says with send! ends that."
  (%check-session 'acp/client:send-unattended! s)
  (%send! s v))

(define (%send! s v)
  (%check-said 'acp/client:send! v)
  (%check-live 'acp/client:send! s)
  (if (or (not (%session-set-up? s))
          (and (pair? (%session-prompts s)) (not (link-takes-prompts? (%session-link s)))))
      (%session-follow-ups-set! s (append (%session-follow-ups s) (list v)))
      (%send-prompt! s v))
  (%changed! s))

(define (follow-up! s v)
  (%check-session 'acp/client:follow-up! s)
  (%check-said 'acp/client:follow-up! v)
  (%check-live 'acp/client:follow-up! s)
  (%session-unattended?-set! s #f)
  (if (and (%session-set-up? s) (null? (%session-prompts s)) (null? (%session-follow-ups s)))
      (%send-prompt! s v)
      (%session-follow-ups-set! s (append (%session-follow-ups s) (list v))))
  (%changed! s))

(define (send-now! s v)
  (%check-session 'acp/client:send-now! s)
  (%check-said 'acp/client:send-now! v)
  (%check-live 'acp/client:send-now! s)
  (%session-unattended?-set! s #f)
  (unless (%session-set-up? s)
    (%refuse 'acp/client:send-now! (format "~a is starting" (%title s))))
  (unless (session-steers? s)
    (%refuse 'acp/client:send-now! (format "~a takes no text into a running turn" (%title s))))
  (let ([result (%call s 'acp/client:send-now! "_session/steering"
                  (list (cons "sessionId" (%session-id s))
                        (cons "prompt" (%blocks-of v))
                        '("_meta" . (("steering" . (("idleBehavior" . "promptRequired")))))))])
    (if (equal? (ref result "outcome") "promptRequired")
        (%send-prompt! s v)
        (%user-message! s v #t))
    (%changed! s)))

(define (take-queue! s)
  (%check-session 'acp/client:take-queue! s)
  (%check-takes-orders 'acp/client:take-queue! s)
  (let ([waiting (%session-follow-ups s)])
    (%session-follow-ups-set! s '())
    (%changed! s)
    waiting))

(define (%answer! s q outcome)
  (when (memq q (%session-questions s))
    (%session-questions-set! s (remq q (%session-questions s)))
    ((%question-resume q) (lambda () outcome))))

(define (%cancel-questions! s) (for-each (lambda (q) (%answer! s q (%cancelled-answer q))) (%session-questions s)))

(define (cancel-question! s q)
  (%check-session 'acp/client:cancel-question! s)
  (unless (question? q)
    (assertion-violation 'acp/client:cancel-question! "not a question" q))
  (%answer! s q (%cancelled-answer q))
  (%changed! s))

;; CONTENT gives each answered field's name its value; #f declines.
(define (answer-form! s q content)
  (%check-session 'acp/client:answer-form! s)
  (unless (or (form? q) (visit? q))
    (assertion-violation 'acp/client:answer-form! "not a form or a visit" q))
  (unless (or (not content) (and (list? content) (for-all %named-schema? content)))
    (assertion-violation 'acp/client:answer-form! "neither a list of names and values nor #f" content))
  (%answer! s q
    (cond
      [(not content) '(("action" . "decline"))]
      [(visit? q) '(("action" . "accept"))]
      [else (list '("action" . "accept") (cons "content" content))]))
  (%changed! s))

(define (answer-permission! s p o)
  (%check-session 'acp/client:answer-permission! s)
  (unless (permission? p)
    (assertion-violation 'acp/client:answer-permission! "not a permission" p))
  (unless (or (not o) (memq o (permission-options p)))
    (assertion-violation 'acp/client:answer-permission! "not one of the permission's options" o))
  (when (memq p (%session-questions s))
    (when (and o (memq (permission-option-kind o) (list (permission-kind reject-once) (permission-kind reject-always))))
      (%note-declined! s (tool-call-id (permission-tool-call p))))
    (%answer! s p (if o (%selected o) %cancelled-outcome))
    (%changed! s)))

(define (cancel! s)
  (%check-session 'acp/client:cancel! s)
  (%check-takes-orders 'acp/client:cancel! s)
  (when (null? (%session-prompts s))
    (%refuse 'acp/client:cancel! (format "~a is not working" (%title s))))
  (let ([waiting (append (map prompt-said (cdr (%session-prompts s))) (%session-follow-ups s))])
    (%session-follow-ups-set! s '())
    (%session-cancelling?-set! s #t)
    (%cancel-questions! s)
    (jsonrpc:notify (link-connection (%session-link s)) "session/cancel" (list (cons "sessionId" (%session-id s))))
    (%changed! s)
    (suspend (lambda (resume) (%session-waiters-set! s (cons resume (%session-waiters s)))))
    waiting))

;; A choice set in a session is sent again whenever it is loaded.
(define (%keep-choice! s o value)
  (%session-user-config-set! s
    (append (remp (lambda (pair) (equal? (car pair) (config-option-id o))) (%session-user-config s))
            (list (cons (config-option-id o) value))))
  (%save!))

(define (set-mode! s m)
  (%check-session 'acp/client:set-mode! s)
  (unless (mode? m)
    (assertion-violation 'acp/client:set-mode! "not a mode" m))
  (%session-unattended?-set! s #f)
  (%call s 'acp/client:set-mode! "session/set_mode" (list (cons "sessionId" (%session-id s)) (cons "modeId" (mode-id m))))
  (%session-mode-set! s (or (%mode-named s (mode-id m)) m))
  (let ([o (find config-option-of-modes? (%session-options s))])
    (when o (%keep-choice! s o (mode-id m))))
  (%changed! s))

(define (set-config-option! s o value)
  (%check-session 'acp/client:set-config-option! s)
  (%session-unattended?-set! s #f)
  (%set-config-option! s o value))

(define (%set-config-option! s o value)
  (unless (config-option? o)
    (assertion-violation 'acp/client:set-config-option! "not a configuration option" o))
  (unless (find (lambda (c) (equal? (config-choice-value c) value)) (config-option-choices o))
    (assertion-violation 'acp/client:set-config-option! "not a value of the option's choices" value))
  (let ([result (%call s 'acp/client:set-config-option! "session/set_config_option"
                  (list (cons "sessionId" (%session-id s)) (cons "configId" (config-option-id o)) (cons "value" value)))])
    (when (vector? (ref result "configOptions"))
      (%session-options-set! s (%options-of (ref result "configOptions"))))
    (%keep-choice! s o value)
    (%changed! s)))

;; The configuration's agents are set after this body runs, and so before
;; the task starts.
(let ([saved (%saved-sessions)] [interrupted (%interrupted-sessions)])
  (unless (null? saved)
    (spawn-task
      (lambda (restore)
        (for-each
          (lambda (v)
            (let ([s (make-session (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) #f)])
              (%session-reads-only?-set! s (%reading-session? (vector-ref v 0) (vector-ref v 2)))
              (%session-user-config-set! s (%chosen-options-of (vector-ref v 0) (vector-ref v 2)))
              (when (member (cons (vector-ref v 0) (vector-ref v 2)) interrupted)
                (%session-stop! s (stop interrupted)))
              (set! %sessions (append %sessions (list s)))
              (hashtable-set! %reopened s #t)
              (cond
                [(tables:ref agents (%session-agent s) #f) (%open! s)]
                [else
                 (%session-exited?-set! s #t)
                 (%notice! s 'error (format "~a is not in acp/client:agents" (%session-agent s)))])
              (%changed! s)))
          saved)))))
