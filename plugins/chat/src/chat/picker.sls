#!tuna
(plugin (chat picker))
(import (agents) (projects) (completion) (minibuffer) (ask) (commands) (views) (buffers) (document) (faces) (files)
        (hooks) (options) (tables) (saved) (chat source) (chat looking) (chat conversation) (chat text))

(define %self (current-owner))

(completion:define-category session-category "An agent's saved sessions, each a chat/source:saved-session.")

(completion:define-category choice-category "The choices of a chat's setting, each a chat/source:choice, and the settings.")

(completion:define-category command-category "An agent's own commands, each a chat/source:slash-command.")

(define (%choose question choices choice-category default input)
  (cond
    [(and input (assoc input choices)) => cdr]
    [else
     (minibuffer:call-with-setup
       (lambda (p) (when input (minibuffer:set-input! p input)))
       (lambda ()
         (completion:read question
           (list (completion:source (candidates (list->vector choices)) (in-order) (category choice-category)))
           #f
           default)))]))

(define (%some who choices none)
  (when (null? choices) (error who none))
  choices)

;;; A chat to give the region to

(define (region who)
  (let* ([v (views:current)] [mark (and v (views:mark v))])
    (unless mark
      (error who "the region is empty"))
    (values (views:buffer v) (fxmin mark (views:point v)) (fxmax mark (views:point v)))))

;; Chats are read as the agents they are, so their rows and the actions on
;; them are those of every agent.
(define (%agent-of c) (let ([agents (agents:in-buffer (chat/conversation:buffer c))]) (and (pair? agents) (car agents))))

(define (read-region-chat who)
  (let-values ([(b start end) (region who)])
    (let ([agents (filter values (map %agent-of (chat/conversation:chats-for b)))])
      (when (null? agents)
        (error who "no chat is open"))
      (let* ([a (completion:read "Add the region to chat: "
                  (list (completion:source
                          (candidates (list->vector (map (lambda (a) (cons (buffers:name (agents:buffer a)) a)) agents)))
                          (in-order)
                          (category completion:agent-category)))
                  #f
                  #f)]
             [shown (agents:buffer a)])
        (and shown (chat/conversation:conversation-of shown))))))

;;; Settings

(define (read-setting who entry c)
  (%choose "Setting: "
    (%some who (map (lambda (s) (cons (chat/source:setting-label s) s)) (chat/source:settings entry c))
      (string-append (chat/source:title entry c) " has no settings"))
    choice-category #f #f))

(define (%choices who entry c s)
  (%some who ((chat/source:setting-choices s))
    (format "~a offers no ~a" (chat/source:title entry c) (string-downcase (chat/source:setting-label s)))))

(define (%in-use s choices)
  (find (lambda (choice) (equal? (chat/source:choice-value choice) (chat/source:setting-value s))) choices))

(define (%set! s value text)
  ((chat/source:setting-set! s) value)
  (ask:message (string-append (chat/source:setting-label s) ": " text)))

(define (choose-setting! who entry c s input)
  (let* ([choices (%choices who entry c s)] [now (%in-use s choices)]
         [chosen (%choose (string-append (chat/source:setting-label s) ": ")
                   (map (lambda (choice) (cons (chat/source:choice-text choice) choice)) choices) choice-category
                   (and now (chat/source:choice-text now)) input)])
    (%set! s (chat/source:choice-value chosen) (chat/source:choice-text chosen))))

(define (step-setting! who entry c s)
  (let* ([choices (%choices who entry c s)] [rest (memq (%in-use s choices) choices)]
         [next (if (and rest (pair? (cdr rest))) (cadr rest) (car choices))])
    (%set! s (chat/source:choice-value next) (chat/source:choice-text next))))

;;; Commands of the agent

(define (read-agent-command who entry c)
  (let* ([commands (%some who (chat/source:agent-commands entry c) (string-append (chat/source:title entry c) " has no command"))]
         [groups (fold-right (lambda (command groups)
                               (let ([group (chat/source:slash-command-group command)]) (cons group (remove group groups))))
                   '() commands)])
    (completion:read "Command: "
      (map (lambda (group)
             (completion:source
               (candidates (list->vector
                             (map (lambda (command) (cons (chat/source:slash-command-name command) command))
                                  (filter (lambda (command) (equal? group (chat/source:slash-command-group command))) commands))))
               (title group)
               (category command-category)))
           groups)
      #f)))

;;; Your messages

;; POSITION's message comes first and those before it follow, so RET takes
;; the one that point is on.
(define (read-own-message who entry c position input)
  (let* ([text (or (chat/source:transcript-text (cdr entry)) (error who "this chat's messages cannot be listed"))]
         [messages (reverse (chat/conversation:own-messages entry c (chat/looking:items entry c)))]
         [here (chat/conversation:own-message-at entry c position)]
         [from (or (and here (memq here messages)) messages)]
         [ordered (append from (list-head messages (fx- (length messages) (length from))))])
    (%choose "Fork from message: "
      (%some who (map (lambda (m) (cons (first-line (or (text m) "")) m)) ordered) "no message of yours to fork from")
      #f #f input)))

;;; Saved sessions

(define (%view? v) (and (list? v) (for-all (lambda (w) (memq w '(matching named))) v)))

(saved:define-saved %last-view '() %view?)

(options:define-option sessions 'last (lambda (v) (or (eq? v 'last) (%view? v)))
  "How the list of saved sessions begins: last, as it was shown last, or a list of matching, for the best match first in place of the last active, and named, for those with a name alone.")

(tables:define-table session-keymap "Added to the prompt that reads a saved session.")

;; A change of what is shown changes the list of the prompt that stands: a
;; second prompt in its place would leave a moment without one, in which a
;; key goes to the chat, where C-c C-n is another command.
(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields folder saved (mutable view) (mutable tell-again))
  (protocol (lambda (new) (lambda (folder saved view) (new folder saved view '())))))

(define %current-reading #f)

(define (%question r)
  (let ([view (%reading-view r)])
    (format "Resume session (~a, ~a~a): " (files:abbreviated-path (%reading-folder r)) (if (memq 'matching view) "best match" "recent")
      (if (memq 'named view) ", named" ""))))

(define (%rows r)
  (map (lambda (e)
         ;; A longer title would push how long ago it was out of the list.
         (cons (shortened (first-line (chat/source:saved-session-title e)) 80) e))
       (if (memq 'named (%reading-view r)) (filter chat/source:saved-session-named? (%reading-saved r)) (%reading-saved r))))

;; Whether a source keeps its order cannot change, so there is one of each
;; and the view says which has the rows.
(define (%rows-stream r matching?)
  (lambda (emit)
    (define (tell!)
      (emit (if (eq? matching? (and (memq 'matching (%reading-view r)) #t)) (list->vector (%rows r)) (vector)))
      (emit 'done))
    (%reading-tell-again-set! r (cons (lambda () (emit 'clear) (tell!)) (%reading-tell-again r)))
    (lambda (prefix) (unless (eof-object? prefix) (tell!)))))

(define (%session-sources r)
  (list (completion:source (stream (%rows-stream r #f)) (in-order) (category session-category))
        (completion:source (stream (%rows-stream r #t)) (category session-category))))

(define (read-session who entry c folder input)
  (let* ([saved (%some who ((chat/source:saved-sessions-in-folder (cdr entry)) c folder) (string-append "no saved session in " folder))]
         [r (%make-reading folder saved (cond [input '()] [(eq? (sessions) 'last) (%last-view)] [else (sessions)]))])
    (cond
      [(and input (assoc input (%rows r))) => cdr]
      [else
       (set! %current-reading r)
       (minibuffer:call-with-setup
         (lambda (p)
           (minibuffer:add-keymap! p session-keymap)
           (when input (minibuffer:set-input! p input)))
         (lambda () (completion:read (%question r) (%session-sources r) #f)))])))

(define (%toggle! word)
  (let* ([r %current-reading] [before (%reading-view r)] [view (if (memq word before) (remq word before) (cons word before))])
    (%reading-view-set! r view)
    (when (eq? (sessions) 'last) (saved:set! %last-view view))
    (minibuffer:set-question! (minibuffer:current-prompt) (%question r))
    (for-each (lambda (tell!) (tell!)) (%reading-tell-again r))))

(commands:define-command (toggle-order)
  "Lists the sessions that match best first, or the last active first."
  (%toggle! 'matching))

(commands:define-command (toggle-named)
  "Lists the sessions that have a name alone, or all."
  (%toggle! 'named))

;;; Completion in the prompt

(define (word-start doc from point)
  (let loop ([i point])
    (if (and (fx> i from) (not (char-whitespace? (document:token doc (fx- i 1)))))
        (loop (fx- i 1))
        i)))

(define (word-end doc point to)
  (let loop ([i point])
    (if (and (fx< i to) (not (char-whitespace? (document:token doc i))))
        (loop (fx+ i 1))
        i)))

(define (%mention-receiver emit root folder)
  (let ([under (and (prefix? root folder) (substring folder (string-length root) (string-length folder)))]
        [folders (projects:make-folder-collector)])
    (lambda (files)
      (cond
        [(eof-object? files) (emit 'done)]
        [under
         (let ([texts (fold-right
                        (lambda (path acc)
                          (if (prefix? under path)
                              (cons (substring path (string-length under) (string-length path)) acc)
                              acc))
                        '() (vector->list files))])
           (unless (null? texts)
             (emit (list->vector
                     (map (lambda (text) (cons text (string-append folder text)))
                          (append texts (vector->list (folders (list->vector texts)))))))))]))))

(define (%mention-stream folder)
  (lambda (emit)
    (let ([asking #f] [stop void])
      (define (stop!)
        (when asking (cancel-task asking))
        (set! asking #f)
        (stop)
        (set! stop void))
      (define (list-files!)
        (let ([project (guard (c [(not (or (cancelled? c) (warning-only? c))) (emit 'done) (raise c)]) (projects:find folder))])
          (set! asking #f)
          (if project
              (set! stop (projects:list-files project (%mention-receiver emit (projects:root project) folder)))
              (emit 'done))))
      (lambda (prefix)
        (stop!)
        (unless (eof-object? prefix)
          (set! asking (call-as-owner %self (lambda () (spawn-task (lambda (restore) (list-files!)))))))))))

(define (point-in-prompt c)
  (let ([point (views:point (views:current))])
    (and (fx<= (chat/conversation:prompt-start c) point (chat/conversation:prompt-end c)) point)))

;; An @ inside a word, as in an address, starts no mention.
(define (complete-mention)
  (let* ([c (chat/conversation:current)] [point (and c (point-in-prompt c))])
    (and point
         (let* ([b (chat/conversation:buffer c)] [doc (buffers:document b)]
                [start (word-start doc (chat/conversation:prompt-start c) point)])
           (and (fx< start point)
                (eqv? (document:token doc start) #\@)
                (completion:region (fx+ start 1) (word-end doc point (chat/conversation:prompt-end c))
                  (list (completion:source
                          (stream (%mention-stream (with-slash (chat/conversation:folder-for b))))
                          (category completion:relative-file-category)))))))))

(define (annotate-session session)
  (lambda (e details)
    (let ([updated (chat/source:saved-session-updated e)] [messages (chat/source:saved-session-messages e)])
      (list (cons faces:shadow (if updated (completion:age-text updated) ""))
            (cons faces:shadow (if messages (format "~a message~a" messages (if (= messages 1) "" "s")) ""))))))

(define (annotate-choice session)
  (lambda (v details)
    (let ([text (if (chat/source:setting? v) (chat/source:setting-now v) (chat/source:choice-description v))])
      (list (cons faces:shadow (first-line (or text "")))))))

(define (annotate-command session)
  (lambda (command details)
    (list (cons faces:shadow (first-line (or (chat/source:slash-command-description command) ""))))))

(tables:set! completion:annotators session-category annotate-session)
(tables:set! completion:annotators choice-category annotate-choice)
(tables:set! completion:annotators command-category annotate-command)

(hooks:add! completion:find-region complete-mention)

(for-each (lambda (command) (tables:set! commands:command-modes command (list minibuffer:mode)))
  (list toggle-named toggle-order))
