#!tuna
(plugin (automation-list form))
(import (automations) (automations runs) (automations times) (automations prompt) (agents launchers) (ui form) (dates) (dates words) (completion) (completion field) (file-picker)
        (ask) (buffers) (views) (layout) (layout-tabs) (files) (paths) (commands) (modes) (keys) (hooks) (options) (tables)
        (only (datetime) make-instant instant->zoned-date-time zoned-date-time->plain-date zoned-date-time-hour zoned-date-time-minute
          local-time-zone plain-date->iso8601 plain-date-year plain-date-month plain-date-day plain-date-weekday plain-date<?))

(define %self (current-owner))

(tables:define-table keymap "Keys in the form of an automation.")
(hooks:define-hook mode-hook "Called in the form of an automation when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Automation") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; id is the automation's, or #f for a new one, and first what its fields
;; held as the form was made: a setting whose fields hold the same is saved
;; as it was, however it was written. folder is the one the agent was asked
;; last in, or #f.
(define-record-type (%about %make-about %about?) (sealed #t) (fields id first (mutable folder)))

(define %abouts (make-ephemeron-eq-hashtable))
(define (%about-of form) (eq-hashtable-ref %abouts form #f))
(define (%automation form) (let ([id (%about-id (%about-of form))]) (and id (automations:find-automation id))))

(define %clock 24)

;;; What the agents offer

;; Each agent has fields of its own for its model and thinking, so that what
;; was chosen for one is there again when it is.
(define (%of-agent name agent) (string->symbol (format "~a ~a" name agent)))

(define (%agents)
  (map (lambda (p) (cons (car p) (agents/launchers:launcher-title (cdr p)))) (agents/launchers:all)))

(define (%agent-title agent)
  (let ([p (assq agent (%agents))]) (if p (cdr p) (format "~a" agent))))

;; A list of an agent, a folder and a model or #f to what it offers so, to
;; the text of what kept it from telling, or to #t while it is asked.
(define %told (make-hashtable equal-hash equal?))

;; Each agent to what it told last, shown while it is asked again.
(define %told-last (make-eq-hashtable))

(define (%message c)
  (cond
    [(not (message-condition? c)) (format "~s" c)]
    [(and (format-condition? c) (irritants-condition? c)) (apply format (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

(define (%update-forms!)
  (vector-for-each
    (lambda (form) (when (buffers:live? (ui/form:buffer form)) (ui/form:update! form)))
    (hashtable-keys %abouts)))

(define (%ask! agent folder model)
  "Returns what AGENT offers in FOLDER with MODEL as far as it has told, and asks it where it was not asked: agents/launchers:offers, a text, or #t."
  (let ([key (list agent folder model)])
    (or (hashtable-ref %told key #f)
        (let ([launcher (agents/launchers:launcher-of agent)])
          (hashtable-set! %told key #t)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (let ([told (guard (c [(not (or (cancelled? c) (warning-only? c))) (%message c)])
                                ((agents/launchers:launcher-offered launcher) folder model))])
                    (hashtable-set! %told key told)
                    (when (agents/launchers:offers? told) (hashtable-set! %told-last agent told))
                    (%update-forms!))))))
          #t))))

;; A folder half typed may be one by chance, which no agent is started in.
(define (%asked-folder form)
  (let ([about (%about-of form)])
    (unless (and (%about-folder about) (%typing? form 'folder))
      (%about-folder-set! about (or (let ([folder (%folder-in form)]) (and folder (%folder folder))) (files:expanded-path "~/"))))
    (%about-folder about)))

(define (%models form agent)
  "Returns the models of AGENT as far as they are known in FORM: agents/launchers:offers, a text, or #t."
  (let ([told (%ask! agent (%asked-folder form) #f)])
    (if (eq? told #t) (eq-hashtable-ref %told-last agent #t) told)))

(define (%known-model? models model) (and (assoc model (agents/launchers:offers-models models)) #t))

;;; The values of a command as texts

;; Each command has fields of its own for its values, as an agent has.
(define (%of-command command i) (string->symbol (format "value ~a ~a" command i)))

(define-condition-type &unreadable &condition %make-unreadable %unreadable?)

(define (%one-datum text)
  (guard (c [(not (%unreadable? c)) (raise (%make-unreadable))])
    (let* ([port (open-input-string text)] [datum (read port)])
      (if (or (eof-object? datum) (not (eof-object? (read port)))) (raise (%make-unreadable)) datum))))

(define (%trimmed text)
  (define (without-start chars) (cond [(memp (lambda (c) (not (char-whitespace? c))) chars)] [else '()]))
  (list->string (reverse (without-start (reverse (without-start (string->list text)))))))

(define (%blank? text) (string=? "" (%trimmed text)))

(define (%number-in text)
  (let ([n (and (exists char-numeric? (string->list text)) (string->number text))]) (and n (real? n) n)))

(define (%value-in text)
  "Returns the value that TEXT stands for: itself, but for a number, #t, #f, nothing, and what is written in Scheme after a '."
  (let ([alone (%trimmed text)])
    (cond
      [(or (string=? alone "") (string=? alone "#f")) #f]
      [(string=? alone "#t") #t]
      [(char=? #\' (string-ref text 0)) (%one-datum (substring text 1 (string-length text)))]
      [(%number-in alone)]
      [else text])))

(define (%value-text value)
  (let ([plain (cond [(string? value) value] [(number? value) (number->string value)] [(eq? value #t) "#t"] [(not value) ""] [else #f])])
    (if (and plain (string=? plain (%one-line plain)) (guard (c [(%unreadable? c) #f]) (equal? value (%value-in plain))))
        plain
        (format "'~s" value))))

;; All of them empty would mean that the command asks.
(define (%value-texts given) (if (exists values given) (map %value-text given) (map (lambda (value) "#f") given)))

;;; An automation as the values of fields

(define (%one-line text) (list->string (map (lambda (c) (if (memv c '(#\newline #\return #\tab)) #\space c)) (string->list text))))

(define (%zoned seconds) (instant->zoned-date-time (make-instant seconds 0) (local-time-zone)))
(define (%date seconds) (zoned-date-time->plain-date (%zoned seconds)))
(define (%time-text hour minute) (dates/words:write-time (+ (* 60 hour) minute) %clock))
(define (%now) (time-second (current-time)))

(define (%moment-values seconds)
  (let ([zoned (%zoned seconds)])
    (list (cons 'date (dates/words:write-date (zoned-date-time->plain-date zoned)))
          (cons 'time (%time-text (zoned-date-time-hour zoned) (zoned-date-time-minute zoned))))))

(define (%when-values a)
  (let ([schedule (automations/times:parse (automations:automation-when a))])
    (case (car schedule)
      [(days) (list '(when . days) (cons 'days (filter (lambda (d) (memv d (cadr schedule))) '(1 2 3 4 5 6 7))) (cons 'time (%time-text (caddr schedule) (cadddr schedule))))]
      [(every)
       (let-values ([(unit size) (if (= 0 (mod (cadr schedule) 3600)) (values 'hours 3600) (values 'minutes 60))])
         (list '(when . every) (cons 'count (number->string (div (cadr schedule) size))) (cons 'unit unit)))]
      [else
       ;; One that has run has no next time; its run knows when it was due.
       (let* ([run (automations/runs:last-of (automations:automation-id a))] [moment (or (automations:automation-next a) (and run (automations/runs:run-due run)))])
         (cons '(when . once) (if moment (%moment-values moment) '((date . "") (time . "")))))])))

(define (%action-values action)
  (cons (cons 'do (car action))
    (case (car action)
      [(prompt)
       (let ([agent (automations/prompt:setting action 'agent)] [model (automations/prompt:setting action 'model)] [thinking (automations/prompt:setting action 'thinking)])
         (list (cons 'prompt (cadr action)) (cons 'folder (%one-line (files:abbreviated-path (caddr action)))) (cons 'agent agent)
           (cons (%of-agent 'model agent) (if model (%one-line model) "")) (cons (%of-agent 'thinking agent) (if thinking (string->symbol thinking) 'default))
           (cons 'access (or (automations/prompt:setting action 'access) 'read-only))))]
      [(command)
       (cons (cons 'command (symbol->string (cadr action)))
         (map (lambda (i text) (cons (%of-command (cadr action) i) text)) (iota (length (cddr action))) (%value-texts (cddr action))))]
      [else '()])))

(define (%automation-values a)
  (append (list (cons 'name (%one-line (automations:automation-name a))) (cons 'missed (automations:automation-missed a)) (cons 'overlap (automations:automation-overlap a)))
    (%action-values (automations:automation-action a)) (%when-values a)))

(define (%new-values)
  (append
    (let ([agents (map car (%agents))])
      (cons (cons 'agent (and (pair? agents) (car agents)))
        (apply append (map (lambda (agent) (list (cons (%of-agent 'model agent) "") (cons (%of-agent 'thinking agent) 'default))) agents))))
    (list '(do . prompt) '(prompt . "") '(folder . "~/") '(access . read-only) '(command . "")
          '(when . days) '(days 1 2 3 4 5) '(count . "2") '(unit . hours) '(missed . run-once) '(overlap . skip) '(name . ""))
    (%moment-values (automations/times:first-time (automations/times:parse "daily 9:00") (%now) (local-time-zone)))))

(define (%merged new old) (append new (remp (lambda (p) (assq (car p) new)) old)))

(define (%as-it-was? form . names)
  (let ([about (%about-of form)])
    (and (%about-id about)
         (for-all (lambda (name) (equal? (ui/form:value form name) (cond [(assq name (%about-first about)) => cdr] [else ""]))) names))))

;;; What it does

(define (%words text)
  (fold-right
    (lambda (c words) (if (char=? c #\space) (cons "" words) (cons (string-append (string c) (car words)) (cdr words))))
    '("") (string->list text)))

(define (%folder text)
  "Returns the whole path of the folder of this computer that TEXT names, or #f."
  (let ([path (files:expanded-path text)]) (and (string=? "/" (paths:computer path)) (guard (c [#t #f]) (file-directory? path)) path)))

(define (%after-last-slash text)
  (let loop ([i (string-length text)]) (if (or (= i 0) (char=? #\/ (string-ref text (- i 1)))) i (loop (- i 1)))))

(define (%starts? part text)
  (let ([n (string-length part)]) (and (<= n (string-length text)) (string=? part (substring text 0 n)))))

;; The folder typed stands first in the list, so that leaving the field
;; keeps it.
(define (%folders text)
  (let* ([at (%after-last-slash text)] [lead (substring text 0 at)] [typed (string-downcase (substring text at (string-length text)))]
         [above (and (> at 0) (%folder lead))]
         [names (if above (guard (c [#t '()]) (list-sort string-ci<? (directory-list above))) '())]
         [shown (filter (lambda (name)
                          (and (%starts? typed (string-downcase name))
                               (or (%starts? "." typed) (not (%starts? "." name)))
                               (%folder (string-append lead name))))
                  names)])
    (list->vector
      (map (lambda (path) (cons path (files:expanded-path path)))
        (append (if (and above (string=? typed "") (pair? shown)) (list lead) '()) (map (lambda (name) (string-append lead name "/")) shown))))))

;; The field holds a folder, so another path is typed after it, and starts
;; it over at a ~/ or a second slash as in a read of a file's name.
(define (%folder-in form) (let ([text (ui/form:given form 'folder)]) (and text (file-picker:substitute-file-name text))))

(define %folder-type
  (completion/field:type
    (lambda (form) (list (completion:source (candidates (lambda (text) (%folders (file-picker:substitute-file-name text)))) (category completion:file-category) (in-order) (own-matching))))
    #f
    (lambda (form name) (%folder-in form))))

(define (%command name) (and name (let ([name (string->symbol name)]) (and (memq name (commands:public-command-names)) (commands:command-named name)))))

(define (%offered-commands)
  (list->vector
    (map (lambda (c) (cons (symbol->string (commands:command-name c)) c))
      ;; Commands of no mode answer a click, which nobody makes here.
      (remp (lambda (c) (null? (modes:command-modes c))) (map commands:command-named (commands:public-command-names))))))

(define (%in-a-command? text)
  (let ([n (string-length text)])
    (exists
      (lambda (name)
        (let ([name (symbol->string name)])
          (let loop ([i 0]) (and (<= (+ i n) (string-length name)) (or (string=? text (substring name i (+ i n))) (loop (+ i 1)))))))
      (commands:public-command-names))))

(define %command-type
  (completion/field:type
    (lambda (form) (list (completion:source (candidates (%offered-commands)) (category completion:command-category) (styles (list completion:any-order)))))
    #t
    #f))

(define (%first-line text)
  (let loop ([i 0]) (if (or (= i (string-length text)) (char=? #\newline (string-ref text i))) (substring text 0 i) (loop (+ i 1)))))

(define (%documentation command) (let ([d (guard (c [(assertion-violation? c) #f]) (definition-documentation command))]) (and d (%first-line d))))

;; What is wrong with a setting left as it was is said and no more, since
;; what it needs may be there again by the time it runs.
(define (%wrong form names text) (if (apply %as-it-was? form names) (ui/form:note text) (ui/form:mistake (car names) text)))

(define (%needed form name text) (if (or (ui/form:given form name) (%as-it-was? form name)) '() (list (ui/form:missing name text))))

;; What may yet become a folder or a command is no mistake.
(define (%typing? form name) (and (eq? name (ui/form:place form)) (not (ui/form:checked? form))))

(define %model-type
  (completion/field:type
    (lambda (form)
      (let* ([models (%models form (ui/form:value form 'agent))] [names (if (agents/launchers:offers? models) (agents/launchers:offers-models models) '())])
        (list (completion:source (candidates (list->vector (map (lambda (m) (cons (car m) (car m))) names))) (in-order) (styles (list completion:any-order))))))
    #t
    #f))

(define (%name-of value choices) (cond [(and value (assoc value choices)) => cdr] [else value]))

(define (%default-text name) (if name (format "Its default, ~a" name) "Its default"))

(define (%model-row form agent)
  (let* ([title (%agent-title agent)] [name (%of-agent 'model agent)] [models (%models form agent)] [known? (agents/launchers:offers? models)] [model (ui/form:given form name)]
         [names (if known? (agents/launchers:offers-models models) '())])
    (apply ui/form:row "Model"
      (ui/form:field %model-type name "20rem" (%default-text (and known? (%name-of (agents/launchers:offers-model models) names))) #f)
      (cond
        [(eq? models #t) (list (ui/form:note (format "~a is asked for its models …" title)))]
        [(string? models)
         (list (ui/form:note (format "~a did not tell its models: ~a. ~a" title models (if model "This one is looked for when it runs." "It runs with its default."))))]
        [(not model) '()]
        [(%known-model? models model) (let ([shown (%name-of model names)]) (if (string=? shown model) '() (list (ui/form:note shown))))]
        [(%typing? form name) '()]
        [else (list (%wrong form (list name 'agent 'do) (format "~a has no model ~a" title model)))]))))

(define (%thinking-row form agent)
  (let* ([name (%of-agent 'thinking agent)] [chosen (ui/form:value form name)] [model-name (%of-agent 'model agent)] [model (ui/form:given form model-name)] [models (%models form agent)]
         [asked? (and (agents/launchers:offers? models) (or (not model) (and (%known-model? models model) (not (%typing? form model-name)))))]
         [offers (if asked? (%ask! agent (%asked-folder form) model) models)] [known? (and asked? (agents/launchers:offers? offers))]
         [levels (if known? (agents/launchers:offers-thinkings offers) '())]
         [choices (map (lambda (l) (cons (string->symbol (car l)) (cdr l))) levels)]
         [lacks? (not (or (eq? chosen 'default) (assq chosen choices)))])
    (apply ui/form:row "Thinking"
      (ui/form:one-of name
        (cons (cons 'default (let ([own (and known? (pair? levels) (agents/launchers:offers-thinking offers))]) (if own (format "Default (~a)" (%name-of own levels)) "Default")))
          (if (and lacks? (not known?)) (list (cons chosen (symbol->string chosen))) choices))
        (and known? (null? levels) (not lacks?) "This model has none to choose"))
      (cond
        [(and known? lacks?) (list (%wrong form (list name model-name 'agent 'do) (format "This model has no level ~a" chosen)))]
        [(eq? offers #t) (list (ui/form:note "Its levels are asked for …"))]
        [else '()]))))

(define (%access-row form agent)
  (let* ([launcher (agents/launchers:launcher-of agent)] [unheld (and launcher ((agents/launchers:launcher-unheld launcher)))] [full? (eq? 'full (ui/form:value form 'access))])
    (apply ui/form:row (string-append (%agent-title agent) " may")
      (ui/form:one-of 'access (if unheld '((full . "Use all its tools")) '((read-only . "Only read") (full . "Use all its tools"))))
      (append
        (if unheld (list (ui/form:note unheld)) '())
        (cond
          [full? (list (ui/form:note "It can change files and run programs with nobody watching."))]
          [unheld (list (ui/form:missing 'access "Choose whether it may use all its tools"))]
          [else (list (ui/form:note "It reads and searches files, and changes nothing."))])))))

(define (%agent-rows form)
  (let* ([agents (%agents)] [agent (ui/form:value form 'agent)] [loaded? (and (assq agent agents) #t)] [known? (and agent (symbol? agent))])
    (cons
      (apply ui/form:row "Agent"
        (ui/form:one-of 'agent (append agents (if (or loaded? (not known?)) '() (list (cons agent (symbol->string agent))))) (and (null? agents) (not known?) "No agent is loaded"))
        (cond
          [loaded? '()]
          [known? (list (%wrong form '(agent do) (format "~a is not loaded" agent)))]
          [else (list (ui/form:mistake 'agent "An agent is needed to give a prompt to"))]))
      (if loaded? (list (%model-row form agent) (%thinking-row form agent) (%access-row form agent)) '()))))

(define (%prompt-rows form)
  (define folder (%folder-in form))
  (cons*
    (apply ui/form:row "Prompt" (ui/form:lines 'prompt "What it is to do, such as: Summarize my unread mail")
      (%needed form 'prompt "Say what it is to do"))
    (apply ui/form:row "Folder" (ui/form:field %folder-type 'folder "20rem" "~/notes/" #f)
      (cond
        [(not folder) (list (ui/form:missing 'folder "Choose the folder it works in"))]
        [(or (%folder folder) (and (%typing? form 'folder) (> (vector-length (%folders folder)) 0))) '()]
        [else (list (%wrong form '(folder do prompt access) (format "There is no folder ~a on this computer" folder)))]))
    (%agent-rows form)))

(define (%value-label parameter)
  (let ([words (map (lambda (c) (if (char=? c #\-) #\space c)) (string->list (symbol->string parameter)))])
    (list->string (cons (char-upcase (car words)) (cdr words)))))

(define (%value-row form name parameter)
  (let ([label (%value-label parameter)])
    (apply ui/form:row label
      (ui/form:text name "24rem" (and (char=? #\? (string-ref label (- (string-length label) 1))) "#t or #f"))
      (guard (c [(%unreadable? c) (list (%wrong form (list name 'do 'command) "One Scheme value goes after the '"))])
        (%value-in (ui/form:value form name))
        '()))))

(define (%value-rows form command)
  (let ([parameters (commands:command-parameters command)])
    (if (null? parameters)
        '()
        (append
          (map (lambda (name parameter) (%value-row form name parameter)) (%value-names form) parameters)
          (list (ui/form:row ""
                  (ui/form:note
                    (string-append (if (null? (cdr parameters)) "Left empty" "A field left empty is no value. With all of them empty")
                      ", the command asks for what it needs when it runs, and waits until you answer in Tuna."))))))))

(define (%command-rows form)
  (let* ([name (ui/form:given form 'command)] [command (%command name)] [a (%automation form)] [action (and a (automations:automation-action a))]
         [kept (if (and action (eq? 'command (car action)) (%command-as-it-was? form)) (cddr action) '())])
    (cons
      (apply ui/form:row "Command" (ui/form:field %command-type 'command "24rem" "calendar:sync" #f)
        (append
          (cond
            [(not name) (list (ui/form:missing 'command "Choose a command"))]
            [(and (not command) (%typing? form 'command) (for-all %in-a-command? (%words (string-downcase name)))) '()]
            [(not command) (list (%wrong form '(command do) (format "There is no command ~a" name)))]
            [else
             (append (let ([d (%documentation command)]) (if d (list (ui/form:note d)) '()))
               (if (null? (commands:command-parameters command))
                   (list (ui/form:note "If it asks something, it waits until you answer in Tuna, and does not run again before that."))
                   '()))])
          (if (or (null? kept) (and command (= (length kept) (length (commands:command-parameters command)))))
              '()
              (list (ui/form:note (format "It is saved with ~{~s~^ ~}, which are not the values it takes. They stay until you change the command or a value." kept))))))
      (if command (%value-rows form command) '()))))

(define (%value-names form)
  (let* ([name (ui/form:given form 'command)] [command (%command name)])
    (if command (map (lambda (i) (%of-command name i)) (iota (length (commands:command-parameters command)))) '())))

(define (%command-as-it-was? form) (apply %as-it-was? form 'command (%value-names form)))

(define (%command-values form)
  (let ([texts (map (lambda (name) (ui/form:value form name)) (%value-names form))])
    (if (for-all %blank? texts) '() (map %value-in texts))))

(define (%action form)
  "Returns the action that FORM describes, which has no mistakes. A part the user left alone is as the automation has it now, which code may have changed since the form was made."
  (let* ([value (lambda (name) (ui/form:value form name))] [a (%automation form)] [now (if a (automations:automation-action a) '(none))]
         [part (lambda (name now edited) (if (and now (%as-it-was? form name)) (car now) (edited)))])
    (cond
      [(apply %as-it-was? form
         (case (value 'do) [(prompt) (cons* (%of-agent 'model (value 'agent)) (%of-agent 'thinking (value 'agent)) '(do prompt folder agent access))] [(command) (cons* 'do 'command (%value-names form))] [else '(do)]))
       now]
      [(eq? 'prompt (value 'do))
       (let* ([now (and (eq? 'prompt (car now)) now)] [set-now (lambda (name) (and now (list (automations/prompt:setting now name))))]
              [agent (part 'agent (set-now 'agent) (lambda () (value 'agent)))]
              ;; What was set for another agent is none of this one's.
              [of-agent (lambda (name) (and now (eq? agent (automations/prompt:setting now 'agent)) (set-now name)))]
              [model (let ([field (%of-agent 'model agent)]) (part field (of-agent 'model) (lambda () (ui/form:given form field))))]
              [thinking (let ([field (%of-agent 'thinking agent)])
                          (part field (of-agent 'thinking) (lambda () (let ([v (value field)]) (and (symbol? v) (not (eq? v 'default)) (symbol->string v))))))]
              ;; One that gives no prompt now has no full access to keep.
              [access (part 'access (if now (set-now 'access) '(#f)) (lambda () (value 'access)))])
         (cons* 'prompt
           (part 'prompt (and now (cdr now)) (lambda () (value 'prompt)))
           (part 'folder (and now (cddr now)) (lambda () (ui/form:given form 'folder)))
           (filter cadr (list (list 'agent agent) (list 'model model) (list 'thinking thinking) (list 'access access)))))]
      [else
       (let ([now (and (eq? 'command (car now)) now)])
         (if (and now (%command-as-it-was? form))
             now
             (cons* 'command (string->symbol (ui/form:given form 'command)) (%command-values form))))])))

(define (%offered-name form)
  (let* ([text (or (if (eq? 'prompt (ui/form:value form 'do)) (ui/form:given form 'prompt) (ui/form:given form 'command)) "")] [line (%one-line (%first-line text))])
    (if (<= (string-length line) 40)
        line
        (substring line 0 (let loop ([i 40]) (cond [(= i 0) 40] [(char=? #\space (string-ref line i)) i] [else (loop (- i 1))]))))))

;;; When it runs

(define %day-names '((1 . "Mon") (2 . "Tue") (3 . "Wed") (4 . "Thu") (5 . "Fri") (6 . "Sat") (7 . "Sun")))

(define (%count form)
  (let* ([text (ui/form:given form 'count)] [n (and text (for-all char-numeric? (string->list text)) (string->number text))]) (and n (<= 1 n 100000) n)))

(define (%when-fields form) (cons 'when (case (ui/form:value form 'when) [(once) '(date time)] [(days) '(days time)] [else '(count unit)])))
(define (%when-as-it-was? form) (apply %as-it-was? form (%when-fields form)))

(define (%when form)
  "Returns when FORM says it runs, as automations:add! takes it, or #f while that is not whole."
  (if (%when-as-it-was? form)
      (automations:automation-when (%automation form))
      (let* ([minute (dates:minute-in form 'time %clock)] [time (and minute (dates/words:write-time minute 24))])
        (case (ui/form:value form 'when)
          [(once) (let ([date (dates:date-in form 'date)]) (and date time (string-append (plain-date->iso8601 date) " " time)))]
          [(days)
           (let ([days (ui/form:value form 'days)])
             (and time (pair? days)
                  (string-append
                    (cond
                      [(equal? days '(1 2 3 4 5 6 7)) "daily"]
                      [(equal? days '(1 2 3 4 5)) "weekdays"]
                      [else (format "~{~a~^,~}" (map (lambda (d) (string-downcase (cdr (assv d %day-names)))) days))])
                    " " time)))]
          [else (let ([n (%count form)]) (and n (%every-text n (ui/form:value form 'unit))))]))))

(define (%every-text n unit) (format "every ~d ~a" n (let ([s (symbol->string unit)]) (if (= n 1) (substring s 0 (- (string-length s) 1)) s))))

(define (%moment-text seconds)
  (let* ([zoned (%zoned seconds)] [date (zoned-date-time->plain-date zoned)] [today (dates:today)])
    (format "~a ~d ~a~a, ~a" (dates/words:weekday (plain-date-weekday date)) (plain-date-day date) (dates/words:month date)
      (if (= (plain-date-year date) (plain-date-year today)) "" (format " ~d" (plain-date-year date)))
      (%time-text (zoned-date-time-hour zoned) (zoned-date-time-minute zoned)))))

(define (%next-text form)
  (cond
    [(%when-as-it-was? form)
     (let* ([a (%automation form)] [next (and a (automations:automation-next a))])
       (cond
         [(not a) "It was deleted"]
         [(not next) "It has run, and does not run again"]
         [(automations:automation-paused? a) (string-append "Paused. Its next time is " (%moment-text next))]
         [else (string-append "Next: " (%moment-text next))]))]
    [(eq? 'every (ui/form:value form 'when))
     (let* ([n (%count form)] [text (and n (let ([every (%every-text n (ui/form:value form 'unit))]) (substring every 6 (string-length every))))])
       (and n
            (if (= n 1)
                (format "First one ~a after you save it, then every ~:*~a" (substring text 2 (string-length text)))
                (format "First ~a after you save it, then every ~:*~a" text))))]
    [(%when form) => (lambda (text) (string-append "Next: " (%moment-text (automations/times:first-time (automations/times:parse text) (%now) (local-time-zone)))))]
    [else #f]))

(define (%past form)
  "Returns the field that puts the time of FORM in the past and what to say of it, or two #f."
  (let ([date (dates:date-in form 'date)])
    (cond
      [(%when-as-it-was? form) (values #f #f)]
      [(and date (plain-date<? date (dates:today))) (values 'date "That day has passed")]
      [(let ([when (%when form)]) (and when (<= (automations/times:first-time (automations/times:parse when) (%now) (local-time-zone)) (%now))))
       (let ([now (%zoned (%now))]) (values 'time (format "That time has passed: it is ~a" (%time-text (zoned-date-time-hour now) (zoned-date-time-minute now)))))]
      [else (values #f #f)])))

(define (%time-row form past past-text)
  (apply ui/form:row "Time" (dates:time-field 'time %clock)
    (cond
      [(%when-as-it-was? form) (list (ui/form:aside (%next-text form)))]
      [(not (ui/form:given form 'time)) (list (ui/form:missing 'time "Choose a time"))]
      [(not (dates:minute-in form 'time %clock)) (list (ui/form:mistake 'time "Not a time of day, such as 9:00 or 3pm"))]
      [(eq? past 'time) (list (ui/form:mistake 'time past-text))]
      [past '()]
      [(%next-text form) => (lambda (text) (list (ui/form:aside text)))]
      [else '()])))

(define (%when-rows form)
  (cons (ui/form:row "When" (ui/form:one-of 'when '((once . "Once") (days . "On days") (every . "Every so often"))))
    (case (ui/form:value form 'when)
      [(once)
       (let-values ([(past text) (%past form)])
         (list
           (apply ui/form:row "Date" (dates:date-field 'date)
             (cond
               [(%when-as-it-was? form) '()]
               [(not (ui/form:given form 'date)) (list (ui/form:missing 'date "Choose a day"))]
               [(not (dates:date-in form 'date)) (list (ui/form:mistake 'date "Not a day, such as fri, 12 jan or +3"))]
               [(eq? past 'date) (list (ui/form:mistake 'date text))]
               [else '()]))
           (%time-row form past text)))]
      [(days)
       (list
         (apply ui/form:row "Days" (ui/form:several-of 'days %day-names)
           (if (null? (ui/form:value form 'days)) (list (ui/form:mistake 'days "Choose a day at least")) '()))
         (%time-row form #f #f))]
      [else
       (list
         (apply ui/form:row "Every" (ui/form:number 'count "4rem") (ui/form:one-of 'unit '((minutes . "Minutes") (hours . "Hours")))
           (cond
             [(not (ui/form:given form 'count)) (list (ui/form:missing 'count "How many?"))]
             [(not (%count form)) (list (ui/form:mistake 'count "A whole number from 1 to 100000"))]
             [else (list (ui/form:note (%next-text form)))])))])))

;;; The form

(define (%rows form)
  (let* ([a (%automation form)] [gone? (and (%about-id (%about-of form)) (not a))] [do (ui/form:value form 'do)] [kind (cdr (assq 'do (%about-first (%about-of form))))])
    (unless (%about-id (%about-of form)) (ui/form:offer! form 'name (%offered-name form)))
    (append
      (list
        (ui/form:title (if (%about-id (%about-of form)) "Change automation" "New automation"))
        (apply ui/form:row "Do"
          (ui/form:one-of 'do
            (append '((prompt . "Ask an agent") (command . "Run a command")) (if (memq kind '(prompt command)) '() (list (cons kind (symbol->string kind))))))
          (cond
            [gone? (list (ui/form:mistake 'do "This automation was deleted. a in the list adds one"))]
            [(and a (not (memq do '(prompt command)))) (list (ui/form:note (automations:describe-action a)))]
            [else '()])))
      (case do [(prompt) (%prompt-rows form)] [(command) (%command-rows form)] [else '()])
      (%when-rows form)
      (list
        (ui/form:row "If missed" (ui/form:one-of 'missed '((run-once . "Run once when Tuna opens") (skip . "Skip")))
          (ui/form:note "For times that pass while Tuna is closed or the computer sleeps.")))
      (if (eq? 'once (ui/form:value form 'when))
          '()
          (list
            (ui/form:row "If still running" (ui/form:one-of 'overlap '((skip . "Skip") (run-both . "Run both")))
              (ui/form:note "For a time that comes before the last run has ended."))))
      (list
        (apply ui/form:row "Name" (ui/form:text 'name "20rem" "Mail summary") (%needed form 'name "Give it a name"))
        (ui/form:row "" (ui/form:button save "Save" "C-c C-c" #t) (ui/form:button ui/form:cancel "Cancel" "C-c C-k"))))))

;; An agent asked before may have other models by now.
(define (%make id)
  (hashtable-clear! %told)
  (let* ([a (and id (automations:find-automation id))] [values (if a (%merged (%automation-values a) (%new-values)) (%new-values))] [about (%make-about id values #f)]
         [form (ui/form:make (if id (format "*automation ~d*" id) "*new automation*") mode values
                 (lambda (form)
                   (unless (%about-of form) (eq-hashtable-set! %abouts form about))
                   (%rows form)))])
    (buffers:with-buffer (ui/form:buffer form)
      (options:set-local! layout:view-title (if a (string-append "Automation: " (%one-line (automations:automation-name a))) "New automation") layout-tabs:icon 'watch))
    form))

(define (show! id)
  "Shows the form of the automation ID, or for #f of a new one. One left open with something filled in is shown as it was left."
  (let* ([b (buffers:find (if id (format "*automation ~d*" id) "*new automation*"))] [left (and b (ui/form:of-buffer b))]
         [form (if (and left (ui/form:changed? left)) left (begin (when b (buffers:kill! b)) (call-as-owner %self (lambda () (%make id)))))])
    (ui/form:show! form)
    (unless (eq? form left)
      (ui/form:go-to! form (case (ui/form:value form 'do) [(prompt) 'prompt] [(command) 'command] [else 'do])))))

(define (%changes form a)
  (let ([value (lambda (name) (ui/form:value form name))] [action (%action form)] [when (%when form)])
    (append
      (if (%as-it-was? form 'name) '() (list 'name (ui/form:given form 'name)))
      (if (equal? action (automations:automation-action a)) '() (list 'action action))
      (if (%when-as-it-was? form) '() (list 'when when))
      (if (%as-it-was? form 'missed) '() (list 'missed (value 'missed)))
      (if (%as-it-was? form 'overlap) '() (list 'overlap (value 'overlap))))))

(hooks:define-hook saved "Called with the id of an automation as its form has saved it and closed, in the view the form was in.")

(commands:define-command (save)
  "Saves the automation and leaves its form."
  (let* ([form (ui/form:in (views:current))] [about (and form (%about-of form))])
    (unless about (error 'automation-list/form:save "Not in the form of an automation"))
    (ui/form:check! form)
    (let* ([id (%about-id about)] [a (%automation form)])
      (let* ([id (if a
                     (let ([changes (%changes form a)]) (unless (null? changes) (apply automations:edit! id changes)) id)
                     (automations:add! (ui/form:given form 'name) (%when form) (%action form)
                       (list 'missed (ui/form:value form 'missed)) (list 'overlap (ui/form:value form 'overlap))))]
             [a (automations:find-automation id)] [next (automations:automation-next a)])
        (ui/form:close! form)
        (saved id)
        (ask:message
          (string-append "Saved " (%one-line (automations:automation-name a))
            (cond [(automations:automation-paused? a) ". It is paused"] [next (string-append ". Next: " (%moment-text next))] [else ""])))))))

;; Removed from its list, it leaves its form open beside it.
(define (%tell-of-removed)
  (vector-for-each
    (lambda (form)
      (when (and (buffers:live? (ui/form:buffer form)) (%about-id (%about-of form)) (not (%automation form)))
        (ui/form:update! form)))
    (hashtable-keys %abouts)))

(hooks:add! automations:changed %tell-of-removed)
(keys:bind! keymap "C-c C-c" save)
(keys:bind! keymap "C-c C-k" ui/form:cancel)
(tables:set! commands:command-modes save (list mode))
