#!tuna
(plugin (chat drawing))
(import (agents marks) (buffers) (document) (views) (files) (markdown) (rich-text) (faces) (web) (haml) (options) (tables) (chat text))

(tables:define-table block-kinds "The kinds that fold, each a kind's constructor.")

(options:define-option thinking-shown? #f boolean? "Whether an agent's finished thinking stays unfolded.")

(options:define-option group-calls? #t boolean? "Whether finished tool calls next to each other fold into one row.")

(define-enumeration call-kind (command read edit search fetch other) %call-kinds)

(tables:define-table prompt-keymap "Keys in a chat's prompt.")

(tables:define-table transcript-keymap "Keys in the conversation above a chat's prompt.")

(tables:define-table source-parts-keymap "Keys on what a source draws above and below a chat's prompt.")

(tables:define-table question-keymap "Keys in one of an agent's questions.")

(tables:define-table answers-keymap "Keys on a question's list of answers.")

(tables:define-table fold-header-keymap "Clicks on the header of a tool call, of a group of calls or of thinking.")

(tables:define-table empty-header-keymap "Clicks on the header of a block that holds nothing.")

(tables:define-table subagent-call-keymap "Keys and clicks on the header of a call that started a subagent.")

(tables:define-table subagent-list-keymap "Keys on the block of a chat's subagents.")

(tables:define-table subagent-keymap "Keys and clicks on a subagent's row.")

(tables:define-table more-subagents-keymap "Keys and clicks on the row that shows the rest of the subagents.")

(tables:define-table option-keymap "Keys on a choice of one entry of a question that asks several things.")

(tables:define-table field-keymap)

(tables:define-table pictures-keymap "Keys and clicks on pictures in the conversation.")

(tables:define-table earlier-keymap "Clicks on the arrow to a message's version before.")

(tables:define-table later-keymap "Clicks on the arrow to a message's version after.")

(define-enumeration text-state (streaming live history) %text-states)

(define (%refuse-edits node edit) #f)

(define (attribute node name) (document:node-attribute node name #f))

(define (%symbol-text v) (and v (symbol->string v)))

(define (%draw-chat node view)
  (haml (:div.chat (views:draw-children view node))))

(define (%draw-transcript node view)
  (haml (:div.chat-transcript ([data-read-only]) (views:draw-children view node))))

(define (%draw-user-message node view)
  (haml (:div.chat-user-message (views:draw-children view node))))

(define (%draw-reply node view)
  (haml (:div.chat-reply ([data-stop (%symbol-text (attribute node 'stop))]) (views:draw-children view node))))

(define (%draw-thinking node view)
  (haml (:div.chat-thinking.chat-block ([data-open (attribute node 'open)]) (views:draw-children view node))))

(define (%draw-tool-call node view)
  (haml (:div.chat-tool-call.chat-block ([data-state (%symbol-text (attribute node 'state))] [data-open (attribute node 'open)])
          (views:draw-children view node))))

(define (%draw-group node view)
  (haml (:div.chat-group.chat-block ([data-open (attribute node 'open)]) (views:draw-children view node))))

(define (%draw-subagent-list node view)
  (haml (:div.chat-subagent-list (views:draw-children view node))))

(define (%draw-subagents node view)
  (haml (:div.chat-subagents.chat-block ([data-open (attribute node 'open)] [data-chosen (attribute node 'chosen)])
          (views:draw-children view node))))

;; The state is said in words beside its mark.
(define (%draw-subagent node view)
  (let ([status (attribute node 'status)])
    (haml (:div.chat-subagent ([data-status (%symbol-text status)] [style "--chat-subagent-depth:" (number->string (attribute node 'depth))])
            (:span.chat-subagent-mark ([aria-hidden "true"]) (agents/marks:status-icon status))
            (views:draw-children view node)))))

(define (%draw-subagent-title node view)
  (haml (:span.chat-subagent-title (views:draw-children view node))))

(define (%draw-subagent-state node view)
  (haml (:span.chat-subagent-state (views:draw-children view node))))

(define (%draw-subagent-detail node view)
  (haml (:span.chat-subagent-detail (views:draw-children view node))))

(define (%draw-subagent-age node view)
  (haml (:span.chat-subagent-age (views:draw-children view node))))

(define (%draw-more-subagents node view)
  (haml (:div.chat-more-subagents (views:draw-children view node))))

(define (%draw-parent-line node view)
  (haml (:div.chat-parent-line (views:draw-children view node))))

(define (%level-face level)
  (case level
    [(error) (symbol->string faces:error)]
    [(warning) (symbol->string faces:warning)]
    [else #f]))

(define (%draw-notice node view)
  (let ([level (attribute node 'level)])
    (haml (:div.chat-notice ([data-level (%symbol-text level)] [data-face (%level-face level)])
            (views:draw-children view node)))))

(define (%draw-header node view)
  (haml (:div.chat-header (views:draw-children view node))))

(define (%draw-subject node view)
  (haml (:span.chat-subject (views:draw-children view node))))

(define (%draw-subject-end node view)
  (haml (:span.chat-subject-end (views:draw-children view node))))

(define (%draw-fold-header node view)
  (haml (:div.chat-header.chat-fold-header (views:draw-children view node))))

(define (%draw-empty-header node view)
  (haml (:div.chat-header.chat-empty-header (views:draw-children view node))))

(define (%draw-name node view)
  (haml (:span.chat-name (views:draw-children view node))))

(define (%draw-detail node view)
  (haml (:span.chat-detail (views:draw-children view node))))

(define (%draw-output node view)
  (haml (:div.chat-output (rich-text:copy-button node view) (views:draw-children view node))))

(define (%draw-diff node view)
  (haml (:div.chat-diff (views:draw-children view node))))

(define (%draw-removed node view)
  (haml (:div.chat-removed ([data-face (symbol->string faces:diff.minus)]) (views:draw-children view node))))

(define (%draw-added node view)
  (haml (:div.chat-added ([data-face (symbol->string faces:diff.plus)]) (views:draw-children view node))))

(define (%draw-questions node view)
  (haml (:div.chat-questions (views:draw-children view node))))

(define (%draw-question node view)
  (haml (:div.chat-question (views:draw-children view node))))

(define (%draw-asker node view)
  (haml (:div.chat-asker (views:draw-children view node))))

(define (%draw-message node view)
  (haml (:div.chat-message ([data-code (attribute node 'code)]) (views:draw-children view node))))

(define (%draw-answers node view)
  (haml (:div.chat-answers (views:draw-children view node))))

(define (%draw-field node view)
  (haml (:div.chat-field ([data-lines (attribute node 'lines)]) (views:draw-children view node))))

(define (%draw-entry node view)
  (haml (:div.chat-entry (views:draw-children view node))))

(define (%draw-option node view)
  (haml (:div.chat-option ([data-several (attribute node 'several)] [data-chosen (attribute node 'chosen)])
          (views:draw-children view node))))

(define (%draw-actions node view)
  (haml (:div.chat-actions (views:draw-children view node))))

(define (%draw-queue node view)
  (haml (:div.chat-queue (views:draw-children view node))))

(define (%draw-queued node view)
  (haml (:div.chat-queued ([data-delivery (%symbol-text (attribute node 'delivery))]) (views:draw-children view node))))

(define (%draw-tag node view)
  (haml (:span.chat-tag (views:draw-children view node))))

(define (%draw-pictures node view)
  (haml (:div.chat-pictures (views:draw-children view node))))

(define (%draw-attachments node view)
  (haml (:div.chat-attachments (views:draw-children view node))))

(define (%draw-attachment node view)
  (haml (:div.chat-attachment (views:draw-children view node))))

(define (%draw-foot node view)
  (haml (:div.chat-foot (views:draw-children view node))))

(define (%draw-turn node view)
  (haml (:span.chat-turn (views:draw-children view node))))

(define (%draw-label node view)
  (haml (:span.chat-label (views:draw-children view node))))

(define (%draw-place node view)
  (haml (:div.chat-place (views:draw-children view node))))

(define (%draw-source-parts node view)
  (haml (:div.chat-source-parts ([data-placement (%symbol-text (attribute node 'placement))])
          (views:draw-children view node))))

(define (%draw-prompt node view)
  (haml (:div.chat-prompt (views:draw-children view node))))

;; A deletion puts back the line breaks it keeps, so only an edit that
;; adds one adds a line.
(define (%field-edit? node edit)
  (or (attribute node 'lines)
      (<= (%line-breaks (buffers:edit-inserted edit)) (%line-breaks (buffers:edit-removed edit)))))

(define (%line-breaks piece)
  (let ([doc (buffers:piece-document piece)])
    (- (document:line doc (document:length doc)) 1)))

(buffers:define-kind conversation (content nodes) (consent %refuse-edits) (draw %draw-chat))
(buffers:define-kind transcript (content nodes) (consent %refuse-edits) (keymap transcript-keymap) (draw %draw-transcript))
(buffers:define-kind item (content nodes) (consent %refuse-edits))
(buffers:define-kind user-message (content nodes) (consent %refuse-edits) (draw %draw-user-message))
(buffers:define-kind reply (content nodes) (consent %refuse-edits) (draw %draw-reply))
(buffers:define-kind thinking (content nodes) (consent %refuse-edits) (draw %draw-thinking))
(buffers:define-kind tool-call (content nodes) (consent %refuse-edits) (draw %draw-tool-call))
(buffers:define-kind group (content nodes) (consent %refuse-edits) (draw %draw-group))
(buffers:define-kind fold-header (consent %refuse-edits) (keymap fold-header-keymap) (draw %draw-fold-header))
(buffers:define-kind %subagent-call-header (consent %refuse-edits) (keymap subagent-call-keymap) (draw %draw-fold-header))
(buffers:define-kind %empty-header (stops none) (consent %refuse-edits) (keymap empty-header-keymap) (draw %draw-empty-header))
(buffers:define-kind subject (inline) (consent %refuse-edits) (draw %draw-subject))
(buffers:define-kind %subject-end (inline) (consent %refuse-edits) (draw %draw-subject-end))
(buffers:define-kind notice (consent %refuse-edits) (draw %draw-notice))
(buffers:define-kind header (consent %refuse-edits) (draw %draw-header))
(buffers:define-kind name (inline) (consent %refuse-edits) (draw %draw-name))
(buffers:define-kind detail (inline) (consent %refuse-edits) (draw %draw-detail))
(buffers:define-kind output (consent %refuse-edits) (draw %draw-output))
(buffers:define-kind diff (content nodes) (consent %refuse-edits) (draw %draw-diff))
(buffers:define-kind removed (consent %refuse-edits) (draw %draw-removed))
(buffers:define-kind added (consent %refuse-edits) (draw %draw-added))
(buffers:define-kind questions (content nodes) (consent %refuse-edits) (draw %draw-questions))
(buffers:define-kind question (content nodes) (consent %refuse-edits) (keymap question-keymap) (draw %draw-question))
(buffers:define-kind asker (consent %refuse-edits) (draw %draw-asker))
(buffers:define-kind message (consent %refuse-edits) (draw %draw-message))
(buffers:define-kind answers (content nodes) (consent %refuse-edits) (keymap answers-keymap) (draw %draw-answers))
(buffers:define-kind field (isolating) (consent %field-edit?) (keymap field-keymap) (draw %draw-field))
(buffers:define-kind %entry (content nodes) (consent %refuse-edits) (draw %draw-entry))
(buffers:define-kind option (consent %refuse-edits) (keymap option-keymap) (draw %draw-option))
(buffers:define-kind actions (stops children) (consent %refuse-edits) (draw %draw-actions))
(buffers:define-kind queue (content nodes) (consent %refuse-edits) (draw %draw-queue))
(buffers:define-kind queued-text (consent %refuse-edits) (draw %draw-queued))
(buffers:define-kind tag (inline) (consent %refuse-edits) (draw %draw-tag))
(buffers:define-kind pictures (consent %refuse-edits) (keymap pictures-keymap) (draw %draw-pictures))
(buffers:define-kind attachments (content nodes) (consent %refuse-edits) (draw %draw-attachments))
(buffers:define-kind attachment (consent %refuse-edits) (draw %draw-attachment))
(buffers:define-kind foot (consent %refuse-edits) (draw %draw-foot))
(buffers:define-kind %earlier (inline) (consent %refuse-edits) (keymap earlier-keymap) (draw %draw-turn))
(buffers:define-kind %later (inline) (consent %refuse-edits) (keymap later-keymap) (draw %draw-turn))
(buffers:define-kind label (inline) (consent %refuse-edits) (draw %draw-label))
(buffers:define-kind places (content nodes) (consent %refuse-edits))
(buffers:define-kind subagent-list (content nodes) (consent %refuse-edits) (draw %draw-subagent-list))
(buffers:define-kind subagents (content nodes) (consent %refuse-edits) (keymap subagent-list-keymap) (draw %draw-subagents))
(buffers:define-kind subagent (consent %refuse-edits) (keymap subagent-keymap) (draw %draw-subagent))
(buffers:define-kind subagent-title (inline) (consent %refuse-edits) (draw %draw-subagent-title))
(buffers:define-kind subagent-state (inline) (consent %refuse-edits) (draw %draw-subagent-state))
(buffers:define-kind subagent-detail (inline) (consent %refuse-edits) (draw %draw-subagent-detail))
(buffers:define-kind subagent-age (inline) (consent %refuse-edits) (draw %draw-subagent-age))
(buffers:define-kind more-subagents (consent %refuse-edits) (keymap more-subagents-keymap) (draw %draw-more-subagents))
(buffers:define-kind parent-line (consent %refuse-edits) (draw %draw-parent-line))
(buffers:define-kind place (consent %refuse-edits) (draw %draw-place))
(buffers:define-kind source-parts (content nodes) (consent %refuse-edits) (keymap source-parts-keymap) (draw %draw-source-parts))
(buffers:define-kind prompt (isolating) (keymap prompt-keymap) (draw %draw-prompt))

;; Finished text is converted once and kept while its string lives. A
;; weak table hands its procedures the broken-weak-pair object once a key
;; is collected, so they take any value.
(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields every-line-break? blocks converting)
  (protocol
    (lambda (new)
      (lambda (every-line-break?)
        (new every-line-break?
             (make-weak-hashtable (lambda (s) (if (string? s) (string-hash s) 0))
                                  (lambda (a b) (and (string? a) (string? b) (string=? a b))))
             (make-hashtable string-hash string=?))))))

(define %prose (%make-reading #f))

;; The lines of a message of yours are those you typed.
(define %typed (%make-reading #t))

(define %waiting-texts '())

(define (%converted-blocks reading text)
  (markdown:blocks text (%reading-every-line-break? reading)))

(define %unconverted? #f)

;; What THUNK gives, and whether anything it drew is still to be converted.
(define (call-noting-unconverted thunk)
  (fluid-let ([%unconverted? #f])
    (let ([v (thunk)]) (values v %unconverted?))))

(define (%finished-blocks reading text now?)
  (or (hashtable-ref (%reading-blocks reading) text #f)
      (if now?
          (let ([blocks (%converted-blocks reading text)])
            (hashtable-set! (%reading-blocks reading) text blocks)
            blocks)
          (begin
            (unless (hashtable-contains? (%reading-converting reading) text)
              (hashtable-set! (%reading-converting reading) text #t)
              (set! %waiting-texts (cons (cons reading text) %waiting-texts)))
            (set! %unconverted? #t)
            (%plain-blocks text)))))

(define (%plain-blocks text)
  (if (string=? text "")
      '()
      (list (rich-text:paragraph '((key . 0))
              (if (char=? (string-ref text (fx- (string-length text) 1)) #\newline) text (string-append text "\n"))))))

;; History is converted on a thread of this plugin's own, which posts the
;; blocks back and calls CONVERTED!, since a long session's Markdown takes
;; seconds.
(define (convert-waiting! converted!)
  (unless (null? %waiting-texts)
    (let ([texts %waiting-texts])
      (set! %waiting-texts '())
      (fork-task
        (lambda (restore)
          (let ([results (map (lambda (waiting)
                                (guard (c [#t (list waiting (%plain-blocks (cdr waiting)) c)])
                                  (list waiting (%converted-blocks (car waiting) (cdr waiting)) #f)))
                              texts)])
            (spawn-task
              (lambda (restore)
                (for-each (lambda (r)
                            (let ([reading (car (car r))] [text (cdr (car r))])
                              (hashtable-delete! (%reading-converting reading) text)
                              (hashtable-set! (%reading-blocks reading) text (cadr r)))
                            (when (caddr r) (report (caddr r))))
                          results)
                (converted!)))))))))

(define (%rekey blocks prefix)
  (map (lambda (b)
         (if (pair? b)
             (let ([key (cond [(assq 'key (cadr b)) => cdr] [else #f])])
               (cons (car b) (cons (cons (cons 'key (cons prefix key)) (remp (lambda (a) (eq? (car a) 'key)) (cadr b)))
                                   (cddr b))))
             b))
       blocks))

(define (%check-markdown who text state)
  (unless (string? text)
    (assertion-violation who "not a string" text))
  (unless (enum-set-member? state %text-states-universe)
    (assertion-violation who "not a text state" state)))

(define (markdown-blocks text state key)
  (%check-markdown 'chat/drawing:markdown-blocks text state)
  (%rekey (case state
            [(streaming) (markdown:unfinished-blocks text)]
            [(live) (%finished-blocks %prose text #t)]
            [else (%finished-blocks %prose text #f)])
          key))

;; A message of yours is finished, so it is never still streaming.
(define (message-blocks text state key)
  (%check-markdown 'chat/drawing:message-blocks text state)
  (%rekey (%finished-blocks %typed text (eq? state (text-state live))) key))

;; An agent may say that it thought and not what, which leaves nothing to
;; unfold.
(define (thought key text state open? writing?)
  (%check-markdown 'chat/drawing:thought text state)
  (let* ([held? (not (string=? (trimmed text) ""))] [open? (and held? open? #t)])
    (apply thinking (list (cons 'key key) (cons 'open open?) (cons 'writing (and writing? #t)))
      ((if held? fold-header %empty-header) '() (if writing? "Thinking…\n" "Thinking\n"))
      (if open? (markdown-blocks text state 0) '()))))

(define %most-of-a-line 600)

;; A row has room for one line, which reads as words only without
;; Markdown's marks. A line of marks alone, such as a fence, says nothing.
(define (plain-first-line text)
  (unless (string? text)
    (assertion-violation 'chat/drawing:plain-first-line "not a string" text))
  (let loop ([rest text])
    (if (string=? rest "")
        ""
        (let* ([line (first-line rest)]
               [blocks (markdown:unfinished-blocks (if (fx> (string-length line) %most-of-a-line) (substring line 0 %most-of-a-line) line))]
               [said (trimmed (joined (map (lambda (b) (document:text (document:from-datum b))) blocks) " "))])
          (if (string=? said "") (loop (after-first-line rest)) said)))))

(define %text-states-universe (enum-set-universe (%text-states streaming)))

(define (changed-lines old new)
  (unless (or (not old) (string? old))
    (assertion-violation 'chat/drawing:changed-lines "not a string or #f" old))
  (unless (string? new)
    (assertion-violation 'chat/drawing:changed-lines "not a string" new))
  (append (map (lambda (l) (removed '() (ended-line l))) (lines (or old "")))
          (map (lambda (l) (added '() (ended-line l))) (lines new))))

(define (short-path path folder)
  (unless (and (string? path) (string? folder))
    (assertion-violation 'chat/drawing:short-path "not strings" path folder))
  (let ([under (with-slash folder)])
    (if (and (prefix? under path) (fx> (string-length path) (string-length under)))
        (substring path (string-length under) (string-length path))
        (files:abbreviated-path path))))

;; What ends in a path is cut before its last name, which tells more than
;; the folders before it.
(define (path-subject text)
  (unless (string? text)
    (assertion-violation 'chat/drawing:path-subject "not a string" text))
  (let loop ([i (fx- (string-length text) 2)])
    (cond
      [(fx< i 0) text]
      [(char=? (string-ref text i) #\/) (cons (substring text 0 (fx+ i 1)) (substring text (fx+ i 1) (string-length text)))]
      [else (loop (fx- i 1))])))

(define (subject-text s)
  (if (pair? s) (string-append (car s) (cdr s)) s))

(define (call-header tool title details)
  (%header fold-header tool title details))

;; A click opens the subagent, so it has a kind of its own.
(define (subagent-call-header tool title details)
  (%header %subagent-call-header tool title details))

(define (%header make tool title details)
  (unless (or (not tool) (string? tool))
    (assertion-violation 'chat/drawing:call-header "neither a string nor #f" tool))
  (unless (or (string? title) (and (pair? title) (string? (car title)) (string? (cdr title))))
    (assertion-violation 'chat/drawing:call-header "neither a string nor a path-subject" title))
  (unless (and (list? details) (for-all string? details))
    (assertion-violation 'chat/drawing:call-header "not a list of strings" details))
  (apply make '()
    (append
      (if tool (list (name '() tool) " ") '())
      (if (pair? title)
          (list (subject '() (car title)) (%subject-end '() (cdr title)))
          (list (subject '() title)))
      (if (null? details) '() (list (detail '() (string-append " · " (joined details " · ")))))
      '("\n"))))

;; A view 320 px wide shows about this much of a header's subject.
(define %shown-whole-length 24)

(define (call-input shown whole)
  (unless (and (string? shown) (string? whole))
    (assertion-violation 'chat/drawing:call-input "not strings" shown whole))
  (if (and (string=? shown whole) (fx<= (string-length whole) %shown-whole-length))
      '()
      (list (output '((key . input)) (ended-line whole)))))

(define (versions-foot versions label-text)
  (apply foot '((key . foot))
    (append
      (if versions
          (list (%earlier '() "‹") (format " ~a of ~a " (car versions) (cdr versions)) (%later '() "›"))
          '())
      (if (and versions label-text) '("  ") '())
      (if label-text (list (label '() label-text)) '())
      '("\n"))))

(define (answer-field answer name) (cond [(assq name answer) => cdr] [else #f]))

(define-record-type (%offer %make-offer offer?)
  (sealed #t)
  (fields (immutable text offer-text) (immutable value offer-value) (immutable detail offer-detail) (immutable preview offer-preview)
          (immutable chosen? offer-chosen?)))

(define (offer text value detail preview chosen?)
  (unless (string? text)
    (assertion-violation 'chat/drawing:offer "not a string" text))
  (unless (and (or (not detail) (string? detail)) (or (not preview) (string? preview)))
    (assertion-violation 'chat/drawing:offer "neither a string nor #f" detail preview))
  (%make-offer text value detail preview (and chosen? #t)))

;; words are what the field for the user's own begins with, or #f for no
;; field.
(define-record-type (%asked %make-asked asked?)
  (sealed #t)
  (fields (immutable name asked-name) (immutable text asked-text) (immutable offers asked-offers) (immutable several? asked-several?)
          (immutable words asked-words) (immutable optional? asked-optional?)))

(define (asked name text offers several? words optional?)
  (unless (and (string? name) (string? text))
    (assertion-violation 'chat/drawing:asked "not a string" name text))
  (unless (and (list? offers) (for-all offer? offers))
    (assertion-violation 'chat/drawing:asked "not a list of offers" offers))
  (unless (or (not words) (string? words))
    (assertion-violation 'chat/drawing:asked "neither a string nor #f" words))
  (%make-asked name text offers (and several? #t) words (and optional? #t)))

(define (%option-datum o n several?)
  (option (list (cons 'key n) (cons 'value (offer-value o)) (cons 'several several?) (cons 'chosen (offer-chosen? o)))
    (if (fx< n 9) (format "~a (~a)" (offer-text o) (fx+ n 1)) (offer-text o))
    (if (offer-detail o) (detail '() (string-append "  " (offer-detail o))) "")
    "\n"))

(define (entry a)
  (let ([offers (asked-offers a)])
    (apply %entry (list (cons 'key (asked-name a)) (cons 'name (asked-name a)) (cons 'several (asked-several? a)) (cons 'optional (asked-optional? a)))
      (append
        (if (string=? (asked-text a) "") '() (list (message '((key . text)) (ended-line (asked-text a)))))
        (apply append
          (map (lambda (o n)
                 (cons (%option-datum o n (asked-several? a))
                       (if (offer-preview o) (list (message (list (cons 'key (list 'preview n)) '(code . #t)) (ended-line (offer-preview o)))) '())))
               offers (iota (length offers))))
        (if (or (null? offers) (not (asked-words a))) '() (list (message '((key . own)) "Or in words of your own:\n")))
        (if (asked-words a) (list (field '((key . field)) (ended-line (asked-words a)))) '())))))

;; What is folded unless asked for: a command may write one endless line.
(define (short-text? s)
  (unless (string? s)
    (assertion-violation 'chat/drawing:short-text? "not a string" s))
  (let ([n (string-length s)])
    (let loop ([i 0] [lines 1])
      (cond [(or (fx> n 3000) (fx> lines 12)) #f]
            [(fx= i n) #t]
            [else (loop (fx+ i 1) (if (char=? (string-ref s i) #\newline) (fx+ lines 1) lines))]))))

(define (seconds-text s)
  (unless (and (real? s) (<= 0 s))
    (assertion-violation 'chat/drawing:seconds-text "not a number of seconds" s))
  (cond
    [(< s 1/10) (string-append (number->string (exact (round (* s 1000)))) " ms")]
    [(< s 10) (string-append (number->string (/ (round (* (inexact s) 10)) 10)) " s")]
    [else (string-append (number->string (exact (round s))) " s")]))

(define (share-text share)
  (unless (and (real? share) (<= 0 share))
    (assertion-violation 'chat/drawing:share-text "not a share" share))
  (string-append (number->string (exact (round (* 100 share)))) "%"))

(define (cost-text dollars)
  (unless (and (real? dollars) (<= 0 dollars))
    (assertion-violation 'chat/drawing:cost-text "not an amount" dollars))
  (let* ([cents (exact (round (* 100 dollars)))] [whole (quotient cents 100)] [rest (remainder cents 100)])
    (string-append "$" (number->string whole) "." (if (< rest 10) "0" "") (number->string rest))))

(define (tokens-text n)
  (unless (and (real? n) (<= 0 n))
    (assertion-violation 'chat/drawing:tokens-text "not a number of tokens" n))
  (cond
    [(>= n 1000000) (format "~aM tokens" (quotient n 1000000))]
    [(>= n 1000) (format "~ak tokens" (quotient n 1000))]
    [else (format "~a tokens" n)]))

(tables:set! block-kinds thinking)
(tables:set! block-kinds tool-call)
(tables:set! block-kinds group)
(tables:set! block-kinds subagents)
(tables:set! rich-text:copied-kinds output)
(tables:set! web:stylesheets 'chat "chat.css")
