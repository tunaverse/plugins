#!tuna
(plugin (chat drawing))
(import (buffers) (document) (views) (markdown) (rich-text) (faces) (web) (haml) (options) (tables) (chat text))

(tables:define-table block-kinds "The kinds that fold, each a kind's constructor.")

(options:define-option thinking-shown? #f boolean? "Whether an agent's finished thinking stays unfolded.")

(tables:define-table prompt-keymap "Keys in a chat's prompt.")

(tables:define-table transcript-keymap "Keys in the conversation above a chat's prompt.")

(tables:define-table source-parts-keymap "Keys on what a source draws above and below a chat's prompt.")

(tables:define-table question-keymap "Keys in one of an agent's questions.")

(tables:define-table answers-keymap "Keys on a question's list of answers.")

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
  (haml (:div.chat-transcript (views:draw-children view node))))

(define (%draw-user-message node view)
  (haml (:div.chat-user-message (views:draw-children view node))))

(define (%draw-reply node view)
  (haml (:div.chat-reply ([data-stop (%symbol-text (attribute node 'stop))]) (views:draw-children view node))))

(define (%draw-thinking node view)
  (haml (:div.chat-thinking.chat-block ([data-open (attribute node 'open)]) (views:draw-children view node))))

(define (%draw-tool-call node view)
  (haml (:div.chat-tool-call.chat-block ([data-state (%symbol-text (attribute node 'state))] [data-open (attribute node 'open)])
          (views:draw-children view node))))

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

(define (%draw-name node view)
  (haml (:span.chat-name (views:draw-children view node))))

(define (%draw-detail node view)
  (haml (:span.chat-detail (views:draw-children view node))))

(define (%draw-output node view)
  (haml (:div.chat-output (views:draw-children view node))))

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
(buffers:define-kind place (consent %refuse-edits) (draw %draw-place))
(buffers:define-kind source-parts (content nodes) (consent %refuse-edits) (keymap source-parts-keymap) (draw %draw-source-parts))
(buffers:define-kind prompt (isolating) (keymap prompt-keymap) (draw %draw-prompt))

;; Finished text is converted once and kept while its string lives. A
;; weak table hands its procedures the broken-weak-pair object once a key
;; is collected, so they take any value.
(define %block-cache
  (make-weak-hashtable (lambda (s) (if (string? s) (string-hash s) 0))
                       (lambda (a b) (and (string? a) (string? b) (string=? a b)))))

(define %converting (make-hashtable string-hash string=?))

(define %waiting-texts '())

(define (%finished-blocks text now?)
  (or (hashtable-ref %block-cache text #f)
      (if now?
          (let ([blocks (markdown:blocks text)])
            (hashtable-set! %block-cache text blocks)
            blocks)
          (begin
            (unless (hashtable-contains? %converting text)
              (hashtable-set! %converting text #t)
              (set! %waiting-texts (cons text %waiting-texts)))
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
          (let ([results (map (lambda (text)
                                (guard (c [#t (list text (%plain-blocks text) c)])
                                  (list text (markdown:blocks text) #f)))
                              texts)])
            (spawn-task
              (lambda (restore)
                (for-each (lambda (r)
                            (hashtable-delete! %converting (car r))
                            (hashtable-set! %block-cache (car r) (cadr r))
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

(define (markdown-blocks text state key)
  (unless (string? text)
    (assertion-violation 'chat/drawing:markdown-blocks "not a string" text))
  (unless (enum-set-member? state %text-states-universe)
    (assertion-violation 'chat/drawing:markdown-blocks "not a text state" state))
  (%rekey (case state
            [(streaming) (markdown:unfinished-blocks text)]
            [(live) (%finished-blocks text #t)]
            [else (%finished-blocks text #f)])
          key))

(define %text-states-universe (enum-set-universe (%text-states streaming)))

(define (changed-lines old new)
  (unless (or (not old) (string? old))
    (assertion-violation 'chat/drawing:changed-lines "not a string or #f" old))
  (unless (string? new)
    (assertion-violation 'chat/drawing:changed-lines "not a string" new))
  (append (map (lambda (l) (removed '() (ended-line l))) (lines (or old "")))
          (map (lambda (l) (added '() (ended-line l))) (lines new))))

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
(tables:set! web:stylesheets 'chat "chat.css")
