#!tuna
(plugin (chat-test fake-agents))
(import (chat-test fake-talks) (agents) (chat) (chat conversation) (chat drawing) (chat pictures) (chat questions) (chat source) (buffers) (document) (views) (modes) (hooks) (tables) (saved) (haml))

(saved:define-saved echo-history '() list?)

(saved:define-saved echo-drafts '() list?)

(saved:define-saved parrot-history '() list?)

(saved:define-saved parrot-drafts '() list?)

(tables:define-table keymap "Keys in a fake agent's chat.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Fake") (keymap keymap) (hook %mode-hook))

(define-condition-type &busy &error %make-busy busy?)

(define (%draw-item t item open?)
  (let ([key (vector-ref item 0)] [text (vector-ref item 2)])
    (case (vector-ref item 1)
      [(reply) (apply chat/drawing:reply (list (cons 'key key)) (chat/drawing:markdown-blocks text (chat/drawing:text-state live) 0))]
      [(history) (apply chat/drawing:reply (list (cons 'key key)) (chat/drawing:markdown-blocks text (chat/drawing:text-state history) 0))]
      [(tool) (%draw-tool key 0 text open?)]
      [(parts) (%draw-parts key text open?)]
      [(notice) (chat/drawing:notice (list (cons 'key key) '(level . error)) text "\n")]
      [(thinking)
       (chat/drawing:reply (list (cons 'key key))
         (chat/drawing:thought 0 text (chat/drawing:text-state live) (open? 0 (chat/drawing:thinking-shown?)) #f))]
      [(pictures) (chat/drawing:reply (list (cons 'key key)) (chat/pictures:figures t 'pictures text))]
      [else (apply chat/drawing:user-message (list (cons 'key key)) (chat/drawing:message-blocks text (chat/drawing:text-state live) 0))])))

(define (%field spec name default) (cond [(assq name spec) => cdr] [else default]))

;; SPEC is an alist of what a test wants the call to say of itself.
(define (%draw-tool key part spec open?)
  (let ([unfolded? (open? part #f)] [name (%field spec 'name "bash")] [subject (%field spec 'subject "")] [output (%field spec 'output "")])
    (apply chat/drawing:tool-call
      (list (cons 'key key) (cons 'state (%field spec 'state 'done)) (cons 'open unfolded?)
            (cons 'call-kind (%field spec 'call-kind (chat/drawing:call-kind command))) (cons 'targets (%field spec 'targets '()))
            (cons 'pictures (%field spec 'pictures #f)))
      (chat/drawing:call-header name subject (%field spec 'details '()))
      (if unfolded?
          (append (chat/drawing:call-input (chat/drawing:subject-text subject) (%field spec 'input (chat/drawing:subject-text subject)))
                  (if (string=? output "") '() (list (chat/drawing:output '((key . output)) (string-append output "\n")))))
          '()))))

;; A reply of several parts, as an agent that sends each step as one
;; item: each part a string, a (thinking . text) or a (tool . spec).
(define (%draw-parts key parts open?)
  (apply chat/drawing:reply (list (cons 'key key))
    (let loop ([parts parts] [j 0])
      (cond
        [(null? parts) '()]
        [else
         (cons
           (cond
             [(string? (car parts)) (car (chat/drawing:markdown-blocks (car parts) (chat/drawing:text-state live) j))]
             [(eq? (caar parts) 'thinking)
              (chat/drawing:thought j (cdar parts) (chat/drawing:text-state live) (open? j (chat/drawing:thinking-shown?)) #f)]
             [else (%draw-tool j j (cdar parts) open?)])
           (loop (cdr parts) (fx+ j 1)))]))))

(define (%draw-question t q)
  (let ([answers (caddr q)])
    (apply chat/drawing:question '()
      (chat/drawing:header '() (cadr q) "\n")
      (cond
        [(eq? answers 'field) (list (chat/drawing:field '((key . field)) "\n") (chat/drawing:actions '() (chat/questions:answer-button '((value . field)) "Answer") "\n"))]
        [(eq? answers 'lines)
         (list (chat/drawing:field '((key . field) (lines . #t)) "\n") (chat/drawing:actions '() (chat/questions:answer-button '((value . field)) "Answer") "\n"))]
        [(eq? answers 'buttons)
         (list (chat/drawing:actions '() (chat/questions:answer-button '((value . #t)) "Yes") " " (chat/questions:answer-button '((value . #f)) "No") "\n"))]
        [else (list (chat/drawing:answers (list (cons 'answers answers))) (chat/drawing:actions '() (chat/questions:cancel-button '() "Cancel") "\n"))]))))

(define takes-pictures (make-parameter #t))

(define holds (make-parameter (quote ())))

(define (%sender how)
  (lambda (t content)
    (cond
      [(equal? content "busy") (raise (condition (%make-busy) (make-message-condition "it is busy")))]
      [(equal? (chat/source:content-text content) "refuse") (chat/source:refuse "Echo refuses that")]
      [else (chat-test/fake-talks:talk-sent-set! t (cons (cons how content) (chat-test/fake-talks:talk-sent t)))])))

(define (%fork t item)
  (chat-test/fake-talks:talk-sent-set! t (cons (cons 'fork (vector-ref item 0)) (chat-test/fake-talks:talk-sent t)))
  (values t (vector-ref item 2)))

(define (%answer t q value)
  (chat-test/fake-talks:talk-answered-set! t (cons (cons (car q) value) (chat-test/fake-talks:talk-answered t)))
  (%drop-question t q))

(define (%drop-question t q)
  (chat-test/fake-talks:talk-questions-set! t (remq q (chat-test/fake-talks:talk-questions t)))
  (chat/conversation:changed! t))

(define (%state t)
  (cond
    [(chat-test/fake-talks:talk-exited? t) (agents:activity stopped)]
    [(chat-test/fake-talks:talk-working? t) (agents:activity working)]
    [else (agents:activity idle)]))

;; A test gives a procedure for a clause that raises.
(define (%doing t) (let ([doing (chat-test/fake-talks:talk-doing t)]) (if (procedure? doing) (doing) doing)))

(define (%subagents t question-for)
  (let ([subagents (chat-test/fake-talks:talk-subagents t)])
    (if (procedure? subagents) (subagents question-for) subagents)))

;; A test gives a procedure of a subagent's keys for the clause.
(define (%subagent-view t keys)
  (let ([views (chat-test/fake-talks:talk-views t)]) (and views (views keys))))

(define (%take-queue t)
  (let ([q (chat-test/fake-talks:talk-queue t)])
    (chat-test/fake-talks:queue! t '() '())
    (append (car q) (cdr q))))

(define (%queue t)
  (let ([q (chat-test/fake-talks:talk-queue t)])
    (append (map (lambda (text) (chat/source:queued (chat/source:delivery next-step) text)) (car q))
            (map (lambda (text) (chat/source:queued (chat/source:delivery turn-end) text)) (cdr q)))))

(define (%refuse-edits node edit) #f)

(define (%draw-panel node view)
  (haml (:div.fake-panel.chat-block ([data-open (document:node-attribute node 'open #f)]) (views:draw-children view node))))

(buffers:define-kind %panel (content nodes) (consent %refuse-edits) (draw %draw-panel))

;; A test puts this procedure among a talk's parts to draw a block there,
;; since only the source's draw learns whether the block is open.
(define (panel open?)
  (let ([open (open? 'panel #f)])
    (apply %panel (list (cons 'key 'panel) (cons 'open open))
      (chat/drawing:header '() "Panel\n")
      (if open (list (chat/drawing:message '() "Inside\n")) '()))))

(define (%parts parts)
  (lambda (t open?) (map (lambda (d) (if (procedure? d) (d open?) d)) (parts t))))

(define (settle! t choice)
  (chat-test/fake-talks:talk-answered-set! t (cons (cons 'trouble choice) (chat-test/fake-talks:talk-answered t)))
  (chat-test/fake-talks:talk-restarts-set! t (+ 1 (chat-test/fake-talks:talk-restarts t)))
  (chat-test/fake-talks:exited! t #f))

(define (%trouble t)
  (let ([exited? (chat-test/fake-talks:talk-exited? t)])
    (cond
      [(chat/source:trouble? exited?) exited?]
      [exited? (chat/source:trouble #f "Restart Echo" (lambda () (settle! t 'restart)))]
      [else #f])))

(chat/source:define-source echo
  (session
    [title "Echo"]
    [mode mode]
    [conversation? (chat-test/fake-talks:of-kind 'echo)]
    [conversations (chat-test/fake-talks:live 'echo)]
    [start (lambda (folder) (chat-test/fake-talks:start 'echo folder))]
    [id chat-test/fake-talks:talk-session]
    [folder chat-test/fake-talks:talk-directory]
    [state %state]
    [close! chat-test/fake-talks:end!]
    [name chat-test/fake-talks:talk-name]
    [fork-here! %fork])
  (transcript
    [items chat-test/fake-talks:talk-items]
    [item-key (lambda (item) (vector-ref item 0))]
    [draw %draw-item]
    [text (lambda (item) (vector-ref item 2))])
  (prompt
    [history echo-history]
    [drafts echo-drafts]
    [send! (%sender 'send)]
    [send-now! (%sender 'send-now)]
    [follow-up! (%sender 'follow-up)]
    [cancel! %take-queue]
    [take-queue! %take-queue]
    [queue %queue]
    [refused? busy?]
    [takes-pictures (lambda (t pictures) (takes-pictures))]
    [holds (lambda () (holds))]
    [commands (lambda (t) (list (chat/source:slash-command "echo" "Says it again") (chat/source:slash-command "plain" #f)))])
  (questions
    [waiting chat-test/fake-talks:talk-questions]
    [id car]
    [draw %draw-question]
    [answer! %answer]
    [cancel! %drop-question])
  (status
    [above (%parts chat-test/fake-talks:talk-above)]
    [below (%parts chat-test/fake-talks:talk-below)]
    [trouble %trouble]
    [doing %doing]
    [last-turn chat-test/fake-talks:talk-turn]
    [subagents %subagents]
    [subagent %subagent-view]))

(chat/source:define-source parrot
  (session
    [title "Parrot"]
    [mode mode]
    [conversation? (chat-test/fake-talks:of-kind 'parrot)]
    [conversations (chat-test/fake-talks:live 'parrot)]
    [start (lambda (folder) (chat-test/fake-talks:start 'parrot folder))]
    [id chat-test/fake-talks:talk-session]
    [folder chat-test/fake-talks:talk-directory]
    [state %state]
    [close! chat-test/fake-talks:end!])
  (transcript
    [items chat-test/fake-talks:talk-items]
    [item-key (lambda (item) (vector-ref item 0))]
    [draw %draw-item])
  (prompt
    [history parrot-history]
    [drafts parrot-drafts]
    [send! (%sender 'send)]
    [cancel! (lambda (t) '())]
    [queue %queue])
  (questions
    [waiting chat-test/fake-talks:talk-questions]
    [id car]
    [draw %draw-question]
    [answer! %answer]
    [cancel! %drop-question])
  (status
    [fields (lambda (t) (list "Parrot" #f (chat/conversation:idle-text t)))]))

(hooks:add! chat-test/fake-talks:changed chat/conversation:changed!)

(tables:set! chat/drawing:block-kinds %panel)
