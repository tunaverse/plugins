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
      [(notice) (chat/drawing:notice (list (cons 'key key) '(level . error)) text "\n")]
      [(thinking)
       (let ([unfolded? (open? 0 (chat/drawing:thinking-shown?))])
         (chat/drawing:reply (list (cons 'key key))
           (apply chat/drawing:thinking (list (cons 'key 0) (cons 'open unfolded?))
             (chat/drawing:header '() "Thinking\n")
             (if unfolded? (chat/drawing:markdown-blocks text (chat/drawing:text-state live) 0) '()))))]
      [(pictures) (chat/drawing:reply (list (cons 'key key)) (chat/pictures:figures t 'pictures text))]
      [else (apply chat/drawing:user-message (list (cons 'key key)) (chat/drawing:markdown-blocks text (chat/drawing:text-state live) 0))])))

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
    [subagents %subagents]))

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
