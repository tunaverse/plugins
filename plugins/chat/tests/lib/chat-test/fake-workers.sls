#!tuna
(plugin (chat-test fake-workers))
(import (chat-test fake-talks) (agents) (chat) (chat conversation) (chat drawing) (chat questions) (chat source) (commands) (hooks) (modes) (tables) (saved))

(tables:define-table keymap "Keys in a chat with a worker.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Worker") (keymap keymap) (hook %mode-hook))

(saved:define-saved history '() list?)

(saved:define-saved drafts '() list?)

;; What each clause was asked, newest first.
(define %asked '())

(define (asked) %asked)

(define (forget!) (set! %asked '()))

(define (%note! . what) (set! %asked (cons what %asked)))

(define (%another t) (chat-test/fake-talks:start 'worker (chat-test/fake-talks:talk-directory t)))

;; A talk's settings are the module's, since the tests change one chat's.
(define %model '("small" . 1))

(define %mode "ask")

(define %together? #f)

(define (settings t)
  (list
    (chat/source:setting
      [id 'model] [label "Model"] [key "m"] [slash "/model"]
      [value %model] [now (car %model)]
      [choices (lambda ()
                 (list (chat/source:choice "vendor/small" '("small" . 1) "Quick") (chat/source:choice "vendor/large" '("large" . 2) "Slow")))]
      [set! (lambda (v) (set! %model v) (chat/conversation:changed! t))])
    (chat/source:setting
      [id 'mode] [label "Mode"] [key "M"]
      [value %mode] [now %mode]
      [choices (lambda () (list (chat/source:choice "ask" "ask" "Asks first") (chat/source:choice "allow" "allow")))]
      [set! (lambda (v) (set! %mode v) (chat/conversation:changed! t))])
    (chat/source:setting
      [id 'together] [label "Read together"] [key "u"] [steps? #t]
      [value %together?] [now (if %together? "on" "off")]
      [choices (lambda () (list (chat/source:choice "on" #t) (chat/source:choice "off" #f)))]
      [set! (lambda (v) (set! %together? v) (chat/conversation:changed! t))])))

(commands:define-command (wave [to "all"]) "Waves to TO." (%note! 'wave to))

(define %key "w")

(define (wave-on! key) (set! %key key))

(define (actions t)
  (list (chat/source:action [group "Worker"] [label "Wave"] [key %key] [slash "/wave"] [command wave] [stays? #t])))

(define (agent-commands t)
  (list (chat/source:slash-command "plan" "Plans first\nand waits" "Templates") (chat/source:slash-command "review" "Reviews" "Skills")
        (chat/source:slash-command "commit" #f "Templates")))

(define %saved '())

(define (save! . sessions) (set! %saved sessions))

(define (%resume! t folder value)
  (%note! 'resume (and t (chat-test/fake-talks:talk-session t)) folder value)
  (let ([new (chat-test/fake-talks:start 'worker folder)])
    (chat-test/fake-talks:talk-session-set! new value)
    new))

(define (%offers . texts) (map (lambda (text) (chat/drawing:offer text text #f #f #f)) texts))

(define (%draw-question t q)
  (if (list? (caddr q))
      (chat/drawing:question '()
        (chat/drawing:header '() (cadr q) "\n")
        (chat/drawing:entry (chat/drawing:asked "1" "Which colour?" (%offers "Red" "Blue") #f "" #f))
        (chat/drawing:entry (chat/drawing:asked "2" "Why?" '() #f "" #f))
        (chat/drawing:entry (chat/drawing:asked "3" "Which sizes?" (%offers "Small" "Large") #t "" #f))
        (chat/drawing:actions '() (chat/questions:answer-button '((value . entries)) "Answer") "\n"))
      (chat/drawing:question '()
        (chat/drawing:header '() (cadr q) "\n")
        (chat/drawing:answers '((answers ((label . "Red") (key . "1") (value . red)) ((label . "Blue") (key . "2") (value . blue)))))
        (chat/drawing:field '((key . field)) "\n"))))

(chat/source:define-source worker
  (session
    [title "Worker"]
    [mode mode]
    [conversation? (chat-test/fake-talks:of-kind 'worker)]
    [conversations (chat-test/fake-talks:live 'worker)]
    [start (lambda (folder) (chat-test/fake-talks:start 'worker folder))]
    [id chat-test/fake-talks:talk-session]
    [folder chat-test/fake-talks:talk-directory]
    [state (lambda (t) (if (chat-test/fake-talks:talk-working? t) (agents:activity working) (agents:activity idle)))]
    [close! chat-test/fake-talks:end!]
    [name chat-test/fake-talks:talk-name]
    [set-name! chat-test/fake-talks:name!]
    [clone! (lambda (t) (%note! 'clone) t)]
    [fork! (lambda (t item) (%note! 'fork (vector-ref item 0)) (values (%another t) (vector-ref item 2)))]
    [compact! (lambda (t instructions) (%note! 'compact instructions))])
  (transcript
    [items chat-test/fake-talks:talk-items]
    [item-key (lambda (item) (vector-ref item 0))]
    [draw (lambda (t item open?)
            (apply chat/drawing:user-message (list (cons 'key (vector-ref item 0)))
              (chat/drawing:markdown-blocks (vector-ref item 2) (chat/drawing:text-state live) 0)))]
    [text (lambda (item) (vector-ref item 2))])
  (prompt
    [history history]
    [drafts drafts]
    [send! (lambda (t text) (%note! 'send text))]
    [cancel! (lambda (t) '())]
    [commands agent-commands])
  (questions
    [waiting chat-test/fake-talks:talk-questions]
    [id car]
    [draw %draw-question]
    [answer! (lambda (t q value)
               (chat-test/fake-talks:talk-answered-set! t (cons value (chat-test/fake-talks:talk-answered t)))
               (chat-test/fake-talks:talk-questions-set! t (remq q (chat-test/fake-talks:talk-questions t)))
               (chat/conversation:changed! t))]
    [cancel! void])
  (settings [entries settings])
  (actions [entries actions])
  (saved-sessions
    [in-folder (lambda (t folder) %saved)]
    [resume! %resume!]))

(hooks:add! chat-test/fake-talks:changed chat/conversation:changed!)
