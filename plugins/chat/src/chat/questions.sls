#!tuna
(plugin (chat questions))
(import (buffers) (document) (views) (editing) (ui) (keys) (commands) (chat source) (chat drawing) (chat conversation) (chat text))

(define (%nodes-of-kind node kind)
  (apply append
    (map (lambda (n)
           (cond [(eq? (document:node-kind n) kind) (list n)] [(document:atom? n) '()] [else (%nodes-of-kind n kind)]))
         (chat/conversation:children node))))

(define (%entries-of node) (filter (lambda (n) (eq? (document:node-kind n) 'chat/drawing:%entry)) (chat/conversation:children node)))

(define (%options-in entry) (filter (lambda (n) (eq? (document:node-kind n) 'chat/drawing:option)) (chat/conversation:children entry)))

(define (%field-end field) (fx- (document:node-end field) 2))

(define (%field-place node) (let ([field (chat/conversation:child-of node '(chat/drawing:field))]) (if field (list (%field-end field)) '())))

(define (%entry-places entry)
  (let ([options (%options-in entry)])
    (append (if (pair? options) (list (fx+ (document:node-start (car options)) 1)) '()) (%field-place entry))))

(define (%answer-places node)
  (let* ([answers (chat/conversation:child-of node '(chat/drawing:answers))] [entries (%entries-of node)]
         [places (append (if answers (list (fx+ (document:node-start (or (chat/conversation:child-of answers '(ui:list)) answers)) 1)) '())
                         (%field-place node)
                         (apply append (map %entry-places entries)))]
         [buttons (%nodes-of-kind node 'chat/questions:answer-button)])
    (if (and (pair? buttons) (or (null? places) (pair? entries)))
        (append places (list (document:node-start (car buttons))))
        places)))

(define (first-answer-place node)
  (let ([places (%answer-places node)])
    (if (pair? places) (car places) (fx+ (document:node-start node) 1))))

(define (%next-place node position)
  (let ([places (%answer-places node)])
    (or (find (lambda (p) (fx> p position)) places)
        (and (pair? places) (car places)))))

(commands:define-command (go-to-answer)
  "Moves point to the next place where the question at point is answered, after the last the first: its answers, each field, each entry's choices, or its first button."
  (let*-values ([(entry c b v position node q) (%question-at 'chat/questions:go-to-answer)] [(place) (%next-place node position)])
    (unless place
      (error 'chat/questions:go-to-answer "this question has no answers"))
    (views:set-point! v place)))

(commands:define-command (indent-or-go-to-answer)
  "In the field of a question that is answered in several places, moves point to the next of them; else indents."
  (let-values ([(entry c b v position node q) (%question-at 'chat/questions:indent-or-go-to-answer)])
    (if (fx> (length (%answer-places node)) 1)
        (go-to-answer)
        (commands:run editing:indent-for-tab-command))))

(define (%question-at who)
  (let*-values ([(c) (chat/conversation:current-conversation who)] [(entry) (chat/source:entry-of c)]
                [(v position) (chat/conversation:place)] [(b) (views:buffer v)])
    (let* ([node (chat/conversation:enclosing-of b position '(chat/drawing:question))] [q (and node (chat/conversation:question-of entry c node))])
      (unless q (error who "no question is at point"))
      (values entry c b v position node q))))

(define (%field-text b field)
  (document:text (buffers:document b) (fx+ (document:node-start field) 1) (fx- (document:node-end field) 2)))

(define (%refuse-off-answers who node)
  (error who (if (and (chat/conversation:child-of node '(chat/drawing:field)) (not (chat/conversation:child-of node '(chat/drawing:answers))))
                 "TAB goes to the field" "TAB goes to the answers")))

(define (%question-node b position) (chat/conversation:enclosing-of b position '(chat/drawing:question)))

(define (%chosen-in entry)
  (map (lambda (o) (chat/drawing:attribute o 'value)) (filter (lambda (o) (chat/drawing:attribute o 'chosen)) (%options-in entry))))

;; An entry's name, the values chosen in it and the words beside them.
(define (%entry-answer b entry)
  (let ([field (chat/conversation:child-of entry '(chat/drawing:field))])
    (list (chat/drawing:attribute entry 'name) (%chosen-in entry) (if field (trimmed (%field-text b field)) ""))))

(define (%answered? answer) (or (pair? (cadr answer)) (not (string=? (caddr answer) ""))))

(define (%unanswered b node)
  (find (lambda (e) (not (%answered? (%entry-answer b e)))) (%entries-of node)))

(define (%go-to-unanswered! b v position)
  (let* ([node (%question-node b position)] [left (%unanswered b node)])
    (views:set-point! v
      (if left
          (car (%entry-places left))
          (document:node-start (car (%nodes-of-kind node 'chat/questions:answer-button)))))))

(define (%set-chosen! b option chosen?)
  (let ([at (document:node-start option)])
    (buffers:splice! b at (fx+ at 1)
      (document:slice
        (document:from-datum
          (chat/drawing:option (list (cons 'key (chat/drawing:attribute option 'key)) (cons 'value (chat/drawing:attribute option 'value))
                         (cons 'several (chat/drawing:attribute option 'several)) (cons 'chosen chosen?))))
        0 1))))

(define (%choose! b v position option)
  (buffers:with-silent-edits b
    (if (chat/drawing:attribute option 'several)
        (%set-chosen! b option (not (chat/drawing:attribute option 'chosen)))
        (let* ([entry (chat/conversation:enclosing-of b position '(chat/drawing:%entry))]
               [leaves-out? (and (chat/drawing:attribute entry 'optional) (chat/drawing:attribute option 'chosen))])
          (for-each (lambda (o) (%set-chosen! b o (and (not leaves-out?) (equal? (chat/drawing:attribute o 'key) (chat/drawing:attribute option 'key)))))
                    (%options-in entry)))))
  (unless (chat/drawing:attribute option 'several)
    (%go-to-unanswered! b v position)))

;; None of several is an answer too.
(define (%entries-answer b v node)
  (let ([missing (find (lambda (e) (not (or (chat/drawing:attribute e 'optional) (chat/drawing:attribute e 'several) (%answered? (%entry-answer b e))))) (%entries-of node))])
    (when missing
      (views:set-point! v (car (%entry-places missing)))
      (error 'chat/questions:answer "this has no answer yet"))
    (map (lambda (e) (%entry-answer b e)) (%entries-of node))))

;; A question of one thing has its field beside its answers and not in an
;; entry; its button says whose the words are.
(define (%words-value b node field)
  (let* ([buttons (%nodes-of-kind node 'chat/questions:answer-button)] [value (and (pair? buttons) (chat/drawing:attribute (car buttons) 'value))]
         [words (%field-text b field)])
    (if (and (pair? value) (eq? (car value) 'words-of)) (list (list (cadr value) '() (trimmed words))) words)))

(define (%gathers? value) (or (memq value '(field entries)) (and (pair? value) (eq? (car value) 'words-of))))

(define (%answer-at-point b v position node)
  (let ([field (chat/conversation:child-of node '(chat/drawing:field))]
        [button (chat/conversation:enclosing-of b position '(chat/questions:answer-button))]
        [answers (chat/conversation:enclosing-of b position '(chat/drawing:answers))])
    (cond
      [(and button (not (%gathers? (chat/drawing:attribute button 'value)))) (chat/drawing:attribute button 'value)]
      [(and field (or button (chat/conversation:enclosing-of b position '(chat/drawing:field)))) (%words-value b node field)]
      [button '()]
      [answers
       (let* ([rows (chat/conversation:child-of answers '(ui:list))] [row (and rows (ui:selected-row rows v))])
         (unless row (error 'chat/questions:answer "no answer is at point"))
         (chat/drawing:answer-field (list-ref (chat/drawing:attribute answers 'answers) row) 'value))]
      [else (%refuse-off-answers 'chat/questions:answer node)])))

(commands:define-command (answer)
  "Answers the question at point: with its field's text, the answer at point, or the button pushed. Where a question has several entries, chooses the choice at point or goes on to the next entry, and its button answers them all."
  (let-values ([(entry c b v position node q) (%question-at 'chat/questions:answer)])
    (define (give value) (chat/conversation:settling-question entry c b (lambda () ((chat/source:questions-answer! (cdr entry)) c q value))))
    (cond
      [(null? (%entries-of node)) (give (%answer-at-point b v position node))]
      [(chat/conversation:enclosing-of b position '(chat/questions:answer-button))
       => (lambda (button)
            (let ([value (chat/drawing:attribute button 'value)]) (give (if (%gathers? value) (%entries-answer b v node) value))))]
      [(chat/conversation:enclosing-of b position '(chat/drawing:option)) => (lambda (option) (%choose! b v position option))]
      [(chat/conversation:enclosing-of b position '(chat/drawing:field)) (%go-to-unanswered! b v position)]
      [else (%refuse-off-answers 'chat/questions:answer node)])))

(commands:define-command (answer-by-key)
  "On a question's answers, answers it with the one whose key is the key typed; elsewhere in the question, says how to reach them."
  (let-values ([(entry c b v position node q) (%question-at 'chat/questions:answer-by-key)])
    (unless (chat/conversation:enclosing-of b position '(chat/drawing:answers chat/drawing:actions chat/drawing:option))
      (%refuse-off-answers 'chat/questions:answer-by-key node))
    (let* ([char (keys:typed-char)] [key (if char (string char) "")]
           [answers (chat/conversation:child-of node '(chat/drawing:answers))]
           [chosen (and answers (find (lambda (a) (equal? (chat/drawing:answer-field a 'key) key)) (chat/drawing:attribute answers 'answers)))]
           [option (%option-by-key b position char)])
      (cond
        [option (%choose! b v position option)]
        [chosen (chat/conversation:settling-question entry c b (lambda () ((chat/source:questions-answer! (cdr entry)) c q (chat/drawing:answer-field chosen 'value))))]
        [else (error 'chat/questions:answer-by-key (string-append "no answer on " (if (eqv? char #\space) "SPC" key)))]))))

(define (%option-by-key b position char)
  (let ([here (chat/conversation:enclosing-of b position '(chat/drawing:option))])
    (cond
      [(not (and here char)) #f]
      [(char=? char #\space) here]
      [(char<=? #\1 char #\9)
       (let ([options (%options-in (chat/conversation:enclosing-of b position '(chat/drawing:%entry)))] [n (fx- (char->integer char) (char->integer #\1))])
         (and (fx< n (length options)) (list-ref options n)))]
      [else #f])))

(commands:define-command (cancel-question)
  "Cancels the question at point."
  (let-values ([(entry c b v position node q) (%question-at 'chat/questions:cancel-question)])
    (chat/conversation:settling-question entry c b (lambda () ((chat/source:questions-cancel! (cdr entry)) c q)))))

(ui:define-button answer-button answer)

(ui:define-button cancel-button cancel-question)

(define (%answer-row a o n)
  (list (cons 'label (if (chat/drawing:offer-detail o) (string-append (chat/drawing:offer-text o) "  " (chat/drawing:offer-detail o)) (chat/drawing:offer-text o)))
        (cons 'key (and (fx< n 9) (number->string (fx+ n 1))))
        (cons 'value (list (list (chat/drawing:asked-name a) (list (chat/drawing:offer-value o)) "")))))

;; A question that asks THINGS at once, under HEADING, with BUTTONS beside
;; the one that answers. Its answer is a list of each thing's name, the
;; values chosen and the words given. A single thing with one choice is
;; answered by the choice itself.
(define (asking heading things . buttons)
  (define (question . parts) (apply chat/drawing:question '() (append heading parts)))
  (define (actions value) (apply chat/drawing:actions '() (append (list (answer-button (list (cons 'value value)) "Answer")) (apply append (map (lambda (b) (list " " b)) buttons)) '("\n"))))
  (let ([only (and (pair? things) (null? (cdr things)) (car things))])
    (cond
      [(and only (not (chat/drawing:asked-several? only)) (not (exists chat/drawing:offer-preview (chat/drawing:asked-offers only)))
            (not (exists chat/drawing:offer-chosen? (chat/drawing:asked-offers only))))
       (let ([offers (chat/drawing:asked-offers only)] [words (chat/drawing:asked-words only)])
         (apply question
           (append
             (if (string=? (chat/drawing:asked-text only) "") '() (list (chat/drawing:message '() (ended-line (chat/drawing:asked-text only)))))
             (if (null? offers)
                 '()
                 (list (chat/drawing:answers
                         (list '(key . answers) (cons 'answers (map (lambda (o n) (%answer-row only o n)) offers (iota (length offers))))))))
             (if (and words (pair? offers)) (list (chat/drawing:message '((key . own)) "Or in words of your own:\n")) '())
             (if words (list (chat/drawing:field (list '(key . field) (cons 'lines (null? offers))) (ended-line words))) '())
             (if words
                 (list (actions (list 'words-of (chat/drawing:asked-name only))))
                 (if (null? buttons) '() (list (apply chat/drawing:actions '() (append (cdr (apply append (map (lambda (b) (list " " b)) buttons))) '("\n")))))))))]
      [else (apply question (append (map chat/drawing:entry things) (list (actions 'entries))))])))
