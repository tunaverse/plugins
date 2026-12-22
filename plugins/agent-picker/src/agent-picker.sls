#!tuna
(import (agents) (completion) (actions) (layout) (views) (commands) (keys) (faces) (hooks) (saved) (tables))

(saved:define-saved history '() (lambda (v) (and (list? v) (for-all string? v))))

(define (%place a)
  (let ([name (agents:project-name (agents:project a))] [worktree (agents:worktree a)])
    (if worktree (string-append name " " worktree) name)))

(define (%padded text width) (string-append text (make-string (fxmax 0 (fx- width (string-length text))) #\space)))

;; A longer title moves its row's columns, but is not cut, since the words
;; typed are looked for in all of it.
(define %widest-title 48)
(define %widest-place 40)

(define (%row-text agents)
  (let ([width (lambda (text-of widest) (fxmin widest (fold-left (lambda (w a) (fxmax w (string-length (text-of a)))) 0 agents)))])
    (let ([titles (width agents:title %widest-title)] [places (width %place %widest-place)])
      (lambda (a) (string-append (%padded (agents:title a) titles) "  " (%padded (%place a) places) "  " (agents:program a))))))

;; Before the row, where no window is too narrow for it.
(define (%age text a)
  (let ([age (agents:age-text a)])
    (cons faces:shadow (string-append (make-string (fxmax 0 (fx- 4 (string-length age))) #\space) age))))

(define (%status? a . names) (and (memq (agents:status a) names) #t))

;; An agent whose question was set aside still has its work to do.
(define (%groups agents)
  (define (in-order given) (filter (lambda (a) (memq a agents)) given))
  (let* ([needing (in-order (agents:that-need-you))] [finished (in-order (agents:that-finished))]
         [others (remp (lambda (a) (or (memq a needing) (memq a finished))) agents)])
    (let-values ([(working idle) (partition (lambda (a) (%status? a (agents:status-name working) (agents:status-name waiting))) others)])
      (list (list "Needs you" #\n needing) (list "Finished" #\f finished) (list "Working" #\w working) (list "Idle" #\i idle)))))

(define (%preview display-view)
  (if display-view
      (let ([shown #f])
        (define (end!) (when shown (views:end-preview! shown)))
        (values (lambda (a)
                  (let ([b (and a (agents:buffer a))])
                    (cond
                      [b
                       (set! shown (display-view b))
                       (views:preview-buffer! shown b)]
                      [else (end!)])))
                (lambda (chosen) (end!))))
      (values #f #f)))

(define (sources display-view)
  (unless (or (not display-view) (procedure? display-view))
    (assertion-violation 'agent-picker:sources "neither a procedure nor #f" display-view))
  (let* ([agents (agents:all)] [text-of (%row-text agents)])
    (map (lambda (group)
           (let-values ([(name key agents) (apply values group)] [(show end) (%preview display-view)])
             (completion:source
               (candidates (list->vector (map (lambda (a) (cons (text-of a) a)) agents)))
               (in-order)
               (title name)
               (narrow key name)
               (category completion:agent-category)
               (prefix %age)
               (preview show end))))
         (%groups agents))))

(define (%read-agent)
  (when (null? (agents:all))
    (error 'agent-picker:switch-to-agent "No agent is running"))
  (layout:call-with-display-view (lambda (display-view) (completion:read "Agent: " (sources display-view) history #f))))

(commands:define-command (switch-to-agent [a (%read-agent)])
  "Opens A, an agent read by any words of its title, project, worktree and program, with a preview of each: those that need you first, then the finished, the working and the idle."
  (agents:open a))

(define (%face a)
  (case (agents:status a)
    [(waiting notified) faces:warning]
    [(failed) faces:error]
    [(finished) faces:success]
    [else faces:shadow]))

(define (annotate session) (lambda (a details) (list (cons (%face a) (agents:description a)))))

(define (%acted-on) (actions:acted-on completion:agent-category))

(tables:set! completion:annotators completion:agent-category annotate)
(tables:set! completion:category-default-styles completion:agent-category (list completion:any-order))
(tables:set! completion:action-keymaps completion:agent-category (list agents:action-keymap))
(tables:set! actions:target-finding-categories completion:agent-category #t)
(hooks:add! agents:finders %acted-on -50)
(keys:bind! keys:global "C-x A" switch-to-agent)
