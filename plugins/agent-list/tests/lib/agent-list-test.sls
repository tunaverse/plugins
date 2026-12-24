#!tuna
(plugin agent-list-test)
(import (test-user) (agents) (agents-test) (ask) (sidebar) (agent-list) (ui) (layout) (layout-tabs) (views) (buffers))

(define shop (string-append agents-test:home "/shop/"))
(define api (string-append agents-test:home "/api/"))
(define retry (string-append agents-test:home "/retry/"))

(define (make-projects!)
  (for-each (lambda (folder) (system (string-append "git init -q " folder))) (list shop api))
  (system (string-append "cd " api " && git -c user.name=a -c user.email=a@b commit -q --allow-empty -m one && git worktree add -q ../retry"))
  (void))

(define %done '())

(define (note! what) (set! %done (cons what %done)))

(define (take-done!) (let ([all (reverse %done)]) (set! %done '()) all))

(define (buffer-of name) (or (buffers:find name) (buffers:make name (string-append name "\n"))))

(agents:define-source source
  (open (lambda (name)
          (note! (list 'open name))
          (let ([b (buffers:find name)])
            (and b (begin (layout:switch-to-buffer b) #t)))))
  (stop (lambda (name) (note! (list 'stop name))))
  (end (lambda (name) (note! (list 'end name)) (agents:gone! source name)))
  (answer (lambda (name id value) (note! (list 'answer name id value)))))

(define (agent name) (agents:agent source name))

(define (tell! name facts)
  (agents:tell! source name facts)
  (test-user:settle)
  (agent name))

(define-syntax idle
  (syntax-rules ()
    [(_ name folder clause ...) (told name folder (agents:activity idle) clause ...)]))

(define-syntax working
  (syntax-rules ()
    [(_ name folder clause ...) (told name folder (agents:activity working) clause ...)]))

(define-syntax told
  (syntax-rules ()
    [(_ name in does clause ...)
     (tell! name
       (agents:facts [title name] [program "Fake"] [folder in] [started agents-test:started] [buffer (buffer-of name)] [activity does]
         clause ...))]))

(define (asking . ids) (map (lambda (id) (agents:question id (string-append id "?") agents-test:yes-or-no)) ids))

(define-syntax asks
  (syntax-rules () [(_ name folder id ...) (working name folder [questions (asking id ...)])]))

(define (gone! name . turn)
  (apply agents:gone! source name turn)
  (test-user:settle))

(define (forget-all!)
  (for-each (lambda (a) (agents:mark-seen! a) (agents:gone! source (cadr (agents:id a)))) (agents:all))
  (agents-test:take-messages!)
  (take-done!)
  (test-user:settle))

;;; The list

(define desk (buffers:make "desk" "the desk\n"))

(define (tree) (agent-list:buffer))

(define (view) (layout:find-view (tree)))

(define (user) (layout:users-view))

(define (press! keys) (test-user:press! keys) (test-user:settle))

(define (list!)
  (press! "C-x w a"))

(define (desk!)
  (unless (eq? (layout:selected-view) (user)) (layout:select! (user)))
  (layout:switch-to-buffer desk)
  (test-user:settle))

(define (%label row)
  (let ([value (ui:tree-row-value row)] [key (ui:tree-row-key row)])
    (cond
      [(agents:agent? value) (if (eq? (car key) 'needs) (list 'needs (agents:title value)) (agents:title value))]
      [(eq? (car key) 'note) (cadr key)]
      [(eq? (car key) 'start) (cadr key)]
      [(eq? (car key) 'needs) 'needs]
      [(eq? (car key) 'project) (list (agents:project-name (cadr key)))]
      [else (list (cadr key))])))

(define (rows) (map %label (ui:tree-rows (tree))))

(define (at) (let ([row (ui:tree-row-at (view))]) (and row (%label row))))

(define (go! label)
  (let ([row (find (lambda (row) (equal? (%label row) label)) (ui:tree-rows (tree)))])
    (unless row
      (error 'agent-list-test:go! "no such row" label))
    (ui:reveal-tree-row! (view) (ui:tree-row-key row))
    (test-user:settle)))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (row-element label)
  (let loop ([rows (rows)] [elements (elements "ui-tree-row")])
    (if (equal? (car rows) label) (car elements) (loop (cdr rows) (cdr elements)))))

(define (part label class)
  (let ([found (test-user:elements (row-element label) class)])
    (and (pair? found) (car found))))

(define (text label class) (let ([e (part label class)]) (and e (test-user:element-text e))))

(define (buttons label) (map (lambda (e) (test-user:element-attribute e "title")) (test-user:elements (row-element label) "ui-action")))

(define (button element title)
  (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (test-user:elements element "ui-action")))

(define (click! element) (test-user:click-element! element) (test-user:settle))

(define (click-button! label title) (click! (button (row-element label) title)))

(define (badge) (buffers:with-buffer (tree) (layout-tabs:badge)))

(define (home-root) (let-values ([(root worktree) (agents:project-of agents-test:home)]) root))

(layout:switch-to-buffer desk)
(sidebar:add! "Agents" 'robot agent-list:buffer)
