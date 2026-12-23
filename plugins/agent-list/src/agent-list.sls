#!tuna
(import (agents) (agents looking) (agents acting) (ui) (icons) (layout) (layout-split) (layout-tabs) (transient) (completion) (files) (views)
        (buffers) (document) (modes) (commands) (keys) (timers) (saved) (web) (haml) (hooks) (options) (tables))

(define %self (current-owner))

(tables:define-table keymap "Keys in agent lists, on every row.")

(tables:define-table agent-keymap "Clicks on an agent's row, looked up before the row's own keys, agents:action-keymap.")

(tables:define-table attention-keymap "Clicks on agent-list:attention.")

(tables:define-table %mark-keymap)

(tables:define-table %elsewhere-keymap)

(tables:define-table %start-keymap)

(hooks:define-hook mode-hook "Called in each agent list as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Agents")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(define (%failure? c) (not (or (cancelled? c) (warning-only? c))))

;;; Scopes

(define-record-type (%scope-record %make-scope scope?)
  (sealed #t)
  (fields title includes? (mutable failed?)))

(define (scope title includes?)
  (unless (or (string? title) (procedure? title))
    (assertion-violation 'agent-list:scope "neither a string nor a procedure" title))
  (unless (procedure? includes?)
    (assertion-violation 'agent-list:scope "not a procedure" includes?))
  (%make-scope title includes? #f))

(define every-agent (scope "every project" (lambda (agent view) #t)))

;; For each folder its project's root, #f until it is found, and the turn
;; it was last looked for in.
(define %projects (make-hashtable string-hash string=?))
(define %turn 0)
(define %last-project #f)

(define (%window-folder view) (files:directory (views:buffer view)))

;; Rows are made at a batch's end, which cannot wait for a disk, so a
;; folder goes by what was found before. Until a new one's project is
;; known the last shown stays, or each move within a project would empty
;; the list for a moment.
(define (%project-of view)
  (let* ([folder (%window-folder view)] [known (hashtable-ref %projects folder #f)] [root (and known (car known))])
    (unless (and known (fx= (cdr known) %turn))
      (hashtable-set! %projects folder (cons root %turn))
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%find-project! folder))))))
    (when root (set! %last-project root))
    (or root %last-project folder)))

(define (%find-project! folder)
  (let* ([found (guard (c [(%failure? c) (report c) #f]) (%project-root folder))]
         [known (hashtable-ref %projects folder #f)] [root (or found (car known) folder)])
    (hashtable-set! %projects folder (cons root (cdr known)))
    (unless (equal? root (car known)) (%make-stale!))))

(define (%project-root folder) (let-values ([(root worktree) (agents:project-of folder)]) root))

(define this-project
  (scope (lambda (view) (agents:project-name (%project-of view)))
         (lambda (agent view) (string=? (agents:project agent) (%project-of view)))))

(options:define-option scopes (list every-agent this-project)
  (lambda (v) (and (pair? v) (list? v) (for-all scope? v)))
  "Which agents a list may show, each an agent-list:scope. A list starts with the first, and agent-list:next-scope goes through them."
  (lambda (v) (%make-stale!)))

(define-enumeration grouping (project status) %groupings)

(options:define-option group-by (grouping project) (lambda (v) (and (memq v (enum-set->list (enum-set-universe (%groupings)))) #t))
  "What a list groups agents by, given with agent-list:grouping: project, where a row keeps its place, or status."
  (lambda (v) (%make-stale!)))

(options:define-option compact? #f boolean?
  "Whether an agent's row is one line, without what the agent does; those that need you keep theirs.")

(options:define-option follow? #t boolean?
  "Whether point in a list that is not selected goes to the agent whose window you turn to.")

;;; Lists

(saved:define-saved %chosen '()
  (lambda (v) (and (list? v) (for-all (lambda (p) (and (pair? p) (string? (car p)) (fixnum? (cdr p)) (fx>= (cdr p) 0))) v))))

(define-record-type (%list %make-list %list?)
  (sealed #t)
  (fields name tree (mutable stale?) (mutable rows) (mutable turned-to) (mutable scope-title))
  (protocol (lambda (new) (lambda (name tree) (new name tree #t #f #f "")))))

(define %lists '())

(define (%list-of b) (find (lambda (l) (eq? (%list-tree l) b)) %lists))

(define (%in-list l option) (buffers:with-buffer (%list-tree l) (option)))

(define (%make-stale!) (for-each (lambda (l) (%list-stale?-set! l #t)) %lists))

(define buffer
  (case-lambda
    [() (buffer "Agents")]
    [(name)
     (unless (string? name)
       (assertion-violation 'agent-list:buffer "not a string" name))
     (cond
       [(find (lambda (l) (string=? (%list-name l) name)) %lists) => %list-tree]
       [else (call-as-owner %self (lambda () (%make! name)))])]))

(define (%make! name)
  (let* ([tree (ui:make-tree (if (string=? name "Agents") " *Agents*" (string-append " *Agents: " name "*")) %given-rows %draw-row %key-above)]
         [l (%make-list name tree)])
    (set! %lists (append %lists (list l)))
    (modes:set-major-mode mode tree)
    (buffers:with-buffer tree
      (options:set-local! layout:view-title name layout-tabs:icon 'robot buffers:revert-function refresh
                          layout-split:heading? #t layout-split:header-title %heading layout-split:header-actions %header-actions)
      (hooks:add-local! agents:finders %agent-here -20)
      (hooks:add-local! completion:target-finders %row-target -20))
    (%show-badge! l)
    tree))

(define (%forget-killed b) (set! %lists (remp (lambda (l) (eq? (%list-tree l) b)) %lists)))

(define (%place-of-scope l)
  (let ([chosen (assoc (%list-name l) (%chosen))])
    (if (and chosen (fx< (cdr chosen) (length (%in-list l scopes)))) (cdr chosen) 0)))

(define (%scope-of l) (list-ref (%in-list l scopes) (%place-of-scope l)))

;;; Which agents a list shows

(define (%users-view)
  (let ([view (layout:users-view (lambda (view) (not (%list-of (views:buffer view)))))])
    ;; A picker or the list shows one agent after another there, to none
    ;; of which the user has turned.
    (and view (not (views:previewing? view)) view)))

(define (%views-of l) (filter (lambda (view) (eq? (views:buffer view) (%list-tree l))) (layout:views)))

;; A list may be in the only window, and then stands for the user's.
(define (%window l)
  (let ([turned-to (%list-turned-to l)])
    (if (and turned-to (layout:view-node (car turned-to)) (views:buffer (car turned-to))) (car turned-to) (car (%views-of l)))))

(define (%ask-scope s default thunk)
  (guard (c [(%failure? c)
             (unless (%scope-record-failed? s)
               (%scope-record-failed?-set! s #t)
               (call-as-owner %self (lambda () (report c))))
             default])
    (thunk)))

(define (%included? s agent view)
  (or (eq? s every-agent)
      (%ask-scope s #t (lambda () (views:with-view view ((%scope-record-includes? s) agent view))))))

(define (%title-of-scope s view)
  (let ([title (%scope-record-title s)])
    (if (procedure? title)
        (%ask-scope s ""
          (lambda ()
            (let ([text (views:with-view view (title view))])
              (unless (string? text)
                (assertion-violation 'agent-list:scope "the title's procedure returned what is not a string" text))
              text)))
        title)))

;;; Rows

;; Compared with equal? before the tree is given its rows, which costs
;; more than finding that they are the same.
(define-record-type %row
  (sealed #t)
  (fields shape key label value rows))

(define-record-type %group (sealed #t) (fields sort agents))

(define-record-type %offer (sealed #t) (fields folder name))

(define (%compare-by-fields! type . fields)
  (record-type-equal-procedure type (lambda (a b same?) (for-all (lambda (field) (same? (field a) (field b))) fields))))

(define (%leaf key label value) (make-%row 'leaf key label value '()))

(define (%group-row sort key label agents rows) (make-%row 'open key label (make-%group sort agents) rows))

(define (%note sort label) (%leaf (list 'note sort) label sort))

(define (%agent-row a)
  (let ([rows (map %agent-row (agents:children a))])
    (make-%row (if (null? rows) 'leaf 'closed) (agents:id a) (agents:title a) a rows)))

(define (%needing-row a) (%leaf (cons 'needs (agents:id a)) (agents:title a) a))

(define (%row-agent row) (let ([v (and row (ui:tree-row-value row))]) (and (agents:agent? v) v)))

(define (%status? a . names) (and (memq (agents:status a) names) #t))

(define (%needs-group rows) (%group-row 'needs '(needs) "Needs you" (agents:that-need-you) rows))

(define (%project-row root agents)
  (%group-row 'project (list 'project root) (agents:project-name root) agents (map %agent-row agents)))

(define (%by-project agents)
  (let loop ([agents agents] [roots '()])
    (if (null? agents)
        (list-sort (lambda (p q) (string-ci<? (car p) (car q))) (reverse roots))
        (let ([root (agents:project (car agents))])
          (let-values ([(here others) (partition (lambda (a) (string=? (agents:project a) root)) agents)])
            (loop others (cons (cons (agents:project-name root) (%project-row root here)) roots)))))))

;; Those set aside wait still, and count as at work.
(define (%by-status agents)
  (let*-values ([(finished others) (partition (lambda (a) (%status? a (agents:status-name finished))) agents)]
                [(working idle) (partition (lambda (a) (%status? a (agents:status-name working) (agents:status-name waiting))) others)])
    (define (group name agents) (if (null? agents) '() (list (%group-row 'status (list 'status name) name agents (map %agent-row agents)))))
    (append (group "Finished" finished) (group "Working" working) (group "Idle" idle))))

(define (%elsewhere-text n) (if (fx= n 1) "1 needs you elsewhere" (format "~a need you elsewhere" n)))

(define (%described l)
  (let* ([s (%scope-of l)] [view (%window l)] [shown (filter (lambda (a) (%included? s a view)) (agents:all))])
    (let*-values ([(needing) (agents:that-need-you)] [(here elsewhere) (partition (lambda (a) (memq a shown)) needing)]
                  [(status?) (eq? (%in-list l group-by) (grouping status))]
                  [(rows) (append (map (if status? %agent-row %needing-row) here)
                                  (if (null? elsewhere) '() (list (%note 'elsewhere (%elsewhere-text (length elsewhere))))))]
                  [(block) (if (null? rows) '() (list (%needs-group rows)))])
      (cond
        [(null? shown) (append block (%nothing-shown l view))]
        [status? (append block (%by-status (remp (lambda (a) (memq a here)) shown)))]
        [else
         (let ([projects (map cdr (%by-project shown))])
           (append block (if (and (null? block) (null? (cdr projects))) (%row-rows (car projects)) projects)))]))))

(define (%nothing-shown l view)
  (let* ([root (%project-of view)] [choices (agents:start-choices root)])
    (cons (%note 'empty (if (null? (agents:all)) "No agent is running" (string-append "No agent in " (%list-scope-title l))))
      (if (null? choices)
          '()
          (cons (%note 'offer (format "Start one in ~a:" (agents:project-name root)))
                (map (lambda (choice) (%leaf (list 'start (car choice)) (car choice) (make-%offer root (car choice)))) choices))))))

(define (%row-keymap value)
  (cond
    [(agents:agent? value) agents:action-keymap]
    [(eq? value 'elsewhere) %elsewhere-keymap]
    [(%offer? value) %start-keymap]
    [else #f]))

(define (%as-row d)
  (let* ([key (%row-key d)] [label (%row-label d)] [value (%row-value d)] [keymap (%row-keymap value)] [rows (map %as-row (%row-rows d))])
    (case (%row-shape d)
      [(leaf) (ui:tree-leaf key label keymap value)]
      [(closed) (ui:tree-branch key label keymap value rows)]
      [else (ui:tree-open-branch key label keymap value rows)])))

(define (%path-to rows holds?)
  (exists
    (lambda (d)
      (if (holds? d)
          (list (%row-key d))
          (let ([below (%path-to (%row-rows d) holds?)]) (and below (cons (%row-key d) below)))))
    rows))

(define (%key-above key)
  (let* ([l (%list-of (buffers:current))] [path (and l (%list-rows l) (%path-to (%list-rows l) (lambda (d) (equal? (%row-key d) key))))])
    (and path (pair? (cdr path)) (cadr (reverse path)))))

;;; Keeping a list up to date

(define %changed? #f)

(define (%note-change a) (set! %changed? #t))

;; The tree is given its rows, and asks for the top ones only when another
;; plugin refreshes it.
(define (%given-rows row)
  (let ([l (%list-of (buffers:current))])
    (if (or row (not l) (not (%list-rows l))) '() (map %as-row (%list-rows l)))))

(define (%show-rows! l)
  (%list-stale?-set! l #f)
  (%list-scope-title-set! l (%title-of-scope (%scope-of l) (%window l)))
  (let ([rows (%described l)] [tree (%list-tree l)])
    (unless (equal? rows (%list-rows l))
      (let* ([views (%views-of l)] [agents (map %agent-at-point views)] [shown (map %agents-on-pages views agents)])
        (%list-rows-set! l rows)
        (ui:set-tree-rows! tree #f (map %as-row rows))
        (for-each
          (lambda (view a shown)
            (when a (%keep-point! l view a))
            (%note-departures! view shown))
          views agents shown)))))

;; An answered agent's row on top goes, and the tree would put point on
;; the row of the next.
(define (%keep-point! l view a)
  (unless (eq? a (%agent-at-point view))
    (let* ([path (%path-to (%list-rows l) (lambda (d) (eq? (%row-value d) a)))] [shown (map ui:tree-row-key (ui:tree-rows (%list-tree l)))]
           [key (and path (find (lambda (key) (member key shown)) (reverse path)))])
      (when key (ui:reveal-tree-row! view key)))))

;;; Keys typed before a page shows another agent at point

;; A page goes on showing AGENT at point until it has applied the screen
;; that has STAND-IN there, or no agent, and a key typed on it till then is
;; meant for AGENT.
(define-record-type %departure
  (sealed #t)
  (fields client view agent stand-in))

(define %departures '())

(define (%agent-at-point view)
  (and (views:buffer view) (%list-of (views:buffer view)) (%row-agent (ui:tree-row-at view))))

(define (%departure-of client view)
  (find (lambda (d) (and (eq? (%departure-client d) client) (eq? (%departure-view d) view) (eq? (%departure-stand-in d) (%agent-at-point view))))
        %departures))

(define (%agents-on-pages view a)
  (map (lambda (client) (let ([d (%departure-of client view)]) (cons client (if d (%departure-agent d) a)))) (web:clients)))

(define (%forget-departure! d) (set! %departures (remq d %departures)))

;; Waiting here would be for the screens given before this batch's, so a
;; task waits, which runs once those are drawn.
(define (%note-departures! view shown)
  (let ([a (%agent-at-point view)])
    (set! %departures (remp (lambda (d) (eq? (%departure-view d) view)) %departures))
    (for-each
      (lambda (s)
        (unless (or (not (cdr s)) (eq? (cdr s) a))
          (let ([d (make-%departure (car s) view (cdr s) a)])
            (set! %departures (cons d %departures))
            (spawn-task
              (lambda (restore)
                (web:wait-for-applied (car s))
                (%forget-departure! d))))))
      shown)))

;; A click, or a move to another row, chooses by what the page shows then.
(define (%forget-departures-chosen-past!)
  (let ([client (web:current-client)] [clicked? (keys:event? (keys:command-event))])
    (set! %departures
      (remp (lambda (d)
              (or (not (layout:view-node (%departure-view d)))
                  (and (eq? (%departure-client d) client) (or clicked? (not (eq? d (%departure-of client (%departure-view d))))))))
            %departures))))

(define (%take-turn! l)
  (let* ([view (%users-view)] [b (and view (views:buffer view))] [now (and b (list view b (files:directory b)))])
    (and now (not (equal? now (%list-turned-to l)))
         (begin
           (%list-turned-to-set! l now)
           (set! %turn (fx+ %turn 1))
           (%list-stale?-set! l #t)
           b))))

(define (%follow! l b)
  (let ([agents (agents:in-buffer b)] [views (remq (layout:selected-view) (%views-of l))])
    (when (and (pair? agents) (pair? views) (%in-list l follow?))
      (let ([path (%path-to (%list-rows l) (lambda (d) (eq? (%row-value d) (car agents))))])
        (when path
          (for-each (lambda (view) (ui:reveal-tree-row! view (car (reverse path)))) views))))))

(define (%show-badge! l)
  (let* ([needing (agents:that-need-you)]
         [badge (cond [(pair? needing) (number->string (length needing))] [(pair? (agents:that-finished)) "•"] [else #f])])
    (unless (equal? badge (%in-list l layout-tabs:badge))
      (buffers:with-buffer (%list-tree l) (options:set-local! layout-tabs:badge badge)))))

(define (%keep-up!)
  (let ([changed? %changed?] [lists (filter (lambda (l) (buffers:live? (%list-tree l))) %lists)])
    (set! %changed? #f)
    (when changed?
      (for-each (lambda (l) (%list-stale?-set! l #t) (%show-badge! l)) lists))
    (for-each
      (lambda (l)
        (when (pair? (%views-of l))
          (let ([turned-to (%take-turn! l)])
            (when (%list-stale? l) (%show-rows! l))
            (when turned-to (%follow! l turned-to))
            (%age-while-drawn! l))))
      lists)))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (set! %click-marks #f)
  (guard (c [(%failure? c) (report c)]) (call-as-owner %self %keep-up!))
  (ended))

(define %aging #f)

;; An age changes with no change of its agent. The timer's own batch draws
;; the list again, and starts the next timer.
(define (%age-while-drawn! l)
  (when (and (not %aging) (views:drawn? (%list-tree l)))
    (set! %aging (timers:run-after 60 (lambda () (set! %aging #f))))))

;;; Drawing

(define (%status-icon a)
  (case (agents:status a)
    [(waiting) (icons:icon 'question "?")]
    [(failed) (icons:icon 'error "×")]
    [(notified) (icons:icon 'bell "!")]
    [(working) (icons:icon 'loading "◐")]
    [(finished) (icons:icon 'pass-filled "✓")]
    [(stopped) (icons:icon 'debug-stop "■")]
    [(unknown) (icons:icon 'dash "–")]
    [(starting) (icons:icon 'ellipsis "…")]
    [else (icons:icon 'circle-large "○")]))

(define (%status-name a) (symbol->string (agents:status a)))

(define (%actions a)
  (append
    (if (%status? a (agents:status-name waiting)) (list answer-action) '())
    (cond
      [(agents:parent a) '()]
      [(agents:aside? a) (list put-back-action)]
      [(%status? a (agents:status-name waiting) (agents:status-name failed) (agents:status-name notified) (agents:status-name finished)) (list aside-action)]
      [(agents:stoppable? a) (list stop-action)]
      [(and (agents:endable? a) (not (%status? a (agents:status-name working)))) (list end-action)]
      [else '()])))

(define (%place a)
  (let ([name (agents:project-name (agents:project a))] [worktree (agents:worktree a)])
    (if worktree (string-append name " · " worktree) name)))

(define (%draw-what a)
  (let ([detail (agents:detail a)])
    (if (and detail (%status? a (agents:status-name working)))
        (list detail)
        (cons (haml (:span.agent-list-word (agents:status-text a))) (if detail (list " " detail) '())))))

(define (%draw-needing-line a)
  (haml (:div.agent-list-line
          (:span.agent-list-what
            (:span.agent-list-where (%place a) " · " (agents:age-text a) " ")
            (%draw-what a)))))

(define (%draw-line a by-status?)
  (let ([place (and (not (agents:parent a)) (if by-status? (%place a) (agents:worktree a)))])
    (haml (:div.agent-list-line
            (:span.agent-list-what (%draw-what a))
            (when place (:span.agent-list-place place))
            (:span.agent-list-program (agents:program a))
            (:span.agent-list-age (agents:age-text a))))))

;; Making a mark asks every entry of keys:find-keymaps, so the rows of the
;; screens drawn after one batch share theirs.
(define %click-marks #f)

(define (%marks)
  (unless %click-marks
    (set! %click-marks (cons (views:keymap-mark agent-keymap) (views:keymap-mark %mark-keymap))))
  %click-marks)

(define (%tooltip a)
  (string-append (agents:title a) "\n" (agents:description a) "\n" (agents:program a) " in " (files:abbreviated-path (agents:folder a))))

;; The row on top says what an agent asks, so its row in the project
;; keeps its place alone, and only its mark says there how it is.
(define (%draw-agent a view text on-top?)
  (let*-values ([(by-status?) (eq? (group-by) (grouping status))] [(told-above?) (and (not on-top?) (not by-status?) (agents:needs-you? a))]
                [(one-line?) (or told-above? (and (compact?) (not on-top?)))]
                [(below) (cond
                           [told-above? '()]
                           [one-line? (haml (:span.agent-list-age (agents:age-text a)))]
                           [on-top? (%draw-needing-line a)]
                           [else (%draw-line a by-status?)])])
    (haml (:div.agent-list-agent ([data-status (%status-name a)] [data-aside (and (agents:aside? a) "true")] [data-told-above (and told-above? "true")]
                                  [title (%tooltip a)] [data-tuna-at (car (%marks))])
            (:span.agent-list-mark ([role (and one-line? "img")] [aria-label (and one-line? (agents:status-text a))] [aria-hidden (and (not one-line?) "true")]
                                    [data-tuna-at (cdr (%marks))])
              (%status-icon a))
            (:div.agent-list-title text)
            (ui:draw-actions view (%actions a))
            below))))

(define %loudest-first
  (list (agents:status-name waiting) (agents:status-name failed) (agents:status-name notified) (agents:status-name finished) (agents:status-name working)))

(define (%loudest agents) (exists (lambda (name) (find (lambda (a) (%status? a name)) agents)) %loudest-first))

(define (%project-of-row row)
  (let ([value (ui:tree-row-value row)])
    (and (%group? value) (eq? (%group-sort value) 'project) (cadr (ui:tree-row-key row)))))

(define (%draw-group row view text open?)
  (let* ([agents (%group-agents (ui:tree-row-value row))] [project (%project-of-row row)] [loudest (and project (not open?) (%loudest agents))])
    (list
      (haml (:div.agent-list-group ([title (and project (files:abbreviated-path project))]) text))
      (ui:draw-actions view (if project (list start-here-action) '()))
      (if loudest
          (haml (:span.agent-list-mark ([role "img"] [aria-label (agents:status-text loudest)] [data-status (%status-name loudest)]) (%status-icon loudest)))
          '())
      (if (and project open?) '() (haml (:span.agent-list-count (number->string (length agents))))))))

(define (%draw-row row view text open?)
  (let ([key (ui:tree-row-key row)] [value (ui:tree-row-value row)])
    (cond
      [(agents:agent? value) (list (%draw-agent value view text (eq? (car key) 'needs)))]
      [(%group? value) (%draw-group row view text open?)]
      [else (list (haml (:div.agent-list-note ([data-note (symbol->string (if (%offer? value) 'start value))]) text)))])))

(define (%heading view)
  (let ([l (%list-of (views:buffer view))])
    (haml (:span.agent-list-heading (%list-name l) (:span.agent-list-scope (%list-scope-title l))))))

(define (%header-actions view)
  (if (null? (cdr (scopes))) (list start-action menu-action) (list start-action scope-action menu-action)))

;;; What the commands act on

;; A click elsewhere, as on a menu's entry, leaves the command to point.
(define (%command-place)
  (let* ([view (views:current)] [event (keys:command-event)] [posn (and (keys:event? event) (keys:event-end event))]
         [clicked (and posn view (eq? (views:posn-view posn) view) (views:posn-point posn))])
    (values view (or clicked (and view (views:buffer view) (views:point view))) (and clicked #t))))

(define (%row-here)
  (let-values ([(view position clicked?) (%command-place)])
    (and position (%list-of (views:buffer view)) (ui:tree-row-at view position))))

(define (%departed-here)
  (let-values ([(view position clicked?) (%command-place)])
    (let ([d (and view (not clicked?) (%departure-of (web:current-client) view))]) (and d (%departure-agent d)))))

;; The row may change while the menu is open, and the menu may cover it, so
;; a command chosen there acts on what the menu was opened for.
(define-record-type %menu-scope (sealed #t) (fields agent folder))

(define (%scope-of-menu) (let ([s (transient:scope)]) (and (%menu-scope? s) s)))

(define (%agent-here)
  (cond
    [(%scope-of-menu) => %menu-scope-agent]
    [else (or (%departed-here) (%row-agent (%row-here)))]))

(define (%row-target view)
  (let ([a (%agent-here)])
    (define (target start end) (completion:make-target completion:agent-category a (agents:title a) start end))
    (cond
      [(not a) #f]
      [(%departed-here) (target #f #f)]
      [else
       (let* ([doc (buffers:document (views:buffer view))] [p (views:point view)] [at (document:token doc p)]
              [node (if (document:node? at) at (document:enclosing doc p))])
         (target (document:node-start node) (document:node-end node)))])))

(define (%list-here who) (or (%list-of (buffers:current)) (error who "Not in an agent list")))

;;; Commands

(commands:define-command (show)
  "Shows the agent list and selects it."
  (layout:select! (layout:display-buffer (buffer))))

(define (%choose-scope! l place)
  (saved:set! %chosen (cons (cons (%list-name l) place) (remp (lambda (p) (string=? (car p) (%list-name l))) (%chosen))))
  (%list-stale?-set! l #t))

(define (%next-place l) (fxmod (fx+ (%place-of-scope l) 1) (length (%in-list l scopes))))

(define (%next-scope-title l) (%title-of-scope (list-ref (%in-list l scopes) (%next-place l)) (%window l)))

(commands:define-command (next-scope)
  "Shows the agents of the list's next scope, and after the last those of the first."
  (let ([l (%list-here 'agent-list:next-scope)]) (%choose-scope! l (%next-place l))))

(commands:define-command (show-every-agent)
  "Goes to the list's first scope that shows every agent."
  (let* ([l (%list-here 'agent-list:show-every-agent)] [wide (memq every-agent (scopes))])
    (unless wide
      (error 'agent-list:show-every-agent "No scope of this list shows every agent"))
    (%choose-scope! l (fx- (length (scopes)) (length wide)))))

(commands:define-command (toggle-grouping)
  "Groups the agents of this list by status, or by project again."
  (%list-here 'agent-list:toggle-grouping)
  (options:set-local! group-by (if (eq? (group-by) (grouping project)) (grouping status) (grouping project))))

(commands:define-command (toggle-compact)
  "Shows each agent of this list in one line, or in two again."
  (%list-here 'agent-list:toggle-compact)
  (options:set-local! compact? (not (compact?))))

(commands:define-command (refresh)
  "Finds the current project again and makes the list's rows anew."
  (let ([l (%list-here 'agent-list:refresh)])
    (set! %turn (fx+ %turn 1))
    (%list-rows-set! l #f)
    (%list-stale?-set! l #t)))

(commands:define-command (open-other-view)
  "Shows the row's agent in another window and selects it."
  (let ([a (agents:here)])
    (layout:call-with-overriding-action layout:display-in-other-view (lambda () (agents:open a)))))

(define (%folder-here who)
  (let ([a (%agent-here)] [row (%row-here)])
    (cond
      [(%scope-of-menu) => %menu-scope-folder]
      [a (agents:folder a)]
      [(and row (%project-of-row row))]
      [else (%project-root (%window-folder (%window (%list-here who))))])))

(commands:define-command (start [folder (%folder-here 'agent-list:start)])
  "Reads which agent to start and starts it in FOLDER, by default the folder of the row's agent or project, else the current project."
  (agents:start folder))

(commands:define-command (%start-row)
  "Starts the agent the row names."
  (let* ([offer (ui:tree-row-value (ui:chosen-tree-row))] [choice (assoc (%offer-name offer) (agents:start-choices (%offer-folder offer)))])
    (unless choice
      (error 'agent-list:start (string-append (%offer-name offer) " cannot be started any more")))
    ((cdr choice))))

;; A click anywhere else on a row opens its agent, which leaves a finger
;; no way to the row's buttons.
(commands:define-command (mouse-go-to-row [event (keys:command-event)])
  "Selects the list and puts point on the row whose mark was clicked, which shows the row's buttons, and opens nothing."
  (unless (keys:event? event)
    (assertion-violation 'agent-list:mouse-go-to-row "not a mouse event" event))
  (let* ([posn (keys:event-end event)] [view (views:posn-view posn)] [position (views:posn-point posn)])
    (when (and view position)
      (layout:select! view)
      (views:set-point! view position))))

;;; Previewing

(define %previewing #f)

(define (%end-preview!)
  (when %previewing
    (let ([view (cdr %previewing)])
      (set! %previewing #f)
      (when (layout:view-node view) (views:end-preview! view)))))

(define (%preview! a)
  (let ([b (agents:buffer a)] [view (cdr %previewing)])
    (if b (views:preview-buffer! view b) (views:end-preview! view))))

(define (%start-preview! a)
  (unless (agents:buffer a)
    (error 'agent-list:preview (string-append "Nothing is left of " (agents:title a) " to show")))
  (set! %previewing (cons (views:current) (or (%users-view) (error 'agent-list:preview "No window to show it in"))))
  (%preview! a))

(commands:define-command (preview)
  "Shows the row's agent in your window and stays in the list, and so for each agent you move to, until SPC again, C-g or a choice."
  (%list-here 'agent-list:preview)
  (if %previewing (%end-preview!) (%start-preview! (agents:here))))

(define (%at-prompt?)
  (let ([view (layout:selected-view)])
    (or (layout:popup-node view) (layout:locked? (layout:view-node view)))))

;; At a prompt the window is the prompt's, such as a picker's that
;; previews there, and the list is selected again when it ends.
(define (%go-on-previewing! command)
  (let ([selected (layout:selected-view)])
    (cond
      [(or (not (layout:view-node (cdr %previewing))) (eq? command keys:keyboard-quit)) (%end-preview!)]
      [(eq? selected (car %previewing)) (let ([a (%agent-at-point selected)]) (when a (%preview! a)))]
      [(not (%at-prompt?)) (%end-preview!)])))

(define (%after-command command)
  (%forget-departures-chosen-past!)
  (when %previewing (%go-on-previewing! command)))

;; What is opened for good must find in the window what the user had
;; there, and not the preview.
(define (%end-preview-first switch b)
  (%end-preview!)
  (switch b))

;;; The count

(define (show-attention view)
  (let ([n (length (agents:that-need-you))])
    (and (fx> n 0) (haml (:span.agent-list-attention (if (fx= n 1) "1 agent needs you" (format "~a agents need you" n)))))))

(ui:define-segment attention (show show-attention) (keymap attention-keymap))

;;; Buttons and the menu

(ui:define-action start-action (title "Start an agent") (icon 'add "+") (command start))
(ui:define-action start-here-action (title "Start an agent here") (icon 'add "+") (command start))
(ui:define-action scope-action (title "Change which agents show") (icon 'filter "▽") (command next-scope))
(ui:define-action answer-action (title "Answer") (icon 'reply "↩") (command agents:answer))
(ui:define-action aside-action (title "Set aside") (icon 'check "✓") (command agents:set-aside))
(ui:define-action put-back-action (title "Put back") (icon 'check "✓") (command agents:set-aside))
(ui:define-action stop-action (title "Stop its turn") (icon 'stop-circle "■") (command agents:stop))
(ui:define-action end-action (title "End") (icon 'close "×") (command agents:end))

(define (%menu-title) (let ([a (%agent-here)]) (if a (agents:title a) "Agents")))

(transient:define-menu menu "What is done with the row's agent, and what an agent list shows." (title %menu-title))

(commands:define-command (show-menu)
  "Shows the menu of the agent list, under its header when run from the button there."
  (%list-here 'agent-list:show-menu)
  (let ([view (views:current)] [scope (make-%menu-scope (%agent-here) (%folder-here 'agent-list:show-menu))])
    (define (show!) (transient:show! menu scope))
    (if (keys:event? (keys:command-event))
        (transient:call-at view (or (views:edges-start (views:edges view (web:current-client))) (views:point view)) show!)
        (show!))))

(ui:define-action menu-action (title "More") (icon 'ellipsis "…") (command show-menu))

(transient:add! menu "Agent"
  (transient:command "RET" "Open" agents:open)
  (transient:command "o" "Open in another window" open-other-view)
  (transient:command "SPC" "Preview" preview)
  (transient:command "a" "Answer" agents:answer)
  (transient:command "s" "Set aside, or put back" agents:set-aside)
  (transient:command "r" "Rename" agents:rename)
  (transient:command "k" "Stop its turn" agents:stop)
  (transient:command "K" "End" agents:end))
(transient:add! menu "List"
  (transient:command "+" "Start an agent" start)
  (transient:staying-command "S" (lambda () (string-append "Show " (%next-scope-title (%list-of (buffers:current))))) next-scope)
  (transient:staying-command "v" (lambda () (if (eq? (group-by) (grouping project)) "Group by status" "Group by project")) toggle-grouping)
  (transient:staying-command "c" (lambda () (if (compact?) "Two lines each" "One line each")) toggle-compact)
  (transient:command "g" "Refresh" refresh))

(%compare-by-fields! (record-type-descriptor %row) %row-shape %row-key %row-label %row-value %row-rows)
(%compare-by-fields! (record-type-descriptor %group) %group-sort %group-agents)
(%compare-by-fields! (record-type-descriptor %offer) %offer-folder %offer-name)
(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "o" open-other-view) (cons "SPC" preview) (cons "+" start) (cons "S" next-scope) (cons "v" toggle-grouping)
        (cons "c" toggle-compact) (cons "?" show-menu)))
(keys:bind! agent-keymap "<mouse-1>" agents:open)
(keys:bind! %mark-keymap "<mouse-1>" mouse-go-to-row)
(keys:bind! %elsewhere-keymap "RET" show-every-agent)
(keys:bind! %elsewhere-keymap "<mouse-1>" show-every-agent)
(keys:bind! %start-keymap "RET" %start-row)
(keys:bind! %start-keymap "<mouse-1>" %start-row)
(keys:bind! attention-keymap "<mouse-1>" agents:next)
(for-each (lambda (key) (keys:bind! attention-keymap key keys:ignore)) '("<down-mouse-1>" "<drag-mouse-1>"))
(keys:bind! keys:global "C-x w a" show)
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list next-scope show-every-agent toggle-grouping toggle-compact refresh open-other-view start %start-row mouse-go-to-row preview show-menu))
(tables:set! web:stylesheets 'agent-list "agent-list/agent-list.css")
(hooks:add! agents:changed %note-change)
(hooks:add! commands:after-command %after-command)
(hooks:add! buffers:killed %forget-killed)
(advice-add! layout:switch-to-buffer %end-preview-first)
(advice-add! batch-ended %end-batch)
