#!tuna
(plugin agents)
(import (projects) (files) (buffers) (commands) (modes) (keys) (ask) (saved) (hooks) (tables) (plain-data))

(define-enumeration activity (unknown starting idle working stopped) %activities)

(define-enumeration outcome (finished failed cancelled) %outcomes)

(define-enumeration status-name (waiting failed notified finished working idle starting unknown stopped) %statuses)

(define %self (current-owner))

(hooks:define-hook changed "Called with an agent after it comes, changes or goes.")

(hooks:define-hook status-changed
  "Called with an agent, its old status and its new one when what is known of it changes, and with waiting twice when an agent that waits asks something more. The old is #f for an agent first heard of, the new for one that leaves.")

(hooks:define-hook finders "Called in the current view; an entry returns the agent there or #f.")

(hooks:define-hook starters
  "Called with a folder; an entry returns a list of pairs of a name and a thunk that starts an agent there and shows it.")

(tables:define-table action-keymap "Keys of the commands on an agent, wherever one is chosen.")

(define (%member? v set) (and (memq v (enum-set->list (enum-set-universe set))) #t))

(define (%ms t) (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000)))

(define (%time ms) (make-time 'time-utc (* 1000000 (remainder ms 1000)) (quotient ms 1000)))

(define (%now) (%ms (current-time 'time-utc)))

(define %latest-moment 0)

;; Later than each one before it, so what happens within one millisecond
;; keeps its order.
(define (%moment!)
  (set! %latest-moment (max (%now) (+ %latest-moment 1)))
  %latest-moment)

;;; What a source tells

(define %longest-line 300)

(define (%overrides-direction? c) (or (char<=? #\x202A c #\x202E) (char<=? #\x2066 c #\x2069)))

(define (%breaks-line? c) (or (char<? c #\space) (char<=? #\delete c #\x9F) (memv c '(#\x2028 #\x2029))))

(define (%text-start s)
  (let loop ([i 0]) (if (and (fx< i (string-length s)) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i)))

(define (%trimmed s)
  (let ([start (%text-start s)])
    (let loop ([end (string-length s)])
      (if (and (fx> end start) (char-whitespace? (string-ref s (fx- end 1)))) (loop (fx- end 1)) (substring s start end)))))

;; What a program sends is not to be trusted: a line break would break a
;; row, and a direction override shows other text than was sent. The plain
;; direction marks stay, since right-to-left text needs them.
(define (%line text)
  (and text
       (let* ([text (%trimmed text)] [n (string-length text)]
              [line (%trimmed (call-with-string-output-port
                      (lambda (p)
                        (let loop ([i 0] [kept 0])
                          (when (fx< i n)
                            (let ([c (string-ref text i)])
                              (cond
                                [(%overrides-direction? c) (loop (fx+ i 1) kept)]
                                [(fx= kept (fx- %longest-line 1))
                                 (put-char p (if (fx= i (fx- n 1)) (if (%breaks-line? c) #\space c) #\x2026))]
                                [else
                                 (put-char p (if (%breaks-line? c) #\space c))
                                 (loop (fx+ i 1) (fx+ kept 1))])))))))])
         (and (not (string=? line "")) line))))

;; A reply may be long, and is told after every batch that changes it, so
;; no more of it is read than is kept.
(define (%first-line text)
  (and text
       (let* ([start (%text-start text)] [n (string-length text)] [most (fxmin n (fx+ start %longest-line 1))])
         (%line (substring text start
                  (let loop ([i start])
                    (if (or (fx= i most) (memv (string-ref text i) '(#\newline #\return #\x85 #\x2028 #\x2029))) i (loop (fx+ i 1)))))))))

(define (%shown-whole? text) (let ([line (%line text)]) (and line (string=? line (%trimmed text)))))

(define (%check-text who v)
  (unless (or (not v) (string? v))
    (assertion-violation who "neither a string nor #f" v)))

(define (%time-utc? v) (and (time? v) (eq? (time-type v) 'time-utc)))

(define (%check-time who v)
  (unless (%time-utc? v)
    (assertion-violation who "not a time-utc time" v)))

(define (%key? v) (and v (plain-data:plain-data? v)))

(define (%check-key who v)
  (unless (%key? v)
    (assertion-violation who "a key is #f or not plain data" v)))

(define-record-type (%turn %make-turn turn?)
  (sealed #t)
  (fields (immutable outcome turn-outcome) (immutable ended %turn-ended) (immutable message turn-message)))

(define (turn-ended t) (%time (%turn-ended t)))

(define turn
  (case-lambda
    [(outcome ended) (turn outcome ended #f)]
    [(outcome ended message)
     (unless (%member? outcome (%outcomes))
       (assertion-violation 'agents:turn "not an agents:outcome" outcome))
     (%check-time 'agents:turn ended)
     (%check-text 'agents:turn message)
     (%make-turn outcome (%ms ended) (%first-line message))]))

(define-record-type (%notification %make-notification notification?)
  (sealed #t)
  (fields time message))

(define notification
  (case-lambda
    [(time) (notification time #f)]
    [(time message)
     (%check-time 'agents:notification time)
     (%check-text 'agents:notification message)
     (%make-notification (%ms time) (%line message))]))

(define-record-type (%question %make-question question?)
  (sealed #t)
  (fields id sign-in? text answers))

(define question
  (case-lambda
    [(id text) (question id text '())]
    [(id text answers)
     (%check-key 'agents:question id)
     (%check-text 'agents:question text)
     (unless (and (list? answers) (for-all ask:option? answers))
       (assertion-violation 'agents:question "not a list of ask:option values" answers))
     (%make-question id #f (%line text)
       (if (for-all %shown-whole? (cons text (map ask:option-label answers))) answers '()))]))

(define (sign-in id text)
  (%check-key 'agents:sign-in id)
  (%check-text 'agents:sign-in text)
  (%make-question id #t (%line text) '()))

(define (%check-question who v)
  (unless (question? v)
    (assertion-violation who "not a question" v)))

(define (question-id q) (%check-question 'agents:question-id q) (%question-id q))

(define (question-text q) (%check-question 'agents:question-text q) (%question-text q))

(define (question-answers q) (%check-question 'agents:question-answers q) (%question-answers q))

(define-record-type (%facts %make-facts facts?)
  (sealed #t)
  (fields title program folder activity doing questions turn notification started buffer subagents stoppable? endable?))

(define (%absolute? v) (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)))

(define (%with-slash folder)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/) folder (string-append folder "/")))

(define (%distinct? keys) (or (null? keys) (and (not (member (car keys) (cdr keys))) (%distinct? (cdr keys)))))

(define (%subagents? v)
  (and (list? v)
       (for-all (lambda (s) (and (pair? s) (%key? (car s)) (facts? (cdr s)))) v)
       (%distinct? (map car v))))

(define (%checked-facts title program folder activity doing questions turn notification started buffer subagents stoppable? endable?)
  (define (check valid? clause v)
    (unless valid?
      (assertion-violation 'agents:facts (format "the wrong kind of value for the ~a clause" clause) v)))
  (check (or (not title) (string? title)) 'title title)
  (check (and (string? program) (%first-line program)) 'program program)
  (check (%absolute? folder) 'folder folder)
  (check (%member? activity (%activities)) 'activity activity)
  (check (or (not doing) (string? doing)) 'doing doing)
  (check (and (list? questions) (for-all question? questions)) 'questions questions)
  (check (or (not turn) (turn? turn)) 'turn turn)
  (check (or (not notification) (notification? notification)) 'notification notification)
  (check (or (not started) (%time-utc? started)) 'started started)
  (check (or (not buffer) (buffers:buffer? buffer)) 'buffer buffer)
  (check (%subagents? subagents) 'subagents subagents)
  (check (boolean? stoppable?) 'stoppable? stoppable?)
  (check (boolean? endable?) 'endable? endable?)
  (%make-facts (%first-line title) (%first-line program) (%with-slash folder) activity (%first-line doing) questions turn notification
               (and started (%ms started)) buffer subagents stoppable? endable?))

(meta define (%check-clauses who form clauses names required)
  (let loop ([clauses clauses] [seen '()])
    (if (null? clauses)
        (for-each
          (lambda (name)
            (unless (memq name seen)
              (syntax-violation who (string-append "the " (symbol->string name) " clause is required") form)))
          required)
        (let ([name (syntax->datum (car clauses))])
          (unless (memq name names)
            (syntax-violation who "unknown clause" form (car clauses)))
          (when (memq name seen)
            (syntax-violation who "clause given twice" form (car clauses)))
          (loop (cdr clauses) (cons name seen))))))

(define-syntax facts
  (lambda (x)
    (define names '(title program folder activity doing questions turn notification started buffer subagents stoppable? endable?))
    (syntax-case x ()
      [(_ [name value] ...)
       (for-all identifier? #'(name ...))
       (begin
         (%check-clauses 'agents:facts x #'(name ...) names '(program folder activity))
         (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
           (with-syntax ([(argument ...)
                          (let ([given (map cons (syntax->datum #'(name ...)) #'(temporary ...))])
                            (map (lambda (name)
                                   (cond [(assq name given) => cdr] [(memq name '(questions subagents)) #''()] [(memq name '(stoppable? endable?)) #'#t] [else #'#f]))
                                 names))])
             #'(let* ([temporary value] ...) (%checked-facts argument ...)))))]
      [_ (syntax-violation 'agents:facts "expected (agents:facts [clause expr] ...)" x)])))

(define-record-type (%source %make-source source?)
  (sealed #t)
  (fields name open stop end answer open-subagent))

;; By name, so a source defined again takes over the agents of the first.
(define %sources (make-hashtable equal-hash equal?))

(define-syntax define-source
  (lambda (x)
    (define names '(open stop end answer open-subagent))
    (syntax-case x ()
      [(_ id (name value) ...)
       (and (identifier? #'id) (for-all identifier? #'(name ...)))
       (begin
         (%check-clauses 'agents:define-source x #'(name ...) names '(open))
         (with-syntax ([(argument ...)
                        (let ([given (map cons (syntax->datum #'(name ...)) #'(value ...))])
                          (map (lambda (name) (cond [(assq name given) => cdr] [else #'#f])) names))])
           #'(define-public id (%add-source! (cons 'id (current-owner)) argument ...))))]
      [_ (syntax-violation 'agents:define-source "expected (agents:define-source id (clause procedure) ...)" x)])))

(define (%add-source! name . procedures)
  (for-each
    (lambda (p) (unless (or (not p) (procedure? p)) (assertion-violation 'agents:define-source "not a procedure" p)))
    procedures)
  (let ([s (apply %make-source name procedures)])
    (hashtable-set! %sources name s)
    s))

(define (%check-source who v)
  (unless (source? v)
    (assertion-violation who "not a source" v)))

;;; The agents

;; What is known of one open question beside what its source tells: when it
;; was first heard, when the user last looked at it or #f, and whether he
;; set it aside.
(define-record-type (%asked %make-asked %asked?)
  (sealed #t)
  (fields id heard (mutable looked) (mutable aside?)))

;; Times are milliseconds. seen is the newest end or notification the user
;; has seen of an agent and all below it. project is #f until it is found.
(define-record-type (%agent %make-agent agent?)
  (sealed #t)
  (fields source-name (mutable key) parent started folder (mutable project) (mutable worktree)
          (mutable name) (mutable program-title) (mutable facts) (mutable children) (mutable asked)
          (mutable turn) (mutable notification) (mutable seen) (mutable gone?) (mutable ended-by-user?)
          (mutable known) (mutable known-at) (mutable status)))

;; In the order they started.
(define %agents '())

(define (%check who a)
  (unless (agent? a)
    (assertion-violation who "not an agent" a)))

(define (all) (list-copy %agents))

(define (%with-key source-name key)
  (exists (lambda (a) (and (equal? (%agent-key a) key) (equal? (%agent-source-name a) source-name) a)) %agents))

(define (agent source key)
  (%check-source 'agents:agent source)
  (%with-key (%source-name source) key))

(define (id a)
  (%check 'agents:id a)
  (if (%agent-parent a)
      (append (id (%agent-parent a)) (list (%agent-key a)))
      (list (%agent-source-name a) (%agent-key a))))

(define (find id)
  (and (list? id) (fx>= (length id) 2)
       (let loop ([a (%with-key (car id) (cadr id))] [keys (cddr id)])
         (if (or (not a) (null? keys))
             a
             (loop (exists (lambda (c) (and (equal? (%agent-key c) (car keys)) c)) (%agent-children a)) (cdr keys))))))

(define (parent a)
  (%check 'agents:parent a)
  (%agent-parent a))

(define (children a)
  (%check 'agents:children a)
  (%agent-children a))

(define (%below a) (apply append (map %family (%agent-children a))))

(define (%family a) (cons a (%below a)))

(define (%root a) (if (%agent-parent a) (%root (%agent-parent a)) a))

(define (program a)
  (%check 'agents:program a)
  (%facts-program (%agent-facts a)))

(define (program-title a)
  (%check 'agents:program-title a)
  (%agent-program-title a))

(define (title a)
  (%check 'agents:title a)
  (or (%agent-name a) (%agent-program-title a) (program a)))

(define (folder a)
  (%check 'agents:folder a)
  (%agent-folder a))

(define (project a)
  (%check 'agents:project a)
  (or (%agent-project a) (%likely-project (%agent-folder a)) (%with-slash (%agent-folder a))))

;; A list groups agents by project, and one that starts where another is
;; would else show in a group of its own until its project is found.
(define (%likely-project folder)
  (exists (lambda (a) (and (string=? folder (%agent-folder a)) (%agent-project a))) %agents))

(define (worktree a)
  (%check 'agents:worktree a)
  (%agent-worktree a))

(define (buffer a)
  (%check 'agents:buffer a)
  (let ([b (%facts-buffer (%agent-facts a))])
    (and b (buffers:live? b) b)))

(define (in-buffer b)
  (unless (buffers:buffer? b)
    (assertion-violation 'agents:in-buffer "not a buffer" b))
  (let-values ([(gone live) (partition %agent-gone? (filter (lambda (a) (eq? (%facts-buffer (%agent-facts a)) b)) %agents))])
    (append live gone)))

(define (gone? a)
  (%check 'agents:gone? a)
  (%agent-gone? a))

(define (project-of folder)
  (unless (%absolute? folder)
    (assertion-violation 'agents:project-of "not an absolute path" folder))
  (let* ([linked (projects:linked-worktree folder)] [home (if linked (cdr linked) (%with-slash folder))] [p (projects:find home)])
    (values (if p (projects:root p) home) (and linked (%folder-name (car linked))))))

(define (%folder-name folder) (%line (path-last (path-parent (%with-slash folder)))))

(define (project-name root)
  (unless (%absolute? root)
    (assertion-violation 'agents:project-name "not an absolute path" root))
  (or (%folder-name root) root))

;;; Status

(define (%activity a) (%facts-activity (%agent-facts a)))

(define (%questions a) (if (%agent-gone? a) '() (%facts-questions (%agent-facts a))))

(define (%unknown? a) (and (not (%agent-gone? a)) (eq? (%activity a) (activity unknown))))

(define (%working? a) (and (not (%agent-gone? a)) (eq? (%activity a) (activity working))))

(define (%unseen-turn a . outcomes)
  (let ([t (%agent-turn a)])
    (and t (memq (turn-outcome t) outcomes) (> (%turn-ended t) (max (%agent-seen a) (%agent-seen (%root a)))) t)))

;; Apart from what is news, which looking at its agent ends: a subagent's
;; own time is that of its opening alone. Once its agent has gone, nothing
;; is left to open it in.
(define (%unopened-failure? a)
  (let ([t (%agent-turn a)])
    (and (%agent-parent a) (not (%agent-gone? (%root a))) t (eq? (turn-outcome t) (outcome failed)) (> (%turn-ended t) (%agent-seen a)))))

(define (unopened-failure? a)
  (%check 'agents:unopened-failure? a)
  (%unopened-failure? a))

;; A subagent says how it ended however often it was looked at, since its
;; end is news only through its agent.
(define (%ended a outcome)
  (if (%agent-parent a)
      (let ([t (%agent-turn a)]) (and t (eq? (turn-outcome t) outcome) t))
      (%unseen-turn a outcome)))

(define (unseen? a)
  (%check 'agents:unseen? a)
  (and (%unseen-turn a (outcome finished) (outcome failed)) #t))

(define (%unseen-notification a)
  (let ([n (%agent-notification a)])
    (and n (not (%agent-gone? a)) (> (%notification-time n) (%agent-seen (%root a))) n)))

;; An agent that ran others is not counted beside them.
(define (%lowest-below a holds?)
  (filter (lambda (c) (and (holds? c) (not (exists holds? (%below c))))) (%below a)))

;; One that nothing is known of may work again, so its last end does not
;; say that the work below is over.
(define (%ended-unseen? a . outcomes)
  (and (not (%unknown? a)) (apply %unseen-turn a outcomes) #t))

(define (%unseen-below a) (%lowest-below a (lambda (c) (%ended-unseen? c (outcome finished) (outcome failed)))))

(define (%status-now a)
  (let* ([family (%family a)] [live? (not (%agent-gone? a))] [says? (lambda (v) (and live? (eq? (%activity a) v)))])
    (cond
      [(exists (lambda (m) (pair? (%questions m))) family) (status-name waiting)]
      [(and (%ended a (outcome failed)) (not (%working? a))) (status-name failed)]
      [(exists %working? family) (status-name working)]
      [(%unseen-notification a) (status-name notified)]
      [(says? (activity starting)) (status-name starting)]
      [(says? (activity unknown)) (status-name unknown)]
      [(or (%ended a (outcome finished)) (pair? (%unseen-below a))) (status-name finished)]
      [(says? (activity stopped)) (status-name stopped)]
      [else (status-name idle)])))

(define (status a)
  (%check 'agents:status a)
  (%agent-status a))

(define (%status? a . names) (and (memq (%agent-status a) names) #t))

(define-record-type (%pending %make-pending %pending?)
  (sealed #t)
  (fields asker question asked))

(define (%heard o) (%asked-heard (%pending-asked o)))

(define (%looked o) (%asked-looked (%pending-asked o)))

(define (%aside-question? o) (%asked-aside? (%pending-asked o)))

(define (%open-questions a)
  (list-sort (lambda (o p) (< (%heard o) (%heard p)))
    (apply append
      (map (lambda (m) (map (lambda (q) (%make-pending m q (%asked-of m q))) (%questions m))) (%family a)))))

(define (%asked-of a q)
  (exists (lambda (e) (and (equal? (%asked-id e) (%question-id q)) e)) (%agent-asked a)))

(define (%first-open a)
  (let ([open (%open-questions a)])
    (or (exists (lambda (o) (and (not (%aside-question? o)) o)) open)
        (and (pair? open) (car open)))))

(define (first-question a)
  (%check 'agents:first-question a)
  (let ([o (%first-open a)])
    (if o (values (%pending-question o) (%pending-asker o)) (values #f #f))))

(define (questions a)
  (%check 'agents:questions a)
  (map %pending-question (%open-questions a)))

(define (aside? a)
  (%check 'agents:aside? a)
  (and (not (%agent-parent a)) (%status? a (status-name waiting)) (for-all %aside-question? (%open-questions a))))

(define (needs-you? a)
  (%check 'agents:needs-you? a)
  (and (not (%agent-parent a)) (%status? a (status-name waiting) (status-name failed) (status-name notified)) (not (aside? a))))

(define (since a)
  (%check 'agents:since a)
  (%time (%since a)))

(define (%since a)
  (let ([t (%agent-turn a)])
    (cond
      [(%status? a (status-name waiting)) (%heard (%first-open a))]
      [(%status? a (status-name notified)) (%notification-time (%agent-notification a))]
      [(and (%status? a (status-name finished)) (not (%ended a (outcome finished))))
       (%turn-ended (%agent-turn (%last-ended (%unseen-below a))))]
      [(and t (%status? a (status-name failed) (status-name finished) (status-name idle))) (%turn-ended t)]
      [else (%agent-known-at a)])))

(define (%last-ended agents)
  (fold-left (lambda (last a) (if (> (%turn-ended (%agent-turn a)) (%turn-ended (%agent-turn last))) a last)) (car agents) (cdr agents)))

(define (%by key agents) (list-sort (lambda (a b) (< (key a) (key b))) agents))

(define (that-need-you)
  (let-values ([(waiting others) (partition (lambda (a) (%status? a (status-name waiting))) (filter needs-you? %agents))])
    (append (%by %since waiting) (%by %since others))))

(define (that-finished) (%by %since (filter (lambda (a) (%status? a (status-name finished))) %agents)))

;;; Saved between runs

(define %most-starts-untold 20)

(define (%natural? v) (and (integer? v) (exact? v) (>= v 0)))

(define (%string-or-false? v) (or (not v) (string? v)))

(define (%vector? v n) (and (vector? v) (fx= (vector-length v) n)))

(define (%kept-turn? v)
  (or (not v)
      (and (%vector? v 3) (%member? (vector-ref v 0) (%outcomes)) (%natural? (vector-ref v 1)) (%string-or-false? (vector-ref v 2)))))

(define (%kept-notification? v)
  (or (not v) (and (%vector? v 2) (%natural? (vector-ref v 0)) (%string-or-false? (vector-ref v 1)))))

(define (%kept-asked? v)
  (and (%vector? v 4) (vector-ref v 0) (%natural? (vector-ref v 1)) (or (not (vector-ref v 2)) (%natural? (vector-ref v 2)))
       (boolean? (vector-ref v 3))))

(define (%kept-agent? v)
  (and (%vector? v 17)
       (let-values ([(source-name key started folder project worktree name program-title program children asked turn notification
                      seen gone? known known-at)
                     (apply values (vector->list v))])
         (and (list? source-name) key (%natural? started) (%absolute? folder) (or (not project) (%absolute? project)) (%string-or-false? worktree)
              (%string-or-false? name) (%string-or-false? program-title) (string? program)
              (list? children) (for-all %kept-agent? children) (list? asked) (for-all %kept-asked? asked)
              (%kept-turn? turn) (%kept-notification? notification) (integer? seen) (exact? seen) (boolean? gone?)
              (or (not known) (%member? known (%statuses))) (%natural? known-at)))))

(define (%kept-with change)
  (define (kept-agent v)
    (let ([v (vector-copy v)])
      (vector-set! v 3 (change (vector-ref v 3)))
      (vector-set! v 4 (and (vector-ref v 4) (change (vector-ref v 4))))
      (vector-set! v 9 (map kept-agent (vector-ref v 9)))
      v))
  (lambda (kept) (map (lambda (e) (cons (kept-agent (car e)) (cdr e))) kept)))

;; Pairs of an agent and how many starts it has been without its source
;; telling of it.
(saved:define-saved %kept '()
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (%natural? (cdr e)) (%kept-agent? (car e)))) v)))
  (%kept-with files:portable-path) (%kept-with files:expanded-path))

(define (%agent->kept a)
  (let ([t (%agent-turn a)] [n (%agent-notification a)])
    (vector (%agent-source-name a) (%agent-key a) (%agent-started a) (%agent-folder a) (%agent-project a) (%agent-worktree a)
            (%agent-name a) (%agent-program-title a) (program a) (map %agent->kept (%agent-children a))
            (map (lambda (e) (vector (%asked-id e) (%asked-heard e) (%asked-looked e) (%asked-aside? e))) (%agent-asked a))
            (and t (vector (turn-outcome t) (%turn-ended t) (turn-message t)))
            (and n (vector (%notification-time n) (%notification-message n)))
            (%agent-seen a) (%agent-gone? a) (%agent-known a) (%agent-known-at a))))

(define (%from-vector make v) (and v (apply make (vector->list v))))

(define (%kept->agent v parent)
  (let-values ([(source-name key started folder project worktree name program-title program children asked turn notification
                 seen gone? known known-at)
                (apply values (vector->list v))])
    (let ([a (%make-agent source-name key parent started folder project worktree name program-title
               (%make-facts #f program folder (activity starting) #f '() #f #f #f #f '() #t #t)
               '() (map (lambda (e) (%from-vector %make-asked e)) asked) (%from-vector %make-turn turn)
               (%from-vector %make-notification notification) seen gone? #f known known-at (status-name starting))])
      (%agent-children-set! a (map (lambda (c) (%kept->agent c a)) children))
      a)))

;; Those of the last run whose source has not told of them yet, as they
;; were kept.
(define %untold '())

(define (%save!)
  (let ([kept (append (map (lambda (a) (cons (%agent->kept a) 0)) %agents) %untold)])
    (unless (equal? kept (%kept))
      (saved:set! %kept kept))))

(define (%take-untold! source-name key)
  (let ([e (exists (lambda (e) (and (equal? (vector-ref (car e) 1) key) (equal? (vector-ref (car e) 0) source-name) e)) %untold)])
    (and e
         (begin
           (set! %untold (remq e %untold))
           (%find-project! (%kept->agent (car e) #f))))))

;; Finding the project looks at a disk, for which a source that tells of its
;; agents does not wait.
(define (%find-project! a)
  (unless (%agent-project a)
    (let ([shown (project a)])
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (let-values ([(found worktree) (project-of (%agent-folder a))])
                (for-each
                  (lambda (m)
                    (unless (%agent-project m)
                      (%agent-project-set! m found)
                      (%agent-worktree-set! m worktree)))
                  (%family a))
                (when (memq a %agents)
                  (%save!)
                  (when (or worktree (not (string=? found shown))) (changed a))))))))))
  a)

(define (%add! a)
  (set! %agents
    (let insert ([agents %agents])
      (if (or (null? agents) (< (%agent-started a) (%agent-started (car agents))))
          (cons a agents)
          (cons (car agents) (insert (cdr agents))))))
  a)

(define (%restore!)
  (for-each
    (lambda (e)
      (if (vector-ref (car e) 14)
          (%set-statuses! (%find-project! (%add! (%kept->agent (car e) #f))))
          (set! %untold (append %untold (list (cons (car e) (+ (cdr e) 1)))))))
    (filter (lambda (e) (< (cdr e) %most-starts-untold)) (%kept))))

;;; Changes

(define (%set-statuses! root)
  (for-each (lambda (a) (%agent-status-set! a (%status-now a))) (%family root)))

;; starting and unknown say that nothing is known, so an agent that comes
;; back after a restart as it was is no news.
;; repeated holds the statuses to tell of though the agent had them, since
;; it asks more or ended once more.
(define (%settle! root repeated)
  (%set-statuses! root)
  (let ([old (%agent-known root)] [new (%agent-status root)])
    (for-each
      (lambda (a)
        (unless (or (%status? a (status-name starting) (status-name unknown)) (eq? (%agent-status a) (%agent-known a)))
          (%agent-known-set! a (%agent-status a))
          (%agent-known-at-set! a (%now))))
      (%family root))
    (%save!)
    (when (or (not (eq? (%agent-known root) old)) (memq new repeated))
      (status-changed root old new))
    (changed root)))

(define (%remove! root)
  (set! %agents (remq root %agents))
  (%set-statuses! root)
  (%save!)
  (when (%agent-known root)
    (status-changed root (%agent-known root) #f))
  (changed root))

;; A turn that ended just as the agent started is news.
(define (%new-agent source-name key parent f)
  (let* ([started (or (%facts-started f) (%now))] [seen (- started 1)])
    (%make-agent source-name key parent started (%facts-folder f) (and parent (%agent-project parent)) (and parent (%agent-worktree parent))
                 #f #f f '() '() #f #f (if parent 0 seen) #f #f #f (%now) (status-name starting))))

(define (%failure? c) (not (or (cancelled? c) (warning-only? c))))

(define (%says-nothing? f)
  (and (memq (%facts-activity f) (list (activity starting) (activity unknown))) (null? (%facts-questions f))))

(define (%take! a f heard)
  (%agent-facts-set! a f)
  (when (%agent-gone? a)
    (%agent-gone?-set! a #f)
    (%agent-ended-by-user?-set! a #f))
  (when (%facts-title f) (%agent-program-title-set! a (%facts-title f)))
  (when (%facts-turn f) (%agent-turn-set! a (%facts-turn f)))
  (when (%facts-notification f) (%agent-notification-set! a (%facts-notification f)))
  (let* ([says-more? (not (%says-nothing? f))] [asks-more? (and says-more? (%take-questions! a f heard))]
         [below-asks-more?
          (and (or says-more? (pair? (%facts-subagents f))) (%take-subagents! a (%facts-subagents f) heard))])
    (or asks-more? below-asks-more?)))

(define (%take-questions! a f heard)
  (let ([before (%agent-asked a)]
        [asked (map (lambda (q) (or (%asked-of a q) (%make-asked (%question-id q) heard #f #f))) (%facts-questions f))])
    (%agent-asked-set! a asked)
    (exists (lambda (e) (not (memq e before))) asked)))

(define (%take-subagents! a subagents heard)
  (let ([left (make-hashtable equal-hash equal?)] [asks-more? #f])
    (for-each (lambda (c) (hashtable-set! left (%agent-key c) c)) (%agent-children a))
    (let ([told (map (lambda (s)
                       (let ([c (or (hashtable-ref left (car s) #f) (%new-agent (%agent-source-name a) (car s) a (cdr s)))])
                         (hashtable-delete! left (car s))
                         (when (%take! c (cdr s) heard) (set! asks-more? #t))
                         c))
                     subagents)])
      (%agent-children-set! a
        (append told (%mark-gone! (filter (lambda (c) (hashtable-contains? left (%agent-key c))) (%agent-children a)))))
      asks-more?)))

(define (%mark-gone! agents)
  (filter
    (lambda (a)
      (%agent-gone?-set! a #t)
      (%agent-asked-set! a '())
      (%agent-children-set! a (%mark-gone! (%agent-children a)))
      (or (%unseen-turn a (outcome finished) (outcome failed)) (%unopened-failure? a) (pair? (%agent-children a))))
    agents))

(define (%turn-time a) (let ([t (%agent-turn a)]) (if t (%turn-ended t) 0)))

(define (%notification-moment a) (let ([n (%agent-notification a)]) (if n (%notification-time n) 0)))

(define (%find-or-restore! source-name key)
  (or (%with-key source-name key)
      (let ([a (%take-untold! source-name key)]) (and a (%add! a)))))

(define (tell! source key f)
  (%check-source 'agents:tell! source)
  (%check-key 'agents:tell! key)
  (unless (facts? f)
    (assertion-violation 'agents:tell! "not agents:facts" f))
  (let* ([name (%source-name source)] [known (%with-key name key)])
    (unless (and known (not (%agent-gone? known)) (%same-facts? (%agent-facts known) f))
      (let* ([a (or (%find-or-restore! name key) (%find-project! (%add! (%new-agent name key #f f))))]
             [turn-before (%turn-time a)] [notification-before (%notification-moment a)] [asks-more? (%take! a f (%moment!))])
        (%settle! a
          (append (if asks-more? (list (status-name waiting)) '())
                  (if (and (> (%turn-time a) turn-before) (%unseen-turn a (outcome finished) (outcome failed))) (list (status-name failed) (status-name finished)) '())
                  (if (> (%notification-moment a) notification-before) (list (status-name notified)) '())))))
    (void)))

;; The answers are left out, since a source makes them again each time; a
;; question's id tells it from another.
(define (%same-facts? a b)
  (define (same? part) (equal? (part a) (part b)))
  (define (question-parts f) (map (lambda (q) (list (%question-id q) (%question-text q))) (%facts-questions f)))
  (define (turn-parts f)
    (let ([t (%facts-turn f)]) (and t (list (turn-outcome t) (%turn-ended t) (turn-message t)))))
  (define (notification-parts f)
    (let ([n (%facts-notification f)]) (and n (cons (%notification-time n) (%notification-message n)))))
  (and (eq? (%facts-activity a) (%facts-activity b)) (eq? (%facts-buffer a) (%facts-buffer b))
       (eq? (%facts-stoppable? a) (%facts-stoppable? b)) (eq? (%facts-endable? a) (%facts-endable? b))
       (for-all same? (list %facts-doing %facts-title %facts-program %facts-folder question-parts turn-parts notification-parts))
       (let ([below-a (%facts-subagents a)] [below-b (%facts-subagents b)])
         (and (fx= (length below-a) (length below-b))
              (for-all (lambda (s t) (and (equal? (car s) (car t)) (%same-facts? (cdr s) (cdr t)))) below-a below-b)))))

(define gone!
  (case-lambda
    [(source key) (gone! source key #f)]
    [(source key turn)
     (%check-source 'agents:gone! source)
     (unless (or (not turn) (turn? turn))
       (assertion-violation 'agents:gone! "neither an agents:turn nor #f" turn))
     (let ([a (%find-or-restore! (%source-name source) key)])
       (when (and a (not (%agent-gone? a)))
         (when turn (%agent-turn-set! a turn))
         (when (%agent-ended-by-user? a) (%see-ends! a) (for-each %see-own! (%below a)))
         (if (null? (%mark-gone! (list a)))
             (%remove! a)
             (%settle! a '()))))]))

(define (rekey! source key new)
  (%check-source 'agents:rekey! source)
  (%check-key 'agents:rekey! new)
  (let ([a (%with-key (%source-name source) key)])
    (when (and a (not (equal? key new)))
      (when (%with-key (%source-name source) new)
        (assertion-violation 'agents:rekey! "another agent has this key" new))
      (%agent-key-set! a new)
      (%save!)
      (changed a))))

;;; What the user has seen

(define (%news? root)
  (exists (lambda (a) (or (%unseen-turn a (outcome finished) (outcome failed)) (%unseen-notification a))) (%family root)))

;; A cancelled turn is no news, but one looked at covers those before it,
;; to which a conversation may go back.
(define (%see-ends! root)
  (%agent-seen-set! root
    (fold-left (lambda (newest a) (max newest (%turn-time a) (%notification-moment a))) (%agent-seen root) (%family root))))

;; Whether A had an end of its own that was not seen before.
(define (%see-own! a)
  (let ([news? (or (%unopened-failure? a) (and (%unseen-turn a (outcome finished) (outcome failed)) #t))])
    (%agent-seen-set! a (max (%agent-seen a) (%turn-time a)))
    news?))

;; Only what was on the screen counts as seen: nothing of its agent's.
(define (%see-alone! a)
  (when (%see-own! a)
    (%settle! (%root a) '())))

(define (%look-at! questions)
  (for-each (lambda (o) (%asked-looked-set! (%pending-asked o) (%moment!))) questions))

;; Runs at every command in an agent's window, so it saves only a change.
(define (mark-seen! a)
  (%check 'agents:mark-seen! a)
  (let* ([root (%root a)] [opened? (and (%agent-parent a) (%see-own! a))] [news? (or (%news? root) opened?)] [seen-before (%agent-seen root)]
         [new-questions (remp %looked (%open-questions root))])
    (%look-at! new-questions)
    (%see-ends! root)
    (cond
      [(%agent-gone? root) (when (memq root %agents) (%remove! root))]
      [news?
       (%drop-gone-below! root)
       (%settle! root '())]
      [(or (pair? new-questions) (> (%agent-seen root) seen-before)) (%save!)])
    (void)))

(define (%drop-gone-below! a)
  (%agent-children-set! a
    (remp (lambda (c) (and (%agent-gone? c) (not (%unopened-failure? c)))) (%agent-children a)))
  (for-each %drop-gone-below! (%agent-children a)))

;;; In words

(define (%count n) (if (= n 1) "1 subagent" (format "~a subagents" n)))

(define (%failed-below a) (%lowest-below a (lambda (c) (%ended-unseen? c (outcome failed)))))

(define (%waiting-text a)
  (let-values ([(q asker) (first-question a)])
    (let ([n (length (%open-questions a))] [own? (eq? asker a)])
      (string-append
        (cond
          [(%question-sign-in? q) (if own? "Needs you to sign in" (string-append (title asker) " needs you to sign in"))]
          [own? "Asks"]
          [else (string-append (title asker) " asks")])
        (if (> n 1) (format " (1 of ~a)" n) "")))))

(define (%finished-text a)
  (let ([failed (%failed-below a)])
    (cond
      [(not (%ended a (outcome finished)))
       (if (pair? failed)
           (string-append (%count (length failed)) " failed")
           (string-append (%count (length (%unseen-below a))) " finished"))]
      [(pair? failed) (string-append "Finished, " (%count (length failed)) " failed")]
      [else "Finished"])))

(define (%working-text a)
  (let ([busy (length (%lowest-below a %working?))])
    (cond
      [(not (%working? a)) (string-append (%count busy) " working")]
      [(> busy 0) (string-append "Working, with " (%count busy))]
      [else "Working"])))

(define (status-text a)
  (%check 'agents:status-text a)
  (case (%agent-status a)
    [(waiting) (%waiting-text a)]
    [(failed) "Failed"]
    [(notified) (if (%notification-message (%agent-notification a)) "Notified you" "Rang the bell")]
    [(finished) (%finished-text a)]
    [(working) (%working-text a)]
    [(starting) "Starting"]
    [(unknown) "Tells no state"]
    [(stopped) "Stopped"]
    [else (if (%agent-gone? a) "Ended" "Idle")]))

(define (%turn-text a) (let ([t (%agent-turn a)]) (and t (turn-message t))))

(define (detail a)
  (%check 'agents:detail a)
  (case (%agent-status a)
    [(waiting) (let-values ([(q asker) (first-question a)]) (%question-text q))]
    [(working) (and (%working? a) (%facts-doing (%agent-facts a)))]
    [(notified) (%notification-message (%agent-notification a))]
    [(finished)
     (if (%ended a (outcome finished))
         (%turn-text a)
         (let ([failed (%failed-below a)]) (title (%last-ended (if (pair? failed) failed (%unseen-below a))))))]
    [(failed idle) (%turn-text a)]
    [(stopped) (%facts-doing (%agent-facts a))]
    [else #f]))

(define (description a)
  (%check 'agents:description a)
  (let ([more (detail a)])
    (if more (string-append (status-text a) ": " more) (status-text a))))

(define (age-text a)
  (%check 'agents:age-text a)
  (let ([minutes (quotient (max 0 (- (%now) (%since a))) 60000)])
    (cond
      [(< minutes 1) "now"]
      [(< minutes 60) (format "~am" minutes)]
      [(< minutes 1440) (format "~ah" (quotient minutes 60))]
      [else (format "~ad" (quotient minutes 1440))])))

;;; Commands

(define (%reporting default thunk)
  (guard (c [(%failure? c) (report c) default])
    (thunk)))

(define (%found) (exists (lambda (entry) (%reporting #f entry)) (hooks:entries finders)))

(define (here) (or (%found) (error 'agents:here "No agent here")))

(modes:define-minor-mode agent-here?
  "Whether an agent is at point in the current view, or in its buffer."
  (state () (and (%found) #t)))

(define (%in-current-buffer)
  (let* ([b (buffers:current)] [there (if b (in-buffer b) '())])
    (and (pair? there) (car there))))

(define (%clause a clause)
  (let ([s (hashtable-ref %sources (%agent-source-name a) #f)])
    (and s (clause s))))

(define (%busy? a) (%status? a (status-name working) (status-name waiting)))

(define (stoppable? a)
  (%check 'agents:stoppable? a)
  (and (not (%agent-parent a)) (%working? a) (%facts-stoppable? (%agent-facts a)) (%clause a %source-stop) #t))

(define (endable? a)
  (%check 'agents:endable? a)
  (and (not (%agent-parent a)) (or (%agent-gone? a) (and (%facts-endable? (%agent-facts a)) (%clause a %source-end))) #t))

(define (%procedure-for who a clause what)
  (when (%agent-parent a)
    (error who (format "~a is a subagent; Tuna can ~a only its agent, ~a" (title a) what (title (%root a)))))
  (or (%clause a clause)
      (error who (format "Tuna cannot ~a ~a" what (title a)))))

(commands:define-command (open [a (here)])
  "Shows A in your window, a subagent in its agent's when it cannot be shown alone; when nothing is left of it, says how it ended."
  (%check 'agents:open a)
  (let* ([root (%root a)]
         ;; A question is shown and answered in its agent's place, so one
         ;; that waits is opened there.
         [open-subagent (and (%agent-parent a) (not (%status? a (status-name waiting))) (%clause root %source-open-subagent))])
    (if (and open-subagent (open-subagent (%agent-key root) (cddr (id a))))
        (%see-alone! a)
        (let ([open (%clause root %source-open)])
          (unless (and open (open (%agent-key root)))
            (ask:message (string-append (title root) ": " (description root))))
          (mark-seen! a)))))

(commands:define-command (stop [a (here)])
  "Stops what A does; it then waits for your next message."
  (%check 'agents:stop a)
  (let ([stop (%procedure-for 'agents:stop a %source-stop "stop")])
    (unless (%working? a)
      (error 'agents:stop
        (string-append (title a) (if (%busy? a) " does not work itself, and Tuna cannot stop its subagents" " is not working"))))
    (stop (%agent-key a))))

(define (%confirm-end? a)
  (or (not (%busy? a))
      (ask:y-or-n? (string-append (title a) (if (%status? a (status-name waiting)) " waits for you" " is working") "; end it? "))))

(define (%check-listed who a)
  (unless (exists (lambda (root) (memq a (%family root))) %agents)
    (error who (string-append (title a) " has ended"))))

;; It may end by itself while the user is asked.
(define (%ask-and-end! a)
  (let ([end (%procedure-for 'agents:end a %source-end "end")])
    (when (%confirm-end? a)
      (if (%agent-gone? a)
          (mark-seen! a)
          (%end! a end)))))

(commands:define-command (end [a (here)])
  "Ends A, asking first while it works or waits for you; one that has ended leaves."
  (%check 'agents:end a)
  (%check-listed 'agents:end a)
  (if (or (%agent-parent a) (not (%agent-gone? a))) (%ask-and-end! a) (mark-seen! a)))

;; A source may pause until its program has ended, which leaves the winder
;; too.
(define (%end! a end)
  (let ([ended? #f] [task (current-task)])
    (%agent-ended-by-user?-set! a #t)
    (dynamic-wind
      void
      (lambda () (end (%agent-key a)) (set! ended? #t))
      (lambda ()
        (unless (or ended? (and task (memq (task-state task) '(paused woken))))
          (%agent-ended-by-user?-set! a #f))))))

(define (%last-news root)
  (fold-left
    (lambda (last a)
      (let ([t (%agent-turn a)] [n (%agent-notification a)])
        (max last (if (and t (not (eq? (turn-outcome t) (outcome cancelled)))) (%turn-ended t) 0) (if n (%notification-time n) 0))))
    0 (%family root)))

(commands:define-command (set-aside [a (here)])
  "Takes A from those that need you until it asks something else, or puts it back; one that ended counts as seen, one you have seen is marked again."
  (%check 'agents:set-aside a)
  (%check-listed 'agents:set-aside a)
  (let ([root (%root a)])
    (cond
      [(%status? root (status-name waiting))
       (let ([aside? (not (aside? root))])
         (for-each (lambda (o) (%asked-aside?-set! (%pending-asked o) aside?)) (%open-questions root)))
       (%settle! root '())]
      [(%status? root (status-name failed) (status-name notified) (status-name finished)) (mark-seen! root)]
      [(and (%status? root (status-name idle) (status-name stopped)) (> (%last-news root) (%agent-started root)))
       (%agent-seen-set! root (- (%last-news root) 1))
       (%settle! root '())]
      [else (error 'agents:set-aside (string-append (title root) " asks nothing and has finished nothing"))])))

(define (%read-name a)
  (%check 'agents:rename a)
  (%check-listed 'agents:rename a)
  (ask:line (string-append "Rename " (title a) " to: ") (title a)))

(commands:define-command (rename [(a name) (let ([a (here)]) (values a (%read-name a)))])
  "Gives A the name NAME, which stays whatever its program calls it; an empty name gives it its program's title again."
  (%check 'agents:rename a)
  (unless (string? name)
    (assertion-violation 'agents:rename "not a string" name))
  (%check-listed 'agents:rename a)
  (%agent-name-set! a (%first-line name))
  (%settle! (%root a) '()))

(commands:define-command (answer [a (here)])
  "Shows what A asks with its answers and gives the one you choose; opens A when no key can answer it."
  (%check 'agents:answer a)
  (let*-values ([(root) (%root a)] [(q asker) (first-question a)] [(answer) (%clause root %source-answer)])
    (unless q
      (error 'agents:answer (string-append (title a) " asks nothing")))
    (if (and answer (pair? (%question-answers q)))
        (answer (%agent-key root) (%question-id q)
          (ask:multiple-choice (string-append (title asker) " asks: " (%question-text q) " ") (%question-answers q)))
        (open root))))

(define (%last-look root) (apply max (map (lambda (o) (or (%looked o) 0)) (%open-questions root))))

(define (%new-question? root)
  (exists (lambda (o) (not (or (%aside-question? o) (%looked o)))) (%open-questions root)))

(define (%to-visit)
  (let*-values ([(waiting others) (partition (lambda (a) (%status? a (status-name waiting))) (that-need-you))]
                [(new left) (partition %new-question? waiting)])
    (append new others (that-finished) (%by %last-look left))))

;; Its questions count as looked at last, so the command goes round those
;; that were left unanswered.
(define (%visit! a)
  (%reporting #f
    (lambda ()
      (open a)
      (%look-at! (%open-questions a))
      (%save!)
      #t)))

(commands:define-command (next)
  "Opens the agent that has waited for you longest, then those that failed, then those that finished, then those you left unanswered."
  (let* ([current (%in-current-buffer)] [others (remq current (%to-visit))])
    (cond
      [(pair? others) (exists %visit! others) (void)]
      [(and current (needs-you? current))
       (open current)
       (ask:message "No other agent needs you")]
      [else (ask:message "No agent needs you")])))

(define (start-choices folder)
  (unless (%absolute? folder)
    (assertion-violation 'agents:start-choices "not an absolute path" folder))
  (apply append (map (lambda (entry) (%reporting '() (lambda () (entry folder)))) (hooks:entries starters))))

(define (%folder-here)
  (let ([a (%found)])
    (if a
        (folder a)
        (let* ([folder (files:directory (buffers:current))] [p (projects:find folder)])
          (if p (projects:root p) folder)))))

(commands:define-command (start [folder (%folder-here)])
  "Reads which agent to start and starts it in FOLDER."
  (let ([choices (start-choices folder)])
    (when (null? choices)
      (error 'agents:start "No plugin that starts agents is loaded"))
    ((if (null? (cdr choices))
         (cdar choices)
         (ask:choice (format "Start in ~a: " (files:abbreviated-path folder)) choices)))))

(hooks:add! finders %in-current-buffer 50)

(keys:bind! action-keymap "RET" open)
(keys:bind! action-keymap "a" answer)
(keys:bind! action-keymap "k" stop)
(keys:bind! action-keymap "K" end)
(keys:bind! action-keymap "s" set-aside)
(keys:bind! action-keymap "r" rename)
(keys:bind! keys:global "C-x a" next)

(%restore!)

(for-each (lambda (command) (tables:set! commands:command-modes command (list agent-here?)))
  (list answer end open rename set-aside stop))
(tables:set! commands:command-modes start #t)
