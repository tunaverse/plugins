#!tuna
(plugin terminal-agents)
(import (agents) (agents looking) (terminal) (paths) (jobs) (processes) (layout) (buffers) (ask) (saved) (hooks) (tables) (timers)
        (terminal-agents shell-line))

(define %self (current-owner))

;;; The programs that are agents

(define-record-type (%program %make-program program?)
  (sealed #t)
  (fields title stop title-of))

(define-syntax program
  (lambda (x)
    (define names '(stop title-of))
    (syntax-case x ()
      [(_ title [name value] ...)
       (for-all identifier? #'(name ...))
       (begin
         (let check ([clauses #'(name ...)] [seen '()])
           (unless (null? clauses)
             (let ([name (syntax->datum (car clauses))])
               (unless (memq name names)
                 (syntax-violation 'terminal-agents:program "unknown clause" x (car clauses)))
               (when (memq name seen)
                 (syntax-violation 'terminal-agents:program "clause given twice" x (car clauses)))
               (check (cdr clauses) (cons name seen)))))
         (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
           (with-syntax ([(argument ...)
                          (let ([given (map cons (syntax->datum #'(name ...)) #'(temporary ...))])
                            (map (lambda (name) (cond [(assq name given) => cdr] [else #'#f])) names))])
             #'(let* ([temporary value] ...) (%checked-program title argument ...)))))]
      [_ (syntax-violation 'terminal-agents:program "expected (terminal-agents:program title [stop keys] [title-of procedure])" x)])))

(define (%checked-program title stop title-of)
  (unless (and (string? title) (not (string=? title "")))
    (assertion-violation 'terminal-agents:program "not a title" title))
  (unless (or (not stop) (string? stop))
    (assertion-violation 'terminal-agents:program "neither the text a key sends nor #f" stop))
  (unless (or (not title-of) (procedure? title-of))
    (assertion-violation 'terminal-agents:program "neither a procedure nor #f" title-of))
  (%make-program title stop title-of))

(tables:define-table programs
  "The programs in terminals that are agents: maps each name one reports as its app, or is started by, to a terminal-agents:program.")

(define (%entry name) (tables:ref programs name #f))

(define (%same-program? a b)
  (let ([a (%entry a)] [b (%entry b)]) (and a b (string=? (%program-title a) (%program-title b)))))

;;; Titles

(define (%prefix? part s)
  (let ([n (string-length part)]) (and (fx<= n (string-length s)) (string=? (substring s 0 n) part))))

(define (%suffix? part s)
  (let ([n (string-length s)] [k (string-length part)]) (and (fx<= k n) (string=? (substring s (fx- n k) n) part))))

(define (%from s i) (substring s i (string-length s)))

(define (%after-a-space s)
  (let loop ([i 0])
    (cond [(fx= i (string-length s)) s] [(char-whitespace? (string-ref s i)) (%from s (fx+ i 1))] [else (loop (fx+ i 1))])))

;; Many programs draw a mark or a spinner before the title, which changes
;; while they work.
(define (%without-mark title)
  (let ([n (string-length title)])
    (let loop ([i 0])
      (cond
        [(or (fx= i n) (char-alphabetic? (string-ref title i)) (char-numeric? (string-ref title i))) title]
        [(char-whitespace? (string-ref title i)) (%from title (fx+ i 1))]
        [else (loop (fx+ i 1))]))))

(define (%plain-title title folder) (%without-mark title))

(define (%claude-title title folder)
  (let ([title (%without-mark title)]) (and (not (string=? title "Claude Code")) title)))

(define (%folder-name folder)
  (path-last (if (%suffix? "/" folder) (substring folder 0 (fx- (string-length folder) 1)) folder)))

(define (pi-title title folder)
  (unless (string? title)
    (assertion-violation 'terminal-agents:pi-title "not a string" title))
  (unless (string? folder)
    (assertion-violation 'terminal-agents:pi-title "not a string" folder))
  (let* ([title (if (%prefix? "π - " title) (%from title 4) title)]
         [name (%folder-name folder)] [end (string-append " - " name)])
    (cond
      [(string=? title name) #f]
      [(%suffix? end title) (substring title 0 (fx- (string-length title) (string-length end)))]
      [else title])))

;; Fish sets a title of its own as a command starts: the host in brackets
;; over ssh, the command's first 20 characters and the folder.
(define %shown-by-fish 20)

;; At times fish shows the folder alone, its parents shortened, while a
;; job it brought back already runs.
(define (%shows-folder? title folder)
  (or (string=? title "~")
      (and (or (%prefix? "~/" title) (%prefix? "/" title)) (string=? (path-last title) (%folder-name folder)))))

(define (%of-the-shell? title folder lines)
  (let ([title (if (%prefix? "[" title) (%after-a-space title) title)])
    (or (terminal-agents/shell-line:starts-with-setting? title)
        (%shows-folder? title folder)
        (exists (lambda (line)
                  (let* ([n (string-length line)] [shown (if (fx> n %shown-by-fish) (substring line 0 %shown-by-fish) line)])
                    (and (fx> n 0) (or (string=? title shown) (%prefix? (string-append shown " ") title)))))
          lines))))

(define (%failure? c) (not (or (cancelled? c) (warning-only? c))))

(define (%read-title b p)
  (guard (c [(%failure? c) (report c) #f])
    (let ([title ((or (%program-title-of p) %plain-title) (terminal:title b) (terminal:directory b))])
      (unless (or (not title) (string? title))
        (assertion-violation 'terminal-agents:programs "a title-of procedure returned neither a string nor #f" title))
      (and title (not (string=? title "")) (not (string-ci=? title (%program-title p))) title))))

;; Its program's title, and the computer it runs on when that is another.
(define (%program-of b p)
  (let ([computer (paths:computer-name (terminal:directory b))])
    (if computer (string-append (%program-title p) " on " computer) (%program-title p))))

;; Agents that name nothing are told apart as their windows are.
(define (%numbered p b)
  (let* ([name (buffers:name b)] [n (string-length name)])
    (let loop ([i (fx- n 1)])
      (cond
        [(or (fx< i 0) (not (%suffix? ">" name))) (%program-of b p)]
        [(char=? (string-ref name i) #\<) (string-append (%program-of b p) " " (substring name (fx+ i 1) (fx- n 1)))]
        [else (loop (fx- i 1))]))))

;;; The commands of each terminal

(define (%nanoseconds time) (+ (* 1000000000 (time-second time)) (time-nanosecond time)))

(define (%time nanoseconds) (make-time 'time-utc (mod nanoseconds 1000000000) (div nanoseconds 1000000000)))

(define (%now) (%nanoseconds (current-time 'time-utc)))

(define-enumeration %return (from-stop after-restart) %returns)

;; A command a shell runs, or a terminal's own program. programs are the
;; names of what line runs. Both are #f in a shell that tells no commands.
;; line may hold a secret, so it is not saved, and is the first program
;; after a restart. Only what was reported since began, in nanoseconds,
;; speaks for the job. key and name, one of programs', are #f while it is
;; no agent. title-time is that of the last title read. number is the
;; shell's own, once stopped, or #f. returned is the %return that brought
;; it back until it reports again. silence is the timer that waits for more
;; of a program that took its reports back, then #t.
(define-record-type (%job %make-job %job?)
  (sealed #t)
  (fields line programs (mutable began) (mutable key) (mutable name) (mutable title) (mutable title-time)
          (mutable reported?) (mutable busy?) (mutable number) (mutable returned) (mutable notification) (mutable silence)))

(define (%new-job line began)
  (%make-job line (and line (terminal-agents/shell-line:programs line)) began #f #f #f #f #f #f #f #f #f #f))

;; stopped holds the jobs C-z stopped, the last one first. numbers-known?
;; is whether the numbers the shell gives its jobs are. marked is when the
;; shell's last mark was taken, and time what terminal:command-time gave
;; last.
(define-record-type (%shell %make-shell %shell?)
  (sealed #t)
  (fields id (mutable job) (mutable stopped) (mutable numbers-known?) (mutable marked) (mutable time)))

(define %shells (make-weak-eq-hashtable))

(define (%string-or-false? v) (or (not v) (string? v)))

(define (%integer? v) (and (integer? v) (exact? v)))

(define (%integer-or-false? v) (or (not v) (%integer? v)))

(define (%kept-job? v)
  (and (vector? v) (fx= (vector-length v) 9)
       (let-values ([(programs began key name title title-time reported? busy? number) (apply values (vector->list v))])
         (and (or (not programs) (and (list? programs) (for-all string? programs))) (%integer? began)
              (or (not key) (and (list? key) (fx= (length key) 2))) (%string-or-false? name) (%string-or-false? title)
              (%integer-or-false? title-time) (boolean? reported?) (boolean? busy?) (%integer-or-false? number)))))

(define (%kept-shell? v)
  (and (vector? v) (fx= (vector-length v) 4)
       (let-values ([(id job stopped numbers-known?) (apply values (vector->list v))])
         (and (string? id) (or (not job) (%kept-job? job)) (list? stopped) (for-all %kept-job? stopped) (boolean? numbers-known?)))))

(saved:define-saved %kept '() (lambda (v) (and (list? v) (for-all %kept-shell? v))))

(define (%job->kept j)
  (vector (%job-programs j) (%job-began j) (%job-key j) (%job-name j) (%job-title j) (%job-title-time j) (%job-reported? j)
          (%job-busy? j) (%job-number j)))

(define (%kept->job v returned)
  (let-values ([(programs began key name title title-time reported? busy? number) (apply values (vector->list v))])
    (%make-job (and programs (if (null? programs) "" (car programs))) programs began key name title title-time reported? busy?
      number returned #f #f)))

(define (%shell->kept s)
  (vector (%shell-id s) (let ([j (%shell-job s)]) (and j (%job-key j) (%job->kept j))) (map %job->kept (%shell-stopped s))
          (%shell-numbers-known? s)))

(define (%kept-id e) (vector-ref e 0))
(define (%kept-current e) (vector-ref e 1))
(define (%kept-stopped e) (vector-ref e 2))
(define (%kept-numbers-known? e) (vector-ref e 3))

(define %unreturned (%kept))

(define (%save!)
  (let ([kept (append
                (filter (lambda (e) (or (%kept-current e) (pair? (%kept-stopped e)) (not (%kept-numbers-known? e))))
                  (map %shell->kept
                       (list-sort (lambda (a b) (string<? (%shell-id a) (%shell-id b))) (vector->list (hashtable-values %shells)))))
                %unreturned)])
    (unless (equal? kept (%kept))
      (saved:set! %kept kept))))

(define (%take-kept! id)
  (let ([e (find (lambda (e) (string=? (%kept-id e) id)) %unreturned)])
    (cond
      [e
       (set! %unreturned (remq e %unreturned))
       (%make-shell id (and (%kept-current e) (%kept->job (%kept-current e) (%return after-restart)))
         (map (lambda (v) (%kept->job v #f)) (%kept-stopped e)) (%kept-numbers-known? e) (%now) #f)]
      [else (%make-shell id #f '() #t (%now) #f)])))

(define (%shell-of b) (hashtable-ref %shells b #f))

;;; What a job's program reports

;; One piece of output can end a command and hold what the next one says,
;; while the end is still to be taken.
(define (%said-by? b j time)
  (let ([running (terminal:command-time b)] [began (%job-began j)] [said (%nanoseconds time)])
    (and (>= said began)
         (or (not running) (<= (%nanoseconds running) began) (< said (%nanoseconds running))))))

(define (%reports-of b j) (filter (lambda (r) (%said-by? b j (terminal:report-since r))) (terminal:reports b)))

(define (%root reports) (find (lambda (r) (not (terminal:report-id r))) reports))

(define (%reported-name b reports)
  (define (name r)
    (let ([app (terminal:report-app b r)]) (and app (%entry app) app)))
  (let ([root (%root reports)])
    (or (and root (name root)) (exists name reports))))

(define (%name-in j) (exists (lambda (name) (and (%entry name) name)) (or (%job-programs j) '())))

(define (%name-of b j reports)
  (let ([in-line (%name-in j)] [name (%job-name j)])
    (or (%reported-name b reports)
        (and name (%entry name)
             (or in-line (pair? reports) (%job-returned j) (and (%job-line j) (not (eq? (%job-silence j) #t))))
             name)
        in-line)))

(define (%activity r)
  (case (terminal:report-state r)
    [(working blocked) (agents:activity working)]
    [else (agents:activity idle)]))

(define (%doing r) (and (eq? (terminal:report-state r) 'working) (terminal:report-message r)))

;; The protocol has a program say idle when its work was cancelled.
(define (%turn r)
  (case (terminal:report-state r)
    [(done) (agents:turn (agents:outcome finished) (terminal:report-since r) (terminal:report-message r))]
    [(error) (agents:turn (agents:outcome failed) (terminal:report-since r) (terminal:report-message r))]
    [(idle) (agents:turn (agents:outcome cancelled) (terminal:report-since r))]
    [else #f]))

(define (%questions r)
  (if (eq? (terminal:report-state r) 'blocked)
      (list ((if (eq? (terminal:report-kind r) 'auth) agents:sign-in agents:question)
             (list (or (terminal:report-id r) "") (%nanoseconds (terminal:report-since r)))
             (terminal:report-message r)))
      '()))

(define (%id-above id ids)
  (let loop ([i (fx- (string-length id) 1)])
    (cond
      [(fx< i 0) #f]
      [(and (char=? (string-ref id i) #\/) (hashtable-contains? ids (substring id 0 i))) (substring id 0 i)]
      [else (loop (fx- i 1))])))

(define (%subagents b reports program)
  (let ([ids (make-hashtable string-hash string=?)] [below (make-hashtable equal-hash equal?)]
        [children (list-sort (lambda (a b) (string>? (terminal:report-id a) (terminal:report-id b))) (filter terminal:report-id reports))])
    (for-each (lambda (r) (hashtable-set! ids (terminal:report-id r) #t)) children)
    (for-each
      (lambda (r) (hashtable-update! below (%id-above (terminal:report-id r) ids) (lambda (rs) (cons r rs)) '()))
      children)
    (let facts-below ([id #f])
      (map (lambda (r)
             (let ([app (terminal:report-app b r)])
               (cons (terminal:report-id r)
                 (agents:facts
                   [title (or (terminal:report-title r) (path-last (terminal:report-id r)))]
                   [program (cond [(and app (%entry app)) => %program-title] [else (or app program)])]
                   [folder (terminal:directory b)]
                   [activity (%activity r)]
                   [doing (%doing r)]
                   [questions (%questions r)]
                   [turn (%turn r)]
                   [subagents (facts-below (terminal:report-id r))]))))
           (hashtable-ref below id '())))))

(define (%take-title! b s j p)
  (let* ([time (terminal:title-time b)] [at (and time (%nanoseconds time))])
    (when (and time (not (eqv? at (%job-title-time j))) (%said-by? b j time))
      (%job-title-time-set! j at)
      (unless (%of-the-shell? (terminal:title b) (terminal:directory b)
                (filter values (cons* (terminal:command b) (%job-line j) (if (%placeholder? j) (map %job-line (%shell-stopped s)) '()))))
        (let ([title (%read-title b p)]) (when title (%job-title-set! j title)))))))

(define (%tell-job! b j reports activity)
  (let ([p (%entry (%job-name j))] [root (%root reports)])
    (when p
      (%job-busy?-set! j (exists (lambda (r) (eq? (%activity r) (agents:activity working))) reports))
      (agents:tell! %source (%job-key j)
        (agents:facts
          [title (or (%job-title j) (%numbered p b))]
          [program (%program-of b p)]
          [folder (terminal:directory b)]
          [started (%time (%job-began j))]
          [activity activity]
          [doing (if (eq? activity (agents:activity stopped)) "out of reach until fg in its shell" (and root (%doing root)))]
          [stoppable? (and root (eq? (terminal:report-state root) 'working) (%program-stop p) #t)]
          [endable? (not (eq? activity (agents:activity stopped)))]
          [questions (if root (%questions root) '())]
          [turn (and root (%turn root))]
          [notification (and (not (%job-reported? j)) (%job-notification j))]
          [subagents (%subagents b reports (%program-title p))]
          [buffer b])))))

;; A program may report of its subagents alone, as Codex does for the
;; questions of its start.
(define (%activity-in reports)
  (let ([root (%root reports)])
    (cond
      [root (%activity root)]
      [(pair? reports) (agents:activity idle)]
      [else (agents:activity unknown)])))

;;; Which job is which agent

(define %latest-number 0)

(define (%new-key s)
  (set! %latest-number (max (div (%now) 1000000) (+ %latest-number 1)))
  (list (%shell-id s) %latest-number))

;; Pi takes its reports back before it stops or ends, and only then does
;; the shell say which it was. In a script or over ssh nobody does.
(define %longest-silence 1)

(define (%end-silence! j)
  (let ([silence (%job-silence j)])
    (when (timers:timer? silence) (timers:cancel! silence))
    (%job-silence-set! j #f)))

(define (%note-silence! b j reports)
  (cond
    [(pair? reports) (%end-silence! j)]
    [(and (%job-key j) (%job-line j) (not (%job-returned j)) (not (%job-silence j)))
     (%job-silence-set! j
       (call-as-owner %self
         (lambda ()
           (timers:run-after %longest-silence
             (lambda ()
               (%job-silence-set! j #t)
               (when (buffers:live? b) (%look! b)))))))]))

(define (%leave! j turn)
  (let ([key (%job-key j)])
    (%end-silence! j)
    (%job-key-set! j #f)
    (%job-name-set! j #f)
    (%job-title-set! j #f)
    (%job-reported?-set! j #f)
    (%job-notification-set! j #f)
    (when key (agents:gone! %source key turn))))

;; A job that fg brought back stands for one of the stopped ones until it
;; is known which. Its line stays fg's.
(define (%placeholder? j) (and (%job-line j) (terminal-agents/shell-line:job-brought-back (%job-line j)) #t))

(define (%of-program? name) (lambda (j) (and (%job-name j) (%same-program? name (%job-name j)))))

(define (%the-only jobs) (and (pair? jobs) (null? (cdr jobs)) (car jobs)))

;; What a program reports tells whether the job taken for the one brought
;; back was the right one. Of several agents of one program none is
;; taken, since the wrong one would get the other's name and end.
(define (%right-a-guess! b s reports)
  (let* ([j (%shell-job s)] [reported (and (eq? (%job-returned j) (%return from-stop)) (%reported-name b reports))]
         [others (if (and reported (not ((%of-program? reported) j))) (filter (%of-program? reported) (%shell-stopped s)) '())])
    (when (pair? others)
      (let ([right (or (%the-only others) (if (%placeholder? j) j (%new-job "fg" (%job-began j))))])
        (%job-began-set! right (%job-began j))
        (%job-returned-set! right (%return from-stop))
        (%shell-job-set! s right)
        (unless (%placeholder? j)
          (%job-returned-set! j #f)
          (%shell-stopped-set! s (cons j (%shell-stopped s)))
          (when (%job-key j) (%tell-job! b j '() (agents:activity stopped))))
        (%shell-stopped-set! s (remq right (%shell-stopped s)))))))

(define (%identify! b s reports)
  (%right-a-guess! b s reports)
  (%note-silence! b (%shell-job s) reports)
  (let* ([j (%shell-job s)] [name (%name-of b j reports)])
    (when (and (%job-name j) (or (not name) (and (%job-reported? j) (not (%same-program? name (%job-name j))))))
      (%leave! j #f))
    (when (and name (not (%job-key j))) (%job-key-set! j (%new-key s)))
    (%job-name-set! j name)
    (when name (%take-title! b s j (%entry name)))
    (when (pair? reports)
      (%job-reported?-set! j #t)
      (%job-returned-set! j #f))
    (unless (or name (%job-line j)) (%shell-job-set! s #f))))

(define (%tell! b s)
  (when (%shell-job s)
    (let ([reports (%reports-of b (%shell-job s))])
      (%identify! b s reports)
      (let ([j (%shell-job s)])
        (when (and j (%job-key j)) (%tell-job! b j reports (%activity-in reports))))))
  (%save!))

;; Runs once a batch's output is applied, when what the terminal says and
;; the marks taken agree. A command begun just before a crash has another
;; time after it.
(define (%look! b)
  (let ([s (%shell-of b)])
    (when s
      (let ([time (terminal:command-time b)] [j (%shell-job s)])
        (%shell-time-set! s time)
        (cond
          [(and time j) (%job-began-set! j (%nanoseconds time))]
          [time (%shell-job-set! s (%new-job (terminal:command b) (%nanoseconds time)))]
          [(and (not j) (not (terminal:tells-commands? b)) (pair? (terminal:reports b))) (%shell-job-set! s (%new-job #f 0))])
        (%tell! b s)))))

;;; A shell's marks

(define (%signal code)
  (cond [(fx< code 0) (fx- code)] [(fx> code 128) (fx- code 128)] [else #f]))

;; SIGTTOU, SIGTTIN, SIGSTOP and SIGTSTP, which have other numbers on
;; Linux than on macOS; none of the six ends a program.
(define (%stopped? code) (and (fixnum? code) (fx> code 128) (memv (%signal code) '(17 18 19 20 21 22)) #t))

;; Closing its terminal, C-c and a plain kill are how a user ends a
;; program.
(define (%failed? status)
  (or (condition? status)
      (and (fixnum? status) (not (fx= status 0)) (not (memv (%signal status) '(1 2 15))))))

;; When fg finds no job, the shell ends it with 1, fish with 2, and the
;; program, which had ended before, says nothing.
(define (%last-turn j reports status)
  (let ([root (%root reports)])
    (and (%failed? status)
         (not (and root (eq? (terminal:report-state root) 'error)))
         (not (and (memv status '(1 2)) (%job-reported? j) (eq? (%job-returned j) (%return from-stop))))
         (agents:turn (agents:outcome failed) (current-time 'time-utc) (processes:status-text status)))))

(define (%end-job! b s status)
  (when (%shell-job s)
    (let ([reports (%reports-of b (%shell-job s))])
      (%identify! b s reports)
      (let ([j (%shell-job s)])
        (%shell-job-set! s #f)
        (when (and j (%job-key j))
          (let ([turn (%last-turn j reports status)])
            (when (and (not turn) (pair? reports)) (%tell-job! b j reports (%activity-in reports)))
            (%leave! j turn)))))))

;; The agent it stands for is still among the stopped ones.
(define (%unresolved? s j)
  (and (%placeholder? j)
       (exists (if (%job-name j) (%of-program? (%job-name j)) %job-key) (%shell-stopped s))))

(define (%stop-job! b s)
  (when (%shell-job s)
    (let ([reports (%reports-of b (%shell-job s))])
      (%identify! b s reports)
      (let ([j (%shell-job s)])
        (%shell-job-set! s #f)
        (when j
          (%end-silence! j)
          (%job-returned-set! j #f)
          (if (%unresolved? s j)
              (%leave! j #f)
              (unless (%job-number j) (%job-number-set! j (%next-number b s))))
          (%shell-stopped-set! s (cons j (%shell-stopped s)))
          (when (%job-key j) (%tell-job! b j reports (agents:activity stopped))))))))

;; Bash numbers a job above every other, zsh takes the lowest number free,
;; and fish's fg takes none.
(define (%next-number b s)
  (let ([used (filter values (map %job-number (%shell-stopped s)))] [shell (path-last (car (processes:command-line (terminal:process b))))])
    (cond
      [(string=? shell "bash") (fx+ 1 (fold-left fxmax 0 used))]
      [(string=? shell "zsh") (let loop ([n 1]) (if (memv n used) (loop (fx+ n 1)) n))]
      [else #f])))

(define (%job-meant spec s)
  (let ([name (if (%prefix? "%" spec) (%from spec 1) spec)] [stopped (%shell-stopped s)])
    (cond
      [(null? stopped) #f]
      [(member name '("" "+" "%")) (car stopped)]
      [(string=? name "-") (and (pair? (cdr stopped)) (cadr stopped))]
      [(string->number name)
       => (lambda (n) (and (%shell-numbers-known? s) (find (lambda (j) (eqv? n (%job-number j))) stopped)))]
      [else (%the-only (filter (lambda (j) (%prefix? name (or (%job-line j) ""))) stopped))])))

;; A command that has ended by the time its mark is taken has no time of
;; its own left; what was reported since the mark before it is its own.
(define (%job-begun b s line)
  (let* ([time (and (equal? (terminal:command b) line) (terminal:command-time b))]
         [began (if time (%nanoseconds time) (%shell-marked s))] [spec (terminal-agents/shell-line:job-brought-back line)]
         [j (and spec (%job-meant spec s))] [job (or j (%new-job line began))])
    (when j
      (%shell-stopped-set! s (remq j (%shell-stopped s)))
      (%job-began-set! j began))
    (when spec (%job-returned-set! job (%return from-stop)))
    (when (terminal-agents/shell-line:hides-jobs? line) (%shell-numbers-known?-set! s #f))
    job))

;; Fish ends a job that C-z stopped with 0, and its integration marks the
;; stop after that, so what ended with 0 is over at the shell's next mark.
(define (%marked b mark status line)
  (let ([s (%shell-of b)])
    (when (and s (memq mark '(command-start command-end prompt)) (terminal:shell? b))
      (case mark
        [(command-start)
         (%end-job! b s #f)
         (%shell-job-set! s (%job-begun b s (or line "")))
         (%tell! b s)]
        [(command-end)
         (cond
           [(%stopped? status) (%stop-job! b s)]
           [(not (eqv? status 0)) (%end-job! b s status)])]
        [(prompt) (%end-job! b s #f)])
      (%shell-marked-set! s (%now))
      (%save!))))

;;; A terminal's start and end

;; The terminals whose computers have yet to say what became of their
;; programs, each with its program's id. Their agents stay as they were.
(define %awaited (make-weak-eq-hashtable))

(define (%awaited? id) (exists (lambda (awaited) (string=? id awaited)) (vector->list (hashtable-values %awaited))))

(define (%awaited-buffer id)
  (find (lambda (b) (equal? id (hashtable-ref %awaited b #f))) (vector->list (hashtable-keys %awaited))))

;; Its program may have ended by the time this runs, and terminal:exited
;; is still to say how.
(define (%started b)
  (hashtable-delete! %awaited b)
  (let ([s (%take-kept! (processes:id (terminal:process b)))])
    (hashtable-set! %shells b s)
    (for-each (lambda (j) (when (%job-key j) (%tell-job! b j '() (agents:activity stopped)))) (%shell-stopped s))
    (%look! b)))

(define (%forget! b s)
  (for-each (lambda (j) (%leave! j #f)) (append (if (%shell-job s) (list (%shell-job s)) '()) (%shell-stopped s)))
  (hashtable-delete! %shells b)
  (%save!))

(define (%exited b status)
  (let ([s (%shell-of b)])
    (when s
      (%end-job! b s status)
      (%forget! b s))
    (%lose-awaited! b #t)))

(define (%killed b)
  (let ([s (%shell-of b)])
    (when s (%forget! b s))
    (%lose-awaited! b #f)))

;; SAID? says that its end is told.
(define (%lose-kept! e said?)
  (for-each
    (lambda (v) (when v (%leave! (%kept->job v #f)
                          (and said? (eq? v (%kept-current e)) (%job-busy? (%kept->job v #f))
                               (agents:turn (agents:outcome failed) (current-time 'time-utc) "its terminal ended while no Tuna ran")))))
    (cons (%kept-current e) (%kept-stopped e))))

(define (%tell-awaited! e)
  (let ([b (%awaited-buffer (%kept-id e))])
    (define (tell! v activity) (when (and v (vector-ref v 2)) (%tell-job! b (%kept->job v #f) '() activity)))
    (tell! (%kept-current e) (agents:activity unknown))
    (for-each (lambda (v) (tell! v (agents:activity stopped))) (%kept-stopped e))))

(define (%lose-awaited! b said?)
  (let* ([id (hashtable-ref %awaited b #f)] [e (and id (find (lambda (e) (string=? (%kept-id e) id)) %unreturned))])
    (hashtable-delete! %awaited b)
    (when e
      (set! %unreturned (remq e %unreturned))
      (%lose-kept! e said?)
      (%save!))))

;; A program whose holder went too, as at a reboot, has nobody to say so.
(define (%restored)
  (for-each
    (lambda (b)
      (when (and (terminal:terminal? b) (not (terminal:process b)) (terminal:program-id b))
        (hashtable-set! %awaited b (terminal:program-id b))))
    (buffers:all))
  (let-values ([(awaited lost) (partition (lambda (e) (%awaited? (%kept-id e))) %unreturned)])
    (set! %unreturned awaited)
    (for-each %tell-awaited! awaited)
    (for-each (lambda (e) (%lose-kept! e #t)) lost)
    (%save!)))

;;; What waits for the end of the batch

(define %changed '())

(define (%note-change b) (unless (memq b %changed) (set! %changed (cons b %changed))))

(define (%look-at-changed!)
  (unless (null? %changed)
    (let ([changed %changed])
      (set! %changed '())
      (for-each
        (lambda (b) (when (buffers:live? b) (guard (c [(%failure? c) (report c)]) (%look! b))))
        changed))))

(define (%screen-changed b)
  (let ([s (%shell-of b)])
    (when (and s (not (eq? (terminal:command-time b) (%shell-time s)))) (%look! b))))

(define (%noticed! b message)
  (let* ([s (%shell-of b)] [j (and s (%shell-job s))])
    (when (and j (%job-key j))
      (%job-notification-set! j (agents:notification (current-time 'time-utc) message))
      (%note-change b))))

(define (%rang b) (%noticed! b #f))

(define (%notified b title body) (%noticed! b (if (string=? body "") title body)))

;;; The source

(define (%find-shell key)
  (let-values ([(buffers shells) (hashtable-entries %shells)])
    (let loop ([i 0])
      (cond
        [(fx= i (vector-length buffers)) (values #f #f)]
        [(string=? (%shell-id (vector-ref shells i)) (car key)) (values (vector-ref buffers i) (vector-ref shells i))]
        [else (loop (fx+ i 1))]))))

(define (%open key)
  (let*-values ([(b s) (%find-shell key)] [(a) (agents:agent %source key)]
                [(shown) (or (and a (agents:buffer a)) b (%awaited-buffer (car key)))])
    (and shown
         (begin
           (layout:switch-to-buffer shown)
           #t))))

(define (%with-key? key) (lambda (j) (and j (equal? (%job-key j) key))))

(define (%stop key)
  (let-values ([(b s) (%find-shell key)])
    (unless (and s ((%with-key? key) (%shell-job s)))
      (error 'agents:stop "Its program has ended"))
    (let* ([j (%shell-job s)] [p (%entry (%job-name j))] [root (%root (%reports-of b j))])
      (cond
        [(not (and root (eq? (terminal:report-state root) 'working)))
         (error 'agents:stop "Its program does not say that it works itself; open it to stop it")]
        [(not (and p (%program-stop p)))
         (error 'agents:stop "Tuna does not know the key that stops this program; open it to stop it")]
        [else (terminal:send! b (%program-stop p))]))))

(define (%end key)
  (let ([b (%awaited-buffer (car key))])
    (when b
      (error 'agents:end (string-append "Not done: " (paths:computer-name (terminal:directory b)) " has not answered yet"))))
  (let*-values ([(b s) (%find-shell key)] [(stopped) (and s (find (%with-key? key) (%shell-stopped s)))])
    (cond
      [stopped (%take-off-the-list! s stopped)]
      [(not (and s ((%with-key? key) (%shell-job s)))) (error 'agents:end "Its program has ended")]
      [(not (terminal:shell? b))
       (processes:stop! (terminal:process b))
       (when (jobs:computer-state (terminal:directory b))
         (ask:message (format "Not done yet: ~a does not answer; it ends once that does" (paths:computer-name (terminal:directory b)))))]
      [(not (processes:signal-foreground! (terminal:process b) (processes:signal term)))
       (error 'agents:end "Its program could not be reached; open it to end it")])))

;; Only its shell can reach a stopped job, and no shell says that one was
;; killed, so the agent may have ended long ago.
(define (%take-off-the-list! s j)
  (unless (ask:y-or-n? "Only its shell can end it, once fg brings it back; take it off the list? ")
    (raise (make-cancelled #f)))
  (unless (memq j (%shell-stopped s))
    (error 'agents:end "Its shell has brought it back"))
  (%leave! j #f)
  (%save!))

(agents:define-source %source (open %open) (stop %stop) (end %end))

;; What was last found on each other computer: its top folder and the
;; names.
(define %found (make-hashtable string-hash string=?))

(define (%look-there! computer names)
  (let ([found (fold-right (lambda (name path found) (if path (cons name found) found)) '() names (processes:program-path names computer))])
    (hashtable-set! %found computer found)
    found))

;; Asked for with no task to wait in, as by a list that is drawn, it goes
;; by what was found before, and asks for the next time.
(define (%startable folder names)
  (let* ([computer (paths:computer folder)] [known (hashtable-ref %found computer #f)])
    (cond
      [(string=? computer "/") (filter processes:program-path names)]
      [(current-task) (%look-there! computer names)]
      [known]
      [else
       (hashtable-set! %found computer '())
       (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%look-there! computer names)))))
       '()])))

(define (%start-choices folder)
  (let* ([entries (tables:entries programs)] [startable (%startable folder (map car entries))]
         [name (paths:computer-name folder)] [where (if name (string-append " in a terminal on " name) " in a terminal")])
    (let loop ([entries entries] [titles '()] [choices '()])
      (cond
        [(null? entries) (list-sort (lambda (a b) (string<? (car a) (car b))) choices)]
        [(or (member (%program-title (cdar entries)) titles) (not (member (caar entries) startable))) (loop (cdr entries) titles choices)]
        [else
         (let ([name (caar entries)] [title (%program-title (cdar entries))])
           (loop (cdr entries) (cons title titles)
             (cons (cons (string-append title where)
                         (lambda () (layout:switch-to-buffer (terminal:start (list name) (processes:options [directory folder])))))
                   choices)))]))))

(define %escape "\x1b;")

(tables:set! programs "claude" (program "Claude" [stop %escape] [title-of %claude-title]))
(tables:set! programs "claude-code" (program "Claude" [stop %escape] [title-of %claude-title]))
(tables:set! programs "pi" (program "Pi" [stop %escape] [title-of pi-title]))
(tables:set! programs "codex" (program "Codex" [stop %escape]))
(tables:set! programs "opencode" (program "opencode"))
(tables:set! programs "gemini" (program "Gemini"))
(tables:set! programs "amp" (program "Amp"))
(tables:set! programs "copilot" (program "Copilot"))
(tables:set! programs "cursor-agent" (program "Cursor"))
(tables:set! programs "aider" (program "Aider"))

(hooks:add! terminal:started %started)
(hooks:add! terminal:restored %restored)
(hooks:add! terminal:reports-changed %look!)
(hooks:add! terminal:screen-changed %screen-changed)
(hooks:add! terminal:semantic-prompt %marked)
(hooks:add! terminal:title-changed %note-change)
(hooks:add! terminal:bell %rang)
(hooks:add! terminal:notification %notified)
(hooks:add! terminal:exited %exited)
(hooks:add! buffers:killed %killed)
(hooks:add! agents:starters %start-choices)

(advice-add! batch-ended
  (lambda (ended)
    (guard (c [#t (report c)])
      (call-as-owner %self (lambda () (%look-at-changed!))))
    (ended)))

;; A terminal kept after its program has ended has nothing left to tell,
;; and a shell already running may have jobs that no mark told of.
(for-each
  (lambda (b)
    (let ([p (and (terminal:terminal? b) (terminal:process b))])
      (when (and p (not (processes:status p)))
        (%started b)
        (%shell-numbers-known?-set! (%shell-of b) #f))))
  (buffers:all))
