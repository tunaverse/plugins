#!tuna
(plugin runs)
(import (paths) (plugins) (jobs) (processes) (buffers) (document) (views) (layout) (ui) (modes) (keys) (commands) (faces) (ask) (files)
        (timers) (ansi-colors) (hooks) (options) (tables) (saved)
        (only (datetime) format-date-time instant->zoned-date-time make-instant local-time-zone))

(define %self (current-owner))

(options:define-option shell
  (processes:command-shell "/")
  (lambda (v) (and (list? v) (pair? v) (for-all string? v)))
  "The shell's program and its switches, which a command line follows as the last argument. A command line in a folder on another computer runs in that computer's shell, as runs:shell-in tells.")

(options:define-option environment '(("TERM" . "dumb") ("PAGER" . "")) processes:environment?
  "Variables a run's program gets over Tuna's environment: names and values, where #f removes a variable.")

(options:define-option colors? #t boolean?
  "Whether SGR sequences style a run's output; with #f they are removed and the text stays plain.")

(options:define-option follow-output? #f boolean?
  "Whether a run starts with its views' points at the end of its buffer, so they follow its output.")

(options:define-option always-stop? #f boolean?
  "Whether runs:start stops the going run in its buffer without asking.")

;; The shell a line runs in, which is one the user has on this computer.
(define (shell-in folder)
  (if (string=? (paths:computer folder) "/") (shell) (processes:command-shell folder)))

(hooks:define-hook started
  "Called with a run's buffer once its header is written and its program is starting.")

(hooks:define-hook output-written
  "Called with a run's buffer and the start and end of the text written, after each piece of output, with the buffer current.")

(hooks:define-hook ended
  "Called once per run with its buffer and its end: 0, stopped, an exit code, -n for signal n, or the condition that kept the program from starting or lost it from sight.")

(tables:define-table keymap "Keys in a run's buffer.")

(tables:define-table going-keymap "Clicks on runs:going.")

(hooks:define-hook mode-hook
  "Called in each buffer that turns on runs:mode or a mode derived from it.")

(modes:define-major-mode mode (parent modes:special) (lighter "Run") (keymap keymap) (hook mode-hook) (plugin-only #t))

(buffers:define-kind %output)

(buffers:define-layer %styles (priority 0))

(define %output-kind (buffers:kind-name (buffers:constructor-kind %output)))

(define (%runs-with change)
  (lambda (entries)
    (map (lambda (e) (let ([e (vector-copy e)]) (vector-set! e 3 (change (vector-ref e 3))) e)) entries)))

(saved:define-saved %runs '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e) (fx= (vector-length e) 8)
                         (string? (vector-ref e 0)) (string? (vector-ref e 1))
                         (or (string? (vector-ref e 2)) (processes:command-line? (vector-ref e 2)))
                         (string? (vector-ref e 3))
                         (or (not (vector-ref e 4)) (processes:environment? (vector-ref e 4)))
                         (boolean? (vector-ref e 5)) (symbol? (vector-ref e 6)) (real? (vector-ref e 7))))
                  v)))
  (%runs-with files:portable-path) (%runs-with files:expanded-path))

(define (%entry-name e) (vector-ref e 0))
(define (%entry-id e) (vector-ref e 1))
(define (%entry-command e) (vector-ref e 2))
(define (%entry-directory e) (vector-ref e 3))
(define (%entry-environment e) (vector-ref e 4))
(define (%entry-query-on-exit? e) (vector-ref e 5))
(define (%entry-mode e) (vector-ref e 6))
(define (%entry-started e) (vector-ref e 7))

(module %internals
  (check-main-thread check-command start-folder check-run-buffer run-of start-run! stop-run! run-process run-command quoted-line run-mode
   run-directory run-environment run-query-on-exit? run-end run-killed? going?
   forget-killed! end-words save-runs! remake-run! reattach-run! reattach-elsewhere! await-entries! entry-answered!
   going-buffers seconds-going)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define (check-command who command)
    (unless (cond
              [(string? command) (and (fx> (string-length command) 0) (processes:command-line? (list command)))]
              [else (processes:command-line? command)])
      (assertion-violation who "not a non-empty command line or list of strings, free of NUL characters" command)))

  (define-record-type run
    (sealed #t)
    (fields number (mutable process) command mode directory environment query-on-exit? started
            (mutable offset) (mutable end) (mutable ended-at) (mutable line-start) (mutable cr?)
            (mutable filter) (mutable stretches) (mutable killed?)
            ;; The id of the program while its computer has yet to answer,
            ;; and once an ended run was lost from sight, as it may go on.
            (mutable awaited)))

  (define runs (make-weak-eq-hashtable))

  (define last-number 0)

  (define (run-of b) (eq-hashtable-ref runs b #f))

  (define (check-run-buffer who b)
    (unless (buffers:buffer? b)
      (assertion-violation who "not a buffer" b))
    (or (run-of b) (assertion-violation who "the buffer shows no run" b)))

  (define (going? r) (not (run-end r)))

  (define (buffer-number b)
    (let ([doc (buffers:document b)])
      (and (fx> (document:length doc) 1)
           (let ([root (document:token doc 0)])
             (and (document:node? root) (eq? (document:node-kind root) %output-kind)
                  (document:node-attribute root 'run #f))))))

  (define (going-buffers)
    (let-values ([(bs rs) (hashtable-entries runs)])
      (map car
        (list-sort (lambda (a b) (fx> (run-number (cdr a)) (run-number (cdr b))))
                   (filter (lambda (e) (going? (cdr e))) (map cons (vector->list bs) (vector->list rs)))))))

  (define (seconds-going b) (- (now) (run-started (run-of b))))

  (define (now) (let ([t (current-time 'time-utc)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))

  (define (time-text seconds)
    (format-date-time "%Y-%m-%d %H:%M:%S"
      (instant->zoned-date-time (make-instant (exact (floor seconds)) 0) (local-time-zone))))

  (define (quoted-line command)
    (if (string? command)
        command
        (fold-left (lambda (line word) (string-append line " " (shell-quote-argument word)))
                   (shell-quote-argument (car command)) (cdr command))))

  (define (header r)
    (format "Run started at ~a in ~a\n\n~a\n" (time-text (run-started r))
            (files:abbreviated-path (run-directory r)) (quoted-line (run-command r))))

  (define (end-words end)
    (if (eq? end 'stopped) "stopped" (processes:status-text end)))

  (define (end-message end)
    (if (message-condition? end) (condition-message end) "unknown failure"))

  (define (footer r)
    (let* ([end (run-end r)] [words (end-words end)] [at (time-text (run-ended-at r))])
      (values
        (cond
          [(eqv? end 0)
           (format "Run ~a at ~a, after ~,2f s" words at (- (run-ended-at r) (run-started r)))]
          [(or (fixnum? end) (eq? end 'stopped)) (format "Run ~a at ~a" words at)]
          [else (string-append (format "Run ~a: ~a" words (end-message end))
                  (if (run-awaited r) "\nThe next start of Tuna asks again." ""))])
        words
        (cond [(eqv? end 0) faces:success] [(eq? end 'stopped) faces:warning] [else faces:error]))))

  (define (end-position b) (fx- (document:length (buffers:document b)) 1))

  (define (append-text! b text spans)
    (let ([at (end-position b)])
      (buffers:splice! b at at (document:from-datum text))
      (unless (null? spans)
        (buffers:set-spans! (buffers:layer b %styles) at (fx+ at (string-length text))
          (map (lambda (s) (list (fx+ at (car s)) (fx+ at (cadr s)) (caddr s))) spans)))))

  (define (ends-line? b)
    (let ([doc (buffers:document b)] [at (end-position b)])
      (or (fx<= at 1) (eqv? (document:token doc (fx- at 1)) #\newline))))

  (define (write-footer! b r)
    (let-values ([(text words face) (footer r)])
      (let ([lead (if (ends-line? b) "\n" "\n\n")])
        (append-text! b (string-append lead text "\n")
          (let ([start (fx+ (string-length lead) 4)])
            (list (list start (fx+ start (string-length words)) (list (cons 'face face)))))))))

  (define (make-run-buffer! name r text)
    (let ([b (buffers:make name (%output (list (cons 'run (run-number r))) text))])
      (buffers:set-silent! b #t)
      (buffers:set-read-only! b #t)
      b))

  ;; The current line's start is an anchor, so an output-written entry's
  ;; edit before it moves it.
  (define (write-stretches! b r stretches)
    (let* ([line-start (buffers:anchor-position (run-line-start r))]
           [end (end-position b)]
           [kept (fx- end line-start)]
           [old? #t] [cr? (run-cr? r)] [out '()] [out-length 0] [line-out-start 0])
      (define (truncate! n)
        (let loop ()
          (when (fx> out-length n)
            (let* ([seg (car out)] [len (string-length (car seg))] [before (fx- out-length len)])
              (if (fx< before n)
                  (begin
                    (set! out (cons (cons (substring (car seg) 0 (fx- n before)) (cdr seg)) (cdr out)))
                    (set! out-length n))
                  (begin
                    (set! out (cdr out))
                    (set! out-length before)
                    (loop)))))))
      (define (clear-line!)
        (when old? (set! kept 0))
        (truncate! line-out-start))
      (for-each
        (lambda (stretch)
          (let ([text (car stretch)] [value (cdr stretch)])
            (define (flush! from to)
              (when (fx< from to)
                (set! out (cons (cons (substring text from to) value) out))
                (set! out-length (fx+ out-length (fx- to from)))))
            (let ([n (string-length text)])
              (let loop ([i 0] [from 0])
                (if (fx= i n)
                    (flush! from n)
                    (let ([c (string-ref text i)])
                      (cond
                        [(char=? c #\return)
                         (flush! from i)
                         (set! cr? #t)
                         (loop (fx+ i 1) (fx+ i 1))]
                        [(char=? c #\backspace)
                         (flush! from i)
                         (cond
                           [(fx> out-length line-out-start) (truncate! (fx- out-length 1))]
                           [(and old? (fx> kept 0)) (set! kept (fx- kept 1))])
                         (loop (fx+ i 1) (fx+ i 1))]
                        [(char=? c #\newline)
                         (set! cr? #f)
                         (set! old? #f)
                         (set! line-out-start (fx+ out-length (fx- i from) 1))
                         (loop (fx+ i 1) from)]
                        [cr?
                         (set! cr? #f)
                         (clear-line!)
                         (loop (fx+ i 1) from)]
                        [else (loop (fx+ i 1) from)])))))))
        stretches)
      (run-cr?-set! r cr?)
      (let ([from (fx+ line-start kept)] [segments (reverse out)])
        (unless (and (fx= from end) (null? segments))
          (let ([text (apply string-append (map car segments))])
            (buffers:splice! b from end (document:from-datum text))
            (buffers:set-spans! (buffers:layer b %styles) from (fx+ from (string-length text))
              (if (buffers:with-buffer b (colors?))
                  (let loop ([segments segments] [at from] [spans '()])
                    (if (null? segments)
                        (reverse spans)
                        (let* ([seg (car segments)] [next (fx+ at (string-length (car seg)))])
                          (loop (cdr segments) next
                                (if (cdr seg) (cons (list at next (cdr seg)) spans) spans)))))
                  '()))
            (unless old?
              (buffers:set-anchor! (run-line-start r) (fx+ from line-out-start)))
            (buffers:with-buffer b (output-written b from (fx+ from (string-length text)))))))))

  (define (receive! b r text end)
    (when (and (going? r) (buffers:live? b) (eq? (run-of b) r))
      (run-stretches-set! r '())
      ((run-filter r) text)
      (run-offset-set! r end)
      (write-stretches! b r (reverse (run-stretches r)))))

  (define (new-filter r)
    (ansi-colors:filter (lambda (text value) (run-stretches-set! r (cons (cons text value) (run-stretches r))))))

  ;; Tuna's dynamic-wind runs its in with cancels held off, so the end, its
  ;; footer and the ended entries are never split by a cancel, nor a start
  ;; between the program and the run that records it.
  (define (hold-quits thunk)
    (let ([result #f])
      (dynamic-wind (lambda () (set! result (thunk))) void void)
      result))

  (define (end-run! b r end footer?)
    (hold-quits
      (lambda ()
        (when (going? r)
          (run-end-set! r end)
          (run-ended-at-set! r (now))
          (when (and footer? (buffers:live? b) (eq? (run-of b) r))
            (write-footer! b r))
          (save-runs!)
          (if (buffers:live? b)
              (buffers:with-buffer b (ended b end))
              (ended b end))))))

  ;; Whether END, of a program Tuna followed, says that it follows it no
  ;; more, and not that it ended.
  (define (out-of-sight? end) (and (jobs:unanswered? end) (not (processes:program-gone? end))))

  (define (program-ended! b r end)
    (let ([entry (and (out-of-sight? end) (entry-of b r))])
      (when entry
        (run-awaited-set! r (%entry-id entry))
        (await-entries! (list entry)))
      (end-run! b r end #t)))

  ;; Once the buffer of a run lost from sight is killed or shows another.
  ;; The program is left alone, since another Tuna may have it.
  (define (forget-lost! r)
    (when (and (run-awaited r) (not (going? r)))
      (set! awaited-entries (remp (lambda (e) (string=? (%entry-id e) (run-awaited r))) awaited-entries))
      (run-awaited-set! r #f)
      (save-runs!)))

  (define (stop-run! b r footer?)
    (cond
      [(run-process r) => processes:stop!]
      [(run-awaited r) => processes:stop-by-id!])
    (end-run! b r 'stopped footer?))

  (define (merged-environment given)
    (fold-left
      (lambda (acc change) (append (remp (lambda (e) (string=? (car e) (car change))) acc) (list change)))
      '() (append (environment) (or given '()))))

  (define (program-line command directory)
    (if (string? command) (append (shell-in directory) (list command)) command))

  ;; files:directory gives a run's folder to projects:find, which walks it
  ;; upward as text, so it is recorded absolute with no . or .. in it.
  (define (start-folder options)
    (files:expanded-path (or (processes:options-directory options) (current-directory))))

  ;; The program starts last, once its run and buffer exist, since its
  ;; output is delivered as soon as this task pauses, as a major-mode hook
  ;; may make it.
  (define (start-run! b name command directory options major-mode)
    (hold-quits
      (lambda ()
        (start-held! b name command directory options major-mode))))

  (define (start-held! b name command directory options major-mode)
    (let* ([given (processes:options-environment options)]
           [query? (processes:options-query-on-exit options)]
           [program-options (processes:options [directory directory] [environment (merged-environment given)]
                              [query-on-exit query?] [held (processes:held-mode drop)])])
      (set! last-number (fx+ last-number 1))
      (let* ([r (make-run last-number #f command major-mode directory given query? (now) 0 #f #f #f #f #f '() #f #f)]
             [b (prepared-buffer! b name r)])
        (when (going? r)
          (let* ([line (program-line command directory)]
                 [p (call-as-owner %self
                      (lambda ()
                        (processes:start (car line) (cdr line)
                          (receiver b r)
                          (lambda (status) (program-ended! b r status))
                          program-options)))])
            (run-process-set! r p)
            (processes:close-input! p)
            (processes:set-buffer! p b)
            (save-runs!)))
        b)))

  ;; A holder drops the oldest output it kept when Tuna is away for long.
  (define (receiver b r)
    (let ([last-end 0]
          [receive (processes:text-receiver (lambda (text end) (unless (eof-object? text) (receive! b r text end))))])
      (lambda (bytes end)
        (unless (eof-object? bytes)
          (when (> (- end (bytevector-length bytes)) last-end)
            (append-text! b
              (cond
                [(= last-end 0) "[Earlier output was not kept.]\n"]
                [else (string-append (if (ends-line? b) "" "\n") "[Some output here was not kept.]\n")])
              '())
            (run-line-start-set! r (buffers:anchor b (end-position b))))
          (set! last-end end))
        (receive bytes end))))

  (define (prepared-buffer! b name r)
    (when (and b (run-of b)) (forget-lost! (run-of b)))
    (let ([b (if b
                 (begin
                   (buffers:splice! b 0 (document:length (buffers:document b))
                     (document:from-datum (%output (list (cons 'run (run-number r))) (header r))))
                   (buffers:set-spans! (buffers:layer b %styles) 0 (document:length (buffers:document b)) '())
                   (buffers:set-read-only! b #t)
                   b)
                 (make-run-buffer! name r (header r)))])
      (run-line-start-set! r (buffers:anchor b (end-position b)))
      (run-filter-set! r (new-filter r))
      (eq-hashtable-set! runs b r)
      (unless (eq? (modes:major-mode b) (run-mode r))
        (modes:set-major-mode (run-mode r) b))
      b))

  ;; What the next Tuna needs to find the going run R of B, or #f when it
  ;; could not.
  (define (entry-of b r)
    (and (going? r) (run-process r) (processes:held? (run-process r)) (buffers:live? b)
         (vector (buffers:name b) (processes:id (run-process r)) (run-command r) (run-directory r)
                 (run-environment r) (run-query-on-exit? r) (run-mode r) (run-started r))))

  (define (save-runs!)
    (saved:set! %runs
      (append awaited-entries
        (filter values
          (map (lambda (shown) (entry-of (car shown) (cdr shown)))
               (let-values ([(bs rs) (hashtable-entries runs)])
                 (map cons (vector->list bs) (vector->list rs))))))))

  ;; Those whose computers have yet to say whether they still run.
  (define awaited-entries '())
  (define (await-entries! entries) (set! awaited-entries (append awaited-entries entries)))
  (define (entry-answered! entry) (set! awaited-entries (remq entry awaited-entries)))

  ;; A run's mode may belong to a plugin no longer loaded.
  (define (remake-run! entry)
    (hold-quits
      (lambda ()
        (set! last-number (fx+ last-number 1))
        (let* ([kept-mode (let ([m (%entry-mode entry)]) (if (modes:derived? m mode) m mode))]
               [r (make-run last-number #f (%entry-command entry) kept-mode (%entry-directory entry)
                    (%entry-environment entry) (%entry-query-on-exit? entry) (%entry-started entry) 0 #f #f #f #f #f '() #f #f)])
          (cons (prepared-buffer! (buffers:find (%entry-name entry)) (%entry-name entry) r) r)))))

  (define (reattach-run! b r id)
    (let ([p (call-as-owner %self
               (lambda ()
                 (processes:reattach id (receiver b r) (lambda (status) (program-ended! b r status)) 0)))])
      (cond
        ;; Stopped, or its buffer killed, while its computer was asked.
        [(not (going? r)) (when p (processes:stop! p))]
        [p (run-process-set! r p)
           (processes:set-buffer! p b)]
        [else
         (run-end-set! r 'stopped)
         (buffers:kill! b)])
      p))

  ;; The run is shown at once, though its computer may be long in saying
  ;; what became of it.
  (define (reattach-elsewhere! entry)
    (let* ([remade (remake-run! entry)] [b (car remade)] [r (cdr remade)])
      (run-awaited-set! r (%entry-id entry))
      (buffers:with-buffer b (started b))
      (let ([p (guard (c [(not (cancelled? c))
                           (when (processes:program-gone? c) (run-awaited-set! r #f))
                           (end-run! b r c #t)
                           (raise c)])
                 (reattach-run! b r (%entry-id entry)))])
        (run-awaited-set! r #f)
        p)))

  (define (forget-killed! b)
    (let ([r (run-of b)])
      (when r
        (run-killed?-set! r #t)
        (forget-lost! r)
        (when (going? r) (stop-run! b r #f))
        (eq-hashtable-delete! runs b))))

  (define (last-line-start b)
    (let ([doc (buffers:document b)])
      (let loop ([p (end-position b)])
        (if (or (fx<= p 1) (eqv? (document:token doc (fx- p 1)) #\newline))
            p
            (loop (fx- p 1)))))))

(import %internals)

(define (shell-quote-argument argument)
  (unless (string? argument)
    (assertion-violation 'runs:shell-quote-argument "not a string" argument))
  (if (and (fx> (string-length argument) 0)
           (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c (string->list "_-./=:,+@%"))))
                    (string->list argument)))
      argument
      (let loop ([chars (string->list argument)] [acc '(#\')])
        (cond
          [(null? chars) (list->string (reverse (cons #\' acc)))]
          [(char=? (car chars) #\') (loop (cdr chars) (append (reverse (string->list "'\\''")) acc))]
          [else (loop (cdr chars) (cons (car chars) acc))]))))

(define (command-text command)
  (check-command 'runs:command-text command)
  (quoted-line command))

(define %no-options (processes:options))

(define (%start who name command options major-mode)
  (check-main-thread who)
  (unless (string? name)
    (assertion-violation who "not a string" name))
  (check-command who command)
  (unless (processes:options? options)
    (assertion-violation who "not processes:options" options))
  (when (or (processes:options-terminal options) (processes:options-separate-stderr options))
    (assertion-violation who "options other than a directory, an environment and query-on-exit" options))
  (unless (and (symbol? major-mode) (modes:derived? major-mode mode))
    (assertion-violation who "not a mode derived from runs:mode" major-mode))
  (let ([directory (start-folder options)])
    (let ([b (buffers:find name)])
      (when (and b (not (run-of b)))
        (assertion-violation who "a live buffer that shows no run has the name" name))
      (let ([r (and b (run-of b))])
        (when (and r (going? r))
          (unless (or (buffers:with-buffer b (always-stop?))
                      (ask:yes-or-no? (format "A run is going in ~a; stop it? " name)))
            (error who (format "~a still has a run going" name)))
          (let ([r (run-of b)])
            (when (and r (going? r) (buffers:live? b))
              (stop-run! b r #t))))))
    (let ([b (start-run! (buffers:find name) name command directory options major-mode)])
      (buffers:with-buffer b (started b))
      (let ([at (if (buffers:with-buffer b (follow-output?))
                    (fx- (document:length (buffers:document b)) 1)
                    1)])
        (for-each (lambda (v) (views:set-point! v at)) (views:showing b)))
      b)))

(define start
  (case-lambda
    [(name command) (start name command %no-options mode)]
    [(name command options) (start name command options mode)]
    [(name command options major-mode) (%start 'runs:start name command options major-mode)]))

(commands:define-command (stop [buffer (buffers:current)])
  "Stops the run in BUFFER, which ends stopped."
  (check-main-thread 'runs:stop)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'runs:stop "not a buffer" buffer))
  (let ([r (run-of buffer)])
    (unless r
      (error 'runs:stop (format "~a shows no run" (buffers:name buffer))))
    (unless (going? r)
      (error 'runs:stop (format "~a's run has ended" (buffers:name buffer))))
    (stop-run! buffer r #t)))

(define (status buffer)
  (run-end (check-run-buffer 'runs:status buffer)))

(define (command buffer)
  (run-command (check-run-buffer 'runs:command buffer)))

(define (process buffer)
  (let ([r (check-run-buffer 'runs:process buffer)])
    (and (going? r) (run-process r))))

(define (options buffer)
  (let ([r (check-run-buffer 'runs:options buffer)])
    (processes:options [directory (run-directory r)] [environment (run-environment r)]
                       [query-on-exit (run-query-on-exit? r)])))

(define (run-buffer? v)
  (and (buffers:buffer? v) (buffers:live? v) (run-of v) #t))

(commands:define-command (run-again [buffer (buffers:current)])
  "Starts BUFFER's command again in it, in its directory, environment and mode, as the user's run."
  (let ([r (check-run-buffer 'runs:run-again buffer)])
    (start (buffers:name buffer) (run-command r) (options buffer) (run-mode r))))

(define (%kill-query b)
  (let ([r (run-of b)])
    (or (not r) (not (going? r)) (not (run-query-on-exit? r))
        (ask:y-or-n? (format "A run is going in ~a; stop it and kill the buffer? " (buffers:name b))))))

(define (tell-end buffer end)
  (unless (run-killed? (check-run-buffer 'runs:tell-end buffer))
    (ask:message (string-append (buffers:name buffer) " " (end-words end)))))

;; What a clock shows, so the text keeps its width from one second to the
;; next.
(define (%clock-text seconds)
  (let* ([s (max 0 (exact (floor seconds)))] [h (quotient s 3600)] [m (quotient (remainder s 3600) 60)] [s (remainder s 60)])
    (if (> h 0) (format "~a:~2,'0d:~2,'0d" h m s) (format "~a:~2,'0d" m s))))

(define %ticking #f)

;; The timer's own batch draws the time again, which starts the next, so
;; it goes on only while the time is drawn.
(define (%tick-while-drawn! seconds)
  (unless %ticking
    (set! %ticking
      (call-as-owner %self
        (lambda () (timers:run-after (- 1 (- seconds (floor seconds))) (lambda () (set! %ticking #f))))))))

(define (show-going place)
  (let ([bs (going-buffers)])
    (cond
      [(null? bs) #f]
      [(pair? (cdr bs)) (format "~a running" (length bs))]
      [else
       (let ([seconds (seconds-going (car bs))])
         (%tick-while-drawn! seconds)
         (format "~a ~a" (buffers:name (car bs)) (%clock-text seconds)))])))

(ui:define-segment going (show show-going) (keymap going-keymap))

(commands:define-command (show-going-run)
  "Shows the newest going run that no view shows, or the newest."
  (let ([bs (going-buffers)])
    (when (null? bs) (error 'runs:show-going-run "No run is going"))
    (layout:display-buffer (or (find (lambda (b) (not (layout:find-view b))) bs) (car bs)))))

(define (%run-directory b)
  (let ([r (run-of b)])
    (and r (run-directory r))))

(define (%set-local-options)
  (options:set-local! views:point-after-insertion? #t buffers:revert-function run-again))

;; A run is made again once the configuration has loaded the plugins
;; whose modes runs use, which load after this body. As Emacs does not
;; run a compilation again, a run whose holder is gone is told and
;; forgotten.
(define (%restore!)
  (let-values ([(elsewhere here) (partition (lambda (entry) (char=? #\/ (string-ref (%entry-id entry) 0))) (%runs))])
    (await-entries! elsewhere)
    ;; By then the plugin that reaches the computers has loaded and has its
    ;; options, though the configuration paused on the way.
    (advice-add! plugins:configuration-loaded
      (lambda (next)
        (next)
        (call-as-owner %self
          (lambda () (for-each (lambda (entry) (spawn-task (lambda (restore) (%restore-elsewhere! entry)))) elsewhere)))))
    (spawn-task
      (lambda (restore)
        (let ([held (map processes:held-id (processes:held))])
          (for-each
            (lambda (entry)
              (guard (c [(not (cancelled? c)) (report c)])
                (let ([remade (and (member (%entry-id entry) held) (remake-run! entry))])
                  (cond
                    [(and remade (reattach-run! (car remade) (cdr remade) (%entry-id entry)))
                     (buffers:with-buffer (car remade) (started (car remade)))]
                    [else (%tell-gone entry)]))))
            here)
          (save-runs!))))))

(define (%tell-gone entry)
  (report-warning 'runs "the run in ~a ended while Tuna was away, and how it ended was not kept" (%entry-name entry)))

;; A run whose computer did not say what became of it is asked about again
;; at the next start.
(define (%restore-elsewhere! entry)
  (guard (c [(not (cancelled? c))
             (when (processes:program-gone? c) (entry-answered! entry))
             (report c)])
    (let ([p (reattach-elsewhere! entry)])
      (entry-answered! entry)
      (unless p (%tell-gone entry))))
  (save-runs!))

(hooks:add! mode-hook %set-local-options)
(hooks:add! ended tell-end)
(hooks:add! buffers:kill-queries %kill-query)
(hooks:add! buffers:killed forget-killed!)
(hooks:add! files:directory-finders %run-directory)
(keys:bind! keymap "C-c C-k" stop)
(keys:bind! going-keymap "<mouse-1>" show-going-run)
(keys:bind! going-keymap "<down-mouse-1>" keys:ignore)
(%restore!)
(tables:set! commands:command-modes run-again (list mode))
(tables:set! commands:command-modes show-going-run #t)
