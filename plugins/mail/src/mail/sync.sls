#!tuna
(import (mail store) (processes) (timers) (options) (scopes) (hooks) (ask) (buffers) (document))

(define %self (current-owner))

(define %timer #f)

;; A scope's local value of the interval starts no timer: the timer
;; follows the setting.
(define (%interval-changed value)
  (unless (scopes:current)
    (when %timer
      (timers:cancel! %timer)
      (set! %timer #f))
    (when value
      (set! %timer (call-as-owner %self (lambda () (timers:run-after 0 (lambda () (%start! #t)) value)))))))

(options:define-option command '("mbsync" "--all") (lambda (v) (or (not v) (processes:command-line? v)))
  "The sync program and its arguments, run with no shell, or #f for a run that only indexes.")

(options:define-option interval #f (lambda (v) (or (not v) (and (real? v) (positive? v) (not (infinite? v)))))
  "Seconds between syncs while Tuna runs, or #f for none; setting a number starts a sync at once."
  %interval-changed)

(hooks:define-hook started "Called with no arguments when a sync starts.")

(hooks:define-hook finished "Called with a sync's result once its index has ended.")

(define-record-type (%result %make-result result?)
  (sealed #t)
  (fields status added message ended))

(define (%check-result who v) (unless (result? v) (assertion-violation who "not a sync result" v)))

(define (result-status r) (%check-result 'mail/sync:result-status r) (%result-status r))
(define (result-added r) (%check-result 'mail/sync:result-added r) (%result-added r))
(define (result-message r) (%check-result 'mail/sync:result-message r) (%result-message r))
(define (result-ended r) (%check-result 'mail/sync:result-ended r) (%result-ended r))

(define %running #f)
(define %finisher #f)
(define %process #f)
(define %stopped #f)
(define %last #f)

;; A stop skips the handler that ends a run, so a run whose finishing
;; task has ended is over.
(define (running?)
  (and %running (not (and %finisher (eq? (task-state %finisher) 'done)))))

(define (last-result) %last)

(define %log-name "*mail-sync*")

(define (%log-buffer)
  (or (buffers:find %log-name)
      (let ([b (buffers:make %log-name "")])
        (buffers:set-read-only! b #t)
        b)))

;; A text buffer's document is its root node, whose opening and closing
;; take a position each, so its text lies between them.
(define (%log-end b) (fx- (document:length (buffers:document b)) 1))

(define (%log! text)
  (let* ([b (%log-buffer)] [at (%log-end b)])
    (buffers:splice! b at at (document:from-datum text))))

(define (%begin-log! line)
  (let ([b (%log-buffer)])
    (buffers:splice! b 1 (%log-end b) (document:from-datum ""))
    (%log! (string-append (if line (%join line " ") "notmuch new") "\n"))))

;; isync writes its notices to standard error too, with no common prefix
;; for its warnings, so only a notice is passed over.
(define (%failure-line error-text)
  (find (lambda (line)
          (and (not (string=? (%trim line) ""))
               (not (%contains? (string-downcase line) "notice:"))))
        (%lines error-text)))

(define (%start! quiet?)
  (if (running?)
      (unless quiet? (ask:message "Mail is already syncing"))
      (let ([line (command)])
        (%begin-log! line)
        (set! %running #t)
        (set! %finisher #f)
        (set! %stopped #f)
        (set! %process #f)
        (unless quiet? (ask:message "Syncing mail…"))
        (started)
        (cond
          [(not line) (%finish-later quiet? #f)]
          [(not (processes:program-path (car line)))
           (let ([failure (format "could not start ~a" (car line))])
             (%log! (string-append failure "\n"))
             (%finish-later quiet? failure))]
          [else
           (let* ([errors '()]
                  [process
                   (call-as-owner %self
                     (lambda ()
                       (processes:start (car line) (cdr line)
                         (processes:text-receiver (lambda (text end) (unless (eof-object? text) (%log! text))))
                         (lambda (status) (%program-ended quiet? line status (apply string-append (reverse errors))))
                         (processes:options [query-on-exit #f])
                         (processes:text-receiver
                           (lambda (text end)
                             (unless (eof-object? text)
                               (set! errors (cons text errors))
                               (%log! text)))))))])
             (set! %process process)
             (processes:close-input! process))]))))

(define (%program-ended quiet? line status error-text)
  (set! %process #f)
  (%log! (format "~a ~a\n" (car line) (if (condition? status) "could not start" (processes:status-text status))))
  (%finish-later quiet?
    (cond
      [%stopped #f]
      [(eqv? status 0) #f]
      [(condition? status) (format "could not start ~a" (car line))]
      [else (or (%failure-line error-text) (format "~a ~a" (car line) (processes:status-text status)))])))

(define (%finish-later quiet? failure)
  (set! %finisher (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%finish! quiet? failure)))))))

;; The index runs after a failed or stopped sync too, so what arrived is
;; searchable, as mu4e indexes after a failed update.
(define (%finish! quiet? failure)
  (guard (c [else (set! %running #f) (raise c)])
    (let* ([index-failure #f]
           [added (guard (c [(error? c)
                             (set! index-failure (if (message-condition? c) (condition-message c) "the index failed"))
                             0])
                    (mail/store:index!))]
           [status (cond [failure 'failed] [%stopped 'stopped] [index-failure 'failed] [else 'ok])]
           [message (or failure index-failure)]
           [new (if (> added 0) (format "; ~a new" added) "")])
      (%log! (if index-failure (format "notmuch new: ~a\n" index-failure) (format "notmuch new: ~a new\n" added)))
      (case status
        [(failed) (ask:message (format "Mail sync failed: ~a~a" message new))]
        [(stopped) (ask:message (format "Mail sync stopped~a" new))]
        [else
         (cond
           [(> added 0) (ask:message (format "Mail synced: ~a new" added))]
           [(not quiet?) (ask:message "Mail synced: no new mail")])])
      (let ([result (%make-result status added message (time-second (current-time)))])
        (set! %last result)
        (set! %running #f)
        (finished result)))))

(define (run) (%start! #f))

(define (stop)
  (cond
    [(not (running?)) (ask:message "Mail is not syncing")]
    [%process
     (set! %stopped #t)
     (processes:stop! %process)]
    [else (ask:message "Mail is indexing; it ends by itself")]))

(define (%join strings separator)
  (if (null? strings)
      ""
      (apply string-append (car strings) (map (lambda (s) (string-append separator s)) (cdr strings)))))

(define (%trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) #t] [else (loop (fx+ i 1))]))))

(define (%lines s)
  (let loop ([start 0] [i 0] [lines '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx= start i) lines (cons (substring s start i) lines)))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) lines))]
      [else (loop start (fx+ i 1) lines)])))
