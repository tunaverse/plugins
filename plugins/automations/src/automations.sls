#!tuna
(plugin automations)
(import (automations times) (automations runs) (commands) (hooks) (tables) (timers) (saved)
        (only (datetime) local-time-zone))

(define %self (current-owner))

(define %check-seconds 5)

;; A time found this long after it was due passed while no Tuna ran or
;; the computer slept, rather than between two checks.
(define %late-seconds 60)

(define %runs-kept 50)

(hooks:define-hook changed "Called after an automation or one of its runs changes.")

(tables:define-table actions "Maps the kind of an automation's action, a symbol, to an action made with automations:action.")

(define-record-type (%action %make-action %action?)
  (sealed #t)
  (fields check describe mark start resume stop))

(define (action check describe mark start resume stop)
  "Returns an action. CHECK takes the arguments after the kind and returns them as they are kept, raising on wrong ones; DESCRIBE takes them and returns a line for a list, MARK a warning for it or #f. START takes a run's id, the automation's name and the arguments, and tells how the run goes with automations:set-run-status!. RESUME takes the id and data of a run that was going when Tuna stopped, and returns #t when it follows that run again. STOP takes the id and data of a run that goes and ends it."
  (for-each (lambda (p) (unless (procedure? p) (assertion-violation 'automations:action "not a procedure" p)))
    (list check describe mark start resume stop))
  (%make-action check describe mark start resume stop))

(define-record-type (%automation %make-automation automation?)
  (sealed #t)
  (fields (immutable id automation-id) (immutable name automation-name) (immutable when automation-when)
          (immutable action automation-action) (immutable missed automation-missed) (immutable overlap automation-overlap)
          (immutable paused automation-paused?) (immutable next automation-next)))

(define (%automation->saved a)
  (list->vector (list (automation-id a) (automation-name a) (automation-when a) (automation-action a)
                      (automation-missed a) (automation-overlap a) (automation-paused? a) (automation-next a))))

(define (%saved->automation v) (apply %make-automation (vector->list v)))

(saved:define-saved %automations '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e) (fx= (vector-length e) 8)
                         (integer? (vector-ref e 0)) (string? (vector-ref e 1))
                         (string? (vector-ref e 2)) (automations/times:parse (vector-ref e 2))
                         (pair? (vector-ref e 3)) (symbol? (car (vector-ref e 3)))
                         (memq (vector-ref e 4) '(run-once skip)) (memq (vector-ref e 5) '(skip run-both))
                         (boolean? (vector-ref e 6))
                         (or (not (vector-ref e 7)) (integer? (vector-ref e 7)))))
           v))))

;; An id names one automation for good: code and forms that hold the id of
;; one removed must not find another.
(saved:define-saved %last-id 0 (lambda (v) (and (integer? v) (exact? v) (>= v 0))))

(define (all)
  "Returns the automations, oldest first."
  (map %saved->automation (%automations)))

(define (find-automation id)
  "Returns the automation whose id is ID, or #f."
  (find (lambda (a) (eqv? (automation-id a) id)) (all)))

(define (%existing who id)
  (or (find-automation id) (assertion-violation who "no automation has this id; (automations:all) lists them" id)))

(define (%keep! automations)
  (saved:set! %automations (map %automation->saved automations))
  (changed))

(define (%replace! a)
  (%keep! (map (lambda (b) (if (eqv? (automation-id b) (automation-id a)) a b)) (all))))

(define (%now) (time-second (current-time)))

(define (%action-of a) (tables:ref actions (car (automation-action a)) #f))

(define (describe-action a)
  "Returns what the automation A does, in a line, or why it cannot run."
  (let ([action (%action-of a)])
    (if action
        ((%action-describe action) (cdr (automation-action a)))
        (format "nothing loaded runs ~a actions" (car (automation-action a))))))

(define (action-mark a)
  "Returns the warning that a list shows beside the automation A, or #f."
  (let ([action (%action-of a)])
    (and action ((%action-mark action) (cdr (automation-action a))))))

(define (%checked-name who name)
  (unless (and (string? name) (> (string-length name) 0) (not (exists (lambda (c) (memv c '(#\newline #\return))) (string->list name))))
    (assertion-violation who "the name is not a string of one line with a character in it" name))
  name)

(define (%checked-schedule who text)
  (or (and (string? text) (automations/times:parse text))
      (assertion-violation who (string-append "When is not one of these forms: " automations/times:forms) text)))

(define (%first-time who when)
  (let* ([now (%now)] [first (automations/times:first-time (%checked-schedule who when) now (local-time-zone))])
    (unless (> first now)
      (assertion-violation who "that time has passed" when))
    first))

(define (%checked-action who value)
  (unless (and (list? value) (pair? value) (symbol? (car value)))
    (assertion-violation who "the action is not a list of its kind and arguments, as '(prompt \"Summarize my mail\" \"~/\" (agent pi)) or '(command calendar:calendar)" value))
  (let ([action (or (tables:ref actions (car value) #f)
                    (assertion-violation who (format "no action of this kind is loaded; the kinds are ~{~a~^, ~}" (map car (tables:entries actions))) (car value)))])
    (cons (car value) ((%action-check action) (cdr value)))))

(define (%checked-choice who key value choices)
  (unless (memq value choices)
    (assertion-violation who (format "~a is not one of ~{~a~^, ~}" key choices) value))
  value)

(define (%setting who a key value)
  (let-values ([(id name when action missed overlap paused next)
                (values (automation-id a) (automation-name a) (automation-when a) (automation-action a)
                        (automation-missed a) (automation-overlap a) (automation-paused? a) (automation-next a))])
    (case key
      [(name) (%make-automation id (%checked-name who value) when action missed overlap paused next)]
      [(when)
       (%make-automation id name value action missed overlap paused (%first-time who value))]
      [(action) (%make-automation id name when (%checked-action who value) missed overlap paused next)]
      [(missed) (%make-automation id name when action (%checked-choice who key value '(run-once skip)) overlap paused next)]
      [(overlap) (%make-automation id name when action missed (%checked-choice who key value '(skip run-both)) paused next)]
      [else (assertion-violation who "not a setting; the settings are name, when, action, missed and overlap" key)])))

(define (add! name when action . settings)
  "Saves an automation that does ACTION at the times of WHEN, and returns its id. NAME is a string of one line. WHEN is one of these forms: weekdays 9:00, daily 9:00, mon,thu 14:30, every 30 minutes, in 30 minutes, tomorrow 9:00, 2027-01-12 9:00; the last three run once. ACTION is '(prompt TEXT FOLDER (agent NAME)), a prompt to a new chat of an agent in FOLDER that can only read, or '(command NAME ARGUMENT ...), a command of M-x. The NAME of an agent is one of (map car (agents/launchers:all)), such as pi. A prompt may have further settings after its agent: (model STRING) and (thinking STRING), each as the agent itself writes it and its own default without it, which fail the run where the agent does not have them; and (access full), which gives all of the agent's tools with nobody asked, only where the user asked for that. Each of SETTINGS is '(missed run-once) or '(missed skip), for times that pass while Tuna is closed, and '(overlap skip) or '(overlap run-both), for a time that comes while the run before still goes. Example: (automations:add! \"Mail summary\" \"weekdays 9:00\" '(prompt \"Summarize my unread mail\" \"~/\" (agent pi)))"
  (let* ([who 'automations:add!]
         [name (%checked-name who name)]
         [next (%first-time who when)]
         [action (%checked-action who action)]
         [id (+ 1 (fold-left max (max (%last-id) (automations/runs:largest-automation)) (map automation-id (all))))]
         [a (fold-left
              (lambda (a setting)
                (unless (and (list? setting) (= (length setting) 2) (memq (car setting) '(missed overlap)))
                  (assertion-violation who "not a setting such as '(missed skip) or '(overlap run-both)" setting))
                (%setting who a (car setting) (cadr setting)))
              (%make-automation id name when action 'run-once 'skip #f next)
              settings)])
    (saved:set! %last-id id)
    (%keep! (append (all) (list a)))
    id))

(define (edit! id key value . more)
  "Changes a setting of the automation ID: name, when, action, missed or overlap, each written as for automations:add!. MORE are further keys and values; where one of them is wrong, none is changed."
  (%replace!
    (let loop ([a (%existing 'automations:edit! id)] [settings (cons* key value more)])
      (cond
        [(null? settings) a]
        [(null? (cdr settings)) (assertion-violation 'automations:edit! "a key has no value" (car settings))]
        [else (loop (%setting 'automations:edit! a (car settings) (cadr settings)) (cddr settings))]))))

(define (%with-state a paused next)
  (%make-automation (automation-id a) (automation-name a) (automation-when a) (automation-action a)
    (automation-missed a) (automation-overlap a) paused next))

(define (pause! id)
  "Keeps the automation ID from running until automations:resume!."
  (let ([a (%existing 'automations:pause! id)])
    (%replace! (%with-state a #t (automation-next a)))))

(define (resume! id)
  "Lets the paused automation ID run again. Times of a repeating one that passed while it was paused are not run."
  (let* ([a (%existing 'automations:resume! id)] [next (automation-next a)] [now (%now)]
         [schedule (automations/times:parse (automation-when a))])
    (%replace!
      (%with-state a #f
        (if (and next (<= next now) (memq (car schedule) '(days every)))
            (automations/times:following-time schedule next now (local-time-zone))
            next)))))

(define (remove! id)
  "Removes the automation ID and the records of its runs. A chat one of them made stays."
  (%existing 'automations:remove! id)
  (automations/runs:remove-of! id)
  (%keep! (remp (lambda (a) (eqv? (automation-id a) id)) (all))))

(define (%condition-text c)
  (if (condition? c)
      (call-with-string-output-port (lambda (p) (display-condition c p)))
      (format "~s" c)))

(define (set-run-status! run status detail)
  "Records how the run whose id is RUN goes: running or needs-you while it goes, finished, failed, stopped or interrupted as it ends. DETAIL is a string. A run that has ended keeps how it ended."
  (unless (memq status '(running needs-you finished failed stopped interrupted))
    (assertion-violation 'automations:set-run-status! "not a status of a run" status))
  (unless (string? detail)
    (assertion-violation 'automations:set-run-status! "not a string" detail))
  (when (automations/runs:set-status! run status (and (not (memq status '(running needs-you))) (%now)) detail)
    (changed)))

(define (set-run-data! run data)
  "Keeps DATA, anything that can be written and read back, with the run whose id is RUN."
  (automations/runs:set-data! run data)
  (changed))

;; Each run whose action is starting to the task that does.
(define %starting (make-eqv-hashtable))

(define (%start! a run)
  (let ([action (%action-of a)])
    (call-as-owner %self
      (lambda ()
        (hashtable-set! %starting run
          (spawn-task
            (lambda (restore)
              (dynamic-wind
                void
                (lambda ()
                  (restore
                    (lambda ()
                      (guard (c [(cancelled? c) (raise c)]
                                [(not (warning-only? c))
                                 (set-run-status! run 'failed (%condition-text c))
                                 (report c)])
                        ((%action-start action) run (automation-name a) (cdr (automation-action a)))))))
                ;; A pause leaves the winder too.
                (lambda () (unless (memq (task-state (current-task)) '(paused woken)) (hashtable-delete! %starting run)))))))))
    (void)))

(define (stop-run! id)
  "Stops the run whose id is ID, which then reads as stopped."
  (let ([run (automations/runs:run-of id)])
    (unless (and run (memq (automations/runs:run-status run) '(running needs-you)))
      (error 'automations:stop-run! "This run does not go"))
    (let* ([a (find-automation (automations/runs:run-automation run))] [action (and a (%action-of a))] [starting (hashtable-ref %starting id #f)])
      (set-run-status! id 'stopped "you stopped it")
      (when starting (cancel-task starting))
      (when action ((%action-stop action) id (automations/runs:run-data run))))))

;; The run is on disk before its action starts, and its due time is one
;; run's alone, so that a crash at any moment runs no action twice.
(define (%run! a due now)
  (let ([run (automations/runs:add! (automation-id a) due now 'running "")])
    (when run
      (automations/runs:keep-newest! (automation-id a) %runs-kept)
      (changed)
      (%start! a run))
    run))

(define (%tick-one! a now)
  (let ([next (automation-next a)])
    (when (and next (<= next now) (not (automation-paused? a)) (%action-of a))
      (let* ([schedule (automations/times:parse (automation-when a))] [zone (local-time-zone)]
             [due (automations/times:latest-time schedule next now zone)])
        (unless (or (and (> (- now due) %late-seconds) (eq? (automation-missed a) 'skip))
                    (and (eq? (automation-overlap a) 'skip) (automations/runs:going? (automation-id a))))
          (%run! a due now))
        (%replace! (%with-state a #f (automations/times:following-time schedule due now zone)))))))

;; The runs that were going when this plugin loaded have no one watching
;; them; what entered their action may still find them going.
(define %unwatched (automations/runs:take-unwatched!))

(define (%recover!)
  (let ([left %unwatched])
    (set! %unwatched '())
    (for-each
      (lambda (run)
        (let* ([a (find-automation (automations/runs:run-automation run))] [action (and a (%action-of a))])
          (unless (and action
                       (guard (c [(cancelled? c) (raise c)] [(not (warning-only? c)) (report c) #f])
                         ((%action-resume action) (automations/runs:run-id run) (automations/runs:run-data run))))
            (set-run-status! (automations/runs:run-id run) 'interrupted "Tuna stopped during the run"))))
      left)))

(define tick!
  (case-lambda
    [() (tick! (%now))]
    [(now)
     (%recover!)
     (for-each (lambda (a) (%tick-one! a now)) (all))]))

(define (run-now! id)
  "Runs the automation ID at once, leaving its next time as it is, and returns the run's id."
  (let ([a (%existing 'automations:run-now! id)])
    (unless (%action-of a)
      (assertion-violation 'automations:run-now! "nothing loaded runs actions of this kind" (car (automation-action a))))
    (%run! a #f (%now))))

(define (%written-and-read? x)
  (guard (c [#t #f])
    (equal? x (read (open-input-string (format "~s" x))))))

(define (%check-command arguments)
  (unless (and (pair? arguments) (symbol? (car arguments)) (memq (car arguments) (commands:public-command-names)))
    (assertion-violation 'automations:add! "not a command of M-x, such as '(command calendar:calendar); (commands:public-command-names) lists them"
      (if (pair? arguments) (car arguments) arguments)))
  (unless (%written-and-read? arguments)
    (assertion-violation 'automations:add! "an argument of the command cannot be saved" (cdr arguments)))
  arguments)

;; commands:run reports a raise itself and returns, unless it runs inside
;; another command, whose body can catch it.
(commands:define-command (%run-command run command arguments)
  "Runs an automation's command."
  (guard (c [(cancelled? c) (set-run-status! run 'stopped "it was quit") (raise c)]
            [(not (warning-only? c))
             (set-run-status! run 'failed (%condition-text c))
             (report c)])
    (apply commands:run command arguments)
    (set-run-status! run 'finished "")))

(tables:set! actions 'command
  (action
    %check-command
    (lambda (arguments) (format "M-x ~a~{ ~s~}" (car arguments) (cdr arguments)))
    (lambda (arguments) #f)
    (lambda (run name arguments)
      (commands:run %run-command run
        (or (commands:command-named (car arguments))
            (errorf 'automations "~a is no command that is loaded" (car arguments)))
        (cdr arguments)))
    (lambda (run data) #f)
    ;; Its command runs in the task that starts it, which has been stopped.
    void))

(timers:run-after %check-seconds (lambda () (tick!)) %check-seconds)
