#!tuna
(plugin (agents launchers))
(import (hooks))

(define %self (current-owner))

(hooks:define-hook launchers
  "Called with no arguments; an entry returns a list of pairs of an agent's name, a symbol, and what gives it work from code, made with agents/launchers:launcher.")

(define-record-type (%offers %make-offers offers?)
  (sealed #t)
  (fields (immutable models offers-models) (immutable model offers-model)
          (immutable thinkings offers-thinkings) (immutable thinking offers-thinking)))

(define (%choices? v) (and (list? v) (for-all (lambda (c) (and (pair? c) (string? (car c)) (string? (cdr c)))) v)))

(define (offers models model thinkings thinking)
  "Returns what an agent offers. MODELS and THINKINGS are pairs of a value and its name, both strings; MODEL and THINKING are the values it takes where none is chosen, or #f where it does not tell."
  (unless (and (%choices? models) (%choices? thinkings))
    (assertion-violation 'agents/launchers:offers "not pairs of a value and its name" models thinkings))
  (%make-offers models model thinkings thinking))

(define-record-type (%launcher %make-launcher launcher?)
  (sealed #t)
  (fields (immutable title launcher-title) (immutable offered launcher-offered) (immutable unheld launcher-unheld)
          (immutable start! launcher-start!) (immutable resume! launcher-resume!) (immutable open! launcher-open!)
          (immutable stop! launcher-stop!)))

(define (launcher title offered unheld start! resume! open! stop!)
  "Returns what gives an agent called TITLE work from code. Each procedure may pause but UNHELD.
OFFERED takes a folder and a model or #f and returns agents/launchers:offers, the levels of thinking being those of that model.
UNHELD returns why the agent cannot be held to reading, or #f where it can.
START! takes a folder, a name for the work, the prompt, a model or #f, a level of thinking or #f, read-only or full, KEEP! and REPORT!. It raises unless the agent works with just those. It calls KEEP! with data, which can be written and read back, once the work can be found again by it; and REPORT! with running, needs-you, finished, failed, stopped or interrupted and a text, as the work goes.
RESUME! takes such data and REPORT!, and returns whether it follows that work again.
OPEN! shows the work whose data it takes, and returns whether there is any. STOP! stops it."
  (unless (string? title)
    (assertion-violation 'agents/launchers:launcher "not a string" title))
  (for-each (lambda (p) (unless (procedure? p) (assertion-violation 'agents/launchers:launcher "not a procedure" p)))
    (list offered unheld start! resume! open! stop!))
  (%make-launcher title offered unheld start! resume! open! stop!))

(define (all)
  "Returns the agents that can be given work now, pairs of a name and an agents/launchers:launcher."
  (apply append
    (map (lambda (entry)
           (guard (c [(not (or (cancelled? c) (warning-only? c))) (call-as-owner %self (lambda () (report c))) '()])
             (entry)))
      (hooks:entries launchers))))

(define (launcher-of name)
  "Returns the launcher of the agent called NAME, or #f."
  (let ([p (assq name (all))]) (and p (cdr p))))
