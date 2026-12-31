#!tuna
(plugin (automations prompt))
(import (automations) (agents launchers) (files) (paths) (tables))

(define %who 'automations:add!)

(define %form "'(prompt TEXT FOLDER (agent NAME)), and after it any of (model STRING), (thinking STRING) and (access full)")

(define (setting action name)
  "Returns the setting NAME, agent, model, thinking or access, of ACTION, a prompt as an automation keeps it, or #f where it has none."
  (let ([s (assq name (cdddr action))]) (and s (cadr s))))

(define (%launcher name)
  (or (agents/launchers:launcher-of name)
      (assertion-violation %who (format "no agent of this name is loaded; the agents are ~{~a~^, ~}" (map car (agents/launchers:all))) name)))

;; A list of an agent's models takes a while to come, so a model is looked
;; for as the run starts.
(define (%checked-settings settings)
  (let loop ([left settings] [seen '()])
    (unless (null? left)
      (let ([s (car left)])
        (unless (and (list? s) (= (length s) 2) (memq (car s) '(agent model thinking access)) (not (memq (car s) seen)))
          (assertion-violation %who (string-append "not a setting of a prompt, or one given twice; a prompt is " %form) s))
        (loop (cdr left) (cons (car s) seen)))))
  (let ([of (lambda (name) (cond [(assq name settings) => cadr] [else #f]))])
    (unless (symbol? (of 'agent))
      (assertion-violation %who (string-append "no agent is named; a prompt is " %form) settings))
    (for-each
      (lambda (name)
        (let ([s (assq name settings)])
          (unless (or (not s) (and (string? (cadr s)) (> (string-length (cadr s)) 0)))
            (assertion-violation %who (format "the ~a is not a string with a character in it" name) (cadr s)))))
      '(model thinking))
    (unless (memq (or (of 'access) 'read-only) '(full read-only))
      (assertion-violation %who "the access is not full or read-only" (of 'access)))
    (let ([unheld (and (not (eq? (of 'access) 'full)) ((agents/launchers:launcher-unheld (%launcher (of 'agent)))))])
      (%launcher (of 'agent))
      (when unheld
        (assertion-violation %who (string-append unheld " Give (access full) only where the user asked for that") (of 'agent))))
    (filter values
      (map (lambda (name) (let ([v (of name)]) (and v (not (eq? v 'read-only)) (list name v)))) '(agent model thinking access)))))

(define (%check arguments)
  (unless (and (list? arguments) (>= (length arguments) 3))
    (assertion-violation %who (string-append "a prompt is " %form) (cons 'prompt arguments)))
  (let ([text (car arguments)] [folder (cadr arguments)])
    (unless (and (string? text) (> (string-length text) 0))
      (assertion-violation %who "the prompt is not a string with a character in it" text))
    (unless (and (string? folder) (> (string-length folder) 0))
      (assertion-violation %who "the folder is not a string such as \"~/notes\"" folder))
    (let ([directory (files:expanded-path folder)])
      (unless (and (string=? (paths:computer directory) "/") (file-directory? directory))
        (assertion-violation %who "no folder of this computer" folder))
      (cons* text directory (%checked-settings (cddr arguments))))))

(define (%first-line text)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) text]
      [(char=? (string-ref text i) #\newline) (string-append (substring text 0 i) " …")]
      [else (loop (+ i 1))])))

(define (%of arguments name) (setting (cons 'prompt arguments) name))

(define (%describe arguments)
  (let ([launcher (agents/launchers:launcher-of (%of arguments 'agent))])
    (format "~a (~a~@[, ~a~]~@[, ~a thinking~], in ~a)" (%first-line (car arguments))
      (if launcher (agents/launchers:launcher-title launcher) (%of arguments 'agent)) (%of arguments 'model) (%of arguments 'thinking)
      (files:abbreviated-path (cadr arguments)))))

(define (%report! run) (lambda (status detail) (automations:set-run-status! run status detail)))

(define (%start run name arguments)
  (let* ([agent (%of arguments 'agent)]
         [launcher (or (agents/launchers:launcher-of agent) (error 'automations (format "the agent ~a is not loaded" agent)))])
    ((agents/launchers:launcher-start! launcher) (cadr arguments) name (car arguments) (%of arguments 'model) (%of arguments 'thinking)
      (or (%of arguments 'access) 'read-only)
      (lambda (data) (automations:set-run-data! run (cons agent data)))
      (%report! run))))

(define (%launcher-of-data data) (and (pair? data) (agents/launchers:launcher-of (car data))))

(define (%resume run data)
  (let ([launcher (%launcher-of-data data)])
    (and launcher ((agents/launchers:launcher-resume! launcher) (cdr data) (%report! run)))))

(define (%stop run data)
  (let ([launcher (%launcher-of-data data)])
    (when launcher ((agents/launchers:launcher-stop! launcher) (cdr data)))))

(define (show-chat! data)
  "Shows the chat of a run of a prompt whose data is DATA, starting its agent on it again when that has ended. Returns #f when there is none."
  (let ([launcher (%launcher-of-data data)])
    (and launcher ((agents/launchers:launcher-open! launcher) (cdr data)))))

(tables:set! automations:actions 'prompt
  (automations:action
    %check
    %describe
    (lambda (arguments) (and (eq? (%of arguments 'access) 'full) "full access"))
    %start
    %resume
    %stop))
