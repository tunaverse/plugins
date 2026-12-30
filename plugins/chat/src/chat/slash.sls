#!tuna
(plugin (chat slash))
(import (completion) (commands) (buffers) (document) (faces) (hooks) (tables)
        (chat source) (chat conversation) (chat picker) (chat text))

(completion:define-category name-category "What may follow a / at the prompt's start, valued by the name and its description or #f.")

(tables:define-table names
  "Names typed at the start of a chat's prompt: each, such as \"/compact\", to a chat/slash:entry.")

(define-record-type (%entry %make-entry entry?)
  (sealed #t)
  (fields description run offered?))

(define entry
  (case-lambda
    [(description run) (entry description run (lambda (source-entry) #t))]
    [(description run offered?)
     (unless (or (not description) (string? description))
       (assertion-violation 'chat/slash:entry "neither a string nor #f" description))
     (unless (procedure? run)
       (assertion-violation 'chat/slash:entry "not a procedure" run))
     (unless (procedure? offered?)
       (assertion-violation 'chat/slash:entry "not a procedure" offered?))
     (%make-entry description run offered?)]))

(define (%setting-named e c name) (find (lambda (s) (equal? (chat/source:setting-slash s) name)) (chat/source:settings e c)))

(define (%action-named e c name) (find (lambda (a) (equal? (chat/source:action-slash a) name)) (chat/source:actions e c)))

(define (%given argument) (and (not (string=? argument "")) argument))

(define (%entry-named e name)
  (let ([known (tables:ref names name #f)]) (and known ((%entry-offered? known) e) known)))

(define (own-name? e c name)
  "Whether the chat itself answers to NAME, such as \"/model\", at the start of C's prompt."
  (and (or (%entry-named e name) (%setting-named e c name) (%action-named e c name)) #t))

;; An agent's own command wins over a chat's of its name, since a chat's
;; can be reached by its menu too.
(define (command-in e c text)
  (let-values ([(name argument) (slash-name text)])
    (cond
      [(or (not name) (exists (lambda (command) (string=? name (string-append "/" (chat/source:slash-command-name command)))) (chat/source:agent-commands e c))) #f]
      [(%entry-named e name)
       => (lambda (known) (lambda () ((%entry-run known) c argument)))]
      [(%setting-named e c name)
       => (lambda (s) (lambda () (chat/picker:choose-setting! 'chat:select-setting e c s (%given argument))))]
      [(%action-named e c name)
       => (lambda (a)
            (lambda ()
              (if (%given argument)
                  (commands:run (chat/source:action-command a) argument)
                  (commands:run (chat/source:action-command a)))))]
      [else #f])))

(define (%all e c)
  (let* ([own (map (lambda (command) (cons (chat/source:slash-command-name command) (chat/source:slash-command-description command)))
                   (chat/source:agent-commands e c))]
         [bare (lambda (name) (substring name 1 (string-length name)))]
         [others (append
                   (map (lambda (p) (cons (bare (car p)) (%entry-description (cdr p))))
                        (filter (lambda (p) ((%entry-offered? (cdr p)) e)) (tables:entries names)))
                   (map (lambda (s) (cons (bare (chat/source:setting-slash s)) (chat/source:setting-label s)))
                        (filter chat/source:setting-slash (chat/source:settings e c)))
                   (map (lambda (a) (cons (bare (chat/source:action-slash a)) (chat/source:action-label a)))
                        (filter chat/source:action-slash (chat/source:actions e c))))])
    (append own
      (list-sort (lambda (a b) (string<? (car a) (car b))) (remp (lambda (p) (assoc (car p) own)) others)))))

(define (complete-name)
  (let* ([c (chat/conversation:current)] [point (and c (chat/picker:point-in-prompt c))])
    (and point
         (let ([doc (buffers:document (chat/conversation:buffer c))] [start (chat/conversation:prompt-start c)])
           (and (eqv? (document:token doc start) #\/)
                (fx= (chat/picker:word-start doc start point) start)
                (completion:region start (chat/picker:word-end doc point (chat/conversation:prompt-end c))
                  (list (completion:source
                          (candidates (lambda (prefix)
                                        (list->vector (map (lambda (p) (cons (string-append "/" (car p)) p)) (%all (chat/source:entry-of c) c)))))
                          (category name-category)))))))))

(define (annotate-name session)
  (lambda (p details)
    (if (cdr p) (list (cons faces:shadow (first-line (cdr p)))) '())))

(tables:set! completion:annotators name-category annotate-name)

(hooks:add! completion:find-region complete-name)
