#!tuna
(plugin (chat menu))
(import (transient) (commands) (files) (chat source) (chat drawing) (chat conversation) (chat picker))

(define (%here)
  (let ([c (chat/conversation:current)])
    (if c (values (chat/source:entry-of c) c) (values #f #f))))

(define (%title)
  (let-values ([(entry c) (%here)])
    (if (not c)
        "Chat"
        (let* ([title (chat/source:title entry c)] [name-of (chat/source:session-name (cdr entry))] [name (and name-of (name-of c))])
          (if name
              (string-append title ": " name)
              (string-append title " in " (files:abbreviated-path (chat/conversation:folder entry c))))))))

(transient:define-menu menu "A chat's menu: what every chat has, and its source's settings and actions."
  (title %title))

(define (shown-while test entry)
  (transient:shown-if
    (lambda () (let-values ([(source-entry c) (%here)]) (and c (test source-entry c) #t)))
    entry))

(define (with-count description count)
  (lambda () (let-values ([(entry c) (%here)]) (if c (format "~a (~a)" description (count entry c)) description))))

(define (thinking-shown)
  (if (chat/drawing:thinking-shown?) "Finished thinking (shown)" "Finished thinking (folded)"))

(define (trouble-label)
  (let-values ([(entry c) (%here)])
    (let ([trouble (and c (chat/conversation:trouble-of entry c))]) (if trouble (chat/source:trouble-label trouble) "Try again"))))

(define (%setting-at who id)
  (let-values ([(entry c) (%here)])
    (values entry c
      (or (and c (chat/source:setting-of entry c id)) (error who "the chat has this setting no longer" id)))))

(commands:define-command (%choose id)
  "Reads a choice for the setting whose entry was chosen."
  (let-values ([(entry c s) (%setting-at 'chat:select-setting id)])
    (chat/picker:choose-setting! 'chat:select-setting entry c s #f)))

(commands:define-command (%step id)
  "Takes the next choice of the setting whose entry was chosen."
  (let-values ([(entry c s) (%setting-at 'chat:select-setting id)])
    (chat/picker:step-setting! 'chat:select-setting entry c s)))

(define (%setting-entry s)
  (let ([description (string-append (chat/source:setting-label s) " (" (or (chat/source:setting-now s) "none") ")")])
    (if (chat/source:setting-steps? s)
        (transient:staying-command (chat/source:setting-key s) description %step (chat/source:setting-id s))
        (transient:command (chat/source:setting-key s) description %choose (chat/source:setting-id s)))))

(define (%action-entry a)
  ((if (chat/source:action-stays? a) transient:staying-command transient:command)
   (chat/source:action-key a) (chat/source:action-label a) (chat/source:action-command a)))

(define (%by-group actions)
  (let ([headings (fold-left (lambda (headings a) (if (member (chat/source:action-group a) headings) headings (append headings (list (chat/source:action-group a)))))
                    '() actions)])
    (map (lambda (heading) (cons heading (map %action-entry (filter (lambda (a) (string=? heading (chat/source:action-group a))) actions)))) headings)))

(define (source-groups)
  (let-values ([(entry c) (%here)])
    (if c
        (cons (cons "Settings" (map %setting-entry (filter chat/source:setting-key (chat/source:settings entry c))))
              (%by-group (filter chat/source:action-key (chat/source:actions entry c))))
        '())))
