#!tuna
(plugin (automations prompt))
(import (automations) (pi client) (files) (paths) (hooks) (tables))

(define-record-type %watch
  (sealed #t)
  (fields run chat (mutable begun?) (mutable status)))

(define %watches '())

(define (%unwatch! w) (set! %watches (remq w %watches)))

(define (%end! w status detail)
  (%unwatch! w)
  (automations:set-run-status! (%watch-run w) status detail))

;; chat-changed runs at each piece of a reply, so only a change is written.
(define (%going! w status detail)
  (unless (equal? (cons status detail) (%watch-status w))
    (%watch-status-set! w (cons status detail))
    (automations:set-run-status! (%watch-run w) status detail)))

(define (%last-item chat kind?)
  (let ([items (filter kind? (pi/client:chat-transcript chat))])
    (and (pair? items) (car (last-pair items)))))

(define (%turn-over! w chat)
  (let* ([reply (%last-item chat pi/client:reply?)] [stop (and reply (pi/client:reply-stop reply))])
    (cond
      [(pi/client:chat-interrupted-at chat) (%end! w 'interrupted "Pi ended in the middle of its turn")]
      [(eq? stop (pi/client:stop error)) (%end! w 'failed (or (pi/client:reply-error reply) "The model answered with an error"))]
      [(eq? stop (pi/client:stop aborted)) (%end! w 'failed "the turn was stopped")]
      [(eq? stop (pi/client:stop length)) (%end! w 'failed "the reply reached its greatest length")]
      ;; A run that Tuna stopped before it sent its prompt leaves a chat at
      ;; rest with nothing said.
      [(not reply) (%end! w 'interrupted "Pi gave no reply")]
      [else (%end! w 'finished "")])))

(define (%look! w)
  (let ([chat (%watch-chat w)])
    (cond
      [(not (memq chat (pi/client:chats))) (%end! w 'failed "its chat was ended")]
      ;; Until a restored chat has read its session, whether its turn was
      ;; cut off is not known.
      [(pi/client:chat-restoring? chat) (values)]
      [(pair? (pi/client:chat-dialogs chat))
       (%going! w 'needs-you (or (pi/client:dialog-title (car (pi/client:chat-dialogs chat))) "Pi asks a question"))]
      [(eq? (pi/client:chat-activity chat) (pi/client:activity exited))
       (let ([notice (%last-item chat pi/client:notice?)])
         (%end! w (if (pi/client:chat-interrupted-at chat) 'interrupted 'failed)
           (if notice (pi/client:notice-text notice) "Pi ended")))]
      [(pi/client:chat-working? chat)
       (%watch-begun?-set! w #t)
       (%going! w 'running "")]
      ;; A new chat is idle before Pi starts on the prompt.
      [(and (%watch-begun? w) (eq? (pi/client:chat-activity chat) (pi/client:activity idle))) (%turn-over! w chat)])))

(define (%look-at-chat! chat)
  (for-each (lambda (w) (when (and (memq w %watches) (eq? (%watch-chat w) chat)) (%look! w))) %watches))

(define (%watch! run chat begun?)
  (let ([w (make-%watch run chat begun? #f)])
    (set! %watches (cons w %watches))
    w))

(define (%check arguments)
  (define who 'automations:add!)
  (unless (and (list? arguments) (<= 2 (length arguments) 3))
    (assertion-violation who "a prompt is '(prompt TEXT FOLDER) or '(prompt TEXT FOLDER full)" (cons 'prompt arguments)))
  (let ([text (car arguments)] [folder (cadr arguments)] [access (if (null? (cddr arguments)) 'read-only (caddr arguments))])
    (unless (and (string? text) (> (string-length text) 0))
      (assertion-violation who "the prompt is not a string with a character in it" text))
    (unless (memq access '(full read-only))
      (assertion-violation who "the access is not full or read-only" access))
    (unless (and (string? folder) (> (string-length folder) 0))
      (assertion-violation who "the folder is not a string such as \"~/notes\"" folder))
    (let ([directory (files:expanded-path folder)])
      (unless (and (string=? (paths:computer directory) "/") (file-directory? directory))
        (assertion-violation who "no folder of this computer" folder))
      (list text directory access))))

(define (%first-line text)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) text]
      [(char=? (string-ref text i) #\newline) (string-append (substring text 0 i) " …")]
      [else (loop (+ i 1))])))

(define (%start run name arguments)
  (let-values ([(text folder access) (apply values arguments)])
    (let* ([chat (pi/client:start folder #f access)]
           [w (%watch! run chat #f)])
      (guard (c [(cancelled? c) (raise c)]
                [(not (warning-only? c))
                 (%unwatch! w)
                 (raise c)])
        (automations:set-run-data! run (list (pi/client:chat-session-id chat) folder))
        (pi/client:set-session-name! chat name)
        (unless (pi/client:send! chat text)
          (%end! w 'finished "Pi handled the prompt itself; no turn ran"))))))

(define (%open-chat session)
  (find (lambda (c) (equal? (pi/client:chat-session-id c) session)) (pi/client:chats)))

(define (run-chat data)
  "Returns the chat of a run of a prompt whose data is DATA, starting Pi on its session again when the chat was ended, or #f when the run made none."
  (and (pair? data)
       (or (%open-chat (car data)) (pi/client:start (cadr data) (car data)))))

(define (%resume run data)
  (let ([chat (and data (%open-chat (car data)))])
    (and chat
         (let ([w (%watch! run chat #t)])
           (%look! w)
           #t))))

(tables:set! automations:actions 'prompt
  (automations:action
    %check
    (lambda (arguments)
      (format "~a (in ~a)" (%first-line (car arguments)) (files:abbreviated-path (cadr arguments))))
    (lambda (arguments) (and (eq? (caddr arguments) 'full) "full access"))
    %start
    %resume))

(hooks:add! pi/client:chat-changed %look-at-chat!)
(hooks:add! pi/client:activity-changed (lambda (chat old new) (%look-at-chat! chat)))
