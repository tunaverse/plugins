#!tuna
(plugin (chat launches))
(import (agents) (agents launchers) (hooks) (tables) (timers) (chat source) (chat conversation) (chat text))

(define %self (current-owner))

;; known? is whether what was said in the conversation is here, begun?
;; whether its agent was seen at work, told what was reported last, and
;; stopping? whether it is to end.
(define-record-type (%launch %make-launch %launch?)
  (sealed #t)
  (fields entry agent conversation name report! resumed? (mutable known?) (mutable begun?) (mutable told) (mutable named?) (mutable stopping?))
  (protocol
    (lambda (new)
      (lambda (entry agent conversation name report! resumed? known?)
        (new entry agent conversation name report! resumed? known? #f #f #f #f)))))

(define %launches '())

(define (%source-of name) (let ([s (tables:ref chat/source:sources name #f)]) (and s (cons name s))))

;;; How it goes

(define (%state l) ((chat/source:session-state (cdr (%launch-entry l))) (%launch-conversation l)))

(define (%restoring? l)
  (let ([restoring? (chat/source:session-restoring? (cdr (%launch-entry l)))])
    (or (not (%launch-known? l)) (and restoring? (restoring? (%launch-conversation l))))))

(define (%question-text l)
  (let*-values ([(a) (chat/conversation:agent-of (%launch-conversation l))] [(q asker) (if a (agents:first-question a) (values #f #f))])
    (and q (or (agents:question-text q) "It asks something"))))

(define (%turn-verdict l turn)
  (let ([outcome (agents:turn-outcome turn)] [message (or (agents:turn-message turn) "")])
    (cond
      [(eq? outcome (agents:outcome finished)) (list 'finished "")]
      [(eq? outcome (agents:outcome cancelled)) (list 'stopped "the turn was stopped")]
      ;; What ended a turn while no Tuna followed it, ended it with Tuna.
      [(and (%launch-resumed? l) (not (%launch-begun? l))) (list 'interrupted message)]
      [else (list 'failed message)])))

(define (%goes-on? l)
  (let ([goes-on? (chat/source:launch-goes-on? (cdr (%launch-entry l)))]) (and goes-on? (goes-on? (%launch-conversation l)))))

;; What to report, or #f while that is not known. The conversation is one
;; of its own, so a turn that has ended in it is this work's.
(define (%verdict l)
  (let* ([entry (%launch-entry l)] [c (%launch-conversation l)] [live? (chat/source:live? entry c)] [state (and live? (%state l))])
    (cond
      [(not live?) (list 'stopped "its chat was ended")]
      [(%restoring? l) #f]
      [(%question-text l) => (lambda (text) (list 'needs-you text))]
      [(eq? state (agents:activity starting)) #f]
      [(or (eq? state (agents:activity working)) (chat/conversation:subagents-busy? entry c) (%goes-on? l))
       (%launch-begun?-set! l #t)
       (list 'running "")]
      [(chat/conversation:turn-of c) => (lambda (turn) (%turn-verdict l turn))]
      [(eq? state (agents:activity stopped)) (list 'failed (string-append (chat/source:title entry c) " ended"))]
      [(and (%launch-resumed? l) (not (%launch-begun? l))) (list 'interrupted (string-append (chat/source:title entry c) " gave no reply"))]
      [else #f])))

(define (%over? verdict) (not (memq (car verdict) '(running needs-you))))

(define (%told? l verdict) (equal? verdict (%launch-told l)))

(define (%act! l)
  (let ([verdict (and (memq l %launches) (%verdict l))])
    (when (and verdict (not (%told? l verdict)))
      (%name-agent! l)
      (cond
        [(%launch-stopping? l)
         (%end! l %stopped)
         ;; A chat he has taken was told to stop before its agent had begun.
         (unless (%over? verdict) (%cancel! l))]
        [(%over? verdict) (%end! l verdict)]
        [else (%tell! l verdict)]))))

(define (%tell! l verdict)
  (%launch-told-set! l verdict)
  (apply (%launch-report! l) verdict))

;; An agent whose sessions Tuna cannot name is named in the agents list.
(define (%name-agent! l)
  (let ([a (chat/conversation:agent-of (%launch-conversation l))])
    (when (and a (not (%launch-named? l)))
      (%launch-named?-set! l #t)
      (unless (chat/source:session-set-name! (cdr (%launch-entry l)))
        (agents:rename a (%launch-name l))))))

;; Acting may pause, which the end of a batch must not, and it changes what
;; this batch has drawn already.
(define (%look!)
  (for-each
    (lambda (l)
      (let ([verdict (chat/conversation:reporting (lambda () (%verdict l)))])
        (when (and (pair? verdict) (not (%told? l verdict)))
          (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%act! l))))))))
    %launches))

;;; How it ends

(define (%now) (current-time 'time-utc))

(define (%outcome status)
  (case status
    [(finished) (agents:outcome finished)]
    [(stopped) (agents:outcome cancelled)]
    [else (agents:outcome failed)]))

(define (%turn-that-ended c status detail)
  (let ([turn (and (not (eq? status 'interrupted)) (chat/conversation:turn-of c))])
    (if (and turn (or (not (eq? status 'stopped)) (eq? (agents:turn-outcome turn) (agents:outcome cancelled))))
        turn
        (agents:turn (%outcome status) (%now) detail))))

(define (%page name status detail prompt)
  (string-append name " " (if (eq? status 'stopped) "was stopped" "failed") ".\n\n" detail "\n"
    (if prompt (string-append "\nIt was asked:\n\n" prompt "\n") "")))

(define (%end! l verdict)
  (let ([entry (%launch-entry l)] [c (%launch-conversation l)] [status (car verdict)] [detail (cadr verdict)] [name (%launch-name l)])
    (set! %launches (remq l %launches))
    (%tell! l verdict)
    (when (and (chat/source:live? entry c) (not (chat/conversation:taken-by-user? c)))
      (chat/conversation:put-away! c (%launch-agent l) name
        (%turn-that-ended c status detail)
        (and (not (eq? status 'finished)) (not (chat/conversation:answered? c))
             (%page name status detail (chat/conversation:first-message entry c)))))))

;; An agent that does not answer is not waited for longer than this.
(define %seconds-to-stop 5)

(define %stopped '(stopped "you stopped it"))

(define (%cancel! l)
  (let ([entry (%launch-entry l)] [c (%launch-conversation l)])
    (when (chat/source:live? entry c)
      (guard (e [(chat/conversation:refused? entry e) (void)])
        (chat/conversation:cancel! c)))))

(define (%ours? l) (and (memq l %launches) (not (chat/conversation:taken-by-user? (%launch-conversation l)))))

(define (%halt! l)
  (unless (%launch-stopping? l)
    (%launch-stopping?-set! l #t)
    (let ([timer (call-as-owner %self (lambda () (timers:run-after %seconds-to-stop (lambda () (when (%ours? l) (%end! l %stopped))))))])
      (%cancel! l)
      (timers:cancel! timer)
      (when (and (memq l %launches) (or (%ours? l) (%launch-begun? l)))
        (%end! l %stopped)))))

;;; Starting

(define (%message-of e)
  (cond
    [(not (message-condition? e)) (format "~s" e)]
    [(and (format-condition? e) (irritants-condition? e)) (apply format (condition-message e) (condition-irritants e))]
    [else (condition-message e)]))

(define (%data entry agent c folder name) (list (car entry) agent (chat/source:id entry c) folder name))

(define (%start! source agent title folder name prompt model thinking access keep! report!)
  (let* ([entry (%source-of source)] [s (cdr entry)] [c #f] [l #f])
    (define (keep-data!) (when (chat/source:id entry c) (keep! (%data entry agent c folder name))))
    (guard (e [(cancelled? e)
               (call-as-owner %self
                 (lambda ()
                   (spawn-task
                     (lambda (restore)
                       (cond
                         [l (%halt! l)]
                         [(and c (chat/source:live? entry c) (not (chat/conversation:taken-by-user? c))) (chat/conversation:end! c)])))))
               (raise e)]
              [(not (warning-only? e))
               (when l (set! %launches (remq l %launches)))
               (%fail! entry agent title c folder name prompt (%message-of e) report!)
               (raise e)])
      (set! c ((chat/source:launch-start s) agent folder access))
      (keep-data!)
      ((chat/source:launch-ready! s) c model thinking)
      (keep-data!)
      (let ([set-name! (chat/source:session-set-name! s)]) (when set-name! (set-name! c name)))
      (set! l (%make-launch entry agent c name report! #f #t))
      (set! %launches (cons l %launches))
      (unless ((chat/source:launch-send! s) c prompt)
        (%end! l (list 'finished (string-append title " did what the prompt said itself; no turn ran")))))))

(define (%fail! entry agent title c folder name prompt text report!)
  (report! 'failed text)
  (let ([turn (agents:turn (agents:outcome failed) (%now) text)] [page (%page name 'failed text prompt)])
    (if (and c (chat/source:live? entry c))
        (unless (chat/conversation:taken-by-user? c) (chat/conversation:put-away! c agent name turn page))
        (chat/conversation:put-away-unstarted! entry agent folder name title turn page))))

;;; Going on after a restart

(define (%resume! data report!)
  (let-values ([(source agent session folder name) (apply values data)])
    (let ([c (chat/conversation:conversation-of-session source session)])
      (and c
           (let* ([entry (%source-of source)] [read! (chat/source:launch-read! (cdr entry))]
                  [l (%make-launch entry agent c name report! #t (not read!))])
             (set! %launches (cons l %launches))
             (call-as-owner %self
               (lambda ()
                 (spawn-task
                   (lambda (restore)
                     (when read!
                       (guard (e [(chat/conversation:refused? entry e)
                                  (set! %launches (remq l %launches))
                                  (report! 'interrupted (%message-of e))])
                         (read! c)
                         (%launch-known?-set! l #t)))
                     (%act! l)))))
             #t)))))

(define (%stop! data)
  (let* ([c (chat/conversation:conversation-of-session (car data) (caddr data))] [l (find (lambda (l) (eq? c (%launch-conversation l))) %launches)])
    (when l (%halt! l))))

(define (%open! data)
  (let-values ([(source agent session folder name) (apply values data)])
    (and (%source-of source)
         (begin
           (chat/conversation:show-session! source agent session folder)
           #t))))

;;; What it offers to those that give work

(define (%launcher entry agent title)
  (let ([source (car entry)] [s (cdr entry)])
    (agents/launchers:launcher title
      (lambda (folder model) ((chat/source:launch-offered s) agent folder model))
      (lambda () ((chat/source:launch-unheld s) agent))
      (lambda (folder name prompt model thinking access keep! report!)
        (%start! source agent title folder name prompt model thinking access keep! report!))
      %resume! %open! %stop!)))

(define (%launchers)
  (apply append
    (map (lambda (entry)
           (let ([agents (chat/source:launch-agents (cdr entry))])
             (if agents (map (lambda (p) (cons (car p) (%launcher entry (car p) (cdr p)))) (agents)) '())))
      (chat/source:source-entries))))

(hooks:add! agents/launchers:launchers %launchers)
(hooks:add! chat/conversation:redrawn %look!)
