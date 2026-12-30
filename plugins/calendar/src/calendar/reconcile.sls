#!tuna
(plugin (calendar reconcile))
(import (calendar merge) (calendar event))

;; What this computer and its server have of one event. BASE is what the
;; server last showed, DATA what is here, #f once deleted, and SENT a write
;; whose answer has not come: empty for a delete. SERVER is the server's
;; version while a question about it is open.
(define-record-type (sides make-sides sides?)
  (sealed #t)
  (fields (immutable etag sides-etag) (immutable base sides-base) (immutable data sides-data)
          (immutable sent sides-sent) (immutable problem sides-problem) (immutable server sides-server)))

(define deletion (make-bytevector 0))

(define (deleting? s)
  "Returns whether a delete of the event of S was sent and not answered."
  (let ([sent (sides-sent s)])
    (and sent (fx= 0 (bytevector-length sent)))))

(define (%same-bytes? a b)
  (if (and a b) (bytevector=? a b) (not (or a b))))

(define (unsent? s)
  "Returns whether the server has not been told of what S holds: a change, a delete or a new event, or a write whose answer is missing."
  (and (or (sides-sent s) (not (%same-bytes? (sides-data s) (sides-base s)))) #t))

(define (%uid data) (calendar/event:uid (calendar/event:parse data)))

(define (%with-server s etag text problem)
  (make-sides etag (sides-base s) (sides-data s) #f problem text))

(define (%settled etag base data)
  (make-sides etag base data #f #f #f))

;; A merge that says nothing the server does not is its text, or it would be
;; sent back for nothing.
(define (%merged s etag base text note)
  (let-values ([(merged clashes) (calendar/merge:merge base (sides-data s) text)])
    (if merged
        (values (%settled etag text (if (calendar/merge:same? merged text) text merged)) note)
        (values (make-sides etag base (sides-data s) #f 'conflict text)
          (if (eq? 'conflict (sides-problem s)) #f 'conflict)))))

(define (%changed-there s etag text)
  (values (%with-server s etag text 'changed-there) (if (eq? 'changed-there (sides-problem s)) #f 'changed-there)))

;; A new event under this name with another UID is some other event, and the
;; server never had this one.
(define (%another-event? s text)
  (and (not (sides-base s)) (not (equal? (%uid (or (sides-data s) (sides-sent s))) (%uid text)))))

(define (%shows-settled s etag text)
  (let ([base (sides-base s)] [data (sides-data s)])
    (case (sides-problem s)
      [(conflict gone-there)
       (%merged s etag base text 'merged)]
      [(changed-there)
       (if (and base (calendar/merge:same? text base))
           (values (%settled etag text #f) #f)
           (%changed-there s etag text))]
      [(refused)
       (cond
         [(not data)
          (if (calendar/merge:same? text base)
              (values (make-sides etag text #f #f 'refused #f) #f)
              (%changed-there s etag text))]
         [(%another-event? s text) (values s #f)]
         [else
          (let-values ([(merged clashes) (calendar/merge:merge base data text)])
            (cond
              [(not merged) (values (make-sides etag base data #f 'conflict text) 'conflict)]
              [(calendar/merge:same? merged text) (values (%settled etag text text) #f)]
              [else (values (make-sides etag text merged #f 'refused #f) #f)]))])]
      [else
       (cond
         ;; A new event deleted here, another at its name: there is nothing of
         ;; ours to delete.
         [(not (or data base)) (values (%settled etag text text) #f)]
         [(not data)
          (if (calendar/merge:same? text base)
              (values (%settled etag text #f) #f)
              (%changed-there s etag text))]
         [(and base (bytevector=? data base)) (values (%settled etag text text) #f)]
         [(and base (bytevector=? base text)) (values (%settled etag base data) #f)]
         [(%another-event? s text) (values s #f)]
         [else
          (%merged s etag base text (if (and base (calendar/merge:same? base text)) #f 'merged))])])))

;; The server has the write that was on its way, and may have changed it
;; since.
(define (%shows-written s etag text answered?)
  (let ([base (sides-base s)] [data (sides-data s)] [sent (sides-sent s)])
    (cond
      [(not data)
       (if (calendar/merge:same? sent text)
           (values (%settled etag text #f) #f)
           ;; What was changed here before the delete is what SENT has and
           ;; the server's later version may not, so it stays the base.
           (values (make-sides etag sent #f #f 'changed-there text) 'changed-there))]
      [(bytevector=? data sent)
       (values (%settled etag text text)
         (and answered? (not (calendar/merge:same? sent text)) 'kept-differently))]
      [else
       (let-values ([(merged clashes) (calendar/merge:merge sent data text)])
         (if merged
             (values (%settled etag text (if (calendar/merge:same? merged text) text merged))
               (and (not (calendar/merge:same? sent text)) 'merged))
             (values (make-sides etag sent data #f 'conflict text) 'conflict)))])))

(define (%holds? s etag text answered?)
  (let ([base (sides-base s)] [sent (sides-sent s)])
    (cond
      [(%another-event? s text) #f]
      [answered? #t]
      [(calendar/merge:same? text sent) #t]
      ;; A new one deleted since: whatever is under its UID is what to delete,
      ;; or to ask about.
      [(not (or base (sides-data s))) #t]
      [(equal? etag (sides-etag s)) #f]
      ;; Another value in a field that was changed may be someone else's, or
      ;; an earlier write of ours that was slow to arrive, so it is not taken
      ;; as this one. A new event's UID says only that one of them arrived.
      [else (calendar/merge:keeps-changes? base sent text)])))

;; The answer of success to the create on its way was recorded, and nothing of
;; what the server has was read since.
(define (%taken? s)
  (and (not (sides-base s)) (sides-sent s) (equal? "" (sides-etag s))))

(define (server-shows s etag text answered?)
  "Returns what S becomes when the server shows the event as TEXT with ETAG, and what of it is worth saying: merged, conflict, changed-there, kept-differently, not-kept or #f. ANSWERED? says the server answered the write on its way with success."
  (cond
    [(deleting? s)
     (%shows-settled (make-sides (sides-etag s) (sides-base s) (sides-data s) #f (sides-problem s) (sides-server s))
       etag text)]
    [(not (sides-sent s)) (%shows-settled s etag text)]
    ;; A server that says yes and keeps nothing must not be believed.
    [(and answered? (sides-base s) (sides-data s)
          (calendar/merge:keeps-none? (sides-base s) (sides-sent s) text))
     (let-values ([(row kind) (%shows-settled
                                (make-sides (sides-etag s) (sides-base s) (sides-data s) #f 'refused #f)
                                etag text)])
       (values row (or kind (and (eq? 'refused (sides-problem row)) 'not-kept))))]
    ;; Deleted here since the write was sent: what else the server's version
    ;; changed has not been seen, so it is not deleted unasked.
    [(and answered? (sides-base s) (calendar/merge:keeps-none? (sides-base s) (sides-sent s) text))
     (%shows-settled (make-sides (sides-etag s) (sides-base s) #f #f (sides-problem s) (sides-server s))
       etag text)]
    [(%holds? s etag text (or answered? (%taken? s))) (%shows-written s etag text answered?)]
    [else
     (%shows-settled (make-sides (sides-etag s) (sides-base s) (sides-data s) #f (sides-problem s) (sides-server s))
       etag text)]))

(define (%gone-there s)
  (values (make-sides #f (sides-base s) (sides-data s) #f 'gone-there #f)
    (if (eq? 'gone-there (sides-problem s)) #f 'gone-there)))

(define (server-gone s)
  "Returns what S becomes, or #f for nothing to keep, when the server does not have the event under its name, and gone-there or #f."
  (let ([base (sides-base s)] [data (sides-data s)])
    (cond
      [(deleting? s) (values (and data (%settled #f #f data)) #f)]
      [(sides-sent s)
       (cond
         [(%taken? s)
          (cond
            [(or (not data) (bytevector=? data (sides-sent s))) (values #f #f)]
            [else (%gone-there s)])]
         ;; A new event that never arrived is sent again, unless deleted since.
         [(not base) (values (and data (make-sides #f #f data #f (sides-problem s) #f)) #f)]
         [(not data) (values #f #f)]
         [else (%gone-there s)])]
      [(not data) (values #f #f)]
      ;; One with no base and a version of the server's was shown by it.
      [(not (or base (sides-server s))) (values s #f)]
      [(and (%same-bytes? data base) (not (sides-problem s))) (values #f #f)]
      [else (%gone-there s)])))

(define (calendar-gone s)
  "Returns what S becomes, or #f for nothing to keep, when the server no longer has its calendar, and gone-there or #f."
  (let ([base (sides-base s)] [data (sides-data s)])
    (cond
      [(not data) (values #f #f)]
      [(and (not (sides-sent s)) (not (sides-problem s)) (%same-bytes? data base)) (values #f #f)]
      [else (%gone-there s)])))

(define (answered s)
  "Returns S, a new event whose send the server answered with success, so that not finding it from then on means it was deleted there."
  (make-sides "" #f (sides-data s) (sides-sent s) (sides-problem s) (sides-server s)))

(define (changed-here s data)
  "Returns S with DATA put in place of what is here."
  (if (and (eq? 'refused (sides-problem s)) (%same-bytes? data (sides-base s)))
      (%settled (sides-etag s) (sides-base s) data)
      (make-sides (sides-etag s) (sides-base s) data (sides-sent s) (sides-problem s) (sides-server s))))

(define (deleted-here s)
  "Returns S with the event deleted here, or #f when there is nothing to tell a server."
  (cond
    [(and (not (sides-base s)) (not (sides-sent s))) #f]
    [(eq? 'gone-there (sides-problem s)) #f]
    [else (make-sides (sides-etag s) (sides-base s) #f (sides-sent s) #f #f)]))

(define (%check who s problem)
  (unless (eq? problem (sides-problem s)) (assertion-violation who "no such question is open" (sides-problem s))))

(define (%resolved s data)
  (let ([server (sides-server s)])
    (%settled (sides-etag s) server (if (calendar/merge:same? data server) server data))))

(define (keep-mine s)
  "Returns the conflict S with mine for every field both changed, and the other changes of both."
  (%check 'calendar/reconcile:keep-mine s 'conflict)
  (%resolved s (calendar/merge:keep-mine (sides-base s) (sides-data s) (sides-server s))))

(define (keep-theirs s)
  "Returns the conflict S with the server's for every field both changed, and the other changes of both."
  (%check 'calendar/reconcile:keep-theirs s 'conflict)
  (%resolved s (calendar/merge:keep-theirs (sides-base s) (sides-data s) (sides-server s))))

(define (put-back s)
  "Returns the refused S as the server has it, or #f when it never had it."
  (%check 'calendar/reconcile:put-back s 'refused)
  (and (sides-base s) (%settled (sides-etag s) (sides-base s) (sides-base s))))

(define (send-again s)
  "Returns the refused S, to be sent again."
  (%check 'calendar/reconcile:send-again s 'refused)
  (make-sides (sides-etag s) (sides-base s) (sides-data s) #f #f #f))

(define (keep-version s)
  "Returns S, deleted on the server, as a new event to be sent."
  (%check 'calendar/reconcile:keep-version s 'gone-there)
  (%settled #f #f (sides-data s)))

(define (undeleted s data)
  "Returns S, deleted here and changed on the server, with DATA, the two merged, in place of both."
  (%check 'calendar/reconcile:undeleted s 'changed-there)
  (%resolved s data))

(define (delete-anyway s)
  "Returns S, deleted here and changed on the server, as to be deleted there."
  (%check 'calendar/reconcile:delete-anyway s 'changed-there)
  (%settled (sides-etag s) (sides-server s) #f))

(define (keep-servers s)
  "Returns S, deleted here and changed on the server, as the server has it."
  (%check 'calendar/reconcile:keep-servers s 'changed-there)
  (%settled (sides-etag s) (sides-server s) (sides-server s)))

(define (take-server s)
  "Returns the conflict S as the server has it, what was changed here given up."
  (%check 'calendar/reconcile:take-server s 'conflict)
  (%settled (sides-etag s) (sides-server s) (sides-server s)))
