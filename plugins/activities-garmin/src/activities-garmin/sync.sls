#!tuna
(plugin (activities-garmin sync))
(import (activities-garmin key) (activities-garmin requests) (activities-garmin ledger) (activities-garmin listing)
        (activities-garmin summary) (activities-garmin zip) (activities-garmin on-thread)
        (activities store) (timers) (hooks) (options) (tables) (plugins) (only (store) try-lock-file! unlock! lock-mode))

(define %self (current-owner))

(options:define-option host "personal.connectapi.garmin.com"
  (lambda (v) (and (activities-garmin/requests:base-url v) #t))
  "The host of Garmin's Personal API; personal.connectapi.garmin.cn for an account in China.")

(options:define-option interval 900 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The seconds between checks for new workouts.")

(hooks:define-hook state-changed "Called after what activities-garmin/sync:status returns may have changed.")
(hooks:define-hook refused "Called once when Garmin refuses the key, which stops the syncing until there is another.")

(define %page-size 100)
;; A page starts this far before the end of the last, or an activity deleted
;; while the list is read would move one past unread.
(define %overlap 10)
(define %recent-days 30)
(define %day 86400)
(define %longest-wait 3600)
(define %giver "Garmin Connect")

(define %running #f)
(define %again #f)
(define %connection #f)
(define %connection-for #f)
(define %timer #f)
(define %retry #f)
(define %next-check #f)

(define (%now) (time-second (current-time 'time-utc)))

(define (%ledger proc)
  (activities-garmin/on-thread:call (lambda () (activities-garmin/ledger:call proc))))

(define (%base) (activities-garmin/requests:base-url (host)))

(define (key-page)
  "Returns the address of the page where a key is made."
  (activities-garmin/requests:key-page (or (%base) "")))

(define (%generation db) (or (activities-garmin/ledger:meta db "key") "0"))

(define (%new-generation! db)
  (activities-garmin/ledger:set-meta! db "key" (+ 1 (or (activities-garmin/ledger:meta-number db "key") 0))))

(define (%clear-wait! db)
  (for-each (lambda (name) (activities-garmin/ledger:set-meta! db name #f)) '("wait-until" "wait-text" "wait-asked")))

(define (%clear-faults! db)
  (%clear-wait! db)
  (activities-garmin/ledger:set-meta! db "faults" #f))

(define (%drop-connection!)
  (when %connection
    (let ([c %connection])
      (set! %connection #f)
      (set! %connection-for #f)
      (fork-task (lambda (restore) (activities-garmin/requests:close! c))))))

(define (%connection! generation)
  "Returns the connection for the key of GENERATION and the host, keeping its token as long as both stay."
  (let ([wanted (cons (%base) generation)])
    (unless (and %connection (equal? wanted %connection-for))
      (%drop-connection!)
      (let ([base (car wanted)] [key (activities-garmin/key:read-key)])
        (unless base (errorf 'activities-garmin "the host option names no host the key may go to"))
        (unless key (errorf 'activities-garmin "the key cannot be read"))
        (set! %connection (activities-garmin/requests:make-connection base key))
        (set! %connection-for wanted)))
    %connection))

;; ---- the list

(define (%date seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d-~2,'0d-~2,'0d" (date-year d) (date-month d) (date-day d))))

(define (%list! c full? stopped?)
  (let ([since (and (not full?) (%date (- (%now) (* (+ %recent-days 1) %day))))]
        [stamp (%ledger (lambda (db)
                          (let ([stamp (or (activities-garmin/ledger:meta-number db "stamp") 0)])
                            (if full?
                                (begin (activities-garmin/ledger:set-meta! db "stamp" (+ stamp 1)) (+ stamp 1))
                                stamp))))]
        [seen (make-eqv-hashtable)])
    (let page ([start 0])
      (unless (stopped?)
        (let-values ([(objects workouts)
                      (activities-garmin/on-thread:call
                        (lambda ()
                          (let ([objects (activities-garmin/requests:list-page c start %page-size since)])
                            (values (length objects)
                              (filter values (map activities-garmin/listing:read-workout objects))))))])
          (let ([fresh (filter (lambda (w) (not (hashtable-ref seen (activities-garmin/listing:workout-id w) #f))) workouts)])
            (for-each (lambda (w) (hashtable-set! seen (activities-garmin/listing:workout-id w) #t)) fresh)
            (%ledger (lambda (db)
                       (activities-garmin/ledger:note-listed! db workouts stamp)
                       (activities-garmin/ledger:set-meta! db "phase-at" (%now))))
            (state-changed)
            ;; A page with nothing new ends the list, as an empty one does.
            (cond
              [(pair? fresh) (page (+ start (if (> objects %overlap) (- objects %overlap) objects)))]
              [else
               (%ledger (lambda (db)
                          (when full?
                            (activities-garmin/ledger:finish-full! db stamp)
                            (activities-garmin/ledger:set-meta! db "last-full" (%now)))
                          (activities-garmin/ledger:set-meta! db "last-check" (%now))))
               (state-changed)])))))))

(define (%due? name seconds)
  (let ([last (%ledger (lambda (db) (activities-garmin/ledger:meta-number db name)))]
        [now (%now)])
    ;; A time ahead of the clock, which was set back, is due.
    (or (not last) (>= (- now last) seconds) (> last now))))

;; ---- what activities is told

(define (%set-given! recordings said)
  (let-values ([(title description figures) (apply values said)])
    (for-each
      (lambda (id)
        ;; One activities no longer knows must not hold up every other.
        (guard (c [(assertion-violation? c) (report c)])
          (activities/store:set-given! id %giver title description
            ;; Garmin's figures of a multisport workout are of no one part.
            (if (null? (cdr recordings)) figures '()))))
      recordings)))

(define (%summary-name id) (format "~a.~a" id activities-garmin/summary:extension))

(define (%tell-changes!)
  (for-each
    (lambda (row)
      (let-values ([(id recordings said told summary kept) (apply values row)])
        (when (and kept (not (string=? kept summary)) (pair? recordings))
          (let ([outcome (activities/store:replace-bytes! (car recordings) (%summary-name id) (string->utf8 summary))])
            (when (eq? 'unread (activities/store:outcome-status outcome))
              (report (condition (make-error) (make-who-condition 'activities-garmin)
                        (make-message-condition (activities/store:outcome-reason outcome))))))
          (%ledger (lambda (db) (activities-garmin/ledger:kept! db id summary))))
        (unless (equal? said told)
          (when (pair? recordings) (%set-given! recordings (read (open-input-string said))))
          (%ledger (lambda (db) (activities-garmin/ledger:told! db id said))))))
    (%ledger activities-garmin/ledger:changed)))

;; ---- one activity

;; The names and contents of the entries of BYTES, a zip file, that one of
;; EXTENSIONS names, or a string that says why there is none to give.
(define (%files bytes extensions)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (activities/store:raised-reason c)])
    (let loop ([entries (activities-garmin/zip:entries bytes)] [found '()])
      (if (null? entries)
          (reverse found)
          (let* ([name (path-last (car (car entries)))]
                 [extension (activities/store:extension name)])
            (cond
              [(member extension extensions)
               (loop (cdr entries) (cons (cons name ((cdr (car entries)))) found))]
              [(member extension '("fit" "gpx" "tcx"))
               (format "no plugin reads .~a files" extension)]
              [else (loop (cdr entries) found)]))))))

(define (%store! id files summary)
  "Imports FILES, or the summary when the activity has none, then keeps and tells what became of it."
  (let* ([summary? (null? files)]
         [files (if summary? (list (cons (%summary-name id) (string->utf8 summary))) files)]
         [outcomes (map (lambda (file) (activities/store:import-bytes! (car file) (cdr file))) files)]
         [unread (find (lambda (o) (eq? 'unread (activities/store:outcome-status o))) outcomes)])
    (if unread
        (%ledger (lambda (db) (activities-garmin/ledger:failed! db id (activities/store:outcome-reason unread))))
        (begin
          (%ledger (lambda (db)
                     (activities-garmin/ledger:held! db id (apply append (map activities/store:outcome-recordings outcomes))
                       (and summary? summary))))
          (%tell-changes!)))))

(define (%fetch! c id summary)
  (let ([failed (lambda (reason) (%ledger (lambda (db) (activities-garmin/ledger:failed! db id reason))))]
        [faulted (lambda (reason) (%ledger (lambda (db) (activities-garmin/ledger:faulted! db id reason))))])
    (guard (f [(activities-garmin/requests:failure? f)
               (case (activities-garmin/requests:failure-kind f)
                 [(item) (failed (activities-garmin/requests:failure-text f))]
                 [(fault) (faulted (activities-garmin/requests:failure-text f)) (raise f)]
                 [else (raise f)])]
              [(not (or (cancelled? f) (warning-only? f)))
               (faulted (activities/store:raised-reason f))
               (raise f)])
      (let* ([extensions (map car (tables:entries activities/store:formats))]
             [files (activities-garmin/on-thread:call
                      (lambda ()
                        (let ([bytes (activities-garmin/requests:download c id)])
                          (if bytes (%files bytes extensions) '()))))])
        (%ledger (lambda (db) (activities-garmin/ledger:set-meta! db "faults" #f)))
        (if (string? files) (failed files) (%store! id files summary))))))

;; ---- a run

(define (%sync! force)
  (let* ([generation (%ledger %generation)]
         [c (%connection! generation)]
         [stopped? (lambda ()
                     (or (not (activities-garmin/key:kept?))
                         (%ledger (lambda (db)
                                    (or (equal? "1" (activities-garmin/ledger:meta db "paused"))
                                        (not (equal? generation (%generation db))))))))]
         [list! (lambda (full?)
                  (%ledger (lambda (db)
                             (activities-garmin/ledger:set-meta! db "phase" "list")
                             (activities-garmin/ledger:set-meta! db "phase-at" (%now))))
                  (state-changed)
                  (%list! c full? stopped?)
                  (%tell-changes!))])
    (list! (or (eq? force 'full) (%due? "last-full" %day)))
    (let loop ()
      (unless (stopped?)
        ;; A workout just saved need not wait for a long history.
        (when (%due? "last-check" (interval)) (list! (%due? "last-full" %day)))
        (let ([next (%ledger activities-garmin/ledger:next-wanted)])
          (when next
            (%ledger (lambda (db)
                       (activities-garmin/ledger:set-meta! db "phase" "fetch")
                       (activities-garmin/ledger:set-meta! db "phase-at" (%now))))
            (%fetch! c (car next) (caddr next))
            (state-changed)
            (loop)))))))

(define (%retry-at! seconds)
  (when %retry (timers:cancel! %retry))
  (set! %retry
    (call-as-owner %self
      (lambda () (timers:run-after seconds (lambda () (set! %retry #f) (run!)))))))

(define (%failed! c)
  (let-values ([(kind text asked)
                (if (activities-garmin/requests:failure? c)
                    (values (activities-garmin/requests:failure-kind c) (activities-garmin/requests:failure-text c)
                      (activities-garmin/requests:failure-seconds c))
                    (begin
                      (report c)
                      (values 'fault (activities/store:raised-reason c) #f)))])
    (cond
      [(eq? kind 'refused)
       (%ledger (lambda (db)
                  (%clear-faults! db)
                  (activities-garmin/ledger:set-meta! db "refused" "1")))
       (refused)]
      [else
       (let ([seconds
              (%ledger
                (lambda (db)
                  (let* ([faults (or (activities-garmin/ledger:meta-number db "faults") 0)]
                         [seconds (if asked
                                      (max 1 (min asked %day))
                                      (min %longest-wait (* 60 (expt 2 (min faults 10)))))])
                    (activities-garmin/ledger:set-meta! db "faults" (+ faults 1))
                    (activities-garmin/ledger:set-meta! db "wait-until" (+ (%now) seconds))
                    (activities-garmin/ledger:set-meta! db "wait-text" text)
                    (activities-garmin/ledger:set-meta! db "wait-asked" (and asked 1))
                    seconds)))])
         (%retry-at! seconds))])))

(define (%run-locked! force)
  (let-values ([(idle? wait asked?)
                (%ledger
                  (lambda (db)
                    (activities-garmin/ledger:set-meta! db "phase" #f)
                    (values (or (equal? "1" (activities-garmin/ledger:meta db "paused"))
                                (equal? "1" (activities-garmin/ledger:meta db "refused")))
                      (activities-garmin/ledger:meta-number db "wait-until")
                      (activities-garmin/ledger:meta db "wait-asked"))))])
    (let ([left (and wait (- wait (%now)))])
      (cond
        [idle? (void)]
        ;; Asked for, a check does not sit out a wait of its own.
        [(and left (> left 0) (not (and force (not asked?))))
         (%retry-at! left)]
        [else
         (guard (c [(not (or (cancelled? c) (warning-only? c))) (%failed! c)])
           (%ledger %clear-wait!)
           (%sync! force)
           (%ledger %clear-faults!))]))))

(define (%lock-path) (string-append (plugins:data-folder) "/activities-garmin/sync.lock"))

(define (%run-once! force)
  (when (activities-garmin/key:kept?)
    (activities-garmin/key:make-folder!)
    (let ([lock (try-lock-file! (%lock-path) (lock-mode exclusive))])
      (when lock
        (let ([held? #t])
          (activities-garmin/on-thread:after
            (lambda () (%run-locked! force))
            (lambda ()
              (when held?
                (set! held? #f)
                (activities-garmin/ledger:call (lambda (db) (activities-garmin/ledger:set-meta! db "phase" #f)))
                (unlock! lock)))))))))

(define (%stronger a b) (cond [(or (eq? a 'full) (eq? b 'full)) 'full] [(or a b) 'now] [else #f]))

(define run!
  (case-lambda
    [() (run! #f)]
    [(force)
     "Syncs in a task of its own, unless paused, refused or told to wait. FORCE is #f, now, which also ends a wait Garmin did not ask for, or full, which reads the whole list too."
     (unless (memq force '(#f now full)) (assertion-violation 'activities-garmin/sync:run! "not #f, now or full" force))
     (if %running
         (set! %again (list (%stronger force (and %again (car %again)))))
         (set! %running
           (call-as-owner %self
             (lambda ()
               (spawn-task
                 (lambda (restore)
                   (activities-garmin/on-thread:after
                     (lambda ()
                       ;; The task may start after another run! was asked.
                       (let loop ([force force])
                         (let ([force (if %again (%stronger force (car %again)) force)])
                           (set! %again #f)
                           (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
                             (%run-once! force)))
                         (when %again (loop (car %again)))))
                     (lambda () (set! %running #f)))
                   (state-changed)))))))]))

(define (running?) "Returns whether this Tuna is syncing." (and %running #t))

(define (wait!)
  "Pauses until this Tuna is not syncing."
  (when %running (join-task %running)))

(define (%stop-timers!)
  (when %timer (timers:cancel! %timer) (set! %timer #f))
  (when %retry (timers:cancel! %retry) (set! %retry #f))
  (set! %next-check #f))

(define (start!)
  "Syncs now and every activities-garmin/sync:interval seconds, when there is a key."
  (cond
    [(not (activities-garmin/key:kept?)) (%stop-timers!)]
    [else
     (when %timer (timers:cancel! %timer))
     (set! %next-check (+ (%now) (interval)))
     (set! %timer
       (call-as-owner %self
         (lambda ()
           (timers:run-after (interval)
             (lambda ()
               (set! %next-check (+ (%now) (interval)))
               (run!))
             (interval)))))
     (run!)]))

;; ---- what the user does

(define (check!)
  "Reads the whole list and fetches what is missing, now."
  (%ledger (lambda (db) (activities-garmin/ledger:set-meta! db "last-full" #f)))
  (unless %timer (start!))
  (run! 'full))

(define (try-key! key)
  "Asks Garmin for a token with KEY, and keeps the key only when it gives one. Returns accepted, or the failure's kind and text."
  (let ([base (%base)])
    (if (not base)
        (values 'fault "the host option names no host the key may go to")
        (let ([c (activities-garmin/requests:make-connection base key)])
          (guard (f [(activities-garmin/requests:failure? f)
                     (values (activities-garmin/requests:failure-kind f) (activities-garmin/requests:failure-text f))])
            (activities-garmin/on-thread:after
              (lambda () (activities-garmin/on-thread:call (lambda () (activities-garmin/requests:token! c))))
              (lambda () (fork-task (lambda (restore) (activities-garmin/requests:close! c)))))
            (activities-garmin/on-thread:call (lambda () (activities-garmin/key:save! key)))
            (%ledger
              (lambda (db)
                (%clear-faults! db)
                (activities-garmin/ledger:set-meta! db "refused" #f)
                (activities-garmin/ledger:set-meta! db "last-full" #f)
                (%new-generation! db)))
            (start!)
            (state-changed)
            (values 'accepted #f))))))

(define (forget-key!)
  "Deletes the key and stops syncing. Every workout stays."
  (activities-garmin/key:forget!)
  (%stop-timers!)
  (%ledger (lambda (db)
             (%clear-faults! db)
             (activities-garmin/ledger:set-meta! db "refused" #f)
             (%new-generation! db)))
  (when %connection (activities-garmin/requests:cancel! %connection))
  (%drop-connection!)
  (state-changed))

(define (set-paused! paused?)
  "Pauses the syncing, or goes on with it, in every Tuna on these data."
  (%ledger (lambda (db) (activities-garmin/ledger:set-meta! db "paused" (and paused? 1))))
  (unless paused?
    (if %timer (run! 'now) (start!)))
  (state-changed))

(define (retry! id)
  "Fetches the failed activity ID again, or every failed one when ID is #f."
  (%ledger (lambda (db) (activities-garmin/ledger:retry! db id)))
  (state-changed)
  (run! 'now))

;; ---- how it stands

(define (status)
  "Returns how the syncing stands, as an association list: whether there is a key, is paused or refused, until when and why it waits, what it does, when it last checked and checks next, how many activities are listed, held, deleted here, failed and still to fetch, and those that arrived last and failed."
  (let* ([kept? (activities-garmin/key:kept?)]
         [there? (activities-garmin/ledger:exists?)]
         [read (if there?
                   (%ledger
                     (lambda (db)
                       (list (activities-garmin/ledger:meta db "paused") (activities-garmin/ledger:meta db "refused")
                         (activities-garmin/ledger:meta-number db "wait-until") (activities-garmin/ledger:meta db "wait-text")
                         (activities-garmin/ledger:meta db "phase") (activities-garmin/ledger:meta-number db "phase-at")
                         (activities-garmin/ledger:meta-number db "last-check")
                         (activities-garmin/ledger:meta-number db "last-full")
                         (activities-garmin/ledger:count db #f) (activities-garmin/ledger:count db "held")
                         (activities-garmin/ledger:count db "failed") (activities-garmin/ledger:count db "wanted")
                         (activities-garmin/ledger:held db) (activities-garmin/ledger:arrived db 40)
                         (activities-garmin/ledger:failures db))))
                   (list #f #f #f #f #f #f #f #f 0 0 0 0 '() '() '()))])
    (let-values ([(paused refused wait wait-text phase phase-at last-check last-full listed held failed wanted
                    held-recordings arrived failures)
                  (apply values read)])
      (let* ([away (let ([table (make-eqv-hashtable)])
                     (for-each (lambda (id) (hashtable-set! table id #t))
                       (activities/store:deleted-recordings (apply append (map cdr held-recordings))))
                     table)]
             [away? (lambda (recordings)
                      (and (pair? recordings) (for-all (lambda (id) (hashtable-ref away id #f)) recordings)))]
             [deleted (length (filter (lambda (h) (away? (cdr h))) held-recordings))]
             [now (%now)]
             [waiting? (and wait (> wait now))])
        `((key . ,kept?)
          (paused . ,(equal? paused "1"))
          (refused . ,(equal? refused "1"))
          (wait-until . ,(and waiting? wait))
          (wait-text . ,(and waiting? wait-text))
          (phase . ,(and phase phase-at (< (- now phase-at) 900) (string->symbol phase)))
          (last-check . ,last-check)
          (next-check . ,(and kept? (not (equal? paused "1")) (not (equal? refused "1"))
                              (if waiting? wait (or %next-check (and last-check (+ last-check (interval)))))))
          (history-read . ,(and last-full #t))
          (listed . ,listed)
          (held . ,(- held deleted))
          (deleted . ,deleted)
          (failed . ,failed)
          (wanted . ,wanted)
          (arrived . ,(let loop ([rest arrived] [n 10] [out '()])
                        (cond
                          [(or (null? rest) (= n 0)) (reverse out)]
                          [(away? (cdr (assq 'recordings (car rest)))) (loop (cdr rest) n out)]
                          [else (loop (cdr rest) (- n 1) (cons (car rest) out))])))
          (failures . ,failures))))))

(hooks:add! options:changed
  (lambda (option value)
    (when (and (eq? option interval) %timer)
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (start!))))))))
