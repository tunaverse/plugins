#!tuna
(plugin (calendar sync))
(import (calendar store) (calendar accounts) (calendar caldav) (calendar merge) (calendar reconcile) (calendar event) (calendar text) (calendar on-thread)
        (calendar secrets)
        (timers) (hooks) (options) (plugins) (only (store) try-lock-file! unlock! lock-mode) (ask) (only (ical) ical-not-calendar-error?)
        (only (datetime) make-instant instant->zoned-date-time zoned-date-time-hour zoned-date-time-minute))

(define %self (current-owner))

(options:define-option interval 300 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The seconds between syncs with the servers.")

(hooks:define-hook state-changed "Called after what calendar/sync:state says of an account changed.")

(define %batch 50)
;; Kept in the database, where remember-failures! looks for these words.
(define %refused "the server refused the password")
(define %day 86400)
(define %most-pages 10000)

(define %states (make-eqv-hashtable))
(define %fetched (make-eqv-hashtable))
(define %discovered (make-eqv-hashtable))
(define %not-before (make-eqv-hashtable))
(define %backoff (make-eqv-hashtable))
(define %said (make-eqv-hashtable))
(define %wanted-host (make-eqv-hashtable))
(define %skipped (make-hashtable string-hash string=?))
(define %shared (make-hashtable string-hash string=?))

(define %running #f)
(define %again #f)
(define %timer #f)
(define %timer-interval #f)
(define %retry #f)
(define %soon #f)
(define %unreached 0)
(define %noted 0)

(define (%now) (time-second (current-time 'time-utc)))

;; A wait is measured so that setting the computer's clock does not stretch it.
(define (%clock) (time-second (current-time 'time-monotonic)))

(define (time-text seconds)
  "Returns the time of day SECONDS since 1970 was, in the zone shown."
  (let ([at (instant->zoned-date-time (make-instant seconds 0) (calendar/store:shown-zone))])
    (calendar/text:time (+ (* 60 (zoned-date-time-hour at)) (zoned-date-time-minute at)))))

(define (state id)
  "Returns how the account numbered ID stands: #f, syncing, offline, sign-in, or why its last sync failed."
  (hashtable-ref %states id #f))

(define (fetched id)
  "Returns how many events the run going on has fetched of the account numbered ID."
  (hashtable-ref %fetched id 0))

(define (running?) "Returns whether a sync is going on." (and %running #t))

(define (wanted-host id)
  "Returns the host the account numbered ID was sent to and may not give its password, or #f."
  (hashtable-ref %wanted-host id #f))

(define (shared? url) "Returns whether the calendar at URL is shared with others." (hashtable-ref %shared url #f))

(define (note-shared! calendars)
  "Takes from CALENDARS, as calendar/caldav:discover gives them, which ones are shared."
  (for-each (lambda (c)
              (if (calendar/caldav:calendar-shared? c)
                  (hashtable-set! %shared (calendar/caldav:calendar-url c) #t)
                  (hashtable-delete! %shared (calendar/caldav:calendar-url c))))
    calendars))

(define (listed-calendar c)
  "Returns the calendar C of calendar/caldav:discover as calendar/store takes one."
  (calendar/store:make-found (calendar/caldav:calendar-url c) (calendar/caldav:calendar-name c) (calendar/caldav:calendar-color c)
    (calendar/caldav:calendar-writable? c) (calendar/caldav:calendar-sync? c)))

(define (%set-state! id value)
  (if value (hashtable-set! %states id value) (hashtable-delete! %states id))
  (state-changed))

(define (%say-once! account text)
  (unless (equal? text (hashtable-ref %said (calendar/store:account-id account) #f))
    (hashtable-set! %said (calendar/store:account-id account) text)
    (ask:message (string-append (calendar/store:account-name account) ": " text))))

;; Each batch redraws the screen, so a long fetch tells of itself once a
;; second.
(define (%note-change!)
  (let ([now (current-time 'time-monotonic)])
    (when (>= (- (time-second now) %noted) 1)
      (set! %noted (time-second now))
      (calendar/store:notify!)
      (state-changed))))

(define (%tell-skipped! calendar name why)
  (let ([key (format "~a/~a" (calendar/store:calendar-id calendar) name)])
    (unless (hashtable-ref %skipped key #f)
      (hashtable-set! %skipped key #t)
      (ask:message
        (string-append
          (or (calendar/secrets:shown
                (format "~a: ~a" (calendar/store:calendar-name calendar) (calendar/event:clean name)))
              "An entry of a calendar")
          why)))))

(define (%say-notes! account notes)
  (for-each
    (lambda (note)
      (let ([title (or (calendar/secrets:shown (cdr note)) "An event")])
        (ask:message
          (string-append (calendar/store:account-name account) ": "
            (case (car note)
              [(merged) (string-append "Merged changes to " title)]
              [(conflict) (string-append title " was changed here and on the server; neither is overwritten")]
              [(gone-there) (string-append title " was deleted on the server; what you changed is kept")]
              [(changed-there) (string-append title " was changed on the server, so it is not deleted")]
              [(kept-differently) (string-append "The server keeps " title " differently from what was sent")]
              [(not-kept) (string-append "The server did not keep the change to " title)]
              [(refused) (string-append title " was not sent; open it to see why")]
              [(not-moved) (string-append title " was not moved, since the calendar it was moving to is gone")])))))
    notes))

(define (%split list n)
  (let loop ([rest list] [k 0] [taken '()])
    (if (or (null? rest) (= k n))
        (values (reverse taken) rest)
        (loop (cdr rest) (+ k 1) (cons (car rest) taken)))))

;; What the server says of one resource or one calendar, which the others can
;; be fetched without. Anything else ends the account's run.
(define (%one-only? c)
  (and (calendar/caldav:failure? c)
       (memq (calendar/caldav:failure-kind c) '(status damaged too-large redirects address insecure))
       #t))

(define (%fetch session url members)
  "Returns the entries of MEMBERS, the names of those gone meanwhile, and, for each the server will not give, its name and the failure."
  (calendar/on-thread:call
    (lambda ()
      (let* ([entries (calendar/caldav:multiget session url (map cadr members))]
             [given (let ([table (make-hashtable string-hash string=?)])
                      (for-each (lambda (e) (hashtable-set! table (car e) #t)) entries)
                      table)])
        (let loop ([rest (remp (lambda (m) (hashtable-ref given (car m) #f)) members)]
                   [entries entries] [gone '()] [refused '()])
          (if (null? rest)
              (list entries gone refused)
              (let ([name (car (car rest))])
                (let-values ([(etag text failure)
                              (guard (c [(%one-only? c) (values #f #f c)])
                                (let-values ([(etag text) (calendar/caldav:fetch session url (cadr (car rest)))])
                                  (values etag text #f)))])
                  (cond
                    [failure (loop (cdr rest) entries gone (cons (cons name failure) refused))]
                    [text (loop (cdr rest) (cons (list name etag text) entries) gone refused)]
                    [else (loop (cdr rest) entries (cons name gone) refused)])))))))))

;; Each batch is kept as it comes, and the token and the time of the listing
;; with the last, so a run that is cut goes on where it was.
(define (%apply! session account calendar folder members removed token listed)
  (let ([id (calendar/store:calendar-id calendar)]
        [account-id (calendar/store:account-id account)]
        [missed? #f])
    (let loop ([members members] [removed removed])
      (let-values ([(batch rest) (%split members %batch)])
        (let*-values ([(got) (if (null? batch) (list '() '() '()) (%fetch session folder batch))]
                      [(entries gone refused) (apply values got)]
                      [(last?) (null? rest)])
          (for-each (lambda (r)
                      (%tell-skipped! calendar (car r)
                        (string-append " could not be fetched: " (calendar/caldav:failure-text (cdr r)) ", so it is skipped")))
            refused)
          (let-values ([(there? changed unreadable notes)
                        (calendar/store:take-server! id entries (append removed gone) (and last? token) (and last? listed))])
            (when (or (pair? refused) (pair? unreadable))
              (set! missed? #t))
            (when there?
              (%say-notes! account notes)
              (for-each (lambda (name) (%tell-skipped! calendar name " is no calendar text, so it is skipped")) unreadable)
              (hashtable-update! %fetched account-id (lambda (n) (+ n (length entries))) 0)
              (when (> changed 0) (%note-change!))
              (unless last? (loop rest '())))))))
    ;; The token has gone past what was not fetched, which a listing of all
    ;; the calendar finds again.
    (when missed? (calendar/store:relist! id))))

(define (%changed-members known listing)
  (remp (lambda (m) (and (caddr m) (equal? (hashtable-ref known (car m) #f) (caddr m)))) listing))

(define (%list-all! session account calendar)
  (let* ([url (calendar/store:calendar-url calendar)]
         [got (calendar/on-thread:call
                (lambda ()
                  ;; The token is read before the listing, so that what
                  ;; changes between the two is told of again.
                  (let ([token (if (calendar/store:calendar-sync? calendar) (calendar/caldav:collection-token session url) "")])
                    (let-values ([(listing folder) (calendar/caldav:list-members session url)])
                      (list token listing folder)))))]
         [known (calendar/store:members (calendar/store:calendar-id calendar))]
         [here (make-hashtable string-hash string=?)])
    (let-values ([(token listing folder) (apply values got)])
      (for-each (lambda (m) (hashtable-set! here (car m) #t)) listing)
      (%apply! session account calendar folder (%changed-members known listing)
        (filter (lambda (name) (not (hashtable-ref here name #f))) (vector->list (hashtable-keys known)))
        token (%now)))))

;; Returns #f when the server no longer knows the token.
(define (%list-changes! session account calendar)
  (let ([url (calendar/store:calendar-url calendar)])
    (let loop ([token (calendar/store:calendar-token calendar)] [pages 0])
      (let ([got (calendar/on-thread:call
                   (lambda ()
                     (let-values ([(changes new truncated? folder) (calendar/caldav:sync-changes session url token)])
                       (and changes (list changes new truncated? folder)))))])
        (and got
             (let-values ([(changes new truncated? folder) (apply values got)])
               (let ([known (calendar/store:members (calendar/store:calendar-id calendar))])
                 (%apply! session account calendar folder
                   (%changed-members known (remp cadddr changes))
                   (filter (lambda (name) (hashtable-ref known name #f)) (map car (filter cadddr changes)))
                   new #f)
                 (if (and truncated? (not (string=? new token)) (< pages %most-pages))
                     (loop new (+ pages 1))
                     #t))))))))

(define (%pull! session account calendar)
  (let ([listed (calendar/store:calendar-listed calendar)] [now (%now)])
    ;; A full listing once a day: some servers answer a token they never gave.
    ;; A new event sent with no answer is looked for in all of it, since the
    ;; server may have kept it under a name of its own.
    (unless (and (calendar/store:calendar-sync? calendar)
                 (not (string=? "" (calendar/store:calendar-token calendar)))
                 (< (- now %day) listed) (<= listed now)
                 (not (calendar/store:in-flight-creates? (calendar/store:calendar-id calendar)))
                 (%list-changes! session account calendar))
      (%list-all! session account calendar))))

(define (%of account)
  (filter (lambda (c) (and (eqv? (calendar/store:calendar-account c) (calendar/store:account-id account))
                           (not (calendar/store:calendar-gone? c))))
    (calendar/store:calendars)))

(define (%discover! session account)
  (let* ([known (map calendar/store:calendar-url (%of account))]
         [got (calendar/on-thread:call
                (lambda ()
                  (let-values ([(home addresses calendars)
                                (calendar/caldav:discover session (calendar/store:account-url account))])
                    (let ([listed (map calendar/caldav:calendar-url calendars)])
                      (list home addresses calendars
                        (or (string=? (calendar/store:account-url account) (calendar/accounts:icloud-url))
                            (calendar/caldav:mails-guests? session home))
                        (map (lambda (url) (cons url (calendar/caldav:calendar-gone session url)))
                          (remp (lambda (url) (member url listed)) known))))))) ])
    (let-values ([(home addresses calendars mails? missing) (apply values got)])
      (note-shared! calendars)
      ;; One that answers from another address the server lists has moved.
      (for-each (lambda (m)
                  (when (and (string? (cdr m))
                             (exists (lambda (c) (string=? (cdr m) (calendar/caldav:calendar-url c))) calendars))
                    (calendar/store:move-calendar! (calendar/store:account-id account) (car m) (cdr m))))
        missing)
      (%say-notes! account
        (calendar/store:set-calendars! (calendar/store:account-id account) home addresses (map listed-calendar calendars)
          mails? (map car (filter (lambda (m) (eq? 'gone (cdr m))) missing))))
      (hashtable-set! %discovered (calendar/store:account-id account) (%now))
      (calendar/store:notify!))))

(define (%allow-writes! session account)
  (calendar/caldav:allow-writes! session
    (map calendar/store:calendar-url (filter calendar/store:calendar-writable? (%of account)))))

(define (%pull-all! session account)
  "Pulls every calendar of ACCOUNT, going on past one that fails, and returns those that did, each a pair of the calendar and the failure."
  (let loop ([rest (%of account)] [failed '()])
    (if (null? rest)
        (reverse failed)
        (loop (cdr rest)
          (guard (c [(%one-only? c) (cons (cons (car rest) c) failed)])
            (%pull! session account (car rest))
            failed)))))

(define (%get session row)
  (let ([url (calendar/store:calendar-url (calendar/store:outgoing-calendar row))]
        [name (calendar/store:outgoing-name row)])
    (let ([got (calendar/on-thread:call
                 (lambda ()
                   (let-values ([(etag data) (calendar/caldav:fetch session url (calendar/caldav:member-url url name))])
                     (cons etag data))))])
      (values (car got) (cdr got)))))

(define (%write! session row write)
  "Calls WRITE with the URL of ROW's calendar and its name, and returns the status and what the server said when it did not take it, or #f."
  (let ([url (calendar/store:calendar-url (calendar/store:outgoing-calendar row))]
        [name (calendar/store:outgoing-name row)])
    (let ([got (calendar/on-thread:call
                 (lambda ()
                   (let-values ([(status words) (write url name)])
                     (cons status words))))])
      (values (car got) (cdr got)))))

(define (%note! account note)
  (when note (%say-notes! account (list note))))

(define (%shown-or-missing! account id etag data)
  (%note! account (if data (calendar/store:shown! id etag data #f) (calendar/store:missing! id))))

;; The server's words, told apart from what is decided here.
(define (%answered-words words)
  (format "The server answered: ~a." words))

;; A write the server did not take, its event there as it was, USED being the
;; version it was to replace, would only be refused again.
(define (%refused-if-unmoved! account id sent used there words)
  (let ([row (calendar/store:outgoing id)])
    (when (and row (not (calendar/store:outgoing-problem row))
               (let ([data (calendar/store:outgoing-data row)] [base (calendar/store:outgoing-base row)])
                 (if (fx= 0 (bytevector-length sent))
                     (and (not data) base)
                     (and (equal? sent data) (not (equal? data base)))))
               (or (not used) (equal? used there) (equal? there "")))
      (%note! account (calendar/store:refused! id sent (%answered-words words))))))

(define (%put! session account row)
  (let* ([id (calendar/store:outgoing-id row)]
         [etag (and (calendar/store:outgoing-base row) (calendar/store:outgoing-etag row))])
    (if (equal? etag "")
        (%note! account (calendar/store:refused! id (calendar/store:outgoing-data row)
                          "The server gives no version of it to change, so nothing was sent."))
        (let ([sent (calendar/store:sending! id)])
          (when sent
            (let-values ([(status words)
                          (%write! session row (lambda (url name) (calendar/caldav:put! session url name sent etag)))])
              ;; Kept before the server is asked, so that a new event it then
              ;; does not have was deleted there, and is not sent again.
              (unless (or words etag)
                (calendar/store:answered! id))
              ;; A server may say yes and keep something else, so what it
              ;; has is asked for after every write.
              (let-values ([(new-etag data) (%get session row)])
                (cond
                  [data
                   (%note! account (calendar/store:shown! id new-etag data (not words)))
                   (when words (%refused-if-unmoved! account id sent etag new-etag words))]
                  ;; A new event may be kept under another name, which a
                  ;; listing of all the calendar finds by its UID.
                  [(not etag)
                   (%list-all! session account (calendar/store:outgoing-calendar row))
                   (let ([now (calendar/store:outgoing id)])
                     (when (and now (calendar/store:outgoing-sent now))
                       (%note! account (calendar/store:refused! id sent
                                         (if words (%answered-words words) "The server took it and then did not have it.")))))]
                  [words (%note! account (calendar/store:missing! id))]
                  [else (%note! account (calendar/store:refused! id sent "The server took it and then did not have it."))]))))))))

(define (%delete! session account row)
  (let ([id (calendar/store:outgoing-id row)])
    ;; Some servers delete whatever If-Match says, so what is there is looked
    ;; at first.
    (let-values ([(got data) (%get session row)])
      ;; A server that gives no ETag with the event gave one in its listing.
      (let ([etag (if (equal? got "") (calendar/store:outgoing-etag row) got)])
        (cond
          [(not (and data (calendar/merge:same? data (calendar/store:outgoing-base row))))
           (%shown-or-missing! account id etag data)]
          [(equal? etag "")
           (%note! account (calendar/store:refused! id calendar/reconcile:deletion
                             "The server gives no version of it to delete, so nothing was sent."))]
          [(calendar/store:deleting! id)
           (let-values ([(status words)
                         (%write! session row (lambda (url name) (calendar/caldav:delete! session url name etag)))])
             (let-values ([(new-etag there) (%get session row)])
               (cond
                 [(not there) (%note! account (calendar/store:missing! id))]
                 [(and (not words) (calendar/merge:same? there (calendar/store:outgoing-base row)))
                  (%note! account (calendar/store:refused! id calendar/reconcile:deletion
                                    "The server said it deleted it and still has it."))]
                 [else
                  (%note! account (calendar/store:shown! id new-etag there #f))
                  (%refused-if-unmoved! account id calendar/reconcile:deletion etag new-etag words)])))]
          [else (void)])))))

;; Nothing is sent to a calendar that was not pulled, where what the server
;; has is not known, and a write whose answer is missing is asked about first,
;; or it could be done twice.
(define (%push-one! session account id pulled)
  (let loop ([tries 0])
    (let ([row (calendar/store:outgoing id)])
      (when (and row (< tries 3) (not (calendar/store:outgoing-problem row))
                 (memv (calendar/store:calendar-id (calendar/store:outgoing-calendar row)) pulled))
        (let ([data (calendar/store:outgoing-data row)] [base (calendar/store:outgoing-base row)]
              [calendar (calendar/store:outgoing-calendar row)])
          (cond
            [(calendar/store:outgoing-sent row)
             (let-values ([(etag there) (%get session row)])
               (%shown-or-missing! account id etag there))
             (loop (+ tries 1))]
            [(calendar/store:outgoing-waits? row) (void)]
            [(if data (equal? data base) (not base)) (void)]
            [(not (calendar/store:calendar-server-writable? calendar))
             (%note! account (calendar/store:refused! id (or data calendar/reconcile:deletion)
                               (format "~a is read-only on the server now, so nothing was sent."
                                 (or (calendar/secrets:shown (calendar/store:calendar-name calendar)) "The calendar"))))]
            [else
             (if data (%put! session account row) (%delete! session account row))
             (loop (+ tries 1))]))))))

;; A row sent after another goes in a later pass, once that other has.
(define (%waits? id)
  (let ([row (calendar/store:outgoing id)])
    (and row (calendar/store:outgoing-waits? row))))

(define (%push! session account failed)
  ;; By number: each pull reads the calendars' records anew.
  (let* ([not-pulled (map (lambda (f) (calendar/store:calendar-id (car f))) failed)]
         [pulled (remp (lambda (id) (memv id not-pulled)) (map calendar/store:calendar-id (%of account)))])
    (let loop ([ids (calendar/store:outbox (calendar/store:account-id account))] [waiting '()] [sent? #f] [failed failed])
      (cond
        [(pair? ids)
         (if (%waits? (car ids))
             (loop (cdr ids) (cons (car ids) waiting) sent? failed)
             (loop (cdr ids) waiting #t
               (guard (c [(%one-only? c)
                          (let ([row (calendar/store:outgoing (car ids))])
                            (if row (cons (cons (calendar/store:outgoing-calendar row) c) failed) failed))]
                         ;; A page some network put in the server's place is no
                         ;; answer about the event, which waits.
                         [(ical-not-calendar-error? c)
                          (let ([row (calendar/store:outgoing (car ids))])
                            (when row
                              (%tell-skipped! (calendar/store:outgoing-calendar row) (calendar/store:outgoing-name row)
                                " is answered with no calendar text, so it is not sent yet"))
                            failed)])
                 (%push-one! session account (car ids) pulled)
                 failed)))]
        [(and sent? (pair? waiting)) (loop (reverse waiting) '() #f failed)]
        [else failed]))))

(define (%gone? failure)
  (and (eq? 'status (calendar/caldav:failure-kind failure)) (eqv? 404 (calendar/caldav:failure-detail failure))))

(define (%run-requests! session account force?)
  (let* ([id (calendar/store:account-id account)] [last (hashtable-ref %discovered id #f)] [now (%now)])
    (when (or force? (not last) (>= (- now last) %day) (> last now))
      (%discover! session account))
    (%allow-writes! session account)
    (let* ([failed (%pull-all! session account)]
           ;; A calendar the server no longer has goes with the next list of
           ;; them, which need not wait a day.
           [failed (cond
                     [(exists (lambda (f) (%gone? (cdr f))) failed)
                      (%discover! session account)
                      (%allow-writes! session account)
                      (%pull-all! session account)]
                     [else failed])]
           [failed (%push! session account failed)])
      (calendar/store:set-synced! id (%now))
      (calendar/store:notify!)
      failed)))

(define (%retry-later!)
  (set! %unreached (+ %unreached 1))
  (unless %retry
    (set! %retry
      (call-as-owner %self
        (lambda ()
          (timers:run-after (case %unreached [(1) 30] [(2) 60] [(3) 120] [else (interval)])
            (lambda () (set! %retry #f) (run!))))))))

(define (%failed! account c)
  (let* ([id (calendar/store:account-id account)]
         [kind (and (calendar/caldav:failure? c) (calendar/caldav:failure-kind c))]
         [text (cond
                 [kind (calendar/caldav:failure-text c)]
                 [(message-condition? c)
                  (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (condition-message c))]
                 [else "the sync failed"])])
    (case kind
      [(offline slow)
       (%set-state! id 'offline)
       (%retry-later!)]
      [(unauthorized)
       (%set-state! id 'sign-in)]
      [(wait)
       (let ([seconds (min 86400 (or (calendar/caldav:failure-detail c)
                                    (min 3600 (* 2 (hashtable-ref %backoff id 30)))))])
         (hashtable-set! %backoff id seconds)
         (hashtable-set! %not-before id (+ (%clock) seconds))
         (%set-state! id text))]
      [(host)
       (let ([host (calendar/caldav:failure-detail c)])
         (when host (hashtable-set! %wanted-host id host)))
       (%set-state! id text)]
      [else
       (%set-state! id text)
       (unless kind (report (calendar/secrets:reportable c)))])
    (calendar/store:set-failure! id (if (eq? kind 'unauthorized) %refused text))
    (%say-once! account text)))

(define (%partly-failed! account failed)
  (let* ([id (calendar/store:account-id account)]
         [text (string-append
                 (or (calendar/secrets:shown (calendar/store:calendar-name (car failed))) "A calendar")
                 ": " (calendar/caldav:failure-text (cdr failed)))])
    (%set-state! id text)
    (calendar/store:set-failure! id text)
    (%say-once! account text)))

(define (%sync-account! account force?)
  (let ([id (calendar/store:account-id account)])
    ;; Another Tuna may have been given the password that works.
    (when (and (eq? (state id) 'sign-in) (not (equal? %refused (calendar/store:account-failure account))))
      (hashtable-delete! %states id))
    (unless (and (not force?)
                 (or (eq? (state id) 'sign-in) (> (hashtable-ref %not-before id 0) (%clock))))
      (hashtable-delete! %fetched id)
      (hashtable-delete! %wanted-host id)
      (%set-state! id 'syncing)
      (guard (c [(not (or (cancelled? c) (warning-only? c))) (%failed! account c)])
        (let ([session (calendar/accounts:open-session account)])
          (cond
            [(not session) (%set-state! id 'sign-in)]
            [else
             (let ([failed '()])
               (calendar/on-thread:after
                 (lambda () (set! failed (%run-requests! session account force?)))
                 (lambda () (fork-task (lambda (restore) (calendar/caldav:cancel! session) (calendar/caldav:session-close! session)))))
               (hashtable-delete! %not-before id)
               (hashtable-delete! %backoff id)
               (set! %unreached 0)
               (cond
                 [(null? failed)
                  (hashtable-delete! %said id)
                  (%set-state! id #f)]
                 [else (%partly-failed! account (car failed))]))]))))))

(define (%run-all! force?)
  (let ([accounts (calendar/store:synced-accounts)])
    (unless (null? accounts)
      (let ([lock (try-lock-file! (string-append (plugins:data-folder) "/calendar/sync.lock") (lock-mode exclusive))])
        (if (not lock)
            (when force? (ask:message "Another Tuna is syncing the calendars"))
            (let ([held? #t])
              (calendar/on-thread:after
                (lambda ()
                  (calendar/store:refresh!)
                  (for-each (lambda (a)
                              ;; It may have changed, or gone, while another was synced.
                              (let ([now (calendar/store:account (calendar/store:account-id a))])
                                (when now (%sync-account! now force?))))
                    accounts)
                  (calendar/store:notify!))
                (lambda () (when held? (set! held? #f) (unlock! lock))))))))))

(define (%start-run! force?)
  (cond
    [%running (set! %again (if (or force? (eq? %again 'force)) 'force 'again))]
    [else
     (set! %running
       (call-as-owner %self
         (lambda ()
           (spawn-task
             (lambda (restore)
               (calendar/on-thread:after
                 (lambda ()
                   (let loop ([force? force?])
                     (set! %again #f)
                     (guard (c [(not (or (cancelled? c) (warning-only? c))) (report (calendar/secrets:reportable c))])
                       (%run-all! force?))
                     (when %again (loop (eq? %again 'force)))))
                 (lambda () (set! %running #f)))
               (state-changed))))))]))

(define (run!)
  "Syncs every account with its server, in a task of its own, leaving alone one told to wait or whose password was refused."
  (%start-run! #f))

(define (run-now!)
  "Syncs every account with its server, as G has it: calendars are looked for again, and an account waiting or refused is tried."
  (%start-run! #t))

(define (wait!)
  "Pauses until no sync is going on."
  (when %running (join-task %running)))

(define %soon-seconds 2)

(define (%schedule-push!)
  (unless %soon
    (set! %soon
      (call-as-owner %self
        (lambda ()
          (timers:run-after %soon-seconds (lambda () (set! %soon #f) (run!))))))))

(define (%stop-timer!)
  (when %timer
    (timers:cancel! %timer)
    (set! %timer #f)))

(define (start!)
  "Syncs now and every calendar/sync:interval seconds while there is an account with a server, pausing until the calendar is read."
  (cond
    [(null? (calendar/store:synced-accounts)) (%stop-timer!)]
    [else
     (unless (and %timer (eqv? %timer-interval (interval)))
       (%stop-timer!)
       (set! %timer-interval (interval))
       (set! %timer
         (call-as-owner %self
           (lambda () (timers:run-after (interval) (lambda () (run!)) (interval))))))
     (run!)]))

(define (retry! id)
  "Forgets why the account numbered ID did not sync, after its password or hosts were changed."
  (hashtable-delete! %states id)
  (hashtable-delete! %said id)
  (hashtable-delete! %not-before id)
  (hashtable-delete! %wanted-host id)
  (state-changed))

(define (remember-failures!)
  "Takes up, at a start, what each account's last sync left wrong, so a refused password is not tried again unasked."
  (for-each (lambda (a)
              (when (equal? (calendar/store:account-failure a) %refused)
                (hashtable-set! %states (calendar/store:account-id a) 'sign-in)))
    (calendar/store:synced-accounts)))

(define (%option-changed option value)
  (when (and (eq? option interval) %timer)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (start!)))))))

(hooks:add! options:changed %option-changed)
(hooks:add! calendar/store:edited (lambda () (%schedule-push!)))
