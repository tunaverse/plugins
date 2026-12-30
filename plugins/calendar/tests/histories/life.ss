#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar sync) (calendar event) (calendar words)
        (calendar-test server) (calendar-test account) (calendar-test sides) (sqlite)
        (only (datetime) make-plain-date make-plain-date-time plain-date-time->zoned-date-time time-zone current-instant))

(putenv "TZ" "Europe/London")

(define (read-file name) (call-with-input-file (string-append (getenv "HOME") "/" name) read))

(define plan (read-file (getenv "PLAN")))
(define life (list-ref plan 0))
(define steps (list-ref plan 2))
(define kind (list-ref plan 3))
(random-seed (+ 1 (list-ref plan 1)))

(define server (calendar-test/server:attach (read-file "port")))
(calendar-test/sides:attach! server)

(advice-add! calendar/sync:%schedule-push! (lambda (next) (void)))
(define clock-back 0)
(advice-add! calendar/sync:%now (lambda (next) (- (next) clock-back)))

(define journal
  (open-file-output-port (string-append (getenv "HOME") "/journal") (file-options no-fail no-truncate append) (buffer-mode none)))

(define (json x)
  (cond
    [(string? x)
     (call-with-string-output-port
       (lambda (p)
         (put-char p #\")
         (string-for-each
           (lambda (c)
             (cond [(memv c '(#\" #\\)) (put-char p #\\) (put-char p c)]
                   [(char=? c #\newline) (put-string p "\\n")]
                   [(< (char->integer c) 32) (put-string p " ")]
                   [else (put-char p c)]))
           x)
         (put-char p #\")))]
    [(eq? x #f) "null"]
    [(eq? x #t) "true"]
    [(number? x) (number->string x)]
    [(symbol? x) (json (symbol->string x))]
    [(vector? x) (string-append "[" (join (map json (vector->list x))) "]")]
    [(list? x) (string-append "{" (join (map (lambda (e) (string-append (json (car e)) ":" (json (cdr e)))) x)) "}")]))
(define (join l) (if (null? l) "" (fold-left (lambda (a b) (string-append a "," b)) (car l) (cdr l))))

(define (now) (let ([t (current-time 'time-utc)]) (+ (* (time-second t) 1000000000) (time-nanosecond t))))

(define (note! . fields)
  (put-bytevector journal (string->utf8 (string-append "\n" (json (cons (cons "t" (now)) (cons (cons "life" life) fields))) "\n"))))

(define (lines text)
  (let loop ([i 0] [start 0] [out '()])
    (cond
      [(= i (string-length text)) (reverse (if (= i start) out (cons (substring text start i) out)))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) out))]
      [else (loop (+ i 1) start out)])))

(define (starts? s p) (and (>= (string-length s) (string-length p)) (string=? p (substring s 0 (string-length p)))))

(define (fields data)
  (let loop ([ls (lines (utf8->string data))] [in 0] [uid #f] [title #f] [where #f] [notes #f] [start #f] [end #f])
    (cond
      [(null? ls) (values uid (list (cons "SUMMARY" title) (cons "LOCATION" where) (cons "DESCRIPTION" notes)
                                   (cons "WHEN" (and start (string-append start " " (or end ""))))))]
      [else
       (let ([l (car ls)])
         (define (val name) (and (= in 1) (or (starts? l (string-append name ":")) (starts? l (string-append name ";")))
                                 (substring l (string-length name) (string-length l))))
         (cond
           [(string=? l "BEGIN:VEVENT") (loop (cdr ls) 1 uid title where notes start end)]
           [(string=? l "END:VEVENT") (loop (cdr ls) 0 uid title where notes start end)]
           [(and (= in 1) (starts? l "BEGIN:")) (loop (cdr ls) 2 uid title where notes start end)]
           [(and (= in 2) (starts? l "END:")) (loop (cdr ls) 1 uid title where notes start end)]
           [else (loop (cdr ls) in (or uid (val "UID")) (or title (val "SUMMARY")) (or where (val "LOCATION"))
                   (or notes (val "DESCRIPTION")) (or start (val "DTSTART")) (or end (val "DTEND")))]))])))

(define (rows)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-set-busy-timeout! db 5000)
    (let ([rows (sqlite-rows db "select r.id, r.uid, r.data, r.problem, c.name from resource r join calendar c on c.id = r.calendar order by r.id")])
      (sqlite-close db)
      (map (lambda (r)
             (let ([data (vector-ref r 2)])
               (list (vector-ref r 0) (vector-ref r 1)
                 (if data (let-values ([(u f) (fields data)]) f) #f)
                 (vector-ref r 3) (vector-ref r 4))))
        rows))))

(define (delta before after)
  (define names '("SUMMARY" "LOCATION" "DESCRIPTION" "WHEN"))
  (define (get fields n) (and fields (cdr (assoc n fields))))
  (define (entry id uid b a)
    (if (and b a)
        (filter values (map (lambda (n) (and (not (equal? (get b n) (get a n))) (vector uid n (get b n) (get a n) id))) names))
        (if (or b a)
            (map (lambda (n) (vector uid n (get b n) (get a n) id)) names)
            '())))
  (append
    (apply append
      (map (lambda (a)
             (let ([b (find (lambda (b) (= (car a) (car b))) before)])
               (entry (car a) (cadr a) (and b (caddr b)) (caddr a))))
        after))
    (apply append
      (map (lambda (b)
             (if (find (lambda (a) (= (car a) (car b))) after)
                 '()
                 (entry (car b) (cadr b) (caddr b) #f)))
        before))))

;; One that leaves a calendar as it arrives in another is moved, not deleted.
(define (moved-away entries after)
  (filter (lambda (e)
            (not (and (not (vector-ref e 3))
                      (find (lambda (a) (and (equal? (vector-ref e 0) (cadr a)) (caddr a) (not (= (vector-ref e 4) (car a))))) after))))
    entries))

(define (reason c)
  (if (message-condition? c)
      (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (format "~a ~s" (condition-message c) (if (irritants-condition? c) (condition-irritants c) '())))
      (format "~s" c)))

(define (act! op uid planned id thunk)
  (note! (cons "k" "begin") (cons "op" op) (cons "uid" uid) (cons "plan" planned) (cons "id" id))
  (let ([before (rows)])
    (guard (c [(not (warning-only? c))
               (note! (cons "k" "fail") (cons "op" op) (cons "uid" uid) (cons "msg" (reason c))
                 (cons "expected" (or (calendar/store:changed-since? c) (calendar/store:refusal? c)
                                     ;; A rule no step keeps, such as the second Tuesday, is refused.
                                     (and (message-condition? c)
                                          (string=? (condition-message c) "Tuna cannot move all of them; change Repeat or move one")))))])
      (thunk)
      (note! (cons "k" "done") (cons "op" op) (cons "uid" uid)
        (cons "delta" (list->vector (let ([after (rows)])
                                      (if (member op '("calendar-move" "undo"))
                                          (moved-away (delta before after) after)
                                          (delta before after)))))))))

(define counter 0)
(define (token prefix)
  (set! counter (+ counter 1))
  (format "~a-L~a-~a" prefix life counter))

(define (random-time)
  (plain-date-time->zoned-date-time
    (make-plain-date-time 2027 (+ 1 (random 11)) (+ 1 (random 27)) (random 22) (random 60))
    (time-zone "Europe/London")))

(define (calendar-id name)
  (calendar/store:calendar-id (find (lambda (c) (string=? name (calendar/store:calendar-name c))) (calendar/store:calendars))))

(define (work-id) (calendar-id "Work"))

(define (shown)
  (let loop ([os (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2029 1 1))] [seen '()] [out '()])
    (cond
      [(null? os) (reverse out)]
      [else
       (let ([id (car (calendar/store:occurrence-ref (car os)))])
         (if (or (memv id seen)
                 (not (member (calendar/store:calendar-name (calendar/store:occurrence-calendar (car os))) '("Work" "Home"))))
             (loop (cdr os) seen out)
             (loop (cdr os) (cons id seen) (cons (cons id (car os)) out))))])))

(define (pick list) (and (pair? list) (list-ref list (random (length list)))))

(define (uid-of id) (let-values ([(u f) (fields (calendar/store:data id))]) (and u (substring u 1 (string-length u)))))

(define (make!)
  (let* ([title (token "new")]
         [uid (string-append title "@calendar.example")]
         [m (+ 1 (random 11))] [d (+ 1 (random 27))] [h (random 20)] [min (random 60)]
         [at (lambda (h) (plain-date-time->zoned-date-time (make-plain-date-time 2027 m d h min) (time-zone "Europe/London")))]
         [data (calendar/event:text (calendar/event:new uid (current-instant) title "" (at h) (at (+ h 1))))])
    (act! "make" uid (list (cons "SUMMARY" (string-append ":" title))) #f (lambda () (calendar/store:add! (work-id) data)))))

(define (edit! id)
  (let* ([name (pick '("SUMMARY" "LOCATION" "DESCRIPTION"))]
         [value (token (string-append "u" (substring name 0 3)))]
         [seen (calendar/store:data id)])
    (when seen
      (let ([text (calendar-test/sides:with-line (utf8->string seen) name (string-append name ":" value))])
        (act! "edit" (uid-of id) (list (cons name (string-append ":" value))) id
          (lambda ()
            (when (= 0 (random 8)) (test-user:settle))
            (calendar/store:change! id seen (string->utf8 text))))))))

(define (move! id)
  (let ([seen (calendar/store:data id)])
    (when seen
      (let* ([m (+ 1 (random 11))] [d (+ 1 (random 27))] [h (random 20)] [min (random 60)]
             [at (lambda (h) (plain-date-time->zoned-date-time (make-plain-date-time 2027 m d h min) (time-zone "Europe/London")))]
             [text (calendar/event:text (calendar/event:edit (calendar/event:parse seen) "" 'all (calendar/event:make-change #f #f #f (at h) (at (+ h 1)) #f #f)
                     (current-instant) '("robin@home.example")))])
        (let-values ([(u f) (fields text)])
          (act! "move" (uid-of id) (list (cons "WHEN" (cdr (assoc "WHEN" f)))) id
            (lambda () (calendar/store:change! id seen text))))))))

(define (delete! id)
  (let ([seen (calendar/store:data id)])
    (when seen
      (act! "delete" (uid-of id) '() id (lambda () (calendar/store:remove! id seen))))))

(define stamp (current-instant))

(define (zoned m d h min)
  (plain-date-time->zoned-date-time (make-plain-date-time 2027 m d h min) (time-zone "Europe/London")))

(define (series!)
  (let* ([title (token "ser")]
         [uid (string-append title "@calendar.example")]
         [m (+ 1 (random 8))] [d (+ 1 (random 27))] [h (random 20)]
         [data (calendar/event:text
                 (calendar/event:edit (calendar/event:parse (calendar/event:text (calendar/event:new uid (current-instant) title "" (zoned m d h 0) (zoned m d (+ h 1) 0))))
                   "" 'all
                   (calendar/event:make-change #f #f #f #f #f #f
                     (calendar/words:make-repeat (pick '(daily weekly weekly monthly)) (pick '(1 1 2)) '() '() #f (+ 3 (random 5))))
                   stamp '()))])
    (act! "series" uid (list (cons "SUMMARY" (string-append ":" title))) #f (lambda () (calendar/store:add! (work-id) data)))))

(define (series-of id)
  (let ([data (calendar/store:data id)])
    (and data (calendar/event:series? (calendar/event:parse data)) data)))

(define (instance-of id)
  "Returns the occurrence of the series of the event ID picked at random, or #f."
  (let ([found (filter (lambda (o) (= id (car (calendar/store:occurrence-ref o))))
                 (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2029 1 1)))])
    (pick found)))

(define (instance-times o)
  (let* ([m (+ 1 (random 8))] [d (+ 1 (random 27))] [h (random 20)] [min (random 60)]
         [start (calendar/store:occurrence-start o)])
    (values (zoned m d h min) (zoned m d (+ h 1) min))))

(define (series-act! id)
  (let ([seen (series-of id)] [o (instance-of id)])
    (if (not (and seen o))
        (series!)
        (let* ([uid (uid-of id)]
               [instance (cdr (calendar/store:occurrence-ref o))]
               [calendars (calendar/event:parse seen)]
               [value (token "ser")]
               [title (lambda (cals scope) (calendar/event:edit cals instance scope (calendar/event:make-change value #f #f #f #f #f #f) stamp '()))]
               [moved (lambda (cals scope)
                        (let-values ([(from to) (instance-times o)])
                          (calendar/event:edit cals instance scope (calendar/event:make-change #f #f #f from to #f #f) stamp '())))]
               [change (lambda (cals) (calendar/store:change! id seen (calendar/event:text cals)))]
               ;; As in the form, later ones are offered only where they
               ;; differ from all.
               [later (lambda (op cals-of-tail)
                        (if (calendar/event:splits? calendars instance)
                            (let-values ([(before after) (calendar/event:split calendars instance (calendar/event:new-uid) stamp '())])
                              (calendar/store:split! id seen (calendar/event:text before) (calendar/event:text (cals-of-tail after))))
                            (change (cals-of-tail calendars))))])
          (case (random 8)
            [(0) (act! "one-title" uid '() id (lambda () (change (title calendars 'one))))]
            [(1) (act! "all-title" uid (list (cons "SUMMARY" (string-append ":" value))) id (lambda () (change (title calendars 'all))))]
            [(2) (act! "later-title" uid '() id (lambda () (later "later-title" (lambda (after) (title after 'all)))))]
            [(3) (act! "one-move" uid '() id (lambda () (change (moved calendars 'one))))]
            [(4) (act! "all-move" uid '() id (lambda () (change (moved calendars 'all))))]
            [(5) (act! "later-move" uid '() id (lambda () (later "later-move" (lambda (after) (moved after 'all)))))]
            [(6) (act! "one-delete" uid '() id
                   (lambda ()
                     (let ([rest (calendar/event:delete-instance calendars instance stamp '())])
                       (if rest (change rest) (calendar/store:remove! id seen)))))]
            [else (act! "later-delete" uid '() id
                    (lambda ()
                      (if (calendar/event:splits? calendars instance)
                          (let-values ([(before after) (calendar/event:split calendars instance "gone" stamp '())])
                            (change before))
                          (calendar/store:remove! id seen))))])))))

(define (calendar-move! id)
  (let ([data (calendar/store:data id)])
    (when data
      (let ([here (calendar/store:calendar-name (calendar/store:calendar-of id))])
        (act! "calendar-move" (uid-of id) '() id
          (lambda () (calendar/store:move! id data (calendar-id (if (string=? here "Work") "Home" "Work")) data)))))))

(define (duplicate! id)
  (let ([data (calendar/store:data id)] [o (instance-of id)])
    (when (and data o)
      (let* ([uid (string-append (token "dup") "@calendar.example")]
             [new (calendar/event:text
                    (calendar/event:duplicate (calendar/event:parse data) (cdr (calendar/store:occurrence-ref o)) uid))])
        (let-values ([(u f) (fields new)])
          (act! "duplicate" uid (list) #f (lambda () (calendar/store:add! (work-id) new))))))))

(define (undo!)
  (act! "undo" #f '() #f
    (lambda ()
      (guard (c [(calendar/store:changed-since? c)
                 (if (= 0 (random 2)) (calendar/store:undo-anyway!) (raise c))])
        (calendar/store:undo!)))))

(define (answer!)
  (let ([id (pick (calendar/store:not-sent))])
    (when id
      (let ([v (calendar/store:versions id)])
        (when v
          (let ([problem (calendar/store:versions-problem v)]
                [uid (let ([d (or (calendar/store:versions-data v) (calendar/store:versions-server v) (calendar/store:versions-base v))])
                       (and d (let-values ([(u f) (fields d)]) (and u (substring u 1 (string-length u))))))])
            (let ([how (pick (case problem
                               [(conflict) '("keep-mine" "keep-theirs" "keep-both")]
                               [(refused) '("put-back" "send-again" "copy-to")]
                               [(gone-there) '("keep-version" "let-go" "copy-to")]
                               [(changed-there) '("delete-anyway" "keep-servers")]))])
              (when how (act! how uid '() id
                (lambda ()
                  (cond
                    [(equal? how "keep-mine") (calendar/store:keep-mine! id)]
                    [(equal? how "keep-theirs") (calendar/store:keep-theirs! id)]
                    [(equal? how "keep-both") (calendar/store:keep-both! id)]
                    [(equal? how "put-back") (calendar/store:put-back! id)]
                    [(equal? how "send-again") (calendar/store:send-again! id)]
                    [(equal? how "copy-to") (calendar/store:copy-to! id (work-id))]
                    [(equal? how "keep-version") (calendar/store:keep-version! id)]
                    [(equal? how "let-go") (calendar/store:let-go! id)]
                    [(equal? how "delete-anyway") (calendar/store:delete-anyway! id)]
                    [(equal? how "keep-servers") (calendar/store:keep-servers! id)])))))))))))

(define (user-op!)
  (let* ([events (shown)] [e (pick events)] [id (and e (car e))])
    (case (random 18)
      [(12) (series!)]
      [(13 14 15) (let ([s (pick (filter series-of (map car events)))]) (if s (series-act! s) (series!)))]
      [(16) (if id (calendar-move! id) (make!))]
      [(17) (if id (duplicate! id) (make!))]
      [(0 1) (make!)]
      [(2 3 4) (if id (edit! id) (make!))]
      [(5) (if id (move! id) (make!))]
      [(6 7) (if id (delete! id) (make!))]
      [(8) (undo!)]
      [(9 10) (answer!)]
      [else (if id (begin (edit! id) (let ([x (pick (shown))]) (when x (edit! (car x))))) (make!))])))

(define (server! key) (calendar-test/server:mode! server key (number->string (random 1000000))))

(define (wait-run!)
  (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?)))))

(define (sync!)
  (note! (cons "k" "sync"))
  (calendar/sync:run-now!)
  (wait-run!)
  (note! (cons "k" "synced")))

(define (sync-held!)
  (server! "arm-hold")
  (note! (cons "k" "sync-held"))
  (calendar/sync:run-now!)
  (test-runner:wait-until
    (lambda () (test-user:settle) (or (calendar-test/server:held? server) (not (calendar/sync:running?)))))
  (do ([n (+ 1 (random 3)) (- n 1)]) ((= n 0))
    (case (random 4)
      [(0) (server! "other")]
      [else (user-op!)]))
  (calendar-test/server:release! server)
  (calendar-test/server:mode! server "cut" "")
  (wait-run!))

(define (sync-racing!)
  (note! (cons "k" "sync-racing"))
  (calendar/sync:run-now!)
  (do ([n (+ 1 (random 5)) (- n 1)]) ((= n 0))
    (do ([k (random 6) (- k 1)]) ((= k 0)) (test-user:settle))
    (user-op!))
  (wait-run!))

(define (clash!)
  (let ([e (pick (shown))])
    (if e
        (let* ([id (car e)] [uid (uid-of id)])
          (define (there!) (calendar-test/server:mode! server "other" uid))
          (when (= 0 (random 2)) (there!))
          (case (random 6) [(0 1 2) (edit! id)] [(3) (move! id)] [(4) (delete! id)] [else (edit! id) (when (calendar/store:data id) (edit! id))])
          (there!))
        (make!))))

(define (step!)
  (let ([r (random 100)])
    (cond
      [(eq? kind 'second)
       (cond [(< r 70) (user-op!)] [(< r 80) (calendar/store:refresh!)] [else (sync!)])]
      [(< r 28) (user-op!)]
      [(< r 40) (clash!)]
      [(< r 56) (server! "other")]
      [(< r 66) (server! "fault")]
      [(< r 70) (server! "heal")]
      [(< r 84) (sync!)]
      [(< r 92) (sync-held!)]
      [(< r 97) (sync-racing!)]
      [(< r 99) (set! clock-back (* (random 5) 100000)) (note! (cons "k" "clock"))]
      [else (calendar/store:refresh!)])))

(define (final!)
  (calendar/store:refresh!)
  (let loop ([n 0])
    (sync!)
    (when (< n 3) (loop (+ n 1))))
  (let ([events (shown)])
    (note! (cons "k" "final") (cons "waiting" (calendar/store:waiting))
      (cons "notsent" (list->vector (calendar/store:not-sent)))
      (cons "shown" (list->vector (map (lambda (e) (vector (car e) (calendar/store:occurrence-state (cdr e)))) events))))))

(define (answers!)
  (calendar/store:refresh!)
  (let loop ([n 0])
    (when (and (pair? (calendar/store:not-sent)) (< n 40))
      (answer!)
      (loop (+ n 1))))
  (final!))

(test "a life"
  (calendar/store:open!)
  (when (and (null? (calendar/store:synced-accounts)) (not (eq? kind 'second)))
    (calendar-test/account:add! server))
  (note! (cons "k" "alive"))
  (case kind
    [(final) (final!)]
    [(answers) (answers!)]
    [else (unless (null? (calendar/store:synced-accounts)) (do ([i 0 (+ i 1)]) ((= i steps)) (step!)))])
  (note! (cons "k" "end"))
  (check #t))
