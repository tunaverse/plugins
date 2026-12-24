#!tuna
(plugin (mail list))
(import (buffers) (document) (views) (modes) (editing) (layout) (files) (keys) (hooks) (options) (tables) (web) (haml)
        (mail store) (mail refresher) (only (mail html) clean-text))

(define %self (current-owner))

(define %most-threads 5000)

(options:define-option limit 500 (lambda (v) (and (fixnum? v) (fx<= 1 v %most-threads)))
  "How many threads a list shows, and how many more each time it is asked for more, at most 5,000.")

(define-record-type (%saved-search %make-saved-search saved-search?)
  (sealed #t)
  (fields name query hidden?))

(define (%check-query who v)
  (unless (or (string? v) (procedure? v))
    (assertion-violation who "not a query, a string or a procedure that returns one" v)))

(define (saved-search name query hidden?)
  (unless (string? name) (assertion-violation 'mail/list:saved-search "not a string" name))
  (%check-query 'mail/list:saved-search query)
  (%make-saved-search name query (and hidden? #t)))

(define (%check-saved-search who v) (unless (saved-search? v) (assertion-violation who "not a saved search" v)))

(define (saved-search-name v) (%check-saved-search 'mail/list:saved-search-name v) (%saved-search-name v))
(define (saved-search-query v) (%check-saved-search 'mail/list:saved-search-query v) (%saved-search-query v))
(define (saved-search-hidden? v) (%check-saved-search 'mail/list:saved-search-hidden? v) (%saved-search-hidden? v))

(tables:define-table saved-searches
  "Maps a key, a string of one character, to the mail/list:saved-search it goes to.")

(tables:define-table keymap "Keys in lists of threads.")

(tables:define-table row-keymap "Keys on a row or a line of a list, for clicks.")

(hooks:define-hook mode-hook "Called in each list of threads when its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Mail") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define-record-type (%line %make-line line?)
  (sealed #t)
  (fields text act problem?))

(define (%checked-line who text act problem?)
  (unless (string? text) (assertion-violation who "not a string" text))
  (unless (procedure? act) (assertion-violation who "not a procedure" act))
  (%make-line text act problem?))

(define (line text act) (%checked-line 'mail/list:line text act #f))

(define (problem-line text act) (%checked-line 'mail/list:problem-line text act #t))

(define-record-type (%list %make-list %list?)
  (sealed #t)
  (fields name query hidden? (mutable limit) (mutable found) (mutable takings) (mutable threads) (mutable more?) (mutable lines) (mutable refresher)
          followers))

;; A node's attributes hold only plain data, so a buffer's threads and
;; what its lines do are kept here, and a row holds its thread's id. An
;; ephemeron table, since a list's refresher holds its buffer.
(define %lists (make-ephemeron-eq-hashtable))

(define (%list-of who b)
  (or (and (buffers:buffer? b) (eq-hashtable-ref %lists b #f))
      (assertion-violation who "not a list of threads" b)))

(define (%current-query l) (let ([q (%list-query l)]) (if (procedure? q) (q) q)))

(define (query buffer) (%current-query (%list-of 'mail/list:query buffer)))

(define (shows-hidden? buffer) (%list-hidden? (%list-of 'mail/list:shows-hidden? buffer)))

(define (%open-buffer name query hidden?)
  (find (lambda (b)
          (let ([l (eq-hashtable-ref %lists b #f)])
            (and l (string=? (%list-name l) name) (equal? (%list-query l) query) (eq? (%list-hidden? l) hidden?))))
        (buffers:all)))

(define (open-buffer search)
  (%check-saved-search 'mail/list:open-buffer search)
  (%open-buffer (%saved-search-name search) (%saved-search-query search) (%saved-search-hidden? search)))

(define %months '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%local-date seconds) (time-utc->date (make-time 'time-utc 0 seconds)))

(define (%time-of d) (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d)))

(define (%day-of d today)
  (if (= (date-year d) (date-year today))
      (format "~a ~a" (date-day d) (vector-ref %months (fx- (date-month d) 1)))
      (format "~4,'0d-~2,'0d-~2,'0d" (date-year d) (date-month d) (date-day d))))

;; notmuch gives a message with no date the first second of 1970.
(define (%date-text seconds now)
  (if (<= seconds 0)
      "no date"
      (let ([d (%local-date seconds)] [today (%local-date now)])
        (if (and (= (date-year d) (date-year today)) (= (date-year-day d) (date-year-day today)))
            (%time-of d)
            (%day-of d today)))))

(define (date-and-time seconds now)
  (if (<= seconds 0)
      "no date"
      (let ([d (%local-date seconds)]) (string-append (%day-of d (%local-date now)) ", " (%time-of d)))))

(define (%text-or default text) (if (string=? text "") default text))

;; notmuch puts a | between the senders of the messages it found and the
;; thread's others.
(define (%senders-text authors)
  (%text-or "no sender" (clean-text (list->string (map (lambda (c) (if (char=? c #\|) #\, c)) (string->list authors))))))

;; Tags a row shows in another way, or that tell a reader of a list nothing.
(define %undrawn-tags '("unread" "flagged" "attachment" "signed" "encrypted" "replied" "passed" "draft"))

(define (%row-datum t)
  (let ([tags (mail/store:thread-tags t)])
    (%row (list (cons 'key (mail/store:thread-id t)) (cons 'unread (and (member "unread" tags) #t))
                (cons 'flagged (and (member "flagged" tags) #t)) (cons 'file (and (member "attachment" tags) #t))
                (cons 'tags (map clean-text (remp (lambda (tag) (member tag %undrawn-tags)) tags)))
                (cons 'count (mail/store:thread-total t)) (cons 'date (mail/store:thread-date t)))
      (%senders '() (%senders-text (mail/store:thread-authors t)) " ")
      (%subject '() (%text-or "no subject" (clean-text (mail/store:thread-subject t))))
      "\n")))

(define (%note-datum key text click? problem?)
  (%note (list (cons 'key key) (cons 'click click?) (cons 'problem problem?)) (clean-text text) "\n"))

(define (%line-datums l)
  (let loop ([lines (%list-lines l)] [i 0])
    (if (null? lines)
        '()
        (cons (%note-datum (cons 'line i) (%line-text (car lines)) #t (%line-problem? (car lines))) (loop (cdr lines) (fx+ i 1))))))

(define (%next-limit l) (fxmin %most-threads (fx+ (%list-limit l) (limit))))

(define (%at-most? l) (fx= (%list-limit l) %most-threads))

(define (%more-text l)
  (let ([shown (%list-limit l)])
    (if (%at-most? l)
        (format "~:d threads shown. Search to find older ones" shown)
        (format "~:d threads shown. Show ~:d more" shown (fx- (%next-limit l) shown)))))

(define (%datums l threads)
  (append (%line-datums l)
          (cond
            [(or (pair? threads) (%list-more? l)) (map %row-datum threads)]
            ;; Below a draft it would seem to deny it.
            [(for-all %line-problem? (%list-lines l)) (list (%note-datum 'empty "No mail here" #f #f))]
            [else '()])
          (if (%list-more? l) (list (%note-datum 'more (%more-text l) (not (%at-most? l)) #f)) '())))

(define (%root b) (document:token (buffers:document b) 0))

(define (%children b)
  (let ([root (%root b)] [found '()])
    (document:for-each-child root (fx+ (document:node-start root) 1) (fx- (document:node-end root) 1)
      (lambda (child at) (when (document:node? child) (set! found (cons child found)))))
    (reverse found)))

(define (%key node) (document:node-attribute node 'key))

(define (%row? node) (string? (%key node)))

(define (%child-keyed children key) (find (lambda (n) (equal? (%key n) key)) children))

(define (%inside? node point) (fx< (document:node-start node) point (document:node-end node)))

;; A cursor whose row went stands between two rows, so the row meant is
;; the one that ends after it.
(define (%child-at children point) (find (lambda (n) (fx< point (document:node-end n))) children))

(define (%to! view node offset)
  (views:set-point! view (fxmin (fx+ (document:node-start node) offset) (fx- (document:node-end node) 2))))

(define-record-type (%place %make-place %place?)
  (sealed #t)
  (fields view key offset))

(define (%places b)
  (let ([children (%children b)])
    (map (lambda (view)
           (let* ([point (views:point view)] [node (%child-at children point)])
             (%make-place view (and node (%key node)) (if node (fxmax 1 (fx- point (document:node-start node))) 1))))
         (views:showing b))))

;; Point on the last line asked for more threads, so it goes to the first
;; of them, first-new, when there is one.
(define (%restore-places! b places first-new)
  (let* ([children (%children b)] [last-row (find %row? (reverse children))])
    (for-each
      (lambda (place)
        (let* ([view (%place-view place)] [point (views:point view)] [key (%place-key place)] [same (%child-keyed children key)])
          (cond
            [(and first-new (eq? key 'more)) (%to! view (%child-keyed children first-new) 1)]
            [same (unless (%inside? same point) (%to! view same (%place-offset place)))]
            [(or (%child-at children point) last-row)
             => (lambda (node) (unless (%inside? node point) (%to! view node 1)))])))
      places)))

(define (%thread-table threads)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (t) (hashtable-set! table (mail/store:thread-id t) t)) threads)
    table))

;; A view that shows another buffer keeps its cursor here, where only
;; edits move it.
(define (%unseen-row b)
  (let* ([point (and (null? (views:showing b)) (views:last-point b))] [node (and point (%child-at (%children b) point))])
    (and node (%row? node) node)))

(define (%above threads id)
  (let loop ([threads threads] [above '()])
    (cond
      [(null? threads) '()]
      [(equal? (mail/store:thread-id (car threads)) id) above]
      [else (loop (cdr threads) (cons (car threads) above))])))

;; A thread open beside the list goes on from where its row stood, though
;; reading it can take the row out, as in the list of unread mail.
(define (%note-followers! l threads)
  (let ([kept (%thread-table threads)] [followers (%list-followers l)])
    (let loop ([rest (map mail/store:thread-id (%list-threads l))])
      (when (pair? rest)
        (unless (hashtable-contains? kept (car rest))
          (hashtable-set! followers (car rest) (and (pair? (cdr rest)) (cadr rest))))
        (loop (cdr rest))))))

;;; Rows a triage step takes out

(define-record-type (%taking %make-taking taking?)
  (sealed #t)
  (fields ids role))

;; Those whose step has not ended. A list also keeps one that has, until a
;; reading that began after its end, since one that began before may not
;; know of the move.
(define %takings '())

(define (%folder-terms query)
  (let ([query (list->string (remv #\" (string->list query)))])
    (let loop ([start 0] [i 0])
      (cond
        [(fx> (fx+ i 4) (string-length query)) (list (substring query start (string-length query)))]
        [(string=? (substring query i (fx+ i 4)) " or ") (cons (substring query start i) (loop (fx+ i 4) (fx+ i 4)))]
        [else (loop start (fx+ i 1))]))))

;; Such as a list of one account's inbox, whether its query quotes the
;; folder or not.
(define (%of-role? l role)
  (and (pair? (tables:entries mail/store:accounts))
       (let ([terms (%folder-terms (mail/store:role-query role))])
         (for-all (lambda (term) (member term terms)) (%folder-terms (%current-query l))))))

(define (of-role? buffer role)
  (let ([l (%list-of 'mail/list:of-role? buffer)])
    (unless (symbol? role) (assertion-violation 'mail/list:of-role? "not a role" role))
    (%of-role? l role)))

(define (%loses? l role)
  (case role
    [(archive) (%of-role? l 'inbox)]
    [(trash spam) (not (%list-hidden? l))]
    [(inbox) (or (%of-role? l 'trash) (%of-role? l 'spam))]
    [else #f]))

;; A row stays while a message that made it match is in no step, as mail
;; that came since is.
(define (%not-taken l)
  (let* ([takings (filter (lambda (taking) (%loses? l (%taking-role taking))) (%list-takings l))]
         [ids (%id-table (apply append (map %taking-ids takings)))])
    (if (fx= 0 (hashtable-size ids))
        (%list-found l)
        (remp (lambda (t)
                (let ([matched (mail/store:thread-matched-ids t)])
                  (and (pair? matched) (for-all (lambda (id) (hashtable-contains? ids id)) matched))))
              (%list-found l)))))

(define (%check-ids who ids)
  (unless (and (list? ids) (for-all string? ids)) (assertion-violation who "not a list of message ids" ids)))

(define (%for-each-list proc)
  (for-each (lambda (b) (let ([l (eq-hashtable-ref %lists b #f)]) (when l (proc b l)))) (buffers:all)))

(define (take-out! ids role)
  (%check-ids 'mail/list:take-out! ids)
  (unless (symbol? role) (assertion-violation 'mail/list:take-out! "not a role" role))
  (let ([taking (%make-taking ids role)])
    (set! %takings (cons taking %takings))
    (%for-each-list
      (lambda (b l)
        (%list-takings-set! l (cons taking (%list-takings l)))
        (when (%loses? l role) (%write! b l #f))))
    taking))

(define (%check-taking who v) (unless (taking? v) (assertion-violation who "not what mail/list:take-out! returned" v)))

(define (let-go! taking)
  (%check-taking 'mail/list:let-go! taking)
  (set! %takings (remq taking %takings))
  (%for-each-list (lambda (b l) (when (%loses? l (%taking-role taking)) (%request! l)))))

(define (put-back! taking)
  (%check-taking 'mail/list:put-back! taking)
  (set! %takings (remq taking %takings))
  (%for-each-list
    (lambda (b l)
      (%list-takings-set! l (remq taking (%list-takings l)))
      (when (%loses? l (%taking-role taking)) (%write! b l #f)))))

;; buffers:reconcile! keeps rows in the order they stood, so for a row
;; that moved up it would write anew every row between, and a cursor there
;; would jump. A row that moved, which a new date tells, is taken out
;; first and put in its place after. The row an unseen cursor is in stays,
;; and the rows it passed are taken out in its stead.
(define (%write! b l first-new?)
  (let* ([threads (%not-taken l)] [places (%places b)] [old (%list-threads l)] [shown (length old)] [before (%thread-table old)]
         [unseen (let* ([row (%unseen-row b)] [id (and row (%key row))])
                   (and id (hashtable-contains? before id) (hashtable-contains? (%thread-table threads) id) id))]
         [was-above (%thread-table (%above old unseen))] [is-above (%thread-table (%above threads unseen))]
         [moved? (lambda (t)
                   (let* ([id (mail/store:thread-id t)] [known (hashtable-ref before id #f)])
                     (and known (not (equal? id unseen))
                          (or (not (eqv? (mail/store:thread-date known) (mail/store:thread-date t)))
                              (not (eq? (hashtable-contains? was-above id) (hashtable-contains? is-above id)))))))])
    (%note-followers! l threads)
    (%list-threads-set! l threads)
    (when (exists moved? threads)
      (buffers:reconcile! b (%root b) (%datums l (remp moved? threads))))
    (buffers:reconcile! b (%root b) (%datums l threads))
    (%restore-places! b places (and first-new? (fx> (length threads) shown) (mail/store:thread-id (list-ref threads shown))))))

;; One thread more than the limit is asked for, which tells whether there
;; are more to show.
(define (%read l limit)
  (let ([found (mail/store:search (%current-query l) (fx+ limit 1) (%list-hidden? l))])
    (if (fx> (length found) limit) (values (list-head found limit) #t) (values found #f))))

(define (%read! b l)
  (let ([limit (%list-limit l)] [ended (remp (lambda (taking) (memq taking %takings)) (%list-takings l))])
    (let-values ([(found more?) (%read l limit)])
      (when (and (buffers:live? b) (fx= limit (%list-limit l)))
        (%list-found-set! l found)
        (%list-more?-set! l more?)
        (%list-takings-set! l (remp (lambda (taking) (memq taking ended)) (%list-takings l)))
        (%write! b l #t)))))

(define (%request! l) (mail/refresher:request! (%list-refresher l)))

(define (refresh! buffer) (mail/refresher:refresh! (%list-refresher (%list-of 'mail/list:refresh! buffer))))

(define %changes 0)

(define (%refresh-all!)
  (set! %changes (fx+ %changes 1))
  (%for-each-list (lambda (b l) (%request! l))))

(define (%make-buffer! l)
  (let ([b (buffers:make (buffers:free-name (string-append "*mail: " (clean-text (%list-name l)) "*")) (%threads '()))])
    (buffers:set-silent! b #t)
    (eq-hashtable-set! %lists b l)
    (%list-refresher-set! l (mail/refresher:make %self (lambda () (when (buffers:live? b) (%read! b l)))))
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    b))

;; A query notmuch refuses leaves no list behind, so it is read before its
;; buffer is made. Meanwhile the same list may have been asked for again
;; and made, and mail may have changed, of which a list not yet made is not
;; told.
(define (%open! name query hidden?)
  (let*-values ([(l) (%make-list name query hidden? (limit) '() '() '() #f '() #f (make-hashtable string-hash string=?))]
                [(changes) %changes]
                [(found more?) (%read l (%list-limit l))])
    (or (%open-buffer name query hidden?)
        (let ([b (%make-buffer! l)])
          (%list-found-set! l found)
          (%list-more?-set! l more?)
          (%list-takings-set! l %takings)
          (%write! b l #f)
          (unless (fx= changes %changes) (%request! l))
          b))))

(define show!
  (case-lambda
    [(name query hidden?) (show! name query hidden? layout:switch-to-buffer)]
    [(name query hidden? display)
     (unless (string? name) (assertion-violation 'mail/list:show! "not a string" name))
     (%check-query 'mail/list:show! query)
     (unless (procedure? display) (assertion-violation 'mail/list:show! "not a procedure" display))
     (let* ([hidden? (and hidden? #t)] [open (%open-buffer name query hidden?)] [b (or open (%open! name query hidden?))])
       (display b)
       (when open (refresh! b))
       b)]))

(define (more! buffer)
  (let* ([l (%list-of 'mail/list:more! buffer)] [limit (%list-limit l)])
    (%list-limit-set! l (%next-limit l))
    (guard (c [(mail/store:failed-condition? c) (%list-limit-set! l limit) (raise c)]
              [(cancelled? c) (%list-limit-set! l limit) (%request! l) (raise c)])
      (refresh! buffer))))

(define (set-lines! buffer lines)
  (let ([l (%list-of 'mail/list:set-lines! buffer)])
    (unless (and (list? lines) (for-all line? lines))
      (assertion-violation 'mail/list:set-lines! "not a list of lines" lines))
    (let ([drawn (lambda (lines) (map (lambda (line) (cons (%line-text line) (%line-problem? line))) lines))] [before (%list-lines l)])
      (%list-lines-set! l lines)
      (unless (equal? (drawn before) (drawn lines)) (%write! buffer l #f)))))

(define (%list-in who view)
  (unless (views:view? view) (assertion-violation who "not a view" view))
  (%list-of who (views:buffer view)))

(define (threads view)
  (let* ([l (%list-in 'mail/list:threads view)] [known (%thread-table (%list-threads l))] [b (views:buffer view)]
         [rows (filter %row? (%children b))] [ranges (views:region-bounds view)]
         ;; A region that ends where a row's text starts is drawn over none
         ;; of the row.
         [touched? (lambda (row)
                     (exists (lambda (range)
                               (and (fx< (buffers:stop b (fx+ (document:node-start row) 1)) (cdr range))
                                    (fx< (car range) (fx- (document:node-end row) 1))))
                             ranges))]
         [touched (filter touched? rows)])
    (map (lambda (row) (hashtable-ref known (%key row) #f))
         (if (null? touched)
             (let ([node (%child-at (%children b) (views:point view))]) (if (and node (%row? node)) (list node) '()))
             touched))))

(define (saved? buffer)
  (let ([l (%list-of 'mail/list:saved? buffer)])
    (exists
      (lambda (search)
        (and (string=? (%saved-search-name search) (%list-name l)) (equal? (%saved-search-query search) (%list-query l))))
      (map cdr (tables:entries saved-searches)))))

(define (neighbour buffer thread-id n)
  (let ([l (%list-of 'mail/list:neighbour buffer)])
    (unless (string? thread-id) (assertion-violation 'mail/list:neighbour "not a thread id" thread-id))
    (unless (and (fixnum? n) (not (fx= n 0))) (assertion-violation 'mail/list:neighbour "not a number other than 0" n))
    (let* ([threads (%list-threads l)] [present (%thread-table threads)]
           [at (let follow ([id thread-id])
                 (if (or (not id) (hashtable-contains? present id))
                     id
                     (follow (hashtable-ref (%list-followers l) id #f))))]
           [from (if at (memp (lambda (t) (string=? (mail/store:thread-id t) at)) threads) '())]
           [candidates (cond
                         [(fx< n 0) (reverse (list-head threads (fx- (length threads) (length from))))]
                         [(equal? at thread-id) (cdr from)]
                         [else from])]
           [k (fx- (fxabs n) 1)])
      (and (fx< k (length candidates)) (list-ref candidates k)))))

(define (%id-table ids)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (id) (hashtable-set! table id #t)) ids)
    table))

(define (thread-holding buffer ids)
  (let ([l (%list-of 'mail/list:thread-holding buffer)])
    (%check-ids 'mail/list:thread-holding ids)
    (let ([table (%id-table ids)])
      (find (lambda (t) (exists (lambda (id) (hashtable-contains? table id)) (mail/store:thread-ids t))) (%list-threads l)))))

(define (place buffer)
  (%list-of 'mail/list:place buffer)
  (let* ([views (views:showing buffer)] [shown (find (lambda (view) (memq view views)) (cons (layout:selected-view) views))]
         [node (if shown (%child-at (%children buffer) (views:point shown)) (%unseen-row buffer))])
    (cons (and node (%row? node) (%key node)) (and shown #t))))

;; A view goes back to a buffer where it left it, whatever the buffer's
;; last point, so a list no view shows is shown for the moment.
(define (select! buffer thread-id)
  (%list-of 'mail/list:select! buffer)
  (let ([row (%child-keyed (%children buffer) thread-id)] [views (views:showing buffer)])
    (when row
      (if (pair? views)
          (for-each (lambda (view) (%to! view row 1)) views)
          (let* ([view (layout:selected-view)] [shown (views:buffer view)])
            (views:set-buffer! view buffer)
            (%to! view row 1)
            (when shown (views:set-buffer! view shown)))))))

(define (to-top! buffer)
  (%list-of 'mail/list:to-top! buffer)
  (let ([children (%children buffer)])
    (when (pair? children) (for-each (lambda (view) (%to! view (car children) 1)) (views:showing buffer)))))

(define (thread-at view)
  (let* ([l (%list-in 'mail/list:thread-at view)] [node (%child-at (%children (views:buffer view)) (views:point view))])
    (and node (%row? node) (hashtable-ref (%thread-table (%list-threads l)) (%key node) #f))))

(define (line-act view)
  (let* ([l (%list-in 'mail/list:line-act view)] [b (views:buffer view)]
         [node (%child-at (%children b) (views:point view))] [key (and node (%key node))])
    (cond
      [(pair? key) (%line-act (list-ref (%list-lines l) (cdr key)))]
      [(and (eq? key 'more) (not (%at-most? l))) (lambda () (more! b))]
      [else #f])))

(define (%draw-threads node view) (haml (:div.mail-list ([role "list"]) (views:draw-children view node))))

(define (%draw-senders node view) (haml (:span.mail-row-senders (views:draw-children view node))))

(define (%draw-subject node view) (haml (:span.mail-row-subject (views:draw-children view node))))

(define (%at-point node view) (and (%inside? node (views:point view)) "true"))

(define (%draw-row node view)
  (let ([a (lambda (key) (document:node-attribute node key))])
    (haml (:div.mail-row ([role "listitem"] [data-unread (and (a 'unread) "true")] [aria-current (%at-point node view)]
                          [data-tuna-at (views:keymap-mark row-keymap)])
            (:span.mail-row-star (when (a 'flagged) (:span ([role "img"] [aria-label "starred"]) "★")))
            (views:draw-children view node)
            (:span.mail-row-end
              (map (lambda (tag) (haml (:span.mail-row-tag tag))) (a 'tags))
              (when (a 'file) (:span.mail-row-tag ([title "Has attachments"]) "file"))
              (when (fx> (a 'count) 1) (:span.mail-row-count (number->string (a 'count))))
              (:span.mail-row-date (%date-text (a 'date) (time-second (current-time)))))))))

(define (%draw-note node view)
  (haml (:div.mail-list-line ([role "listitem"] [aria-current (%at-point node view)]
                              [data-problem (and (document:node-attribute node 'problem) "true")]
                              [data-tuna-at (and (document:node-attribute node 'click) (views:keymap-mark row-keymap))])
          (views:draw-children view node))))

(buffers:define-kind %threads (content nodes) (draw %draw-threads))
(buffers:define-kind %senders (inline) (draw %draw-senders))
(buffers:define-kind %subject (inline) (draw %draw-subject))
(buffers:define-kind %row (whole) (draw %draw-row))
(buffers:define-kind %note (draw %draw-note))

(define (%set-local-options)
  (options:set-local! files:offer-save? #f views:wrap-lines #f))

(define (%of-role role) (lambda () (mail/store:role-query role)))

(define inbox (saved-search "inbox" (%of-role (mail/store:role inbox)) #f))

(define drafts (saved-search "drafts" (%of-role (mail/store:role drafts)) #f))

(tables:set! saved-searches "i" inbox)
(tables:set! saved-searches "u" (saved-search "unread" "tag:unread" #f))
(tables:set! saved-searches "f" (saved-search "starred" "tag:flagged" #f))
(tables:set! saved-searches "s" (saved-search "sent" (%of-role (mail/store:role sent)) #f))
(tables:set! saved-searches "d" drafts)
(tables:set! saved-searches "a" (saved-search "all mail" "*" #f))
(tables:set! saved-searches "t" (saved-search "trash" (%of-role (mail/store:role trash)) #t))
(tables:set! saved-searches "!" (saved-search "spam" (%of-role (mail/store:role spam)) #t))
(hooks:add! mode-hook %set-local-options)
(hooks:add! mail/store:changed %refresh-all!)
(tables:set! web:stylesheets 'mail-list "list.css")
;; A row takes two lines on a narrow page.
(keys:remap! keymap editing:next-line editing:next-logical-line)
(keys:remap! keymap editing:previous-line editing:previous-logical-line)
