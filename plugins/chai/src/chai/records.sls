#!tuna
(plugin (chai records))
(import (only (json) string->json json-error?))

;; An item that changes is a new value and the others stay eq?, as a chat
;; draws again only what is not.

(define-record-type (%item %make-item item?)
  (fields (immutable key item-key) (immutable node item-node) (immutable time item-time)))

(define-record-type (%message %make-message message?)
  (parent %item) (sealed #t)
  (fields (immutable from message-from) (immutable text message-text) (immutable images message-images)))

(define-record-type (%news %make-news news?)
  (parent %item) (sealed #t)
  (fields (immutable from news-from) (immutable text news-text) (immutable call news-call)))

;; A request without a whole reply makes a reply too, stopped or failed, so
;; that what had come of it stays.
(define-record-type (%reply %make-reply reply?)
  (parent %item) (sealed #t)
  (fields (immutable parts reply-parts) (immutable stop reply-stop) (immutable error reply-error) (immutable asked reply-asked)
          (immutable sign-in reply-sign-in)))

(define-record-type (%summary %make-summary summary?)
  (parent %item) (sealed #t)
  (fields (immutable text summary-text) (immutable tokens summary-tokens) (immutable branch? summary-branch?)))

(define-record-type (%notice %make-notice notice?)
  (parent %item) (sealed #t)
  (fields (immutable level notice-level) (immutable text notice-text)))

(define-record-type (%text %make-text text?) (sealed #t) (fields (immutable string text-string)))

(define-record-type (%thinking %make-thinking thinking?) (sealed #t) (fields (immutable string thinking-string)))

(define-record-type (%call %make-call call?)
  (sealed #t)
  (fields (immutable id call-id) (immutable name call-name) (immutable arguments call-arguments) (immutable state call-state)
          (immutable output call-output) (immutable data call-data) (immutable images call-images)
          (immutable started call-started) (immutable ended call-ended) (immutable child call-child)))

(define (ref object name)
  "The field NAME of the JSON object OBJECT, or #f when it has none or it is null."
  (let ([found (and (pair? object) (assoc name object))])
    (and found (not (eq? (cdr found) 'null)) (cdr found))))

(define (%string object name) (let ([v (ref object name)]) (and (string? v) v)))

(define (elements v) (if (vector? v) (vector->list v) '()))

(define (%files body) (map (lambda (i) (%string i "file")) (elements (ref body "images"))))

(define (argument call name)
  (let ([v (ref (call-arguments call) name)]) (and (string? v) v)))

(define (%parsed text)
  (guard (c [(json-error? c) '()])
    (let ([v (string->json text)]) (if (and (list? v) (for-all pair? v)) v '()))))

(define (%listed call name ok? shown)
  (let ([all (filter ok? (elements (ref (call-arguments call) name)))])
    (and (pair? all)
         (fold-left (lambda (text x) (string-append text ", " (shown x))) (shown (car all)) (cdr all)))))

(define (main-argument call)
  (let ([arguments (call-arguments call)])
    (or (argument call "command") (argument call "path") (argument call "task") (argument call "question") (argument call "pattern")
        (argument call "url") (argument call "words")
        (%listed call "queries" string? values)
        (%listed call "entries" fixnum? (lambda (n) (string-append "#" (number->string n))))
        (let ([field (find (lambda (a) (string? (cdr a))) arguments)]) (and field (cdr field)))
        "")))

(define (%time ms) (make-time 'time-utc (* 1000000 (mod ms 1000)) (div ms 1000)))

(define (record-time r) (let ([ms (ref r "time")]) (and ms (%time ms))))

;;; The log of one session

(define %tree-types '("created" "asked" "reply" "failed" "started" "ended" "turn-ended" "summary" "note" "moved" "forked"))

(define-record-type (%log %make-log log?)
  (sealed #t)
  (fields records parents (mutable end %log-end %log-end-set!) (mutable last %log-last %log-last-set!)
          (mutable builder %log-builder %log-builder-set!) (mutable numbers %log-numbers %log-numbers-set!)
          (mutable turn-ended %log-turn-ended %log-turn-ended-set!) (mutable move %log-move %log-move-set!)
          (mutable labels %log-labels %log-labels-set!) asked-of calls keys taken-back)
  (protocol
    (lambda (new)
      (lambda ()
        (new (make-eqv-hashtable) (make-eqv-hashtable) #f 0 (%make-builder) '() #f #f '() (make-eqv-hashtable)
             (make-hashtable string-hash string=?) (make-hashtable string-hash string=?) (make-eqv-hashtable))))))

(define (new-log) (%make-log))

(define (log-last log) (%log-last log))

(define (log-end log) (%log-end log))

(define (log-record log n) (hashtable-ref (%log-records log) n #f))

(define-record-type (%builder %make-builder builder?)
  (sealed #t)
  (fields (mutable items %builder-items %builder-items-set!) calls)
  (protocol (lambda (new) (lambda () (new '() (make-hashtable string-hash string=?))))))

(define (%push! b item) (%builder-items-set! b (cons item (%builder-items b))))

;; The item of KEY is near the newest, so the list is walked from there.
(define (%replace! b key change)
  (let loop ([items (%builder-items b)] [before '()])
    (cond
      [(null? items) (void)]
      [(equal? (item-key (car items)) key)
       (%builder-items-set! b (append (reverse before) (cons (change (car items)) (cdr items))))]
      [else (loop (cdr items) (cons (car items) before))])))

(define (%reply-parts n parts)
  (let loop ([parts (elements parts)] [place 1] [found '()])
    (if (null? parts)
        (reverse found)
        (let* ([p (car parts)] [type (ref p "type")])
          (cond
            [(equal? type "text") (loop (cdr parts) place (cons (%make-text (or (%string p "text") "")) found))]
            [(equal? type "reasoning")
             (let ([text (or (%string p "text") "")])
               (loop (cdr parts) place (if (string=? text "") found (cons (%make-thinking text) found))))]
            [(equal? type "tool-call")
             (loop (cdr parts) (+ place 1)
               (cons (%make-call (format "~a.~a" n place) (or (%string p "name") "") (%parsed (or (%string p "arguments") ""))
                       'called "" #f '() #f #f #f)
                     found))]
            [else (loop (cdr parts) place found)])))))

(define (%calls-of parts) (filter call? parts))

(define (%change-call! b id change)
  (let ([key (hashtable-ref (%builder-calls b) id #f)])
    (when key
      (%replace! b key
        (lambda (reply)
          (%make-reply (item-key reply) (item-node reply) (item-time reply)
            (map (lambda (p) (if (and (call? p) (string=? (call-id p) id)) (change p) p)) (reply-parts reply))
            (reply-stop reply) (reply-error reply) (reply-asked reply) (reply-sign-in reply)))))))

;; A request that Chai was cut off in gets no reply, and is made again.
(define (%drop-unanswered! b)
  (%builder-items-set! b (remp (lambda (i) (and (reply? i) (eq? (reply-stop i) 'pending))) (%builder-items b))))

(define (%message-item records n asked)
  (let ([r (hashtable-ref records n #f)])
    (and r
         (let* ([body (ref r "body")] [from (or (%string body "from") "user")] [text (or (%string body "text") "")])
           (cond
             [(member from '("user" "the parent")) (%make-message n (number->string n) (record-time r) from text (%files body))]
             [else
              (%make-news (cons n asked) (format "~a@~a" n asked) (record-time r) from text (%string body "call"))])))))

(define (%outcome->state outcome)
  (cond
    [(assoc outcome '(("done" . done) ("failed" . failed) ("refused" . refused) ("not run" . not-run) ("stopped" . stopped)
                      ("unknown" . unknown) ("background" . background)))
     => cdr]
    [else 'unknown]))

(define (%sign-in body)
  (let* ([sign-in (ref body "sign-in")] [vendor (%string sign-in "vendor")] [account (%string sign-in "account")])
    (and vendor account (cons vendor account))))

(define (%apply-record! b records r)
  (let ([n (ref r "n")] [type (ref r "type")] [body (ref r "body")])
    (cond
      [(equal? type "asked")
       (%drop-unanswered! b)
       (for-each (lambda (m) (let ([item (%message-item records m n)]) (when item (%push! b item))))
                 (elements (ref body "takes")))
       (%push! b (%make-reply (cons 'reply n) #f (record-time r) '() 'pending #f n #f))]
      [(or (equal? type "reply") (equal? type "failed"))
       (let* ([asked (ref body "asked")] [key (cons 'reply asked)]
              [parts (%reply-parts n (ref body "parts"))]
              [stop (if (equal? type "reply") (string->symbol (or (%string body "stop") "end"))
                        (if (equal? (%string body "kind") "stopped") 'stopped 'failed))])
         (for-each (lambda (c) (hashtable-set! (%builder-calls b) (call-id c) key)) (%calls-of parts))
         (%replace! b key
           (lambda (reply)
             (%make-reply key (number->string n) (record-time r) parts stop (and (equal? type "failed") (%string body "why")) asked
               (%sign-in body)))))]
      [(equal? type "started")
       (%change-call! b (ref body "call")
         (lambda (c) (%make-call (call-id c) (call-name c) (call-arguments c) 'running (call-output c) (call-data c) (call-images c) (record-time r) #f #f)))]
      [(equal? type "ended")
       (%change-call! b (ref body "call")
         (lambda (c)
           (%make-call (call-id c) (call-name c) (call-arguments c) (%outcome->state (ref body "outcome"))
             (or (%string body "text") "") (ref body "data")
             (%files body)
             (call-started c) (record-time r) #f)))]
      [(equal? type "summary")
       (%push! b (%make-summary (cons 'summary n) (number->string n) (record-time r) (or (%string body "text") "") (ref body "tokens") #f))]
      [(and (equal? type "moved") (%string body "summary"))
       (%push! b (%make-summary (cons 'summary n) (number->string n) (record-time r) (%string body "summary") (ref body "tokens") #t))]
      [(equal? type "turn-ended")
       (%drop-unanswered! b)
       (let ([why (%string body "why")])
         ;; A reply that failed or was stopped says so itself.
         (unless (or (not why) (member why '("done" "stopped"))
                     (exists (lambda (i) (and (reply? i) (equal? (reply-error i) why))) (%builder-items b)))
           (%push! b (%make-notice (cons 'notice n) #f (record-time r) 'error why))))]
      [else (void)])))

(define (%path log n)
  (let loop ([n n] [found '()])
    (if n (loop (hashtable-ref (%log-parents log) n #f) (cons n found)) found)))

(define (%build log path)
  (let ([b (%make-builder)])
    (for-each (lambda (n) (%apply-record! b (%log-records log) (hashtable-ref (%log-records log) n #f))) path)
    b))

(define (log-add! log r)
  "Takes the record R, which watch sent. Records come in the order of their numbers, and one that is there already is left out."
  (let ([n (ref r "n")] [type (ref r "type")] [body (ref r "body")])
    (when (> n (%log-last log))
      (hashtable-set! (%log-records log) n r)
      (%log-last-set! log n)
      (%log-numbers-set! log (cons n (%log-numbers log)))
      (let ([key (%string r "key")])
        (when key (hashtable-set! (%log-keys log) key #t)))
      (when (equal? type "taken-back")
        (hashtable-set! (%log-taken-back log) (ref body "message") #t))
      (when (equal? type "asked")
        (for-each (lambda (m) (unless (hashtable-contains? (%log-asked-of log) m) (hashtable-set! (%log-asked-of log) m n)))
                  (elements (ref body "takes"))))
      (when (equal? type "label")
        (%log-labels-set! log
          (let ([others (remp (lambda (l) (eqv? (car l) (ref body "on"))) (%log-labels log))]
                [text (%string body "text")])
            (if text (cons (list (ref body "on") text (record-time r)) others) others))))
      (cond
        [(member type '("reply" "failed"))
         (for-each (lambda (c) (hashtable-set! (%log-calls log) (call-id c) c)) (%calls-of (%reply-parts n (ref body "parts"))))]
        [(equal? type "started")
         (let ([c (log-call log (ref body "call"))])
           (when c
             (hashtable-set! (%log-calls log) (call-id c)
               (%make-call (call-id c) (call-name c) (call-arguments c) 'running "" #f '() (record-time r) #f #f))))])
      (when (equal? type "turn-ended") (%log-turn-ended-set! log r))
      (when (member type '("moved" "move-failed")) (%log-move-set! log r))
      (when (member type %tree-types)
        (hashtable-set! (%log-parents log) n (if (equal? type "moved") (ref body "to") (%log-end log)))
        (%log-end-set! log n)
        (if (equal? type "moved")
            (%log-builder-set! log (%build log (%path log n)))
            (%apply-record! (%log-builder log) (%log-records log) r))))))

(define (log-items log) "The transcript of the branch the session is on, oldest first." (reverse (%builder-items (%log-builder log))))

(define (reply-with-live reply text)
  "The reply that is coming in, with TEXT as its one part."
  (%make-reply (item-key reply) #f (item-time reply) (list (%make-text text)) 'pending #f (reply-asked reply) #f))

(define (reply-with-children reply child-of)
  "REPLY with the session that CHILD-OF gives for each of its calls, or REPLY itself when no call has one."
  (let ([parts (map (lambda (p)
                      (let ([child (and (call? p) (child-of (call-id p)))])
                        (if child
                            (%make-call (call-id p) (call-name p) (call-arguments p) (call-state p) (call-output p) (call-data p) (call-images p)
                              (call-started p) (call-ended p) child)
                            p)))
                    (reply-parts reply))])
    (if (for-all eq? parts (reply-parts reply))
        reply
        (%make-reply (item-key reply) (item-node reply) (item-time reply) parts (reply-stop reply) (reply-error reply) (reply-asked reply)
          (reply-sign-in reply)))))

(define (log-running-call log)
  "The call that runs for the newest reply, or #f."
  (let loop ([items (%builder-items (%log-builder log))])
    (cond
      [(null? items) #f]
      [(reply? (car items)) (find (lambda (p) (and (call? p) (eq? (call-state p) 'running))) (reply-parts (car items)))]
      [else (loop (cdr items))])))

(define (log-turn-ended log) (%log-turn-ended log))

(define (log-waits? log)
  "Whether the last turn ended while a command or a subagent it began went on, whose end begins another."
  (let ([r (%log-turn-ended log)])
    (and r (eq? #t (ref (ref r "body") "waits")) (not (log-move-result log (ref r "n"))))))

(define (log-move-result log after)
  "What became of a move asked after record AFTER: #t, why it did not happen, or #f while it waits."
  (let ([r (%log-move log)])
    (and r (> (ref r "n") after)
         (if (equal? (ref r "type") "moved") #t (or (%string (ref r "body") "why") "the move failed")))))

(define (log-labels log) (%log-labels log))

(define (log-first-message log)
  (let loop ([numbers (reverse (%log-numbers log))])
    (and (pair? numbers)
         (let ([r (hashtable-ref (%log-records log) (car numbers) #f)])
           (if (equal? (ref r "type") "message") (%string (ref r "body") "text") (loop (cdr numbers)))))))

(define (log-last-reply log)
  "The text of the last reply of the branch that has any, or #f."
  (let loop ([items (%builder-items (%log-builder log))])
    (cond
      [(null? items) #f]
      [(and (reply? (car items)) (exists text? (reply-parts (car items)))) (reply-text (car items))]
      [else (loop (cdr items))])))

(define (reply-text reply)
  (let ([texts (map text-string (filter text? (reply-parts reply)))])
    (if (null? texts)
        ""
        (fold-left (lambda (all t) (string-append all "\n\n" t)) (car texts) (cdr texts)))))

(define (log-call log id)
  "The call of the number ID as it began, on any branch, or #f."
  (hashtable-ref (%log-calls log) id #f))

(define (log-has-key? log key)
  "Whether a record of the key KEY, such as client: and a send's id, is here."
  (hashtable-contains? (%log-keys log) key))

(define (%users? log n)
  (let ([r (log-record log n)])
    (and r (equal? (ref r "type") "message") (equal? (ref (ref r "body") "from") "user"))))

(define (log-waiting log)
  "The user's messages that no request has taken, oldest first: vectors of record number, send id or #f, text, how many
pictures, and whether it waits for the turn to end."
  (let loop ([numbers (%log-numbers log)] [found '()])
    (if (null? numbers)
        found
        (let ([n (car numbers)])
          (loop (cdr numbers)
                (if (and (%users? log n) (not (hashtable-contains? (%log-asked-of log) n))
                         (not (hashtable-contains? (%log-taken-back log) n)))
                    (let* ([r (log-record log n)] [body (ref r "body")] [key (%string r "key")])
                      (cons (vector n (and key (> (string-length key) 7) (string=? (substring key 0 7) "client:")
                                           (substring key 7 (string-length key)))
                              (or (%string body "text") "") (length (elements (ref body "images"))) (and (ref body "after") #t))
                            found))
                    found))))))

(define (log-taken-with log n)
  "The numbers of the user's messages that one request took together with record N, N among them, in their order; empty
when N is no such message."
  (let ([asked (and (%users? log n) (hashtable-ref (%log-asked-of log) n #f))])
    (if asked
        (filter (lambda (m) (%users? log m)) (elements (ref (ref (log-record log asked) "body") "takes")))
        '())))

;;; The tree

(define-record-type (%node %make-node node?)
  (sealed #t)
  (fields (immutable id node-id) (immutable parent node-parent) (immutable kind node-kind) (immutable text node-text)
          (immutable outcome node-outcome) (immutable time node-time)))

(define (%call-words log id)
  (let ([call (and id (log-call log id))])
    (and call
         (let* ([title (and (string=? (call-name call) "subagent") (argument call "title"))]
                [main (if (and title (not (string=? title ""))) title (main-argument call))])
           (string-append (call-name call) (if (string=? main "") "" ": ") main)))))

;; Chai names a subagent by its session, which says nothing to a reader.
(define (%news-words log item)
  (string-append "[" (or (%call-words log (news-call item)) (news-from item)) "] " (news-text item)))

(define (%record-node log n above)
  (let* ([r (log-record log n)] [type (ref r "type")] [body (ref r "body")])
    (define (node id kind text outcome) (%make-node id above kind text outcome (record-time r)))
    (cond
      [(or (equal? type "reply") (equal? type "failed"))
       (let ([parts (%reply-parts n (ref body "parts"))])
         (node (number->string n) 'reply (reply-text (%make-reply 0 #f #f parts 'end #f 0 #f))
               (cond
                 [(equal? type "failed") (if (equal? (%string body "kind") "stopped") 'cancelled 'failed)]
                 [(equal? (%string body "stop") "end") 'finished]
                 [else #f])))]
      [(equal? type "ended")
       (node (number->string n) 'tool (string-append "[" (or (%call-words log (ref body "call")) "tool") "]") #f)]
      [(equal? type "summary") (node (number->string n) 'summary (string-append "[compaction] " (or (%string body "text") "")) #f)]
      [(and (equal? type "moved") (%string body "summary"))
       (node (number->string n) 'summary (string-append "[branch summary] " (%string body "summary")) #f)]
      [else #f])))

(define (log-tree log)
  "Two values: the nodes of the session's tree, oldest first, and the id of the one the model is at, or #f."
  (let ([at (make-eqv-hashtable)] [nodes '()])
    (define (above n) (let ([p (hashtable-ref (%log-parents log) n #f)]) (and p (hashtable-ref at p #f))))
    (for-each
      (lambda (n)
        (let* ([r (log-record log n)] [type (ref r "type")])
          (cond
            [(equal? type "asked")
             (hashtable-set! at n
               (fold-left
                 (lambda (parent m)
                   (let ([item (%message-item (%log-records log) m n)])
                     (cond
                       ;; A message that a branch took before is one node.
                       [(or (not item) (and (message? item) (not (eqv? (hashtable-ref (%log-asked-of log) m #f) n)))) parent]
                       [else
                        (set! nodes
                          (cons (%make-node (item-node item) parent
                                  (if (and (message? item) (string=? (message-from item) "user")) 'message 'note)
                                  (if (message? item) (message-text item) (%news-words log item))
                                  #f (item-time item))
                                nodes))
                        (item-node item)])))
                 (above n)
                 (elements (ref (ref r "body") "takes"))))]
            [(member type %tree-types)
             (let ([node (%record-node log n (above n))])
               (when node (set! nodes (cons node nodes)))
               (hashtable-set! at n (if node (node-id node) (above n))))]
            [else (void)])))
      (reverse (%log-numbers log)))
    (values (reverse nodes) (and (%log-end log) (hashtable-ref at (%log-end log) #f)))))

;; A node's id is its record's number, or for news NUMBER@ASKED, as news is
;; told once on each branch.
(define (%split-node id)
  (let loop ([i 0])
    (cond
      [(= i (string-length id)) (values (string->number id) #f)]
      [(char=? (string-ref id i) #\@) (values (string->number (substring id 0 i)) (string->number (substring id (+ i 1) (string-length id))))]
      [else (loop (+ i 1))])))

(define (node-record id)
  "The number of the record that a move to the node ID names."
  (let-values ([(n asked) (%split-node id)])
    (or asked n)))

(define (log-items-at log id)
  "The transcript of the branch from the start to the node ID."
  (let-values ([(n asked) (%split-node id)])
    (let ([asked (or asked (and (equal? (ref (log-record log n) "type") "message") (hashtable-ref (%log-asked-of log) n #f)))])
      (reverse
        (%builder-items
          (cond
            [asked
             (let ([b (%build log (let ([p (hashtable-ref (%log-parents log) asked #f)]) (if p (%path log p) '())))])
               (let take ([takes (elements (ref (ref (log-record log asked) "body") "takes"))])
                 (when (pair? takes)
                   (let ([item (%message-item (%log-records log) (car takes) asked)])
                     (when item (%push! b item)))
                   (unless (eqv? (car takes) n) (take (cdr takes)))))
               b)]
            [else (%build log (%path log n))]))))))
