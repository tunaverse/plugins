#!tuna
(plugin (chat conversation))
(import (agents) (agents looking) (projects) (ask) (buffers) (document) (views) (layout) (files) (modes) (ui) (commands) (keys)
        (hooks) (options) (timers) (tables) (saved) (chat source) (chat looking) (chat moves) (chat rows) (chat drawing) (chat pictures) (chat text))

(define %self (current-owner))

(tables:define-table above-prompt
  "What stands between a chat's queue and what its source draws above the prompt: a name to a procedure of a conversation that returns a datum or #f.")

;; The transcript holds Markdown's kinds, which take edits as text does.
(buffers:define-layer %read-only (read-only))

(define %buffers (make-eq-hashtable))

(define %claims (make-weak-eq-hashtable))

(define %used '())

(define %dirty '())

(define %drafts-changed? #f)

(define %draft-sessions (make-weak-eq-hashtable))

(define %folds (make-hashtable equal-hash equal?))

(define %own-notices (make-eq-hashtable))

(define %prompt-pictures (make-weak-eq-hashtable))

(define %coming (make-weak-eq-hashtable))

(define %held (make-weak-eq-hashtable))

(define %written-transcripts (make-weak-eq-hashtable))

(define %item-datums (make-weak-eq-hashtable))

(define %datums-version 0)

;; The first turn of a conversation may be over before the batch that
;; began it ends, when it is first told of.
(define %first-changed (make-weak-eq-hashtable))

(tables:define-table watch-keymap "Keys in a chat that shows a subagent.")

(hooks:define-hook %watch-mode-hook)

(modes:define-major-mode watch-mode (lighter "Subagent") (keymap watch-keymap) (hook %watch-mode-hook))

;; A conversation shown though its source does not count it among its own,
;; a subagent's, to its parent and the keys of the subagent below that.
;; Nothing is told of it and nothing of it is saved.
(define %watched (make-weak-eq-hashtable))

(define (watched? c) (hashtable-contains? %watched c))

(define (%watches-of c)
  (filter (lambda (w) (eq? (car (hashtable-ref %watched w '(#f))) c)) (vector->list (hashtable-keys %watched))))

;; Those whose blocks of subagents are to be written again, though nothing
;; else of them changed.
(define %stale '())

(hooks:define-hook redrawn
  "Called at each batch's end, once the chats that changed have been written again.")

(define (%mark-stale! c)
  (unless (memq c %stale)
    (set! %stale (cons c %stale))))

(define (%now) (current-time 'time-utc))

(define (mark-dirty! c)
  (unless (hashtable-contains? %first-changed c)
    (hashtable-set! %first-changed c (%now)))
  (unless (watched? c) (%note-activity! c))
  (unless (memq c %dirty)
    (set! %dirty (cons c %dirty))))

(define (last-used) (and (pair? %used) (car %used)))

(define (use! c)
  (set! %used (cons c (remq c %used))))

(define (%folder-name dir)
  (let* ([d (without-slash dir)] [i (let loop ([i (string-length d)])
                                        (cond [(fx= i 0) 0] [(char=? (string-ref d (fx- i 1)) #\/) i] [else (loop (fx- i 1))]))])
    (if (fx= i (string-length d)) d (substring d i (string-length d)))))

;; projects:find walks a folder upward as text, and buffer names and
;; references are taken from it as text, so a chat started in a folder
;; written with .. would otherwise fall in another project.
(define (folder entry c)
  (files:expanded-path ((chat/source:session-folder (cdr entry)) c)))

(define (%new-name base)
  (buffers:free-name (string-append "*" base "*")))

(define (%buffer-name entry c)
  (%new-name (string-append (string-downcase (chat/source:title entry c)) ": " (%folder-name (folder entry c)))))

(define (%drafts entry) ((chat/source:prompt-drafts (cdr entry))))

(define (%draft-of entry c)
  (let ([session (chat/source:id entry c)])
    (cond [(and session (assoc session (%drafts entry))) => cdr] [else ""])))

;; A buffer that an earlier load of this plugin made has the words in it,
;; and its pictures in the draft alone.
(define (%take-draft-pictures! entry c b)
  (hashtable-set! %prompt-pictures b (chat/source:content-pictures (%draft-of entry c))))

(define (%marks entry c)
  (let ([session (chat/source:id entry c)])
    (if session
        (list (cons 'source (car entry)) (cons 'session session))
        (list (cons 'source (car entry))))))

(define (%restoring? entry c)
  (let ([restoring? (chat/source:session-restoring? (cdr entry))])
    (and restoring? (restoring? c))))

;; The name a buffer is to take, or #f. A view waiting for a chat's name
;; is cut to what the buffer holds when it finds it, so a chat whose
;; conversation is still to be told has an internal one, a space before it.
(define (%promised-name b)
  (let ([name (buffers:name b)])
    (and (buffers:internal-name? name) (substring name 1 (string-length name)))))

;; A picker's preview and C-x b show a chat that no view has shown, whose
;; beginning is the least of it.
(define (%show-from-prompt! b)
  (unless (views:last-point b)
    (views:set-last-point! b (buffer-prompt-end b))))

(define (%make-buffer! entry c)
  (let* ([waits? (%restoring? entry c)] [name (%buffer-name entry c)])
    (when waits? (buffers:promise! name))
    (let ([b (buffers:make (if waits? (string-append " " name) name)
               (chat/drawing:conversation (%marks entry c) (chat/drawing:transcript '()) (chat/drawing:questions '()) (chat/drawing:queue '())
                                          (chat/drawing:subagent-list '()) (chat/drawing:places '())
                                          (chat/drawing:source-parts '((placement . above))) (chat/drawing:prompt '() (chat/source:content-text (%draft-of entry c)) "\n")
                                          (chat/drawing:source-parts '((placement . below)))))])
      ;; A buffer made under an internal name keeps no undo history.
      (when waits? (buffers:set-silent! b #f))
      (%take-draft-pictures! entry c b)
      (modes:set-major-mode (chat/source:session-mode (cdr entry)) b)
      ;; A last point set now would win over the one saved for its name.
      (unless waits? (%show-from-prompt! b))
      b)))

(define (%take-name! entry c)
  (let* ([b (hashtable-ref %buffers c #f)] [name (and b (buffers:live? b) (%promised-name b))])
    (when (and name (not (%restoring? entry c)) (not (%converting? entry c)))
      (buffers:rename! b (if (buffers:find name) (buffers:free-name name) name))
      (%show-from-prompt! b))))

(define (%give-up-name! b)
  (let ([name (%promised-name b)])
    (when name (buffers:withdraw-promise! name))))

(define (%make-watched-buffer! entry c)
  (let* ([w (hashtable-ref %watched c #f)] [s (%subagent-at (car w) (cdr w))]
         [name (chat/source:session-name (cdr entry))]
         [b (buffers:make (%new-name (string-append (string-downcase (chat/source:title entry c)) " subagent: "
                                                     (cond [s (agents:title s)] [(and name (name c))] [else (%folder-name (folder entry c))])))
              (chat/drawing:conversation (list (cons 'source (car entry))) (chat/drawing:transcript '()) (chat/drawing:places '())))])
    (modes:set-major-mode watch-mode b)
    (buffers:with-buffer b (options:set-local! views:tail #t views:wrap-lines #t views:foot-start foot-position))
    b))

(define (%root b) (document:token (buffers:document b) 0))

(define (%chat-root? b)
  (let ([doc (buffers:document b)])
    (and (fx> (document:length doc) 0)
         (let ([root (%root b)]) (and (document:node? root) (eq? (document:node-kind root) 'chat/drawing:conversation))))))

(define (%claimant b)
  (let ([c (hashtable-ref %claims b #f)])
    (and c (let ([entry (chat/source:entry-of c)]) (and entry (or (watched? c) (chat/source:live? entry c)) c)))))

(define (%marked-buffer entry c)
  (let ([session (chat/source:id entry c)])
    (and session
         (find (lambda (b)
                 (and (%chat-root? b)
                      (eq? (chat/drawing:attribute (%root b) 'source) (car entry))
                      (equal? (chat/drawing:attribute (%root b) 'session) session)
                      (not (%claimant b))))
               (buffers:all)))))

(define (%claim! c b session)
  (let-values ([(conversations buffers) (hashtable-entries %buffers)])
    (vector-for-each (lambda (other other-buffer)
                       (when (and (eq? other-buffer b) (not (eq? other c)))
                         (hashtable-delete! %buffers other)))
                     conversations buffers))
  (hashtable-set! %buffers c b)
  (hashtable-set! %claims b c)
  (unless (hashtable-contains? %draft-sessions c)
    (hashtable-set! %draft-sessions c session)))

(define (buffer-of entry c)
  (let ([b (hashtable-ref %buffers c #f)])
    (cond
      [(and b (buffers:live? b)) b]
      [(watched? c)
       (let ([b (%make-watched-buffer! entry c)])
         (%claim! c b #f)
         b)]
      [else
       (let ([b (or (let ([b (%marked-buffer entry c)]) (when b (%take-draft-pictures! entry c b)) b) (%make-buffer! entry c))])
         (%claim! c b (chat/source:id entry c))
         b)])))

(define (%take-conversations! name)
  (let ([entry (cons name (tables:ref chat/source:sources name #f))])
    (for-each (lambda (c)
                (buffer-of entry c)
                (mark-dirty! c))
              ((chat/source:session-conversations (cdr entry))))))

(define (buffer c)
  (buffer-of (chat/source:check-conversation 'chat/conversation:buffer c) c))

;; The conversation B shows, a subagent's too.
(define (shown-in b)
  (unless (buffers:buffer? b)
    (assertion-violation 'chat/conversation:shown-in "not a buffer" b))
  (let ([c (%claimant b)])
    (and c (eq? (hashtable-ref %buffers c #f) b) c)))

;; The chat of B that takes what is typed, which a subagent's does not.
(define (conversation-of b)
  (unless (buffers:buffer? b)
    (assertion-violation 'chat/conversation:conversation-of "not a buffer" b))
  (let ([c (shown-in b)])
    (and c (not (watched? c)) c)))

(define (current)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (and b (conversation-of b))))

;; For a command that only reads, which a subagent's chat allows too.
(define (current-shown who)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (or (and b (shown-in b)) (error who "not in a chat"))))

(define (current-conversation who)
  (let ([c (current-shown who)])
    (when (watched? c)
      (error who "a subagent takes nothing from you"))
    c))

(define (children node)
  (let ([acc '()])
    (document:for-each-child node (fx+ (document:node-start node) 1) (fx- (document:node-end node) 1)
      (lambda (c at) (when (document:node? c) (set! acc (cons c acc)))))
    (reverse acc)))

(define (child-of node kinds)
  (find (lambda (c) (memq (document:node-kind c) kinds)) (children node)))

(define (part b kind . attributes)
  (find (lambda (c)
          (and (eq? (document:node-kind c) kind)
               (for-all (lambda (a) (equal? (chat/drawing:attribute c (car a)) (cdr a))) attributes)))
        (children (%root b))))

(define (%prompt-node b) (part b 'chat/drawing:prompt))

(define (foot-position view)
  (let* ([b (views:buffer view)] [node (or (part b 'chat/drawing:queue) (part b 'chat/drawing:places))])
    (and node (document:node-start node))))

(define (%prompt-start b) (fx+ (document:node-start (%prompt-node b)) 1))

(define (buffer-prompt-end b) (fx- (document:node-end (%prompt-node b)) 2))

(define (point-in-prompt? view)
  (let ([b (views:buffer view)])
    (and b (conversation-of b)
         (<= (%prompt-start b) (views:point view) (buffer-prompt-end b)))))

(define (prompt-text b)
  (document:text (buffers:document b) (%prompt-start b) (buffer-prompt-end b)))

(define (set-prompt-text! b text)
  (let ([n (%prompt-node b)])
    (buffers:splice! b (fx+ (document:node-start n) 1) (fx- (document:node-end n) 1)
                     (document:from-datum (string-append text "\n")))
    (set! %drafts-changed? #t)))

(define (prompt-pictures b) (hashtable-ref %prompt-pictures b '()))

(define (prompt-content b) (chat/source:content (prompt-text b) (prompt-pictures b)))

(define (set-prompt-pictures! b pictures)
  (hashtable-set! %prompt-pictures b pictures)
  (set! %drafts-changed? #t)
  (let ([c (conversation-of b)]) (when c (mark-dirty! c))))

(define (set-prompt-content! b content)
  (unless (string=? (prompt-text b) (chat/source:content-text content)) (set-prompt-text! b (chat/source:content-text content)))
  (unless (equal? (prompt-pictures b) (chat/source:content-pictures content)) (set-prompt-pictures! b (chat/source:content-pictures content))))

(define (prompt-start c)
  (%prompt-start (buffer c)))

(define (prompt-end c)
  (buffer-prompt-end (buffer c)))

(define (enclosing-of b position kinds)
  (let ([doc (buffers:document b)])
    (let loop ([n (document:enclosing doc position)])
      (cond
        [(not n) #f]
        [(memq (document:node-kind n) kinds) n]
        [else (loop (document:enclosing doc (document:node-start n)))]))))

(define (place)
  (let ([e (keys:command-event)])
    (if (and (keys:event? e) (keys:event-start e))
        (values (views:posn-view (keys:event-start e)) (views:posn-point (keys:event-start e)))
        (let ([v (views:current)]) (values v (and v (views:point v)))))))

;; Places restart at 0 in a new session, so a fold is the session's.
(define (%fold-key entry c item-key part-key)
  (list c (chat/source:id entry c) item-key part-key))

(define (%open? entry c item-key part-key default)
  (let ([v (hashtable-ref %folds (%fold-key entry c item-key part-key) 'unset)])
    (if (eq? v 'unset) default v)))

;; An item's datum is made again only when the item, the folds or the
;; converted text change: making every item's datum at each batch took
;; most of a batch for a long session.
(define (%datums-changed!) (set! %datums-version (fx+ %datums-version 1)))

(define (set-fold! entry c item-key part-key open?)
  (hashtable-set! %folds (%fold-key entry c item-key part-key) open?)
  (when (eq? item-key '%subagents) (%mark-stale! c))
  (%datums-changed!))

(define (%item-datum entry c item)
  (let ([s (cdr entry)])
    (let ([k ((chat/source:transcript-item-key s) item)])
      ((chat/source:transcript-draw s) c item (lambda (part-key default) (%open? entry c k part-key default))))))

;; A datum depends on its conversation's folds, and a source may share
;; one item between conversations, as a fork's copy does.
(define (cached-item-datum entry c item)
  (let* ([cached (%cached-item entry c item)] [t (chat/looking:tree c)])
    (unless (eq? (vector-ref cached 4) t)
      (let* ([d (vector-ref cached 3)] [foot (and (pair? d) (%foot entry c item d))])
        (vector-set! cached 5 (if foot (append d (list foot)) d))
        (vector-set! cached 4 t)))
    (vector-ref cached 5)))

;; The tree changes more often than an item, so what it says of the item
;; is put on the item's own datum, which is kept.
(define (%cached-item entry c item)
  (let ([cached (hashtable-ref %item-datums item #f)] [shown? (chat/drawing:thinking-shown?)])
    (if (and cached (fx= (vector-ref cached 0) %datums-version) (eq? (vector-ref cached 1) shown?) (eq? (vector-ref cached 2) c)
             (or (null? (vector-ref cached 6)) (fx= (vector-ref cached 7) (chat/pictures:version))))
        cached
        (let*-values ([(drawn pictures)
                       (chat/pictures:call-noting-pictures
                         (lambda ()
                           (let-values ([(d unconverted?) (chat/drawing:call-noting-unconverted (lambda () (%item-datum entry c item)))])
                             (cons d unconverted?))))])
          (let ([new (vector %datums-version shown? c (car drawn) 'none #f pictures (chat/pictures:version) (cdr drawn))])
            (hashtable-set! %item-datums item new)
            new)))))

;; Whether an item of C still stands as its Markdown's words alone, in
;; other rows than it will take.
(define (%converting? entry c)
  (exists (lambda (item) (let ([cached (hashtable-ref %item-datums item #f)]) (and cached (vector-ref cached 8))))
          (chat/looking:items entry c)))

(define (%let-pictures-go! entry c in-prompt)
  (when (chat/pictures:draws-pictures? c)
    (chat/pictures:keep-only! c
      (fold-left (lambda (pictures item) (let ([cached (hashtable-ref %item-datums item #f)]) (if cached (append (vector-ref cached 6) pictures) pictures)))
                 in-prompt (chat/looking:items entry c)))))

(define (%foot entry c item d)
  (let* ([node-of (chat/source:tree-node-of (cdr entry))] [id (and node-of (memq (car d) '(chat/drawing:user-message chat/drawing:reply)) (node-of c item))]
         [versions (and id (chat/looking:versions c id))] [label (and id (chat/looking:label c id))])
    (and (or versions label) (chat/drawing:versions-foot versions label))))

(define (%notice-datum? d) (and (pair? d) (eq? (car d) 'chat/drawing:notice)))

(define (trouble-of entry c)
  (let ([trouble (chat/source:status-trouble (cdr entry))]) (and trouble (trouble c))))

;; Trouble comes after the chat's own notices, as the conversation's last
;; word.
(define (%trouble-datums entry c)
  (let ([t (trouble-of entry c)])
    (if t
        (list
          (apply chat/drawing:notice (list (cons 'key '%trouble) (cons 'level (chat/source:trouble-level t)))
            (append
              (if (chat/source:trouble-text t) (list (chat/source:trouble-text t) " ") '())
              (list (%settle-button '() (chat/source:trouble-label t)) "\n"))))
        '())))

(define (%of datum name) (cond [(assq name (cadr datum)) => cdr] [else #f]))

;;; Groups of finished calls

;; A source may leave a call out of every group, as one its user typed, by
;; saying no kind of it.
(define (%standing-of d)
  (case (and (pair? d) (car d))
    [(chat/drawing:tool-call)
     (if (and (%of d 'call-kind) (eq? (%of d 'state) 'done) (not (%of d 'pictures))) 'call 'other)]
    [(chat/drawing:thinking)
     (cond [(%of d 'writing) 'other] [(%of d 'open) 'opened-thought] [else 'thought])]
    [else 'other]))

;; A run of calls crosses items, so grouping reads a reply's children
;; where it would else read items.
(define-record-type (%piece %make-piece %piece?)
  (sealed #t)
  (fields item child standing))

(define %pieces (make-ephemeron-eq-hashtable))

(define (%pieces-of d)
  (or (hashtable-ref %pieces d #f)
      (let ([pieces (map (lambda (child) (%make-piece d child (%standing-of child)))
                         (if (and (eq? (car d) 'chat/drawing:reply) (pair? (cddr d))) (cddr d) (list d)))])
        (hashtable-set! %pieces d pieces)
        pieces)))

(define (%call-piece? p) (eq? (%piece-standing p) 'call))

;; With finished thinking folded by default, one that is open was opened
;; here, and ending the run would take the group from under it.
(define (%member-piece? p)
  (case (%piece-standing p)
    [(call thought) #t]
    [(opened-thought) (not (chat/drawing:thinking-shown?))]
    [else #f]))

(define (%member-key p)
  (let ([d (%piece-item p)] [child (%piece-child p)])
    (cons (%datum-key d) (if (eq? child d) 0 (%datum-key child)))))

;; An item whose pieces all stand together is its own datum again, which
;; compares at once with the one written.
(define (%fragments pieces)
  (if (null? pieces)
      '()
      (let ([d (%piece-item (car pieces))])
        (let loop ([ps pieces] [children '()])
          (if (and (pair? ps) (eq? (%piece-item (car ps)) d))
              (loop (cdr ps) (cons (%piece-child (car ps)) children))
              (cons (cond
                      [(eq? (car children) d) d]
                      [(fx= (length children) (length (cddr d))) d]
                      [else (cons* (car d) (cadr d) (reverse children))])
                    (%fragments ps)))))))

(define (group-part-key part-key) (list '%group part-key))

;; A fold is told to each member, so the group keeps it as it grows. One
;; with an open member shows it, or a call opened while it ran would be
;; hidden as it finishes.
(define (%group-open? entry c pieces)
  (let ([chosen (exists (lambda (p)
                          (let* ([m (%member-key p)]
                                 [v (hashtable-ref %folds (%fold-key entry c (car m) (group-part-key (cdr m))) 'unset)])
                            (and (not (eq? v 'unset)) (list v))))
                        pieces)])
    (if chosen
        (car chosen)
        (and (exists (lambda (p) (%of (%piece-child p) 'open)) pieces) #t))))

(define %call-words
  '((command "ran" "command" "commands") (read "read" "file" "files") (edit "edited" "file" "files")
    (search "made" "search" "searches") (fetch "fetched" "page" "pages") (other "used" "tool" "tools")))

(define (%count calls)
  (let ([targets (make-hashtable string-hash string=?)])
    (let loop ([calls calls] [untargeted 0])
      (if (null? calls)
          (fx+ untargeted (hashtable-size targets))
          (let ([its (or (%of (car calls) 'targets) '())])
            (for-each (lambda (t) (hashtable-set! targets t #t)) its)
            (loop (cdr calls) (if (null? its) (fx+ untargeted 1) untargeted)))))))

(define (%group-words calls)
  (capitalized
    (joined
      (filter values
        (map (lambda (words)
               (let ([of-kind (filter (lambda (d) (eq? (%of d 'call-kind) (car words))) calls)])
                 (and (pair? of-kind)
                      (let ([n (%count of-kind)])
                        (format "~a ~a ~a" (cadr words) n (if (fx= n 1) (caddr words) (cadddr words)))))))
             %call-words))
      ", ")))

;; A folded group holds its header alone, so a long run costs a batch and
;; a draw no more than one row.
(define (%group-datum entry c pieces)
  (let ([open? (%group-open? entry c pieces)])
    (apply chat/drawing:group
      (list (cons 'key (cons 'group (%member-key (car pieces)))) (cons 'open open?) (cons 'members (map %member-key pieces)))
      (chat/drawing:fold-header '() (chat/drawing:subject '() (%group-words (map %piece-child (filter %call-piece? pieces)))) "\n")
      (if open? (map %wrap (%fragments pieces)) '()))))

;; A batch makes a long group's datum only when its pieces change. A fold
;; makes every item's datum anew, so a kept one is current.
(define %group-datums (make-ephemeron-eq-hashtable))

(define (%group entry c pieces)
  (let* ([first (%piece-child (car pieces))] [kept (hashtable-ref %group-datums first #f)])
    (if (and kept (fx= (length (car kept)) (length pieces)) (for-all eq? (car kept) pieces))
        (cdr kept)
        (let ([d (%group-datum entry c pieces)])
          (hashtable-set! %group-datums first (cons pieces d))
          d))))

;; Thinking after a run's last call is in no group, as no call may follow
;; it.
(define (%take-run pieces)
  (let loop ([ps pieces] [n 0] [upto 0])
    (if (and (pair? ps) (%member-piece? (car ps)))
        (loop (cdr ps) (fx+ n 1) (if (%call-piece? (car ps)) (fx+ n 1) upto))
        (values (list-head pieces upto) (list-tail pieces upto)))))

(define (%grouped entry c datums)
  (let loop ([pieces (fold-right (lambda (d rest) (append (%pieces-of d) rest)) '() datums)] [loose '()] [rows '()])
    (define (with-loose) (append (reverse (%fragments (reverse loose))) rows))
    (cond
      [(null? pieces) (reverse (with-loose))]
      [(%call-piece? (car pieces))
       (let-values ([(run rest) (%take-run pieces)])
         (if (exists %call-piece? (cdr run))
             (loop rest '() (cons (%group entry c run) (with-loose)))
             (loop rest (append (reverse run) loose) rows)))]
      [else (loop (cdr pieces) (cons (car pieces) loose) rows)])))

(define (%transcript-datums entry c)
  (if (chat/drawing:group-calls?)
      (%grouped entry c (%item-datums-of entry c))
      (%item-datums-of entry c)))

(define (%item-datums-of entry c)
  (let ([own (reverse (hashtable-ref %own-notices c '()))])
    (let loop ([items (chat/looking:items entry c)] [own own] [n 0] [acc '()])
      (cond
        [(and (pair? own) (<= (car (car own)) n))
         (loop items (cdr own) n (cons (cdr (car own)) acc))]
        [(null? items) (append (reverse acc) (map cdr own) (%trouble-datums entry c))]
        [else
         (let ([d (cached-item-datum entry c (car items))])
           (loop (cdr items) own (if (%notice-datum? d) n (fx+ n 1)) (if d (cons d acc) acc)))]))))

(define %of-the-place (greatest-fixnum))

(define (%drop-place-notices! c)
  (let ([own (hashtable-ref %own-notices c '())])
    (when (assv %of-the-place own)
      (hashtable-set! %own-notices c (remp (lambda (n) (eqv? (car n) %of-the-place)) own)))))

;; A notice of the chat's own, such as a refusal, is not among the
;; agent's items, so it is placed after the item it came after.
(define (add-notice! entry c level text)
  (let* ([count (fold-left (lambda (n i) (if (%notice-datum? (cached-item-datum entry c i)) n (fx+ n 1)))
                           0 (chat/looking:items entry c))]
         [own (hashtable-ref %own-notices c '())]
         [key (cons 'own (length own))])
    (hashtable-set! %own-notices c
      (cons (cons (if (chat/looking:look-of c) %of-the-place count) (chat/drawing:notice (list (cons 'key key) (cons 'level level)) (ended-line text))) own))
    (mark-dirty! c)))

(define (%question-id entry q) ((chat/source:questions-id (cdr entry)) q))

(define (%question-node-of b id)
  (find (lambda (n) (equal? (chat/drawing:attribute n 'key) id)) (children (part b 'chat/drawing:questions))))

(define (question-of entry c node)
  (let ([questions (chat/source:questions-waiting (cdr entry))] [id (chat/drawing:attribute node 'key)])
    (and questions (find (lambda (q) (equal? (%question-id entry q) id)) (questions c)))))

(define (%answer-text answer)
  (let ([label (chat/drawing:answer-field answer 'label)] [key (chat/drawing:answer-field answer 'key)])
    (if key (string-append label " (" key ")") label)))

(define (%question-datum entry c q)
  (let ([d ((chat/source:questions-draw (cdr entry)) c q)])
    (unless (and (pair? d) (eq? (car d) 'chat/drawing:question))
      (assertion-violation 'chat/source:define-source "not a chat/drawing:question datum from the draw clause of questions" d))
    (cons* (car d)
           (cons (cons 'key (%question-id entry q)) (remp (lambda (a) (eq? (car a) 'key)) (cadr d)))
           (map (lambda (part)
                  (if (and (pair? part) (eq? (car part) 'chat/drawing:answers))
                      (list (car part) (cadr part) (ui:list '((key . options))))
                      part))
                (cddr d)))))

(define (%show-answers! entry c b q node)
  (let* ([answers-node (child-of node '(chat/drawing:answers))] [list-node (and answers-node (child-of answers-node '(ui:list)))])
    (when list-node
      (let ([answers (list->vector (chat/drawing:attribute answers-node 'answers))])
        (ui:set-rows! b list-node (vector-length answers)
          (lambda (i) (ui:label (%answer-text (vector-ref answers i))))
          (lambda (i)
            (settling-question entry c b
              (lambda () ((chat/source:questions-answer! (cdr entry)) c q (chat/drawing:answer-field (vector-ref answers i) 'value))))))))))

;; What is typed behind an answer may come before the batch ends, so the
;; question goes at once, and point with it, or it would be typed there.
(define (settling-question entry c b settle!)
  (settle!)
  (when (and (buffers:live? b) (chat/source:live? entry c))
    (rewrite! entry c b)))

;; A question's node is written once and removed once, never rewritten,
;; so what is typed in its field stays.
(define (%write-questions! entry c b)
  (let* ([questions ((chat/source:questions-waiting (cdr entry)) c)] [ids (map (lambda (q) (%question-id entry q)) questions)])
    (let remove ()
      (let ([gone (find (lambda (n) (not (member (chat/drawing:attribute n 'key) ids))) (children (part b 'chat/drawing:questions)))])
        (when gone
          (buffers:splice! b (document:node-start gone) (document:node-end gone) (document:from-datum))
          (remove))))
    (for-each
      (lambda (q id)
        (unless (%question-node-of b id)
          (let ([at (fx- (document:node-end (part b 'chat/drawing:questions)) 1)])
            (buffers:splice! b at at (document:from-datum (%question-datum entry c q)))
            (%show-answers! entry c b q (%question-node-of b id)))))
      questions ids)))

(define (queued-texts entry c)
  (let ([queue (chat/source:prompt-queue (cdr entry))])
    (if queue (queue c) '())))

(define (%delivery-text delivery)
  (case delivery
    [(next-step) "Steer"]
    [(turn-end) "Follow-up"]
    [(held) "Waits"]
    [else "Not sent yet"]))

(define (%content-words content)
  (let ([n (length (chat/source:content-pictures content))])
    (joined (filter (lambda (s) (not (string=? s "")))
              (list (chat/source:content-text content) (case n [(0) ""] [(1) "[1 image]"] [else (format "[~a images]" n)])))
            " ")))

(define (%queue-datums entry c)
  (map (lambda (q)
         (chat/drawing:queued-text (list (cons 'delivery (chat/source:queued-delivery q)))
           (chat/drawing:tag '() (%delivery-text (chat/source:queued-delivery q))) " " (ended-line (%content-words (chat/source:queued-content q)))))
       (queued-texts entry c)))

;; A block the source draws above or below the prompt folds as one in
;; the conversation does, its fold keyed by the side it is on.
(define (parts-key placement) (list '%source-parts placement))

(define (%parts-datums entry c placement)
  (let ([parts (if (eq? placement 'above) (chat/source:status-above (cdr entry)) (chat/source:status-below (cdr entry)))])
    (if parts
        (parts c (lambda (part-key default) (%open? entry c (parts-key placement) part-key default)))
        '())))

(define (%datum-key datum) (cdr (assq 'key (cadr datum))))

(define (%wrap datum) (chat/drawing:item (list (cons 'key (%datum-key datum))) datum))

(define (%place-datums c)
  (filter values (map (lambda (e) ((cdr e) c)) (tables:entries above-prompt))))

(define (%attachment-datums entry c b)
  (let ([pictures (prompt-pictures b)] [coming (hashtable-ref %coming b '())])
    (if (and (null? pictures) (null? coming) (not (holding? b)))
        '()
        (append
          (list
            (apply chat/drawing:attachments '((key . attachments))
              (append (map (lambda (p n)
                     (apply chat/drawing:attachment (list (cons 'key n))
                       (append (chat/pictures:image c (chat/pictures:from-kept p))
                         (list " " (chat/drawing:detail '() (joined (filter values (list (chat/pictures:dimensions-text (chat/source:picture-width p) (chat/source:picture-height p))
                                                                                         (chat/pictures:size-text (chat/source:picture-size p))))
                                                                    " · "))
                               " " (%remove-button (list (cons 'picture n)) "Remove") "\n"))))
                        pictures (iota (length pictures)))
                      (map (lambda (n) (chat/drawing:attachment (list (cons 'key (list 'coming n))) "Image on its way…\n")) (iota (length coming))))))
          (if (holding? b) (list (chat/drawing:place '((key . holding)) "Your message goes once its image is here; C-g gives it back\n")) '())
          (let ([refusal (chat/pictures:refusal entry c pictures)])
            (if refusal (list (chat/drawing:place '((key . pictures-refusal)) (string-append (capitalized refusal) ".\n"))) '()))))))

;; A picture that a browser is still sending: it lands in the prompt, or
;; with the message that was sent while it came.
(define-record-type (%ticket %make-ticket %ticket?)
  (sealed #t)
  (fields (mutable state) (mutable picture) (mutable resume))
  (protocol (lambda (new) (lambda () (new 'coming #f #f)))))

(define (%set-coming! b tickets)
  (hashtable-set! %coming b tickets)
  (let ([c (conversation-of b)]) (when c (mark-dirty! c))))

(define (picture-coming! b)
  (let ([ticket (%make-ticket)])
    (%set-coming! b (append (hashtable-ref %coming b '()) (list ticket)))
    ticket))

;; PICTURE is #f for one that does not come.
(define (picture-came! b ticket picture)
  (%ticket-state-set! ticket (if picture 'here 'lost))
  (%ticket-picture-set! ticket picture)
  (when (memq ticket (hashtable-ref %coming b '()))
    (%set-coming! b (remq ticket (hashtable-ref %coming b '())))
    (when (and picture (buffers:live? b)) (set-prompt-pictures! b (append (prompt-pictures b) (list picture)))))
  (when (%ticket-resume ticket) ((%ticket-resume ticket) void)))

(define (holding? b) (hashtable-ref %held b #f))

(define (coming? b) (pair? (hashtable-ref %coming b '())))

(define (%arrived tickets) (filter values (map %ticket-picture tickets)))

;; Waits for the pictures on their way to C's prompt and gives CONTENT,
;; which was taken from it, with them; or puts all back and gives #f.
(define (with-coming! entry c b content)
  (let ([tickets (hashtable-ref %coming b '())])
    (define (all) (chat/source:content (chat/source:content-text content) (append (chat/source:content-pictures content) (%arrived tickets))))
    (define (let-go!) (hashtable-delete! %held b) (when (conversation-of b) (mark-dirty! c)))
    (define (give-back!)
      (let-go!)
      (%set-coming! b (append (filter (lambda (t) (eq? (%ticket-state t) 'coming)) tickets) (hashtable-ref %coming b '())))
      (put-back! c (all)))
    (hashtable-set! %held b #t)
    (%set-coming! b '())
    (guard (e [#t (give-back!) (raise e)])
      (for-each
        (lambda (t) (when (eq? (%ticket-state t) 'coming) (suspend (lambda (resume) (%ticket-resume-set! t resume)))))
        tickets))
    (cond
      [(exists (lambda (t) (eq? (%ticket-state t) 'lost)) tickets) (give-back!) #f]
      [else (let-go!) (all)])))

(define (remove-picture! b n)
  (let ([pictures (prompt-pictures b)])
    (unless (fx< -1 n (length pictures)) (error 'chat:remove-picture "no image is in the prompt"))
    (set-prompt-pictures! b (append (list-head pictures n) (list-tail pictures (fx+ n 1))))))

(commands:define-command (%remove)
  "Takes the picture beside the button out of the prompt."
  (remove-picture! (buffer (current-conversation 'chat:remove-picture)) (chat/drawing:attribute (ui:pushed-button) 'picture)))

(ui:define-button %remove-button %remove)

;; What a buffer's transcript was last written with: each item's datum
;; and its length in the document, so a rewrite finds and touches only the
;; items that changed. Reconciling the whole transcript reads all of it,
;; which takes seconds for a long session.
(define-record-type (%written %make-written %written?)
  (sealed #t)
  (fields (immutable datums %written-datums) (immutable lengths %written-lengths)))

(define (%node-length doc at) (fx- (document:node-end (document:token doc at)) at))

(define (%measure-items! lengths doc from at)
  (let loop ([j from] [at at])
    (when (fx< j (vector-length lengths))
      (let ([n (%node-length doc at)])
        (vector-set! lengths j n)
        (loop (fx+ j 1) (fx+ at n))))))

;; Where a position stands: the key of the item it is in, the nodes below
;; that item's as their kinds, keys and places among those alike, and how
;; far into the deepest. #f between rows.
(define (%node-name doc node)
  (let ([kind (document:node-kind node)] [key (chat/drawing:attribute node 'key)])
    (let loop ([alike (children (document:enclosing doc (document:node-start node)))] [n 0])
      (let ([other (car alike)])
        (if (fx= (document:node-start other) (document:node-start node))
            (list kind key n)
            (loop (cdr alike) (if (and (eq? (document:node-kind other) kind) (equal? (chat/drawing:attribute other 'key) key)) (fx+ n 1) n)))))))

(define (%place-of doc position)
  (let loop ([node (document:enclosing doc position)] [below '()] [deepest #f])
    (cond
      [(or (not node) (eq? (document:node-kind node) 'chat/drawing:transcript)) #f]
      [(eq? (document:node-kind node) 'chat/drawing:item)
       (list (chat/drawing:attribute node 'key) below (fx- position (document:node-start (or deepest node))))]
      [else
       (loop (document:enclosing doc (document:node-start node)) (cons (%node-name doc node) below) (or deepest node))])))

;; The node of NAMES below NODE, or the deepest of them there is, and how
;; many were found.
(define (%descend doc node names)
  (let loop ([node node] [names names] [found 0])
    (let ([next (and (pair? names)
                     (find (lambda (child) (equal? (%node-name doc child) (car names))) (children node)))])
      (if next
          (loop next (cdr names) (fx+ found 1))
          (values node found)))))

;; An item's pieces may stand in several rows and in a group, so the one
;; that holds most of the way down is taken.
(define (%items-keyed node key)
  (apply append
    (map (lambda (child)
           (append (if (and (eq? (document:node-kind child) 'chat/drawing:item) (equal? (chat/drawing:attribute child 'key) key)) (list child) '())
                   (if (memq (document:node-kind child) '(chat/drawing:item chat/drawing:group)) (%items-keyed child key) '())))
         (children node))))

;; The position of PLACE in the rows DATUMS as written: in the node it was
;; in, or what is left of the way there, or the header of the group that
;; folded it away.
(define (%position-of b datums lengths place)
  (let* ([doc (buffers:document b)] [t (part b 'chat/drawing:transcript)] [key (car place)])
    (let-values ([(node depth) (let loop ([items (%items-keyed t key)] [best #f] [depth -1])
                                 (if (null? items)
                                     (values best depth)
                                     (let-values ([(node found) (%descend doc (car items) (cadr place))])
                                       (if (fx> found depth) (loop (cdr items) node found) (loop (cdr items) best depth)))))])
      (if node
          ;; How far into a node that is gone says nothing of one above it.
          (let ([into (if (fx= depth (length (cadr place))) (caddr place) 1)])
            (fxmin (fx+ (document:node-start node) into) (fx- (document:node-end node) 1)))
          (let loop ([j 0] [at (fx+ (document:node-start t) 1)])
            (cond
              [(fx= j (vector-length datums)) #f]
              [(%holds-item? (vector-ref datums j) key) (fx+ at 1)]
              [else (loop (fx+ j 1) (fx+ at (vector-ref lengths j)))]))))))

(define (%holds-item? datum key)
  (or (equal? (%datum-key datum) key)
      (and (eq? (car datum) 'chat/drawing:group) (assoc key (%of datum 'members)) #t)))

;; Each item sits in an item node whose attributes never change, so one
;; item is reconciled alone, its own attributes included. The rows that
;; keep their keys at the start and at the end are left in place, so what
;; points into them stays; a point in what lies between is put back.
(define (%write-transcript! entry c b)
  (let* ([t (part b 'chat/drawing:transcript)] [first (fx+ (document:node-start t) 1)]
         [new (list->vector (%transcript-datums entry c))] [lengths (make-vector (vector-length new) 0)]
         [old (hashtable-ref %written-transcripts b #f)])
    (hashtable-delete! %written-transcripts b)
    (if old
        (let* ([old-datums (%written-datums old)] [old-lengths (%written-lengths old)]
               [old-count (vector-length old-datums)] [count (vector-length new)]
               [same? (lambda (i j) (equal? (%datum-key (vector-ref old-datums i)) (%datum-key (vector-ref new j))))]
               [shared (let loop ([j 0])
                         (if (and (fx< j old-count) (fx< j count) (same? j j)) (loop (fx+ j 1)) j))]
               [kept (let loop ([n 0])
                       (if (and (fx< n (fx- old-count shared)) (fx< n (fx- count shared)) (same? (fx- old-count n 1) (fx- count n 1)))
                           (loop (fx+ n 1))
                           n))]
               [starts (let ([v (make-vector (fx+ old-count 1))])
                         (let loop ([j 0] [at first])
                           (vector-set! v j at)
                           (if (fx= j old-count) v (loop (fx+ j 1) (fx+ at (vector-ref old-lengths j))))))]
               [replaced-start (vector-ref starts shared)] [replaced-end (vector-ref starts (fx- old-count kept))]
               [moved (if (or (fx< shared (fx- old-count kept)) (fx< shared (fx- count kept)))
                          (filter values
                            (map (lambda (v)
                                   (let ([p (views:point v)])
                                     (and (eq? (views:buffer v) b) (fx<= replaced-start p) (fx< p replaced-end)
                                          (let ([place (%place-of (buffers:document b) p)]) (and place (cons v place))))))
                                 (layout:views)))
                          '())]
               [grown 0])
          (unless (and (fx= shared (fx- old-count kept)) (fx= shared (fx- count kept)))
            (let ([before (document:length (buffers:document b))])
              (buffers:splice! b replaced-start replaced-end
                (apply document:from-datum
                  (let loop ([j (fx- count kept 1)] [acc '()])
                    (if (fx< j shared) acc (loop (fx- j 1) (cons (%wrap (vector-ref new j)) acc))))))
              (set! grown (fx- (document:length (buffers:document b)) before))
              (let loop ([j shared] [at replaced-start])
                (when (fx< j (fx- count kept))
                  (let ([n (%node-length (buffers:document b) at)])
                    (vector-set! lengths j n)
                    (loop (fx+ j 1) (fx+ at n)))))))
          ;; From the last, so an item's edits move no item still to come.
          (let ([rewrite! (lambda (i j at)
                            (cond
                              [(equal? (vector-ref old-datums i) (vector-ref new j))
                               (vector-set! lengths j (vector-ref old-lengths i))]
                              [else
                               (buffers:reconcile! b (document:token (buffers:document b) at) (list (vector-ref new j)))
                               (vector-set! lengths j (%node-length (buffers:document b) at))]))])
            (do ([n 0 (fx+ n 1)]) ((fx= n kept))
              (let ([i (fx- old-count n 1)])
                (rewrite! i (fx- count n 1) (fx+ (vector-ref starts i) grown))))
            (do ([j (fx- shared 1) (fx- j 1)]) ((fx< j 0))
              (rewrite! j j (vector-ref starts j))))
          (for-each (lambda (m)
                      (let ([p (%position-of b new lengths (cdr m))])
                        (when p (views:set-point! (car m) p))))
            moved))
        (begin
          (buffers:reconcile! b t (map %wrap (vector->list new)))
          (%measure-items! lengths (buffers:document b) 0 first)))
    (hashtable-set! %written-transcripts b (%make-written new lengths))))

;; reconcile! enters a node's children only, so the root's marks are
;; rewritten by putting a new opening in place of its own.
;; Folds are the session's, so a conversation that goes on in another
;; session with the same items draws them again with that session's folds.
(define (%write-marks! entry c b)
  (let ([marks (%marks entry c)] [root (%root b)])
    (unless (and (eq? (chat/drawing:attribute root 'source) (car entry))
                 (equal? (chat/drawing:attribute root 'session) (chat/source:id entry c)))
      (%datums-changed!)
      (buffers:splice! b 0 1 (document:slice (document:from-datum (chat/drawing:conversation marks)) 0 1)))))

(define (%protect-transcript! b)
  (let ([t (part b 'chat/drawing:transcript)])
    (buffers:set-spans! (buffers:layer b %read-only) 0 (document:length (buffers:document b))
      (list (list (document:node-start t) (document:node-end t) '())))))

;; The conversation is rebuilt from the source's records, so its rewrites
;; are no history of the prompt's.
(define (%rewrite-watched! entry c b)
  (buffers:with-silent-edits b
    (%write-transcript! entry c b)
    (buffers:reconcile! b (part b 'chat/drawing:places) (list (%parent-line c)))
    ;; All of it, as it has no prompt to type in.
    (let ([end (document:length (buffers:document b))])
      (buffers:set-spans! (buffers:layer b %read-only) 0 end (list (list 0 end '()))))))

(define (rewrite! entry c b)
  (if (watched? c)
      (%rewrite-watched! entry c b)
      (%rescuing-cursors b (lambda () (%rewrite-own! entry c b)))))

(define %bare-kinds
  '(chat/drawing:conversation chat/drawing:questions chat/drawing:queue chat/drawing:subagent-list chat/drawing:places chat/drawing:source-parts))

(define (%between-parts? b p)
  (let ([n (document:enclosing (buffers:document b) p)])
    (and n (memq (document:node-kind n) %bare-kinds) #t)))

;; A rewrite may take away what a click put point in, such as a question
;; once answered, which leaves it where nothing can be typed; it goes back
;; to the prompt.
(define (%rescuing-cursors b rewrite)
  (let ([stood (filter (lambda (v) (and (eq? (views:buffer v) b) (not (%between-parts? b (views:point v))))) (layout:views))])
    (rewrite)
    (for-each (lambda (v)
                (when (%between-parts? b (views:point v))
                  (views:set-point! v (buffer-prompt-end b))))
      stood)))

(define (%rewrite-own! entry c b)
  (buffers:with-silent-edits b
    (%write-marks! entry c b)
    (%write-transcript! entry c b)
    (when (chat/source:questions-waiting (cdr entry))
      (%write-questions! entry c b))
    (buffers:reconcile! b (part b 'chat/drawing:queue) (%queue-datums entry c))
    (let-values ([(attachments pictures) (chat/pictures:call-noting-pictures (lambda () (%attachment-datums entry c b)))])
      (buffers:reconcile! b (part b 'chat/drawing:places) (append (%place-datums c) attachments))
      (%let-pictures-go! entry c pictures))
    (buffers:reconcile! b (part b 'chat/drawing:source-parts '(placement . above)) (%parts-datums entry c 'above))
    (buffers:reconcile! b (part b 'chat/drawing:source-parts '(placement . below)) (%parts-datums entry c 'below))
    (%protect-transcript! b)))

(define (%forget-watched! w)
  (let ([b (hashtable-ref %buffers w #f)] [entry (chat/source:entry-of w)])
    ;; Its source lets go of what it read to show it.
    (when entry ((chat/source:session-close! (cdr entry)) w))
    (hashtable-delete! %watched w)
    (hashtable-delete! %buffers w)
    (when b (hashtable-delete! %claims b))
    (chat/pictures:keep-only! w '())))

;; A subagent's chat goes with its parent's.
(define (%kill-watches! c)
  (for-each
    (lambda (w)
      (let ([b (hashtable-ref %buffers w #f)])
        (%forget-watched! w)
        (when (and b (buffers:live? b))
          (spawn-task (lambda (restore) (when (buffers:live? b) (buffers:kill! b)))))))
    (%watches-of c)))

(define (%end! c)
  (%kill-watches! c)
  (hashtable-delete! %left c)
  (%forget-agent! c)
  (chat/pictures:keep-only! c '())
  (let ([b (hashtable-ref %buffers c #f)])
    (hashtable-delete! %buffers c)
    (set! %used (remq c %used))
    (when (and b (eq? (hashtable-ref %claims b #f) c))
      (hashtable-delete! %claims b)
      (when (buffers:live? b)
        (%give-up-name! b)
        (spawn-task (lambda (restore) (when (buffers:live? b) (buffers:kill! b))))))))

;;; The chats as agents

(define (reporting thunk)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
    (thunk)))

(define (agent-working? entry c) (eq? ((chat/source:session-state (cdr entry)) c) (agents:activity working)))

;; An agent that summarises before it moves may say that it rests.
(define (%activity entry c)
  (if (chat/moves:under-way? c) (agents:activity working) ((chat/source:session-state (cdr entry)) c)))

(define (working? entry c) (eq? (%activity entry c) (agents:activity working)))

(define (questions-of entry c)
  (let ([questions (chat/source:questions-waiting (cdr entry))])
    (if questions (questions c) '())))

(define %agent-keys (make-weak-eq-hashtable))

;; The chat above c, when c is a subagent's and one of them has a chat.
(define (%chat-above entry c)
  (let* ([parent (chat/source:session-parent (cdr entry))] [p (and parent (parent c))])
    (and p (chat/source:live? entry p) p)))

(define (subagent? c)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:subagent? c)] [parent (chat/source:session-parent (cdr entry))])
    (and parent (parent c) #t)))

;; A subagent's chat has no agent of its own while a chat above it lists it,
;; below its own, under the session's id.
(define (agent-of c)
  (let* ([entry (chat/source:entry-of c)] [p (and entry (%chat-above entry c))])
    (if p
        (let ([above (agent-of p)] [id (chat/source:id entry c)])
          (and above
               (let search ([agents (agents:children above)])
                 (exists (lambda (a) (if (equal? (car (reverse (agents:id a))) id) a (search (agents:children a)))) agents))))
        (let ([key (hashtable-ref %agent-keys c #f)]) (and key (agents:agent %agents key))))))

(define (subagents-busy? entry c)
  (let ([a (agent-of c)])
    (and a (not (working? entry c))
         (exists (lambda (s) (memq (agents:status s) (list (agents:status-name working) (agents:status-name waiting)))) (agents:children a))
         #t)))

(define (idle-text c)
  (let ([entry (chat/source:check-conversation 'chat/conversation:idle-text c)])
    (cond
      [(chat/moves:under-way? c) (if (chat/moves:move-summary? (chat/moves:move-of c)) "summarising" "moving")]
      [(subagents-busy? entry c) (agents:status-text (agent-of c))]
      [else "idle"])))

(define (%chat-of-key key)
  (exists (lambda (p) (and (equal? (hashtable-ref %agent-keys (cdr p) #f) key) p)) (chat/source:live-entries)))

(define (%asking-chat key)
  (or (%chat-of-key key) (error 'chat "the chat has ended")))

(define (%end-conversation! key)
  (if (%put-away-of key)
      (begin
        (%forget-put-away! key)
        (agents:gone! %agents key))
      (end! (cdr (%asking-chat key)))))

(define (%show-agent! key)
  (let ([p (%chat-of-key key)])
    (cond
      [p (%show-question! (car p) (cdr p)) #t]
      [(%put-away-of key) => (lambda (v) (%show-put-away! key v) #t)]
      [else #f])))

(define (%open-subagent! key keys)
  (let ([p (%chat-of-key key)])
    (and p (open-subagent! (car p) (cdr p) keys))))

(agents:define-source %agents
  (open %show-agent!)
  (open-subagent %open-subagent!)
  (stop (lambda (key) (cancel! (cdr (%asking-chat key)))))
  (end %end-conversation!)
  (answer (lambda (key id value) (answer-question! (cdr (%asking-chat key)) id value))))

;; A key made before the agent has named its session must not be that of a
;; chat an earlier Tuna left starting.
(define %this-run (let ([t (%now)]) (list (time-second t) (time-nanosecond t))))

(define %keys-made 0)

(define (%starting-key entry)
  (set! %keys-made (fx+ %keys-made 1))
  (list (car entry) 'starting %this-run %keys-made))

(define (%starting-key? key) (eq? (cadr key) 'starting))

;; An agent is a session: a chat that goes on in another is another agent,
;; whose turns so far are none of its news.
(define (%agent-key! entry c)
  (let* ([old (hashtable-ref %agent-keys c #f)] [session (chat/source:id entry c)]
         [key (cond [session (list (car entry) session)] [old] [else (%starting-key entry)])])
    (unless (equal? key old)
      (cond
        [(and old (%starting-key? old)) (agents:rekey! %agents old key)]
        [old
         (%forget-agent! c)
         (hashtable-set! %first-changed c (%now))])
      (%forget-put-away! key)
      (hashtable-set! %agent-keys c key))
    key))

;; A session opened again while its ended conversation closes has two for
;; a moment.
(define (%forget-agent! c)
  (let ([key (hashtable-ref %agent-keys c #f)])
    (hashtable-delete! %agent-keys c)
    (when (and key (not (%chat-of-key key)))
      (cond
        [(%put-away-of key) => (lambda (v) (%tell-put-away! key v))]
        [else (agents:gone! %agents key)]))))

;;; Chats put away

;; Each is an agent's key and a vector: the agent's name in its source, the
;; folder, the title and the program told of it, how its work ended, as an
;; outcome, milliseconds and a message, and the text shown in place of a
;; chat that would be empty, or #f.
(define (%put-away? v)
  (and (pair? v) (list? (car v)) (fx>= (length (car v)) 2) (symbol? (caar v))
       (vector? (cdr v)) (fx= (vector-length (cdr v)) 8)
       (let-values ([(agent folder title program outcome ended message page) (apply values (vector->list (cdr v)))])
         (and (symbol? agent) (string? folder) (string? title) (string? program) (memq outcome '(finished failed cancelled))
              (integer? ended) (exact? ended) (or (not message) (string? message)) (or (not page) (string? page))))))

(define (%put-away-with change)
  (lambda (kept)
    (map (lambda (v) (let ([about (vector-copy (cdr v))]) (vector-set! about 1 (change (vector-ref about 1))) (cons (car v) about))) kept)))

(saved:define-saved %put-away '() (lambda (v) (and (list? v) (for-all %put-away? v)))
  (%put-away-with files:portable-path) (%put-away-with files:expanded-path))

(define (%put-away-of key) (cond [(assoc key (%put-away)) => cdr] [else #f]))

(define (%forget-put-away! key)
  (when (%put-away-of key)
    (saved:set! %put-away (remp (lambda (v) (equal? (car v) key)) (%put-away)))))

(define (%tell-put-away! key about)
  (let-values ([(agent folder title program outcome ended message page) (apply values (vector->list about))])
    (agents:tell! %agents key
      (agents:facts
        [title title]
        [program program]
        [folder folder]
        [activity (agents:activity idle)]
        [turn (agents:turn outcome (make-time 'time-utc (* 1000000 (mod ended 1000)) (div ended 1000)) message)]))))

(define (%keep-put-away! key agent folder title program turn page)
  (let ([ended (agents:turn-ended turn)])
    (saved:set! %put-away
      (append (remp (lambda (v) (equal? (car v) key)) (%put-away))
        (list (cons key
                (vector agent folder title program (agents:turn-outcome turn)
                  (+ (* 1000 (time-second ended)) (quotient (time-nanosecond ended) 1000000)) (agents:turn-message turn) page)))))))

;; Its program ends, and the agents list goes on telling of it.
(define (put-away! c agent title turn page)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:put-away! c)] [key (%agent-key! entry c)])
    (%keep-put-away! key agent (folder entry c) title (chat/source:title entry c) turn page)
    (end! c)))

;; For work whose agent gave no conversation at all.
(define (put-away-unstarted! entry agent folder title program turn page)
  (let ([key (%starting-key entry)])
    (%keep-put-away! key agent folder title program turn page)
    (%tell-put-away! key (%put-away-of key))))

(define (%show-put-away! key about)
  (let-values ([(agent folder title program outcome ended message page) (apply values (vector->list about))])
    (if page
        (%show-page! title page)
        (%reopen! (car key) agent (cadr key) folder))))

(define (%reopen! source agent session folder)
  (show! ((chat/source:launch-reopen (tables:ref chat/source:sources source #f)) agent session folder)))

(define (%show-page! title page)
  (let* ([name (string-append "*" title "*")] [there (buffers:find name)]
         [b (if (and there (string=? (%whole-text there) page))
                there
                (call-as-owner %self (lambda () (buffers:make (buffers:free-name name) page))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
    (let ([end (document:length (buffers:document b))])
      (buffers:set-spans! (buffers:layer b %read-only) 0 end (list (list 0 end '()))))
    (layout:switch-to-buffer b)))

(define (%whole-text b) (let ([doc (buffers:document b)]) (document:text doc 0 (document:length doc))))

;; The chat of a session that code started, wherever it is by now.
(define (show-session! source agent session folder)
  (unless (%show-agent! (list source session))
    (%reopen! source agent session folder)))

(define (conversation-of-session source session)
  (let ([entry (cons source (tables:ref chat/source:sources source #f))])
    (and (cdr entry)
         (find (lambda (c) (equal? (chat/source:id entry c) session)) ((chat/source:session-conversations (cdr entry)))))))

;; One that he has before him or has written in is his.
(define (taken-by-user? c)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:taken-by-user? c)] [b (buffer-of entry c)])
    (or (pair? (views:showing b))
        (not (chat/source:empty-content? (prompt-content b)))
        (fx> (length (own-messages entry c ((chat/source:transcript-items (cdr entry)) c))) 1))))

(define (answered? c)
  (let ([entry (chat/source:check-conversation 'chat/conversation:answered? c)])
    (exists (lambda (item) (not (or (%drawn-as? entry c item 'chat/drawing:user-message) (%drawn-as? entry c item 'chat/drawing:notice))))
            ((chat/source:transcript-items (cdr entry)) c))))

(define (turn-of c)
  (let ([entry (chat/source:check-conversation 'chat/conversation:turn-of c)])
    (%turn-of entry c (%activity entry c))))

(define (%datum-text d)
  (cond
    [(string? d) d]
    [(pair? d) (apply string-append (map %datum-text (cddr d)))]
    [else ""]))

(define (%parts-of-kind parts kind) (filter (lambda (part) (and (pair? part) (eq? (car part) kind))) parts))

;; A button that answers carries its answer.
(define (%gives-value? part) (and (pair? part) (assq 'value (cadr part)) #t))

(define (%options-of choices)
  (let loop ([choices choices] [n 1] [options '()])
    (if (null? choices)
        (reverse options)
        (let* ([key (car (car choices))] [taken (map ask:option-key options)]
               [key (if (and key (fx= (string-length key) 1) (not (member key taken))) key (number->string n))])
          (if (or (fx> n 9) (member key taken))
              '()
              (loop (cdr choices) (fx+ n 1) (cons (ask:option key (cadr (car choices)) (caddr (car choices))) options)))))))

(define (%button-choice button)
  (let ([label (%datum-text button)])
    (list (and (fx> (string-length label) 0) (string (char-downcase (string-ref label 0))))
          label (chat/drawing:answer-field (cadr button) 'value))))

;; A question that shows more than words, such as a diff, or that takes
;; text, is answered only where all of it is seen. Who asks is no part of
;; the words, since agents says it of the subagent.
(define (%agent-question entry c q)
  (let* ([parts (cddr ((chat/source:questions-draw (cdr entry)) c q))]
         [words (joined (map (lambda (part) (trimmed (%datum-text part)))
                            (append (%parts-of-kind parts 'chat/drawing:header)
                                    (remp (lambda (part) (eq? (chat/drawing:answer-field (cadr part) 'key) 'own)) (%parts-of-kind parts 'chat/drawing:message))))
                       " ")]
         [in-words? (for-all (lambda (part) (and (pair? part) (memq (car part) '(chat/drawing:asker chat/drawing:header chat/drawing:message chat/drawing:answers chat/drawing:actions)))) parts)]
         [lists (%parts-of-kind parts 'chat/drawing:answers)]
         [buttons (apply append (map (lambda (part) (filter %gives-value? (cddr part))) (%parts-of-kind parts 'chat/drawing:actions)))])
    (agents:question (%question-id entry q) words
      (cond
        [(not in-words?) '()]
        [(pair? lists)
         (%options-of (map (lambda (a) (list (chat/drawing:answer-field a 'key) (chat/drawing:answer-field a 'label) (chat/drawing:answer-field a 'value)))
                           (chat/drawing:answer-field (cadr (car lists)) 'answers)))]
        [else (%options-of (map %button-choice buttons))]))))

;; A question is written once, and drawing one may take the whole of a
;; diff, so what is told of it is made once too.
(define %agent-questions (make-weak-eq-hashtable))

(define (%agent-questions! entry c)
  (let* ([before (hashtable-ref %agent-questions c '())]
         [now (map (lambda (q)
                     (let ([id (%question-id entry q)])
                       (or (find (lambda (told) (equal? (agents:question-id told) id)) before)
                           (%agent-question entry c q))))
                   (questions-of entry c))])
    (hashtable-set! %agent-questions c now)
    now))

;; A question the source gives to no subagent stays the chat's, or nobody
;; would be told of it.
(define (%subagents-and-questions entry c)
  (let ([subagents (chat/source:status-subagents (cdr entry))] [left (%agent-questions! entry c)])
    (define (question-for q)
      (let* ([id (%question-id entry q)] [found (find (lambda (told) (equal? (agents:question-id told) id)) left)])
        (unless found
          (assertion-violation 'chat/source:define-source "not a question of the chat, or given to a subagent before" q))
        (set! left (remq found left))
        found))
    (let ([told (if subagents (subagents c question-for) '())])
      (values told left))))

(define %first-messages (make-weak-eq-hashtable))

(define (%drawn-as? entry c item kind)
  (let ([d (cached-item-datum entry c item)]) (and (pair? d) (eq? (car d) kind))))

;; Your first message names a session nobody has named. An agent may tell
;; a session's name once and not again after a restart, so a title known
;; is not given up for the message.
(define (%agent-title entry c key)
  (let ([name (chat/source:session-name (cdr entry))] [a (agents:agent %agents key)])
    (or (and name (name c))
        (and (not (and a (agents:program-title a))) (first-message entry c)))))

(define (first-message entry c)
  (let ([found (hashtable-ref %first-messages c #f)] [session (chat/source:id entry c)] [item-text (chat/source:transcript-text (cdr entry))])
    (if (and found (equal? (car found) session))
        (cdr found)
        (let* ([messages (if item-text (own-messages entry c ((chat/source:transcript-items (cdr entry)) c)) '())] [text (exists (lambda (m) (let ([text (item-text m)]) (and text (not (string=? (trimmed text) "")) text))) messages)])
          (when text
            (hashtable-set! %first-messages c (cons session text)))
          text))))

(define (own-messages entry c items)
  (filter (lambda (i) (%drawn-as? entry c i 'chat/drawing:user-message)) items))

(define (%last-notice entry c)
  (let ([items ((chat/source:transcript-items (cdr entry)) c)])
    (and (pair? items)
         (let ([last (car (last-pair items))])
           (and (%drawn-as? entry c last 'chat/drawing:notice) (%datum-text (cached-item-datum entry c last)))))))

;; What each chat's program did before it stopped, noted at every change,
;; since a program may start a turn and end within one batch.
(define %last-activity (make-weak-eq-hashtable))

(define %cut-off-turns (make-weak-eq-hashtable))

(define (%note-activity! c)
  (reporting
    (lambda ()
      (let* ([entry (chat/source:entry-of c)] [activity (and entry ((chat/source:session-state (cdr entry)) c))])
        (unless (or (not activity) (eq? activity (agents:activity stopped)))
          (hashtable-delete! %cut-off-turns c)
          (hashtable-set! %last-activity c activity))))))

;; A program that ends in the middle of a turn, or before it was ready,
;; has no end of its own to tell.
(define (%cut-off-turn entry c)
  (or (hashtable-ref %cut-off-turns c #f)
      (and (memq (hashtable-ref %last-activity c #f) (list (agents:activity working) (agents:activity starting)))
           (let ([turn (agents:turn (agents:outcome failed) (%now)
                         (or (%last-notice entry c) (string-append (chat/source:title entry c) " ended in the middle of its turn")))])
             (hashtable-set! %cut-off-turns c turn)
             turn))))

(define (%turn-of entry c activity)
  (or (and (eq? activity (agents:activity stopped)) (%cut-off-turn entry c))
      (let ([last-turn (chat/source:status-last-turn (cdr entry))]) (and last-turn (last-turn c)))))

(define (%tell-agent! entry c)
  (if (%chat-above entry c)
      (%forget-agent! c)
      (%tell-own-agent! entry c)))

(define (%tell-own-agent! entry c)
  (let*-values ([(s) (cdr entry)] [(key) (%agent-key! entry c)] [(activity) (%activity entry c)]
                [(optional) (lambda (clause) (and clause (clause c)))]
                [(subagents questions) (%subagents-and-questions entry c)])
    (agents:tell! %agents key
      (agents:facts
        [title (%agent-title entry c key)]
        [program (chat/source:title entry c)]
        [folder (folder entry c)]
        [activity activity]
        [doing (if (chat/moves:under-way? c) "Goes to another place in the conversation" (optional (chat/source:status-doing s)))]
        [questions questions]
        [turn (%turn-of entry c activity)]
        [started (hashtable-ref %first-changed c #f)]
        [subagents subagents]
        [buffer (buffer-of entry c)]))))

(define (%converted!)
  (%datums-changed!)
  (for-each (lambda (p) (mark-dirty! (cdr p))) (chat/source:live-entries))
  (vector-for-each mark-dirty! (hashtable-keys %watched)))

;;; Places and the tree

;; What the tree depends on: nodes come while the agent works, and it
;; moves in between.
(define (%tree-key entry c)
  (let ([items ((chat/source:transcript-items (cdr entry)) c)] [s (cdr entry)])
    (list (chat/source:id entry c) ((chat/source:session-state s) c)
          (and (or (exists (lambda (e) ((cdr e) c)) (tables:entries tree-watchers)) (not (agent-working? entry c))) (pair? items) ((chat/source:tree-node-of s) c (car (last-pair items)))))))

(tables:define-table tree-watchers
  "Who needs a conversation's tree at each item while the agent works, not only once it rests: a name to a procedure of a conversation that returns whether it does.")

(define %places-taken (make-weak-eq-hashtable))

(define (%take-prompt! b)
  (let ([content (prompt-content b)])
    (set-prompt-content! b "")
    content))

;; The only way an edit ends, so the draft it set aside is never lost: it
;; goes before what is in the prompt, and is saved before its place is let
;; go.
(define end-look!
  (case-lambda
    [(entry c) (end-look! entry c (chat/source:id entry c))]
    [(entry c id)
     (chat/looking:end-passing! c)
     (let* ([l (chat/looking:look-of c)] [e (and l (chat/looking:look-edit l))])
       (when (and e (not (equal? (chat/looking:edit-aside e) "")))
         (put-back! c (chat/looking:edit-aside e)))
       (chat/looking:forget-look! entry c id))]))

;; An edit given up leaves a text that was changed in the history, which
;; keeps words alone, so a picture given meanwhile stays in the prompt.
(define leave-place!
  (case-lambda
    [(entry c) (leave-place! entry c (chat/source:id entry c))]
    [(entry c id)
     (chat/looking:end-passing! c)
     (let* ([l (chat/looking:look-of c)] [e (and l (chat/looking:look-edit l))])
       (when e
         (let* ([b (buffer-of entry c)] [content (%take-prompt! b)] [text (chat/source:content-text content)]
                [given (chat/source:content-pictures (chat/looking:edit-given e))])
           (set-prompt-pictures! b (remp (lambda (p) (member p given)) (chat/source:content-pictures content)))
           (unless (or (string=? (trimmed text) "") (string=? text (chat/source:content-text (chat/looking:edit-given e))))
             (remember! entry text)
             (ask:message "What you changed is in the prompt's history, on M-p"))))
       (end-look! entry c id))]))

(define (%take-place! entry c)
  (let ([id (chat/source:id entry c)])
    (unless (equal? id (hashtable-ref %places-taken c #f))
      (leave-place! entry c (hashtable-ref %places-taken c #f))
      (hashtable-set! %places-taken c id)
      (chat/looking:take-kept! entry c)
      (let ([m (chat/moves:take-kept! entry c)])
        (when (and m (chat/moves:move-unsent? m))
          (conclude! entry c m (outcome refused) (chat/source:level warning) "What was on its way was not sent: the chat ended before it could be."))))))

;; A place kept from before is shown once the agent has told its tree,
;; which a program that is still starting has not.
(define (%show-kept-place! entry c)
  (let ([l (chat/looking:look-of c)])
    (when (and l (not (chat/looking:look-items l)) (chat/looking:look-place l) (not (chat/looking:look-passing? l)))
      (cond
        [(chat/rows:node-of (chat/looking:tree c) (chat/looking:look-place l))
         (guard (e [(refused? entry e) (void)]) (chat/looking:read-items! entry c l))]
        [else
         (let* ([b (buffer-of entry c)] [content (%take-prompt! b)])
           (end-look! entry c)
           (unless (equal? content "") (return! b content))
           (add-notice! entry c (chat/source:level warning)
             "The place this chat showed is not in the conversation any more. What is in the prompt goes to its end."))]))))

;;; The outcome of a move

(define-enumeration outcome (done refused moved) %outcomes)

(define not-sure "This may not have been sent; look before you send it again.")

;; A chat closed meanwhile leaves its move to the next one of the session,
;; which finds out what became of it.
(define (conclude! entry c m result level text)
  (when (and (chat/source:live? entry c) (eq? (chat/moves:move-of c) m))
    (let ([content (chat/moves:move-content m)])
      (case result
        [(done) (if content (end-look! entry c) (leave-place! entry c))]
        [(moved) (end-look! entry c)]
        [else (void)])
      (when (and content (not (eq? result (outcome done)))) (put-back! c content))
      (chat/moves:end! entry c m)
      (when text (add-notice! entry c level text)))))

(define (%stop-move! entry c m)
  (case (chat/moves:move-state m)
    [(asking stopping) (cancel-task (chat/moves:move-task m))]
    [(waiting)
     (conclude! entry c m (outcome refused) (chat/source:level warning) not-sure)]
    [else
     (chat/moves:stop! m)
     (%tell-cancel! entry c)]))

(define (refused? entry e)
  (and (message-condition? e)
       (or (chat/source:refused? e)
           (let ([refused? (chat/source:prompt-refused? (cdr entry))]) (and refused? (refused? e))))))

(define %waiting-for-rest '())

(define (await-rest! c)
  (unless (chat/source:live? (chat/source:entry-of c) c) (chat/source:refuse "its chat was closed"))
  (when (agent-working? (chat/source:entry-of c) c)
    (let ([waiter #f])
      (guard (e [(cancelled? e) (set! %waiting-for-rest (remq waiter %waiting-for-rest)) (raise e)])
        (suspend
          (lambda (resume)
            (set! waiter (cons c resume))
            (set! %waiting-for-rest (cons waiter %waiting-for-rest))))))
    (await-rest! c)))

(define (%wake-at-rest!)
  (let-values ([(at-work rested)
                (partition (lambda (w) (let ([entry (chat/source:entry-of (car w))]) (and entry (chat/source:live? entry (car w)) (agent-working? entry (car w)))))
                           %waiting-for-rest)])
    (set! %waiting-for-rest at-work)
    (for-each (lambda (w) ((cdr w) void)) rested)))

(define (%redraw-dirty!)
  (let ([dirty %dirty])
    (set! %dirty '())
    (for-each
      (lambda (c)
        (let ([entry (chat/source:entry-of c)])
          (cond
            [(not entry)]
            [(watched? c) (reporting (lambda () (rewrite! entry c (buffer-of entry c))))]
            [(chat/source:live? entry c)
             (when (chat/source:tree-nodes (cdr entry))
               (reporting (lambda () (%take-place! entry c) (chat/looking:keep-tree! entry c (%tree-key entry c)))))
             (reporting (lambda () (rewrite! entry c (buffer-of entry c))))
             (reporting (lambda () (%tell-agent! entry c)))]
            [else (%end! c)])))
      dirty)
    ;; After the agents are told, as the blocks are drawn from them.
    (let ([stale (append dirty %stale)])
      (set! %stale '())
      (for-each (lambda (c) (reporting (lambda () (%write-beside! c))))
        (fold-right (lambda (c rest) (if (memq c rest) rest (cons c rest))) '() (remp watched? stale))))
    ;; Once everything is written, as whatever asks a view for its buffer
    ;; binds one waiting for the name.
    (for-each
      (lambda (c)
        (let ([entry (chat/source:entry-of c)])
          (when entry (reporting (lambda () (%take-name! entry c))))))
      dirty)
    (%wake-at-rest!)
    (redrawn)
    (chat/drawing:convert-waiting! %converted!)
    (for-each (lambda (p) (chat/pictures:read-waiting! (cdr p))) (chat/source:live-entries))
    (vector-for-each chat/pictures:read-waiting! (hashtable-keys %watched))
    (for-each (lambda (p) (%take-draft! (car p) (cdr p))) (chat/source:live-entries))
    (let ([changed? %drafts-changed?])
      (set! %drafts-changed? #f)
      (for-each
        (lambda (entry)
          (let ([live ((chat/source:session-conversations (cdr entry)))])
            (when (or changed? (exists (lambda (c) (%draft-moved? entry c)) live))
              (let ([updated (fold-left
                               (lambda (ds c)
                                 (let ([b (hashtable-ref %buffers c #f)])
                                   (if (and b (buffers:live? b)) (%drafts-updated entry ds c (prompt-content b)) ds)))
                               (%drafts entry) live)])
                (unless (equal? updated (%drafts entry))
                  (saved:set! (chat/source:prompt-drafts (cdr entry)) updated))))))
        (chat/source:source-entries)))))

;; A draft is its session's, read back when the session is opened again,
;; so it outlives the chat. The prompt keeps its text when its chat moves
;; to another session, so the draft moves too: the session left keeping
;; it would show text already sent or deleted when opened again.
(define (%drafts-updated entry ds c content)
  (let ([id (chat/source:id entry c)] [left (hashtable-ref %draft-sessions c #f)])
    (if (not id)
        ds
        (begin
          (hashtable-set! %draft-sessions c id)
          (let ([others (remp (lambda (d) (or (string=? (car d) id) (equal? (car d) left))) ds)])
            (if (equal? content "") others (cons (cons id content) others)))))))

(define (%draft-moved? entry c)
  (let ([left (hashtable-ref %draft-sessions c #f)])
    (and left (not (equal? left (chat/source:id entry c))))))

;; The session a chat moves into may keep a draft, as a killed chat's.
;; Saving the prompt over it would lose that text, so the draft joins the
;; prompt as a refused message does.
(define (%moved-draft entry c)
  (and (%draft-moved? entry c) (chat/source:id entry c) (assoc (chat/source:id entry c) (%drafts entry))))

(define (%take-draft! entry c)
  (let ([b (hashtable-ref %buffers c #f)] [d (%moved-draft entry c)])
    (when (and b (buffers:live? b) d)
      (return! b (cdr d)))))

(define (%project-folders folders)
  (map (lambda (folder project) (if project (projects:root project) (with-slash folder))) folders (projects:find folders)))

(define (%chat-buffer-directory b)
  (let ([c (shown-in b)])
    (and c (folder (chat/source:entry-of c) c))))

(define (folder-for b)
  (unless (buffers:buffer? b)
    (assertion-violation 'chat/conversation:folder-for "not a buffer" b))
  (or (%chat-buffer-directory b) (car (%project-folders (list (files:directory b))))))

(define (%check-source-name who v)
  (unless (and (symbol? v) (tables:ref chat/source:sources v #f))
    (assertion-violation who "not a loaded source" v))
  v)

(define (%ordered name)
  (let* ([live (filter (lambda (p) (or (not name) (eq? (car (car p)) name))) (chat/source:live-entries))]
         [used (filter values (map (lambda (c) (find (lambda (p) (eq? (cdr p) c)) live)) %used))])
    (append used (reverse (filter (lambda (p) (not (memq (cdr p) %used))) live)))))

;; A chat may end while the projects are found.
(define (%by-project b name)
  (let* ([asked (%ordered name)]
         [projects (%project-folders (cons (files:directory b) (map (lambda (p) (folder (car p) (cdr p))) asked)))]
         [in (fold-right (lambda (p project in) (if (string=? project (car projects)) (cons (cdr p) in) in)) '() asked (cdr projects))])
    (partition (lambda (p) (memq (cdr p) in)) (%ordered name))))

(define (%ordered-for b name)
  (if b
      (let-values ([(in out) (%by-project b name)]) (append in out))
      (%ordered name)))

(define chats-for
  (case-lambda
    [(b) (chats-for b #f)]
    [(b name)
     (unless (or (not b) (buffers:buffer? b))
       (assertion-violation 'chat/conversation:chats-for "not a buffer or #f" b))
     (map cdr (%ordered-for b (and name (%check-source-name 'chat/conversation:chats-for name))))]))

(define (last-in b name)
  (let-values ([(in out) (%by-project b name)]) (and (pair? in) (car in))))

(define (show! c)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:show! c)] [b (buffer-of entry c)])
    (mark-dirty! c)
    (use! c)
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) (buffer-prompt-end b))))

(define (changed! c)
  (let ([entry (chat/source:check-conversation 'chat/conversation:changed! c)])
    ;; Made as its source first tells of it, in the order it holds them, so
    ;; that two of one folder are numbered as they were.
    (when (and (%restoring? entry c) (chat/source:live? entry c))
      (reporting (lambda () (buffer-of entry c))))
    (mark-dirty! c)))

;;; Subagents

(define (%subagent-at c keys)
  (let ([a (agent-of c)])
    (and a (agents:find (append (agents:id a) keys)))))

(define (%subagent-keys s) (cddr (agents:id s)))

(define (%status-among? s . names) (and (memq (agents:status s) names) #t))

(define (%active? s)
  (%status-among? s (agents:status-name waiting) (agents:status-name working) (agents:status-name starting)))

;; The ids of those that had ended at your last message, which leave.
(define %left (make-weak-eq-hashtable))

(define (%all-below s) (cons s (apply append (map %all-below (agents:children s)))))

(define (leave-ended! c)
  (chat/source:check-conversation 'chat/conversation:leave-ended! c)
  (let ([a (agent-of c)])
    (when a
      (hashtable-set! %left c
        (map agents:id (remp %active? (apply append (map %all-below (agents:children a))))))
      (%mark-stale! c))))

(define (%listed? entry c s)
  (let ([id (agents:id s)] [left (hashtable-ref %left c '())])
    (cond
      ;; Opening a failed one in the block is what lets it go.
      [(%open? entry c '%subagents (%subagent-keys s) #f) #t]
      [(%active? s)
       (when (member id left) (hashtable-set! %left c (remove id left)))
       #t]
      [(agents:unopened-failure? s) #t]
      [else (not (member id left))])))

(define (%urgency s)
  (case (agents:status s)
    [(waiting) 0]
    [(failed) 1]
    [(working starting) 2]
    [else 3]))

(define-record-type (%shown-subagent %make-shown %shown?)
  (sealed #t)
  (fields agent below urgency))

(define (%shown-below entry c subagents)
  (fold-right
    (lambda (s rest)
      (let ([shown (%shown-below entry c (agents:children s))])
        (if (or (%listed? entry c s) (pair? shown))
            (cons (%make-shown s shown (fold-left (lambda (u b) (fxmin u (%shown-subagent-urgency b))) (%urgency s) shown)) rest)
            rest)))
    '() subagents))

(define (%count-shown shown) (fold-left (lambda (n s) (fx+ n 1 (%count-shown (%shown-subagent-below s)))) 0 shown))

(define (%flattened shown depth sorted?)
  (apply append
    (map (lambda (s) (cons (cons (%shown-subagent-agent s) depth) (%flattened (%shown-subagent-below s) (fx+ depth 1) sorted?)))
         (if sorted? (list-sort (lambda (a b) (fx< (%shown-subagent-urgency a) (%shown-subagent-urgency b))) shown) shown))))

;; One that ran others is not counted beside them, as in the agents list.
(define (%lowest shown)
  (apply append
    (map (lambda (s) (if (null? (%shown-subagent-below s)) (list (%shown-subagent-agent s)) (%lowest (%shown-subagent-below s))))
         shown)))

(define (%subagents-title shown)
  (let ([statuses (map agents:status (%lowest shown))])
    (string-append "Subagents · "
      (joined
        (filter values
          (map (lambda (words)
                 (let ([n (length (filter (lambda (status) (memq status (cdr words))) statuses))])
                   (and (fx> n 0) (format "~a ~a" n (car words)))))
               (list (list "waiting" (agents:status-name waiting))
                     (list "working" (agents:status-name working) (agents:status-name starting))
                     (list "failed" (agents:status-name failed))
                     (list "finished" (agents:status-name finished))
                     (list "stopped" (agents:status-name idle) (agents:status-name stopped))
                     (list "unknown" (agents:status-name unknown)))))
        ", "))))

(define (%summary-of entry c keys)
  (let* ([clause (chat/source:status-subagent (cdr entry))] [found (and clause (clause c keys))])
    (and (chat/source:subagent-summary? found) found)))

(define (%summary-text summary)
  (let ([task (chat/source:subagent-summary-task summary)] [tools (chat/source:subagent-summary-tools summary)]
        [output (chat/source:subagent-summary-output summary)])
    (let ([said (filter values (list (and task (string-append "Task: " task))
                                     (and (pair? tools) (string-append "Last tools: " (joined tools ", ")))
                                     output))])
      (if (null? said) "Nothing more is known of it" (joined said "\n\n")))))

(define (%row-datums entry c s depth)
  (let* ([keys (%subagent-keys s)] [detail (agents:detail s)]
         [row (apply chat/drawing:subagent (list (cons 'key keys) (cons 'status (agents:status s)) (cons 'depth depth))
                (chat/drawing:subagent-title '() (agents:title s)) " " (chat/drawing:subagent-state '() (agents:status-text s))
                (append (if detail (list " " (chat/drawing:subagent-detail '() (string-append "· " detail))) '())
                        (list " " (chat/drawing:subagent-age '() (agents:age-text s)) "\n")))]
         [summary (and (%open? entry c '%subagents keys #f) (%summary-of entry c keys))])
    (if summary
        (list row (chat/drawing:output (list (cons 'key (cons 'summary keys))) (ended-line (%summary-text summary))))
        (list row))))

(define %most-rows 5)

(define (%subagent-datums entry c)
  (let* ([a (agent-of c)] [shown (if a (%shown-below entry c (agents:children a)) '())])
    (if (null? shown)
        '()
        (let* ([open? (%open? entry c '%subagents 'block #t)] [all (%count-shown shown)]
               [rows (%flattened shown 0 (fx> all %most-rows))]
               [rest (if (%open? entry c '%subagents 'more #f) 0 (fxmax 0 (fx- all %most-rows)))])
          (list
            (apply chat/drawing:subagents
              (list (cons 'key 'subagents) (cons 'open open?)
                    (cons 'chosen (hashtable-contains? %folds (%fold-key entry c '%subagents 'block))))
              (chat/drawing:fold-header '() (chat/drawing:subject '() (%subagents-title shown)) "\n")
              (if open?
                  (append
                    (apply append (map (lambda (row) (%row-datums entry c (car row) (cdr row))) (list-head rows (fx- all rest))))
                    (if (fx> rest 0) (list (chat/drawing:more-subagents '((key . more)) (format "~a more\n" rest))) '()))
                  '())))))))

(define %aging #f)

;; An age changes with no change of its subagent. The timer's own batch
;; writes the blocks again, and starts the next timer.
(define (%age-while-drawn! b)
  (when (and (not %aging) (views:drawn? b))
    (set! %aging (timers:run-after 60 (lambda ()
                                        (set! %aging #f)
                                        (for-each (lambda (p) (%mark-stale! (cdr p))) (chat/source:live-entries)))))))

(define (%write-subagents! entry c b)
  (let ([node (part b 'chat/drawing:subagent-list)])
    (when node
      (let ([datums (%subagent-datums entry c)])
        (%rescuing-cursors b (lambda () (buffers:with-silent-edits b (buffers:reconcile! b node datums))))
        (unless (null? datums) (%age-while-drawn! b))))))

(define (%subagents-changed a)
  (let ([p (find (lambda (p) (eq? (agent-of (cdr p)) a)) (chat/source:live-entries))])
    (when p (%mark-stale! (cdr p)))))

;; What of a chat's agent is drawn outside its transcript: its block of
;; subagents, and the chats that show one of them, which their source may
;; read again here.
(define (%write-beside! c)
  (let* ([entry (chat/source:entry-of c)] [b (hashtable-ref %buffers c #f)])
    (when (and entry b (buffers:live? b) (chat/source:live? entry c))
      (%write-subagents! entry c b)
      (for-each
        (lambda (w)
          (let ([wb (hashtable-ref %buffers w #f)] [clause (chat/source:status-subagent (cdr entry))])
            (when (and wb (buffers:live? wb))
              (when clause (clause c (cdr (hashtable-ref %watched w #f))))
              (rewrite! entry w wb))))
        (%watches-of c)))))

(define (%parent-line c)
  (let* ([w (hashtable-ref %watched c #f)] [parent (car w)] [s (%subagent-at parent (cdr w))] [b (hashtable-ref %buffers parent #f)])
    (chat/drawing:parent-line '((key . parent))
      (string-append "Subagent of " (if (and b (buffers:live? b)) (buffers:name b) "a chat")
                     (if s (string-append " · " (agents:status-text s)) "") " ")
      (%back-button '() "Back") "\n")))

(commands:define-command (back)
  "Goes from a subagent's chat to its agent's, where point was in it."
  (let-values ([(v position) (place)])
    (unless (layout:locked? (layout:view-node v))
      (layout:select! v))
    (let ([w (hashtable-ref %watched (current-shown 'chat/conversation:back) #f)])
      (unless w (error 'chat/conversation:back "this chat shows no subagent"))
      (let ([b (buffer (car w))])
        (mark-dirty! (car w))
        (use! (car w))
        (layout:switch-to-buffer b)))))

(ui:define-button %back-button back)

(define (%watch! entry parent keys c)
  (hashtable-set! %watched c (cons parent keys))
  (let ([b (buffer-of entry c)])
    (rewrite! entry c b)
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) (fx+ (document:node-start (part b 'chat/drawing:places)) 1))))

(define (%point-on-row! entry c keys)
  (show! c)
  (let ([b (buffer-of entry c)])
    (%write-subagents! entry c b)
    (let* ([blocks (children (part b 'chat/drawing:subagent-list))]
           [row (and (pair? blocks)
                     (find (lambda (n) (and (eq? (document:node-kind n) 'chat/drawing:subagent) (equal? (chat/drawing:attribute n 'key) keys)))
                           (children (car blocks))))])
      (when row
        (views:set-point! (layout:selected-view) (fx+ (document:node-start row) 1))))))

(define (open-subagent! entry c keys)
  (let* ([clause (chat/source:status-subagent (cdr entry))] [found (and clause (clause c keys))])
    (cond
      [(chat/source:subagent-summary? found)
       (set-fold! entry c '%subagents 'block #t)
       (set-fold! entry c '%subagents 'more #t)
       (set-fold! entry c '%subagents keys #t)
       (%point-on-row! entry c keys)
       #t]
      [(and found (chat/source:live? entry found)) (show! found) #t]
      [found (%watch! entry c keys found) #t]
      [else #f])))

;; A row that shows what is known of its subagent closes; any other opens
;; its subagent, as the agents list does.
(define (open-row! c keys)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:open-row! c)] [s (%subagent-at c keys)]
         [summary? (and (%summary-of entry c keys) #t)])
    (cond
      [(and summary? (%open? entry c '%subagents keys #f))
       (set-fold! entry c '%subagents keys #f)]
      [(not s) (error 'chat:open-subagent "the subagent is not told of any more")]
      ;; agents:open would move point to the row, which is in sight.
      [summary?
       (set-fold! entry c '%subagents 'block #t)
       (set-fold! entry c '%subagents 'more #t)
       (set-fold! entry c '%subagents keys #t)
       (agents:mark-seen! s)]
      [else (%keeping-prompt-point (lambda () (agents:open s)))])))

;; One who opened it by a click keeps the cursor in the prompt, though
;; what opens may move point, as to a question of the subagent's.
(define (%keeping-prompt-point open)
  (let-values ([(v position) (place)])
    (let* ([b (views:buffer v)]
           [kept (and (keys:event? (keys:command-event)) (point-in-prompt? v) (buffers:anchor b (views:point v)))])
      (open)
      (when (and kept (eq? (views:buffer v) b))
        (views:set-point! v (buffers:anchor-position kept))))))

;; One that a call started may have left the block and the agents list
;; since, so its source is asked too.
(define (open-started! c id)
  (let* ([w (hashtable-ref %watched c #f)] [parent (if w (car w) c)] [keys (append (if w (cdr w) '()) (list id))]
         [entry (chat/source:check-conversation 'chat/conversation:open-started! parent)] [told (%subagent-at parent keys)])
    (cond
      [told (agents:open told)]
      [(not (open-subagent! entry parent keys))
       (error 'chat:open-subagent "the subagent cannot be shown")])))

(define (show-all-subagents! c)
  (set-fold! (chat/source:check-conversation 'chat/conversation:show-all-subagents! c) c '%subagents 'more #t))

;; The prompt keeps its text, so its draft leaves the session of the
;; conversation replaced, as when a chat moves to another session.
(define (replace! c new)
  (let ([entry (chat/source:check-conversation 'chat/conversation:replace! c)])
    (unless (eq? (car (chat/source:check-conversation 'chat/conversation:replace! new)) (car entry))
      (assertion-violation 'chat/conversation:replace! "not a conversation of the same source" c new))
    (let ([shown (hashtable-ref %buffers new #f)])
      (when (and shown (buffers:live? shown))
        (assertion-violation 'chat/conversation:replace! "already shown in a buffer" new)))
    (let ([b (hashtable-ref %buffers c #f)] [left (hashtable-ref %draft-sessions c (chat/source:id entry c))])
      (unless (and b (buffers:live? b))
        (assertion-violation 'chat/conversation:replace! "not shown in a buffer" c))
      (hashtable-set! %draft-sessions new left)
      (%claim! new b left)
      (set! %used (map (lambda (used) (if (eq? used c) new used)) %used))
      (mark-dirty! new))))

;; The conversation is let go once another is in its place, so an agent's
;; program that holds no other is not stopped only to start again.
(define (go-on-in! c new)
  (unless (eq? c new)
    (let ([entry (chat/source:check-conversation 'chat/conversation:go-on-in! c)])
      (replace! c new)
      ((chat/source:session-close! (cdr entry)) c)))
  (changed! new))

(define (set-prompt! c content)
  (let ([entry (chat/source:check-conversation 'chat/conversation:set-prompt! c)])
    (unless (chat/source:content? content)
      (assertion-violation 'chat/conversation:set-prompt! "not content" content))
    (set-prompt-content! (buffer-of entry c) content)))

(define (add-to-prompt! c text)
  (let ([entry (chat/source:check-conversation 'chat/conversation:add-to-prompt! c)])
    (unless (string? text)
      (assertion-violation 'chat/conversation:add-to-prompt! "not a string" text))
    (let* ([b (buffer-of entry c)] [current (prompt-text b)])
      (set-prompt-text! b (cond [(string=? current "") text]
                                 [(char=? (string-ref current (fx- (string-length current) 1)) #\newline)
                                  (string-append current text)]
                                 [else (string-append current "\n" text)])))))

(define (%put-before content current) (chat/source:joined-content (list content current) "\n"))

(define (return! b content) (set-prompt-content! b (%put-before content (prompt-content b))))

(define (put-back! c content)
  (let ([entry (chat/source:check-conversation 'chat/conversation:put-back! c)])
    (unless (chat/source:content? content)
      (assertion-violation 'chat/conversation:put-back! "not content" content))
    (if (chat/source:live? entry c)
        ;; Saved at once, as whoever gives it back may have no other copy.
        (let ([b (buffer-of entry c)])
          (%take-draft! entry c)
          (return! b content)
          (saved:set! (chat/source:prompt-drafts (cdr entry)) (%drafts-updated entry (%drafts entry) c (prompt-content b))))
        (%put-in-draft! entry c content))))

;; The chat was closed meanwhile: its session's next one begins with it.
(define (%put-in-draft! entry c content)
  (let ([id (chat/source:id entry c)])
    (cond
      [id
       (saved:set! (chat/source:prompt-drafts (cdr entry))
         (cons (cons id (%put-before content (%draft-of entry c))) (remp (lambda (d) (equal? (car d) id)) (%drafts entry))))]
      [else (remember! entry (chat/source:content-text content))])))

(define (current-buffer)
  (let ([v (views:current)])
    (unless v (error 'chat "no view is current"))
    (or (views:buffer v) (error 'chat "this window shows no buffer yet"))))

(define (start! name folder)
  ((chat/source:session-start (tables:ref chat/source:sources name #f)) folder))

(define open!
  (case-lambda
    [(name) (open! name #f)]
    [(name new?)
     (%check-source-name 'chat/conversation:open! name)
     (let* ([b (current-buffer)] [last (and (not new?) (last-in b name))])
       (show! (if last (cdr last) (start! name (folder-for b)))))]))

(define (%relative dir path)
  (let ([d (string-append (without-slash dir) "/")])
    (if (and (fx>= (string-length path) (string-length d)) (string=? (substring path 0 (string-length d)) d))
        (substring path (string-length d) (string-length path))
        path)))

(define (%region-text entry c b start end)
  (let* ([doc (buffers:document b)] [path (files:path b)]
         [first (document:line doc start)]
         [last (document:line doc (if (and (fx> end start) (eqv? (document:token doc (fx- end 1)) #\newline))
                                      (fx- end 1)
                                      end))])
    (if (and path (not (buffers:modified? b)))
        (string-append (%relative (folder entry c) path) ":" (number->string first)
                       (if (fx= first last) "" (string-append "-" (number->string last))))
        (string-append "```" (buffers:name b) " lines " (number->string first) "-" (number->string last) "\n"
                       (ended-line (buffers:text-between doc start end)) "```"))))

(define (region-text c b start end)
  (let ([entry (chat/source:check-conversation 'chat/conversation:region-text c)])
    (unless (buffers:buffer? b)
      (assertion-violation 'chat/conversation:region-text "not a buffer" b))
    (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end (document:length (buffers:document b))))
      (assertion-violation 'chat/conversation:region-text "not a start and an end in the buffer" start end))
    (%region-text entry c b start end)))

;; The lines a question stands below a view's top, as the row with a
;; message of yours floats over the first where there is one above.
(define (lines-under-message b)
  (if (pair? (message-starts b (part b 'chat/drawing:transcript))) 2 0))

(define (%question-to-show entry c)
  (let ([questions (questions-of entry c)] [a (agent-of c)])
    (let-values ([(q asker) (if a (agents:first-question a) (values #f #f))])
      (or (and q (find (lambda (own) (equal? (%question-id entry own) (agents:question-id q))) questions))
          (and (pair? questions) (car questions))))))

;; Point goes on the question and on none of its answers, where a RET
;; meant for the window left would give one nobody has read.
(define (%show-question! entry c)
  (show! c)
  (let ([q (%question-to-show entry c)] [b (buffer-of entry c)])
    (when q
      (let ([id (%question-id entry q)])
        (unless (%question-node-of b id)
          (rewrite! entry c b))
        (let ([view (layout:selected-view)] [at (document:node-start (%question-node-of b id))])
          (views:set-point! view (fx+ at 1))
          (views:place! view at (views:edge start) (lines-under-message b)))))))

(define (answer-question! c id value)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:answer-question! c)]
         [q (find (lambda (q) (equal? (%question-id entry q) id)) (questions-of entry c))])
    (unless q
      (error 'chat/conversation:answer-question! "the question has been answered"))
    ((chat/source:questions-answer! (cdr entry)) c q value)))

(define (remember! entry text)
  (let ([history (chat/source:prompt-history (cdr entry))])
    (saved:set! history (cons text (remove text (history))))))

(define (put-back-all! entry c contents)
  (unless (null? contents)
    (return! (buffer-of entry c) (chat/source:joined-content contents "\n"))))

(define (%tell-cancel! entry c)
  (put-back-all! entry c ((chat/source:prompt-cancel! (cdr entry)) c)))

(define (cancel! c)
  (let* ([entry (chat/source:check-conversation 'chat/conversation:cancel! c)] [m (chat/moves:move-of c)])
    (if m (%stop-move! entry c m) (%tell-cancel! entry c))))

(define (cancel-turn! c)
  (%tell-cancel! (chat/source:check-conversation 'chat/conversation:cancel-turn! c) c))

(define (settle! who)
  (let* ([c (current-conversation who)] [entry (chat/source:entry-of c)] [t (trouble-of entry c)])
    (unless t
      (error who (string-append (chat/source:title entry c) " has nothing to try again")))
    ((chat/source:trouble-settle! t))))

(commands:define-command (%settle)
  "Does what the button pushed says about the chat's trouble."
  (settle! 'chat:retry))

(ui:define-button %settle-button %settle)

(define (item-at entry c b position)
  (let ([wrapper (enclosing-of b position '(chat/drawing:item))])
    (and wrapper
         (let ([key (chat/drawing:attribute wrapper 'key)] [item-key (chat/source:transcript-item-key (cdr entry))])
           (find (lambda (i) (equal? (item-key i) key)) (chat/looking:items entry c))))))

(define (item-of-node entry c id)
  (let ([node-of (chat/source:tree-node-of (cdr entry))])
    (find (lambda (i) (equal? (node-of c i) id)) (chat/looking:items entry c))))

(define (%start-in datum key doc at)
  (cond
    [(equal? (%datum-key datum) key) (fx+ at 1)]
    [(and (eq? (car datum) 'chat/drawing:group) (assoc key (%of datum 'members)))
     ;; A folded group's header stands for what it holds.
     (let ([member (find (lambda (n) (equal? (chat/drawing:attribute n 'key) key))
                         (filter (lambda (n) (eq? (document:node-kind n) 'chat/drawing:item)) (children (document:token doc (fx+ at 1)))))])
       (if member (fx+ (document:node-start member) 1) (fx+ at 1)))]
    [else #f]))

(define (item-start entry c b item)
  (let ([written (hashtable-ref %written-transcripts b #f)] [key ((chat/source:transcript-item-key (cdr entry)) item)])
    (and written
         (let ([datums (%written-datums written)] [lengths (%written-lengths written)])
           (let loop ([j 0] [at (fx+ (document:node-start (part b 'chat/drawing:transcript)) 1)])
             (cond
               [(fx= j (vector-length datums)) #f]
               [(%start-in (vector-ref datums j) key (buffers:document b) at)]
               [else (loop (fx+ j 1) (fx+ at (vector-ref lengths j)))]))))))

;; The status line asks on every draw, and reading every item back from
;; the document takes a long chat milliseconds; the record of what was
;; written gives each item's kind and length.
;; The first of these changes with the folds, which draw the same items
;; anew and add nothing.
(define (contents b)
  (let ([written (hashtable-ref %written-transcripts b #f)] [questions (part b 'chat/drawing:questions)])
    (let ([datums (if written (%written-datums written) (vector))])
      (vector %datums-version (vector-length datums)
              (if (fx> (vector-length datums) 0) (vector-ref datums (fx- (vector-length datums) 1)) #f)
              (if questions (length (children questions)) 0)))))

(define (message-starts b transcript)
  (let ([written (hashtable-ref %written-transcripts b #f)])
    (if written
        (let ([datums (%written-datums written)] [lengths (%written-lengths written)])
          (let loop ([j 0] [at (fx+ (document:node-start transcript) 1)] [acc '()])
            (if (fx= j (vector-length datums))
                (reverse acc)
                (loop (fx+ j 1) (fx+ at (vector-ref lengths j))
                      (if (eq? (car (vector-ref datums j)) 'chat/drawing:user-message) (cons (fx+ at 1) acc) acc)))))
        '())))

(define (own-message-at entry c position)
  (let* ([b (buffer-of entry c)] [before (filter (lambda (s) (fx<= s position)) (message-starts b (part b 'chat/drawing:transcript)))])
    (and (pair? before) (item-at entry c b (car (last-pair before))))))

(define (files-edited! c paths)
  (let ([entry (chat/source:check-conversation 'chat/conversation:files-edited! c)])
    (unless (and (list? paths) (for-all string? paths))
      (assertion-violation 'chat/conversation:files-edited! "not a list of paths" paths))
    (for-each
      (lambda (path)
        (let ([b (files:buffer-visiting path)])
          (when b
            (if (buffers:modified? b)
                (add-notice! entry c (chat/source:level warning)
                  (string-append (buffers:name b) " has unsaved changes, so " (chat/source:title entry c)
                                 "'s edit of its file is not shown in it"))
                (spawn-task (lambda (restore) (files:revert-from-file b)))))))
      paths)))

(define (%chat-edited b edit)
  (when (and (not (buffers:edit-silent? edit)) (conversation-of b))
    (set! %drafts-changed? #t)))

(define (%draft-kept? b) (and (conversation-of b) #t))

(define %closing-unasked #f)

(define (closing-unasked? c) (eq? c %closing-unasked))

(define (end! c)
  ;; Another entry of buffers:kill-queries can keep the chat, whose next
  ;; closing is asked about.
  (dynamic-wind
    (lambda () (set! %closing-unasked c))
    (lambda () (buffers:kill! (buffer c)))
    (lambda () (set! %closing-unasked #f))))

;; What it finished is no news to one who kills the chat.
(define (%forget-seen-agent! c)
  (let ([a (agent-of c)] [key (hashtable-ref %agent-keys c #f)])
    (when (and a (not (and key (%put-away-of key)))) (agents:mark-seen! a))
    (%forget-agent! c)))

(define (%chat-buffer-killed b)
  (let ([c (shown-in b)])
    (cond
      [(not c)]
      [(watched? c) (%forget-watched! c)]
      [else
       (%kill-watches! c)
       (%close-chat! b c)])))

(define (%close-chat! b c)
  (%give-up-name! b)
  (let* ([entry (chat/source:entry-of c)] [d (%moved-draft entry c)] [content (prompt-content b)])
    (saved:set! (chat/source:prompt-drafts (cdr entry))
      (%drafts-updated entry (%drafts entry) c (if d (%put-before (cdr d) content) content)))
    (chat/pictures:keep-only! c '())
    (hashtable-delete! %buffers c)
    (hashtable-delete! %claims b)
    ((chat/source:session-close! (cdr entry)) c)
    (%forget-seen-agent! c)))

(define (%look-changed c)
  (unless (chat/looking:look-of c) (%drop-place-notices! c))
  (when (chat/source:entry-of c) (mark-dirty! c)))

(define (%tree-read c)
  (let ([entry (chat/source:entry-of c)])
    (when (and entry (chat/source:live? entry c))
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%show-kept-place! entry c))))))))

(for-each (lambda (v) (%tell-put-away! (car v) (cdr v))) (%put-away))

(keys:bind! watch-keymap "q" back)
(hooks:add! agents:changed %subagents-changed)
(hooks:add! chat/looking:changed %look-changed)
(hooks:add! chat/looking:tree-read %tree-read)
(hooks:add! chat/moves:changed mark-dirty!)
(hooks:add! chat/pictures:changed (lambda (c) (when (chat/source:entry-of c) (mark-dirty! c))))
(hooks:add! chat/source:source-defined %take-conversations!)
(hooks:add! buffers:after-edit %chat-edited)
(hooks:add! buffers:killed %chat-buffer-killed)
(hooks:add! files:directory-finders %chat-buffer-directory)
(hooks:add! files:unsaved-kept %draft-kept?)

(advice-add! batch-ended
  (lambda (ended)
    (guard (c [#t (report c)])
      (call-as-owner %self (lambda () (%redraw-dirty!))))
    (ended)))
