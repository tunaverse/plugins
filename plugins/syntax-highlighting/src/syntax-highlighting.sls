#!tuna
(plugin syntax-highlighting)
(import (buffers) (document) (jobs) (languages) (modes) (hooks) (tables))

(define %self (current-owner))

(tables:define-table highlighters
  "Maps a major mode, or a language as languages:of gives a mode's, to a highlighter. A buffer's highlighter is the entry of the first mode in its mode's ancestry that has one, else the entry of its mode's language, else the first a chooser returns.")

(hooks:define-hook choosers
  "Called with a major mode, or #f for a language that names none, and its language or #f; each entry returns a highlighter or #f, and a buffer or an embedded range with no entry in syntax-highlighting:highlighters takes the first highlighter returned.")

(buffers:define-layer faces (priority -10) (sticky after) (evaporate))

(buffers:define-layer embedded (evaporate))

(modes:define-minor-mode mode
  "Whether a buffer's faces are set, so a user can read a buffer in one colour. Its highlighting job runs either way."
  (default #t)
  (on-change (lambda (on?) (%note-faces-changed!))))

(module %internals
  (make-highlighter-record highlighter-record? check-main-thread note-faces-changed! note-mode-set!
   note-mode-set-delaying-hooks! note-module-loaded! stop-stale! start-pending! stop! forget-buffer! send-edit!
   update-buffer! reread-input! update-all! buffer-data-version buffer-running?)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define-record-type highlighter-record
    (sealed #t)
    (fields worker layers input faces-index embedded-index))

  ;; A language's guest is #f once its job raised, until a retry, so a
  ;; highlighter that always raises is not started again at every batch.
  (define-record-type state
    (sealed #t)
    (fields buffer highlighter (mutable language) (mutable job) (mutable input) (mutable data) (mutable data-version)
            (mutable faces?) layers (mutable answered-version) (mutable embedded-changed?) documents guests
            (mutable malformed-told?)))

  (define-record-type guest
    (sealed #t)
    (fields language highlighter (mutable job)))

  (define-record-type document-record
    (sealed #t)
    (fields id language guest (mutable pieces) (mutable text) (mutable version) (mutable edits) (mutable given)
            (mutable data) (mutable stale?)))

  (define-record-type guest-edit
    (sealed #t)
    (fields version at removed inserted))

  (define running (make-eq-hashtable))

  ;; A buffer whose job or input raised keeps the highlighter that did, so
  ;; one that always raises is not started again after every batch.
  (define failed (make-weak-eq-hashtable))

  (define restarts (make-weak-eq-hashtable))

  ;; A preview's mode is set with its hooks delayed and its job starts
  ;; then; the hooks running later complete that visit, which is no new
  ;; mode to restart for. modes:set-major-mode runs the same hook, so only
  ;; the mode the preview set counts as its visit.
  (define previewed (make-weak-eq-hashtable))

  (define check-all? #t)
  (define faces-changed? #f)

  ;; An id is never used again, so an answer for a range closed since
  ;; finds no document.
  (define last-id 0)

  (define (note-faces-changed!) (set! faces-changed? #t))
  (define (note-module-loaded!) (set! check-all? #t))

  (define (note-mode-set! buffer)
    (let ([preview-mode (eq-hashtable-ref previewed buffer #f)])
      (eq-hashtable-delete! previewed buffer)
      (unless (eq? preview-mode (modes:major-mode buffer))
        (eq-hashtable-set! restarts buffer #t))))

  (define (note-mode-set-delaying-hooks! buffer)
    (eq-hashtable-set! previewed buffer (modes:major-mode buffer))
    (eq-hashtable-set! restarts buffer #t))

  (define (highlighter-for mode language)
    (or (and mode (exists (lambda (m) (tables:ref highlighters m #f)) (modes:ancestry mode)))
        (and language (tables:ref highlighters language #f))
        (exists (lambda (entry) (entry mode language)) (hooks:entries choosers))))

  (define (highlighter-of buffer)
    (let ([mode (modes:major-mode buffer)])
      (highlighter-for mode (languages:of mode))))

  (define (language-mode language)
    (let ([m (tables:ref languages:mode language #f)])
      (and (symbol? m) (tables:ref modes:hooks m #f) m)))

  (define (faces-on? buffer)
    (and (buffers:with-buffer buffer (mode)) #t))

  (define (current? s)
    (eq? (eq-hashtable-ref running (state-buffer s) #f) s))

  (define (clear! buffer layer)
    (buffers:set-spans! layer 0 (document:length (buffers:document buffer)) '()))

  (define (stop-guests! s)
    (vector-for-each
      (lambda (g) (when (and g (guest-job g)) (jobs:stop! (guest-job g))))
      (hashtable-values (state-guests s)))
    (hashtable-clear! (state-guests s))
    (hashtable-clear! (state-documents s)))

  (define (forget! s)
    (let ([buffer (state-buffer s)])
      (eq-hashtable-delete! running buffer)
      (stop-guests! s)
      (when (buffers:live? buffer)
        (for-each (lambda (layer) (clear! buffer layer)) (state-layers s)))))

  (define (stop! buffer)
    (let ([s (eq-hashtable-ref running buffer #f)])
      (when s
        (forget! s)
        (jobs:stop! (state-job s)))))

  (define (fail! s)
    (let ([buffer (state-buffer s)])
      (stop! buffer)
      (eq-hashtable-set! failed buffer (state-highlighter s))))

  ;; An input is read often, and a buffer's language changes only with
  ;; its mode or when a module loads, so the state keeps it.
  (define (buffer-language buffer)
    (languages:of (modes:major-mode buffer)))

  (define (input-of s)
    (let ([buffer (state-buffer s)])
      (buffers:with-buffer buffer
        ((highlighter-record-input (state-highlighter s)) buffer (state-language s) (state-data s)))))

  (define (send-input! s)
    (guard (c [(not (cancelled? c)) (report c) (fail! s)])
      (let ([input (input-of s)])
        (unless (equal? input (state-input s))
          (state-input-set! s input)
          (jobs:send! (state-job s) (cons 'input input))))))

  (define (text-offset doc position)
    (document:offset doc position (document:unit characters)))

  ;; A position counts tokens the host's job does not see.
  (define (send-host! s message start end . rest)
    (let ([doc (buffers:document (state-buffer s))])
      (jobs:send! (state-job s) (cons* message (text-offset doc start) (text-offset doc end) rest))))

  (define (extent pieces) (cons (caar pieces) (cdar (last-pair pieces))))

  (define (document-text doc pieces)
    (fold-left
      (lambda (acc piece)
        (let ([slice (document:slice doc (car piece) (cdr piece))])
          (if acc (document:replace acc (document:length acc) (document:length acc) slice) slice)))
      #f pieces))

  (define (guest-input s g data)
    (let ([buffer (state-buffer s)])
      (buffers:with-buffer buffer
        ((highlighter-record-input (guest-highlighter g)) buffer (guest-language g) data))))

  (define (close-document! s d)
    (hashtable-delete! (state-documents s) (document-record-id d))
    (let ([g (document-record-guest d)])
      (when (guest-job g)
        (jobs:send! (guest-job g) (list 'close (document-record-id d))))))

  (define (stop-idle-guests! s)
    (let ([used (map document-record-guest (vector->list (hashtable-values (state-documents s))))])
      (vector-for-each
        (lambda (g)
          (when (and g (not (memq g used)))
            (when (guest-job g) (jobs:stop! (guest-job g)))
            (hashtable-delete! (state-guests s) (guest-language g))))
        (hashtable-values (state-guests s)))))

  (define (receive-guest! s g result)
    (when (and (current? s) (eq? (hashtable-ref (state-guests s) (guest-language g) #f) g)
               (buffers:live? (state-buffer s)))
      ;; A job sends data only when it differs from the last it sent, so
      ;; data read before an edit is kept, as a buffer's job's is.
      (let ([d (hashtable-ref (state-documents s) (cadr result) #f)])
        (when d
          (case (car result)
            [(answer)
             (unless (document-record-stale? d)
               (let-values ([(start end spans) (answer-now d (caddr result) (list-ref result 3) (list-ref result 4)
                                                 (list-ref result 5))])
                 (lay-answer! s d start end spans)))]
            [(data)
             (document-record-data-set! d (list-ref result 3))
             (guard (c [(not (cancelled? c)) (report c) (guest-failed! s g)])
               (let ([given (guest-input s g (document-record-data d))])
                 (cond
                   [(not given)
                    (close-document! s d)
                    (send-host! s 'plain (car (extent (document-record-pieces d))) (cdr (extent (document-record-pieces d))))
                    (stop-idle-guests! s)]
                   [(not (equal? given (document-record-given d)))
                    (document-record-given-set! d given)
                    (jobs:send! (guest-job g) (cons* 'input (document-record-id d) given))])))])))))

  ;; An answer read before later edits is moved through them, as
  ;; buffers:set-spans! moves a buffer's job's spans: a job that answers
  ;; for a range answers only for its edits' ranges after them, so an
  ;; answer dropped would leave the rest of its range as it was.
  (define (answer-now d version start end spans)
    (let ([since (reverse (filter (lambda (e) (fx> (guest-edit-version e) version)) (document-record-edits d)))])
      (define (start-moved p)
        (fold-left (lambda (p e)
                     (let ([at (guest-edit-at e)] [removed (guest-edit-removed e)] [inserted (guest-edit-inserted e)])
                       (cond [(fx< p at) p] [(fx>= p (fx+ at removed)) (fx+ p (fx- inserted removed))] [else (fx+ at inserted)])))
                   p since))
      (define (end-moved p)
        (fold-left (lambda (p e)
                     (let ([at (guest-edit-at e)] [removed (guest-edit-removed e)] [inserted (guest-edit-inserted e)])
                       (cond [(fx<= p at) p] [(fx>= p (fx+ at removed)) (fx+ p (fx- inserted removed))] [else at])))
                   p since))
      (document-record-edits-set! d (reverse since))
      (if (null? since)
          (values start end spans)
          (values (start-moved start) (fxmax (start-moved start) (end-moved end))
                  (list->vector
                    (filter (lambda (x) (fx< (car x) (cadr x)))
                      (map (lambda (x) (list (start-moved (car x)) (end-moved (cadr x)) (caddr x))) (vector->list spans))))))))

  ;; An end at a piece's end stays in that piece, not at the next one's
  ;; start.
  (define (pieces-position pieces g end?)
    (let loop ([pieces pieces] [before 0])
      (let* ([p (car pieces)] [n (fx- (cdr p) (car p))])
        (if (or (null? (cdr pieces)) (if end? (fx<= g (fx+ before n)) (fx< g (fx+ before n))))
            (fx+ (car p) (fx- g before))
            (loop (cdr pieces) (fx+ before n))))))

  ;; The spans and the pieces are both sorted, so one pass splits each
  ;; span at the pieces it crosses; a quoted block has a piece per line.
  (define (lay-answer! s d start end spans)
    (let* ([pieces (document-record-pieces d)] [doc (buffers:document (state-buffer s))]
           [a (pieces-position pieces start #f)] [b (pieces-position pieces end #t)]
           [ranges (filter (lambda (r) (fx< (car r) (cdr r)))
                     (map (lambda (p) (cons (fxmax a (car p)) (fxmin b (cdr p)))) pieces))]
           [laid (let next ([k 0] [ps pieces] [before 0] [acc '()])
                   (if (or (fx= k (vector-length spans)) (null? ps))
                       (reverse acc)
                       (let* ([span (vector-ref spans k)] [gs (car span)] [ge (cadr span)]
                              [p (car ps)] [n (fx- (cdr p) (car p))])
                         (if (fx<= (fx+ before n) gs)
                             (next k (cdr ps) (fx+ before n) acc)
                             (next (fx+ k 1) ps before
                                   (let split ([ps ps] [before before] [acc acc])
                                     (if (or (null? ps) (fx>= before ge))
                                         acc
                                         (let* ([p (car ps)] [n (fx- (cdr p) (car p))]
                                                [from (fx+ (car p) (fxmax 0 (fx- gs before)))]
                                                [to (fx+ (car p) (fxmin n (fx- ge before)))])
                                           (split (cdr ps) (fx+ before n)
                                                  (if (fx< from to) (cons (list from to (caddr span)) acc) acc))))))))))])
      (unless (null? ranges)
        (jobs:send! (state-job s)
          (list 'embedded
                (map (lambda (r) (cons (text-offset doc (car r)) (text-offset doc (cdr r)))) ranges)
                (list->vector
                  (map (lambda (x) (list (text-offset doc (car x)) (text-offset doc (cadr x)) (caddr x))) laid)))))))

  (define (guest-failed! s g)
    (when (guest-job g) (jobs:stop! (guest-job g)))
    (hashtable-set! (state-guests s) (guest-language g) #f)
    (vector-for-each
      (lambda (d)
        (when (eq? (document-record-guest d) g)
          (hashtable-delete! (state-documents s) (document-record-id d))
          (let ([e (extent (document-record-pieces d))]) (send-host! s 'plain (car e) (cdr e)))))
      (hashtable-values (state-documents s))))

  (define (guest-of s language)
    (let ([found (hashtable-ref (state-guests s) language 'none)])
      (cond
        [(not (eq? found 'none)) found]
        [else
         ;; A highlighter colouring a range of its own buffer could not tell
         ;; that range's input and data from the buffer's.
         (let ([h (highlighter-for (language-mode language) language)])
           (and (highlighter-record? h) (highlighter-record-faces-index h) (not (eq? h (state-highlighter s)))
                (let ([g (make-guest language h #f)])
                  (hashtable-set! (state-guests s) language g)
                  g)))])))

  (define (start-guest! s g)
    (let ([h (guest-highlighter g)])
      (guest-job-set! g
        (jobs:start (highlighter-record-worker h)
                    (list 'embedded (highlighter-record-faces-index h) (length (highlighter-record-layers h)))
                    (lambda (result) (receive-guest! s g result))
                    (lambda (ended)
                      (when (and (current? s) (eq? (hashtable-ref (state-guests s) (guest-language g) #f) g))
                        (guest-failed! s g)))))))

  (define (open-document! s language pieces)
    (let ([g (guest-of s language)])
      (and g
           (guard (c [(not (cancelled? c)) (report c) (guest-failed! s g) #f])
             (let ([given (guest-input s g #f)])
               (and given
                    (begin
                      (unless (guest-job g) (start-guest! s g))
                      (set! last-id (fx+ last-id 1))
                      (let* ([text (document-text (buffers:document (state-buffer s)) pieces)]
                             [d (make-document-record last-id language g pieces text 0 '() given #f #f)])
                        (hashtable-set! (state-documents s) last-id d)
                        (jobs:send! (guest-job g) (list 'open last-id 0 text given))
                        d))))))))

  ;; A host counts excluded parts in characters, since its job sees no
  ;; positions.
  (define (range-pieces doc start end excluded)
    (let* ([n (document:offset doc (document:length doc) (document:unit characters))]
           [c0 (text-offset doc start)]
           [at-offset (lambda (k)
                        (let ([c (fxmin n (fx+ c0 k))])
                          (if (fx= c c0) start (fxmin end (document:position doc c (document:unit characters))))))])
      (let loop ([at start] [excluded excluded] [acc '()])
        (if (null? excluded)
            (reverse (if (fx< at end) (cons (cons at end) acc) acc))
            (let ([a (at-offset (caar excluded))] [b (at-offset (cdar excluded))])
              (loop (fxmax at b) (cdr excluded) (if (fx< at a) (cons (cons at a) acc) acc)))))))

  (define (embedded-value? value)
    (and (list? value) (for-all (lambda (entry) (and (pair? entry) (symbol? (car entry)))) value)
         (let ([name (assq 'language value)] [excluded (assq 'excluded value)] [base (assq 'base value)])
           (and name (string? (cdr name))
                (or (not excluded)
                    (and (list? (cdr excluded))
                         (for-all (lambda (e) (and (pair? e) (fixnum? (car e)) (fixnum? (cdr e)) (fx<= 0 (car e) (cdr e))))
                                  (cdr excluded))))
                (or (not base) (symbol? (cdr base)))))))

  ;; A host's malformed span is its bug, told once per job rather than
  ;; at each of its answers.
  (define (wanted-ranges s)
    (let* ([buffer (state-buffer s)] [doc (buffers:document buffer)])
      (fold-right
        (lambda (span acc)
          (let ([value (caddr span)])
            (cond
              [(not (embedded-value? value))
               (unless (state-malformed-told? s)
                 (state-malformed-told?-set! s #t)
                 (report (condition (make-assertion-violation) (make-who-condition 'syntax-highlighting:embedded)
                                    (make-message-condition "not an embedded range's value")
                                    (make-irritants-condition (list value)))))
               acc]
              [(languages:of-name (cdr (assq 'language value)))
               => (lambda (language)
                    (let* ([excluded (let ([e (assq 'excluded value)]) (if e (cdr e) '()))]
                           [pieces (range-pieces doc (car span) (cadr span)
                                     (list-sort (lambda (a b) (fx< (car a) (car b))) excluded))])
                      (if (null? pieces) acc (cons (cons language pieces) acc))))]
              [else acc])))
        '()
        (buffers:spans (buffers:layer buffer embedded) 0 (document:length doc)))))

  (define (ranges-minus ranges cut)
    (fold-left
      (lambda (rs c)
        (apply append
          (map (lambda (r)
                 (if (or (fx<= (cdr r) (car c)) (fx>= (car r) (cdr c)))
                     (list r)
                     (filter (lambda (x) (fx< (car x) (cdr x))) (list (cons (car r) (car c)) (cons (cdr c) (cdr r))))))
               rs)))
      ranges cut))

  ;; The layer's offsets are of the version its spans were answered at,
  ;; so ranges are read only once the host has answered the buffer's
  ;; version. A range closed and opened again keeps its colours in the
  ;; host until the new document's answer replaces them.
  (define (reconcile-embedded! s)
    (when (and (highlighter-record-embedded-index (state-highlighter s))
               (or (state-embedded-changed? s) (exists document-record-stale? (vector->list (hashtable-values (state-documents s)))))
               (eqv? (state-answered-version s) (buffers:version (state-buffer s))))
      (state-embedded-changed?-set! s #f)
      (let* ([wanted (wanted-ranges s)]
             [open (vector->list (hashtable-values (state-documents s)))]
             [kept (filter (lambda (d)
                             (and (not (document-record-stale? d))
                                  (member (cons (document-record-language d) (document-record-pieces d)) wanted)))
                           open)]
             [closed (filter (lambda (d) (not (memq d kept))) open)]
             [opened (filter values
                       (map (lambda (w)
                              (and (not (exists (lambda (d) (equal? w (cons (document-record-language d) (document-record-pieces d))))
                                                kept))
                                   (open-document! s (car w) (cdr w))))
                            wanted))])
        (for-each (lambda (d) (close-document! s d)) closed)
        (for-each
          (lambda (r) (send-host! s 'plain (car r) (cdr r)))
          (ranges-minus (map (lambda (d) (extent (document-record-pieces d))) closed)
                        (apply append (map document-record-pieces (append kept opened)))))
        (stop-idle-guests! s))))

  (define (retry-embedded! s)
    (state-embedded-changed?-set! s #t)
    (let-values ([(languages gs) (hashtable-entries (state-guests s))])
      (vector-for-each
        (lambda (language g)
          (cond
            [(not g) (hashtable-delete! (state-guests s) language)]
            [(not (eq? (guest-highlighter g) (highlighter-for (language-mode language) language)))
             (when (guest-job g) (jobs:stop! (guest-job g)))
             (hashtable-delete! (state-guests s) language)
             (vector-for-each (lambda (d) (when (eq? (document-record-guest d) g) (document-record-stale?-set! d #t)))
                              (hashtable-values (state-documents s)))]
            [else
             (vector-for-each
               (lambda (d)
                 (when (eq? (document-record-guest d) g)
                   (guard (c [(not (cancelled? c)) (report c) (guest-failed! s g)])
                     (let ([given (guest-input s g (document-record-data d))])
                       (cond
                         [(not given) (document-record-stale?-set! d #t)]
                         [(not (equal? given (document-record-given d)))
                          (document-record-given-set! d given)
                          (jobs:send! (guest-job g) (cons* 'input (document-record-id d) given))])))))
               (hashtable-values (state-documents s)))]))
        languages gs)))

  (define (set-updates! s version updates)
    (let ([buffer (state-buffer s)] [h (state-highlighter s)])
      (let loop ([updates updates])
        (unless (null? updates)
          (let* ([u (car updates)] [type (list-ref (highlighter-record-layers h) (car u))])
            (cond
              [(and (eq? type faces) (not (state-faces? s))) (loop (cdr updates))]
              [(buffers:set-spans! (buffers:layer buffer type) (cadr u) (caddr u) (cadddr u) version)
               (when (eq? type embedded) (state-embedded-changed?-set! s #t))
               (loop (cdr updates))]
              [else (jobs:send! (state-job s) '(resend))]))))))

  (define (receive! s result)
    (when (and (current? s) (buffers:live? (state-buffer s)))
      (case (car result)
        [(spans)
         (state-answered-version-set! s (cadr result))
         (set-updates! s (cadr result) (caddr result))]
        [(data)
         (state-answered-version-set! s (cadr result))
         (state-data-set! s (caddr result))
         (state-data-version-set! s (cadr result))
         (send-input! s)]
        [(data-version)
         (state-answered-version-set! s (cdr result))
         (state-data-version-set! s (cdr result))]
        [(answered) (state-answered-version-set! s (cdr result))])))

  (define (ended! s ended)
    (when (current? s)
      (forget! s)
      (eq-hashtable-set! failed (state-buffer s) (state-highlighter s))))

  (define (start! buffer h)
    (eq-hashtable-delete! failed buffer)
    (guard (c [(not (cancelled? c)) (report c) (eq-hashtable-set! failed buffer h)])
      (unless (highlighter-record? h)
        (assertion-violation 'syntax-highlighting:highlighters "not a highlighter" h))
      (let* ([s (make-state buffer h (buffer-language buffer) #f #f #f #f (faces-on? buffer)
                            (map (lambda (type) (buffers:layer buffer type)) (highlighter-record-layers h))
                            #f #f (make-eqv-hashtable) (make-hashtable string-hash string=?) #f)]
             [input (input-of s)])
        (state-input-set! s input)
        (state-job-set! s
          (jobs:start (highlighter-record-worker h)
                      (list 'buffer (buffers:version buffer) (buffers:document buffer) input (state-faces? s)
                            (highlighter-record-faces-index h) (highlighter-record-embedded-index h)
                            (length (highlighter-record-layers h)))
                      (lambda (result) (receive! s result))
                      (lambda (ended) (ended! s ended))))
        (eq-hashtable-set! running buffer s))))

  (define (reconcile-buffer! buffer)
    (if (buffers:live? buffer)
        (let ([h (highlighter-of buffer)] [s (eq-hashtable-ref running buffer #f)])
          (cond
            [s (unless (eq? h (state-highlighter s))
                 (stop! buffer)
                 (when h (start! buffer h)))]
            [(not h) (eq-hashtable-delete! failed buffer)]
            [(eq-hashtable-contains? failed buffer)
             (unless (eq? h (eq-hashtable-ref failed buffer #f))
               (start! buffer h))]
            [else (start! buffer h)]))
        (eq-hashtable-delete! failed buffer)))

  (define (check-faces! s)
    (let ([on? (faces-on? (state-buffer s))])
      (unless (eq? on? (state-faces? s))
        (state-faces?-set! s on?)
        (when (highlighter-record-faces-index (state-highlighter s))
          (unless on? (clear! (state-buffer s) (buffers:layer (state-buffer s) faces)))
          (jobs:send! (state-job s) (cons 'faces on?))))))

  ;; Spans go before the rest of the batch's end, where screens are drawn
  ;; by advice loaded before or after this, so a buffer whose faces were
  ;; turned off, or whose job stopped, is not drawn with them.
  (define (stop-stale!)
    (vector-for-each
      (lambda (buffer)
        (when (buffers:live? buffer)
          (stop! buffer)))
      (hashtable-keys restarts))
    (vector-for-each
      (lambda (s)
        (let ([buffer (state-buffer s)])
          (unless (and (buffers:live? buffer) (eq? (highlighter-of buffer) (state-highlighter s)))
            (stop! buffer)
            (eq-hashtable-set! restarts buffer #t))))
      (hashtable-values running))
    (when faces-changed?
      (set! faces-changed? #f)
      (vector-for-each check-faces! (hashtable-values running))))

  ;; Jobs start at the end of the batch, so the views that show their
  ;; buffers by then are there for their input to read.
  (define (start-pending!)
    (let ([again (hashtable-keys restarts)])
      (hashtable-clear! restarts)
      (vector-for-each
        (lambda (buffer)
          (when (buffers:live? buffer)
            (stop! buffer)
            (eq-hashtable-delete! failed buffer)))
        again)
      (vector-for-each reconcile-buffer! again))
    (if check-all?
        (begin
          (set! check-all? #f)
          (for-each reconcile-buffer! (buffers:all))
          (vector-for-each
            (lambda (s)
              (state-language-set! s (buffer-language (state-buffer s)))
              (retry-embedded! s))
            (hashtable-values running)))
        (vector-for-each reconcile-buffer! (hashtable-keys failed)))
    (vector-for-each reconcile-embedded! (hashtable-values running)))

  (define (forget-buffer! buffer)
    (stop! buffer)
    (eq-hashtable-delete! failed buffer)
    (eq-hashtable-delete! restarts buffer)
    (eq-hashtable-delete! previewed buffer))

  (define (removed-length edit)
    (let ([removed-doc (buffers:piece-document (buffers:edit-removed edit))])
      (document:offset removed-doc (document:length removed-doc) (document:unit characters))))

  ;; Only the host knows a range's parts after an edit touching what is
  ;; not the language's text, or a range's edge, so the document is read
  ;; again from the host's next answer.
  (define (edit-documents! s edit)
    (let* ([doc (buffers:document (state-buffer s))] [start (buffers:edit-start edit)]
           [removed (buffers:piece-length (buffers:edit-removed edit))]
           [inserted (buffers:piece-length (buffers:edit-inserted edit))]
           [delta (fx- inserted removed)] [end (fx+ start removed)])
      (define (moved p) (cond [(fx<= p start) p] [(fx>= p end) (fx+ p delta)] [else start]))
      (define (move-all! d)
        (document-record-pieces-set! d (map (lambda (p) (cons (moved (car p)) (moved (cdr p)))) (document-record-pieces d))))
      (vector-for-each
        (lambda (d)
          (let* ([pieces (document-record-pieces d)] [first (caar pieces)] [last (cdar (last-pair pieces))])
            (cond
              [(document-record-stale? d) (move-all! d)]
              [(find (lambda (p) (and (fx<= (car p) start) (fx<= end (cdr p)))) pieces)
               => (lambda (piece)
                    (let* ([before (let loop ([ps pieces] [n 0])
                                     (if (eq? (car ps) piece) n (loop (cdr ps) (fx+ n (fx- (cdar ps) (caar ps))))))]
                           [moved (map (lambda (p)
                                         (cond
                                           [(eq? p piece) (cons (car p) (fx+ (cdr p) delta))]
                                           [(fx> (car p) (car piece)) (cons (fx+ (car p) delta) (fx+ (cdr p) delta))]
                                           [else p]))
                                       pieces)]
                           [at (fx+ before (fx- start (car piece)))]
                           [text (document:replace (document-record-text d) at (fx+ at removed)
                                   (document:slice doc start (fx+ start inserted)))]
                           [g (document-record-guest d)]
                           [start-offset (document:offset text at (document:unit characters))]
                           [inserted-offset (fx- (document:offset text (fx+ at inserted) (document:unit characters)) start-offset)]
                           [version (fx+ (document-record-version d) 1)])
                      (document-record-pieces-set! d moved)
                      (document-record-text-set! d text)
                      (document-record-version-set! d version)
                      (document-record-edits-set! d (cons (make-guest-edit version at removed inserted) (document-record-edits d)))
                      (jobs:send! (guest-job g)
                        (cons* 'edit (document-record-id d) version start-offset (removed-length edit) inserted-offset text))))]
              [(fx<= end first) (move-all! d)]
              [(fx> start last) (void)]
              [else (document-record-stale?-set! d #t) (move-all! d)])))
        (hashtable-values (state-documents s)))))

  ;; The removed text's length in characters needs the removed piece,
  ;; which only the main thread holds.
  (define (send-edit! buffer edit)
    (let ([s (eq-hashtable-ref running buffer #f)])
      (when s
        (let* ([doc (buffers:document buffer)] [unit (document:unit characters)]
               [start (buffers:edit-start edit)]
               [start-offset (document:offset doc start unit)]
               [inserted (fx- (document:offset doc (fx+ start (buffers:piece-length (buffers:edit-inserted edit))) unit)
                              start-offset)])
          (jobs:send! (state-job s)
                      (cons* 'edit (buffers:version buffer) start-offset (removed-length edit) inserted doc))
          (unless (fx= (hashtable-size (state-documents s)) 0)
            (edit-documents! s edit))))))

  (define (update-buffer! buffer)
    (let ([s (eq-hashtable-ref running buffer #f)])
      (cond
        [s (send-input! s)
           (when (current? s) (retry-embedded! s))]
        [(eq-hashtable-contains? failed buffer)
         (eq-hashtable-delete! failed buffer)
         (eq-hashtable-set! restarts buffer #t)])))

  (define (reread-input! buffer)
    (let ([s (eq-hashtable-ref running buffer #f)])
      (when s (send-input! s))))

  (define (update-all!)
    (vector-for-each
      (lambda (s)
        (send-input! s)
        (when (current? s) (retry-embedded! s)))
      (hashtable-values running)))

  (define (buffer-data-version buffer)
    (let ([s (eq-hashtable-ref running buffer #f)])
      (and s (state-data-version s))))

  (define (buffer-running? buffer)
    (and (eq-hashtable-ref running buffer #f) #t))

  (record-writer (record-type-descriptor highlighter-record)
    (lambda (h p wr) (display "#<highlighter>" p))))

(import %internals)

(define (%index-of type layers)
  (let loop ([types layers] [i 0])
    (cond
      [(null? types) #f]
      [(eq? (car types) type) i]
      [else (loop (cdr types) (fx+ i 1))])))

(define (make-highlighter worker layers input)
  (unless (jobs:worker? worker)
    (assertion-violation 'syntax-highlighting:make-highlighter "not a worker" worker))
  (unless (and (pair? layers) (list? layers) (for-all symbol? layers))
    (assertion-violation 'syntax-highlighting:make-highlighter "not a list of layer types" layers))
  (unless (procedure? input)
    (assertion-violation 'syntax-highlighting:make-highlighter "not a procedure" input))
  (make-highlighter-record worker layers input (%index-of faces layers) (%index-of embedded layers)))

(define (highlighter? v) (highlighter-record? v))

(define update!
  (case-lambda
    [()
     (check-main-thread 'syntax-highlighting:update!)
     (update-all!)]
    [(buffer)
     (check-main-thread 'syntax-highlighting:update!)
     (unless (buffers:buffer? buffer)
       (assertion-violation 'syntax-highlighting:update! "not a buffer" buffer))
     (update-buffer! buffer)]))

(define (input-changed! buffer)
  (check-main-thread 'syntax-highlighting:input-changed!)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'syntax-highlighting:input-changed! "not a buffer" buffer))
  (reread-input! buffer))

(define (data-version buffer)
  (check-main-thread 'syntax-highlighting:data-version)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'syntax-highlighting:data-version "not a buffer" buffer))
  (buffer-data-version buffer))

(define (running? buffer)
  (check-main-thread 'syntax-highlighting:running?)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'syntax-highlighting:running? "not a buffer" buffer))
  (buffer-running? buffer))

(define (%note-faces-changed!) (note-faces-changed!))

(define (%mode-set buffer) (note-mode-set! buffer))

(define (%mode-set-delaying-hooks buffer) (note-mode-set-delaying-hooks! buffer))

(define (%send-edit buffer edit) (send-edit! buffer edit))

(define (%note-module-loaded loaded name)
  (loaded name)
  (note-module-loaded!))

(define (%reconcile ended)
  (call-as-owner %self (lambda () (stop-stale!)))
  (ended)
  (call-as-owner %self (lambda () (start-pending!))))

(hooks:add! modes:major-mode-changed %mode-set)
(hooks:add! modes:delayed-mode-changed %mode-set-delaying-hooks)
(hooks:add! buffers:killed forget-buffer!)
(hooks:add! buffers:after-edit %send-edit)
(advice-add! module-loaded %note-module-loaded)
(advice-add! batch-ended %reconcile)
