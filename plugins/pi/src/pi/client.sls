#!tuna
(plugin (pi client))
(import (paths) (processes) (jobs) (json) (files) (hooks) (options) (timers) (saved)
        (only (datetime) rfc3339->instant instant->time-utc))

(define %self (current-owner))

(options:define-option command '("pi")
  processes:command-line?
  "The program and its first arguments that start Pi; pi adds --mode rpc and --session-id.")

(hooks:define-hook chat-changed "Called with a chat whenever Pi's output changes it, and when a chat starts or ends.")

(hooks:define-hook queue-returned "Called with a chat whose Pi has ended and what it had queued, as chat-queue gives it.")

(hooks:define-hook activity-changed "Called with a chat, its old activity and its new one.")

(hooks:define-hook editor-text-requested "Called with a chat and a text when an extension sets the editor's text.")

(define-enumeration activity (starting idle thinking replying running compacting retrying exited) %activities)

(define-enumeration method (select confirm input editor) %methods)

(define-enumeration access (full read-only) %accesses)

(define-enumeration stop (pending stop length tool-use error aborted deferred) %stops)

(define-enumeration tool-state (called running done failed) %tool-states)

(define-enumeration subagent-state (running completed failed stopped unknown) %subagent-states)

;; A subagent that a subagent tool call runs: CALL the call's id, ID the
;; run's, INDEX its place among the run's subagents.
(define-record-type (%subagent-run %make-subagent-run subagent-run?)
  (sealed #t)
  (fields (immutable call subagent-run-call) (immutable id subagent-run-id) (immutable index subagent-run-index)
          (immutable agent subagent-run-agent) (immutable task subagent-run-task) (immutable state subagent-run-state)
          (immutable tool subagent-run-tool) (immutable tools subagent-run-tools) (immutable output subagent-run-output)
          (immutable error subagent-run-error) (immutable session-file subagent-run-session-file)
          (immutable started subagent-run-started) (immutable ended subagent-run-ended)))

(define-condition-type &refused &error %make-refused refused?)

(define (%chats-with change)
  (lambda (entries)
    (map (lambda (e) (let ([e (vector-copy e)]) (vector-set! e 1 (change (vector-ref e 1))) e)) entries)))

(saved:define-saved %chats '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e)
                         ;; Only a read-only chat has an eleventh field, and an entry with any other
                         ;; value there is not restored, rather than restored with full access.
                         (or (fx= (vector-length e) 10)
                             (and (fx= (vector-length e) 11) (eq? (vector-ref e 10) (access read-only))))
                         (string? (vector-ref e 0)) (string? (vector-ref e 1))
                         (or (not (vector-ref e 2)) (string? (vector-ref e 2)))
                         (and (integer? (vector-ref e 3)) (exact? (vector-ref e 3)) (>= (vector-ref e 3) 0))
                         (list? (vector-ref e 4)) (for-all (lambda (d) (and (vector? d) (fx= (vector-length d) 8))) (vector-ref e 4))
                         (list? (vector-ref e 5)) (for-all string? (vector-ref e 5))
                         (list? (vector-ref e 6)) (for-all (lambda (s) (and (pair? s) (string? (car s)) (string? (cdr s)))) (vector-ref e 6))
                         (list? (vector-ref e 7)) (for-all (lambda (w) (and (vector? w) (fx= (vector-length w) 3))) (vector-ref e 7))
                         (or (not (vector-ref e 8)) (and (pair? (vector-ref e 8)) (string? (car (vector-ref e 8))) (boolean? (cdr (vector-ref e 8)))))
                         (list? (vector-ref e 9))
                         (for-all (lambda (s) (and (vector? s) (fx= (vector-length s) 4) (memq (vector-ref s 0) '(steer follow-up)) (string? (vector-ref s 1)))) (vector-ref e 9))))
                  v)))
  (%chats-with files:portable-path) (%chats-with files:expanded-path))

(define (%saved-session-id e) (vector-ref e 0))
(define (%saved-directory e) (vector-ref e 1))
(define (%saved-held-id e) (vector-ref e 2))
(define (%saved-resume-offset e) (vector-ref e 3))
(define (%saved-dialogs e) (vector-ref e 4))
(define (%saved-answered e) (vector-ref e 5))
(define (%saved-statuses e) (vector-ref e 6))
(define (%saved-widgets e) (vector-ref e 7))
;; The command that ran and whether the model is told of it, or #f.
(define (%saved-shell e) (vector-ref e 8))
(define (%saved-said e) (vector-ref e 9))
(define (%saved-access e) (if (fx= (vector-length e) 10) (access full) (vector-ref e 10)))

(define (%with-access access-of-chat entry)
  (if (eq? access-of-chat (access read-only))
      (list->vector (append (vector->list entry) (list access-of-chat)))
      entry))

;; A session outlives the chat that made it, so a chat that reopens one of
;; these gets no more access than it had.
(saved:define-saved %read-only-sessions '()
  (lambda (v) (and (list? v) (for-all string? v))))

;; A Pi may end while no Tuna runs, as at a reboot, so the next Tuna has to
;; know which chats had a turn: each its session's id, when the turn began,
;; and when it was found cut off or #f.
(saved:define-saved %turns '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (t)
                    (and (vector? t) (fx= (vector-length t) 3) (string? (vector-ref t 0)) (integer? (vector-ref t 1)) (exact? (vector-ref t 1))
                         (or (not (vector-ref t 2)) (and (integer? (vector-ref t 2)) (exact? (vector-ref t 2))))))
                  v))))

(define (%turn-session-id t) (vector-ref t 0))
(define (%turn-began t) (vector-ref t 1))
(define (%turn-cut-off t) (vector-ref t 2))

(define-record-type (%item %make-item %item?)
  (fields (immutable key item-key) (immutable entry-id item-entry-id)))

(define-record-type (%user-message %make-user-message user-message?)
  (parent %item) (sealed #t)
  (fields (immutable text user-message-text) (immutable images user-message-images)))

(define-record-type (%reply %make-reply reply?)
  (parent %item) (sealed #t)
  (fields (immutable parts reply-parts) (immutable stop reply-stop) (immutable error reply-error)
          (immutable model reply-model)))

(define-record-type (%shell-command %make-shell-command shell-command?)
  (parent %item) (sealed #t)
  (fields (immutable line shell-command-line) (immutable output shell-command-output)
          (immutable exit shell-command-exit) (immutable state shell-command-state) (immutable told? shell-command-told?)))

(define-enumeration shell-state (running stopping done stopped) %shell-states)

(define-record-type (%summary %make-summary summary?)
  (parent %item) (sealed #t)
  (fields (immutable kind summary-kind) (immutable text summary-text)
          (immutable tokens-before summary-tokens-before)))

(define-record-type (%extension-message %make-extension-message extension-message?)
  (parent %item) (sealed #t)
  (fields (immutable type extension-message-type) (immutable text extension-message-text)
          (immutable images extension-message-images)))

(define-record-type (%notice %make-notice notice?)
  (parent %item) (sealed #t)
  (fields (immutable level notice-level) (immutable text notice-text)))

(define-record-type (%text %make-text text?)
  (sealed #t)
  (fields (immutable string text-string)))

(define-record-type (%thinking %make-thinking thinking?)
  (sealed #t)
  (fields (immutable string thinking-string)))

(define-record-type (%tool-call %make-tool-call tool-call?)
  (sealed #t)
  (fields (immutable id tool-call-id) (immutable name tool-call-name) (immutable arguments tool-call-arguments)
          (immutable state tool-call-state) (immutable output tool-call-output)
          (immutable images tool-call-images) (immutable duration tool-call-duration)))

(define-record-type (%widget %make-widget widget?)
  (sealed #t)
  (fields (immutable key widget-key) (immutable placement widget-placement) (immutable lines widget-lines)
          (immutable data %widget-data)))

(define-record-type (%model %make-model model?)
  (sealed #t)
  (fields (immutable provider model-provider) (immutable id model-id) (immutable name model-name)
          (immutable context-window model-context-window) (immutable reasoning? model-reasoning?)
          (immutable takes-images? model-takes-images?)))

(define-record-type (%usage %make-usage usage?)
  (sealed #t)
  (fields (immutable tokens usage-tokens) (immutable cost usage-cost)
          (immutable context-share usage-context-share) (immutable context-window usage-context-window)))

(define-record-type (%slash-command %make-slash-command slash-command?)
  (sealed #t)
  (fields (immutable name slash-command-name) (immutable description slash-command-description)
          (immutable source slash-command-source)))

(define-enumeration entry-kind (message reply tool shell-command compaction branch-summary extension-message other) %entry-kinds)

(define-record-type (%entry %make-entry entry?)
  (sealed #t)
  (fields (immutable id entry-id) (immutable parent entry-parent) (immutable kind entry-kind-of) (immutable text entry-text)
          (immutable call entry-call) (immutable stop entry-stop) (immutable time entry-time)
          (immutable label entry-label) (immutable label-time entry-label-time)))

(define-record-type (%session %make-session session?)
  (sealed #t)
  (fields (immutable id session-id) (immutable file session-file) (immutable name session-name)
          (immutable first-message session-first-message) (immutable message-count session-message-count)
          (immutable modified session-modified)))

(define-record-type (%dialog %make-dialog dialog?)
  (sealed #t)
  (fields (immutable id dialog-id) (immutable method dialog-method) (immutable title dialog-title)
          (immutable message dialog-message) (immutable options dialog-options) (immutable text dialog-text)
          (immutable arrived %dialog-arrived) (immutable timeout %dialog-timeout)))

;; Pi's output is split into lines and parsed off the main thread, since
;; one answer holds a whole session, which reaches a hundred megabytes.
;; Each record goes with the offset after its line. Output that starts
;; after the offset asked for, which a held Pi's holder no longer kept,
;; starts within a line.
(jobs:define-worker (%parser from emit receive)
  (import (json-rpc framing) (json))
  (let loop ([reader #f] [base #f])
    (let ([chunk (receive)])
      (if (eq? chunk 'end)
          (emit 'end)
          (let* ([start (- (cdr chunk) (bytevector-length (car chunk)))]
                 [reader (or reader (if (> start from) (make-mid-stream-line-reader) (make-line-reader)))]
                 [base (or base start)])
            (for-each
              (lambda (line)
                (emit (cons (+ base (cdr line))
                            (and (bytevector? (car line))
                                 (guard (c [(json-error? c) #f]) (bytevector->json (car line)))))))
              (line-reader-read! reader (car chunk)))
            (loop reader base))))))

;; Only the lines that name a session or hold a message are parsed, so a
;; long session is read without building its entries.
(jobs:define-worker (%session-lister folder emit)
  (import (json))
  (define (prefix? s p)
    (and (fx>= (string-length s) (string-length p)) (string=? (substring s 0 (string-length p)) p)))
  (define (contains? s p)
    (let ([n (string-length s)] [m (string-length p)])
      (let loop ([i 0])
        (and (fx<= (fx+ i m) n) (or (string=? (substring s i (fx+ i m)) p) (loop (fx+ i 1)))))))
  (define (ref obj key) (let ([a (and (list? obj) (assoc key obj))]) (and a (not (eq? (cdr a) 'null)) (cdr a))))
  (define (one-line s)
    (list->string (map (lambda (c) (if (memv c '(#\newline #\return #\tab)) #\space c)) (string->list s))))
  (define (message-text m)
    (let ([c (ref m "content")])
      (cond
        [(string? c) c]
        [(vector? c)
         (apply string-append
           (map (lambda (b) (if (equal? (ref b "type") "text") (or (ref b "text") "") "")) (vector->list c)))]
        [else ""])))
  (define (read-session path)
    (call-with-port (open-file-input-port path (file-options) (buffer-mode block) (native-transcoder))
      (lambda (port)
        (let loop ([id #f] [name #f] [first #f] [count 0])
          (let ([line (get-line port)])
            (if (eof-object? line)
                (and id (vector id path name (or first "") count
                                (let ([t (file-modification-time path)]) (cons (time-second t) (time-nanosecond t)))))
                (cond
                  [(prefix? line "{\"type\":\"session\",")
                   (loop (ref (guard (c [(json-error? c) '()]) (string->json line)) "id") name first count)]
                  [(prefix? line "{\"type\":\"session_info\"")
                   (loop id (ref (guard (c [(json-error? c) '()]) (string->json line)) "name") first count)]
                  [(and (prefix? line "{\"type\":\"message\"")
                        (or (contains? line "\"role\":\"user\"") (contains? line "\"role\":\"assistant\"")))
                   (let ([first (or first
                                    (and (contains? line "\"role\":\"user\"")
                                         (let ([m (ref (guard (c [(json-error? c) '()]) (string->json line)) "message")])
                                           (and (equal? (ref m "role") "user") (one-line (message-text m))))))])
                     (loop id name first (fx+ count 1)))]
                  [else (loop id name first count)])))))))
  (emit
    (if (file-directory? folder)
        (fold-left
          (lambda (acc file)
            (let ([path (string-append folder "/" file)])
              (if (and (fx> (string-length file) 6)
                       (string=? (substring file (fx- (string-length file) 6) (string-length file)) ".jsonl"))
                  (let ([s (guard (c [(i/o-error? c) #f]) (read-session path))])
                    (if s (cons s acc) acc))
                  acc)))
          '()
          (directory-list folder))
        '())))

;; A run's session is read off the main thread, as it may be long; only
;; whole lines are taken, as the run may be writing the last.
(jobs:define-worker (%entry-reader from emit)
  (import (json))
  (define offset (cdr from))
  (call-with-port (open-file-input-port (car from))
    (lambda (port)
      (set-port-position! port offset)
      (let* ([bytes (get-bytevector-all port)] [n (if (eof-object? bytes) 0 (bytevector-length bytes))])
        (let loop ([i 0] [start 0] [entries '()])
          (cond
            [(fx= i n) (emit (cons (+ offset start) (reverse entries)))]
            [(fx= (bytevector-u8-ref bytes i) (char->integer #\newline))
             (let* ([line (let ([line (make-bytevector (fx- i start))]) (bytevector-copy! bytes start line 0 (fx- i start)) line)]
                    [entry (guard (c [(json-error? c) #f]) (bytevector->json line))])
               (loop (fx+ i 1) (fx+ i 1)
                     (if (and (pair? entry) (assoc "id" entry) (string? (cdr (assoc "id" entry)))
                              (assoc "type" entry) (not (equal? (cdr (assoc "type" entry)) "session")))
                         (cons entry entries)
                         entries)))]
            [else (loop (fx+ i 1) start entries)]))))))

(module %internals
  (make-chat chat-record? %chat-directory %chat-access %chat-link %chat-link-set! %chat-activity %chat-activity-set!
   %chat-session-id %chat-session-id-set! %chat-session-file %chat-session-file-set! %chat-session-name %chat-session-name-set!
   %chat-model %chat-model-set! %chat-thinking-level %chat-thinking-level-set! %chat-auto-compaction? %chat-auto-compaction?-set!
   %chat-usage %chat-usage-set! %chat-commands %chat-commands-set! %chat-dialogs %chat-dialogs-set! %chat-statuses %chat-statuses-set!
   %chat-widgets %chat-widgets-set! %chat-steering %chat-steering-set! %chat-follow-ups %chat-follow-ups-set!
   %chat-transcript-cache %chat-transcript-cache-set!
   make-link link-launched? link-process link-process-set! link-job link-job-set! link-pending
   link-ended? link-ended?-set! link-status link-status-set! link-parsed-end? link-parsed-end?-set!
   link-end-sent? link-end-sent?-set! link-held link-held-set! link-record-end link-record-end-set!
   link-open link-open-set! link-waiters link-waiters-set! %chat-answered %chat-answered-set!
   %chat-kept %chat-kept-set! %chat-opening %chat-opening-set!
   %chat-entries %chat-entries-set! %chat-entry-ids %chat-entry-ids-set! %chat-tree-failure %chat-tree-failure-set! %chat-times-forgotten %chat-times-forgotten-set! %chat-said %chat-said-set! %chat-clearing? %chat-clearing?-set! %chat-leaf %chat-leaf-set! %chat-cursor %chat-cursor-set! %chat-items %chat-items-set!
   %chat-results %chat-results-set! %chat-live %chat-live-set! %chat-tools %chat-notices %chat-notices-set!
   %chat-running? %chat-running?-set!
   %chat-refreshing %chat-refreshing-set! %chat-timers %chat-timers-set!
   make-live live-role live-key live-key-set! live-parts live-parts-set! live-message live-message-set!
   live-ended? live-ended?-set!
   make-live-part live-part-type live-part-pieces live-part-id live-part-name live-part-arguments
   make-tool %tool-name %tool-arguments %tool-arguments-set! %tool-state %tool-state-set! %tool-output %tool-output-set!
   %tool-images %tool-images-set! %tool-duration %tool-duration-set! %tool-runs %tool-runs-set!
   ref text-of now-ms ms->time make-session-id next-request-id)

  (define-record-type (chat-record make-chat chat-record?)
    (sealed #t)
    (fields (immutable directory %chat-directory)
            (immutable access %chat-access)
            (mutable link %chat-link %chat-link-set!)
            (mutable activity %chat-activity %chat-activity-set!)
            (mutable session-id %chat-session-id %chat-session-id-set!)
            (mutable session-file %chat-session-file %chat-session-file-set!)
            (mutable session-name %chat-session-name %chat-session-name-set!)
            (mutable model %chat-model %chat-model-set!)
            (mutable thinking-level %chat-thinking-level %chat-thinking-level-set!)
            (mutable auto-compaction? %chat-auto-compaction? %chat-auto-compaction?-set!)
            (mutable usage %chat-usage %chat-usage-set!)
            (mutable commands %chat-commands %chat-commands-set!)
            (mutable dialogs %chat-dialogs %chat-dialogs-set!)
            (mutable statuses %chat-statuses %chat-statuses-set!)
            (mutable widgets %chat-widgets %chat-widgets-set!)
            (mutable steering %chat-steering %chat-steering-set!)
            (mutable follow-ups %chat-follow-ups %chat-follow-ups-set!)
            (mutable transcript-cache %chat-transcript-cache %chat-transcript-cache-set!)
            (mutable entries %chat-entries %chat-entries-set!)
            (mutable entry-ids %chat-entry-ids %chat-entry-ids-set!)
            (mutable leaf %chat-leaf %chat-leaf-set!)
            (mutable cursor %chat-cursor %chat-cursor-set!)
            (mutable items %chat-items %chat-items-set!)
            (mutable results %chat-results %chat-results-set!)
            (mutable live %chat-live %chat-live-set!)
            (immutable tools %chat-tools)
            (mutable notices %chat-notices %chat-notices-set!)
            (mutable running? %chat-running? %chat-running?-set!)
            (mutable refreshing %chat-refreshing %chat-refreshing-set!)
            (mutable timers %chat-timers %chat-timers-set!)
            (mutable answered %chat-answered %chat-answered-set!)
            (mutable kept %chat-kept %chat-kept-set!)
            (mutable opening %chat-opening %chat-opening-set!)
            (mutable tree-failure %chat-tree-failure %chat-tree-failure-set!)
            (mutable times-forgotten %chat-times-forgotten %chat-times-forgotten-set!)
            (mutable said %chat-said %chat-said-set!)
            (mutable clearing? %chat-clearing? %chat-clearing?-set!))
    (protocol
      (lambda (new)
        (lambda (directory session-id access-of-chat)
          (new directory access-of-chat #f (activity starting) session-id #f #f #f #f #f #f '() '() '() '() '() '() #f
               (make-hashtable string-hash string=?) '() #f #f '#() (make-hashtable string-hash string=?) '()
               (make-hashtable string-hash string=?) '() #f '() '() '() #f #f #f 0 '() #f)))))

  ;; Apart from the chat, since a restart follows a second process until
  ;; its Pi answers.
  (define-record-type (link make-link link?)
    (sealed #t)
    (fields (immutable launched? link-launched?)
            (mutable process link-process link-process-set!)
            (mutable job link-job link-job-set!)
            (immutable pending link-pending)
            (mutable ended? link-ended? link-ended?-set!)
            (mutable status link-status link-status-set!)
            (mutable parsed-end? link-parsed-end? link-parsed-end?-set!)
            (mutable end-sent? link-end-sent? link-end-sent?-set!)
            (mutable held link-held link-held-set!)
            (mutable record-end link-record-end link-record-end-set!)
            (mutable open link-open link-open-set!)
            (mutable waiters link-waiters link-waiters-set!))
    (protocol
      (lambda (new)
        (lambda (launched? from)
          (new launched? #f #f (make-hashtable string-hash string=?) #f #f #f #f '() from '() '())))))

  ;; Pi announces no entry id, so a message is live until the entries
  ;; read after it hold it.
  (define-record-type (live make-live live?)
    (sealed #t)
    (fields (immutable role live-role)
            (mutable key live-key live-key-set!)
            (mutable parts live-parts live-parts-set!)
            (mutable message live-message live-message-set!)
            (mutable ended? live-ended? live-ended?-set!)))

  ;; A part's pieces are kept newest first and joined when the transcript
  ;; is read, since joining them at each piece would copy the reply each
  ;; time.
  (define-record-type (live-part make-live-part live-part?)
    (sealed #t)
    (fields (immutable type live-part-type) (immutable pieces live-part-pieces)
            (immutable id live-part-id) (immutable name live-part-name) (immutable arguments live-part-arguments)))

  (define-record-type (tool make-tool tool?)
    (sealed #t)
    (fields (immutable name %tool-name)
            (mutable arguments %tool-arguments %tool-arguments-set!)
            (mutable state %tool-state %tool-state-set!)
            (mutable output %tool-output %tool-output-set!)
            (mutable images %tool-images %tool-images-set!)
            (mutable duration %tool-duration %tool-duration-set!)
            (mutable runs %tool-runs %tool-runs-set!)))

  (define (ref obj key)
    (let ([a (and (pair? obj) (assoc key obj))])
      (and a (not (eq? (cdr a) 'null)) (cdr a))))

  (define (text-of content)
    (cond
      [(string? content) content]
      [(vector? content)
       (let loop ([blocks (vector->list content)] [acc '()])
         (cond
           [(null? blocks) (apply string-append (reverse acc))]
           [(equal? (ref (car blocks) "type") "text")
            (loop (cdr blocks) (cons (or (ref (car blocks) "text") "") (if (null? acc) acc (cons "\n" acc))))]
           [else (loop (cdr blocks) acc)]))]
      [else ""]))

  (define (now-ms)
    (let ([t (current-time 'time-utc)])
      (+ (* (time-second t) 1000) (quotient (time-nanosecond t) 1000000))))

  (define (ms->time ms)
    (make-time 'time-utc (* (remainder ms 1000) 1000000) (quotient ms 1000)))

  (define (random-bytes n)
    (call-with-port (open-file-input-port "/dev/urandom")
      (lambda (p) (get-bytevector-n p n))))

  (define (hex bytes from to)
    (let loop ([i from] [acc '()])
      (if (fx= i to)
          (apply string-append (reverse acc))
          (let ([s (string-downcase (number->string (bytevector-u8-ref bytes i) 16))])
            (loop (fx+ i 1) (cons (if (fx= (string-length s) 1) (string-append "0" s) s) acc))))))

  (define (make-session-id)
    (let ([b (random-bytes 16)])
      (bytevector-u8-set! b 6 (fxior #x40 (fxand (bytevector-u8-ref b 6) #x0f)))
      (bytevector-u8-set! b 8 (fxior #x80 (fxand (bytevector-u8-ref b 8) #x3f)))
      (string-append (hex b 0 4) "-" (hex b 4 6) "-" (hex b 6 8) "-" (hex b 8 10) "-" (hex b 10 16))))

  (define request-count 0)

  ;; A held Pi's replayed answers carry the ids an earlier Tuna sent, so
  ;; each run of Tuna names its own.
  (define loaded-at (now-ms))

  (define (next-request-id)
    (set! request-count (+ request-count 1))
    (format "~a-~a" loaded-at request-count)))

(import %internals)

(define %live-chats '())

;; The chats a start opened again whose session has not been read, but
;; may still be.
(define %restoring (make-weak-eq-hashtable))

(define (%restored! chat)
  (when (hashtable-contains? %restoring chat)
    (hashtable-delete! %restoring chat)
    (%changed! chat)))

(define %tree-command "tuna-tree")

(define %tree-extension (string-append (path-parent (path-parent (path-parent (module-file '(pi client))))) "/extension/tuna-tree.js"))

(define (%tree-command? c) (equal? (ref c "name") %tree-command))

(define %minimum-version '(1 5 0))

(define %version-refusal #f)

(define (%check-chat who v)
  (unless (chat-record? v)
    (assertion-violation who "not a chat" v)))

(define (%check-directory who v)
  (unless (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/))
    (assertion-violation who "not an absolute path" v)))

(define (%check-here who directory)
  (unless (string=? (paths:computer directory) "/")
    (error who (string-append "Pi, not yet on another computer: " directory))))

(define (%check-dialog who v)
  (unless (dialog? v)
    (assertion-violation who "not a question" v)))

(define (%refuse who message . irritants)
  (raise (condition (%make-refused) (make-who-condition who) (make-message-condition message)
                    (make-irritants-condition irritants))))

(define (%version-numbers text)
  (let loop ([cs (string->list text)] [digits '()] [numbers '()])
    (cond
      [(and (pair? cs) (char-numeric? (car cs))) (loop (cdr cs) (cons (car cs) digits) numbers)]
      [(and (pair? cs) (char=? (car cs) #\.) (pair? digits))
       (loop (cdr cs) '() (cons (string->number (list->string (reverse digits))) numbers))]
      [(pair? digits) (reverse (cons (string->number (list->string (reverse digits))) numbers))]
      [(and (pair? cs) (null? numbers)) (loop (cdr cs) '() '())]
      [else (reverse numbers)])))

(define (%older? version minimum)
  (cond
    [(null? minimum) #f]
    [(null? version) #t]
    [(< (car version) (car minimum)) #t]
    [(> (car version) (car minimum)) #f]
    [else (%older? (cdr version) (cdr minimum))]))

(define (%check-version!)
  (let ([cmd (command)])
    (guard (c [(not (cancelled? c))
               (set! %version-refusal #f)
               (report-warning #f "Pi's version could not be read: ~a"
                 (if (message-condition? c) (condition-message c) "it did not run"))])
      (let-values ([(status out err) (processes:run (car cmd) (append (cdr cmd) '("--version")) #f
                                                  (processes:options [separate-stderr #t]))])
        (let ([version (%version-numbers (utf8->string out))])
          (cond
            [(and (pair? version) (%older? version %minimum-version))
             (set! %version-refusal
               (string-append "Pi " (%trim (utf8->string out)) " is older than 1.5.0, the version pi supports"))
             (report-warning #f "~a" %version-refusal)]
            [else (set! %version-refusal #f)]))))))

(define (%trim s)
  (let loop ([n (string-length s)])
    (if (and (fx> n 0) (char-whitespace? (string-ref s (fx- n 1)))) (loop (fx- n 1)) (substring s 0 n))))

;; A held Pi is reattached from its oldest record still open, so the
;; reply it is giving, a tool it runs or its queue is rebuilt; what came
;; before is read again from its session.
(define (%resume-offset link)
  (fold-left (lambda (low open) (min low (cdr open))) (link-record-end link) (link-open link)))

(define (%dialog->saved d)
  (vector (dialog-id d) (dialog-method d) (dialog-title d) (dialog-message d) (dialog-options d) (dialog-text d)
          (%dialog-arrived d) (%dialog-timeout d)))

(define (%saved->dialog v) (apply %make-dialog (vector->list v)))

(define (%widget->saved w)
  (vector (widget-key w) (widget-placement w) (append (widget-lines w) (map %datum-line (%widget-data w)))))

(define (%saved->widget v) (apply %widget-of (vector->list v)))

;; A chat that has not reopened knows less than its saved entry, whose
;; held id is all that leads the next Tuna to its Pi.
(define (%chat->saved chat) (or (%chat-kept chat) (%chat->saved-now chat)))

(define (%chat->saved-now chat)
  (let* ([link (%chat-link chat)]
         [held (and link (not (link-ended? link)) (processes:held? (link-process link)) link)])
    (%with-access (%chat-access chat)
      (vector (%chat-session-id chat) (%chat-directory chat)
              (and held (processes:id (link-process held))) (if held (%resume-offset held) 0)
              (map %dialog->saved (%chat-dialogs chat)) (%chat-answered chat)
              (%chat-statuses chat) (map %widget->saved (%chat-widgets chat))
              (let ([l (%running-shell chat)]) (and l (cons (ref (live-message l) "command") (not (ref (live-message l) "excludeFromContext")))))
              (%chat-said chat)))))

(define (%save!)
  (saved:set! %chats (map %chat->saved %live-chats)))

(define (read-only-session? id)
  (unless (string? id) (assertion-violation 'pi/client:read-only-session? "not a session id" id))
  (and (member id (%read-only-sessions)) #t))

(define (%note-access! chat)
  (let ([id (%chat-session-id chat)])
    (when (and (eq? (%chat-access chat) (access read-only)) (not (member id (%read-only-sessions))))
      (saved:set! %read-only-sessions (cons id (%read-only-sessions))))))

(define (%changed! chat)
  (%chat-transcript-cache-set! chat #f)
  (chat-changed chat))

(define (%turn-of chat)
  (find (lambda (t) (string=? (%turn-session-id t) (%chat-session-id chat))) (%turns)))

(define (%set-turns! chat own)
  (let ([others (remp (lambda (c) (eq? c chat)) %live-chats)])
    (saved:set! %turns
      (append (filter (lambda (t) (exists (lambda (c) (string=? (%turn-session-id t) (%chat-session-id c))) others)) (%turns)) own))))

(define (%forget-turn! chat) (when (%turn-of chat) (%set-turns! chat '())))

(define (%cut-off-turn! chat)
  (let ([t (%turn-of chat)])
    (when (and t (not (%turn-cut-off t)))
      (%set-turns! chat (list (vector (%turn-session-id t) (%turn-began t) (now-ms)))))))

;; Chats whose Pi was gone when Tuna started, until their session tells
;; whether the turn it had was over.
(define %turns-in-doubt (make-weak-eq-hashtable))

(define (%doubt-turn! chat)
  (let ([t (%turn-of chat)])
    (when (and t (not (%turn-cut-off t)))
      (hashtable-set! %turns-in-doubt chat #t))))

(define (%settle-doubt! chat)
  (when (hashtable-contains? %turns-in-doubt chat)
    (hashtable-delete! %turns-in-doubt chat)
    (if (%ended-since? chat (%turn-began (%turn-of chat)))
        (%forget-turn! chat)
        (%cut-off-turn! chat))))

(define (%ended-since? chat began)
  (let ([items (%chat-items chat)])
    (let loop ([i (fx- (vector-length items) 1)])
      (and (fx>= i 0)
           (let ([item (vector-ref items i)])
             (cond
               [(reply? item)
                (let ([time (item-time chat item)])
                  (and time (time>=? time (ms->time began))
                       (memq (reply-stop item) (list (stop stop) (stop length) (stop error) (stop aborted)))
                       #t))]
               [(user-message? item) #f]
               [else (loop (fx- i 1))]))))))

(define (%note-turn! chat new)
  (let ([t (%turn-of chat)])
    (cond
      [(%working-activity? new)
       (hashtable-delete! %turns-in-doubt chat)
       (unless (and t (not (%turn-cut-off t)))
         (%set-turns! chat (list (vector (%chat-session-id chat) (now-ms) #f))))]
      [(and (eq? new (activity idle)) t (not (%turn-cut-off t)) (not (hashtable-contains? %turns-in-doubt chat)))
       (%forget-turn! chat)])))

(define (%query-on-exit! chat)
  (let ([link (%chat-link chat)])
    (when (and link (link-process link)) (processes:set-query-on-exit! (link-process link) (%working? chat)))))

(define (%working? chat) (or (%working-activity? (%chat-activity chat)) (and (%running-shell chat) #t)))

(define (%working-activity? a)
  (not (memq a (list (activity idle) (activity exited) (activity starting)))))

;; An idle chat loses nothing at a quit, since it reopens on its session,
;; so a quit asks about Pi only while it replies.
(define (%set-activity! chat new)
  (let ([old (%chat-activity chat)])
    (unless (eq? old new)
      (%chat-activity-set! chat new)
      ;; A Pi that has exited will not tell its session.
      (when (eq? new (activity exited)) (hashtable-delete! %restoring chat))
      (let ([link (%chat-link chat)])
        (when link (%query-on-exit! chat)))
      (%note-turn! chat new)
      (activity-changed chat old new))))

(define (%send-json! link obj)
  (processes:send! (link-process link) (string-append (json->string obj) "\n")))

(define (%request! link obj on-answer on-fail)
  (if (link-ended? link)
      (on-fail "Pi has ended")
      (let ([id (next-request-id)])
        (hashtable-set! (link-pending link) id (cons on-answer on-fail))
        (%send-json! link (cons (cons "id" id) obj)))))

(define (%response-failure response)
  (cond
    [(not (eq? (ref response "success") #t)) (or (ref response "error") "Pi refused")]
    [(let ([data (ref response "data")]) (and (pair? data) (eq? (ref data "cancelled") #t)))
     "an extension cancelled it"]
    [else #f]))

(define (%call chat who obj)
  (let ([link (%chat-link chat)])
    (unless link
      (%refuse who "the chat has no Pi"))
    (suspend
      (lambda (resume)
        (call-as-owner %self
          (lambda ()
            (%request! link obj
              (lambda (data) (resume (lambda () data)))
              (lambda (message)
                (let ([c (condition (%make-refused) (make-who-condition who) (make-message-condition message))])
                  (resume (lambda () (raise c))))))))))))

(define (%fail-pending! link message)
  (let-values ([(ids handlers) (hashtable-entries (link-pending link))])
    (hashtable-clear! (link-pending link))
    (vector-for-each (lambda (h) ((cdr h) message)) handlers)))

;; A burst of events asks Pi once: a refresh asked for while one is out
;; runs again after its answer.

(define %refresh!
  (case-lambda
    [(chat kind make-request on-answer) (%refresh! chat kind make-request on-answer (lambda () #f))]
    [(chat kind make-request on-answer again-on-failure?)
     (let ([state (assq kind (%chat-refreshing chat))] [link (%chat-link chat)])
       (cond
         [(not link) (void)]
         [state (set-cdr! state #t)]
         [else
          (%chat-refreshing-set! chat (cons (cons kind #f) (%chat-refreshing chat)))
          (let ([done (lambda (again?)
                        (let ([again? (or again? (cdr (assq kind (%chat-refreshing chat))))])
                          (%chat-refreshing-set! chat (remp (lambda (s) (eq? (car s) kind)) (%chat-refreshing chat)))
                          (when (and again? (not (link-ended? link)))
                            (%refresh! chat kind make-request on-answer again-on-failure?))))])
            (%request! link (make-request)
              (lambda (data) (on-answer data) (done #f))
              (lambda (message) (done (again-on-failure?)))))]))]))

(define (%refresh-state! chat)
  (%refresh! chat 'state (lambda () '(("type" . "get_state")))
    (lambda (data) (%apply-state! chat data))))

(define (%refresh-stats! chat)
  (%refresh! chat 'stats (lambda () '(("type" . "get_session_stats")))
    (lambda (data)
      (%chat-usage-set! chat (%usage-of data))
      (%changed! chat))))

(define (%refresh-commands! chat)
  (%refresh! chat 'commands (lambda () '(("type" . "get_commands")))
    (lambda (data)
      (%chat-commands-set! chat
        (let ([commands (ref data "commands")])
          (if (vector? commands) (map %slash-command-of (remp %tree-command? (vector->list commands))) '())))
      (%changed! chat))))

(define (%entries-request chat)
  (if (%chat-cursor chat)
      (list '("type" . "get_entries") (cons "since" (%chat-cursor chat)))
      '(("type" . "get_entries"))))

;; Pi refuses a cursor that names no entry, as after a change of session
;; an extension made; the whole session is read instead.
;; An answer from before the entries were forgotten holds the last of
;; them alone.
(define (%refresh-entries! chat)
  (let ([asked #f])
    (%refresh! chat 'entries
      (lambda ()
        (set! asked (%entries-position chat))
        (%entries-request chat))
      (lambda (data)
        (if (equal? asked (%entries-position chat))
            (%apply-entries! chat data)
            (%refresh-entries! chat)))
      (lambda ()
        (cond
          [(%chat-cursor chat)
           (%forget-entries! chat)
           #t]
          [else
           (%restored! chat)
           #f])))))

;; Another session may have the entry that the one before was read to.
(define (%entries-position chat) (cons (%chat-times-forgotten chat) (%chat-cursor chat)))

(define (%forget-entries! chat)
  (%chat-times-forgotten-set! chat (fx+ (%chat-times-forgotten chat) 1))
  (%chat-cursor-set! chat #f)
  (%chat-leaf-set! chat #f)
  (%chat-entry-ids-set! chat '())
  (hashtable-clear! (%chat-entries chat)))

;; After a change of session the old cursor names no entry.
(define (%reload-entries! chat)
  (%forget-entries! chat)
  (%refresh-entries! chat))

(define (%refresh-all! chat)
  (%refresh-state! chat)
  (%reload-entries! chat)
  (%refresh-stats! chat)
  (%refresh-commands! chat))

(define (%model-of m)
  (and (pair? m)
       (%make-model (or (ref m "provider") "") (or (ref m "id") "") (or (ref m "name") (ref m "id") "")
                    (ref m "contextWindow") (eq? (ref m "reasoning") #t)
                    (let ([input (ref m "input")]) (or (not (vector? input)) (and (member "image" (vector->list input)) #t))))))

(define (%usage-of data)
  (let ([tokens (ref data "tokens")] [context (ref data "contextUsage")])
    (%make-usage (or (and (pair? tokens) (ref tokens "total")) 0)
                 (or (ref data "cost") 0)
                 (let ([percent (and (pair? context) (ref context "percent"))])
                   (and (number? percent) (/ percent 100)))
                 (and (pair? context) (ref context "contextWindow")))))

(define (%slash-command-of c)
  (%make-slash-command (or (ref c "name") "") (or (ref c "description") "")
                       (let ([s (ref c "source")])
                         (cond
                           [(equal? s "prompt") 'prompt]
                           [(equal? s "skill") 'skill]
                           [else 'extension]))))

;; Pi tells of the end of a compaction, but not of a branch's summary,
;; which an earlier Tuna may have asked for.
(define (%ask-again! chat)
  (let ([link (%chat-link chat)])
    (call-as-owner %self
      (lambda ()
        (timers:run-after 1
          (lambda ()
            (when (and (eq? link (%chat-link chat)) (not (link-ended? link)) (eq? (%chat-activity chat) (activity compacting)))
              (%refresh-state! chat))))))
    (void)))

(define (%apply-state! chat data)
  (let ([session-id (ref data "sessionId")])
    (%chat-model-set! chat (%model-of (ref data "model")))
    (%chat-thinking-level-set! chat (ref data "thinkingLevel"))
    (%chat-session-file-set! chat (ref data "sessionFile"))
    (%chat-session-name-set! chat (ref data "sessionName"))
    (%chat-auto-compaction?-set! chat (eq? (ref data "autoCompactionEnabled") #t))
    (when (and session-id (not (equal? session-id (%chat-session-id chat))))
      (%chat-session-id-set! chat session-id)
      (%note-access! chat)
      (%save!)
      (%after-session-change! chat))
    (cond
      [(eq? (ref data "isCompacting") #t)
       (%set-activity! chat (activity compacting))
       (%ask-again! chat)]
      [(eq? (ref data "isStreaming") #t)
       (when (memq (%chat-activity chat) (list (activity starting) (activity idle)))
         (%set-activity! chat (activity thinking)))]
      [else
       (%chat-running?-set! chat #f)
       (%set-activity! chat (activity idle))])
    (%changed! chat)))

;; A session read from a file may name an entry as its own ancestor.
(define (%branch chat leaf)
  (let ([entries (%chat-entries chat)] [walked (make-hashtable string-hash string=?)])
    (let walk ([id leaf] [acc '()])
      (let ([e (and (string? id) (not (hashtable-contains? walked id)) (hashtable-ref entries id #f))])
        (if e
            (begin
              (hashtable-set! walked id #t)
              (walk (ref e "parentId") (cons e acc)))
            acc)))))

(define (%results-in branch)
  (let ([results (make-hashtable string-hash string=?)])
    (for-each
      (lambda (e)
        (let ([m (ref e "message")])
          (when (and (equal? (ref e "type") "message") (equal? (ref m "role") "toolResult") (ref m "toolCallId"))
            (hashtable-set! results (ref m "toolCallId") m))))
      branch)
    results))

(define (%entry-items chat branch results)
  (let loop ([es branch] [k 0] [acc '()])
    (if (null? es)
        (list->vector (reverse acc))
        (let ([item (%entry->item chat (car es) k results)])
          (if item
              (loop (cdr es) (fx+ k 1) (cons item acc))
              (loop (cdr es) k acc))))))

;; Whoever draws an item keeps what it made, so an item that is as before
;; is the same one. The results of a reply's tools come before the item
;; after it, so two branches that share that item agree on the reply.
(define (%with-same-items chat items)
  (let* ([current (%chat-items chat)] [shared (fxmin (vector-length items) (vector-length current))])
    (let loop ([i 0])
      (when (and (fx< (fx+ i 1) shared)
                 (equal? (item-entry-id (vector-ref items (fx+ i 1))) (item-entry-id (vector-ref current (fx+ i 1)))))
        (vector-set! items i (vector-ref current i))
        (loop (fx+ i 1))))
    items))

(define (%entry->item chat e k results)
  (let ([type (ref e "type")] [id (ref e "id")])
    (cond
      [(equal? type "message") (%message->item chat (ref e "message") k id results)]
      [(equal? type "custom_message")
       (and (eq? (ref e "display") #t)
            (%make-extension-message k id (or (ref e "customType") "") (text-of (ref e "content")) (%images-in (ref e "content"))))]
      [(equal? type "compaction")
       (%make-summary k id 'compaction (or (ref e "summary") "") (ref e "tokensBefore"))]
      [(equal? type "branch_summary") (%make-summary k id 'branch (or (ref e "summary") "") #f)]
      [else #f])))

(define (%message->item chat m k id results)
  (let ([role (ref m "role")])
    (cond
      [(equal? role "user") (%user-item m k id)]
      [(equal? role "assistant")
       (%make-reply k id (%reply-parts chat (ref m "content") results) (%stop-of (ref m "stopReason")) (ref m "errorMessage")
                    (ref m "model"))]
      [(equal? role "bashExecution")
       (%make-shell-command k id (or (ref m "command") "") (%kept-output-text m) (ref m "exitCode")
         (if (eq? (ref m "cancelled") #t) (shell-state stopped) (shell-state done)) (not (eq? (ref m "excludeFromContext") #t)))]
      [(equal? role "custom")
       (and (eq? (ref m "display") #t)
            (%make-extension-message k id (or (ref m "customType") "") (text-of (ref m "content")) (%images-in (ref m "content"))))]
      [(equal? role "compactionSummary") (%make-summary k id 'compaction (or (ref m "summary") "") (ref m "tokensBefore"))]
      [(equal? role "branchSummary") (%make-summary k id 'branch (or (ref m "summary") "") #f)]
      [else #f])))

(define (%user-item m k id)
  (let ([content (ref m "content")])
    (%make-user-message k id (text-of content) (%images-in content))))

(define (%stop-of s)
  (cond
    [(equal? s "stop") (stop stop)]
    [(equal? s "length") (stop length)]
    [(equal? s "toolUse") (stop tool-use)]
    [(equal? s "error") (stop error)]
    [(equal? s "aborted") (stop aborted)]
    [(equal? s "deferred") (stop deferred)]
    [else (stop pending)]))

;; Each as base64, which is how Pi tells them.
(define (%images-in content)
  (if (vector? content)
      (filter string? (map (lambda (b) (and (equal? (ref b "type") "image") (ref b "data"))) (vector->list content)))
      '()))

(define (%tool-call-of chat block results)
  (let* ([id (or (ref block "id") "")] [name (or (ref block "name") "")]
         [arguments (or (ref block "arguments") '())]
         [result (hashtable-ref results id #f)]
         [t (hashtable-ref (%chat-tools chat) id #f)])
    (when result (%note-tasks! chat name arguments (ref result "details")))
    (cond
      [result
       (%make-tool-call id name arguments (if (eq? (ref result "isError") #t) (tool-state failed) (tool-state done))
                        (text-of (ref result "content")) (%images-in (ref result "content")) (and t (%tool-duration t)))]
      [t (%make-tool-call id name (if (null? arguments) (%tool-arguments t) arguments) (%tool-state t) (%tool-output t)
                          (%tool-images t) (%tool-duration t))]
      [else (%make-tool-call id name arguments (tool-state called) "" '() #f)])))

(define (%reply-parts chat content results)
  (if (vector? content)
      (let loop ([blocks (vector->list content)] [acc '()])
        (if (null? blocks)
            (reverse acc)
            (let* ([b (car blocks)] [type (ref b "type")])
              (loop (cdr blocks)
                    (cond
                      [(equal? type "text") (cons (%make-text (or (ref b "text") "")) acc)]
                      [(equal? type "thinking") (cons (%make-thinking (or (ref b "thinking") "")) acc)]
                      [(equal? type "toolCall") (cons (%tool-call-of chat b results) acc)]
                      [else acc])))))
      '()))

(define (%live-parts->content parts)
  (list->vector
    (map (lambda (p)
           (let ([type (live-part-type p)] [text (apply string-append (reverse (live-part-pieces p)))])
             (cond
               [(equal? type "text") (list '("type" . "text") (cons "text" text))]
               [(equal? type "thinking") (list '("type" . "thinking") (cons "thinking" text))]
               [else (list '("type" . "toolCall") (cons "id" (live-part-id p)) (cons "name" (live-part-name p))
                           (cons "arguments" (or (live-part-arguments p) '())))])))
         (vector->list (vector-map unbox parts)))))

(define (%text-part type pieces) (make-live-part type pieces #f #f #f))

(define (%live->item chat l)
  (let ([k (live-key l)] [m (live-message l)])
    (cond
      [(and (equal? (live-role l) "assistant") (not (live-ended? l)))
       (%make-reply k #f (%reply-parts chat (%live-parts->content (live-parts l)) (%chat-results chat)) (stop pending) #f (and m (ref m "model")))]
      [(and (%shell? l) (not (live-ended? l)))
       (%make-shell-command k #f (ref m "command") (%output-text (live-parts l)) #f (if (%stopping? l) (shell-state stopping) (shell-state running))
         (not (ref m "excludeFromContext")))]
      [m (%message->item chat m k #f (%chat-results chat))]
      [else #f])))

;; While the model works, Pi saves a command that has ended only once the
;; turn ends.
(define (%unsaved-shell? l entries)
  (and (%shell? l)
       (not (and (vector? entries)
                 (exists (lambda (e)
                           (let ([m (ref e "message")])
                             (and (equal? (ref m "role") "bashExecution") (equal? (ref m "command") (ref (live-message l) "command")))))
                         (vector->list entries))))))

(define (%apply-entries! chat data)
  (hashtable-delete! %restoring chat)
  (let ([entries (ref data "entries")] [table (%chat-entries chat)])
    (when (vector? entries)
      (vector-for-each
        (lambda (e)
          (let ([id (ref e "id")])
            (when id
              (unless (hashtable-contains? table id) (%chat-entry-ids-set! chat (cons id (%chat-entry-ids chat))))
              (hashtable-set! table id e))))
        entries)
      (when (fx> (vector-length entries) 0)
        (let ([last-id (ref (vector-ref entries (fx- (vector-length entries) 1)) "id")])
          (when last-id (%chat-cursor-set! chat last-id)))))
    (%chat-leaf-set! chat (ref data "leafId"))
    (let* ([branch (%branch chat (%chat-leaf chat))] [results (%results-in branch)] [items (%with-same-items chat (%entry-items chat branch results))])
      (%chat-results-set! chat results)
      (%chat-items-set! chat items)
      ;; A message seen ending before this answer is among the entries;
      ;; one still being written stays live after them.
      (%chat-live-set! chat
        (let loop ([ls (%chat-live chat)] [k (vector-length items)] [acc '()])
          (cond
            [(null? ls) (reverse acc)]
            [(and (live-ended? (car ls)) (not (%unsaved-shell? (car ls) entries))) (loop (cdr ls) k acc)]
            [else (live-key-set! (car ls) k) (loop (cdr ls) (fx+ k 1) (cons (car ls) acc))]))))
    (%settle-doubt! chat)
    (%changed! chat)))

(define (%item-count chat)
  (fx+ (vector-length (%chat-items chat)) (length (%chat-live chat))))

(define (%transcript chat)
  (or (%chat-transcript-cache chat)
      (let* ([items (vector->list (%chat-items chat))]
             [items (map (lambda (item)
                           (if (and (reply? item)
                                    (exists (lambda (p) (and (tool-call? p) (memq (tool-call-state p) (list (tool-state called) (tool-state running)))))
                                            (reply-parts item)))
                               (let ([e (hashtable-ref (%chat-entries chat) (item-entry-id item) #f)])
                                 (or (and e (%entry->item chat e (item-key item) (%chat-results chat))) item))
                               item))
                         items)]
             [live (filter values (map (lambda (l) (%live->item chat l)) (%chat-live chat)))]
             [all (append items live)]
             [with-notices
               (let loop ([all all] [notices (reverse (%chat-notices chat))] [k 0] [acc '()])
                 (cond
                   [(and (pair? notices) (<= (car (item-key (car notices))) k))
                    (loop all (cdr notices) k (cons (car notices) acc))]
                   [(null? all) (append (reverse acc) notices)]
                   [else (loop (cdr all) notices (fx+ k 1) (cons (car all) acc))]))])
        (%chat-transcript-cache-set! chat with-notices)
        with-notices)))

(define (%notice! chat level text)
  (let ([after (%item-count chat)])
    (%chat-notices-set! chat
      (cons (%make-notice (cons after (length (%chat-notices chat))) #f level text) (%chat-notices chat)))
    (%changed! chat)))

(define (%shell? l) (equal? (live-role l) "bashExecution"))

(define (%running-shell chat) (find (lambda (l) (and (%shell? l) (not (live-ended? l)))) (%chat-live chat)))

;; A shell command runs beside what the model says.
(define (%current-live chat)
  (let ([ls (remp %shell? (%chat-live chat))])
    (and (pair? ls)
         (let ([l (car (last-pair ls))])
           (and (not (live-ended? l)) l)))))

(define (%start-live! chat m)
  (let ([l (make-live (or (ref m "role") "") (%item-count chat) (vector) m #f)])
    (%chat-live-set! chat (append (%chat-live chat) (list l)))
    l))

(define (%part-box! l index)
  (let ([parts (live-parts l)])
    (when (>= index (vector-length parts))
      (live-parts-set! l
        (let ([grown (make-vector (+ index 1) #f)])
          (do ([i 0 (+ i 1)]) ((> i index) grown)
            (vector-set! grown i (if (< i (vector-length parts)) (vector-ref parts i) (box (%text-part "text" '()))))))))
    (vector-ref (live-parts l) index)))

(define (%apply-update! chat event)
  (let* ([l (or (%current-live chat) (%start-live! chat '(("role" . "assistant"))))]
         [type (ref event "type")] [index (or (ref event "contentIndex") 0)])
    (cond
      [(equal? type "text_start") (set-box! (%part-box! l index) (%text-part "text" '())) (%set-activity! chat (activity replying))]
      [(equal? type "text_delta")
       (let ([b (%part-box! l index)])
         (set-box! b (%text-part "text" (cons (or (ref event "delta") "") (live-part-pieces (unbox b))))))
       (%set-activity! chat (activity replying))]
      [(equal? type "text_end") (set-box! (%part-box! l index) (%text-part "text" (list (or (ref event "content") ""))))]
      [(equal? type "thinking_start") (set-box! (%part-box! l index) (%text-part "thinking" '())) (%set-activity! chat (activity thinking))]
      [(equal? type "thinking_delta")
       (let ([b (%part-box! l index)])
         (set-box! b (%text-part "thinking" (cons (or (ref event "delta") "") (live-part-pieces (unbox b))))))
       (%set-activity! chat (activity thinking))]
      [(equal? type "thinking_end") (set-box! (%part-box! l index) (%text-part "thinking" (list (or (ref event "content") ""))))]
      [(equal? type "toolcall_start")
       (set-box! (%part-box! l index)
         (make-live-part "toolCall" '() (or (ref event "id") "") (or (ref event "toolName") "") #f))
       (%set-activity! chat (activity replying))]
      [(equal? type "toolcall_end")
       (let ([call (ref event "toolCall")])
         (set-box! (%part-box! l index)
           (make-live-part "toolCall" '() (or (ref call "id") "") (or (ref call "name") "") (ref call "arguments"))))]
      [else (void)])))

(define (%end-live! chat m)
  (let ([l (or (let ([l (%current-live chat)]) (and l (equal? (live-role l) (ref m "role")) l))
               (%start-live! chat m))])
    (live-message-set! l m)
    (live-ended?-set! l #t)))

(define (%dialog-of request)
  (let ([kind (ref request "method")])
    (%make-dialog (ref request "id")
                  (cond [(equal? kind "select") (method select)] [(equal? kind "confirm") (method confirm)]
                        [(equal? kind "input") (method input)] [else (method editor)])
                  (or (ref request "title") "")
                  (ref request "message")
                  (let ([o (ref request "options")]) (if (vector? o) (filter string? (vector->list o)) '()))
                  (or (ref request "placeholder") (ref request "prefill"))
                  (now-ms)
                  (let ([t (ref request "timeout")]) (and (number? t) (exact (round t)))))))

(define (%add-dialog! chat d)
  (unless (exists (lambda (o) (equal? (dialog-id o) (dialog-id d))) (%chat-dialogs chat))
    (%chat-dialogs-set! chat (append (%chat-dialogs chat) (list d)))
    (%watch-deadline! chat d)
    (%save!)
    (%changed! chat)))

(define (%watch-deadline! chat d)
  (when (%dialog-timeout d)
    (let ([left (/ (- (+ (%dialog-arrived d) (%dialog-timeout d)) (now-ms)) 1000)])
      (%chat-timers-set! chat
        (cons (call-as-owner %self
                (lambda ()
                  (timers:run-after (max 0 (inexact left)) (lambda () (%drop-dialog! chat d)))))
              (%chat-timers chat))))))

(define (%drop-dialog! chat d)
  (when (memq d (%chat-dialogs chat))
    (%chat-dialogs-set! chat (remq d (%chat-dialogs chat)))
    (%save!)
    (%changed! chat)))

;; Pi's protocol carries a widget only as lines of text, so an extension
;; that reports to programs, as pi-subagents does, writes its data as a
;; line such as PI_SUBAGENT_ASYNC_JSON:{...}, which is not for people.
;; The rest must parse as an object or array, or prose such as
;; "NOTE: {x}" would vanish.
(define-record-type (%datum %make-datum %datum?)
  (sealed #t)
  (fields name value line))

(define (%datum-of line)
  (let ([n (string-length line)])
    (and (fx> n 0) (char<=? #\A (string-ref line 0) #\Z)
         (let loop ([i 1])
           (and (fx< i n)
                (let ([c (string-ref line i)])
                  (cond
                    [(char=? c #\:)
                     (let ([v (guard (e [(json-error? e) #f]) (string->json (substring line (fx+ i 1) n)))])
                       (and (or (list? v) (vector? v)) (%make-datum (substring line 0 i) v line)))]
                    [(or (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\_)) (loop (fx+ i 1))]
                    [else #f])))))))

(define (%widget-of key placement lines)
  (let-values ([(data drawn) (partition %datum? (map (lambda (line) (or (%datum-of line) line)) lines))])
    (%make-widget key placement drawn data)))

(define (%drawn? w) (or (pair? (widget-lines w)) (null? (%widget-data w))))

(define (%ui-request! chat link request)
  (let ([kind (ref request "method")])
    (cond
      [(member kind '("select" "confirm" "input" "editor"))
       (when (and (string? (ref request "id")) (not (member (ref request "id") (%chat-answered chat))))
         (%add-dialog! chat (%dialog-of request)))]
      [(equal? kind "notify")
       (%notice! chat (let ([t (ref request "notifyType")])
                        (cond [(equal? t "warning") 'warning] [(equal? t "error") 'error] [else 'info]))
                 (or (ref request "message") ""))]
      [(equal? kind "setStatus")
       (let ([key (ref request "statusKey")] [text (ref request "statusText")])
         (when (string? key)
           (%chat-statuses-set! chat
             (let ([others (remp (lambda (s) (equal? (car s) key)) (%chat-statuses chat))])
               (if (string? text) (append others (list (cons key text))) others)))
           (%changed! chat)))]
      [(equal? kind "setWidget")
       (let* ([key (ref request "widgetKey")]
              [lines (let ([v (ref request "widgetLines")]) (and (vector? v) (filter string? (vector->list v))))])
         (when (string? key)
           (%chat-widgets-set! chat
             (let ([others (remp (lambda (w) (equal? (widget-key w) key)) (%chat-widgets chat))])
               (if lines
                   (append others
                     (list (%widget-of key (if (equal? (ref request "widgetPlacement") "belowEditor") 'below 'above) lines)))
                   others)))
           (%changed! chat)))]
      [(equal? kind "set_editor_text")
       (editor-text-requested chat (or (ref request "text") ""))]
      [else (void)])))

(define (%after-run! chat)
  (%set-activity! chat (activity idle))
  (%chat-running?-set! chat #f)
  (let-values ([(ids tools) (hashtable-entries (%chat-tools chat))])
    (vector-for-each (lambda (t) (when (eq? (%tool-state t) (tool-state running)) (%tool-state-set! t (tool-state failed)))) tools))
  (%chat-live-set! chat (filter (lambda (l) (or (live-ended? l) (%shell? l))) (%chat-live chat)))
  (%prune-said! chat)
  (%refresh-entries! chat)
  (%refresh-state! chat)
  (%refresh-stats! chat)
  (%refresh-commands! chat))

(define (%busy-activity chat)
  (let-values ([(ids tools) (hashtable-entries (%chat-tools chat))])
    (if (exists (lambda (t) (eq? (%tool-state t) (tool-state running))) (vector->list tools))
        (activity running)
        (activity thinking))))

;;; Subagents

;; A background run is told of by its id alone, so what each of its
;; subagents was asked is kept from the call that started it.
(define %run-tasks (make-weak-eq-hashtable))

(define (%tasks-of chat)
  (or (hashtable-ref %run-tasks chat #f)
      (let ([tasks (make-hashtable string-hash string=?)])
        (hashtable-set! %run-tasks chat tasks)
        tasks)))

(define (%note-tasks! chat name arguments details)
  (when (and (equal? name "subagent") (list? arguments) (list? details))
    (let ([id (or (%string-field details "asyncId") (%string-field details "runId"))]
          [tasks (let ([own (%asked-tasks arguments)]) (if (null? own) (%asked-tasks (ref arguments "args")) own))])
      (when (and id (pair? tasks))
        (hashtable-set! (%tasks-of chat) id tasks)))))

;; Each task with the name pi-subagents gives its subagent in the run: the
;; packaged workflows take them as their args.
(define (%asked-tasks o)
  (define (numbered name objects)
    (map (lambda (o n) (cons (string-append name (number->string (fx+ n 1))) (%shortened-to (%string-field o "task") 2000)))
         objects (iota (length objects))))
  (cond
    [(%string-field o "task") => (lambda (task) (list (cons "task-1" (%shortened-to task 2000))))]
    [(pair? (%objects-field o "tasks")) (numbered "task-" (%objects-field o "tasks"))]
    [else
     (apply append
       (map (lambda (step named)
              (let ([parallel (%objects-field step "parallel")])
                (if (null? parallel) (list named) (numbered (string-append (car named) "-") parallel))))
            (%objects-field o "chain") (numbered "step-" (%objects-field o "chain"))))]))

(define (chat-run-tasks chat id)
  (%check-chat 'pi/client:chat-run-tasks chat)
  (or (and id (hashtable-ref (%tasks-of chat) id #f)) '()))

;; pi-subagents tells of the subagents a call waits for in the details of
;; its results, whose shape another version, or another extension with a
;; tool of the name, need not keep, so every field is taken only where it
;; is of the kind it should be.
(define (%note-subagents! t call details final?)
  (when (equal? (%tool-name t) "subagent")
    (let ([runs (%subagent-runs (if (string? call) call "") details (%tool-runs t) final?)])
      (unless (null? runs) (%tool-runs-set! t runs)))))

(define (%string-field object key) (let ([v (ref object key)]) (and (string? v) v)))

(define (%objects-field object key)
  (let ([v (ref object key)]) (if (vector? v) (filter pair? (vector->list v)) '())))

(define (%index-of object position)
  (let ([i (ref object "index")]) (if (and (fixnum? i) (fx>= i 0)) i position)))

(define (%shortened-to text n) (and text (if (fx> (string-length text) n) (substring text 0 n) text)))

(define (%distinct-indexes indexes)
  (list-sort fx< (fold-left (lambda (seen i) (if (memv i seen) seen (cons i seen))) '() indexes)))

;; A run's id names a folder of its session, so one that could name
;; another is not taken.
(define (%plain-id? id)
  (and (string? id) (fx> (string-length id) 0)
       (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_)))) (string->list id))))

(define (%subagent-runs call details before final?)
  (let* ([run-id (let ([id (%string-field details "runId")]) (if (%plain-id? id) id call))]
         [results (%objects-field details "results")] [progress (%objects-field details "progress")]
         [indexed (lambda (objects) (map (lambda (o p) (cons (%index-of o p) o)) objects (iota (length objects))))]
         [results (indexed results)] [progress (indexed progress)])
    (map (lambda (i)
           (let* ([r (cond [(assv i results) => cdr] [else '()])]
                  [p (let ([own (ref r "progress")]) (cond [(pair? own) own] [(assv i progress) => cdr] [else '()]))]
                  [old (find (lambda (run) (fx= (subagent-run-index run) i)) before)])
             (%subagent-run-of call run-id i r p old final?)))
      (%distinct-indexes (append (map car results) (map car progress))))))

(define (%subagent-run-of call run-id i r p old final?)
  (let* ([status (ref p "status")] [exit (ref r "exitCode")] [failure (or (%string-field r "error") (%string-field p "error"))]
         [stopped? (or (eq? (ref r "interrupted") #t) (eq? (ref r "stopped") #t))]
         [by-exit (if (and (eqv? exit 0) (not failure)) (subagent-state completed) (subagent-state failed))]
         [state (cond
                  [stopped? (subagent-state stopped)]
                  [(equal? status "completed") (subagent-state completed)]
                  [(equal? status "failed") (subagent-state failed)]
                  [(equal? status "detached") (subagent-state unknown)]
                  [(member status '("running" "pending")) (if final? by-exit (subagent-state running))]
                  [final? by-exit]
                  [else (subagent-state running)])]
         ;; To the nanosecond, as the order of two calls decides which
         ;; tells the newer of a run.
         [now (current-time 'time-utc)]
         [recent (%objects-field p "recentTools")]
         [names (filter values (map (lambda (tool) (%string-field tool "tool")) recent))])
    (%make-subagent-run call run-id i
      (or (%string-field p "agent") (%string-field r "agent") "Subagent")
      (%shortened-to (or (%string-field p "task") (%string-field r "task")) 2000)
      state
      (%string-field p "currentTool")
      (if (fx> (length names) 5) (list-tail names (fx- (length names) 5)) names)
      (%shortened-to (%string-field r "finalOutput") 4000)
      (%shortened-to failure 2000)
      (%string-field r "sessionFile")
      (if old (subagent-run-started old) now)
      (and (not (eq? state (subagent-state running)))
           (or (and old (subagent-run-ended old)) now)))))

;; A subagent still running when its call is over was stopped with it.
(define (%settled-run t run)
  (if (and (eq? (subagent-run-state run) (subagent-state running)) (not (eq? (%tool-state t) (tool-state running))))
      (%make-subagent-run (subagent-run-call run) (subagent-run-id run) (subagent-run-index run) (subagent-run-agent run)
        (subagent-run-task run) (subagent-state stopped) #f (subagent-run-tools run) (subagent-run-output run)
        (subagent-run-error run) (subagent-run-session-file run) (subagent-run-started run) (subagent-run-started run))
      run))

(define (%record! chat link record)
  (let ([type (ref record "type")])
    (cond
      [(and (equal? type "response") (equal? (ref record "command") "bash"))
       (when (eq? link (%chat-link chat)) (%shell-answered! chat record))]
      [(equal? type "response")
       (let ([handlers (let ([id (ref record "id")]) (and (string? id) (hashtable-ref (link-pending link) id #f)))])
         (when handlers
           (hashtable-delete! (link-pending link) (ref record "id"))
           (let ([failure (%response-failure record)])
             (if failure ((cdr handlers) failure) ((car handlers) (ref record "data"))))))]
      ;; A restart's Pi speaks before its answer makes it the chat's: its
      ;; extensions set statuses and may ask a question as it starts.
      [(not (eq? link (%chat-link chat)))
       (unless (link-ended? link)
         (link-held-set! link (cons record (link-held link))))]
      [(equal? type "extension_ui_request") (%ui-request! chat link record)]
      [(equal? type "agent_start")
       (%chat-running?-set! chat #t)
       (%set-activity! chat (activity thinking))]
      [(equal? type "agent_settled") (%after-run! chat)]
      [(equal? type "message_start")
       (let ([m (ref record "message")])
         (when (equal? (ref m "role") "assistant")
           (%start-live! chat m)
           (%set-activity! chat (activity thinking))))]
      [(equal? type "message_update") (%apply-update! chat (ref record "assistantMessageEvent"))]
      [(equal? type "message_end")
       (let ([m (ref record "message")])
         (when (member (ref m "role") '("user" "assistant" "custom" "bashExecution"))
           (%end-live! chat m)))]
      [(equal? type "tool_execution_start")
       (hashtable-set! (%chat-tools chat) (or (ref record "toolCallId") "")
         (make-tool (or (ref record "toolName") "") (or (ref record "args") '()) (tool-state running) "" '() #f '()))
       (%set-activity! chat (activity running))]
      [(equal? type "tool_execution_update")
       (let ([t (hashtable-ref (%chat-tools chat) (or (ref record "toolCallId") "") #f)])
         (when t
           (%tool-output-set! t (text-of (ref (ref record "partialResult") "content")))
           (%note-tasks! chat (%tool-name t) (%tool-arguments t) (ref (ref record "partialResult") "details"))
           (%note-subagents! t (ref record "toolCallId") (ref (ref record "partialResult") "details") #f)))]
      [(equal? type "tool_execution_end")
       (let ([t (hashtable-ref (%chat-tools chat) (or (ref record "toolCallId") "") #f)]
             [result (ref record "result")])
         (when t
           (%tool-state-set! t (if (eq? (ref record "isError") #t) (tool-state failed) (tool-state done)))
           (%tool-output-set! t (text-of (ref result "content")))
           (%tool-images-set! t (%images-in (ref result "content")))
           (%tool-duration-set! t (let ([ms (ref record "durationMs")]) (and (number? ms) (/ ms 1000))))
           (%note-tasks! chat (%tool-name t) (%tool-arguments t) (ref result "details"))
           (%note-subagents! t (ref record "toolCallId") (ref result "details") #t))
         (when (eq? (%chat-activity chat) (activity running)) (%set-activity! chat (%busy-activity chat))))]
      [(equal? type "bash_execution_update")
       (let ([l (%running-shell chat)] [delta (ref record "delta")])
         (when (and l (string? delta) (not (%stopping? l))) (%add-output! (live-parts l) delta)))]
      [(equal? type "queue_update")
       (%chat-steering-set! chat (%strings (ref record "steering")))
       (%chat-follow-ups-set! chat (%strings (ref record "followUp")))
       (%prune-said! chat)]
      [(equal? type "compaction_start")
       (%set-activity! chat (activity compacting))]
      [(equal? type "compaction_end")
       (%set-activity! chat (if (%chat-running? chat) (%busy-activity chat) (activity idle)))
       (let ([failure (ref record "errorMessage")])
         (when failure (%notice! chat 'error (string-append "Compaction failed: " failure))))
       (%refresh-entries! chat)
       (%refresh-stats! chat)]
      [(equal? type "auto_retry_start") (%set-activity! chat (activity retrying))]
      [(equal? type "auto_retry_end")
       (unless (eq? (ref record "success") #t)
         (%notice! chat 'error (string-append "Retrying failed: " (or (ref record "finalError") ""))))
       (%set-activity! chat (%busy-activity chat))]
      [(equal? type "session_info_changed") (%chat-session-name-set! chat (ref record "name"))]
      [(equal? type "thinking_level_changed") (%chat-thinking-level-set! chat (ref record "level"))]
      [(equal? type "entry_appended") (%refresh-entries! chat)]
      [(and (equal? type "extension_error") (equal? (ref record "extensionPath") (string-append "command:" %tree-command)))
       (%chat-tree-failure-set! chat (or (ref record "error") "Pi refused"))]
      [(equal? type "extension_error")
       (%notice! chat 'error
         (string-append "Extension " (or (ref record "extensionPath") "") ": " (or (ref record "error") "")))]
      [else (void)])
    (when (eq? link (%chat-link chat))
      (%changed! chat))))

(define (%parsed! chat link value)
  (cond
    [(eq? value 'end)
     (link-parsed-end?-set! link #t)
     (%maybe-ended! chat link)]
    [else
     (let ([start (link-record-end link)] [record (cdr value)])
       (link-record-end-set! link (car value))
       (when (pair? record)
         (%track-open! chat link start record)
         (%record! chat link record)))]))

(define (%track-open! chat link start record)
  (let* ([type (ref record "type")]
         [open (link-open link)]
         [changed
          (cond
            [(and (member type '("message_start" "message_end")) (equal? (ref (ref record "message") "role") "assistant"))
             (let ([others (remp (lambda (o) (eq? (car o) 'reply)) open)])
               (if (equal? type "message_start") (cons (cons 'reply start) others) others))]
            [(equal? type "tool_execution_start") (cons (cons (or (ref record "toolCallId") "") start) open)]
            [(equal? type "tool_execution_end")
             (remp (lambda (o) (equal? (car o) (or (ref record "toolCallId") ""))) open)]
            [(equal? type "queue_update")
             (let ([others (remp (lambda (o) (eq? (car o) 'queue)) open)]
                   [waiting? (exists (lambda (key) (let ([v (ref record key)]) (and (vector? v) (fx> (vector-length v) 0))))
                                     '("steering" "followUp"))])
               (if waiting? (cons (cons 'queue start) others) others))]
            [(equal? type "agent_settled") '()]
            [else open])])
    (unless (equal? changed open)
      (link-open-set! link changed)
      ;; An answered question matters only while the record that asked it
      ;; can be read again, which ends when nothing before is open.
      (when (null? changed) (%chat-answered-set! chat '()))
      (when (eq? link (%chat-link chat)) (%save!)))))

(define (%exited! chat link status)
  (link-status-set! link status)
  (set! %ending (remp (lambda (ending) (eq? (cdr ending) link)) %ending))
  (let ([waiters (link-waiters link)])
    (link-waiters-set! link '())
    (for-each (lambda (resume) (resume void)) waiters))
  (%maybe-ended! chat link))

;; A Pi told to end may write its session until it has, so another on the
;; session waits for it.
(define %ending '())

(define (%end-link! link session-id message)
  (link-ended?-set! link #t)
  (%fail-pending! link message)
  (jobs:stop! (link-job link))
  (unless (link-status link) (set! %ending (cons (cons session-id link) %ending)))
  (processes:stop! (link-process link)))

(define (%await-ending session-id)
  (let ([ending (assoc session-id %ending)])
    (when ending
      (suspend (lambda (resume) (link-waiters-set! (cdr ending) (cons resume (link-waiters (cdr ending))))))
      (%await-ending session-id))))

;; Pi's exit is handled once its job has passed on every line before it.
(define (%maybe-ended! chat link)
  (when (and (link-status link) (link-parsed-end? link) (not (link-ended? link)))
    (link-ended?-set! link #t)
    (jobs:stop! (link-job link))
    (%fail-pending! link "Pi has ended")
    (when (eq? link (%chat-link chat))
      (let ([status (link-status link)])
        (%notice! chat 'error
          (if (condition? status)
              (string-append "Pi could not start: "
                             (if (message-condition? status) (condition-message status) "it did not run")
                             ". pi/client:command is " (format "~s" (command)) ".")
              (string-append "Pi exited with status " (number->string status) "."
                             (let ([err (processes:error-output (link-process link))])
                               (if (and err (fx> (bytevector-length err) 0))
                                   (string-append "\n" (%last-lines (utf8->string err) 20))
                                   ""))))))
      (%chat-dialogs-set! chat '())
      (%chat-statuses-set! chat '())
      (%chat-widgets-set! chat '())
      (%return-queue! chat)
      (%cut-off-shell! chat)
      (%chat-live-set! chat (filter live-ended? (%chat-live chat)))
      (%cut-off-turn! chat)
      (%set-activity! chat (activity exited))
      (%changed! chat))))

(define (%last-lines text n)
  (let loop ([i (string-length text)] [count 0])
    (cond
      [(fx= i 0) text]
      [(and (char=? (string-ref text (fx- i 1)) #\newline) (fx< i (string-length text)))
       (if (fx= (fx+ count 1) n) (substring text i (string-length text)) (loop (fx- i 1) (fx+ count 1)))]
      [else (loop (fx- i 1) count)])))

(define (%receivers chat link)
  (values
    (lambda (bytes end)
      (unless (link-ended? link)
        (if (eof-object? bytes)
            (%end-parsing! link)
            (jobs:send! (link-job link) (cons bytes end)))))
    (lambda (status)
      (%end-parsing! link)
      (%exited! chat link status))))

(define (%launch chat)
  (%launch-with chat (list "--session-id" (%chat-session-id chat) "--extension" %tree-extension)
    (processes:options [directory (%chat-directory chat)] [separate-stderr #t] [query-on-exit #f] [held (processes:held-mode drop)])))

(define (%launch-with chat arguments options)
  (call-as-owner %self
    (lambda ()
      (let ([link (make-link #t 0)] [cmd (command)]
            [limits (if (eq? (%chat-access chat) (access read-only))
                        (list "--tools" "read,grep,find,ls" "--no-mcp")
                        '())])
        (link-job-set! link
          (jobs:start %parser 0 (lambda (value) (%parsed! chat link value))))
        (let-values ([(on-output on-exit) (%receivers chat link)])
          (link-process-set! link
            (processes:start (car cmd)
              (append (cdr cmd) (list "--mode" "rpc") arguments limits)
              on-output on-exit options)))
        link))))

;; The link and its parser exist before the reattach, as before a start.
(define (%reattach chat id from)
  (call-as-owner %self
    (lambda ()
      (let ([link (make-link #f from)])
        (link-job-set! link
          (jobs:start %parser from (lambda (value) (%parsed! chat link value))))
        (let-values ([(on-output on-exit) (%receivers chat link)])
          (let ([p (processes:reattach id on-output on-exit from)])
            (cond
              [p (link-process-set! link p) link]
              [else (jobs:stop! (link-job link)) #f])))))))

;; A process that is stopped, or that never started, delivers its exit
;; without an end of output.
(define (%end-parsing! link)
  (unless (link-end-sent? link)
    (link-end-sent?-set! link #t)
    (jobs:send! (link-job link) 'end)))

(define (%start-process! chat)
  (let ([link (%launch chat)])
    (%chat-link-set! chat link)
    (%chat-kept-set! chat #f)
    (%set-activity! chat (activity starting))
    (%save!)
    (%refresh-all! chat)))

(define (%new-entry session-id directory access-of-chat)
  (%with-access access-of-chat (vector session-id directory #f 0 '() '() '() '() #f '())))

;; An entry can lack its Pi's id, as when Tuna was killed before it was
;; written, so a Pi is also known by the session on its command line. A
;; program that does not say its command line may be this session's Pi. Held
;; programs are listed for the module that asks, and a restart is asked for
;; by any.
(define (%held-pi chat session-id id)
  (let* ([others (filter values (map (lambda (c) (and (not (eq? c chat)) (%chat-kept c) (%saved-held-id (%chat-kept c)))) %live-chats))]
         [programs (remp (lambda (p) (member (processes:held-id p) others)) (call-as-owner %self processes:held-anywhere))]
         [own (and id (find (lambda (p) (string=? (processes:held-id p) id)) programs))]
         [running (remp processes:held-status programs)])
    (define (on-session? p)
      (let ([tail (member "--session-id" (or (processes:held-command-line p) '()))])
        (and tail (pair? (cdr tail)) (equal? (cadr tail) session-id))))
    (or (and own (not (processes:held-status own)) own)
        (find on-session? running)
        own
        (find (lambda (p) (not (processes:held-command-line p))) running))))

(define (%unreachable program)
  (if (processes:held-command-line program)
      "Pi may still run on this session where this Tuna cannot take it back, as in another Tuna of this data folder; no second Pi is started here."
      (format "Pi may still run on this session: held program ~a does not answer, so what it runs is not known; no second Pi is started here."
        (processes:held-id program))))

(define (%take-back-or-start! chat)
  (let* ([kept (%chat-kept chat)] [session-id (%saved-session-id kept)])
    (%await-ending session-id)
    (let* ([program (%held-pi chat session-id (%saved-held-id kept))]
           [own? (and program (equal? (processes:held-id program) (%saved-held-id kept)))]
           [link (and program (not (processes:held-elsewhere? program))
                      (%reattach chat (processes:held-id program) (if own? (%saved-resume-offset kept) 0)))])
      (unless own?
        (%chat-answered-set! chat '())
        (%chat-statuses-set! chat '())
        (%chat-widgets-set! chat '()))
      (cond
        [(not (memq chat %live-chats))
         (when link (%end-link! link session-id "the chat was stopped"))]
        [link
         (%chat-link-set! chat link)
         (when own?
           (for-each (lambda (d) (%add-dialog! chat (%saved->dialog d))) (%saved-dialogs kept))
           (when (%saved-shell kept) (%begin-shell! chat (car (%saved-shell kept)) (cdr (%saved-shell kept)))))
         (%chat-kept-set! chat #f)
         (%set-activity! chat (activity starting))
         (%save!)
         (%refresh-all! chat)]
        [program
         (%set-activity! chat (activity exited))
         (%notice! chat 'error (%unreachable program))]
        [else
         (%doubt-turn! chat)
         (%start-process! chat)])
      (%changed! chat))))

;; In a task of its own, which a quit of the command that asks does not
;; leave half done.
(define (%open! chat)
  (unless (%opening? chat)
    (hashtable-clear! (%chat-tools chat))
    (%chat-live-set! chat '())
    (%chat-notices-set! chat '())
    (%chat-dialogs-set! chat '())
    (%set-activity! chat (activity starting))
    (%chat-opening-set! chat
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%take-back-or-start! chat)))))))
  (%chat-opening chat))

(define (%opening? chat)
  (let ([task (%chat-opening chat)]) (and task (not (eq? (task-state task) 'done)))))

;; The configuration's setting of pi/client:command arrives after this body
;; runs, and so before the task starts.
(define (%reopen! saved)
  (let ([chat (make-chat (%saved-directory saved) (%saved-session-id saved) (%saved-access saved))])
    (%chat-kept-set! chat saved)
    (%chat-answered-set! chat (%saved-answered saved))
    (%chat-statuses-set! chat (%saved-statuses saved))
    (%chat-widgets-set! chat (map %saved->widget (%saved-widgets saved)))
    (%chat-said-set! chat (map (lambda (s) (vector (%said-kind s) (%said-text s) (%said-value s) #t)) (%saved-said saved)))
    (set! %live-chats (append %live-chats (list chat)))
    (hashtable-set! %restoring chat #t)
    (%open! chat)))

(define start
  (case-lambda
    [(directory) (start directory #f)]
    [(directory session-id) (start directory session-id (access full))]
    [(directory session-id wanted)
     (%check-directory 'pi/client:start directory)
     (unless (or (not session-id) (string? session-id))
       (assertion-violation 'pi/client:start "not a session id" session-id))
     (unless (memq wanted (list (access full) (access read-only)))
       (assertion-violation 'pi/client:start "not an access" wanted))
     (when %version-refusal
       (error 'pi/client:start %version-refusal))
     (%check-here 'pi/client:start directory)
     (let ([open (and session-id (find (lambda (c) (equal? (%chat-session-id c) session-id)) %live-chats))])
       (cond
         [open
          (when (and (eq? wanted (access read-only)) (eq? (%chat-access open) (access full)))
            (%refuse 'pi/client:start "a chat with full access is open on this session"))
          open]
         [else
          (let* ([directory (files:expanded-path directory)]
                 [chat (make-chat directory (or session-id (make-session-id))
                         (if (and session-id (read-only-session? session-id)) (access read-only) wanted))])
            (%note-access! chat)
            (set! %live-chats (append %live-chats (list chat)))
            (cond
              [session-id
               (%chat-kept-set! chat (%new-entry session-id directory (%chat-access chat)))
               (join-task (%open! chat))]
              [else (%start-process! chat)])
            (%changed! chat)
            chat)]))]))

(define (chats) %live-chats)

(define (chat? v) (chat-record? v))

(define (chat-restoring? chat)
  (%check-chat 'pi/client:chat-restoring? chat)
  (hashtable-contains? %restoring chat))

(define (chat-directory chat)
  (%check-chat 'pi/client:chat-directory chat)
  (%chat-directory chat))

(define (chat-access chat)
  (%check-chat 'pi/client:chat-access chat)
  (%chat-access chat))

(define (chat-process chat)
  (%check-chat 'pi/client:chat-process chat)
  (let ([link (%chat-link chat)]) (and link (link-process link))))

(define (chat-working? chat)
  (%check-chat 'pi/client:chat-working? chat)
  (%working? chat))

(define (restart! chat)
  (%check-chat 'pi/client:restart! chat)
  (%check-live chat)
  (when (chat-working? chat)
    (%refuse 'pi/client:restart! "Pi is working; two Pis on one session would each write their own tree"))
  (let ([link (%chat-link chat)] [session-id (%chat-session-id chat)])
    (cond
      [(%chat-kept chat) (%open-again! chat)]
      ;; A Pi this Tuna started that has yet to answer has done no work a
      ;; restart could lose, but it may still write the session, so it ends
      ;; before another starts.
      [(and (eq? (%chat-activity chat) (activity starting)) (link-launched? link) (not (link-ended? link)))
       (%check-unchanged chat link)
       (%end-link! link session-id "Pi was restarted")
       (%reopen-anew! chat)]
      [(and (not (link-ended? link)) (not (eq? (%chat-activity chat) (activity idle))))
       (%refuse 'pi/client:restart! "Pi has yet to say whether it works; two Pis on one session would each write their own tree")]
      [(and (link-ended? link) (%held-pi chat session-id #f))
       (%check-unchanged chat link)
       (%reopen-anew! chat)]
      [else
       (%check-unchanged chat link)
       (%swap-in-new! chat)])))

(define (%check-live chat)
  (unless (memq chat %live-chats) (%refuse 'pi/client:restart! "the chat was stopped")))

(define (%check-unchanged chat link)
  (%check-live chat)
  (when (or (%opening? chat) (not (eq? (%chat-link chat) link)))
    (%refuse 'pi/client:restart! "Pi is being restarted")))

(define (%reopen-anew! chat)
  (%chat-kept-set! chat (%new-entry (%chat-session-id chat) (%chat-directory chat) (%chat-access chat)))
  (%open-again! chat))

(define (%open-again! chat)
  (join-task (%open! chat))
  (when (%chat-kept chat) (%refuse 'pi/client:restart! "no Pi was started, as the chat says")))

;; A stop unwinds a task through its winders alone, and a pause leaves
;; them too, so the new Pi is ended in a winder once the task no longer
;; pauses. An idle Pi writes nothing, so it stays until the new one
;; answers, and stays the chat's when that one fails.
(define (%swap-in-new! chat)
  (call-with-cancellation-masked
    (lambda (restore)
      (let ([old (%chat-link chat)] [new (%launch chat)] [session-id (%chat-session-id chat)] [task (current-task)] [swapped? #f])
        (define (swap!)
          (%check-live chat)
          (when (link-ended? new) (%refuse 'pi/client:restart! "Pi has ended"))
          (set! swapped? #t)
          (unless (link-ended? old) (%end-link! old session-id "Pi was restarted"))
          (%chat-link-set! chat new)
          (%chat-dialogs-set! chat '())
          (%chat-statuses-set! chat '())
          (%chat-widgets-set! chat '())
          (hashtable-clear! (%chat-tools chat))
          (%chat-live-set! chat '())
          (%chat-notices-set! chat '())
          (%set-activity! chat (activity idle))
          (let ([held (reverse (link-held new))])
            (link-held-set! new '())
            (for-each (lambda (record) (%record! chat new record)) held))
          (%save!)
          (%refresh-all! chat)
          (%changed! chat))
        (%chat-opening-set! chat task)
        (dynamic-wind
          void
          (lambda ()
            (restore
              (lambda ()
                (suspend
                  (lambda (resume)
                    (call-as-owner %self
                      (lambda ()
                        (%request! new '(("type" . "get_state"))
                          (lambda (data) (resume (lambda () #t)))
                          (lambda (message) (resume (lambda () (%refuse 'pi/client:restart! message)))))))))))
            (swap!))
          (lambda ()
            (unless (memq (task-state task) '(paused woken))
              (%chat-opening-set! chat #f)
              (unless swapped? (%end-link! new session-id "the restart was given up")))))))))

(define (stop! chat)
  (%check-chat 'pi/client:stop! chat)
  (%forget-run! chat)
  (when (memq chat %live-chats)
    (set! %live-chats (remq chat %live-chats))
    (%forget-turn! chat)
    (for-each timers:cancel! (%chat-timers chat))
    (let ([link (%chat-link chat)])
      (when link (%end-link! link (%chat-session-id chat) "the chat was stopped")))
    (%save!)
    (chat-changed chat)))

(define (chat-transcript chat)
  (%check-chat 'pi/client:chat-transcript chat)
  (%transcript chat))

(define (chat-activity chat)
  (%check-chat 'pi/client:chat-activity chat)
  (%chat-activity chat))

(define (chat-interrupted-at chat)
  (%check-chat 'pi/client:chat-interrupted-at chat)
  (let* ([t (%turn-of chat)] [ms (and t (%turn-cut-off t))])
    (and ms (ms->time ms))))

(define (said-values) (apply append (map (lambda (chat) (map %said-value (%chat-said chat))) %live-chats)))

;; Each as the words that Pi has and a list of what was given with them to
;; send! or follow-up!: of one thing where that is known.
(define (chat-queue chat)
  (%check-chat 'pi/client:chat-queue chat)
  (let-values ([(steering follow-ups) (%matched-queue chat (%chat-steering chat) (%chat-follow-ups chat))])
    (values (%values steering) (%values follow-ups))))

;; The subagents of this session's calls that wait for them, oldest first.
(define (chat-subagent-runs chat)
  (%check-chat 'pi/client:chat-subagent-runs chat)
  (let-values ([(ids tools) (hashtable-entries (%chat-tools chat))])
    (list-sort (lambda (a b)
                 (or (time<? (subagent-run-started a) (subagent-run-started b))
                     (and (time=? (subagent-run-started a) (subagent-run-started b)) (fx< (subagent-run-index a) (subagent-run-index b)))))
      (apply append (map (lambda (t) (map (lambda (run) (%settled-run t run)) (%tool-runs t))) (vector->list tools))))))

;;; Run sessions

;; A chat that no Pi runs, holding what a run's session file says: how
;; far the file was read, and how it was when it was.
(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields chat (mutable offset) (mutable stamp) (mutable busy?)))

(define %readings (make-weak-eq-hashtable))

;; Where each of those chats' readings is kept, to let it go.
(define %run-places (make-weak-eq-hashtable))

;; What is read of a session becomes its items on the main thread, which
;; this size keeps busy for about a quarter of a second; a longer one is
;; not read.
(define %most-run-bytes (* 8 1024 1024))

;; Of numbers alone, as equal? tells two times of one moment apart.
(define (%file-stamp path)
  (let ([t (file-modification-time path)])
    (list (call-with-port (open-file-input-port path) file-length) (time-second t) (time-nanosecond t))))

;; Where pi-subagents keeps the sessions of this session's runs: the folder
;; named after the session's file. #f where that cannot be told.
(define (%runs-folder chat)
  (let ([parent (%chat-session-file chat)])
    (and (string? parent) (fx> (string-length parent) 6)
         (string=? (substring parent (fx- (string-length parent) 6) (string-length parent)) ".jsonl")
         (substring parent 0 (fx- (string-length parent) 6)))))

(define (%path-parts path from)
  (let loop ([i from] [start from] [parts '()])
    (cond
      [(fx= i (string-length path)) (reverse (cons (substring path start i) parts))]
      [(char=? (string-ref path i) #\/) (loop (fx+ i 1) (fx+ i 1) (cons (substring path start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define (%no-way-out? at parts)
  (and (not (file-symbolic-link? at))
       (or (null? parts)
           (and (not (member (car parts) '("" "." "..")))
                (%no-way-out? (string-append at "/" (car parts)) (cdr parts))))))

;; An extension names the path, so it is read only under the runs' folder
;; with no link on the way, which could lead to any file of yours.
(define (%readable-run? chat path)
  (let ([folder (%runs-folder chat)])
    (and folder (string? path)
         (let ([n (string-length path)] [m (string-length folder)])
           (and (fx> n (fx+ m 7))
                (string=? (substring path 0 (fx+ m 1)) (string-append folder "/"))
                (string=? (substring path (fx- n 6) n) ".jsonl")
                (%no-way-out? folder (%path-parts path (fx+ m 1)))
                (file-regular? path)
                (<= (car (%file-stamp path)) %most-run-bytes))))))

(define (%run-held? reading) (hashtable-contains? %run-places (%reading-chat reading)))

(define (%forget-run! shown)
  (let ([place (hashtable-ref %run-places shown #f)])
    (when place
      (hashtable-delete! %run-places shown)
      (hashtable-delete! (car place) (cdr place)))))

(define (%take-run-entries! reading offset entries)
  (%reading-offset-set! reading offset)
  (unless (null? entries)
    (%apply-entries! (%reading-chat reading)
      (list (cons "entries" (list->vector entries)) (cons "leafId" (cdr (assoc "id" (car (last-pair entries)))))))))

(define (%read-run! chat reading path)
  (let ([stamp (%file-stamp path)])
    (unless (or (%reading-busy? reading) (equal? stamp (%reading-stamp reading)))
      (when (< (car stamp) (%reading-offset reading))
        (%forget-entries! (%reading-chat reading))
        (%reading-offset-set! reading 0))
      (%reading-busy?-set! reading #t)
      (%reading-stamp-set! reading stamp)
      (call-as-owner %self
        (lambda ()
          (jobs:start %entry-reader (cons path (%reading-offset reading))
            (lambda (read) (when (%run-held? reading) (%take-run-entries! reading (car read) (cdr read))))
            (lambda (ended)
              (%reading-busy?-set! reading #f)
              (cond
                [(condition? ended) (raise ended)]
                ;; A report that came during the read was passed over, and
                ;; it may have been the last.
                [(and (%run-held? reading) (%readable-run? chat path)) (%read-run! chat reading path)]))))))))

;; Where pi-subagents keeps the session of the run ID's subagent INDEX, or
;; #f where that cannot be told.
(define (run-session-file chat id index)
  (%check-chat 'pi/client:run-session-file chat)
  (let ([folder (%runs-folder chat)])
    (and folder (%plain-id? id) (string-append folder "/" id "/run-" (number->string index) "/session.jsonl"))))

;; The chat that shows the session file PATH of a run of CHAT's, read again
;; here when the file has changed, or #f when it is not one that is read. It
;; runs no Pi and writes nothing; stop! lets it go.
(define (run-chat chat path)
  (%check-chat 'pi/client:run-chat chat)
  (and (%readable-run? chat path)
       (let* ([paths (or (hashtable-ref %readings chat #f)
                         (let ([paths (make-hashtable string-hash string=?)])
                           (hashtable-set! %readings chat paths)
                           paths))]
              [reading (or (hashtable-ref paths path #f)
                           (let* ([shown (make-chat (%chat-directory chat) path (%chat-access chat))]
                                  [reading (%make-reading shown 0 #f #f)])
                             (%chat-activity-set! shown (activity idle))
                             (hashtable-set! paths path reading)
                             (hashtable-set! %run-places shown (cons paths path))
                             reading))])
         (%read-run! chat reading path)
         (%reading-chat reading))))

(define (chat-statuses chat)
  (%check-chat 'pi/client:chat-statuses chat)
  (%chat-statuses chat))

(define (chat-widgets chat)
  (%check-chat 'pi/client:chat-widgets chat)
  (filter %drawn? (%chat-widgets chat)))

(define (chat-data chat name)
  (%check-chat 'pi/client:chat-data chat)
  (unless (string? name)
    (assertion-violation 'pi/client:chat-data "not a string" name))
  (let ([d (find (lambda (d) (string=? (%datum-name d) name))
                 (apply append (map %widget-data (reverse (%chat-widgets chat)))))])
    (and d (%datum-value d))))

;; A message Pi has not saved yet has no entry.
(define (item-time chat item)
  (%check-chat 'pi/client:item-time chat)
  (unless (%item? item)
    (assertion-violation 'pi/client:item-time "not an item of a transcript" item))
  (let* ([entry (and (item-entry-id item) (hashtable-ref (%chat-entries chat) (item-entry-id item) #f))]
         [text (and entry (ref entry "timestamp"))]
         [at (and (string? text) (rfc3339->instant text))])
    (and at (instant->time-utc at))))

(define (chat-model chat)
  (%check-chat 'pi/client:chat-model chat)
  (%chat-model chat))

(define (chat-thinking-level chat)
  (%check-chat 'pi/client:chat-thinking-level chat)
  (%chat-thinking-level chat))

(define (chat-session-id chat)
  (%check-chat 'pi/client:chat-session-id chat)
  (%chat-session-id chat))

(define (chat-session-file chat)
  (%check-chat 'pi/client:chat-session-file chat)
  (%chat-session-file chat))

(define (chat-session-name chat)
  (%check-chat 'pi/client:chat-session-name chat)
  (%chat-session-name chat))

(define (chat-auto-compaction? chat)
  (%check-chat 'pi/client:chat-auto-compaction? chat)
  (%chat-auto-compaction? chat))

(define (chat-usage chat)
  (%check-chat 'pi/client:chat-usage chat)
  (%chat-usage chat))

(define (chat-commands chat)
  (%check-chat 'pi/client:chat-commands chat)
  (%chat-commands chat))

(define (chat-dialogs chat)
  (%check-chat 'pi/client:chat-dialogs chat)
  (%chat-dialogs chat))

(define (dialog-deadline d)
  (%check-dialog 'pi/client:dialog-deadline d)
  (and (%dialog-timeout d) (ms->time (+ (%dialog-arrived d) (%dialog-timeout d)))))

(define (%respond! who chat d obj)
  (%check-chat who chat)
  (%check-dialog who d)
  (when (memq d (%chat-dialogs chat))
    (%chat-dialogs-set! chat (remq d (%chat-dialogs chat)))
    (%chat-answered-set! chat (cons (dialog-id d) (%chat-answered chat)))
    (let ([link (%chat-link chat)])
      (when (and link (not (link-ended? link)))
        (%send-json! link (append (list '("type" . "extension_ui_response") (cons "id" (dialog-id d))) obj))))
    (%save!)
    (%changed! chat)))

(define (answer! chat d value)
  (%check-dialog 'pi/client:answer! d)
  (if (eq? (dialog-method d) (method confirm))
      (unless (boolean? value)
        (assertion-violation 'pi/client:answer! "not a boolean" value))
      (unless (string? value)
        (assertion-violation 'pi/client:answer! "not a string" value)))
  (%respond! 'pi/client:answer! chat d (if (boolean? value) (list (cons "confirmed" value)) (list (cons "value" value)))))

(define (cancel! chat d)
  (%respond! 'pi/client:cancel! chat d '(("cancelled" . #t))))

(define (%image? v) (and (pair? v) (string? (car v)) (string? (cdr v))))

(define (%image-block image) (list '("type" . "image") (cons "data" (cdr image)) (cons "mimeType" (car image))))

(define (%prompt! who chat text images value kind)
  (%check-chat who chat)
  (unless (string? text)
    (assertion-violation who "not a string" text))
  (unless (and (list? images) (for-all %image? images))
    (assertion-violation who "not a list of images, each its media type and its base64" images))
  (let* ([said (%make-said kind text value)]
         [data (begin
                 (%set-said! chat (append (%chat-said chat) (list said)))
                 (guard (c [(refused? c) (%set-said! chat (remq said (%chat-said chat))) (raise c)]
                           ;; Pi may take what nobody waits for any more.
                           [(cancelled? c) (vector-set! said 3 #t) (raise c)])
                   (%call chat who
                     (append (list '("type" . "prompt") (cons "message" text) (cons "streamingBehavior" (if (eq? kind 'steer) "steer" "followUp")))
                             (if (null? images) '() (list (cons "images" (list->vector (map %image-block images)))))))))])
    (cond
      [(equal? (ref data "disposition") "queued") (vector-set! said 3 #t) (%save!)]
      [else (%set-said! chat (remq said (%chat-said chat)))])
    ;; A command Pi handles itself starts no run, so no settle follows to
    ;; read what it added to the session.
    (let ([handled? (equal? (ref data "disposition") "handled")])
      (when handled?
        (%refresh-entries! chat)
        (%refresh-state! chat))
      (not handled?))))

;; Pi takes the nearest level it has for one the model lacks, and says
;; nothing.
(define (choose! chat model level)
  "Pauses until CHAT is set to MODEL, a pair of a provider and an id, and to LEVEL of thinking, each #f for Pi's own. Raises where Pi has no such model or the model no such level."
  (%check-chat 'pi/client:choose! chat)
  (when model (set-model! chat (car model) (cdr model)))
  (when level
    (let ([levels (thinking-levels chat)])
      (unless (member level levels)
        (%refuse 'pi/client:choose!
          (format "~a has no level of thinking ~s; it has ~a" (if model (string-append (car model) "/" (cdr model)) "Pi's model") level
            (if (null? levels) "none" (format "~{~a~^, ~}" levels)))))
      (set-thinking-level! chat level)))
  (let* ([state (%call chat 'pi/client:choose! '(("type" . "get_state")))] [now (%model-of (ref state "model"))])
    (when (and model (not (and now (string=? (model-provider now) (car model)) (string=? (model-id now) (cdr model)))))
      (%refuse 'pi/client:choose! (format "Pi did not take the model ~a/~a" (car model) (cdr model))))
    (when (and level (not (equal? level (ref state "thinkingLevel"))))
      (%refuse 'pi/client:choose! (format "Pi did not take the level of thinking ~a" level)))))

;; VALUE is plain data, by which chat-queue tells of what waits in Pi's
;; queue. Returns #f when Pi handled TEXT itself, so that no turn follows,
;; as follow-up! does.
(define send!
  (case-lambda
    [(chat text) (send! chat text '() text)]
    [(chat text images value) (%prompt! 'pi/client:send! chat text images value 'steer)]))

(define follow-up!
  (case-lambda
    [(chat text) (follow-up! chat text '() text)]
    [(chat text images value) (%prompt! 'pi/client:follow-up! chat text images value 'follow-up)]))

(define (%strings v) (if (vector? v) (filter string? (vector->list v)) '()))

(define (take-queue! chat)
  (%check-chat 'pi/client:take-queue! chat)
  (%clear-queue! chat 'pi/client:take-queue!))

(define (abort! chat)
  (%check-chat 'pi/client:abort! chat)
  (%stop-shell! chat)
  (let ([queued (%clear-queue! chat 'pi/client:abort!)])
    (%call chat 'pi/client:abort! '(("type" . "abort")))
    queued))

;;; What was said and is not read yet

;; Pi tells of its queue, and gives it back, as words alone, which may be
;; others than were sent: it expands commands. So what is sent is kept here
;; until it has left the queue: each a kind, its words, what the caller
;; calls it, and whether Pi has said that it took it.
(define (%make-said kind text value) (vector kind text value #f))

(define (%said-kind s) (vector-ref s 0))
(define (%said-text s) (vector-ref s 1))
(define (%said-value s) (vector-ref s 2))
(define (%said-taken? s) (vector-ref s 3))

(define (%set-said! chat said)
  (%chat-said-set! chat said)
  (%save!))

;; Pi reads its queue from the front, so the newest of the same words are
;; those that wait. Gives for each of TEXTS what may have been said as it,
;; one for one where that can be told, and else all of it with the first.
(define (%matched texts said)
  (let loop ([texts (reverse texts)] [said (reverse said)] [found '()])
    (if (null? texts)
        (let* ([unknown (filter (lambda (f) (not (cdr f))) found)] [left (filter %said-taken? (reverse said))] [each? (fx= (length unknown) (length left))])
          (let place ([found found] [left left] [placed '()])
            (cond
              [(null? found) (reverse placed)]
              [(cdr (car found)) (place (cdr found) left (cons (cons (caar found) (list (cdar found))) placed))]
              [(null? left) (place (cdr found) left (cons (list (caar found)) placed))]
              [each? (place (cdr found) (cdr left) (cons (list (caar found) (car left)) placed))]
              [else (place (cdr found) '() (cons (cons (caar found) left) placed))])))
        (let ([s (find (lambda (s) (string=? (%said-text s) (car texts))) said)])
          (loop (cdr texts) (remq s said) (cons (cons (car texts) s) found))))))

(define (%matched-queue chat steering follow-ups)
  (define (of kind texts) (%matched texts (filter (lambda (s) (eq? (%said-kind s) kind)) (%chat-said chat))))
  (values (of 'steer steering) (of 'follow-up follow-ups)))

(define (%values entries) (map (lambda (e) (cons (car e) (map %said-value (cdr e)))) entries))

(define (%prune-said! chat)
  (unless (%chat-clearing? chat)
    (let-values ([(steering follow-ups) (%matched-queue chat (%chat-steering chat) (%chat-follow-ups chat))])
      (let* ([waiting (apply append (map cdr (append steering follow-ups)))]
             [said (filter (lambda (s) (or (memq s waiting) (not (%said-taken? s)))) (%chat-said chat))])
        (unless (fx= (length said) (length (%chat-said chat))) (%set-said! chat said))))))

;; Pi tells that its queue is empty before it answers with what was in it.
(define (%clear-queue! chat who)
  (%chat-clearing?-set! chat #t)
  (guard (c [#t (%chat-clearing?-set! chat #f) (raise c)])
    (let ([data (%call chat who '(("type" . "clear_queue")))])
      (let-values ([(steering follow-ups) (%matched-queue chat (%strings (ref data "steering")) (%strings (ref data "followUp")))])
        (%chat-clearing?-set! chat #f)
        (%set-said! chat (remp %said-taken? (%chat-said chat)))
        (%values (append steering follow-ups))))))

;; What an ended Pi had not read; what it had not taken is refused to
;; whoever sent it.
(define (%return-queue! chat)
  (let-values ([(steering follow-ups) (%matched-queue chat (%chat-steering chat) (%chat-follow-ups chat))])
    (let ([left (remp (lambda (e) (and (pair? (cdr e)) (not (exists %said-taken? (cdr e))))) (append steering follow-ups))])
      (%chat-steering-set! chat '())
      (%chat-follow-ups-set! chat '())
      (%set-said! chat (remp %said-taken? (%chat-said chat)))
      (unless (null? left) (queue-returned chat (%values left))))))

;;; Shell commands of the user's

(define %head-kept 10000)

(define %tail-kept 30000)

;; What a command has written so far, its middle let go as it comes: a
;; command may write gigabytes.
(define-record-type (%output %make-output %output?)
  (sealed #t)
  (fields (mutable head) (mutable tail) (mutable tail-size) (mutable size))
  (protocol (lambda (new) (lambda () (new "" '() 0 0)))))

(define (%tail-text o)
  (let* ([text (apply string-append (reverse (%output-tail o)))] [n (string-length text)])
    (substring text (fxmax 0 (fx- n %tail-kept)) n)))

(define (%add-output! o text)
  (let* ([n (string-length text)] [room (fxmin n (fx- %head-kept (string-length (%output-head o))))])
    (%output-size-set! o (+ (%output-size o) n))
    (when (fx> room 0) (%output-head-set! o (string-append (%output-head o) (substring text 0 room))))
    (when (fx< room n)
      (%output-tail-set! o (cons (substring text room n) (%output-tail o)))
      (%output-tail-size-set! o (fx+ (%output-tail-size o) (fx- n room)))
      (when (fx> (%output-tail-size o) (fx* 4 %tail-kept))
        (let ([tail (%tail-text o)])
          (%output-tail-set! o (list tail))
          (%output-tail-size-set! o (string-length tail)))))))

(define (%output-text o)
  (let* ([tail (%tail-text o)] [left-out (- (%output-size o) (string-length (%output-head o)) (string-length tail))])
    (if (> left-out 0)
        (string-append (%output-head o) (format "\n[~a characters are left out here]\n" left-out) tail)
        (string-append (%output-head o) tail))))

;; Pi keeps the end of a long output, and may write all of it to a file.
(define (%kept-output-text m)
  (let ([output (or (ref m "output") "")] [path (ref m "fullOutputPath")])
    (cond
      [(not (eq? (ref m "truncated") #t)) output]
      [path (string-append output "\n[Pi kept the end alone; all of it is in " path "]")]
      [else (string-append output "\n[Pi kept the end alone]")])))

(define (%shell-message command told?)
  (append (list '("role" . "bashExecution") (cons "command" command)) (if told? '() '(("excludeFromContext" . #t)))))

(define (%shell-changed! chat)
  (%query-on-exit! chat)
  (%save!)
  (%changed! chat))

(define (%begin-shell! chat command told?)
  (let ([l (%start-live! chat (%shell-message command told?))])
    (live-parts-set! l (%make-output))
    (%shell-changed! chat)))

(define (%end-shell! chat l fields)
  (live-message-set! l (append fields (live-message l)))
  (live-ended?-set! l #t)
  (%shell-changed! chat))

;; Whoever asked: a command goes on when Tuna restarts, and one that has
;; begun is never refused, or it would come back to the prompt and run
;; again.
(define (%shell-answered! chat response)
  (let ([l (%running-shell chat)])
    (when l
      (cond
        [(eq? (ref response "success") #t)
         (%end-shell! chat l (let ([data (ref response "data")]) (if (pair? data) data '())))
         (%refresh-entries! chat)]
        [else
         (%chat-live-set! chat (remq l (%chat-live chat)))
         (%notice! chat 'error (format "Pi did not run ~a: ~a" (ref (live-message l) "command") (or (ref response "error") "it gave no reason")))
         (%shell-changed! chat)]))))

(define (%cut-off-shell! chat)
  (let ([l (%running-shell chat)])
    (when l
      (%end-shell! chat l (list (cons "output" (%output-text (live-parts l))) '("cancelled" . #t)))
      (%notice! chat 'warning (format "~a was running, and ended with Pi" (ref (live-message l) "command"))))))

(define (%stopping? l) (eq? (ref (live-message l) "stopping") #t))

;; Pi is told whether or not a command is known of here: one may run from
;; before a restart. What it wrote before it stopped may take long to
;; read, and is of no more use.
(define (%stop-shell! chat)
  (let ([link (%chat-link chat)] [l (%running-shell chat)])
    (when (and link (not (link-ended? link)))
      (%request! link '(("type" . "abort_bash")) (lambda (data) (void)) (lambda (message) (void))))
    (when (and l (not (%stopping? l)))
      (live-message-set! l (cons '("stopping" . #t) (live-message l)))
      (%changed! chat))))

(define (stop-shell! chat)
  (%check-chat 'pi/client:stop-shell! chat)
  (%stop-shell! chat))

(define (shell-running chat)
  (%check-chat 'pi/client:shell-running chat)
  (let ([l (%running-shell chat)]) (and l (ref (live-message l) "command"))))

(define (run-shell! chat command told?)
  (define who 'pi/client:run-shell!)
  (%check-chat who chat)
  (unless (and (string? command) (fx> (string-length command) 0))
    (assertion-violation who "not a command" command))
  (when (%running-shell chat) (%refuse who "a shell command is running already; C-c C-k stops it"))
  (let ([link (%chat-link chat)])
    (when (or (not link) (link-ended? link)) (%refuse who "the chat has no Pi"))
    (%begin-shell! chat command told?)
    (%send-json! link (append (list (cons "id" (next-request-id)) '("type" . "bash") (cons "command" command)) (if told? '() '(("excludeFromContext" . #t)))))))

;;; The session's tree

(define %bookkeeping-texts
  (list
    (cons "model_change" (lambda (e) (string-append "model: " (or (ref e "modelId") ""))))
    (cons "thinking_level_change" (lambda (e) (string-append "thinking: " (or (ref e "thinkingLevel") ""))))
    (cons "label" (lambda (e) (if (ref e "label") (string-append "label: " (ref e "label")) "label removed")))
    (cons "session_info" (lambda (e) (string-append "name: " (or (ref e "name") ""))))
    (cons "custom" (lambda (e) (or (ref e "customType") "custom")))))

(define (%entry-time e)
  (let* ([text (ref e "timestamp")] [at (and (string? text) (rfc3339->instant text))])
    (and at (instant->time-utc at))))

(define (%beginning text) (if (fx> (string-length text) 400) (substring text 0 400) text))

;; Entries never change, so what each says is found once: a long session
;; has thousands.
(define %described (make-weak-eq-hashtable))

(define (%described-entry e calls)
  (or (hashtable-ref %described e #f)
      (let ([d (%describe-entry e calls)]) (hashtable-set! %described e d) d)))

(define (%describe-entry e calls)
  (let ([type (ref e "type")] [m (ref e "message")])
    (define (made kind text call stop) (%make-entry (ref e "id") (ref e "parentId") kind (%beginning text) call stop (%entry-time e) #f #f))
    (define (plain kind text) (made kind (or text "") #f #f))
    (define (bookkeeping) (plain (entry-kind other) (let ([text (assoc type %bookkeeping-texts)]) (if text ((cdr text) e) type))))
    (cond
      [(equal? type "message")
       (let ([role (ref m "role")])
         (cond
           [(equal? role "user") (plain (entry-kind message) (text-of (ref m "content")))]
           [(equal? role "assistant") (made (entry-kind reply) (text-of (ref m "content")) #f (%stop-of (ref m "stopReason")))]
           [(equal? role "toolResult")
            (made (entry-kind tool) (or (ref m "toolName") "") (hashtable-ref calls (or (ref m "toolCallId") "") #f) #f)]
           [(equal? role "bashExecution") (plain (entry-kind shell-command) (ref m "command"))]
           [else (plain (entry-kind other) role)]))]
      [(equal? type "custom_message") (plain (entry-kind extension-message) (text-of (ref e "content")))]
      [(equal? type "compaction") (plain (entry-kind compaction) (ref e "summary"))]
      [(equal? type "branch_summary") (plain (entry-kind branch-summary) (ref e "summary"))]
      [else (bookkeeping)])))

(define (%note-calls! calls e)
  (let* ([m (ref e "message")] [content (and (equal? (ref m "role") "assistant") (ref m "content"))])
    (when (vector? content)
      (vector-for-each
        (lambda (b)
          (when (and (equal? (ref b "type") "toolCall") (ref b "id"))
            (hashtable-set! calls (ref b "id")
              (%make-tool-call (ref b "id") (or (ref b "name") "") (or (ref b "arguments") '()) (tool-state done) "" '() #f))))
        content))))

(define (%check-entry-id who v)
  (unless (string? v) (assertion-violation who "not an entry id" v)))

(define (%read-entries! who chat)
  (when (%opening? chat) (join-task (%chat-opening chat)))
  (let ([link (%chat-link chat)])
    (cond
      [(and link (not (link-ended? link))) (%read-entries-of-running! who chat)]
      [(null? (%chat-entry-ids chat)) (%refuse who "Pi does not run, so the conversation cannot be read")])))

(define (%read-entries-of-running! who chat)
  (let* ([asked (%entries-position chat)] [data (%call chat who (%entries-request chat))])
    (cond
      [(not (equal? asked (%entries-position chat))) (%read-entries! who chat)]
      [(not (%entries-known? chat data)) (%apply-entries! chat data)])))

(define (%entries-known? chat data)
  (and (equal? (ref data "entries") '#()) (equal? (ref data "leafId") (%chat-leaf chat))
       (not (exists live-ended? (%chat-live chat)))))

(define (chat-tree chat)
  (%check-chat 'pi/client:chat-tree chat)
  (%read-entries! 'pi/client:chat-tree chat)
  (let ([table (%chat-entries chat)] [labels (make-hashtable string-hash string=?)] [calls (make-hashtable string-hash string=?)])
    (let ([entries (map (lambda (id) (hashtable-ref table id #f)) (reverse (%chat-entry-ids chat)))])
      (for-each
        (lambda (e)
          (when (and (equal? (ref e "type") "label") (ref e "targetId"))
            (hashtable-set! labels (ref e "targetId") (and (ref e "label") e))))
        entries)
      (values
        (map (lambda (e)
               (%note-calls! calls e)
               (let* ([d (%described-entry e calls)] [label (hashtable-ref labels (entry-id d) #f)])
                 (if label
                     (%make-entry (entry-id d) (entry-parent d) (entry-kind-of d) (entry-text d) (entry-call d) (entry-stop d) (entry-time d)
                                  (ref label "label") (%entry-time label))
                     d)))
             entries)
        (%chat-leaf chat)))))

(define (branch-transcript chat id)
  (%check-chat 'pi/client:branch-transcript chat)
  (%check-entry-id 'pi/client:branch-transcript id)
  (unless (hashtable-contains? (%chat-entries chat) id) (%read-entries! 'pi/client:branch-transcript chat))
  (unless (hashtable-contains? (%chat-entries chat) id) (%refuse 'pi/client:branch-transcript "the session has no such place"))
  (let ([branch (%branch chat id)])
    (vector->list (%with-same-items chat (%entry-items chat branch (%results-in branch))))))

;; A Pi that an earlier Tuna started runs without the extension, and would
;; send the command to the model as words.
(define %without-extension (make-weak-eq-hashtable))

(define (tree-needs-restart? chat)
  (%check-chat 'pi/client:tree-needs-restart? chat)
  (hashtable-contains? %without-extension (%chat-link chat)))

(define %in-tree-command (make-weak-eq-hashtable))

;; A failure names no command, so one runs at a time.
(define (%run-tree-command! who chat request)
  (when (hashtable-contains? %in-tree-command chat) (%refuse who "it is moving or labelling already"))
  (hashtable-set! %in-tree-command chat #t)
  (guard (c [#t (hashtable-delete! %in-tree-command chat) (raise c)])
    (%tree-command! who chat request)
    (hashtable-delete! %in-tree-command chat)))

(define (%tree-command! who chat request)
  (let ([commands (ref (%call chat who '(("type" . "get_commands"))) "commands")])
    (unless (and (vector? commands) (exists %tree-command? (vector->list commands)))
      (hashtable-set! %without-extension (%chat-link chat) #t)
      (%changed! chat)
      (%refuse who "this Pi runs without Tuna's extension, which moves and labels")))
  (%chat-tree-failure-set! chat #f)
  (%call chat who (list '("type" . "prompt") (cons "message" (string-append "/" %tree-command " " (json->string request)))))
  (let ([failure (%chat-tree-failure chat)])
    (when failure (%refuse who failure)))
  (%read-entries! who chat))

;; Pi goes to the place before a message of yours, and after any other
;; entry. A move that no message follows is noted in the session. While a
;; summary is made Pi says that it compacts, and tells of no end.
(define (move! chat id from summary alone?)
  (%check-chat 'pi/client:move! chat)
  (%check-entry-id 'pi/client:move! id)
  (unless (or (not from) (string? from)) (assertion-violation 'pi/client:move! "neither an entry id nor #f" from))
  (unless (or (boolean? summary) (string? summary)) (assertion-violation 'pi/client:move! "neither a boolean nor instructions" summary))
  (when summary (%set-activity! chat (activity compacting)))
  (guard (c [#t (when summary (%refresh-state! chat)) (raise c)])
    (%run-tree-command! 'pi/client:move! chat
      (append (list '("action" . "move") (cons "id" id) (cons "from" (or from 'null)) (cons "summarize" (and summary #t))
                    (cons "note" (and alone? (not summary))))
              (if (string? summary) (list (cons "instructions" summary)) '()))))
  (when summary (%refresh-state! chat)))

(define (label! chat id text)
  (%check-chat 'pi/client:label! chat)
  (%check-entry-id 'pi/client:label! id)
  (unless (or (not text) (string? text)) (assertion-violation 'pi/client:label! "neither a string nor #f" text))
  (%run-tree-command! 'pi/client:label! chat
    (list '("action" . "label") (cons "id" id) (cons "label" (or text 'null)))))

(define (%after-session-change! chat)
  (hashtable-clear! (%chat-tools chat))
  (%chat-live-set! chat '())
  (%chat-notices-set! chat '())
  (%chat-items-set! chat '#())
  (%query-on-exit! chat)
  (%refresh-all! chat)
  (%changed! chat))

(define (new-session! chat)
  (%check-chat 'pi/client:new-session! chat)
  (%call chat 'pi/client:new-session! '(("type" . "new_session")))
  (%after-session-change! chat))

(define (switch-session! chat file)
  (%check-chat 'pi/client:switch-session! chat)
  (unless (string? file)
    (assertion-violation 'pi/client:switch-session! "not a string" file))
  (%call chat 'pi/client:switch-session! (list '("type" . "switch_session") (cons "sessionPath" file)))
  (%after-session-change! chat))

(define (fork-messages chat)
  (%check-chat 'pi/client:fork-messages chat)
  (let ([messages (ref (%call chat 'pi/client:fork-messages '(("type" . "get_fork_messages"))) "messages")])
    (if (vector? messages)
        (map (lambda (m) (cons (or (ref m "entryId") "") (or (ref m "text") ""))) (vector->list messages))
        '())))

(define (entry-images chat entry-id)
  (%check-chat 'pi/client:entry-images chat)
  (%check-entry-id 'pi/client:entry-images entry-id)
  (%images-in (ref (ref (hashtable-ref (%chat-entries chat) entry-id #f) "message") "content")))

(define (fork! chat entry-id)
  (%check-chat 'pi/client:fork! chat)
  (unless (string? entry-id)
    (assertion-violation 'pi/client:fork! "not an entry id" entry-id))
  (let ([data (%call chat 'pi/client:fork! (list '("type" . "fork") (cons "entryId" entry-id)))])
    (%after-session-change! chat)
    (or (ref data "text") "")))

(define (clone! chat)
  (%check-chat 'pi/client:clone! chat)
  (%call chat 'pi/client:clone! '(("type" . "clone")))
  (%after-session-change! chat))

(define (set-session-name! chat name)
  (%check-chat 'pi/client:set-session-name! chat)
  (unless (string? name)
    (assertion-violation 'pi/client:set-session-name! "not a string" name))
  (%call chat 'pi/client:set-session-name! (list '("type" . "set_session_name") (cons "name" name)))
  (%chat-session-name-set! chat name)
  (%changed! chat))

(define compact!
  (case-lambda
    [(chat) (compact! chat #f)]
    [(chat instructions)
     (%check-chat 'pi/client:compact! chat)
     (unless (or (not instructions) (string? instructions))
       (assertion-violation 'pi/client:compact! "not a string" instructions))
     (%call chat 'pi/client:compact!
       (if (and instructions (not (string=? instructions "")))
           (list '("type" . "compact") (cons "customInstructions" instructions))
           '(("type" . "compact"))))
     (%refresh-entries! chat)
     (%refresh-stats! chat)
     (void)]))

(define (set-auto-compaction! chat on?)
  (%check-chat 'pi/client:set-auto-compaction! chat)
  (%call chat 'pi/client:set-auto-compaction! (list '("type" . "set_auto_compaction") (cons "enabled" (and on? #t))))
  (%chat-auto-compaction?-set! chat (and on? #t))
  (%changed! chat))

(define (models chat)
  (%check-chat 'pi/client:models chat)
  (let ([ms (ref (%call chat 'pi/client:models '(("type" . "get_available_models"))) "models")])
    (if (vector? ms) (filter values (map %model-of (vector->list ms))) '())))

;; Pi tells its models only once it runs, so one runs for a moment that
;; keeps no session and is among no chats. A model has levels of thinking
;; of its own, which Pi tells of the one it is set to.
(define (offered directory model)
  "Pauses while a Pi in DIRECTORY tells its models, the one it takes itself, the levels of thinking of MODEL, a pair of a provider and an id, or of its own for #f, and the level it takes itself."
  (%check-directory 'pi/client:offered directory)
  (when %version-refusal (error 'pi/client:offered %version-refusal))
  (%check-here 'pi/client:offered directory)
  (let* ([directory (files:expanded-path directory)] [chat (make-chat directory (make-session-id) (access full))]
         [link (%launch-with chat '("--no-session")
                 (processes:options [directory directory] [separate-stderr #t] [query-on-exit #f]))])
    (define (ask type . more) (%call chat 'pi/client:offered (cons (cons "type" type) more)))
    (define (end!) (unless (link-ended? link) (%end-link! link (%chat-session-id chat) "it has told what it offers")))
    (%chat-link-set! chat link)
    (guard (c [#t (end!) (raise c)])
      (let* ([state (ask "get_state")] [all (models chat)]
             [own (%model-of (ref state "model"))])
        (when model (ask "set_model" (cons "provider" (car model)) (cons "modelId" (cdr model))))
        (let* ([levels (thinking-levels chat)] [level (ref (ask "get_state") "thinkingLevel")])
          (end!)
          (values all own levels level))))))

(define (set-model! chat provider id)
  (%check-chat 'pi/client:set-model! chat)
  (unless (and (string? provider) (string? id))
    (assertion-violation 'pi/client:set-model! "not a provider and a model's id" provider id))
  (let ([told (%model-of (%call chat 'pi/client:set-model! (list '("type" . "set_model") (cons "provider" provider) (cons "modelId" id))))])
    (when told (%chat-model-set! chat told)))
  (%refresh-state! chat)
  (%changed! chat))

(define (thinking-levels chat)
  (%check-chat 'pi/client:thinking-levels chat)
  (let ([levels (ref (%call chat 'pi/client:thinking-levels '(("type" . "get_available_thinking_levels"))) "levels")])
    (if (vector? levels) (filter string? (vector->list levels)) '())))

(define (set-thinking-level! chat level)
  (%check-chat 'pi/client:set-thinking-level! chat)
  (unless (string? level)
    (assertion-violation 'pi/client:set-thinking-level! "not a string" level))
  (%call chat 'pi/client:set-thinking-level! (list '("type" . "set_thinking_level") (cons "level" level)))
  (%chat-thinking-level-set! chat level)
  (%changed! chat))

(define export-html!
  (case-lambda
    [(chat) (export-html! chat #f)]
    [(chat path)
     (%check-chat 'pi/client:export-html! chat)
     (unless (or (not path) (string? path))
       (assertion-violation 'pi/client:export-html! "not a string" path))
     (or (ref (%call chat 'pi/client:export-html!
                (if path (list '("type" . "export_html") (cons "outputPath" path)) '(("type" . "export_html"))))
              "path")
         "")]))

(define (last-reply chat)
  (%check-chat 'pi/client:last-reply chat)
  (let ([text (ref (%call chat 'pi/client:last-reply '(("type" . "get_last_assistant_text"))) "text")])
    (and (string? text) text)))

(define (%agent-folder)
  (let ([dir (getenv "PI_CODING_AGENT_DIR")])
    (cond
      [(and dir (not (string=? dir ""))) dir]
      [else (string-append (or (getenv "HOME") "") "/.pi/agent")])))

(define (%session-folder directory)
  (let* ([d (let loop ([d directory])
              (if (and (fx> (string-length d) 1) (char=? (string-ref d (fx- (string-length d) 1)) #\/))
                  (loop (substring d 0 (fx- (string-length d) 1)))
                  d))]
         [d (substring d 1 (string-length d))])
    (string-append (%agent-folder) "/sessions/--"
                   (list->string (map (lambda (c) (if (memv c '(#\/ #\\ #\:)) #\- c)) (string->list d)))
                   "--")))

(define (sessions directory)
  (%check-directory 'pi/client:sessions directory)
  (%check-here 'pi/client:sessions directory)
  (let ([found
         (suspend
           (lambda (resume)
             (call-as-owner %self
               (lambda ()
                 (let ([result '()])
                   (jobs:start %session-lister (%session-folder directory)
                     (lambda (v) (set! result v))
                     (lambda (ended) (resume (lambda () (if (condition? ended) (raise ended) result))))))))))])
    (sort (lambda (a b) (time>? (session-modified a) (session-modified b)))
          (map (lambda (v)
                 (%make-session (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) (vector-ref v 3) (vector-ref v 4)
                                (make-time 'time-utc (cdr (vector-ref v 5)) (car (vector-ref v 5)))))
               found))))

(define (%command-changed option value)
  (when (eq? option command)
    (spawn-task (lambda (restore) (%check-version!)))))

(hooks:add! options:changed %command-changed)

(spawn-task (lambda (restore) (%check-version!)))

(for-each %reopen! (%chats))
(on-exit %save!)
