#!tuna
(plugin undo-log)
(import (buffers) (files) (undo) (jobs) (undo-log disk) (undo-log writer) (ask) (hooks) (options) (scopes) (saved) (plugins)
        (only (host) host-real-path))

(define %self (current-owner))

;; Each folder is named as given and by its real path, which a visited
;; file's path is: on macOS /tmp is a link to /private/tmp, and TMPDIR is
;; under /var, a link to /private/var. Found once, so a visit asks the
;; disk nothing more.
(define %temporary-folders
  (let ([as-folder (lambda (path)
                     (if (char=? (string-ref path (fx- (string-length path) 1)) #\/) path (string-append path "/")))])
    (fold-right
      (lambda (folder folders)
        (if (and folder (fx> (string-length folder) 0) (file-directory? folder))
            (let ([real (host-real-path folder)])
              (cons (as-folder folder) (if real (cons (as-folder real) folders) folders)))
            folders))
      '()
      (list (getenv "TMPDIR") "/tmp" "/dev/shm"))))

(options:define-option keep-log?
  (lambda (path)
    (not (exists (lambda (folder)
                   (let ([n (string-length folder)])
                     (and (fx>= (string-length path) n) (string=? (substring path 0 n) folder))))
                 %temporary-folders)))
  procedure?
  "Called with a file's path; a file buffer keeps a log only when it returns true, by default for no file in a temporary folder: TMPDIR, /tmp or /dev/shm.")

;; Saved data is kept by the plugin's source, so a fork names a folder of
;; its own and never reads the original's logs.
(saved:define-saved %log-folder "" string? files:portable-path files:expanded-path)

;; #f for text the format cannot hold.
(jobs:define-worker (%fingerprinter input emit)
  (import (files disk))
  (emit (guard (c [#t #f]) (bytes-fingerprint (encode-document (car input) (cdr input))))))

(module %internals
  (read-with-log note-visit! note-write! note-saved! note-reverted! note-killed! note-silent-edit! note-rename! flush-logs! logged?
   attach-open-buffers start-writer! stop! ensure-log-folder!)

  (define (without-cancels thunk)
    (let ([result #f])
      (dynamic-wind (lambda () (set! result (thunk))) void void)
      result))

  ;; A save waits for the batch's end before it names a state, since the
  ;; state saved is undo's to tell once the batch's edits are in.
  (define-record-type entry
    (sealed #t)
    (fields buffer (mutable path) (mutable file) (mutable saves) (mutable written?) (mutable whole?)
            (mutable ready?) (mutable save) (mutable queued)))

  (define logs (make-weak-eq-hashtable))

  ;; A buffer whose log could not be read keeps none for the session, so
  ;; the edits that log may hold are never written over.
  (define unreadable-logs (make-weak-eq-hashtable))

  (define (unreadable-log! b path)
    (eq-hashtable-delete! logs b)
    (eq-hashtable-set! unreadable-logs b path))

  (define (entry-of b)
    (let ([entry (eq-hashtable-ref logs b #f)])
      (and entry (entry-ready? entry) entry)))

  ;; A silent edit that changes tokens is in no record, and undo moves
  ;; the saved state past it, so the saved file no longer fits the log and
  ;; its unsaved edits cannot be rebuilt. One that changes none leaves
  ;; undo's history, and the log still rebuilds the tokens.
  (define silenced (make-weak-eq-hashtable))

  (define (note-silent-edit! b e)
    (when (and (buffers:edit-silent? e) (buffers:edit-moves? e) (eq-hashtable-contains? logs b))
      (eq-hashtable-set! silenced b (list #t))))

  ;; A log rebuilds unsaved edits from a saved state, so a history with
  ;; none, as after undo:forget! or a group larger than the limit, or
  ;; whose saved state the log has no record of, as for edits made while
  ;; the buffer kept no log, has edits no log can bring back.
  (define (logged? b)
    (let ([entry (entry-of b)])
      (and entry (equal? (logged-path b) (entry-path entry))
           (not (eq-hashtable-contains? silenced b))
           (not (eq? (entry-whole? entry) #t))
           (not (undo-log/writer:failed? writer (entry-file entry)))
           (let ([saved (cadr (undo:history b))])
             (and saved (or (assv saved (entry-saves entry)) (entry-save entry)) #t)))))

  (define (keeps-log? path)
    (guard (c [(not (cancelled? c)) (report c) #f])
      (and ((keep-log?) path) #t)))

  (define (log-name path)
    (let ([path (files:portable-path path)])
      (string-append (%log-folder) (if (and (fx> (string-length path) 0) (char=? (string-ref path 0) #\/)) "" "/")
                     path)))

  (define (log-file path) (string-append (log-name path) ".ss"))

  (define (limit-of b) (buffers:with-buffer b (undo:limit)))

  (define (logged-path b)
    (let ([path (files:path b)])
      (and path (fx> (limit-of b) 0) (keeps-log? path) path)))

  (define (add-entry! b path saves written? whole?)
    (let ([entry (make-entry b path (log-file path) saves written? whole? #t #f '())])
      (eq-hashtable-set! logs b entry)
      entry))

  (define (whole-records? records)
    (and (pair? records) (eq? (caar records) 'undo-history)))

  (define (group? r) (eq? (car r) 'group))

  (define (record-ids records)
    (let ([ids (make-eqv-hashtable)])
      (hashtable-set! ids (caddr (car records)) #t)
      (for-each (lambda (r) (when (group? r) (hashtable-set! ids (cadr r) #t))) records)
      ids))

  (define (saved-record save) (cons 'saved save))

  ;; A whole history ends with its current state; the saves go before it.
  (define (with-saves! entry records)
    (let* ([ids (record-ids records)]
           [saves (filter (lambda (save) (hashtable-ref ids (car save) #f)) (entry-saves entry))]
           [n (length records)])
      (entry-saves-set! entry saves)
      (append (list-head records (fx- n 1)) (map saved-record (reverse saves)) (list-tail records (fx- n 1)))))

  (define (note-save! entry id fingerprint)
    (let ([save (cons id fingerprint)])
      (entry-saves-set! entry (cons save (remp (lambda (s) (eqv? (car s) id)) (entry-saves entry))))
      (entry-queued-set! entry (cons (saved-record save) (entry-queued entry)))))

  (define (place-save! entry)
    (let ([fingerprint (entry-save entry)])
      (when fingerprint
        (entry-save-set! entry #f)
        (let ([saved (cadr (undo:history (entry-buffer entry)))])
          (when saved (note-save! entry saved fingerprint))))))

  ;; A log is first written once its history holds an edit group, so a
  ;; file visited and left alone gets none. One that has grown takes the
  ;; new records first, so that it holds them if there is no room to
  ;; write it again.
  (define (flush-log! entry)
    (let* ([b (entry-buffer entry)] [whole? (entry-whole? entry)] [forced? (eq? whole? #t)]
           [records (if forced? (undo:take-all-records! b) (undo:take-records! b))])
      (entry-whole?-set! entry #f)
      (cond
        [(not records)
         (when (entry-written? entry)
           (send! (list (vector 'delete (entry-file entry)))))
         (entry-written?-set! entry #f)
         (entry-saves-set! entry '())
         (entry-save-set! entry #f)
         (entry-queued-set! entry '())]
        [else
         (place-save! entry)
         (let ([queued (reverse (entry-queued entry))])
           (entry-queued-set! entry '())
           (cond
             [(whole-records? records)
              (when (or forced? (entry-written? entry) (exists group? records))
                (send! (list (vector 'replace (entry-file entry) (with-saves! entry records))))
                (entry-written?-set! entry #t))]
             [(entry-written? entry)
              (let ([all (append records queued)])
                (unless (null? all)
                  (send! (list (vector 'append (entry-file entry) all))))
                (when (eq? whole? 'grown)
                  (send! (list (vector 'compact (entry-file entry) (with-saves! entry (undo:take-all-records! b)))))))]
             [(exists group? records)
              (entry-whole?-set! entry #t)
              (flush-log! entry)]))])))

  ;; A buffer that went without the killed hook has no history left to
  ;; take, which must not delete its log.
  (define (flush-logs!)
    (without-cancels
      (lambda ()
        (vector-for-each
          (lambda (entry)
            (let ([b (entry-buffer entry)])
              (cond
                [(not (buffers:live? b)) (eq-hashtable-delete! logs b)]
                [(entry-ready? entry) (flush-log! entry)])))
          (hashtable-values logs)))))

  (define (read-records file)
    (suspend
      (lambda (resume)
        (send! (list (vector 'run (lambda () (answer-read! file resume))
                             (lambda () (resume (lambda () (values #f #f))))
                             (list file)))))))

  (define (split-records records)
    (let loop ([rs records] [kept '()] [saves '()])
      (cond
        [(null? rs) (values (reverse kept) saves)]
        [(eq? (caar rs) 'saved) (loop (cdr rs) kept (cons (cdar rs) saves))]
        [else (loop (cdr rs) (cons (car rs) kept) saves)])))

  (define (matching saves length hash)
    (map car (filter (lambda (save) (and (= (cadr save) length) (= (caddr save) hash))) saves)))

  (define (unsaved-edits? records saves)
    (let loop ([rs records] [current #f])
      (if (null? rs)
          (and current (or (null? saves) (not (eqv? (caar saves) current))))
          (loop (cdr rs) (if (memq (caar rs) '(group at)) (cadar rs) current)))))

  (define (last-states records n)
    (let loop ([rs (reverse records)] [n n])
      (cond
        [(or (null? rs) (fx= n 0)) '()]
        [(memq (caar rs) '(group at)) (cons (cadar rs) (loop (cdr rs) (fx- n 1)))]
        [else (loop (cdr rs) n)])))

  ;; A kill between a save's write of its file and its record in the log
  ;; leaves a file no save matches. If the file holds a state, taking back
  ;; every edit since the last save logged gives that save's text, which
  ;; a file another program changed does not. A try costs up to 25 ms for
  ;; 10,000 edits, so only the last states are tried, which a long write or
  ;; a log with many forks can outrun. A log with no unsaved edits is passed
  ;; over: a buffer killed during its save leaves one, and showing its text
  ;; would hide the file's.
  (define (unlogged-save records saves doc format)
    (and (pair? saves) (unsaved-edits? records saves)
         (let-values ([(at-save fits?) (undo:records->history (append records (list (list 'at (caar saves)))))])
           (define (holds? id)
             (let ([before (undo:current-document at-save id doc)])
               (and before (equal? (jobs:call %fingerprinter (cons before format)) (cdar saves)))))
           (and fits? (find holds? (last-states records 100))))))

  (define-record-type kept-log
    (sealed #t)
    (fields records saves history states whole?))

  ;; DOC is the file's text, or #f when only its fingerprint is known. The
  ;; states are those the file may hold.
  (define (read-kept-log file doc length hash format)
    (let-values ([(records torn?) (read-records file)])
      (and records
           (let*-values ([(records saves) (split-records records)] [(h fits?) (undo:records->history records)])
             (let* ([matched (if h (matching saves length hash) '())]
                    [unlogged (and doc h fits? (null? matched) (unlogged-save records saves doc format))])
               (make-kept-log records saves h (if unlogged (list unlogged) matched) (and fits? (not torn?))))))))

  ;; The newest save must be the one the file holds, or edits back to an
  ;; older one would not count as unsaved.
  (define (prepared-from path log saved length hash)
    (let* ([saves (kept-log-saves log)] [newest? (or (not saved) (eqv? saved (caar saves)))])
      (make-prepared path #f (kept-log-history log) saved
        (if newest? saves (cons (list saved length hash) saves))
        (not (and newest? (kept-log-whole? log))))))

  (define (other-version? records)
    (and (pair? records) (eq? (caar records) 'undo-history) (not (eqv? (cadar records) undo:records-version))))

  ;; The writer names the log set aside once it is renamed, since it is
  ;; never renamed over an earlier one. A log of another version is kept
  ;; whatever it holds: this version cannot read its unsaved edits.
  (define (set-aside! path file records saves)
    (define (aside! message) (send! (list (vector 'run (lambda () (set-aside-now! file message path)) #f (list file)))))
    (cond
      [(other-version? records)
       (aside! "the log of edits to ~a is from another version of Tuna, so it is set aside as ~a")]
      [(unsaved-edits? records saves)
       (aside! "~a changed outside Tuna, so the log of its unsaved edits is set aside as ~a")]))

  (define (say-restored! b)
    (ask:message (format "restored unsaved edits to ~a" (buffers:name b))))

  (define-record-type prepared
    (sealed #t)
    (fields path unreadable? history saved saves rewrite?))

  (define prepared-visits (make-weak-eq-hashtable))

  ;; The visit makes its buffer with the unsaved edits already in, so
  ;; views restore their cursors on the text they were on.
  (define (read-with-log read path)
    (let-values ([(doc length hash format) (read path)])
      (let ([file (and (string? path) (current-task) (fx> (parameterize ([scopes:current #f]) (undo:limit)) 0)
                       (keeps-log? path) (log-file path))])
        (if (not file)
            (values doc length hash format)
            (let ([log (read-kept-log file doc length hash format)])
              (define (prepare! prepared) (eq-hashtable-set! prepared-visits (current-task) prepared))
              (if (not log)
                  (begin
                    (prepare! (make-prepared path #t #f #f '() #f))
                    (values doc length hash format))
                  (let loop ([ids (kept-log-states log)])
                    (cond
                      [(null? ids)
                       (set-aside! path file (kept-log-records log) (kept-log-saves log))
                       (prepare! (make-prepared path #f #f #f '() #f))
                       (values doc length hash format)]
                      [(undo:current-document (kept-log-history log) (car ids) doc)
                       => (lambda (shown)
                            (prepare! (prepared-from path log (car ids) length hash))
                            (values shown length hash format))]
                      [else (loop (cdr ids))]))))))))

  ;; A key typed while the file is written leaves the buffer modified when
  ;; the save ends, so the state that was written is marked as it is taken.
  (define writes (make-weak-eq-hashtable)) ; buffer -> (state's mark or #f . its entry in silenced or #f)

  (define (note-write! b)
    (eq-hashtable-set! writes b (cons (undo:mark-state! b) (eq-hashtable-ref silenced b #f))))

  ;; It serves its own save only: that of a save that failed would pair
  ;; the state with the fingerprint of an older file.
  (define (take-write! b)
    (let ([write (eq-hashtable-ref writes b '(#f . #f))])
      (eq-hashtable-delete! writes b)
      write))

  (define (note-pending-save! entry b written)
    (when (or (and written (undo:set-saved-state! b written)) (not (buffers:modified? b)))
      (let-values ([(length hash) (files:fingerprint b)])
        (entry-save-set! entry (list length hash)))))

  ;; An install that finds the buffer's edits since the version gone has
  ;; started a new history already, which undo:attach! then refuses.
  (define (start! b path version prepared)
    (let ([h (prepared-history prepared)])
      (if (and h (undo:install! b h version (prepared-saved prepared)))
          (begin
            (add-entry! b path (prepared-saves prepared) #t (prepared-rewrite? prepared))
            #t)
          (begin
            (when (or (not h) (undo:attach! b))
              (undo:install! b #f version))
            (note-pending-save! (add-entry! b path '() #f #f) b #f)
            #f))))

  (define-record-type snapshot
    (sealed #t)
    (fields path version document modified? length hash format))

  (define attaching '())

  ;; Attaching begins at once, so no edit made before the log arrives goes
  ;; unrecorded or starts a history of its own; whether the file keeps a
  ;; log is asked when it finishes, after the configuration's settings. A
  ;; buffer undo already keeps a history for keeps it, and its log is
  ;; written again whole once its saves are read.
  (define (begin-attach! b)
    (let ([path (files:path b)])
      (cond
        [(not path) #f]
        [(undo:attach! b)
         (let-values ([(length hash) (files:fingerprint b)])
           (let ([snapshot (make-snapshot path (buffers:version b) (buffers:document b) (buffers:modified? b)
                                          length hash (files:text-format b))])
             (set! attaching (cons (cons b snapshot) attaching))
             (lambda () (finish-attach! b snapshot))))]
        [else
         (let ([begun (and (not (buffers:modified? b))
                           (let-values ([(length hash) (files:fingerprint b)])
                             (list (cadr (undo:history b)) length hash)))])
           (lambda ()
             (when (and (buffers:live? b) (equal? (logged-path b) path))
               (let ([entry (make-entry b path (log-file path) '() #t #t #f #f '())])
                 (eq-hashtable-set! logs b entry)
                 (read-saves! entry begun)))))])))

  ;; A buffer with no log yet gets one as a visit does: once its history
  ;; holds a group, and with the saved text's fingerprint, without which
  ;; the next visit could not rebuild its edits. An edit made while the
  ;; log is read leaves no unmodified moment to take the fingerprint in,
  ;; so the one taken as the attach began serves while the saved state is
  ;; still the one it was taken for.
  (define (read-saves! entry begun)
    (let ([b (entry-buffer entry)])
      (let-values ([(records torn?) (read-records (entry-file entry))])
        (cond
          [(not records) (unreadable-log! b (entry-path entry))]
          [else
           (if (other-version? records)
               (set-aside! (entry-path entry) (entry-file entry) records '())
               (let-values ([(kept saves) (split-records records)])
                 (entry-saves-set! entry saves)))
           (when (and (or (null? records) (other-version? records)) (equal? (files:path b) (entry-path entry)))
             (entry-written?-set! entry #f)
             (entry-whole?-set! entry #f)
             (if (and begun (eqv? (car begun) (cadr (undo:history b))))
                 (entry-save-set! entry (cdr begun))
                 (note-pending-save! entry b #f)))
           (entry-ready?-set! entry #t)]))))

  (define (end-attach! b)
    (and (assq b attaching)
         (begin
           (set! attaching (remp (lambda (a) (eq? (car a) b)) attaching))
           #t)))

  ;; A cancel ends the task quietly: the stop exit sends comes before the
  ;; exit actions.
  (define (finish-attach! b snapshot)
    (let* ([version (snapshot-version snapshot)] [path (snapshot-path snapshot)]
           [file (and (buffers:live? b) (equal? (logged-path b) path) (log-file path))])
      (let ([log (guard (c [#t (when (end-attach! b) (undo:install! b #f version))
                               (if (cancelled? c) 'stopped (raise c))])
                   (and file
                        (read-kept-log file (and (not (snapshot-modified? snapshot)) (snapshot-document snapshot))
                          (snapshot-length snapshot) (snapshot-hash snapshot) (snapshot-format snapshot))))])
        (end-attach! b)
        (cond
          [(eq? log 'stopped) (void)]
          [(not (and log (buffers:live? b) (equal? (files:path b) path)))
           (undo:install! b #f version)
           (when (and file (not log)) (unreadable-log! b path))]
          [else
           (let* ([h (kept-log-history log)] [ids (kept-log-states log)]
                  [saved (if (snapshot-modified? snapshot)
                             (and (pair? ids) (car ids))
                             (find (lambda (id) (undo:current-document h id (snapshot-document snapshot))) ids))]
                  [unedited? (fx= (buffers:version b) version)])
             (cond
               [(not (start! b path version
                       (if (and h (or saved (snapshot-modified? snapshot)))
                           (prepared-from path log saved (snapshot-length snapshot) (snapshot-hash snapshot))
                           (make-prepared path #f #f #f '() #f))))
                (set-aside! path file (kept-log-records log) (kept-log-saves log))]
               [(and unedited? (not (snapshot-modified? snapshot)) (buffers:modified? b)) (say-restored! b)]))]))))

  (define (note-visit! b)
    (let ([p (eq-hashtable-ref prepared-visits (current-task) #f)])
      (when p (eq-hashtable-delete! prepared-visits (current-task)))
      (let ([path (logged-path b)])
        (cond
          [(not path) (void)]
          [(and p (prepared-unreadable? p)) (unreadable-log! b path)]
          [(and p (equal? (prepared-path p) path))
           (start! b path 0 p)
           (when (buffers:modified? b) (say-restored! b))]
          [else
           (let ([finish (begin-attach! b)])
             (when finish (finish)))]))))

  (define (attach-open-buffers)
    (let ([started (filter values (map begin-attach! (files:buffers)))])
      (lambda ()
        (for-each
          (lambda (finish)
            (guard (c [(not (cancelled? c)) (report c)])
              (finish)))
          started))))

  (define (stop-attaching!)
    (for-each (lambda (a) (undo:install! (car a) #f (snapshot-version (cdr a)))) attaching)
    (set! attaching '()))

  (define (note-reverted! b)
    (take-write! b)
    (eq-hashtable-delete! silenced b)
    (note-saved! b))

  ;; There may be room again since the last write that failed.
  (define (rewrite-if-failed! entry)
    (when (undo-log/writer:failed? writer (entry-file entry))
      (entry-whole?-set! entry #t)))

  (define (note-saved! b)
    (let* ([write (take-write! b)] [written (car write)]
           [entry (eq-hashtable-ref logs b #f)] [path (logged-path b)])
      ;; A silent edit made during the write is in neither the file nor
      ;; the log.
      (when (eq? (eq-hashtable-ref silenced b #f) (cdr write))
        (eq-hashtable-delete! silenced b))
      (cond
        [(and entry (equal? path (entry-path entry))) (note-pending-save! entry b written)]
        [(and entry (not (entry-ready? entry))) (void)]
        [else
         (when entry
           (rewrite-if-failed! entry)
           (flush-log! entry)
           (eq-hashtable-delete! logs b))
         (when (and path (not (equal? path (eq-hashtable-ref unreadable-logs b #f))))
           (note-pending-save! (add-entry! b path (if entry (entry-saves entry) '()) #f #t) b written))])))

  ;; The discarded edits stay a redo away and do not come back at the
  ;; next visit.
  (define (note-killed! b)
    (let ([entry (entry-of b)])
      (without-cancels
        (lambda ()
          (when entry
            (rewrite-if-failed! entry)
            (flush-log! entry)
            (when (entry-written? entry)
              (let* ([h (undo:history b)] [current (car h)] [saved (cadr h)])
                (when (and saved (not (eqv? saved current)))
                  (send! (list (vector 'append (entry-file entry) (list (list 'at saved)))))))))
          (eq-hashtable-delete! logs b)))))

  ;; The move goes through the writer's queue, so the log's earlier
  ;; writes land before it and its later ones after, at the new path. The
  ;; log is then written whole, since one of the earlier may yet fail.
  (define (note-rename! from to)
    (without-cancels
      (lambda ()
        (vector-for-each
          (lambda (entry)
            (let ([path (files:renamed-path (entry-path entry) from to)])
              (when path
                (entry-path-set! entry path)
                (entry-file-set! entry (log-file path))
                (when (entry-written? entry) (entry-whole?-set! entry #t)))))
          (hashtable-values logs))
        (let-values ([(buffers paths) (hashtable-entries unreadable-logs)])
          (vector-for-each
            (lambda (b path)
              (let ([new (files:renamed-path path from to)])
                (when new (eq-hashtable-set! unreadable-logs b new))))
            buffers paths))
        (let ([from (log-name from)] [to (log-name to)])
          (send! (list (vector 'run (lambda () (move-logs! from to)) #f #t)))))))

  (define (compact! file)
    (let ([entry (find (lambda (entry) (equal? (entry-file entry) file)) (vector->list (hashtable-values logs)))])
      (and entry
           (begin
             (unless (entry-whole? entry)
               (entry-whole?-set! entry (if (undo-log/writer:failed? writer file) #t 'grown)))
             #t))))

  (define (ensure-log-folder!)
    (when (string=? (%log-folder) "")
      (let ([t (current-time 'time-utc)])
        (saved:set! %log-folder
          (format "~a/undo-log/~a" (plugins:data-folder)
                  (+ (* (time-second t) 1000000000) (time-nanosecond t)))))))

  (define writer #f)

  (define (send! items) (undo-log/writer:send! writer items))

  (define (report-later c) (spawn-task (lambda (restore) (report c))))

  (define (attempt thunk)
    (guard (c [#t (report-later c)]) (thunk)))

  (define (answer-read! file resume)
    (let-values ([(records torn?)
                  (guard (c [#t (report-later c) (values #f #f)])
                    (read-log file))])
      (attempt (lambda () (resume (lambda () (values records torn?)))))))

  (define (set-aside-now! file message path)
    (let ([aside (set-log-aside! file)])
      (when aside
        (spawn-task
          (lambda (restore)
            (report-warning 'undo-log message (files:abbreviated-path path) (files:abbreviated-path aside)))))))

  (define (start-writer!) (set! writer (undo-log/writer:make compact!)))

  (define writer-wait 2)

  (define (stop-writer!)
    (unless (undo-log/writer:stop! writer writer-wait)
      (report-warning 'undo-log "the log writer did not finish within ~a seconds; the edits it had not written are not in the logs"
        writer-wait))
    (vector-for-each
      (lambda (entry)
        (when (and (buffers:modified? (entry-buffer entry)) (undo-log/writer:failed? writer (entry-file entry)))
          (report-warning 'undo-log "the log of edits to ~a could not be written, so its newest unsaved edits are not kept"
            (files:abbreviated-path (entry-path entry)))))
      (hashtable-values logs)))

  (define (stop!)
    (stop-attaching!)
    (vector-for-each rewrite-if-failed! (hashtable-values logs))
    (flush-logs!)
    (stop-writer!)))

(import %internals)

(ensure-log-folder!)
(start-writer!)
;; Ahead of other entries, whose edits would otherwise start a history of
;; their own in place of the log's.
(hooks:add! files:after-visit note-visit! -100)
(hooks:add! files:write-begins note-write!)
(hooks:add! files:after-save note-saved!)
(hooks:add! files:after-revert note-reverted!)
(hooks:add! files:unsaved-kept logged?)
(hooks:add! files:after-rename note-rename!)
(hooks:add! buffers:after-edit note-silent-edit!)
;; Ahead of undo's entry, which drops the history.
(hooks:add! buffers:killed note-killed! -100)
(advice-add! files:read-document read-with-log)
(advice-add! batch-ended
  (lambda (ended)
    (ended)
    (call-as-owner %self (lambda () (guard (c [(not (cancelled? c)) (report c)]) (flush-logs!))))))
(on-exit stop!)
(let ([finish-attaching (attach-open-buffers)])
  (spawn-task (lambda (restore) (finish-attaching))))
