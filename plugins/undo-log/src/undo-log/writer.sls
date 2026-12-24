#!tuna
(plugin (undo-log writer))
(import (undo-log disk))

;; A writer is a thread of its own, not jobs: a log's reads and appends
;; must keep their order. Each plugin makes its own, so one plugin's exit
;; never waits on another's writes.
(define-record-type (%writer %make-writer writer?)
  (sealed #t)
  (fields mutex work idle rewrite! sizes failed
          (mutable retry-at) (mutable retry-seconds) (mutable queue) (mutable busy?) (mutable stopping?)))

(define (%without-cancels thunk)
  (let ([result #f])
    (dynamic-wind (lambda () (set! result (thunk))) void void)
    result))

(define (%drop! items)
  (for-each
    (lambda (item)
      (when (eq? (vector-ref item 0) 'run)
        (let ([dropped (vector-ref item 2)])
          (when dropped (dropped)))))
    items))

(define (%check-items who items)
  (unless (and (list? items)
               (for-all (lambda (item)
                          (and (vector? item) (fx> (vector-length item) 0)
                               (case (vector-ref item 0)
                                 [(append replace compact)
                                  (and (fx= (vector-length item) 3) (string? (vector-ref item 1))
                                       (list? (vector-ref item 2)))]
                                 [(replace-after)
                                  (and (fx= (vector-length item) 4) (string? (vector-ref item 1))
                                       (list? (vector-ref item 2)) (string? (vector-ref item 3)))]
                                 [(delete) (and (fx= (vector-length item) 2) (string? (vector-ref item 1)))]
                                 [(run) (and (fx= (vector-length item) 4) (procedure? (vector-ref item 1))
                                             (or (not (vector-ref item 2)) (procedure? (vector-ref item 2)))
                                             (let ([files (vector-ref item 3)])
                                               (or (eq? files #t) (and (list? files) (for-all string? files)))))]
                                 [else #f])))
                        items))
    (assertion-violation who "not a list of writer items" items)))

(define (send! writer items)
  (unless (writer? writer) (assertion-violation 'undo-log/writer:send! "not a writer" writer))
  (%check-items 'undo-log/writer:send! items)
  (unless (%without-cancels
            (lambda ()
              (with-mutex (%writer-mutex writer)
                (and (not (%writer-stopping? writer))
                     (begin
                       (%writer-queue-set! writer (append (reverse items) (%writer-queue writer)))
                       (condition-signal (%writer-work writer))
                       #t)))))
    (%drop! items)))

(define %first-retry 1)
(define %last-retry 60)

(define (%seconds-from-now seconds)
  (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 seconds)))

;; What follows a failed write would follow a gap, and a log reads back
;; only as far as its first gap. So the file takes no more appends until
;; it is written whole. Only the first failure is reported: a full disk
;; fails every write until there is room.
(define (%note-failed! w file c)
  (let ([new? (with-mutex (%writer-mutex w)
                (let ([new? (not (hashtable-contains? (%writer-failed w) file))])
                  (hashtable-set! (%writer-failed w) file #t)
                  (when new?
                    (%writer-retry-seconds-set! w %first-retry)
                    (%writer-retry-at-set! w (%seconds-from-now %first-retry)))
                  new?))])
    (when (and new? c) (%report-later c))))

(define (%forget-failed! w file)
  (with-mutex (%writer-mutex w)
    (hashtable-delete! (%writer-failed w) file)
    (when (fx= (hashtable-size (%writer-failed w)) 0)
      (%writer-retry-at-set! w #f))))

(define (failed? w file)
  (unless (writer? w) (assertion-violation 'undo-log/writer:failed? "not a writer" w))
  (unless (string? file) (assertion-violation 'undo-log/writer:failed? "not a file" file))
  (%without-cancels
    (lambda ()
      (with-mutex (%writer-mutex w) (hashtable-contains? (%writer-failed w) file)))))

;; A file nobody wants written any more, as after its buffer is killed
;; or its log renamed, would otherwise be asked for without end.
(define (%ask-rewrite! w file)
  (spawn-task
    (lambda (restore)
      (unless ((%writer-rewrite! w) file)
        (%without-cancels (lambda () (%forget-failed! w file)))))))

(define (%retry-due? w)
  (let ([at (%writer-retry-at w)])
    (and at (time<=? at (current-time 'time-monotonic)))))

(define (%until-retry w)
  (let ([left (time-difference (%writer-retry-at w) (current-time 'time-monotonic))])
    (if (< (time-second left) 0) (make-time 'time-duration 0 0) left)))

(define (%take-retries! w)
  (let ([seconds (min %last-retry (* 2 (%writer-retry-seconds w)))])
    (%writer-retry-seconds-set! w seconds)
    (%writer-retry-at-set! w (%seconds-from-now seconds))
    (map (lambda (file) (vector 'retry file)) (vector->list (hashtable-keys (%writer-failed w))))))

(define (%take-work! w)
  (with-mutex (%writer-mutex w)
    (let loop ()
      (cond
        [(pair? (%writer-queue w))
         (let ([items (reverse (%writer-queue w))])
           (%writer-queue-set! w '())
           (%writer-busy?-set! w #t)
           items)]
        [(and (not (%writer-stopping? w)) (%retry-due? w)) (%take-retries! w)]
        [else
         (%writer-busy?-set! w #f)
         (condition-broadcast (%writer-idle w))
         (and (not (%writer-stopping? w))
              (begin
                (if (%writer-retry-at w)
                    (condition-wait (%writer-work w) (%writer-mutex w) (%until-retry w))
                    (condition-wait (%writer-work w) (%writer-mutex w)))
                (loop)))]))))

(define (%report-later c) (spawn-task (lambda (restore) (report c))))

(define (%attempt thunk)
  (guard (c [#t (%report-later c)]) (thunk)))

(define (%note-size! w file n)
  (hashtable-set! (%writer-sizes w) file (cons n n)))

;; A log is written again whole, without the records that no longer
;; count, once it has grown past twice its size when last read or written
;; whole: each byte is then written about twice at most. The 64 KB more
;; spares small logs the fixed cost of three flushes.
(define (%append-records! w file records)
  (let ([bytes (records->bytes records)] [sizes (%writer-sizes w)])
    (unless (hashtable-contains? sizes file)
      (%note-size! w file (log-size file)))
    (append-log! file bytes)
    (let* ([entry (hashtable-ref sizes file #f)] [size (+ (cdr entry) (bytevector-length bytes))])
      (if (> size (+ (* 2 (car entry)) 65536))
          (begin
            (%note-size! w file size)
            (%ask-rewrite! w file))
          (set-cdr! entry size)))))

(define (%replace-records! w file records)
  (let ([bytes (records->bytes records)])
    (replace-log! file bytes)
    (%note-size! w file (bytevector-length bytes))))

;; Appends to one log are written together, with one flush to disk, but
;; never past another item for the same log. An item the writer runs
;; names the files it touches, or #t for any; their appends go before
;; it, and their sizes are measured again after it, since it may have
;; read, moved or set them aside. A compact item's log is whole without
;; it, so one that fails, as with no room for a second copy, leaves the
;; log taking appends. A replace-after item is written only if the last
;; write of the file it names did not fail, since the two must agree.
(define (%write-round! w items)
  (let ([appends '()])
    (define (flush-appends! file)
      (let ([entry (assoc file appends)])
        (when entry
          (set! appends (remq entry appends))
          (unless (failed? w file)
            (guard (c [#t (%note-failed! w file c)])
              (%append-records! w file (reverse (cdr entry))))))))
    (define (replace! file records)
      (guard (c [#t (%note-failed! w file c)])
        (%replace-records! w file records)
        (%forget-failed! w file)))
    (define (flush-all!)
      (for-each (lambda (entry) (flush-appends! (car entry))) (reverse appends)))
    (for-each
      (lambda (item)
        (case (vector-ref item 0)
          [(append)
           (let* ([file (vector-ref item 1)] [entry (assoc file appends)])
             (if entry
                 (set-cdr! entry (append (reverse (vector-ref item 2)) (cdr entry)))
                 (set! appends (cons (cons file (reverse (vector-ref item 2))) appends))))]
          [(replace)
           (flush-appends! (vector-ref item 1))
           (replace! (vector-ref item 1) (vector-ref item 2))]
          [(replace-after)
           (let ([file (vector-ref item 1)])
             (flush-appends! file)
             (if (failed? w (vector-ref item 3))
                 (%note-failed! w file #f)
                 (replace! file (vector-ref item 2))))]
          [(compact)
           (let ([file (vector-ref item 1)])
             (flush-appends! file)
             (unless (failed? w file)
               (%attempt (lambda () (%replace-records! w file (vector-ref item 2))))))]
          [(retry) (%ask-rewrite! w (vector-ref item 1))]
          [(delete)
           (flush-appends! (vector-ref item 1))
           (%attempt
             (lambda ()
               (delete-log! (vector-ref item 1))
               (hashtable-delete! (%writer-sizes w) (vector-ref item 1))
               (%forget-failed! w (vector-ref item 1))))]
          [(run)
           (let ([files (vector-ref item 3)] [sizes (%writer-sizes w)])
             (if (eq? files #t) (flush-all!) (for-each flush-appends! files))
             (%attempt (vector-ref item 1))
             (if (eq? files #t)
                 (hashtable-clear! sizes)
                 (for-each (lambda (file) (hashtable-delete! sizes file)) files)))]))
      items)
    (flush-all!)))

(define (make rewrite!)
  (unless (procedure? rewrite!) (assertion-violation 'undo-log/writer:make "not a procedure" rewrite!))
  (let ([w (%make-writer (make-mutex) (make-condition) (make-condition) rewrite!
                         (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
                         #f %first-retry '() #f #f)])
    (fork-task
      (lambda (restore)
        (let loop ()
          (let ([items (%take-work! w)])
            (when items
              (%write-round! w items)
              (loop))))))
    w))

;; The wait is bounded: a round that writes a huge edit could otherwise
;; hold exit for seconds.
(define (stop! w seconds)
  (unless (writer? w) (assertion-violation 'undo-log/writer:stop! "not a writer" w))
  (unless (and (real? seconds) (>= seconds 0)) (assertion-violation 'undo-log/writer:stop! "not a number of seconds" seconds))
  (with-mutex (%writer-mutex w)
    (%writer-stopping?-set! w #t)
    (condition-signal (%writer-work w)))
  (let ([deadline (add-duration (current-time 'time-utc)
                    (make-time 'time-duration (exact (floor (* (- seconds (floor seconds)) 1e9))) (exact (floor seconds))))])
    (let ([dropped (with-mutex (%writer-mutex w)
                     (let loop ()
                       (cond
                         [(not (or (%writer-busy? w) (pair? (%writer-queue w)))) #f]
                         [(or (condition-wait (%writer-idle w) (%writer-mutex w) deadline)
                              (time<? (current-time 'time-utc) deadline))
                          (loop)]
                         [else
                          (let ([dropped (reverse (%writer-queue w))])
                            (%writer-queue-set! w '())
                            dropped)])))])
      (cond
        [dropped (%drop! dropped) #f]
        [else #t]))))
