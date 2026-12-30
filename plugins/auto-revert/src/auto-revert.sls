#!tuna
(plugin auto-revert)
(import (paths) (files) (file-watch) (jobs) (buffers) (document) (views) (modes) (hooks) (options) (timers) (ask))

(modes:define-minor-mode mode
  "Whether the buffer is watched and reloaded when its source changes."
  (default #t)
  (on-change (lambda (on?) (%follow-buffers!))))

(define %stale-marks (make-weak-eq-hashtable))

(modes:define-minor-mode stale?
  "Whether the buffer's file changed on disk under unsaved edits, which are kept."
  (state args
    (let ([b (if (null? args) (buffers:current) (car args))])
      (and (buffers:buffer? b) (eq-hashtable-contains? %stale-marks b))))
  (lighter "Stale"))

(define (%seconds? v) (and (real? v) (positive? v) (finite? v)))

(options:define-option verbose? #t boolean?
  "When true, a reload of a file tells the echo area so.")

(options:define-option use-notify? #t boolean?
  "When false, no buffer is watched, and every buffer is checked every auto-revert:interval seconds."
  (lambda (v) (%follow-buffers!)))

(options:define-option interval 5 %seconds?
  "Seconds between checks of the buffers no watch serves."
  (lambda (v) (%restart-polling!)))

(options:define-option non-file-buffers? #t boolean?
  "Whether a buffer that visits no file and has a buffers:stale-function is reverted, by its buffers:revert-function, when that says it is stale."
  (lambda (v) (%follow-buffers!)))

(define %followed (make-weak-eq-hashtable))
(define %checking (make-weak-eq-hashtable))
(define %poller #f)

;; Changed while no view drew them, so read when one does.
(define %unread (make-weak-eq-hashtable))

(define %told-gone (make-weak-eq-hashtable))

(define (%source-path b) (or (files:path b) (files:directory b)))

;; A temporary visit, as a picker's preview, is no visit to follow until a
;; visit completes it.
(define (%wanted? b)
  (and (buffers:live? b)
       (buffers:with-buffer b (mode))
       ;; As Emacs's auto-revert-remote-files, off by default, since nothing
       ;; watches a file on another computer and a look at it is a trip.
       (string=? (paths:computer (%source-path b)) "/")
       (if (files:path b)
           (not (files:temporary? b))
           (and (non-file-buffers?) (buffers:with-buffer b (buffers:stale-function)) #t))))

(define (%polled? b)
  (let ([followed (eq-hashtable-ref %followed b #f)])
    (and followed (not (and (car followed) (file-watch:active? (car followed)))))))

(define (%poll!)
  (let-values ([(files others) (partition files:path (filter %polled? (vector->list (hashtable-keys %followed))))])
    (for-each %check-soon! others)
    (%poll-files! (remp %being-checked? files))))

(define (%update-polling!)
  (let ([needed (exists %polled? (vector->list (hashtable-keys %followed)))])
    (cond
      [(and needed (not %poller)) (set! %poller (timers:run-after (interval) %poll! (interval)))]
      [(and (not needed) %poller) (timers:cancel! %poller) (set! %poller #f)])))

(define (%restart-polling!)
  (when %poller
    (timers:cancel! %poller)
    (set! %poller #f))
  (%update-polling!))

(define (%clear-stale! b)
  (eq-hashtable-delete! %stale-marks b))

(define (%unfollow! b)
  (let ([followed (eq-hashtable-ref %followed b #f)])
    (when followed
      (eq-hashtable-delete! %followed b)
      (when (car followed) (file-watch:unwatch! (car followed)))
      (eq-hashtable-delete! %unread b)
      (eq-hashtable-delete! %told-gone b)
      (%stop-check! b)
      (%clear-stale! b)
      (%update-polling!))))

(define (%reported b)
  (lambda (entry kind)
    (when (eq? kind 'stopped) (%update-polling!))
    (%check-soon! b)))

(define (%watch! b path)
  (eq-hashtable-set! %followed b (cons (and (use-notify?) (file-watch:watch! path (%reported b))) path))
  (%update-polling!))

(define (%follow! b)
  (if (%wanted? b)
      (let ([path (%source-path b)] [followed (eq-hashtable-ref %followed b #f)])
        (unless (and followed (string=? path (cdr followed)) (eq? (and (car followed) #t) (use-notify?)))
          (%unfollow! b)
          (%watch! b path)
          (%check-soon! b)))
      (%unfollow! b)))

(define (%follow-buffers!)
  (for-each %follow! (buffers:all)))

(define (%end b) (- (document:length (buffers:document b)) 1))

(define (%say-stale b)
  (ask:message (format "~a changed on disk; unsaved edits kept" (buffers:name b))))

;; So a view of a log being written follows it, as Emacs's does.
(define (%check-files! checked)
  (let ([at-end (filter (lambda (v) (= (views:point v) (%end (views:buffer v)))) (apply append (map views:showing checked)))])
    (let-values ([(reloaded left) (files:revert-changed-buffers (lambda (b) (memq b checked)))])
      (for-each
        (lambda (b)
          (cond
            [(memq b left)
             (unless (eq-hashtable-contains? %stale-marks b)
               (eq-hashtable-set! %stale-marks b #t)
               (%say-stale b))]
            [(memq b reloaded)
             (for-each (lambda (v) (when (eq? (views:buffer v) b) (views:set-point! v (%end b)))) at-end)
             (when (verbose?) (ask:message (format "Reverted ~a" (buffers:name b))))]
            [else (%clear-stale! b)]))
        checked))))

(define (%tell-gone! b)
  (unless (eq-hashtable-contains? %told-gone b)
    (eq-hashtable-set! %told-gone b #t)
    (ask:message (format "Folder ~a no longer exists" (files:abbreviated-path (files:directory b))))))

;; A folder made again under its old name is another to the system, which
;; no longer reports the one watched.
(define (%renew-watch! b)
  (let ([followed (eq-hashtable-ref %followed b #f)])
    (when (and followed (car followed) (not (file-watch:active? (car followed))))
      (file-watch:unwatch! (car followed))
      (%watch! b (cdr followed)))))

;; A folder on a network that does not answer must not stop Tuna.
(jobs:define-worker (%folder-asker folder emit)
  (emit (file-directory? folder)))

(define (%check-other! b)
  (let ([stale-function (buffers:with-buffer b (buffers:stale-function))])
    (cond
      [(not stale-function) (void)]
      [(not (jobs:call %folder-asker (files:directory b))) (when (buffers:live? b) (%tell-gone! b))]
      [else
       (eq-hashtable-delete! %told-gone b)
       (%renew-watch! b)
       (guard (c [(i/o-file-does-not-exist-error? c) (%tell-gone! b)])
         (when (and (stale-function b) (buffers:live? b))
           (buffers:with-buffer b (buffers:revert-buffer))))])))

(define (%check! b)
  (when (and (buffers:live? b) (eq-hashtable-contains? %followed b))
    (if (files:path b) (%check-files! (list b)) (%check-other! b))))

(define-record-type (%check %make-check %check?)
  (sealed #t)
  (fields (mutable task) (mutable again?)))

;; A burst of reports must not read the file once for each.
(define (%check-soon! b)
  (let ([running (eq-hashtable-ref %checking b #f)])
    (cond
      [(and (not (files:path b)) (not (views:drawn? b))) (eq-hashtable-set! %unread b #t)]
      [(and running (%running? (%check-task running))) (%check-again?-set! running #t)]
      [else
       (let ([check (%make-check #f #f)])
         (eq-hashtable-set! %checking b check)
         (%check-task-set! check
           (spawn-task
             (lambda (restore)
               (let loop ()
                 (guard (c [(not (cancelled? c)) (report c)])
                   (%check! b))
                 (when (%check-again? check)
                   (%check-again?-set! check #f)
                   (loop)))))))])))

(define %polling #f)

(define (%running? task) (not (eq? (task-state task) 'done)))

(define (%being-checked? b)
  (let ([check (eq-hashtable-ref %checking b #f)])
    (and check (%running? (%check-task check)))))

;; One job reads every file. Chez keeps 16 KB until its next full
;; collection for each thread that made a call which lets others collect,
;; so a job for each buffer held gigabytes after a night.
(define (%poll-files! polled)
  (unless (or (null? polled) (and %polling (%running? (cdr %polling))))
    (set! %polling
      (cons polled
            (spawn-task
              (lambda (restore)
                (guard (c [(not (cancelled? c)) (report c)])
                  (%check-files! polled))))))))

(define (%read-drawn view b)
  (when (eq-hashtable-contains? %unread b)
    (eq-hashtable-delete! %unread b)
    (%check-soon! b)))

;; A check pauses while it reads the file, and one under way when the
;; buffer stops being followed, as when its mode goes off, would still
;; reload it.
(define (%stop-check! b)
  (let ([check (eq-hashtable-ref %checking b #f)])
    (when check
      (eq-hashtable-delete! %checking b)
      (cancel-task (%check-task check))))
  ;; The next poll checks the others.
  (when (and %polling (memq b (car %polling)))
    (cancel-task (cdr %polling))
    (set! %polling #f)))

(define (check buffer)
  (unless (and (buffers:buffer? buffer) (buffers:live? buffer))
    (assertion-violation 'auto-revert:check "not a live buffer" buffer))
  (%check! buffer))

(define (%path-changed! b old new) (%follow! b))

(define (%follow-rename from to) (%follow-buffers!))

(hooks:add! files:after-visit %follow!)
(hooks:add! files:visited-path-changed %path-changed!)
(hooks:add! files:after-revert %clear-stale!)
(hooks:add! files:after-save %clear-stale!)
(hooks:add! modes:major-mode-changed %follow!)
(hooks:add! buffers:killed %unfollow!)
(hooks:add! views:drawn-ranges-changed %read-drawn)
;; After the entries that move a listing to its folder's new path.
(hooks:add! files:after-rename %follow-rename 50)
(%follow-buffers!)
