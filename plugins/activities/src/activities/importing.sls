#!tuna
(plugin (activities importing))
(import (activities store) (hooks) (tables))

(hooks:define-hook progressed
  "Called on the main thread as a run of imports goes on and when it ends, at most once per batch.")

;; WHY is #f when the user stopped the run.
(define-record-type (%interrupted %make-interruption interruption?)
  (sealed #t)
  (fields (immutable why interruption-why) (immutable left interruption-left)
          (immutable folder-unread? interruption-folder-unread?)))

;; %task is the run's thread. Everything below is read and written under
;; %mutex, by that thread and the main thread.
(define %mutex (make-mutex))
(define %task #f)
(define %stopping? #f)
;; Set when the thread was stopped at once, which takes no more work.
(define %forced? #f)
(define %stops 0)
(define %noticed? #f)

(define %stale-asked? #f)
(define %folders '())
(define %walking? #f)
(define %again '())
(define %files '())

(define %done 0)
(define %total 0)
(define %again-done 0)
(define %again-total 0)

;; What the last run that had anything to say told, which a run that looks
;; for stale originals and finds none leaves alone.
(define %reported? #f)
(define %results '())
(define %folder-run? #f)
(define %read-again 0)
(define %interruption #f)

(define (%empty!)
  (set! %stale-asked? #f)
  (set! %folders '())
  (set! %again '())
  (set! %files '()))

(define (%report!)
  (unless %reported?
    (set! %reported? #t)
    (set! %results '())
    (set! %folder-run? #f)
    (set! %read-again 0)
    (set! %interruption #f)))

(define (%notify!)
  (when (with-mutex %mutex (and (not %noticed?) (begin (set! %noticed? #t) #t)))
    (spawn-task
      (lambda (restore)
        (with-mutex %mutex (set! %noticed? #f))
        (progressed)))))

(define (%join folder name)
  (let ([n (string-length folder)])
    (if (and (fx> n 0) (char=? (string-ref folder (fx- n 1)) #\/))
        (string-append folder name)
        (string-append folder "/" name))))

;; A thread stopped at once may go on for a moment beside the next run,
;; which must not take its counts.
(define (%current?) (eq? %task (current-task)))

(define (%record! path outcome)
  (with-mutex %mutex
    (when (%current?) (set! %results (cons (cons path outcome) %results)))))

(define (%walk folder formats)
  (let walk ([folder folder] [found '()])
    (guard (c [(i/o-error? c)
               (%record! folder (activities/store:unread (if (file-exists? folder) "the folder cannot be read" "no such folder")))
               found])
      (fold-left
        (lambda (found name)
          (let ([path (%join folder name)])
            (cond
              [(file-directory? path)
               (if (or (char=? (string-ref name 0) #\.) (file-symbolic-link? path))
                   found
                   (walk path found))]
              [(assoc (activities/store:extension path) formats) (cons path found)]
              [else found])))
        found
        (sort string<? (directory-list folder))))))

;; Finding no work ends the run under the same lock, so a folder added
;; meanwhile is not lost.
(define (%next!)
  (with-mutex %mutex
    (cond
      [(not (%current?)) #f]
      [(pair? %folders)
       (let ([folder (car %folders)])
         (set! %folders (cdr %folders))
         (set! %walking? #t)
         (cons 'walk folder))]
      [(pair? %files)
       (let ([path (car %files)])
         (set! %files (cdr %files))
         (cons 'file path))]
      ;; What the user named is read before what a newer version makes stale.
      [%stale-asked? (set! %stale-asked? #f) '(look)]
      [(pair? %again)
       (let ([hash (car %again)])
         (set! %again (cdr %again))
         (cons 'again hash))]
      [else
       (set! %task #f)
       (set! %stopping? #f)
       #f])))

(define (%work db formats)
  (let loop ()
    (let ([work (%next!)])
      (when work
        (case (car work)
          [(look)
           (let* ([stops (with-mutex %mutex %stops)]
                  [stale (activities/store:stale-originals db formats)])
             (with-mutex %mutex
               (when (and (pair? stale) (eqv? stops %stops) (%current?))
                 (%report!)
                 (set! %again (append %again stale))
                 (set! %again-total (fx+ %again-total (length stale))))))]
          [(walk)
           (let* ([stops (with-mutex %mutex %stops)]
                  [files (reverse (%walk (cdr work) formats))])
             (with-mutex %mutex
               (when (%current?)
                 (set! %walking? #f)
                 ;; A stop asked while the folder was walked drops it.
                 (when (eqv? stops %stops)
                   (set! %files (append %files files))
                   (set! %total (fx+ %total (length files)))))))]
          [(again)
           (let-values ([(name outcome) (activities/store:read-again! db (cdr work) formats)])
             (with-mutex %mutex
               (when (%current?)
                 (when (eq? (activities/store:outcome-status outcome) 'unread)
                   (set! %results (cons (cons name outcome) %results)))
                 (set! %read-again (fx+ %read-again 1))
                 (set! %again-done (fx+ %again-done 1)))))]
          [(file)
           (let ([outcome (activities/store:import-into! db (cdr work) formats)])
             (with-mutex %mutex
               (when (%current?)
                 (set! %results (cons (cons (cdr work) outcome) %results))
                 (set! %done (fx+ %done 1)))))])
        ;; A look that finds nothing changes nothing to show.
        (unless (and (eq? (car work) 'look) (not (with-mutex %mutex %reported?)))
          (%notify!))
        (loop)))))

(define (%left)
  (fx+ (fx- %total %done) (fx- %again-total %again-done)))

(define (%folder-unread?)
  (or (pair? %folders) %walking?))

(define (%run formats)
  (dynamic-wind
    void
    (lambda ()
      ;; A file that cannot be read is an outcome; what is raised here is
      ;; no fault of a file, as a full disk, and ends the run.
      (guard (c [(not (or (cancelled? c) (warning-only? c)))
                 (with-mutex %mutex
                   (when (%current?)
                     (%report!)
                     ;; A stop took the files it dropped off the totals.
                     (let ([dropped (if %interruption (interruption-left %interruption) 0)]
                           [unread? (and %interruption (interruption-folder-unread? %interruption))])
                       (set! %interruption
                         (%make-interruption (activities/store:raised-reason c) (fx+ dropped (%left)) (or unread? (%folder-unread?)))))))])
        (activities/store:call-with-connection (lambda (db) (%work db formats)))))
    (lambda ()
      (with-mutex %mutex
        (when (%current?)
          (set! %task #f)
          (set! %stopping? #f)
          (%empty!)))
      (%notify!))))

(define (%ask! add!)
  (let ([entries (tables:entries activities/store:formats)])
    (with-mutex %mutex
      (when (or (not %task) %forced?)
        (%empty!)
        (set! %task #f)
        (set! %forced? #f)
        (set! %stopping? #f)
        (set! %walking? #f)
        (set! %done 0)
        (set! %total 0)
        (set! %again-done 0)
        (set! %again-total 0)
        (set! %reported? #f))
      ;; What is asked after a stop goes on with the run.
      (when %stopping?
        (set! %stopping? #f)
        (set! %interruption #f))
      (add!)
      (unless %task
        (set! %task (fork-task (lambda (restore) (%run entries))))))))

(define (import-folder! path)
  "Imports the files under the folder at PATH that a loaded format reads, on the run going on if there is one."
  (unless (string? path) (assertion-violation 'activities/importing:import-folder! "not a string" path))
  (%ask!
    (lambda ()
      (%report!)
      (set! %folder-run? #t)
      (set! %stale-asked? #t)
      (set! %folders (append %folders (list path))))))

(define (read-stale!)
  "Reads again the originals that are stale."
  (%ask! (lambda () (set! %stale-asked? #t))))

(define (stop!)
  "Stops the run after the file in hand; called again, stops it at once, as for a reader that never ends."
  (with-mutex %mutex
    (when %task
      (cond
        [%stopping?
         (unless %forced?
           (set! %forced? #t)
           ;; The file in hand is not finished.
           (when %interruption
             (set! %interruption
               (%make-interruption #f (fx+ (interruption-left %interruption) (%left))
                 (interruption-folder-unread? %interruption))))
           (stop-task %task))]
        [else
         (set! %stopping? #t)
         (set! %stops (fx+ %stops 1))
         (when %reported?
           (set! %interruption (%make-interruption #f (fx+ (length %files) (length %again)) (%folder-unread?))))
         (set! %total (fx- %total (length %files)))
         (set! %again-total (fx- %again-total (length %again)))
         (%empty!)]))))

(define (progress)
  "Returns how many files are done, how many there are, and whether the run is reading again; the first is #f when nothing runs."
  (with-mutex %mutex
    (cond
      [(not %task) (values #f 0 #f)]
      [(and (fx= %done %total) (fx< %again-done %again-total)) (values %again-done %again-total #t)]
      [else (values %done %total #f)])))

(define (results)
  "Returns the outcomes of the last run or the one going on, each in a pair after its path, or for a file read again its name."
  (with-mutex %mutex (reverse %results)))

(define (folder-run?)
  (with-mutex %mutex %folder-run?))

(define (read-again-count)
  (with-mutex %mutex %read-again))

(define (interruption)
  "Returns the interruption of a run that was stopped, or #f."
  (with-mutex %mutex %interruption))
