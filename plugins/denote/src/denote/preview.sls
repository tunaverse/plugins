#!tuna
(plugin (denote preview))
(import (denote notes) (buffers) (document) (modes) (layout) (layout-split) (files) (dired) (ask) (echo-area)
        (commands) (keys) (hooks) (options) (tables))

(buffers:define-layer changes (evaporate))

(define (%relative path roots)
  (let ([root (find (lambda (root)
                      (let ([n (string-length root)])
                        (and (fx> (string-length path) (fx+ n 1))
                             (char=? (string-ref path n) #\/)
                             (string=? (substring path 0 n) root))))
                    roots)])
    (if root
        (substring path (fx+ (string-length root) 1) (string-length path))
        (files:abbreviated-path path))))

(define (%lines-of text)
  (let loop ([i (string-length text)] [end (string-length text)] [lines '()])
    (define (with-line)
      (let ([line (substring text i end)])
        (if (and (null? lines) (string=? line "")) lines (cons line lines))))
    (cond
      [(fx= i 0) (with-line)]
      [(char=? (string-ref text (fx- i 1)) #\newline) (loop (fx- i 1) (fx- i 1) (with-line))]
      [else (loop (fx- i 1) end lines)])))

(define (%prefixed prefix text face)
  (if text
      (map (lambda (line) (cons (string-append prefix line) face)) (%lines-of text))
      '()))

(define (%front-matter-lines entry)
  (apply append
    (map (lambda (pair)
           (append (%prefixed "- " (car pair) 'diff.minus) (%prefixed "+ " (cdr pair) 'diff.plus)))
         (denote/notes:entry-lines entry))))

(define (%notes-on entry)
  (map (lambda (text) (cons text #f))
       (append
         (if (denote/notes:entry-unsaved? entry) '("(never saved: renaming saves it)") '())
         (if (denote/notes:entry-adds-block? entry) '("(adds front matter)") '())
         (if (and (denote/notes:entry-modified? entry) (pair? (denote/notes:entry-lines entry)))
             '("(unsaved edits: front matter changes in the buffer only)")
             '()))))

(define (%entry-block entry roots one?)
  (let ([old (%relative (denote/notes:entry-old-path entry) roots)]
        [new (%relative (denote/notes:entry-new-path entry) roots)]
        [changes (%front-matter-lines entry)])
    (append
      (cond
        [(string=? old new) (list (cons old #f))]
        [one? (list (cons old #f) (cons (string-append "→ " new) #f))]
        [else (list (cons (string-append old " → " new) #f))])
      (%notes-on entry)
      (if (and one? (pair? changes)) (list (cons "" #f)) '())
      changes)))

;; The text a link changes from and to is the same for every link to a note,
;; so it stands once over their places: beside each it would wrap.
(define (%link-lines updates roots)
  (define (change update)
    (string-append (denote/notes:update-old update) " → " (denote/notes:update-new update)))
  (define (place update)
    (cons (format "    ~a:~a" (%relative (denote/notes:update-path update) roots) (denote/notes:update-line update))
          #f))
  (if (null? updates)
      '()
      (cons* (cons "" #f)
             (cons (format "Link text that is the old title (~a ~a):" (length updates)
                           (if (null? (cdr updates)) "link" "links"))
                   #f)
             (let loop ([left updates])
               (if (null? left)
                   '()
                   (let-values ([(same others) (partition (lambda (u) (string=? (change u) (change (car left)))) left)])
                     (append (list (cons (string-append "  " (change (car left))) #f))
                             (map place same)
                             (loop others))))))))

(define (%reason entry roots)
  (string-append (%relative (denote/notes:entry-old-path entry) roots) ": " (denote/notes:entry-skipped entry)))

(define (%preview renamed skipped updates)
  (let* ([roots (denote/notes:root-folders)]
         [one? (and (null? skipped) (null? (cdr renamed)))])
    (append
      (if one?
          (%entry-block (car renamed) roots #t)
          (append
            (list (cons (format "~a ~a" (length renamed) (if (null? (cdr renamed)) "file" "files")) #f))
            (map (lambda (entry) (cons (string-append "Skipped: " (%relative (denote/notes:entry-old-path entry) roots)
                                                      " (" (denote/notes:entry-skipped entry) ")")
                                       #f))
                 skipped)
            (apply append (map (lambda (entry) (cons (cons "" #f) (%entry-block entry roots #f))) renamed))))
      (%link-lines updates roots))))

(define %previews (make-weak-eq-hashtable))

;; Another of the user's windows may be a line or two high.
(define (%preview? buffer)
  (eq-hashtable-ref %previews buffer #f))

(define (%make-preview lines)
  (let ([b (buffers:make (buffers:free-name "*Rename*")
                         (fold-right (lambda (line text) (string-append (car line) "\n" text)) "" lines))])
    (let ([doc (buffers:document b)] [layer (buffers:layer b changes)])
      (define (position i)
        (fxmax 1 (document:position doc i (document:unit characters))))
      (let loop ([lines lines] [at 0])
        (unless (null? lines)
          (let ([end (fx+ at (string-length (car (car lines))))])
            (when (cdr (car lines))
              (buffers:add-span! layer (position at) (position end) (list (cons 'face (cdr (car lines))))))
            (loop (cdr lines) (fx+ end 1))))))
    (modes:set-major-mode modes:special b)
    (buffers:set-read-only! b #t)
    (eq-hashtable-set! %previews b #t)
    b))

;; The preview stays while the question waits, pauses included.
(define (%call-showing lines thunk)
  (let ([b (%make-preview lines)])
    (dynamic-wind
      void
      (lambda () (layout:show-while b thunk))
      (lambda ()
        (when (and (buffers:live? b) (not (memq (task-state (current-task)) '(paused woken))))
          (buffers:kill! b))))))

(define (%question n)
  (if (= n 1) "Rename this file? " (format "Rename ~a files? " n)))

(define (%ask n updates)
  (cond
    [(or (null? updates) (eq? (denote/notes:update-link-text) 'always))
     (if (ask:y-or-n? (%question n))
         (if (null? updates) 'keep 'update)
         'no)]
    [else
     (ask:multiple-choice (%question n)
       (list (ask:option "y" "yes, updating the link text" 'update)
             (ask:option "k" "keep the link text" 'keep)
             (ask:option "n" "no" 'no)))]))

(define (progress what done total)
  "Says how far a rename has come: WHAT is read, files or links, with DONE of TOTAL done."
  (unless (memq what '(read files links))
    (assertion-violation 'denote/preview:progress "not read, files or links" what))
  ;; A short batch ends before a count could be read; in *Messages* a count
  ;; for each file would bury the rest.
  (when (> total 10)
    (options:with ([echo-area:log-max 0])
      (ask:message (format (case what
                             [(read) "Reading ~a of ~a files…"]
                             [(files) "Renaming ~a of ~a files…"]
                             [else "Updating links in ~a of ~a files…"])
                           done total)))))

;; keyboard-quit, which may run after a quit batch has stopped, says Quit
;; over what was done.
(define %stopped #f)

(define (%say-stopped! text)
  (set! %stopped text)
  (ask:message text))

(define (%before-command! command)
  (unless (eq? command keys:keyboard-quit)
    (set! %stopped #f)))

(define (%after-command! command)
  (when (and %stopped (eq? command keys:keyboard-quit))
    (ask:message %stopped)
    (set! %stopped #f)))

(define (%files n)
  (format "~a ~a" n (if (= n 1) "file" "files")))

;; Applies PLAN, saying what was done when a quit stops it, and again when the
;; file under way then is done.
(define (%apply plan update-links? entries)
  (let ([files 0] [total 0] [links #f] [quit? #f])
    (define (stopped!)
      (%say-stopped!
        (if links
            (format "Quit: renamed ~a, updated links in ~a of ~a" (%files files) (car links) (%files (cdr links)))
            (format "Quit: renamed ~a of ~a" files (%files total))))
      (%refresh-listings! entries))
    (define (report what done of)
      (case what
        [(files) (set! files done) (set! total of)]
        [(links) (set! links (cons done of))])
      (if quit?
          (stopped!)
          (progress what done of)))
    (guard (c [(cancelled? c)
               (set! quit? #t)
               (stopped!)
               (raise c)])
      ;; A save says "Wrote" for each file.
      (options:with ([echo-area:log-max 0])
        (denote/notes:apply-plan! plan update-links? report)))))

(define (%summary entries results links)
  (let* ([n (length entries)]
         [failures (remp (lambda (result) (eq? (cdr result) #t)) results)]
         [done (length (filter (lambda (result) (eq? (cdr result) #t)) (list-head results n)))]
         [roots (denote/notes:root-folders)])
    (string-append
      (cond
        [(null? failures) (format "Renamed ~a ~a" n (if (= n 1) "file" "files"))]
        [else (format "Renamed ~a of ~a ~a~{; ~a~}" done n (if (= n 1) "file" "files")
                      (map (lambda (failure) (string-append (%relative (car failure) roots) ": " (cdr failure)))
                           failures))])
      (if (> links 0) (format "; updated ~a ~a" links (if (= links 1) "link" "links")) ""))))

(define (%with-slash folder) (string-append folder "/"))

;; files:rename-file tells no listing, so the listings of the folders the
;; files were in are read again here.
(define (%refresh-listings! entries)
  (let ([folders (map (lambda (entry) (%with-slash (path-parent (denote/notes:entry-old-path entry)))) entries)])
    (for-each
      (lambda (listing)
        (when (member (dired:folder listing) folders)
          (dired:refresh listing)))
      (filter dired:folder (buffers:all)))))

(define (confirm! plan)
  "Shows what PLAN, a plan of denote/notes, would change, asks whether to go on, applies it and says what was done; call it in a task."
  (unless (denote/notes:plan? plan)
    (assertion-violation 'denote/preview:confirm! "not a plan" plan))
  (let* ([entries (denote/notes:plan-entries plan)]
         [renamed (remp denote/notes:entry-skipped entries)]
         [skipped (filter denote/notes:entry-skipped entries)]
         [updates (denote/notes:plan-link-updates plan)])
    (if (null? renamed)
        (ask:message
          (if (null? skipped)
              "Nothing to rename"
              (let ([roots (denote/notes:root-folders)])
                (format "Nothing to rename: ~{~a~^; ~}" (map (lambda (entry) (%reason entry roots)) skipped)))))
        (let ([answer (%call-showing (%preview renamed skipped updates)
                        (lambda () (%ask (length renamed) updates)))])
          (unless (eq? answer 'no)
            (let-values ([(results links) (%apply plan (eq? answer 'update) renamed)])
              (%refresh-listings! renamed)
              (ask:message (%summary entries results links))))))))

(hooks:add! commands:before-command %before-command!)
(hooks:add! commands:after-command %after-command!)
(tables:set! layout:display-rules %preview? (layout-split:display-at-side (layout:direction down) 20 1/2))
