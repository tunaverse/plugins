#!tuna
(plugin (denote journal))
(import (denote notes) (rename (denote names) (day-text names:day-text)) (files) (buffers) (document) (options) (ask) (web))

(define %weekdays '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(define %months
  '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (%default-title date)
  (format "~a ~a ~a ~a" (vector-ref %weekdays (date-week-day date)) (date-day date)
          (vector-ref %months (fx- (date-month date) 1)) (date-year date)))

(options:define-option folder "journal" (lambda (v) (or (not v) (and (string? v) (fx> (string-length v) 0))))
  "The folder of the journal's notes: inside the first note folder, or a path starting with / or ~; #f is the first note folder.")

(options:define-option keyword "journal" (lambda (v) (and (string? v) (not (string=? (keyword-slug v) ""))))
  "The keyword that makes a note in the journal folder the note of its day.")

(options:define-option title %default-title procedure?
  "A procedure of a date that returns the title of its journal note.")

(options:define-option day-starts-at 0 (lambda (v) (and (fixnum? v) (fx<= 0 v 23)))
  "The hour at which the next day of the journal begins.")

(define (today)
  "The date whose journal note is today's: now, less denote/journal:day-starts-at hours."
  (let ([now (current-time)])
    (time-utc->date (make-time 'time-utc (time-nanosecond now) (- (time-second now) (* 3600 (day-starts-at)))))))

(define (day-text date)
  "DATE's day written YYYY-MM-DD."
  (unless (date? date)
    (assertion-violation 'denote/journal:day-text "not a date" date))
  (names:day-text date))

(define (%day-key date)
  (substring (date-identifier date) 0 8))

(define (%folder)
  (let ([root (car (denote/notes:root-folders))]
        [folder (folder)])
    (cond
      [(not folder) root]
      [else
       (let ([path (if (memv (string-ref folder 0) '(#\/ #\~))
                       (files:expanded-path folder)
                       (string-append root "/" folder))])
         (if (char=? (string-ref path (fx- (string-length path) 1)) #\/)
             (substring path 0 (fx- (string-length path) 1))
             path))])))

(define (%encrypted? note)
  (encrypted-name? (denote/notes:note-path note)))

;; An attachment of the day, which no line may be added to, is not its note.
(define (%text-note? note)
  (let ([path (denote/notes:note-path note)])
    (or (denote/notes:note-type note)
        (and (encrypted-name? path) (text-name? (substring path 0 (fx- (string-length path) 4)))))))

(define (journal-note? note)
  "Whether NOTE is the journal note of a day: a note in the journal folder, encrypted or not, dated by its identifier, with the journal's keyword."
  (unless (denote/notes:note? note)
    (assertion-violation 'denote/journal:journal-note? "not a note" note))
  (let ([identifier (denote/notes:note-identifier note)]
        [path (denote/notes:note-path note)]
        [under (string-append (%folder) "/")])
    (and identifier
         (date-identifier? identifier)
         (%text-note? note)
         (member (keyword-slug (keyword)) (denote/notes:note-keywords note))
         (fx> (string-length path) (string-length under))
         (string=? (substring path 0 (string-length under)) under))))

(define (%day-of note)
  (substring (denote/notes:note-identifier note) 0 8))

(define (%journal-notes)
  (list-sort (lambda (a b) (string<? (denote/notes:note-identifier a) (denote/notes:note-identifier b)))
             (filter journal-note? (denote/notes:notes))))

(define (of-day date)
  "The journal notes of DATE's day, the first made first; call it in a task."
  (unless (date? date)
    (assertion-violation 'denote/journal:of-day "not a date" date))
  (let ([day (%day-key date)])
    (filter (lambda (note) (string=? (%day-of note) day)) (%journal-notes))))

(define (neighbour date step)
  "The journal note of the nearest day after DATE's with STEP 1, or before it with -1, or #f; call it in a task."
  (unless (memv step '(1 -1))
    (assertion-violation 'denote/journal:neighbour "not 1 or -1" step))
  (let* ([day (%day-key date)]
         [beyond (filter (lambda (note)
                           (if (fx= step 1) (string>? (%day-of note) day) (string<? (%day-of note) day)))
                         (%journal-notes))])
    (and (pair? beyond)
         (if (fx= step 1) (car beyond) (car (last-pair beyond))))))

(define (%held thunk)
  (web:holding-input 'denote thunk))

(define (%make date)
  (let ([folder (%folder)])
    ;; A note outside the note folders would never be found again, and each
    ;; capture would make another.
    (unless (denote/notes:in-folders? (string-append folder "/journal.md"))
      (error 'denote/journal:folder "not in a note folder" folder))
    (let ([buffer (denote/notes:create
                    (append
                      (list (cons 'title ((title) date))
                            (cons 'keywords (list (keyword)))
                            (cons 'date date)
                            (cons 'folder folder))
                      (if (assoc "journal" (denote/notes:templates)) '((template . "journal")) '())))])
      (unless (denote/notes:save-new?)
        (%held (lambda () (files:save-buffer buffer))))
      buffer)))

(define (holds-encrypted? notes)
  "Whether one of NOTES, journal notes of a day, is encrypted."
  (unless (and (list? notes) (for-all denote/notes:note? notes))
    (assertion-violation 'denote/journal:holds-encrypted? "not a list of notes" notes))
  (exists %encrypted? notes))

;; A note beside an encrypted one would put journal text on disk unencrypted
;; without being asked to.
(define (%refused? notes date)
  (and (exists %encrypted? notes)
       (begin
         (ask:message (if (string=? (%day-key date) (%day-key (today)))
                          "Today's note is encrypted"
                          (format "The journal note of ~a is encrypted" (day-text date))))
         #t)))

(define (find-or-make date)
  "A buffer visiting the journal note of DATE's day, the first made where there are several; a day with none gets one, made and saved. #f, saying so, when the day's note is encrypted. Call it in a task."
  (unless (date? date)
    (assertion-violation 'denote/journal:find-or-make "not a date" date))
  (let ([notes (of-day date)])
    (cond
      [(%refused? notes date) #f]
      [(pair? notes) (denote/notes:visit (denote/notes:note-path (car notes)))]
      [else (%make date)])))

(define (%append! buffer line)
  (let* ([doc (buffers:document buffer)]
         ;; An empty document's end comes back as 0, which is before it.
         [end (fxmax 1 (document:position doc (document:offset doc (document:length doc) (document:unit characters))
                                          (document:unit characters)))]
         [text (document:text doc)]
         [at-line-start? (or (string=? text "")
                             (char=? (string-ref text (fx- (string-length text) 1)) #\newline))])
    (buffers:replace! buffer end end (string-append (if at-line-start? "" "\n") "- " line "\n"))))

(define %captured (make-hashtable string-hash string=?))

(define (take-captured! buffer)
  "Whether a line has been captured into the file of BUFFER since the last call for it."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'denote/journal:take-captured! "not a buffer" buffer))
  (let ([path (files:path buffer)])
    (and path
         (hashtable-ref %captured path #f)
         (begin (hashtable-delete! %captured path) #t))))

(define (%ends-with? text line)
  (let ([n (string-length text)] [k (string-length line)])
    (and (fx>= n k) (string=? (substring text (fx- n k) n) line))))

(define (capture text)
  "Adds TEXT, as one line of a list, to today's journal note, made if there is none, and saves it unless it holds other unsaved edits; an encrypted or UTF-16 note gets nothing. Call it in a task."
  (unless (string? text)
    (assertion-violation 'denote/journal:capture "not a string" text))
  (let ([line (one-line text)])
    (unless (string=? line "")
      (let* ([date (today)]
             [notes (of-day date)])
        (cond
          [(%refused? notes date)]
          [(and (pair? notes) (denote/notes:utf-16? (denote/notes:note-path (car notes))))
           (ask:message (format "Not added to ~a: front matter not understood"
                                (denote/notes:shown-title (car notes))))]
          [else
           (let* ([made (and (null? notes) (%make date))]
                  [path (if made (files:path made) (denote/notes:note-path (car notes)))]
                  [open (or made (files:buffer-visiting path))]
                  [buffer (or open (%held (lambda () (files:visit-temporarily path))))])
             ;; Another program may have added to the file since it was read,
             ;; and saving over that would ask, or lose one line or the other.
             (%held (lambda () (files:revert-changed-buffers (lambda (b) (eq? b buffer)))))
             (let ([edited? (buffers:modified? buffer)]
                   [name (denote/notes:shown-title (denote/notes:note-at path))])
               (%append! buffer line)
               (hashtable-set! %captured (files:path buffer) #t)
               (unless edited?
                 (%held (lambda () (files:save-buffer buffer))))
               (ask:message
                 (cond
                   [edited? (format "Added to ~a, not saved: it has other edits" name)]
                   [(and (not (buffers:modified? buffer))
                         (%ends-with? (document:text (buffers:document buffer)) (string-append "- " line "\n")))
                    (string-append "Added to " name)]
                   [else (string-append "Not added to " name)])))
             (when (and (not open) (files:temporary? buffer) (not (buffers:modified? buffer)))
               (buffers:kill! buffer)))])))))
