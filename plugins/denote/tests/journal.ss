#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (minibuffer) (completion) (completion-test picking) (denote) (denote notes) (denote journal)
        (denote-test commands))

(denote-test/commands:setup!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (day offset)
  (let ([now (current-time)])
    (time-utc->date (make-time 'time-utc 0 (+ (time-second now) (* offset 86400))))))

(define today (day 0))

(define (id-day date)
  (format "~4,'0d~2,'0d~2,'0d" (date-year date) (date-month date) (date-day date)))

(define (name) (path-last (files:path (denote-test/commands:current))))

(define (note-in-journal! date suffix keywords body)
  (denote-test/commands:write! (format "journal/~aT080000--~a__~a.md" (id-day date) suffix keywords) body))

(define (journal-files)
  (if (file-directory? (denote-test/commands:home "journal"))
      (files-test:folder-files "~/n/journal")
      '()))

(define (clear-journal!)
  (for-each (lambda (b) (buffers:set-modified! b #f) (buffers:kill! b)) (files:buffers))
  (for-each (lambda (f) (delete-file (denote-test/commands:home (string-append "journal/" f)))) (journal-files))
  (denote/notes:refresh!)
  (layout:switch-to-buffer (buffers:find "*start*")))

(define weekdays '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(define months '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (title-of date)
  (format "~a ~a ~a ~a" (vector-ref weekdays (date-week-day date)) (date-day date) (vector-ref months (- (date-month date) 1))
          (date-year date)))

(define (string-prefix? prefix s)
  (let ([k (string-length prefix)])
    (and (>= (string-length s) k) (string=? prefix (substring s 0 k)))))

(define (string-suffix suffix s)
  (let ([n (string-length s)] [k (string-length suffix)])
    (and (>= n k) (string=? suffix (substring s (- n k) n)))))

(test "denote:today makes today's note in the journal folder, titled by its day with the journal keyword, saves and visits it"
  (denote-test/commands:finish! "C-c n j" denote:today)
  (check-equal? 1 (length (journal-files)))
  (check-equal? (id-day today) (substring (name) 0 8))
  (check (string-suffix "__journal.md" (name)))
  (check-equal? (title-of today) (buffers:name (denote-test/commands:current)))
  (check-equal? #f (buffers:modified? (denote-test/commands:current)))
  (denote-test/commands:finish! "C-c n j" denote:today)
  (check-equal? 1 (length (journal-files)))
  (clear-journal!))

(test "a note with a keyword that only begins with the journal's is not the day's note"
  (note-in-journal! today "other" "journaling" "x\n")
  (denote/notes:refresh!)
  (denote-test/commands:finish! "C-c n j" denote:today)
  (check-equal? 2 (length (journal-files)))
  (clear-journal!))

(test "a day with several journal notes asks which"
  (note-in-journal! today "morning" "journal" "x\n")
  (note-in-journal! today "evening" "journal_more" "x\n")
  (denote/notes:refresh!)
  (denote-test/commands:prompt-with "C-c n j")
  (check-equal? "Journal note: " (denote-test/commands:question))
  (check-equal? 2 (length (completion-test/picking:choices)))
  (denote-test/commands:type! "evening")
  (denote-test/commands:finish! "RET" denote:today)
  (check (string-suffix "--evening__journal_more.md" (name)))
  (clear-journal!))

(test "C-u denote:today asks for the day, today when empty, and a template keyed journal starts the note"
  (options:set! denote/notes:templates '(("journal" . "- [ ] \n")))
  (denote-test/commands:prompt-with "C-u C-c n j")
  (check-equal? "Day (YYYY-MM-DD): " (denote-test/commands:question))
  (denote-test/commands:type! "2024-03-05")
  (denote-test/commands:finish! "RET" denote:today)
  (check-equal? "20240305" (substring (name) 0 8))
  (check-equal? "Tuesday 5 March 2024" (buffers:name (denote-test/commands:current)))
  (check (string-suffix "- [ ] \n" (denote-test/commands:text)))
  (options:set! denote/notes:templates '())
  (clear-journal!))

(test "the day begins at denote/journal:day-starts-at, and the title is denote/journal:title's"
  (let ([hour (date-hour (current-date))])
    (options:set! denote/journal:day-starts-at (min 23 (+ hour 1))))
  (options:set! denote/journal:title (lambda (date) "Early"))
  (denote-test/commands:finish! "C-c n j" denote:today)
  (check-equal? (if (< (date-hour (current-date)) 23) (id-day (day -1)) (id-day today)) (substring (name) 0 8))
  (check-equal? "Early" (buffers:name (denote-test/commands:current)))
  (options:unset! denote/journal:day-starts-at)
  (options:unset! denote/journal:title)
  (clear-journal!))

(test "denote:previous-day and denote:next-day visit the journal notes before and after this one, or today, or say there is none"
  (let ([before (day -3)] [further (day -10)] [after (day 2)])
    (note-in-journal! before "before" "journal" "x\n")
    (note-in-journal! further "further" "journal" "x\n")
    (note-in-journal! after "after" "journal" "x\n")
    (denote/notes:refresh!)
    (denote-test/commands:finish! "C-c n [" denote:previous-day)
    (check (string-suffix "--before__journal.md" (name)))
    (denote-test/commands:finish! "C-c n [" denote:previous-day)
    (check (string-suffix "--further__journal.md" (name)))
    (denote-test/commands:take-said!)
    (denote-test/commands:finish! "C-c n [" denote:previous-day)
    (check-equal? (list (string-append "No journal note before " (denote/journal:day-text further)))
                  (denote-test/commands:take-said!))
    (denote-test/commands:finish! "C-c n ]" denote:next-day)
    (check (string-suffix "--before__journal.md" (name)))
    (denote-test/commands:finish! "C-c n ]" denote:next-day)
    (check (string-suffix "--after__journal.md" (name)))
    (denote-test/commands:finish! "C-c n ]" denote:next-day)
    (check-equal? (list (string-append "No journal note after " (denote/journal:day-text after)))
                  (denote-test/commands:take-said!)))
  (clear-journal!))

(define (todays)
  (car (journal-files)))

(define (todays-text)
  (denote-test/commands:read-text (string-append "journal/" (todays))))

(test "denote:capture adds the line to today's note, made and saved, without leaving the view"
  (denote-test/commands:take-said!)
  (denote-test/commands:prompt-with "C-c n c")
  (check-equal? "Capture: " (denote-test/commands:question))
  (denote-test/commands:type! "buy flour")
  (denote-test/commands:finish! "RET" denote:capture)
  (check-equal? "*start*" (buffers:name (denote-test/commands:current)))
  (check (string-suffix "\n\n- buy flour\n" (todays-text)))
  (check-equal? (string-append "Added to " (title-of today)) (car (reverse (denote-test/commands:take-said!))))
  (denote-test/commands:prompt-with "C-c n c")
  (denote-test/commands:type! "two")
  (denote-test/commands:finish! "RET" denote:capture)
  (check (string-suffix "- buy flour\n- two\n" (todays-text)))
  (denote-test/commands:prompt-with "C-c n c")
  (denote-test/commands:finish! "RET" denote:capture)
  (check (string-suffix "- buy flour\n- two\n" (todays-text))))

(test "a note with other unsaved edits gets the line but is not saved"
  (let ([b (files:visit (denote-test/commands:home (string-append "journal/" (todays))))])
    (let ([end (- (document:length (buffers:document b)) 1)])
      (buffers:replace! b end end "typed\n"))
    (denote-test/commands:take-said!)
    (denote-test/commands:prompt-with "C-c n c")
    (denote-test/commands:type! "three")
    (denote-test/commands:finish! "RET" denote:capture)
    (check (buffers:modified? b))
    (check (string-suffix "- two\ntyped\n- three\n" (document:text (buffers:document b))))
    (check (string-suffix "- two\n" (todays-text)))
    (check-equal? (list (string-append "Added to " (title-of today) ", not saved: it has other edits"))
                  (denote-test/commands:take-said!))
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "denote/journal:capture adds a line as one line, for tuna --remote"
  (denote/journal:capture "four\nfive")
  (check (string-suffix "- two\n- four five\n" (todays-text)))
  (clear-journal!))

(test "a journal folder outside the note folders is refused"
  (options:set! denote/journal:folder "/tmp/not-a-note-folder")
  (check-raises error? (denote/journal:capture "x"))
  (options:unset! denote/journal:folder))

(define (journal-name date suffix)
  (format "journal/~aT080000--~a" (id-day date) suffix))

(define (bytes name) (files-test:read-bytes (denote-test/commands:home name)))

(define (write-bytes! name bytes)
  (unless (file-directory? (denote-test/commands:home "journal"))
    (files-test:folder! "~/n/journal"))
  (files-test:write-bytes! (denote-test/commands:home name) bytes))

(test "an encrypted note of the day is never written to: denote:today and denote:capture say so and do nothing"
  (let ([name (journal-name today "day__journal.org.gpg")])
    (write-bytes! name #vu8(133 1 12 3))
    (denote/notes:refresh!)
    (layout:switch-to-buffer (buffers:find "*start*"))
    (for-each
      (lambda (command)
        (denote-test/commands:take-said!)
        (command)
        (check-equal? '("Today's note is encrypted") (denote-test/commands:take-said!))
        (check-equal? "*start*" (buffers:name (denote-test/commands:current)))
        (check-equal? #vu8(133 1 12 3) (bytes name))
        (check-equal? 1 (length (journal-files))))
      (list (lambda () (denote-test/commands:finish! "C-c n j" denote:today))
            (lambda ()
              (denote-test/commands:prompt-with "C-c n c")
              (denote-test/commands:type! "buy milk")
              (denote-test/commands:finish! "RET" denote:capture))))
    (clear-journal!)))

(test "an attachment of the day is not its note"
  (let ([name (journal-name today "ticket__journal.pdf")])
    (write-bytes! name (string->utf8 "%PDF\n%%EOF"))
    (denote/notes:refresh!)
    (denote/journal:capture "buy milk")
    (check-equal? (string->utf8 "%PDF\n%%EOF") (bytes name))
    (check-equal? 2 (length (journal-files)))
    (clear-journal!)))

(test "capture reads the day's note again when another program has added to it, keeping both lines"
  (denote/journal:capture "first")
  (let* ([name (string-append "journal/" (todays))]
         [b (files:visit (denote-test/commands:home name))])
    (denote-test/commands:write! name (string-append (todays-text) "- from elsewhere\n"))
    (denote-test/commands:take-said!)
    (denote/journal:capture "second")
    (check (string-suffix "- first\n- from elsewhere\n- second\n" (todays-text)))
    (check (not (buffers:modified? b)))
    (check-equal? (list (string-append "Added to " (title-of today))) (remp (lambda (m) (string-prefix? "Wrote " m))
                                                                             (denote-test/commands:take-said!)))
    (clear-journal!)))

(test "capture writes its line into a day's note that is an empty file"
  (let ([name (journal-name today "day__journal.md")])
    (write-bytes! name #vu8())
    (denote/notes:refresh!)
    (denote/journal:capture "buy milk")
    (check-equal? (string->utf8 "- buy milk\n") (bytes name))
    (clear-journal!)))

(test "capture adds nothing to a UTF-16 note and says why, as a rename does"
  (let ([name (journal-name today "day__journal.org")]
        [utf-16 (string->bytevector "#+title: Ab\n" (make-transcoder (utf-16-codec)))])
    (write-bytes! name utf-16)
    (denote/notes:refresh!)
    (denote-test/commands:take-said!)
    (denote/journal:capture "buy milk")
    (check-equal? utf-16 (bytes name))
    (check-equal? '("Not added to day: front matter not understood") (denote-test/commands:take-said!))
    (check (not (files:buffer-visiting (denote-test/commands:home name))))
    (clear-journal!)))

(test "after denote:capture, denote:today shows the note with point at its end"
  (for-each
    (lambda (open?)
      (when open? (denote-test/commands:finish! "C-c n j" denote:today))
      (denote/journal:capture "one")
      (when open? (layout:switch-to-buffer (buffers:find "*start*")))
      (denote-test/commands:finish! "C-c n j" denote:today)
      (let ([b (denote-test/commands:current)])
        (check-equal? (- (document:length (buffers:document b)) 1) (views:point (layout:selected-view))))
      (clear-journal!))
    '(#f #t)))

(test "a note with the journal keyword outside the journal folder is not the day's note"
  (denote-test/commands:write! (format "~aT080000--elsewhere__journal.md" (id-day today)) "x\n")
  (denote/notes:refresh!)
  (denote-test/commands:finish! "C-c n j" denote:today)
  (check-equal? 1 (length (journal-files)))
  (check-equal? (title-of today) (buffers:name (denote-test/commands:current)))
  (delete-file (denote-test/commands:home (format "~aT080000--elsewhere__journal.md" (id-day today))))
  (clear-journal!))

(test "a journal title's day of the month has no leading zero"
  (denote-test/commands:prompt-with "C-u C-c n j")
  (denote-test/commands:type! "2026-03-08")
  (denote-test/commands:finish! "RET" denote:today)
  (check-equal? "Sunday 8 March 2026" (buffers:name (denote-test/commands:current)))
  (clear-journal!))
