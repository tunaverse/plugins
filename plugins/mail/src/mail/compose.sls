#!tuna
(plugin (mail compose))
(import (buffers) (document) (views) (modes) (text) (layout) (files) (undo) (editing) (completion) (commands) (faces) (web)
        (hooks) (options) (tables) (ask) (only (store) try-lock-file! unlock! lock-mode) (only (files paths) true-path)
        (only (mime) make-message-id)
        (mail store) (mail send) (mail accounts) (mail on-thread) (mail parts) (mail cleanup) (mail draft) (mail address) (mail html))

(define %self (current-owner))

(tables:define-table keymap "Keys in a draft.")

(hooks:define-hook mode-hook "Called in each draft when its mode is set.")

(hooks:define-hook changed
  "Called with no arguments after a draft is made, saved, sent, moved to the Drafts folder or deleted.")

(modes:define-major-mode mode (parent text:mode) (lighter "Draft") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %lock-name ".lock")
(define %most-quoted 100000)
(define %most-header 100000)
(define %asked-from 25000000)
(define %most-bytes 100000000)

(define %private (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))

(define (%draft-file folder) (string-append folder "/" mail/send:draft-file-name))

(define (%refuse message) (error 'mail message))

(define (%gone) (%refuse "This draft is no longer here"))

(define (%there? folder) (file-regular? (%draft-file folder)))

;; A file's buffer knows its true path, and the data folder can be reached
;; through a link.
(define (folder buffer)
  (let ([path (files:path buffer)])
    (and path (string=? (path-last path) mail/send:draft-file-name)
         (let ([named (string-append mail/send:drafts-folder "/" (path-last (path-parent path)))])
           (and (string=? path (true-path (%draft-file named))) named)))))

(define (%text b) (let ([doc (buffers:document b)]) (document:text doc 1 (fx- (document:length doc) 1))))

(define (%check-folder who v)
  (unless (and (string? v) (string=? v (string-append mail/send:drafts-folder "/" (path-last v))))
    (assertion-violation who "not a folder of mail/send:drafts-folder" v)))

;; A quit key cancels a paused command, so work that must not stop half way
;; runs in a task of its own.
(define (%in-own-task thunk) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (thunk))))))

;;; Holding a draft

;; Whoever sends, puts away or deletes a draft holds its lock, from before
;; it reads the draft until the outbox has it or its folder is gone, so two
;; presses, or two Tunas, make one message of it. Meanwhile its text does
;; not change: what was typed then would go with the folder.
(define-record-type (%hold %make-hold %hold?)
  (sealed #t)
  (fields buffer lock read-only? (mutable held?)))

(define %holds '())

(define (%held? b) (exists (lambda (h) (eq? (%hold-buffer h) b)) %holds))

(define (%lock! folder)
  (unless (%there? folder) (%gone))
  (let ([lock (try-lock-file! (string-append folder "/" %lock-name) (lock-mode exclusive))])
    (unless lock (%refuse "This draft is being sent"))
    ;; It may have been sent between the look and the lock.
    (unless (%there? folder)
      (unlock! lock)
      (%gone))
    lock))

(define (%release! h)
  (when (%hold-held? h)
    (%hold-held?-set! h #f)
    (set! %holds (remq h %holds))
    (unlock! (%hold-lock h))
    (let ([b (%hold-buffer h)]) (when (buffers:live? b) (buffers:set-read-only! b (%hold-read-only? h))))))

(define (%holding b ask)
  (let ([folder (or (folder b) (%refuse "Not a draft"))])
    (let* ([lock (%lock! folder)] [h (%make-hold b lock (buffers:read-only? b) #t)] [handed-over? #f])
      (set! %holds (cons h %holds))
      (buffers:set-read-only! b #t)
      (mail/cleanup:after
        (lambda ()
          (let ([finish (ask folder)])
            (when finish
              (set! handed-over? #t)
              (%in-own-task (lambda () (mail/cleanup:after finish (lambda () (%release! h))))))))
        (lambda () (unless handed-over? (%release! h))))
      (void))))

(define %changed-text "The draft has changed; look at it again")

;; A draft is on disk as it reads before anything is made of it. Another
;; program can have changed the file, and the user chosen its text.
(define (%save! b text)
  (files:save-buffer b)
  (%check-read! b text))

;; A save of a buffer with no edits does not look whether its file changed; a
;; visit does, and reads it again. It waits for a save the user began, after
;; which the time is another.
(define (%check-read! b text)
  (let ([saved (mail/send:draft-saved (folder b))])
    (files:visit (files:path b))
    (unless (string=? text (%text b)) (%refuse %changed-text))
    (if (equal? saved (mail/send:draft-saved (folder b))) saved (%check-read! b text))))

(define %closing '())

(define (%close! b)
  (when (buffers:live? b)
    (mail/cleanup:after
      (lambda ()
        (set! %closing (cons b %closing))
        (buffers:set-modified! b #f)
        (undo:forget! b)
        (when (eq? b (views:buffer (layout:selected-view))) (layout:quit-view))
        (buffers:kill! b))
      (lambda () (set! %closing (remq b %closing)))))
  (changed))

;;; Making a draft

;; The text a draft was made with, for those the user has yet to change.
(define %made-as (make-weak-eq-hashtable))

(define (%new-name)
  (let ([id (make-message-id "example.org")])
    (let loop ([i 1]) (if (char=? (string-ref id i) #\@) (substring id 1 i) (loop (fx+ i 1))))))

;; A stranger's file could be named as the draft's own.
(define (%kept-name name) (if (string-ci=? name mail/send:draft-file-name) (string-append "attached " name) name))

(define (%write-new! folder name bytes) (path-last (files:write-new! folder name bytes %private)))

;; The draft's text comes last, so what a crash leaves without it is no draft.
(define (%create! headers body files)
  (let* ([folder (mail/send:make-draft-folder! (%new-name))] [lock (try-lock-file! (string-append folder "/" %lock-name) (lock-mode exclusive))])
    (mail/cleanup:after
      (lambda ()
        (guard (c [#t (guard (e [(error? e) (report e)]) (mail/send:delete-draft! folder)) (raise c)])
          (let* ([attached (let loop ([files files] [headers '()])
                             (if (null? files)
                                 (reverse headers)
                                 (loop (cdr files)
                                   (cons (cons "Attach" (%write-new! folder (%kept-name (car (car files))) ((cdr (car files))))) headers))))]
                 [text (draft-text (append headers attached) body)])
            (unless (string=? mail/send:draft-file-name (%write-new! folder mail/send:draft-file-name (string->utf8 text)))
              (error 'mail "The draft's name is taken" folder))
            (changed)
            (values folder text))))
      (let ([held? #t])
        (lambda ()
          (when held?
            (set! held? #f)
            (unlock! lock)))))))

(define (%line-end text start)
  (let loop ([i start]) (if (or (fx= i (string-length text)) (char=? (string-ref text i) #\newline)) i (loop (fx+ i 1)))))

;; Where the user writes first: a recipient when there is none, else the
;; text.
(define (%first-place text)
  (let loop ([start 0])
    (let ([end (%line-end text start)])
      (cond
        [(string=? (substring text start end) "To: ") end]
        [(fx= start end) (fxmin (fx+ end 1) (string-length text))]
        [else (loop (fxmin (fx+ end 1) (string-length text)))]))))

(define (%show! folder)
  (let ([b (files:visit (%draft-file folder))])
    (layout:switch-to-buffer b)
    b))

(define (%open-new! headers body files)
  (let-values ([(folder text) (%create! headers body files)])
    (let ([b (%show! folder)])
      (eq-hashtable-set! %made-as b text)
      (views:set-point! (layout:selected-view) (fx+ 1 (%first-place text)))
      b)))

(define (%signed body account)
  (let ([signature (and account (mail/store:account-signature account))])
    (if signature (string-append body "\n-- \n" signature "\n") body)))

(define (%check-strings who . strings)
  (for-each (lambda (s) (unless (string? s) (assertion-violation who "not a string" s))) strings))

(define (new! account to cc subject body)
  (define who 'mail/compose:new!)
  (unless (mail/store:account? account) (assertion-violation who "not an account" account))
  (%check-strings who to cc subject body)
  (%open-new! (list (cons "From" (car (mail/store:account-senders account))) (cons "To" to) (cons "Cc" cc) (cons "Subject" subject))
    (%signed (if (string=? body "") "\n" (string-append (clean-body body) "\n")) account) '()))

(define (%header headers name) (let ([h (assoc name headers)]) (if h (cdr h) "")))

(define %days '#("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
(define %months '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%day seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~a, ~a ~a ~a" (vector-ref %days (date-week-day d)) (date-day d) (vector-ref %months (fx- (date-month d) 1)) (date-year d))))

(define (%whole-message message)
  (let ([found #f])
    (mail/store:read-messages (list (mail/store:message-id message)) (lambda (m) (set! found m) #f))
    (or found (%refuse "This message is no longer here"))))

(define (%text-and-files message too-large)
  (if (mail/store:message-too-large? message)
      (too-large "This message is too large")
      (guard (c [(too-much-condition? c) (too-large (string-append "This message's HTML is " (condition-message c)))])
        (mail/parts:text-and-files (mail/store:message-parts message)))))

(define (%cut text)
  (if (fx> (string-length text) %most-quoted)
      (string-append (substring text 0 %most-quoted) (format "\n[Cut here: the text has ~:d characters]\n" (string-length text)))
      text))

(define (%sender-of message)
  (let-values ([(name address) (name-and-address (or (mail/store:message-header message "From") ""))])
    (clean-text (if (string=? name "") address name))))

(define (%account-of headers message)
  (let-values ([(name address) (name-and-address (%header headers "From"))])
    (or (mail/store:account-for-address address) (mail/store:message-account message))))

;; notmuch answers from an address no account of Tuna's has when only its
;; own settings know it.
(define (%from headers account)
  (let-values ([(name address) (name-and-address (%header headers "From"))])
    (if (or (mail/store:account-for-address address) (not account)) (%header headers "From") (car (mail/store:account-senders account)))))

(define (%check-message who v) (unless (mail/store:message? v) (assertion-violation who "not a message" v)))

(define (reply! message all?)
  (%check-message 'mail/compose:reply! message)
  (let* ([message (%whole-message message)]
         [headers ((if all? mail/store:reply-headers mail/store:reply-to-sender-headers) message)]
         [id (string-append "<" (mail/store:message-id message) ">")] [account (%account-of headers message)]
         [to (%header headers "To")] [cc (%header headers "Cc")] [subject (%header headers "Subject")])
    (when (fx> (fx+ (string-length to) (string-length cc)) %most-header)
      (%refuse "This message has too many recipients to answer"))
    (let-values ([(text files) (%text-and-files message (lambda (why) (values (string-append "[" why " to quote]\n") '())))])
      (%open-new!
        (append
          (list (cons "From" (%from headers account)) (cons "To" to))
          (if (string=? cc "") '() (list (cons "Cc" cc)))
          (list (cons "Subject" (clean-text subject 1000)))
          (if (message-id-in id) (list (cons "In-Reply-To" id)) '()))
        (%signed
          (format "\n\nOn ~a, ~a wrote:\n~a" (%day (or (mail/store:message-date message) 0)) (%sender-of message) (quoted-text (%cut text)))
          account)
        '()))))

(define (%starts-ci? s prefix)
  (let ([n (string-length prefix)]) (and (fx>= (string-length s) n) (string-ci=? prefix (substring s 0 n)))))

(define (%forward-headers message)
  (let* ([subject (clean-text (or (mail/store:message-header message "Subject") "") 1000)] [accounts (tables:entries mail/store:accounts)]
         [account (or (mail/store:message-account message) (and (pair? accounts) (cdar accounts)))])
    (unless account (%refuse "No mail account is defined; add one to mail/store:accounts"))
    (values account
      (list (cons "From" (car (mail/store:account-senders account))) (cons "To" "") (cons "Cc" "")
            (cons "Subject" (if (%starts-ci? subject "Fwd:") subject (string-append "Fwd: " subject)))))))

(define (%check-size size)
  (when (> size %most-bytes)
    (%refuse (format "The files are ~a, and Tuna sends up to ~a" (mail/parts:size-text size) (mail/parts:size-text %most-bytes)))))

(define (%carried message parts)
  (%check-size (fold-left (lambda (n part) (+ n (or (mail/store:part-size part) 0))) 0 parts))
  (map (lambda (part) (cons (mail/parts:file-name part) (lambda () (mail/store:part-bytes message part)))) parts))

(define (forward! message)
  (%check-message 'mail/compose:forward! message)
  (let ([message (%whole-message message)])
    (let-values ([(account headers) (%forward-headers message)] [(text files) (%text-and-files message (lambda (why) (%refuse (string-append why " to pass on as text; C-u f attaches it whole"))))])
      (%open-new! headers
        (%signed
          (string-append "\n\n---------- Forwarded message ----------\n"
            (apply string-append
              (map (lambda (name)
                     (let ([value (mail/store:message-header message name)])
                       (if (and value (not (string=? value ""))) (string-append name ": " (clean-text value %most-header) "\n") "")))
                   '("From" "Date" "Subject" "To" "Cc")))
            "\n" (%cut text))
          account)
        (%carried message files)))))

(define (forward-whole! message)
  (%check-message 'mail/compose:forward-whole! message)
  (let-values ([(account headers) (%forward-headers message)])
    (%open-new! headers (%signed "\n" account)
      (list (cons (files:safe-file-name (string-append (clean-text (or (mail/store:message-header message "Subject") "") 100) ".eml") "message.eml")
              (lambda () (mail/store:raw message)))))))

;; The copy here is on disk before the one in the Drafts folder goes. What
;; Tuna would not send is kept as a line, which sending names.
(define (edit! message)
  (%check-message 'mail/compose:edit! message)
  (unless (mail/store:in-folder? message (mail/store:role drafts)) (%refuse "This message is no draft"))
  (let* ([message (%whole-message message)] [raw (mail/store:raw message)]
         [header (lambda (name) (or (mail/store:message-header message name) ""))]
         [given (lambda (name value) (if (string=? value "") '() (list (cons name value))))])
    (let-values ([(text files) (%text-and-files message (lambda (why) (%refuse (string-append why " to edit as text"))))])
      (let ([b (%open-new!
                 (append
                   (list (cons "From" (header "From")) (cons "To" (header "To")) (cons "Cc" (header "Cc")))
                   (given "Bcc" (header "Bcc"))
                   (given "Reply-To" (header "Reply-To"))
                   (list (cons "Subject" (header "Subject")))
                   (given "In-Reply-To" (or (mail/store:header-value raw "In-Reply-To") "")))
                 text (%carried message files))])
        ;; Closed unchanged, it is still the user's own draft.
        (eq-hashtable-delete! %made-as b)
        (mail/store:remove-from-folder! (mail/store:message-id message) (mail/store:role drafts))
        b))))

;;; Sending

(define (%measured path)
  (cond
    [(not (file-exists? path)) "it is not there"]
    [(not (file-regular? path)) "it is no file"]
    [else (guard (c [(i/o-error? c) "it cannot be read"]) (call-with-port (open-file-input-port path) file-length))]))

(define (%build . arguments) (mail/on-thread:call (lambda () (apply draft->message arguments))))

(define (%attached folder draft)
  (let* ([given (draft-attachments draft)] [paths (map (lambda (path) (files:expanded-path path folder)) given)]
         [sizes (mail/on-thread:call (lambda () (map %measured paths)))])
    (for-each (lambda (path size) (when (string? size) (%refuse (format "Cannot attach ~a: ~a" (clean-text path) size)))) given sizes)
    (let ([size (apply + sizes)])
      (%check-size size)
      (values (map (lambda (path) (cons path (files:safe-file-name (path-last path) "attachment"))) paths) size))))

(define (%account draft)
  (let ([address (cdr (draft-from draft))])
    (or (mail/store:account-for-address address)
        (%refuse (format "From is ~a, which no account in mail/store:accounts has" address)))))

(define (%domain address)
  (let loop ([i (fx- (string-length address) 1)])
    (if (char=? (string-ref address i) #\@) (substring address (fx+ i 1) (string-length address)) (loop (fx- i 1)))))

;; Every send of a draft has this id, so two copies of a message that may
;; have gone out already are one to who gets them.
(define (%message-id folder draft)
  (let ([id (make-message-id (%domain (cdr (draft-from draft))))])
    (let loop ([i 0])
      (if (char=? (string-ref id i) #\@)
          (string-append "<" (mail/send:message-name folder) (substring id i (string-length id)))
          (loop (fx+ i 1))))))

(define (%without-brackets id) (substring id 1 (fx- (string-length id) 1)))

;; A message that has gone leaves its own id to answer to.
(define (%references draft)
  (let ([id (draft-in-reply-to draft)])
    (if (not id)
        '()
        (let ([original (guard (c [(mail/store:failed-condition? c) '()]) (mail/store:messages (list (%without-brackets id))))])
          (reply-references
            (if (null? original) "" (or (mail/store:header-value (mail/store:raw (car original)) "References") ""))
            id)))))

(define (%contains-ci? s part)
  (let ([m (string-length part)])
    (let loop ([i 0]) (and (fx<= (fx+ i m) (string-length s)) (or (string-ci=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

(define (%may-send? draft size)
  (and (or (not (string=? (draft-subject draft) "")) (ask:y-or-n? "This draft has no subject. Send? "))
       (or (pair? (draft-attachments draft))
           (not (exists (lambda (line) (%contains-ci? line "attach")) (own-lines (draft-body draft))))
           (ask:y-or-n? "The text says \"attach\", and nothing is attached. Send? "))
       (or (<= size %asked-from)
           (ask:y-or-n?
             (format "The files are ~a; many servers refuse more than ~a. Send? " (mail/parts:size-text size) (mail/parts:size-text %asked-from))))))

(define (%earlier-item folder question proceed)
  (let* ([item (mail/send:draft-item folder)] [state (and item (mail/send:item-state item))])
    (cond
      [(memq state (list (mail/send:state queued) (mail/send:state submitting))) (%refuse "This draft is in the outbox")]
      [(eq? state (mail/send:state accepted)) (%refuse "This draft was sent")]
      [(and question (eq? state (mail/send:state unknown)) (not (ask:y-or-n? question))) #f]
      [else (proceed item)])))

(define (%cancel! item) (when item (guard (c [(error? c) (report c)]) (mail/send:cancel item))))

(define (%send! b question)
  (%holding b
    (lambda (folder)
      (%earlier-item folder question
        (lambda (earlier)
          (let* ([text (%text b)] [draft (parse-draft text)] [account (%account draft)] [recipients (draft-recipients draft)])
            (when (null? recipients) (%refuse "This draft has no recipient"))
            (mail/store:require-folder! account (mail/store:role sent))
            (let-values ([(files size) (%attached folder draft)])
              (and (%may-send? draft size)
                   (let ([saved (%save! b text)])
                     (eq-hashtable-delete! %made-as b)
                     (lambda ()
                       (mail/send:submit account (%build text (%message-id folder draft) (%references draft) files)
                         (cdr (draft-from draft)) recipients (and (draft-in-reply-to draft) (%without-brackets (draft-in-reply-to draft)))
                         folder saved)
                       ;; What goes out is the draft as it now reads, so an
                       ;; earlier send of it must not.
                       (%cancel! earlier)
                       (%close! b)))))))))))

(define (%current-draft)
  (let ([b (buffers:current)]) (if (and b (folder b)) b (%refuse "Not a draft"))))

(define (send!) (%send! (%current-draft) "It may have gone out already. Send it? "))

;; For a message that may have gone out, of which the user has been asked.
(define (send-again! folder)
  (%check-folder 'mail/compose:send-again! folder)
  (%send! (visit! folder) #f))

(define (put-away!)
  (let ([b (%current-draft)])
    (%holding b
      (lambda (folder)
        (%earlier-item folder "It may have gone out already. Move it to Drafts? "
          (lambda (earlier)
            (let* ([text (%text b)] [draft (parse-draft text)] [account (%account draft)] [role (mail/store:role drafts)])
              (mail/store:require-folder! account role)
              (let-values ([(files size) (%attached folder draft)])
                (let ([saved (%save! b text)])
                  (eq-hashtable-delete! %made-as b)
                  (lambda ()
                    (mail/store:insert! account role
                      (%build text (make-message-id (%domain (cdr (draft-from draft)))) (%references draft) files) '("+draft" "-unread"))
                    (%cancel! earlier)
                    (let ([changed? (not (equal? saved (mail/send:draft-saved folder)))])
                      (unless changed? (mail/send:delete-draft! folder))
                      (%close! b)
                      (ask:message
                        (if changed?
                            "Copied the draft to Drafts; it was changed meanwhile, so it is kept here too"
                            "Moved the draft to Drafts")))))))))))))

(define (discard!)
  (let ([b (%current-draft)])
    (%holding b
      (lambda (folder)
        (%earlier-item folder #f
          (lambda (earlier)
            (let ([text (%text b)])
              (%check-read! b text)
              (and (ask:y-or-n?
                     (if (and earlier (eq? (mail/send:item-state earlier) (mail/send:state unknown)))
                         "It may have gone out already. Throw this draft away? "
                         "Throw this draft away? "))
                   (begin
                     ;; The question may have stood for long.
                     (%check-read! b text)
                     (lambda ()
                       (%cancel! earlier)
                       (mail/send:delete-draft! folder)
                       (%close! b)
                       (ask:message "Threw the draft away")))))))))))

;; For a message that may have gone out, and that the user knows did. What
;; was written in its draft since is only there. The draft is opened, since
;; only an open file's undo log can be deleted.
(define (went-out! item)
  (let* ([folder (mail/send:item-draft item)] [there? (and folder (%there? folder))] [lock (and there? (%lock! folder))]
         [b (and there? (files:visit (%draft-file folder)))])
    (mail/cleanup:after
      (lambda ()
        (let ([changed? (and there? (or (buffers:modified? b) (mail/send:draft-changed? item)))])
          (when (or (not changed?) (ask:y-or-n? "You changed the draft since it was sent. Delete it? "))
            (mail/send:note-sent! item)
            (when changed? (mail/send:delete-draft! folder))
            (when (and there? (not (%there? folder))) (%close! b)))))
      (lambda ()
        (when lock
          (unlock! lock)
          (set! lock #f))))))

;;; Attaching

(define (%line-end-at doc p)
  (let ([end (fx- (document:length doc) 1)])
    (let loop ([p p]) (if (or (fx= p end) (eqv? (document:token doc p) #\newline)) p (loop (fx+ p 1))))))

(define (%header-end doc)
  (let ([end (fx- (document:length doc) 1)])
    (let loop ([start 1])
      (let ([next (%line-end-at doc start)])
        (cond
          [(ends-headers? (document:text doc start next)) start]
          [(fx= next end) end]
          [else (loop (fx+ next 1))])))))

(define (%line-of name value) (string-append name ": " value "\n"))

(define (%attach-line! b value)
  (unless (attachable-path? value) (%refuse (format "A line cannot hold this file's name: ~a" (clean-text value))))
  (let* ([doc (buffers:document b)] [end (fx- (document:length doc) 1)] [at (%header-end doc)]
         [open-line? (and (fx= at end) (fx> at 1) (not (eqv? (document:token doc (fx- at 1)) #\newline)))])
    (buffers:insert! b at (string-append (if open-line? "\n" "") (%line-of "Attach" value)))
    (void)))

(define (attach! path)
  (%check-strings 'mail/compose:attach! path)
  (let ([b (%current-draft)] [path (files:expanded-path path)])
    (cond
      [(file-directory? path) (%refuse (format "~a is a folder" (files:abbreviated-path path)))]
      [(not (file-exists? path)) (%refuse (format "~a is not there" (files:abbreviated-path path)))])
    (%attach-line! b (files:abbreviated-path path))))

;; The file's bytes come from the browser meanwhile, so the draft may have
;; been sent, and its folder be gone.
(define (%put-media! media)
  (let* ([b (%current-draft)] [folder (folder b)])
    (for-each
      (lambda (m)
        (let ([bytes (editing:media-bytes m)] [name (files:safe-file-name (editing:media-name m) "attachment")])
          (buffers:check-takes-text 'mail/compose:attach! b 1 1)
          (unless (and (buffers:live? b) (%there? folder)) (%gone))
          (%attach-line! b (%write-new! folder (%kept-name name) bytes))))
      media)))

(define (%media-handler type) %put-media!)

;;; Completing addresses

;; Reading them takes seconds in a large mailbox, so each draft reads them
;; once: a vector once read, else reading or why it failed.
(define %addresses (make-weak-eq-hashtable))

;; notmuch refuses every reading until the first inbox of a new account has
;; made the index.
(define (%index-to-come?)
  (and (exists mail/accounts:expected (mail/accounts:in-use))
       (guard (c [(mail/store:failed-condition? c) #t]) (mail/store:count "*") #f)))

(define (%forget-unfetched!)
  (vector-for-each (lambda (b) (when (eq? (eq-hashtable-ref %addresses b #f) 'unfetched) (eq-hashtable-delete! %addresses b)))
    (hashtable-keys %addresses)))

(define (%read-addresses! b)
  (eq-hashtable-set! %addresses b 'reading)
  (%in-own-task
    (lambda ()
      (let ([found (guard (c [(mail/store:failed-condition? c) (if (%index-to-come?) 'unfetched (condition-message c))])
                     (list->vector (map (lambda (a) (clean-text a)) (mail/store:addresses))))])
        (when (buffers:live? b) (eq-hashtable-set! %addresses b found))))))

(define (%own-addresses)
  (list->vector (apply append (map (lambda (e) (mail/store:account-senders (cdr e))) (tables:entries mail/store:accounts)))))

(define (%addresses-for b name)
  (if (string=? name "From")
      (%own-addresses)
      (let ([found (eq-hashtable-ref %addresses b #f)] [asked? (memq (commands:this-command) (list completion:complete-at-point complete))])
        (cond
          [(vector? found) found]
          [else
           (when (or (not found) (string? found) (eq? found 'unfetched)) (%read-addresses! b))
           (when asked?
             (ask:message
               (cond
                 [(string? found) (format "Could not read the addresses: ~a" found)]
                 [(eq? found 'unfetched) "No addresses to complete until the inbox is fetched"]
                 [else "Reading the addresses you write to…"])))
           #f]))))

(define (%person-at doc point)
  (if (fx> point (%header-end doc))
      (values #f #f #f)
      (let* ([start (fxmax 1 (document:line-start doc (document:line doc point)))] [end (%line-end-at doc point)]
             [text (document:text doc start end)] [n (string-length text)] [at (fx- point start)]
             [colon (let loop ([i 0]) (cond [(fx= i n) #f] [(char=? (string-ref text i) #\:) i] [else (loop (fx+ i 1))]))]
             [name (and colon (find (lambda (name) (string-ci=? name (substring text 0 colon))) '("From" "To" "Cc" "Bcc")))])
        (if (not (and name (fx> at colon)))
            (values #f #f #f)
            (let loop ([i (fx+ colon 1)] [from (fx+ colon 1)] [quoted? #f])
              (let ([c (and (fx< i n) (string-ref text i))])
                (cond
                  [(or (not c) (and (char=? c #\,) (not quoted?)))
                   (if (fx<= at i)
                       (let ([from (let skip ([p from]) (if (and (fx< p at) (char-whitespace? (string-ref text p))) (skip (fx+ p 1)) p))])
                         (values name (fx+ start from) (fx+ start i)))
                       (loop (fx+ i 1) (fx+ i 1) #f))]
                  [else (loop (fx+ i 1) from (if (char=? c #\") (not quoted?) quoted?))])))))))

(completion:define-category address-category "Addresses to write to or from, valued by the text of each.")

(define (%header-of-people) (let ([view (views:current)]) (%person-at (buffers:document (views:buffer view)) (views:point view))))

(define (address-region)
  (let-values ([(name start end) (%header-of-people)])
    (let ([found (and name (%addresses-for (buffers:current) name))])
      (and found
           (completion:region start end
             (list (completion:source (candidates (lambda (prefix) found)) (category address-category) (in-order)
                     (styles (list completion:any-order)))))))))

(commands:define-command (complete)
  "Completes the address at point in From, To, Cc or Bcc; elsewhere in a draft, does what TAB does in other text."
  (let-values ([(name start end) (%header-of-people)])
    (if name (completion:complete-at-point) (commands:run editing:indent-for-tab-command))))

;;; The drafts there are

(define (visit! folder)
  (%check-folder 'mail/compose:visit! folder)
  (unless (%there? folder) (%gone))
  (%show! folder))

(define (%file-start path bytes)
  (guard (c [(i/o-error? c) ""])
    (utf8->string
      (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-n p bytes)]) (if (eof-object? b) #vu8() b)))))))

(define %header-bytes 65536)

(define (subject folder)
  (%check-folder 'mail/compose:subject folder)
  (let* ([path (%draft-file folder)] [b (and (%there? folder) (files:buffer-visiting path))])
    (clean-text (header-value (if b (%text b) (%file-start path %header-bytes)) "Subject"))))

(define (%names) (if (file-directory? mail/send:drafts-folder) (directory-list mail/send:drafts-folder) '()))

(define (%modified-at folder) (guard (c [(i/o-error? c) (make-time 'time-utc 0 0)]) (file-modification-time (%draft-file folder))))

(define (drafts)
  (let* ([sent (map mail/send:item-draft (mail/send:items))]
         [found (filter (lambda (folder) (and (not (member folder sent)) (%there? folder)))
                        (map (lambda (name) (string-append mail/send:drafts-folder "/" name)) (%names)))])
    (map cdr (list-sort (lambda (a b) (time>? (car a) (car b))) (map (lambda (folder) (cons (%modified-at folder) folder)) found)))))

;; A Tuna that ended while it made a draft, or threw one away, left files
;; that nothing shows.
(define (%delete-unfinished!)
  (for-each
    (lambda (name)
      (let ([folder (string-append mail/send:drafts-folder "/" name)])
        (when (and (file-directory? folder #f) (not (%there? folder))) (%delete-unheld! folder))))
    (%names)))

;;; A draft's buffer

(define (%base-name subject) (string-append "*draft: " (if (string=? subject "") "no subject" subject) "*"))

(define (%name! b)
  (let* ([base (%base-name (clean-text (header-value (%text b) "Subject") 80))] [name (buffers:name b)] [n (string-length base)])
    (unless (and (fx>= (string-length name) n) (string=? base (substring name 0 n)))
      (buffers:rename! b (buffers:free-name base)))))

(define (%unchanged-new? b)
  (let ([made (eq-hashtable-ref %made-as b #f)])
    (and made (string=? made (%text b))
         (string=? made (%file-start (files:path b) (fx+ 1 (bytevector-length (string->utf8 made))))))))

;; Another Tuna sent it or threw it away, and what was written here since
;; is only here.
(define (%close-gone? b folder)
  (case (ask:multiple-choice "This draft was sent or deleted elsewhere. Close it? "
          (list (ask:option "y" "yes" 'close) (ask:option "n" "no" 'stay) (ask:option "k" "keep its text as a draft" 'keep)))
    [(close) (buffers:set-modified! b #f) (undo:forget! b) #t]
    [(keep)
     ;; The folder's name names the message, and one may have gone out.
     (let ([folder (mail/send:make-draft-folder! (%new-name))])
       (files:write-new! folder mail/send:draft-file-name (string->utf8 (%text b)) %private)
       (buffers:set-modified! b #f)
       (undo:forget! b)
       (changed)
       #t)]
    [else #f]))

;; Another Tuna may be sending it.
(define (%delete-unheld! folder)
  (let ([lock (try-lock-file! (string-append folder "/" %lock-name) (lock-mode exclusive))])
    (when lock
      (mail/send:delete-draft! folder)
      (unlock! lock)
      (changed))))

;; Before files asks of unsaved text.
(define (%keep-on-disk b)
  (let ([folder (and (not (memq b %closing)) (folder b))])
    (cond
      [(not folder) #t]
      [(%held? b) (ask:message "This draft is being sent") #f]
      [(not (%there? folder)) (%close-gone? b folder)]
      [(%unchanged-new? b)
       (undo:forget! b)
       (%delete-unheld! folder)
       #t]
      [else (files:save-buffer b) #t])))

(define (%spans view client start end)
  (let ([b (views:buffer view)])
    (if (not (and b (eq? (modes:major-mode b) mode)))
        '()
        (let* ([doc (buffers:document b)] [stop (fxmin end (%header-end doc))])
          (cons (list start end (list (cons 'face "mail.draft")))
            (let loop ([p 1] [line 1] [found '()])
              (cond
                [(fx>= p stop) (reverse found)]
                [(eqv? (document:token doc p) #\newline) (loop (fx+ p 1) (fx+ p 1) found)]
                [(and line (eqv? (document:token doc p) #\:))
                 (loop (fx+ p 1) #f
                   (if (fx>= line start) (cons (list line (fx+ p 1) (list (cons 'face faces:shadow))) found) found))]
                [else (loop (fx+ p 1) line found)])))))))

(define (%set-up!)
  (let ([b (buffers:current)])
    ;; A space ends the line above a signature.
    (options:set-local! files:trim-trailing-whitespace? #f)
    (hooks:add-local! editing:media-handlers %media-handler)
    (hooks:add-local! completion:find-region address-region)
    (when (folder b)
      (%name! b)
      ;; A restart opens drafts before init.ss has named the accounts.
      (when (pair? (tables:entries mail/store:accounts)) (%read-addresses! b)))))

;; A save can make again the folder of a draft another Tuna has sent, once
;; the user has said so, and only then is there a folder for the name.
(define %gone-at-save (make-weak-eq-hashtable))

(define (%note-gone! b)
  (let ([folder (folder b)])
    (if (and folder (not (%there? folder))) (eq-hashtable-set! %gone-at-save b #t) (eq-hashtable-delete! %gone-at-save b))))

(define (%note-saved b)
  (let ([folder (folder b)])
    (when (and folder (eq-hashtable-contains? %gone-at-save b))
      (eq-hashtable-delete! %gone-at-save b)
      (mail/send:renew-message-name! folder))
    (when (and folder (eq? (modes:major-mode b) mode))
      (%name! b)
      (changed))))

;; A restart opens the drafts that were open, before or after this module is
;; there.
(define (%take-up! b) (when (and (folder b) (not (eq? (modes:major-mode b) mode))) (modes:set-major-mode mode b)))

(define (%draft-path? path) (string=? (path-last path) mail/send:draft-file-name))

(hooks:add! mode-hook %set-up!)
(hooks:add! mail/store:changed %forget-unfetched!)
(hooks:add! files:after-visit %take-up! 10)
(hooks:add! files:before-save %note-gone!)
(hooks:add! files:after-save %note-saved)
(hooks:add! files:recent-excluded %draft-path?)
(hooks:add! buffers:kill-queries %keep-on-disk -10)
(tables:set! views:span-sources %spans 0)
(tables:set! web:stylesheets 'mail-compose "compose.css")
(%in-own-task %delete-unfinished!)
(for-each %take-up! (files:buffers))
