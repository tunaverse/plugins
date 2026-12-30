#!tuna
(plugin mail)
(import (buffers) (modes) (views) (editing) (undo) (keys) (commands) (layout) (hooks) (options) (tables) (saved) (ask) (files)
        (document) (rich-text) (browse-url)
        (mail store) (mail sync) (mail send) (mail list) (mail view) (mail compose) (mail accounts) (mail setup) (mail questions) (mail folders) (mail cleanup) (mail holding)
        (only (mail html) clean-text) (only (mail draft) mailto-fields))

(define %self (current-owner))

(saved:define-saved %searches '() (lambda (v) (and (list? v) (for-all string? v))))

(define (%has-mail?)
  (and (pair? (tables:entries mail/store:accounts))
       (guard (c [(mail/store:failed-condition? c) #f])
         (> (mail/store:count "*") 0))))

;;; Lines above the lists

(define %set-up-lines '())

(define (%problem-lines)
  (let ([n (mail/setup:problems)])
    (if (fx= n 0)
        '()
        (list (mail/list:problem-line (format "Mail set-up: ~a problem~a" n (if (fx= n 1) "" "s")) mail/setup:show!)))))

(define (%draft-of item)
  (let ([draft (mail/send:item-draft item)]) (and draft (file-directory? draft) draft)))

(define (%visit! draft) (mail/holding:keys-while (lambda () (mail/compose:visit! draft))))

(define (%subject-or-people item)
  (let* ([draft (%draft-of item)] [subject (if draft (mail/compose:subject draft) "")] [people (or (mail/send:item-recipients item) '())])
    (cond
      [(not (string=? subject "")) subject]
      [(pair? people) (format "to ~a~a" (car people) (if (null? (cdr people)) "" (format " and ~a more" (length (cdr people)))))]
      [else "no subject"])))

;; The only copy of a message whose draft has gone is the outbox's.
(define (%drop-draftless! item)
  (when (ask:y-or-n? "Its draft has gone. Delete the message? ") (mail/send:cancel item)))

(define (%open-failed! item)
  (let ([draft (%draft-of item)]) (if draft (%visit! draft) (%drop-draftless! item))))

(define (%settle-unknown! item)
  (let ([draft (%draft-of item)])
    (case (ask:multiple-choice "It may have gone out already. What now? "
            (append
              (list (ask:option "s" "send it again" 'send))
              (if draft (list (ask:option "o" "open the draft" 'open)) '())
              (list (ask:option "w" "it went out" 'went))))
      [(send) (if draft (mail/compose:send-again! draft) (mail/send:retry item))]
      [(open) (%visit! draft)]
      [(went) (mail/compose:went-out! item)])))

(define (%sentence text) (if (memv (string-ref text (fx- (string-length text) 1)) '(#\. #\? #\!)) text (string-append text ".")))

(define (%outbox-line item)
  (let* ([subject (%subject-or-people item)] [reason (or (mail/send:item-error item) "")]
         [problem (lambda (said) (format "~a: ~a ~a" said (%sentence subject) reason))])
    (case (mail/send:item-state item)
      [(failed) (mail/list:problem-line (problem "Not sent") (lambda () (%open-failed! item)))]
      [(unknown) (mail/list:problem-line (problem "May have been sent") (lambda () (%settle-unknown! item)))]
      [(accepted) (mail/list:problem-line (string-append "Sent, but " reason) (lambda () (mail/send:retry item)))]
      [else (mail/list:line (string-append "Being sent: " subject) (lambda () (ask:message "This draft is in the outbox")))])))

;; An item is accepted, with nothing wrong, while its copy is filed.
(define (%needs-user? item)
  (case (mail/send:item-state item)
    [(failed unknown) #t]
    [(accepted) (and (mail/send:item-error item) #t)]
    [else #f]))

(define %most-drafts 100)

(define (%draft-lines)
  (let* ([drafts (mail/compose:drafts)] [older (fxmax 0 (fx- (length drafts) %most-drafts))])
    (append
      (map (lambda (draft)
             (let ([subject (mail/compose:subject draft)])
               (mail/list:line (string-append "Draft: " (if (string=? subject "") "no subject" subject)) (lambda () (%visit! draft)))))
           (list-head drafts (fx- (length drafts) older)))
      (if (fx> older 0)
          (list (mail/list:line (format "~:d older drafts are in ~a" older (files:abbreviated-path mail/send:drafts-folder))
                  (lambda () (layout:switch-to-buffer (files:visit mail/send:drafts-folder)))))
          '()))))

;; A message on its way shows above the drafts alone: above the inbox its
;; line would move every row down and, a second later, up again.
(define (%tell-of-writing!)
  (let ([inbox (mail/list:open-buffer mail/list:inbox)] [drafts (mail/list:open-buffer mail/list:drafts)])
    (when inbox
      (mail/list:set-lines! inbox (append (map %outbox-line (filter %needs-user? (mail/send:items))) %set-up-lines)))
    (when drafts
      (mail/list:set-lines! drafts (append (map %outbox-line (mail/send:items)) (%draft-lines))))))

(define (%tell-of-problems!)
  (mail/setup:refresh!)
  (set! %set-up-lines (%problem-lines))
  (%tell-of-writing!))

;; The draft wanted is most often the one written last, which is the first
;; line of its list, and not a thread.
(define (%show-search! search . display)
  (let* ([open? (mail/list:open-buffer search)]
         [b (apply mail/list:show! (mail/list:saved-search-name search) (mail/list:saved-search-query search)
              (mail/list:saved-search-hidden? search) display)])
    (%tell-of-writing!)
    (when (and (not open?) (eq? search mail/list:drafts)) (mail/list:to-top! b))))

;;; A list whose inbox has not come

;; The addresses whose inboxes are awaited, and what shows then for a user
;; who waits at the accounts.
(define %awaited #f)

(define %arrivals 0)

(define (%await! accounts show) (set! %awaited (cons (map mail/accounts:address accounts) show)))

;; notmuch makes the index only once an inbox has come, and until then
;; refuses every reading.
(define (%count-or-none query) (guard (c [(mail/store:failed-condition? c) #f]) (mail/store:count query)))

;; An account that is told of as fetching the rest has its inbox, though it
;; can be empty.
(define (%inbox-to-come? accounts query)
  (and (pair? accounts)
       (let ([n (%count-or-none query)])
         (or (not n)
             (and (= n 0) (not (exists (lambda (a) (eq? (mail/sync:account-stage a) 'rest)) accounts)))))))

;; The accounts stand where the list would, since they tell how far the
;; fetch is, or why it failed and what to do. An inbox that came while this
;; was decided is not waited for.
(define (%accounts-instead! accounts arrivals show . display)
  (cond
    [(not (fx= arrivals %arrivals)) (show)]
    [else
     (unless (null? accounts)
       (%await! accounts show)
       (cond
         [(not (or (mail/sync:running?) (mail/accounts:changing?)))
          (ask:message "The first fetch is not over; G goes on with it")]
         [(not (exists (lambda (a) (eq? (mail/sync:account-stage a) 'rest)) accounts))
          (ask:message "The inbox is being fetched; it opens when it is here")]))
     (apply mail/setup:show! display)]))

(define (%list-when-inbox-here! accounts query show . display)
  (let ([arrivals %arrivals] [pending (filter mail/accounts:expected accounts)])
    (if (%inbox-to-come? pending query)
        (apply %accounts-instead! pending arrivals show display)
        (show))))

(define (%show-mail-inbox!)
  (%show-search! mail/list:inbox)
  (%tell-of-problems!))

;; The list of drafts holds those on this computer too, which no fetch
;; brings, so it waits only for the index.
(define (%open-search! search . display)
  (let ([show (lambda () (apply %show-search! search display))])
    (if (and (eq? search mail/list:drafts) (exists mail/accounts:expected (mail/accounts:in-use)) (%count-or-none "*"))
        (show)
        (apply %list-when-inbox-here! (mail/accounts:in-use) "*" show display))))

;; A Tuna that ended between a move of mail and its index left notmuch
;; behind the files, so the inbox is indexed as well as shown.
(commands:define-command (mail)
  "Shows the inbox of every account, or, when there is no mail to read, the accounts: to add one, to see what is wrong, or how far the first fetch is."
  (cond
    [(%has-mail?)
     (%show-search! mail/list:inbox)
     (%tell-of-problems!)
     (unless (mail/accounts:missing-folder) (mail/store:index!))]
    [(null? (tables:entries mail/store:accounts)) (mail/setup:show!)]
    [else
     (let ([arrivals %arrivals])
       (mail/setup:refresh!)
       (let ([pending (filter mail/accounts:expected (mail/accounts:in-use))])
         (cond
           [(or (> (mail/setup:problems) 0) (pair? pending)) (%accounts-instead! pending arrivals %show-mail-inbox!)]
           [else
            (mail/store:index!)
            (%show-mail-inbox!)])))])
  (void))

(commands:define-command (accounts)
  "Shows the mail accounts, what is wrong with them, and the mail folder, to add, change or remove them there."
  (mail/setup:show!))

(define (%current-in? mode) (let ([b (buffers:current)]) (and b (eq? (modes:major-mode b) mode))))

(define (%list-buffer who)
  (unless (%current-in? mail/list:mode) (error who "Not a list of mail"))
  (buffers:current))

(define (%thread-buffer who)
  (unless (%current-in? mail/view:mode) (error who "Not a thread"))
  (buffers:current))

(commands:define-command (refresh)
  "In a list or a thread, indexes the mail that has arrived and reads it again; in the accounts, checks them again."
  (cond
    [(%current-in? mail/setup:mode) (mail/accounts:prepare!) (%tell-of-problems!)]
    [(%current-in? mail/view:mode)
     (let ([b (buffers:current)])
       (mail/store:index!)
       (mail/view:refresh! b))]
    [else
     (let ([b (%list-buffer 'mail:refresh)])
       (mail/store:index!)
       (mail/list:refresh! b))]))

(commands:define-command (sync [stop? (and (commands:prefix-argument) #t)])
  "Fetches mail, or with STOP?, stops a fetch, which the next one goes on from."
  (if stop? (mail/sync:stop) (mail/sync:run)))

(define (%read-saved-search)
  (ask:multiple-choice "Go to: "
    (map (lambda (e) (ask:option (car e) (mail/list:saved-search-name (cdr e)) (cdr e)))
         (tables:entries mail/list:saved-searches))))

(commands:define-command (go-to-list [search (%read-saved-search)])
  "Shows the list of SEARCH, read by its key in mail/list:saved-searches."
  (%open-search! search)
  (void))

(hooks:define-hook entered
  "Called with no arguments when the selected view turns to mail, a list, a thread, a message as it was sent, a draft or the accounts, from another buffer. A prompt or another locked view, the panel of lists, and any view of a dedicated region, as a sidebar's panels are, count as neither. An entry must not pause.")

(define %mail-modes (list mail/list:mode mail/view:mode mail/view:raw-mode mail/setup:mode mail/compose:mode))

(define %in-mail? #f)

(define %mail-view #f)

(define (%mode-in view) (let ([b (views:buffer view)]) (and b (modes:major-mode b))))

;; A prompt and a closed sidebar panel give the selection back. Were that
;; a turn to mail, closing a panel would open the panel of lists in its
;; place.
(define (%aside? view)
  (let ([part (layout:view-node view)])
    (if part
        (or (layout:locked? part) (layout:dedicated? (layout:region-of part)))
        (let ([part (layout:popup-node view)]) (and part (layout:locked? part))))))

(define (%follow-user!)
  (let* ([view (layout:selected-view)] [b (views:buffer view)] [mode (%mode-in view)] [mail? (and (memq mode %mail-modes) #t)])
    (unless (or (not (or mail? %in-mail?)) (eq? mode mail/folders:mode) (%aside? view))
      (let ([entered? (and mail? (not %in-mail?))])
        (set! %in-mail? mail?)
        (when mail? (set! %mail-view view))
        (when entered? (entered))
        (cond
          [(eq? mode mail/list:mode) (mail/folders:select! b)]
          [(eq? mode mail/view:mode) (mail/folders:select! (mail/view:list-buffer b))])))))

;; A raise here would skip the advice inside, which draws every client.
(define (%end-batch ended)
  (guard (c [(not (cancelled? c)) (report c)]) (%follow-user!))
  (ended))

(commands:define-command (show-folders)
  "Shows the panel of mail's lists, each with its unread messages counted, and leaves the selected view selected."
  (layout:display-buffer (mail/folders:buffer))
  (void))

(define (%in-mail-view b)
  (if (and (memq %mail-view (layout:selection-order)) (not (eq? (%mode-in %mail-view) mail/folders:mode)))
      (begin (layout:select! %mail-view) (layout:switch-to-buffer b))
      (layout:select! (layout:display-buffer b layout:use-other-view))))

(commands:define-command (open-folder [search (mail/folders:chosen-search)])
  "Shows the list of SEARCH, by default of the row at point or clicked, in the view that showed mail last, or else in another view."
  (%open-search! search %in-mail-view)
  (void))

(define (%show-query! query hidden?)
  (let ([query (if (for-all char-whitespace? (string->list query)) "*" query)])
    (%list-when-inbox-here! (mail/accounts:in-use) "*" (lambda () (mail/list:show! query query hidden?)))
    (void)))

(define (%read-query hidden? initial)
  (ask:line-with-history (if hidden? "Search mail, trash and spam too: " "Search mail: ") initial %searches))

(commands:define-command (search [(query hidden?) (let ([hidden? (and (commands:prefix-argument) #t)]) (values (%read-query hidden? #f) hidden?))])
  "Lists the threads notmuch's QUERY finds, with HIDDEN? those in the trash and spam too."
  (%show-query! query hidden?))

(commands:define-command (change-search [(query hidden?)
                                         (let* ([b (%list-buffer 'mail:change-search)] [hidden? (mail/list:shows-hidden? b)])
                                           (values (%read-query hidden? (mail/list:query b)) hidden?))])
  "Lists the threads QUERY finds, read starting as the current list's; with HIDDEN?, as that list is, those in the trash and spam too."
  (%show-query! query hidden?))

(define (%show-thread! thread list display)
  (or (mail/view:show! thread list display)
      (begin
        (ask:message "This thread is no longer here")
        (mail/list:refresh! list)
        #f)))

(define (%in-this-view b) (layout:switch-to-buffer b) (layout:selected-view))

(define (%in-other-view b) (let ([view (layout:display-buffer b layout:display-in-other-view)]) (layout:select! view) view))

(define (%beside b) (layout:display-buffer b layout:display-in-other-view))

(define (%open-at-point! who display)
  (let* ([b (%list-buffer who)] [view (views:current)] [act (mail/list:line-act view)])
    (cond
      [act (act)]
      [(mail/list:thread-at view) => (lambda (thread) (%show-thread! thread b display))]
      [else (error who "No thread here")])
    (void)))

;; A thread with two drafts of one search opens as a thread, where the one
;; meant can be told.
(define (%edit-row! thread)
  (let ([ids (mail/store:thread-matched-ids thread)])
    (if (fx= (length ids) 1)
        (mail/holding:keys-while
          (lambda ()
            (let ([found (mail/store:messages ids)])
              (if (null? found) (ask:message "This thread is no longer here") (mail/compose:edit! (car found))))))
        (%open-at-point! 'mail:open %in-this-view))))

(commands:define-command (open)
  "Opens the thread at point, or does what another line says, such as showing more threads. In a list of drafts, goes on with the draft at point."
  (let ([thread (and (mail/list:of-role? (%list-buffer 'mail:open) (mail/store:role drafts)) (mail/list:thread-at (views:current)))])
    (if thread (%edit-row! thread) (%open-at-point! 'mail:open %in-this-view))
    (void)))

(commands:define-command (open-in-other-view)
  "Opens the thread at point in another view and selects that view."
  (%open-at-point! 'mail:open-in-other-view %in-other-view))

(commands:define-command (display)
  "Shows the thread at point in another view, leaving the list's selected and the thread's messages unread."
  (%open-at-point! 'mail:display %beside))

;; A view whose part was deleted shows its buffer until the batch ends.
(define (%on-screen? b) (exists layout:view-node (views:showing b)))

;; The thread left is closed, as notmuch.el closes it, or reading a list
;; to its end would leave a buffer a thread.
(define (%go-to-neighbour! who n)
  (unless (fx= n 0)
    (let* ([b (%thread-buffer who)] [list (mail/view:list-buffer b)])
      (unless (buffers:live? list) (error who "The list this thread was opened from is closed"))
      (let ([thread (mail/list:neighbour list (mail/view:thread-id b) n)])
        (if (not thread)
            (ask:message (if (fx> n 0) "No next thread" "No previous thread"))
            (let ([shown (%show-thread! thread list
                           (lambda (new) (mail/list:select! list (mail/store:thread-id thread)) (%in-this-view new)))])
              (when (and shown (not (eq? shown b)) (buffers:live? b) (not (%on-screen? b)))
                (buffers:kill! b))))))
    (void)))

(commands:define-command (next-thread [n (commands:prefix-number)])
  "Opens the thread N rows down in the list this one was opened from, and closes this one."
  (%go-to-neighbour! 'mail:next-thread n))

(commands:define-command (previous-thread [n (commands:prefix-number)])
  "Opens the thread N rows up in the list this one was opened from, and closes this one."
  (%go-to-neighbour! 'mail:previous-thread (fx- n)))

(define (%go-to-message! who n)
  (%thread-buffer who)
  (unless (mail/view:go-to-message! (views:current) n)
    (ask:message (if (fx> n 0) "No next message" "No previous message"))))

(commands:define-command (next-message [n (commands:prefix-number)])
  "Moves point to the heading of the Nth message after point."
  (%go-to-message! 'mail:next-message n))

(commands:define-command (previous-message [n (commands:prefix-number)])
  "Moves point to the heading of its message, or from there to the heading of the Nth before it."
  (%go-to-message! 'mail:previous-message (fx- n)))

(define (%message-at-point who)
  (%thread-buffer who)
  (or (mail/view:message-at (views:current)) (error who "No message here")))

(commands:define-command (toggle-form)
  "Shows the message at point in its next form, formatted text, as its sender designed it or plain text, until its thread closes."
  (mail/view:toggle-form! (%message-at-point 'mail:toggle-form))
  (void))

(commands:define-command (show-raw)
  "Shows the message at point as it was sent, with all its headers."
  (mail/view:show-raw! (%message-at-point 'mail:show-raw))
  (void))

(commands:define-command (save-attachments)
  "Saves every attachment of the message at point in one folder, the pictures in its text among them."
  (mail/view:save-parts! (%message-at-point 'mail:save-attachments)))

(commands:define-command (load-pictures)
  "Loads the pictures the message at point shows from the network, until its thread closes, or those sent in it that its thread had too many of."
  (mail/view:load-pictures! (%message-at-point 'mail:load-pictures))
  (void))

(commands:define-command (open-in-browser)
  "Opens the attachment whose button or picture is at point in a new tab, which shows a picture or a PDF and downloads anything else; elsewhere downloads the page the message at point was sent as, or the message inside it that point is in, to open there."
  (let* ([message (%message-at-point 'mail:open-in-browser)] [file (mail/view:file-at (views:current))]
         [page (and (not file) (mail/view:page-at (views:current)))])
    (cond
      [file (mail/view:open-part! message file)]
      [page
       (mail/view:open-part! message page)
       (ask:message "Opened there, its pictures tell the sender you read it")]
      [else (ask:message "This message has no HTML")])
    (void)))

(define (%read-link)
  (%message-at-point 'mail:follow-link)
  (let ([links (mail/view:links (views:current))] [seen (make-hashtable equal-hash equal?)])
    (when (null? links) (error 'mail:follow-link "No links in this message"))
    (ask:choice "Follow link: "
      (fold-right
        (lambda (link choices)
          (let ([shown (cons (mail/view:link-text link) (clean-text (document:node-attribute link 'href)))])
            (cond
              [(hashtable-contains? seen shown) choices]
              [else (hashtable-set! seen shown #t) (cons (vector (car shown) link (cdr shown)) choices)])))
        '() links))))

(commands:define-command (follow-link [link (%read-link)])
  "Follows LINK, picked from the links of the message at point, each with its address."
  (rich-text:follow-link link))

(commands:define-command (quit)
  "Closes the buffer, and shows what its view showed before."
  (let ([b (buffers:current)])
    (layout:quit-view)
    (unless (%on-screen? b) (buffers:kill! b))))

;;; Writing

;; What is typed while a draft is made is meant for the draft: in a list or
;; a thread a d among it would delete mail.
(define (%start-draft! make)
  (mail/holding:keys-while make)
  (void))

(define (%compose! to cc subject body)
  (let ([accounts (tables:entries mail/store:accounts)])
    (if (null? accounts)
        (mail)
        (%start-draft! (lambda () (mail/compose:new! (cdar accounts) to cc subject body))))))

(commands:define-command (compose)
  "Starts a message from the first account, with point in To; with no account, shows the accounts, to add one."
  (%compose! "" "" "" ""))

(define (%follow-mailto url client)
  (let-values ([(to cc subject body) (mailto-fields url)]) (%compose! to cc subject body)))

(commands:define-command (reply)
  "Starts an answer to the sender of the message at point, with its text quoted."
  (let ([message (%message-at-point 'mail:reply)]) (%start-draft! (lambda () (mail/compose:reply! message #f)))))

(commands:define-command (reply-all)
  "Starts an answer to the sender and every recipient of the message at point, with its text quoted."
  (let ([message (%message-at-point 'mail:reply-all)]) (%start-draft! (lambda () (mail/compose:reply! message #t)))))

(commands:define-command (forward [whole? (and (commands:prefix-argument) #t)])
  "Starts a message that passes on the message at point, its text in the draft and its files attached; with WHOLE?, attaches the message itself, which keeps its design."
  (let ([message (%message-at-point 'mail:forward)])
    (%start-draft! (lambda () ((if whole? mail/compose:forward-whole! mail/compose:forward!) message)))))

(commands:define-command (edit-draft)
  "Goes on with the message at point, a draft in the Drafts folder, which it leaves."
  (let ([message (%message-at-point 'mail:edit-draft)]) (%start-draft! (lambda () (mail/compose:edit! message)))))

(commands:define-command (send-draft)
  "Sends the draft as it reads and closes it. Asks first when it has no subject, when its text says attach and nothing is, and when its files are over 25 MB."
  (mail/compose:send!))

(commands:define-command (put-draft-away)
  "Moves the draft to its account's Drafts folder, where other programs and a phone see it."
  (mail/compose:put-away!))

(commands:define-command (discard-draft)
  "Asks, then deletes the draft and its undo history."
  (mail/compose:discard!))

(define %attached-from #f)

(define (%read-file) (ask:file-name "Attach file: " (or %attached-from (files:expanded-path "~/"))))

(commands:define-command (attach-file [path (%read-file)])
  "Adds a line to the draft that attaches the file at PATH, which is read when the draft is sent. Deleting the line takes it out."
  (let ([path (files:expanded-path path)])
    (mail/compose:attach! path)
    (set! %attached-from (string-append (path-parent path) "/"))))

;;; Clearing

(options:define-option after-triage 'next (lambda (v) (and (memq v '(next list)) #t))
  "What shows after a thread on screen is archived, deleted or marked spam: next, the next thread of its list, or list.")

;; A quit key cancels a paused command, so a step runs in a task of its
;; own, which no key ends.
(define (%in-own-task thunk) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (thunk))))))

(define (%selection who)
  (cond
    [(%current-in? mail/list:mode)
     (let* ([threads (mail/list:threads (views:current))] [n (length threads)])
       (when (null? threads) (error who "No thread here"))
       (values (apply append (map mail/store:thread-ids threads)) (if (fx= n 1) "1 thread" (format "~a threads" n))))]
    [(%current-in? mail/view:mode)
     (let ([ids (mail/view:selection (views:current))])
       (when (null? ids) (error who "This thread is no longer here"))
       (values ids "1 thread"))]
    [else (error who "Not a list or a thread of mail")]))

(define (%start! ids what role act)
  (let ([taking (mail/list:take-out! ids role)] [moved #f])
    (%in-own-task
      (lambda ()
        (mail/cleanup:after
          (lambda () (set! moved (act ids what)))
          (lambda () ((if (and moved (fx> moved 0)) mail/list:let-go! mail/list:put-back!) taking)))))))

;; The next key acts on the next thread, also where the rows acted on
;; stay, as in a search.
(define (%triage-rows! ids what role act)
  (let* ([b (buffers:current)] [view (views:current)] [last (mail/store:thread-id (car (last-pair (mail/list:threads view))))])
    (editing:clear-marks! view)
    (%start! ids what role act)
    (let ([next (mail/list:neighbour b last 1)])
      (when (and next (mail/list:thread-holding b ids))
        (mail/list:select! b (mail/store:thread-id next))))))

(define (%triage-thread! who ids what role act)
  (let* ([b (buffers:current)] [list (mail/view:list-buffer b)])
    (%start! ids what role act)
    (if (and (eq? (after-triage) 'next) (buffers:live? list) (mail/list:neighbour list (mail/view:thread-id b) 1))
        (%go-to-neighbour! who 1)
        (quit))))

(define (%triage! who role act)
  (let-values ([(ids what) (%selection who)])
    (if (%current-in? mail/list:mode)
        (%triage-rows! ids what role act)
        (%triage-thread! who ids what role act))))

(define (%bring-back! who)
  (let ([hidden? (mail/list:shows-hidden? (if (%current-in? mail/view:mode) (mail/view:list-buffer (buffers:current)) (%list-buffer who)))])
    (%triage! who (mail/store:role inbox) (lambda (ids what) (mail/store:to-inbox ids what hidden?)))))

(define (%back?) (and (commands:prefix-argument) #t))

(commands:define-command (archive [back? (%back?)])
  "Archives the thread at point, those the region touches, or the thread shown; with BACK?, moves it to the inbox."
  (if back?
      (%bring-back! 'mail:archive)
      (%triage! 'mail:archive (mail/store:role archive) mail/store:archive)))

(commands:define-command (delete [back? (%back?)])
  "Moves the thread at point, those the region touches, or the thread shown to the trash; with BACK?, to the inbox."
  (if back?
      (%bring-back! 'mail:delete)
      (%triage! 'mail:delete (mail/store:role trash) mail/store:delete)))

(commands:define-command (mark-spam [back? (%back?)])
  "Moves the thread at point, those the region touches, or the thread shown to the spam folder, but for your own messages; with BACK?, to the inbox."
  (if back?
      (%bring-back! 'mail:mark-spam)
      (%triage! 'mail:mark-spam (mail/store:role spam) mail/store:spam)))

(commands:define-command (delete-message)
  "Moves the message at point to the trash, and point to the next."
  (let ([ids (list (mail/store:message-id (%message-at-point 'mail:delete-message)))] [view (views:current)])
    (if (equal? ids (mail/view:selection view))
        (delete #f)
        (begin
          (%start! ids "1 message" (mail/store:role trash) mail/store:delete)
          (mail/view:go-to-message! view 1)
          (void)))))

(define (%toggle! who act)
  (let-values ([(ids what)
                (if (%current-in? mail/view:mode)
                    (values (list (mail/store:message-id (%message-at-point who))) "1 message")
                    (%selection who))])
    (editing:clear-marks! (views:current))
    (%in-own-task (lambda () (act ids what)))
    (void)))

(commands:define-command (toggle-unread)
  "Marks the thread at point or those the region touches read when any of it is unread, else unread; in a thread, the message at point."
  (%toggle! 'mail:toggle-unread mail/store:toggle-unread))

(commands:define-command (toggle-star)
  "Takes the star from the thread at point or those the region touches when any of it has one, else stars it; in a thread, the message at point."
  (%toggle! 'mail:toggle-star mail/store:toggle-flag))

(define (%read-tag who question)
  (let-values ([(ids what) (%selection who)])
    ;; Letters typed before the question shows would run as commands, a d
    ;; among them.
    (let* ([tags (mail/holding:keys-while mail/store:tags)] [tag (ask:line-with-candidates (format question what) tags)])
      (when (string=? tag "") (error who "No tag"))
      (values ids what tag))))

(define (%change-tag! act ids what tag)
  (editing:clear-marks! (views:current))
  (%in-own-task (lambda () (act ids what (list tag))))
  (void))

(commands:define-command (add-tag [(ids what tag) (%read-tag 'mail:add-tag "Tag ~a: ")])
  "Tags the thread at point, those the region touches, or the thread shown with TAG; from a program, the messages IDS, WHAT in words."
  (%change-tag! mail/store:add-tags ids what tag))

(commands:define-command (remove-tag [(ids what tag) (%read-tag 'mail:remove-tag "Untag ~a: ")])
  "Takes TAG from the thread at point, those the region touches, or the thread shown; from a program, from the messages IDS, WHAT in words."
  (%change-tag! mail/store:remove-tags ids what tag))

(define %undone-place #f)

;; A list is read some time after its key, when point may have been moved
;; on for the next key, which must not find it moved again.
(define (%show-undone! b ids place)
  (mail/list:refresh! b)
  (when (member (mail/list:place b) (list place %undone-place))
    (let ([thread (mail/list:thread-holding b ids)])
      (when thread
        (mail/list:select! b (mail/store:thread-id thread))
        (set! %undone-place (mail/list:place b))))))

(define (%list-shown-in)
  (let ([b (buffers:current)])
    (cond
      [(%current-in? mail/list:mode) b]
      [(%current-in? mail/view:mode) (let ([l (mail/view:list-buffer b)]) (and (buffers:live? l) l))]
      [else (mail/list:open-buffer mail/list:inbox)])))

(commands:define-command (undo)
  "Takes back the last change a key made to mail, in whatever list or thread, and puts point on its first thread."
  (let* ([b (%list-shown-in)] [place (and b (mail/list:place b))])
    (%in-own-task
      (lambda ()
        (let ([ids (mail/store:undo)])
          (when (and b (pair? ids) (buffers:live? b)) (%show-undone! b ids place)))))
    (void)))

(define (%follow-sync result)
  (when (or (mail/setup:open?) (mail/list:open-buffer mail/list:inbox))
    (%tell-of-problems!)))

;;; Accounts

(define (%check-in-accounts who) (unless (%current-in? mail/setup:mode) (error who "Not the mail accounts")))

;; An account of init.ss is changed there.
(define (%added-account who)
  (%check-in-accounts who)
  (let ([name (mail/setup:account-here)])
    (or (find (lambda (a) (string=? name (mail/accounts:address a))) (mail/accounts:in-use))
        (error who (format "init.ss names ~a, so it is changed there" name)))))

(commands:define-command (open-account)
  "Shows the inbox of the account at point."
  (%check-in-accounts 'mail:open-account)
  (let* ([name (mail/setup:account-here)] [account (tables:ref mail/store:accounts name)]
         [query (mail/store:role-query (mail/store:role inbox) account)])
    (%list-when-inbox-here! (filter (lambda (a) (string=? name (mail/accounts:address a))) (mail/accounts:in-use)) query
      (lambda () (mail/list:show! (string-append name " inbox") query #f)))
    (void)))

(commands:define-command (add-account)
  "Asks for an address and what else a mail account needs, finds its servers, signs in to both and starts to fetch its mail. Nothing is kept before the last answer."
  (unless (%current-in? mail/setup:mode) (mail/setup:show!))
  (%await! (list (mail/questions:add!)) (lambda () (%show-search! mail/list:inbox)))
  (void))

(commands:define-command (change-password)
  "Asks for a new password of the account at point, tries it at both servers, and keeps it."
  (mail/questions:change-password! (%added-account 'mail:change-password)))

(commands:define-command (toggle-two-way)
  "Has what is read, starred, archived and deleted in the account at point go back to its server, once told how much that is, or only copies its mail here again."
  (mail/questions:toggle-two-way! (%added-account 'mail:toggle-two-way)))

(commands:define-command (change-account)
  "Asks what to change of the account at point, its name, other addresses or servers."
  (mail/questions:change! (%added-account 'mail:change-account)))

(commands:define-command (remove-account)
  "Removes the account at point and its password, and keeps or deletes the mail fetched. The server is not touched."
  (mail/questions:remove! (%added-account 'mail:remove-account)))

(commands:define-command (move-folder)
  "Moves the folder that holds the mail of every account, to another drive too."
  (%check-in-accounts 'mail:move-folder)
  (mail/questions:move-folder!))

;; The user who waits at the accounts sees the list; one who has gone on
;; with something else is left there. An index that failed is told of by
;; the fetch.
(define (%show-awaited! accounts)
  (set! %arrivals (fx+ %arrivals 1))
  (when (and %awaited (exists (lambda (a) (member (mail/accounts:address a) (car %awaited))) accounts))
    (let ([show (cdr %awaited)])
      (set! %awaited #f)
      (when (and (mail/setup:shown?) (not (mail/setup:busy?)))
        (%in-own-task (lambda () (when (%count-or-none "*") (show))))))))

(hooks:add! mail/sync:inbox-here %show-awaited!)
(for-each (lambda (key command) (keys:bind! mail/setup:keymap key command))
  '("RET" "a" "p" "t" "c" "D" "f")
  (list open-account add-account change-password toggle-two-way change-account remove-account move-folder))

(hooks:add! mail/sync:finished %follow-sync)
(for-each (lambda (key) (keys:bind! mail/folders:row-keymap key open-folder)) '("RET" "<mouse-1>"))
(keys:bind! mail/folders:keymap "G" sync)
(tables:set! commands:command-modes open-folder (list mail/folders:mode))
(advice-add! batch-ended %end-batch)
(keys:bind! mail/list:row-keymap "<mouse-1>" open)
(for-each (lambda (key command) (keys:bind! mail/list:keymap key command))
  '("RET" "o" "C-o" "n" "p" "/")
  (list open open-in-other-view display editing:next-logical-line editing:previous-logical-line change-search))
(for-each (lambda (key command) (keys:bind! mail/view:keymap key command))
  '("n" "p" "M-n" "M-p" "h" "V" "l" "w" "i" "v")
  (list next-message previous-message next-thread previous-thread toggle-form show-raw follow-link save-attachments load-pictures
        open-in-browser))
(keys:bind! mail/view:keymap "D" delete-message)
(for-each (lambda (key command) (keys:bind! mail/view:keymap key command))
  '("r" "R" "f" "e") (list reply reply-all forward edit-draft))
(for-each (lambda (key command) (keys:bind! mail/compose:keymap key command))
  '("C-c C-c" "C-c C-p" "C-c C-k" "C-c C-a" "TAB")
  (list send-draft put-draft-away discard-draft attach-file mail/compose:complete))
(for-each (lambda (keymap) (keys:bind! keymap "m" compose)) (list mail/list:keymap mail/view:keymap mail/view:raw-keymap mail/folders:keymap))
(keys:bind! keys:global "C-x m" compose)
(tables:set! browse-url:handlers "mailto" %follow-mailto)
(hooks:add! mail/send:changed %tell-of-writing!)
(hooks:add! mail/compose:changed %tell-of-writing!)
(for-each
  (lambda (keymap)
    (for-each (lambda (key command) (keys:bind! keymap key command))
      '("j" "s" "a" "d" "!" "u" "*" "+" "-")
      (list go-to-list search archive delete mark-spam toggle-unread toggle-star add-tag remove-tag)))
  (list mail/list:keymap mail/view:keymap))
(for-each
  (lambda (keymap)
    (keys:bind! keymap "g" refresh)
    (keys:bind! keymap "G" sync))
  (list mail/list:keymap mail/view:keymap mail/setup:keymap))
(for-each
  (lambda (keymap)
    (keys:bind! keymap "q" quit)
    (keys:remap! keymap undo:undo undo))
  (list mail/list:keymap mail/view:keymap mail/view:raw-keymap mail/setup:keymap))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list sync search go-to-list add-account accounts mail show-folders))
