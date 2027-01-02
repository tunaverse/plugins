#!tuna
(plugin (calendar setup))
(import (calendar store) (calendar accounts) (calendar caldav) (calendar sync) (calendar event) (calendar confirm) (calendar on-thread) (on-thread)
        (buffers) (document) (views) (modes) (layout) (icons) (ask) (haml) (tables) (hooks) (options))

(define %self (current-owner))

(define %name "*calendar accounts*")

(define %apple-page "https://account.apple.com/account/manage")

(tables:define-table keymap "Keys in *calendar accounts*.")
(tables:define-table button-keymap "Clicks on a button of *calendar accounts*, whose part names it.")
(tables:define-table pick-keymap "Clicks on a calendar of an account being added.")
(hooks:define-hook mode-hook "Called in *calendar accounts* as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Calendar accounts") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; The account being added, or whose password is asked again: the password is
;; here alone until it is kept with the account.
(define-record-type (%card-record %make-card %card?)
  (sealed #t)
  (fields kind account (mutable user) (mutable url) (mutable hosts) (mutable password) (mutable stage) (mutable lines)
          (mutable home) (mutable addresses) (mutable mails?) (mutable calendars) (mutable hidden) (mutable task)))

(define %card #f)

(define (%make-new-card kind account user url hosts)
  (%make-card kind account user url hosts #f 'asking '() #f '() #f '() '() #f))

(define (busy?) "Returns whether an account is being added or signed in to." (and %card #t))

(define (choosing?) "Returns whether the calendars of a new account are being chosen." (and %card (eq? 'choose (%card-record-stage %card))))

(define (%attribute node name) (document:node-attribute node name ""))

(define (%draw-page node view) (haml (:div.calendar-page.calendar-accounts (views:draw-children view node))))
(define (%draw-box node view) (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))
(define (%draw-line node view) (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))
(define (%draw-label node view) (haml (:span.calendar-label (views:draw-children view node))))
(define (%draw-value node view) (haml (:span.calendar-value (views:draw-children view node))))
(define (%draw-note node view) (haml (:span.calendar-muted (views:draw-children view node))))
(define (%draw-icon node view)
  (haml (:span.calendar-inline-icon (icons:icon (document:node-attribute node 'icon 'loading) (%attribute node 'label)))))
(define (%draw-swatch node view)
  (haml (:span.calendar-swatch ([data-color (%attribute node 'color)] [data-hidden (document:node-attribute node 'hidden #f)]
                                [aria-hidden "true"]))))
(define (%draw-button node view)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"]) (%attribute node 'label))))
(define (%draw-pick node view)
  (haml (:button.calendar-pick
          ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark pick-keymap (%attribute node 'url))]
           [aria-checked (if (document:node-attribute node 'hidden #f) "false" "true")] [role "checkbox"])
          (:span.calendar-inline-icon
            (icons:icon (if (document:node-attribute node 'hidden #f) 'circle-large 'check)
              (if (document:node-attribute node 'hidden #f) "hidden" "shown")))
          (:span.calendar-swatch ([data-color (%attribute node 'color)] [data-hidden (document:node-attribute node 'hidden #f)]
                                  [aria-hidden "true"]))
          (:span.calendar-pick-name (%attribute node 'name))
          (:span.calendar-muted (%attribute node 'note)))))

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %box (content nodes) (draw %draw-box))
(buffers:define-kind %line (draw %draw-line))
(buffers:define-kind %label (inline) (draw %draw-label))
(buffers:define-kind %value (inline) (draw %draw-value))
(buffers:define-kind %note (inline) (draw %draw-note))
(buffers:define-kind %icon (content atom) (inline) (draw %draw-icon))
(buffers:define-kind %swatch (content atom) (inline) (draw %draw-swatch))
(buffers:define-kind %button (content atom) (inline) (text (lambda (node) (%attribute node 'label))) (draw %draw-button)
  (keymap button-keymap))
(buffers:define-kind %pick (content atom) (text (lambda (node) (%attribute node 'name))) (draw %draw-pick))

(define (%key name) (list (cons 'key name)))

(define (%text key class . content)
  (apply %line (list (cons 'key key) (cons 'class class)) (append content '("\n"))))

(define (%buttons key . buttons)
  (apply %text key "calendar-buttons"
    (let loop ([rest buttons])
      (let ([button (%button (list (cons 'key (car (car rest))) (cons 'part (car (car rest))) (cons 'label (cdr (car rest)))))])
        (if (null? (cdr rest))
            (list button)
            (cons* button " " (loop (cdr rest))))))))

(define (%field key label value)
  (%text key "calendar-field" (%label '() label) " " (%value '() value)))

(define (%check key icon label text)
  (%text key "calendar-check" (%icon (list (cons 'icon icon) (cons 'label label))) " " text))

(define (%box-datum key class . content)
  (apply %box (list (cons 'key key) (cons 'class class)) content))

(define (%heading-of card)
  (case (%card-record-kind card)
    [(icloud) "Adding iCloud"]
    [(caldav) "Adding a CalDAV account"]
    [else (string-append "Signing in to " (calendar/store:account-name (%card-record-account card)))]))

(define (%joined parts)
  (if (null? parts) "" (fold-left (lambda (text part) (string-append text ", " part)) (car parts) (cdr parts))))

(define (%pick-datum card entry)
  (let-values ([(calendar count) (values (car entry) (cdr entry))])
    (let ([url (calendar/caldav:calendar-url calendar)])
      (%pick (list (cons 'key url) (cons 'url url)
                   (cons 'name (calendar/event:clean (calendar/caldav:calendar-name calendar)))
                   (cons 'color (calendar/store:theme-color (calendar/caldav:calendar-color calendar)))
                   (cons 'hidden (and (member url (%card-record-hidden card)) #t))
                   (cons 'note (%joined
                                 (append
                                   (if (calendar/caldav:calendar-shared? calendar) '("shared") '())
                                   (if (calendar/caldav:calendar-writable? calendar) '() '("read only"))
                                   (if count (list (format "~:d event~a" count (if (= count 1) "" "s"))) '())))))))))

(define (%apple? card)
  (or (eq? 'icloud (%card-record-kind card))
      (and (eq? 'sign-in (%card-record-kind card)) (equal? (%card-record-url card) (calendar/accounts:icloud-url)))))

(define (%can-change-server? card)
  (and (eq? 'caldav (%card-record-kind card)) (%card-record-user card) #t))

(define (%card-record-datum card)
  (let ([icloud? (eq? 'icloud (%card-record-kind card))] [stage (%card-record-stage card)])
    (apply %box-datum "card" "calendar-card"
      (%text "heading" "calendar-section" (%heading-of card))
      (append
        (if (%card-record-user card) (list (%field "user" (if icloud? "Apple ID" "Address") (%card-record-user card))) '())
        (if (%card-record-url card) (list (%field "server" "Server" (calendar/caldav:url-authority (%card-record-url card)))) '())
        (if icloud? (list (%field "password-field" "Password" "an app password, not your Apple password")) '())
        (map (lambda (line i)
               (%check (format "line ~a" i) (car line) (cadr line) (caddr line)))
          (%card-record-lines card) (iota (length (%card-record-lines card))))
        (case stage
          [(choose)
           (append (map (lambda (entry) (%pick-datum card entry)) (%card-record-calendars card))
             (list (%text "added" "calendar-muted" "It is added read-only: nothing is sent to the server.")
               (%buttons "buttons" '("done" . "Done  RET") '("toggle" . "Toggle  SPC") '("cancel" . "Cancel  C-g"))))]
          [(failed)
           (list (apply %buttons "buttons"
                   (append
                     (list (cons "again" (if (and (%card-record-user card) (not (%card-record-password card)))
                                             "Password again  R"
                                             "Try again  R")))
                     (if (%can-change-server? card) '(("url" . "Server URL…  u")) '())
                     (if (%apple? card) '(("apple" . "Open that page  o")) '())
                     '(("cancel" . "Cancel  C-g")))))]
          [else
           (append
             (if icloud?
                 (list (%text "hint" "calendar-muted" "Make one at account.apple.com, Sign-In and Security, App-Specific Passwords."))
                 '())
             (list (if icloud?
                       (%buttons "buttons" '("apple" . "Open that page  o") '("cancel" . "Cancel  C-g"))
                       (%buttons "buttons" '("cancel" . "Cancel  C-g")))))])))))

(define (%state-line account)
  (let* ([id (calendar/store:account-id account)] [state (calendar/sync:state id)] [synced (calendar/store:account-synced account)])
    (case state
      [(syncing) (%check "state" 'loading "working"
                   (if (> (calendar/sync:fetched id) 0) (format "Syncing… ~:d events fetched" (calendar/sync:fetched id)) "Syncing…"))]
      [(offline) (%check "state" 'warning "offline" (if synced (string-append "Offline. Synced " (calendar/sync:time-text synced)) "Offline"))]
      [(sign-in) (%check "state" 'error "failed" "The password is refused. R asks it again")]
      [else
       (cond
         [(string? state) (%check "state" 'error "failed" state)]
         [synced (%check "state" 'check "done" (string-append "Synced " (calendar/sync:time-text synced)))]
         [else (%check "state" 'loading "working" "Not synced yet")])])))

(define (%account-datum account)
  (let ([id (calendar/store:account-id account)])
    (%box (list (cons 'key (format "account ~a" id)) (cons 'account id) (cons 'class "calendar-account-block"))
      (%text "name" "calendar-section" (calendar/store:account-name account))
      (%text "server" "calendar-muted"
        (string-append (calendar/caldav:url-authority (calendar/store:account-url account)) " · " (calendar/store:account-user account)))
      (%state-line account)
      (%text "way" "calendar-muted"
        (if (calendar/store:account-two-way? account)
            "Two-way: changes made here are sent to the server"
            "Read-only: nothing is sent to the server"))
      (%buttons "buttons"
        (cons "two-way" (if (calendar/store:account-two-way? account) "Make read-only  t" "Make two-way…  t"))
        '("password" . "Password…  R") '("remove" . "Remove…  D")))))

(define (%empty? accounts)
  (and (null? accounts)
       (let ([counts (calendar/store:resource-counts)])
         (not (exists (lambda (c) (> (hashtable-ref counts (calendar/store:calendar-id c) 0) 0)) (calendar/store:calendars))))))

(define (%local-datum)
  (let ([count (calendar/store:local-events)])
    (if (and (pair? (calendar/store:two-way-accounts)) (> count 0))
        (list (%buttons "local" (cons "local" (if (= count 1)
                                                  "Move or delete the event on this computer"
                                                  (format "Move or delete the ~a events on this computer" count)))))
        '())))

(define (%page-datum)
  (let ([accounts (calendar/store:synced-accounts)])
    (apply %page (%key "page")
      (append
        (list (%text "close" "calendar-close" (%button (list (cons 'key "close") (cons 'part "close") (cons 'label "Close  q"))))
              (%text "title" "calendar-page-title" (if (and (not %card) (%empty? accounts)) "No calendar yet" "Calendar accounts")))
        (if %card (list (%card-record-datum %card)) (append (map %account-datum accounts) (%local-datum)))
        (cond
          [%card '()]
          [(null? accounts)
           (list (%text "about" "calendar-empty-text"
                   "Tuna keeps a copy of your calendars on this computer, so they work with no network.")
                 (%box-datum "choices" "calendar-choices"
                   (%buttons "icloud" '("icloud" . "Add iCloud  i"))
                   (%text "icloud-note" "calendar-muted" "With an app password from your Apple account.")
                   (%buttons "caldav" '("caldav" . "Add another CalDAV server  c"))
                   (%text "caldav-note" "calendar-muted" "Purelymail, Fastmail, Nextcloud and others.")))]
          [else
           (list (%buttons "more" '("icloud" . "Add iCloud  i") '("caldav" . "Add another CalDAV server  c") '("sync" . "Sync  G")))])))))

(define (buffer) "Returns the buffer *calendar accounts*, or #f." (buffers:find %name))

(define (%node-at v)
  (let* ([b (views:buffer v)] [token (document:token (buffers:document b) (views:point v))])
    (and (document:node? token) token)))

(define (%key-at v)
  (let* ([doc (buffers:document (views:buffer v))])
    (let ([node (%node-at v)])
      (and node (cons (%account-at v) (%attribute node 'key))))))

(define (%account-at v)
  (let ([doc (buffers:document (views:buffer v))])
    (let loop ([node (document:enclosing doc (views:point v))])
      (and node
           (or (document:node-attribute node 'account #f)
               (loop (document:enclosing doc (document:node-start node))))))))

(define (%position-of b key)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([token (document:token doc p)])
        (cond
          [(eof-object? token) #f]
          [(and (document:node? token) (equal? (cdr key) (%attribute token 'key))
                (let walk ([node (document:enclosing doc p)])
                  (cond [(not node) (not (car key))]
                        [(document:node-attribute node 'account #f) => (lambda (id) (eqv? id (car key)))]
                        [else (walk (document:enclosing doc (document:node-start node)))])))
           p]
          [else (loop (+ p 1))])))))

(define (%position b keep?)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([token (document:token doc p)])
        (cond
          [(eof-object? token) #f]
          [(and (document:node? token) (keep? token)) p]
          [else (loop (+ p 1))])))))

(define (%first-stop b)
  ;; On an account's name rather than its button, or RET pressed right after
  ;; adding one would ask its password.
  (or (%position b (lambda (node) (document:node-attribute node 'url #f)))
      (%position b (lambda (node) (equal? "name" (%attribute node 'key))))
      (%position b (lambda (node) (member (%attribute node 'key) '("icloud" "password" "done" "again" "cancel" "apple"))))
      0))

;; Rows and buttons are drawn apart, so motion goes by the page's nodes, not
;; by lines.
(define (step! v n)
  "Moves point of V to the calendar or button N on in the accounts."
  (let* ([b (views:buffer v)] [doc (buffers:document b)])
    (let loop ([p (+ (views:point v) (if (> n 0) 1 -1))] [left (abs n)])
      (let ([token (and (>= p 0) (document:token doc p))])
        (when (and token (not (eof-object? token)) (> left 0))
          (cond
            [(and (document:node? token) (document:atom? token)
                  (or (document:node-attribute token 'url #f) (document:node-attribute token 'part #f)))
             (views:set-point! v p)
             (loop (+ p (if (> n 0) 1 -1)) (- left 1))]
            [else (loop (+ p (if (> n 0) 1 -1)) left)]))))))

(define (refresh!)
  "Draws the accounts screen again, point staying where it was."
  (let ([b (buffer)])
    (when (and b (calendar/store:ready?))
      (let ([places (map (lambda (v) (cons v (%key-at v))) (views:showing b))])
        (buffers:with-read-only-inhibited b
          (buffers:reconcile! b (document:token (buffers:document b) 0) (list (%page-datum))))
        (for-each (lambda (place)
                    (let ([v (car place)] [key (cdr place)])
                      (let ([position (or (and key (not (equal? "" (cdr key))) (%position-of b key)) (%first-stop b))])
                        (unless (eqv? position (views:point v)) (views:set-point! v position)))))
          places)))))

;; Point kept on a button of the stage before would have RET press it.
(define (%point-first!)
  (let ([b (buffer)])
    (when b (for-each (lambda (v) (views:set-point! v (%first-stop b))) (views:showing b)))))

(define (%make-buffer!)
  (let ([b (buffers:make %name (%page (%key "page")))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    b))

(define (show!)
  "Shows the accounts, in the selected view."
  (calendar/store:open!)
  (let* ([b (or (buffer) (call-as-owner %self %make-buffer!))]
         [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))
    (refresh!)
    (let ([v (layout:selected-view)])
      (when (eq? (views:buffer v) b)
        (views:set-point! v (%first-stop b))))))

(define (%drop!)
  (set! %card #f)
  (refresh!))

(define (cancel!)
  "Throws away the account being added, or the password being asked."
  (when %card
    (let ([task (%card-record-task %card)])
      (%drop!)
      (when (and task (not (eq? (task-state task) 'done)) (not (eq? task (current-task))))
        (cancel-task task)))))

(define (%lines! card . lines)
  (%card-record-lines-set! card lines)
  (refresh!))

;; Runs THUNK as what CARD is busy with, and drops the card when it is quit.
(define (%with-card card thunk)
  (when %card (errorf 'calendar "Finish or cancel the account being added first"))
  (let ([kept? #f])
    (%card-record-task-set! card (current-task))
    (calendar/on-thread:after
      (lambda ()
        (set! %card card)
        (show!)
        (thunk)
        (set! kept? #t)
        (%card-record-task-set! card #f))
      (lambda () (unless (or kept? (not (eq? %card card))) (%drop!))))))

(define (%trimmed text)
  (let* ([n (string-length text)]
         [from (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
         [to (let loop ([i n]) (if (and (> i from) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))])
    (substring text from to)))

(define (%ask question)
  (%trimmed (ask:line-with-history question #f #f)))

;; The host of a CalDAV address is the domain of your mail, which many
;; providers serve their calendars at.
(define (%domain-url user)
  (let loop ([i (- (string-length user) 1)])
    (cond
      [(< i 0) #f]
      [(char=? (string-ref user i) #\@) (calendar/accounts:domain-url (substring user (+ i 1) (string-length user)))]
      [else (loop (- i 1))])))

(define (%quit!) (raise (make-cancelled 'quit)))

(define (%ask-url card)
  (let loop ()
    (let ([text (%ask "Server URL: ")])
      (cond
        [(string=? text "") (%quit!)]
        [(calendar/caldav:server-url text)
         => (lambda (url)
              (%card-record-url-set! card url)
              (%card-record-hosts-set! card (list (calendar/caldav:url-authority url))))]
        [else
         (%lines! card (list 'error "failed" "That is no server address: HTTPS, with no user or password in it"))
         (loop)]))))

(define (%count-events session calendar)
  "Returns how many events CALENDAR holds, or #f when the server does not say."
  (guard (c [(and (calendar/caldav:failure? c) (memq (calendar/caldav:failure-kind c) '(status damaged))) #f])
    (or (calendar/caldav:count-events session (calendar/caldav:calendar-url calendar))
        (let-values ([(members folder) (calendar/caldav:list-members session (calendar/caldav:calendar-url calendar))])
          (length members)))))

(define (%discover card)
  "Returns, for the server of CARD, the home, your addresses, whether it mails guests and the calendars, each with the count of its events, or the failure."
  (let ([session (calendar/accounts:session (%card-record-hosts card) (%card-record-user card) (%card-record-password card))])
    (let ([result #f])
      (calendar/on-thread:after
        (lambda ()
          (set! result
            (on-thread:call
              (lambda ()
                (guard (c [(calendar/caldav:failure? c) c])
                  (let-values ([(home addresses calendars) (calendar/caldav:discover session (%card-record-url card))])
                    (list home addresses
                      (or (%apple? card) (calendar/caldav:mails-guests? session home))
                      (map (lambda (c) (cons c (%count-events session c))) calendars))))))))
        (lambda () (fork-task (lambda (restore) (calendar/caldav:cancel! session) (calendar/caldav:session-close! session)))))
      result)))

;; What another address could answer. A refused password is not one.
(define (%other-address-might? failure)
  (memq (calendar/caldav:failure-kind failure)
    '(not-caldav offline certificate status damaged slow redirects address insecure too-large)))

(define (%why card failure)
  (case (calendar/caldav:failure-kind failure)
    [(unauthorized)
     (if (%apple? card)
         "Apple refused the password. It takes an app password made on Apple's page, not your Apple password"
         "The server refused the password. Some providers want an app password, made on their own pages")]
    [(offline) (format "No network? The server cannot be reached (~a)" (calendar/caldav:failure-detail failure))]
    [else (calendar/caldav:failure-text failure)]))

(define (%known? user url)
  (exists (lambda (a) (and (string=? user (calendar/store:account-user a)) (string=? url (calendar/store:account-url a))))
    (calendar/store:synced-accounts)))

;; The password stays for a retry unless it was what was refused.
(define %failed!
  (case-lambda
    [(card text) (%failed! card text #f)]
    [(card text keep-password?)
     (%card-record-stage-set! card 'failed)
     (unless keep-password? (%card-record-password-set! card #f))
     (%lines! card (list 'error "failed" text))
     (%point-first!)]))

;; No user is left on the card, so that R begins the account again, with what
;; it asks first.
(define (%refuse-duplicate! card)
  (%card-record-user-set! card #f)
  (%failed! card "You have that account already"))

(define (%try-server! card typed-url?)
  (let loop ([typed-url? typed-url?])
    ;; An address guessed from yours may be a website, not the calendar server.
    (define guessed? (and (eq? 'caldav (%card-record-kind card)) (not typed-url?)))
    (define (other-url! why)
      (%lines! card (list 'error "failed" why))
      (%ask-url card)
      (loop #t))
    (define (signed-in! home addresses mails? calendars)
      (%card-record-home-set! card home)
      (%card-record-addresses-set! card addresses)
      (%card-record-mails?-set! card mails?)
      (%card-record-calendars-set! card calendars)
      (%card-record-stage-set! card 'choose)
      (%lines! card (list 'check "done" "The server answers")
        (list 'check "done" (if (null? calendars) "Signed in. It has no calendar" "Signed in. Choose what to show:")))
      (%point-first!))
    (define (other-host! host)
      (if (and host (ask:y-or-n? (format "Send your password to ~a? " host)))
          (begin (%card-record-hosts-set! card (append (%card-record-hosts card) (list host))) (loop typed-url?))
          (let ([why (format "The password does not go to ~a" (or host "that host"))])
            (if guessed?
                (other-url! why)
                (%failed! card (string-append why ", so nothing was added"))))))
    (cond
      [(%known? (%card-record-user card) (%card-record-url card)) (%refuse-duplicate! card)]
      [else
       (%card-record-stage-set! card 'working)
       (%lines! card (list 'loading "working" (string-append "Signing in to " (calendar/caldav:url-authority (%card-record-url card)) "…")))
       (let ([result (%discover card)])
         (cond
           [(not (calendar/caldav:failure? result)) (apply signed-in! result)]
           [(eq? 'host (calendar/caldav:failure-kind result)) (other-host! (calendar/caldav:failure-detail result))]
           [(and guessed? (%other-address-might? result))
            (other-url! (if (eq? 'offline (calendar/caldav:failure-kind result))
                            (%why card result)
                            (string-append "No calendar service found: " (calendar/caldav:failure-text result))))]
           [else
            (%failed! card (%why card result) (not (eq? 'unauthorized (calendar/caldav:failure-kind result))))]))])))

(define (%ask-password! card)
  (%card-record-stage-set! card 'asking)
  (%lines! card (list 'loading "waiting"
                  (string-append "Waiting for your " (if (%apple? card) "app password" "password") ", asked below")))
  (let ([password (ask:password (format "~a for ~a: " (if (%apple? card) "App password" "Password") (%card-record-user card)))])
    (cond
      [(calendar/accounts:usable-password? password) (%card-record-password-set! card password) #t]
      [else (%failed! card "That is no password") #f])))

(define (add-icloud!)
  "Adds an iCloud account: asks the Apple ID and an app password, then shows its calendars to choose."
  (calendar/store:open!)
  (let* ([url (calendar/accounts:icloud-url)]
         [card (%make-new-card 'icloud #f #f url (calendar/accounts:icloud-hosts))])
    (%with-card card
      (lambda ()
        (%lines! card (list 'loading "waiting" "Waiting for your Apple ID, asked below"))
        (let ([user (%ask "Apple ID: ")])
          (cond
            [(or (string=? user "") (memv #\: (string->list user))) (%failed! card "That is no Apple ID")]
            [(%known? user url) (%refuse-duplicate! card)]
            [else
             (%card-record-user-set! card user)
             (when (%ask-password! card) (%try-server! card #t))]))))))

(define (add-caldav!)
  "Adds an account on any CalDAV server: asks your address and password, and the server's URL only if the address does not lead to it."
  (calendar/store:open!)
  (let ([card (%make-new-card 'caldav #f #f #f '())])
    (%with-card card
      (lambda ()
        (%lines! card (list 'loading "waiting" "Waiting for your address, asked below"))
        (let ([user (%ask "Address: ")])
          (cond
            [(or (string=? user "") (memv #\: (string->list user))) (%failed! card "That is no address or user name")]
            [else
             (%card-record-user-set! card user)
             (let ([url (%domain-url user)])
               (cond
                 [url (%card-record-url-set! card url) (%card-record-hosts-set! card (list (calendar/caldav:url-authority url)))]
                 [else (%ask-url card)])
               (when (%ask-password! card) (%try-server! card (not url))))]))))))

(define (add!)
  "Asks which kind of account to add, and adds it."
  (case (ask:multiple-choice "Add: "
          (list (ask:option "i" "iCloud" 'icloud) (ask:option "c" "another CalDAV server" 'caldav) (ask:option "q" "quit" 'quit)))
    [(icloud) (add-icloud!)]
    [(caldav) (add-caldav!)]
    [else (void)]))

(define (%failed-card)
  (unless (and %card (eq? 'failed (%card-record-stage %card)))
    (errorf 'calendar "Nothing was refused"))
  %card)

(define (%resume! card thunk)
  (set! %card #f)
  (%with-card card thunk))

(define (try-again!)
  "Tries what was refused again, asking what is no longer known."
  (let ([card (%failed-card)])
    (cond
      [(eq? 'sign-in (%card-record-kind card))
       (let ([account (%card-record-account card)])
         (%drop!)
         (sign-in! account))]
      [(not (%card-record-user card))
       (%drop!)
       (if (eq? 'icloud (%card-record-kind card)) (add-icloud!) (add-caldav!))]
      [else
       (%resume! card
         (lambda ()
           (unless (%card-record-url card) (%ask-url card))
           (when (or (%card-record-password card) (%ask-password! card)) (%try-server! card #t))))])))

(define (change-server!)
  "Asks another address for the server of the account that could not be added."
  (let ([card (%failed-card)])
    (unless (%can-change-server? card) (errorf 'calendar "There is no server address to change here"))
    (%resume! card
      (lambda ()
        (%ask-url card)
        (when (or (%card-record-password card) (%ask-password! card)) (%try-server! card #t))))))

(define (toggle! url)
  "Shows or hides the calendar at URL of the account being added."
  (when (choosing?)
    (%card-record-hidden-set! %card
      (if (member url (%card-record-hidden %card)) (remove url (%card-record-hidden %card)) (cons url (%card-record-hidden %card))))
    (refresh!)))

(define (url-at v)
  "Returns the URL of the calendar point is on in the choice of a new account, or #f."
  (let ([node (and v (eq? (views:buffer v) (buffer)) (%node-at v))])
    (and node (document:node-attribute node 'url #f))))

(define (finish!)
  "Adds the account with its calendars, those turned off hidden, and syncs it."
  (let ([card %card])
    (unless (choosing?) (errorf 'calendar "No account waits to be added"))
    (%card-record-stage-set! card 'working)
    (%lines! card (list 'loading "working" "Adding the account…"))
    (let ([calendars (map car (%card-record-calendars card))] [password (%card-record-password card)])
      (guard (c [(not (or (cancelled? c) (warning-only? c)))
                 (%card-record-stage-set! card 'choose)
                 (%lines! card (list 'error "failed" "The account could not be kept"))
                 (raise c)])
        (calendar/sync:note-shared! calendars)
        (calendar/accounts:add!
          (if (eq? 'icloud (%card-record-kind card)) "iCloud" (%card-record-user card))
          (%card-record-url card) (%card-record-user card) (%card-record-home card) (%card-record-hosts card) (%card-record-addresses card)
          (%card-record-mails? card) (map calendar/sync:listed-calendar calendars) (%card-record-hidden card) password)))
    (%card-record-password-set! card #f)
    (%drop!)
    (calendar/store:notify!)
    (calendar/sync:start!)
    (refresh!)))

(define (sign-in! account)
  "Asks the password of ACCOUNT again, checks it and syncs; or, where the account was sent to another host, asks whether the password may go there."
  (let* ([id (calendar/store:account-id account)] [host (calendar/sync:wanted-host id)])
    (cond
      [host
       (when (ask:y-or-n? (format "Send your password to ~a? " host))
         (calendar/store:set-hosts! id (append (calendar/store:account-hosts account) (list host)))
         (calendar/sync:retry! id)
         (calendar/sync:run-now!))]
      [else
       (let ([card (%make-new-card 'sign-in account (calendar/store:account-user account) (calendar/store:account-url account)
                     (calendar/store:account-hosts account))])
         (%with-card card
           (lambda ()
             (when (%ask-password! card)
               (let ([password (%card-record-password card)])
                 (%card-record-stage-set! card 'working)
                 (%lines! card (list 'loading "working" "Signing in…"))
                 (let ([result (%discover card)])
                   (cond
                     [(calendar/caldav:failure? result) (%failed! card (%why card result))]
                     [else
                      (calendar/accounts:set-password! account password)
                      (%card-record-password-set! card #f)
                      (%drop!)
                      (calendar/sync:retry! id)
                      (ask:message "Password saved")
                      (calendar/sync:run-now!)])))))))])))

(define (account-here v)
  "Returns the account point is on in the accounts screen, or the only one, or #f."
  (let* ([id (and v (eq? (views:buffer v) (buffer)) (%account-at v))]
         [synced (calendar/store:synced-accounts)])
    (cond
      [id (calendar/store:account id)]
      [(and (pair? synced) (null? (cdr synced))) (car synced)]
      [else #f])))

(define (%event-count account)
  (let ([counts (calendar/store:resource-counts)])
    (fold-left (lambda (n c)
                 (if (eqv? (calendar/store:calendar-account c) (calendar/store:account-id account))
                     (+ n (hashtable-ref counts (calendar/store:calendar-id c) 0))
                     n))
      0 (calendar/store:calendars))))

(define (%forget-account! account)
  (calendar/accounts:remove! account)
  (calendar/sync:start!)
  (refresh!)
  (ask:message (string-append "Removed " (calendar/store:account-name account))))

(define (%named titles)
  (let ([shown (if (> (length titles) 3) (list-head titles 3) titles)])
    (string-append
      (fold-left (lambda (text title) (string-append text ", " title)) (car shown) (cdr shown))
      (if (> (length titles) 3) (format " and ~a more" (- (length titles) 3)) ""))))

;; What the server was never told is lost with the account, so it is named
;; and sent first or thrown away.
(define (%with-unsent! account unsent act keep kept go!)
  "Asks what becomes of the changes UNSENT of ACCOUNT before GO!, which ACT names, such as remove; KEEP and KEPT word not doing it."
  (case (ask:multiple-choice
          (format "~a has ~a change~a not sent: ~a. " (calendar/store:account-name account) (length unsent)
            (if (= (length unsent) 1) "" "s") (%named unsent))
          (list (ask:option "s" (string-append "send, then " act) 'send)
                (ask:option "t" (string-append "throw them away and " act) 'throw)
                (ask:option "q" keep 'keep)))
    [(send)
     (calendar/sync:run-now!)
     (calendar/sync:wait!)
     (let ([left (calendar/store:unsent-titles (calendar/store:account-id account))])
       (if (null? left)
           (go!)
           (ask:message (format "~a could not be sent, so ~a ~a" (%named left) (calendar/store:account-name account) kept))))]
    [(throw) (go!)]
    [else (void)]))

(define (remove! account)
  "Asks, then removes ACCOUNT and its events from this computer; the server keeps them. Changes it was not sent are named, to be sent first or thrown away."
  ;; Another Tuna may have changed something a moment ago.
  (calendar/store:refresh!)
  (let ([unsent (calendar/store:unsent-titles (calendar/store:account-id account))]
        [n (%event-count account)])
    (cond
      [(pair? unsent)
       (%with-unsent! account unsent "remove" "keep the account" "is kept" (lambda () (%forget-account! account)))]
      [(ask:y-or-n? (format "Remove ~a and its ~:d event~a from this computer? The server keeps them. "
                      (calendar/store:account-name account) n (if (= n 1) "" "s")))
       (%forget-account! account)])))

(define (%set-two-way! account two-way?)
  (calendar/store:set-two-way! (calendar/store:account-id account) two-way?)
  (refresh!)
  (ask:message (format "~a is ~a" (calendar/store:account-name account) (if two-way? "two-way" "read-only"))))

(define (toggle-two-way! account)
  "Turns ACCOUNT, asking first, two-way, so that changes made here are sent to its server, or back to read-only."
  (calendar/store:refresh!)
  (let* ([id (calendar/store:account-id account)]
         [account (calendar/store:account id)])
    (cond
      [(not (calendar/store:account-two-way? account))
       (when (ask:y-or-n?
               (format "Make ~a two-way? Changes made here will be sent to the server; this has not been tried with every provider. "
                 (calendar/store:account-name account)))
         (let ([first? (null? (calendar/store:two-way-accounts))])
           (%set-two-way! account #t)
           (when first?
             (calendar/confirm:local-events!)
             (refresh!))))]
      [else
       (let ([unsent (calendar/store:unsent-titles id)])
         (if (null? unsent)
             (%set-two-way! account #f)
             (%with-unsent! account unsent "make read-only" "keep it two-way" "stays two-way"
               (lambda () (%set-two-way! account #f)))))])))

(define (apple-page) "Returns the address of Apple's page for app passwords." %apple-page)

(define (%mode-settings)
  (options:set-local! views:holds-all? #f views:position-description #f))

(define (%changed)
  (when (and (buffer) (pair? (views:showing (buffer))))
    (refresh!)))

(hooks:add! mode-hook %mode-settings)
(hooks:add! calendar/sync:state-changed %changed)
(hooks:add! calendar/store:changed %changed)
