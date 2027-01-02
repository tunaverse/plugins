#!tuna
(plugin (chai accounts))
(import (chai client) (chai records) (ui form) (browse-url) (buffers) (document) (views) (layout) (commands) (keys) (modes)
        (editing) (web) (haml) (hooks) (options) (tables) (ask))

(define %self (current-owner))

(define %name "*Chai accounts*")

(tables:define-table keymap "Keys in the form of Chai's accounts.")
(hooks:define-hook mode-hook "Called in the form of Chai's accounts when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Accounts") (keymap keymap) (hook mode-hook) (plugin-only #t))

(tables:define-table %link-keymap "Keys on a link of the form.")

;;; What the form says

;; vendors is what accounts last gave, or #f before; wanted is a pair of a vendor and an account that the form was shown
;; for, listed or not. note is what came of the last sign-in or sign-out, and failed a vendor, an account and why it
;; could not be signed in to or out of.
(define-record-type (%shown %make-shown %shown?) (sealed #t)
  (fields form (mutable vendors) (mutable wanted) (mutable signing) (mutable note) (mutable failed)))

;; The page is the address and what else Chai told of it, which is dropped with the record.
(define-record-type (%signing %make-signing %signing?) (sealed #t)
  (fields vendor account client view (mutable number) (mutable page) (mutable wrong)))

(define %state #f)

(define (%live)
  (and %state (buffers:live? (ui/form:buffer (%shown-form %state))) %state))

(define (%update!)
  (let ([state (%live)])
    (when state (ui/form:update! (%shown-form state)))))

(define %another (gensym "another"))

(define (%account-field vendor) (string->symbol (string-append "account " vendor)))

(define (%vendor state name)
  (find (lambda (v) (equal? (chai/records:ref v "vendor") name)) (or (%shown-vendors state) '())))

(define (%chosen-vendor state)
  (let ([chosen (ui/form:value (%shown-form state) 'vendor)])
    (and (symbol? chosen) (%vendor state (symbol->string chosen)))))

(define (%accounts-of vendor) (chai/records:elements (chai/records:ref vendor "accounts")))

;; A vendor with no account yet has one to be made, and one that a message wants may not be listed.
(define (%names state vendor)
  (let* ([listed (map (lambda (a) (chai/records:ref a "name")) (%accounts-of vendor))]
         [wanted (%shown-wanted state)]
         [names (if (null? listed) '("default") listed)])
    (if (and wanted (equal? (car wanted) (chai/records:ref vendor "vendor")) (not (member (cdr wanted) names)))
        (append names (list (cdr wanted)))
        names)))

(define (%account state vendor)
  (find (lambda (a) (equal? (chai/records:ref a "name") (%chosen-name state vendor))) (%accounts-of vendor)))

(define (%chosen-name state vendor)
  (let ([chosen (ui/form:value (%shown-form state) (%account-field (chai/records:ref vendor "vendor")))])
    (cond
      [(eq? chosen %another) (ui/form:given (%shown-form state) 'name)]
      [(symbol? chosen) (symbol->string chosen)]
      [else #f])))

;; Only while that account is the one chosen, so that it is gone once the user chooses or names another.
(define (%failure state vendor)
  (let ([failed (%shown-failed state)])
    (and failed (equal? (car failed) (chai/records:ref vendor "vendor")) (equal? (cadr failed) (%chosen-name state vendor))
         (caddr failed))))

(define (%signed-in? account) (and account (eq? #t (chai/records:ref account "signed-in"))))

;;; Links

;; Where a link leads is kept here and not in its node, so that the address of a sign-in is in no buffer.
(define (%address state node)
  (case (document:node-attribute node 'name #f)
    [(page) (let ([signing (%shown-signing state)]) (and signing (chai/records:ref (%signing-page signing) "address")))]
    [(usage)
     (let ([vendor (%chosen-vendor state)])
       (and vendor (%signed-in? (%account state vendor)) (chai/records:ref vendor "usage")))]
    [else #f]))

(define (%page-text state)
  (let* ([signing (%shown-signing state)] [vendor (and signing (%vendor state (%signing-vendor signing)))])
    (format "Open ~a's page" (or (chai/records:ref vendor "label") "the vendor"))))

(define (%anchor node view address text)
  (haml (:a.chai-link ([href address] [target "_blank"] [rel "noopener noreferrer"]
                       [aria-current (and (= (views:point view) (document:node-start node)) "true")])
          text)))

(define (%draw-link node view)
  (let* ([state (%live)] [address (and state (%address state node))])
    (if address (%anchor node view address (%page-text state)) '())))

(define (%status-text state)
  (let* ([vendor (%chosen-vendor state)] [account (and vendor (%account state vendor))] [as (chai/records:ref account "as")])
    (cond
      [(%signed-in? account) (if as (string-append "Signed in as " as) "Signed in")]
      [else "Not signed in"])))

(define (%draw-status node view)
  (let* ([state (%live)] [address (and state (%address state node))])
    (if (not state)
        '()
        (haml (:span.chai-status (%status-text state)
                (if address (haml (:span " · " (%anchor node view address "Usage"))) ""))))))

(buffers:define-kind %link (content atom) (inline) (keymap %link-keymap) (draw %draw-link))

(buffers:define-kind %status (content atom) (inline) (keymap %link-keymap) (draw %draw-status))

;; Only one that has a link has a name, by which TAB goes to it.
(define (%status-datum link?)
  (%status (cons '(key . status) (if link? '((name . usage)) '()))))

(define (%link-at view)
  (let* ([state (%live)] [form (and state (%shown-form state))] [name (and form (ui/form:field-at form view))])
    (and (memq name '(page usage)) name)))

(commands:define-command (open-link)
  "Opens the link of the form that point is on."
  (let* ([view (views:current)] [name (%link-at view)] [state (%live)])
    (case name
      [(page)
       (let ([signing (%shown-signing state)])
         (when signing (%open! signing (web:current-client))))]
      [(usage)
       (commands:run browse-url:open (chai/records:ref (%chosen-vendor state) "usage") (web:current-client))]
      [else (error 'chai/accounts:open-link "No link here")])))

(define (%open! signing client)
  (let ([address (chai/records:ref (%signing-page signing) "address")])
    (when (and address client)
      (browse-url:open-private address client))))

;;; The rows

(define (%text name) (lambda (a) (chai/records:ref a name)))

(define (%account-rows state vendor)
  (let* ([form (%shown-form state)] [id (chai/records:ref vendor "vendor")] [field (%account-field id)]
         [another? (eq? (ui/form:value form field) %another)] [account (%account state vendor)]
         [failure (%failure state vendor)] [note (%shown-note state)])
    (append
      (list
        (apply ui/form:row "Account"
          (ui/form:one-of field
            (append (map (lambda (name) (cons (string->symbol name) name)) (%names state vendor))
              (list (cons %another "Another account"))))
          (%status-datum (and (%signed-in? account) (chai/records:ref vendor "usage") #t))
          (append
            (if (and failure (not another?)) (list (ui/form:mistake field failure)) '())
            (if note (list (ui/form:note note)) '()))))
      (if another?
          (list (apply ui/form:row "Name" (ui/form:text 'name "12rem" "work")
                  (cond
                    [(not (ui/form:given form 'name)) (list (ui/form:missing 'name "Name the account"))]
                    [failure (list (ui/form:mistake 'name failure))]
                    [else '()])))
          '())
      (list
        (ui/form:row ""
          (if (%signed-in? account)
              (ui/form:button sign-out "Sign out" #f)
              (ui/form:button continue (string-append "Continue with " (chai/records:ref vendor "label")) "C-c C-c" #t))
          (ui/form:button ui/form:cancel "Close" "C-c C-k"))))))

(define (%signing-rows state signing)
  (let* ([page (%signing-page signing)] [vendor (%vendor state (%signing-vendor signing))]
         [paste (chai/records:ref page "paste")] [code (chai/records:ref page "code")] [note (chai/records:ref page "note")]
         [wrong (%signing-wrong signing)])
    (append
      (list
        (ui/form:row "Vendor" (ui/form:aside (or (chai/records:ref vendor "label") (%signing-vendor signing))))
        (ui/form:row "Account" (ui/form:aside (%signing-account signing))))
      (cond
        [(not page) (list (ui/form:row "" (ui/form:note "Starting the sign-in …")))]
        [else
         (append
           (list (ui/form:row "Page" (%link '((key . page) (name . page)))))
           (if code (list (ui/form:row "Code" (ui/form:note code))) '())
           (cond
             [paste
              (list (apply ui/form:row paste (ui/form:field %paste-type 'pasted "30rem" #f #f)
                      (append
                        (if wrong (list (ui/form:mistake 'pasted wrong)) '())
                        (if note (list (ui/form:note note)) '()))))]
             [note (list (ui/form:row "" (ui/form:note note)))]
             [else '()]))])
      (list (ui/form:row "" (ui/form:button cancel "Cancel" "C-c C-k"))))))

(define (%rows form)
  (let ([state %state])
    (cons (ui/form:title "Chai accounts")
      (cond
        [(or (chai/client:trouble) (not (chai/client:connected?)))
         (list
           (ui/form:row ""
             (ui/form:note (let ([trouble (chai/client:trouble)]) (if trouble (cdr trouble) "Connecting to Chai…"))))
           (ui/form:row "" (ui/form:button try-again "Try again" #f) (ui/form:button ui/form:cancel "Close" "C-c C-k")))]
        [(%shown-signing state) => (lambda (signing) (%signing-rows state signing))]
        [(not (%shown-vendors state))
         (list (ui/form:row "" (ui/form:note (or (%shown-note state) "Asking Chai …")))
           (ui/form:row "" (ui/form:button ui/form:cancel "Close" "C-c C-k")))]
        [(null? (%shown-vendors state))
         (list (ui/form:row "" (ui/form:note "Chai has no vendor to sign in to."))
           (ui/form:row "" (ui/form:button ui/form:cancel "Close" "C-c C-k")))]
        [else
         (cons
           (ui/form:row "Vendor"
             (ui/form:one-of 'vendor
               (map (lambda (v) (cons (string->symbol (chai/records:ref v "vendor")) (chai/records:ref v "label")))
                 (%shown-vendors state))))
           (let ([vendor (%chosen-vendor state)])
             (if vendor (%account-rows state vendor) '())))]))))

;;; What it does

;; The vendor and each vendor's account that the user has not chosen yet. A wanted one is chosen for him as the form is
;; shown, and not when the accounts are asked for again, by when he may have chosen another.
(define (%choose! state shown?)
  (let ([form (%shown-form state)] [vendors (%shown-vendors state)] [wanted (and shown? (%shown-wanted state))])
    (when (pair? vendors)
      (let ([values
             (filter values
               (map (lambda (v)
                      (let* ([id (chai/records:ref v "vendor")] [field (%account-field id)])
                        (cond
                          [(and wanted (equal? (car wanted) id)) (cons field (string->symbol (cdr wanted)))]
                          [(symbol? (ui/form:value form field)) #f]
                          [else (cons field (string->symbol (car (%names state v))))])))
                 vendors))])
        (ui/form:set-values! form
          (cons
            (cons 'vendor
              (cond
                [(and wanted (%vendor state (car wanted))) (string->symbol (car wanted))]
                [(%chosen-vendor state) (ui/form:value form 'vendor)]
                [else (string->symbol (chai/records:ref (car vendors) "vendor"))]))
            values))))))

(define (%load!)
  "Asks Chai for its accounts and shows them."
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (guard (c [(chai/client:refused? c)
                     (let ([state (%live)])
                       (when (and state (not (%shown-vendors state)))
                         (%shown-note-set! state (condition-message c))))])
            (let ([vendors (chai/client:accounts)] [state (%live)])
              (when state
                (let ([first? (not (%shown-vendors state))])
                  (%shown-vendors-set! state vendors)
                  (%choose! state first?)))))
          (%update!))))))

(define (%tell! vendor account note why)
  (let ([state (%live)])
    (when state
      (%shown-note-set! state note)
      (%shown-failed-set! state (and why (list vendor account why)))
      (%update!))))

(define (%end! signing why)
  (let ([state (%live)])
    (when state
      (ui/form:set-values! (%shown-form state) '((pasted . "")))
      (%shown-signing-set! state #f)
      (%tell! (%signing-vendor signing) (%signing-account signing) #f why)
      (when (and why (eq? 'name (%failed-field state))) (%point-to! signing 'name)))))

;; The field that the last failure is told at, or #f.
(define (%failed-field state)
  (let ([vendor (%chosen-vendor state)])
    (and vendor (%failure state vendor)
         (let ([field (%account-field (chai/records:ref vendor "vendor"))])
           (if (eq? (ui/form:value (%shown-form state) field) %another) 'name field)))))

;; Outside a command, go-to! would move point in any view of the form, another client's too.
(define (%point-to! signing name)
  (let ([form (%shown-form (%live))] [view (%signing-view signing)])
    (when (eq? (ui/form:in view) form)
      (views:with-view view (ui/form:go-to! form name)))))

(define (%told! signing m)
  (define (end! why) (%end! signing why))
  (when (let ([state (%live)]) (and state (eq? signing (%shown-signing state))))
    (cond
      [(not m) (end! "The connection to Chai was lost, so the sign-in ended")]
      [(chai/records:ref m "address")
       (%signing-page-set! signing m)
       (%update!)
       ;; So that a paste lands in the field at once.
       (when (chai/records:ref m "paste") (%point-to! signing 'pasted))
       (%open! signing (%signing-client signing))]
      [(chai/records:ref m "wrong") => (lambda (why) (%signing-wrong-set! signing why) (%update!))]
      [(chai/records:ref m "done")
       (end! #f)
       (%signed! signing)]
      [(chai/records:ref m "failed") => end!])))

;; An account that was just made is chosen, and the chats learn of its models.
(define (%signed! signing)
  (let ([state (%live)])
    (when state
      (ui/form:set-values! (%shown-form state)
        (list (cons (%account-field (%signing-vendor signing)) (string->symbol (%signing-account signing)))
              (cons 'name "")))))
  (%load!)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (guard (c [(chai/client:refused? c) (void)])
            (chai/client:load-models!)))))))

(define (%here)
  (let ([state (%live)])
    (unless (and state (eq? (ui/form:in (views:current)) (%shown-form state)))
      (error 'chai/accounts "Not in the form of Chai's accounts"))
    state))

(define (%forget-sign-in!)
  (let ([signing (and %state (%shown-signing %state))])
    (when signing
      (%shown-signing-set! %state #f)
      (when (%signing-number signing) (chai/client:cancel-sign-in! (%signing-number signing))))))

(commands:define-command (continue)
  "Signs in to the account that the form shows."
  (let* ([state (%here)] [form (%shown-form state)])
    (when (%shown-signing state)
      (error 'chai/accounts "A sign-in goes on; C-c C-k ends it"))
    (when (%signed-in? (%account state (%chosen-vendor state)))
      (error 'chai/accounts "The account is signed in"))
    ;; Before the check, for which a failure told of a field is a mistake in it.
    (%shown-failed-set! state #f)
    (ui/form:check! form)
    (let* ([vendor (%chosen-vendor state)] [id (chai/records:ref vendor "vendor")] [account (%chosen-name state vendor)]
           [signing (%make-signing id account (web:current-client) (views:current) #f #f #f)])
      (%shown-signing-set! state signing)
      (%shown-note-set! state #f)
      (ui/form:update! form)
      (guard (c [(chai/client:refused? c) (%end! signing (condition-message c))])
        (let ([number (chai/client:sign-in! id account (lambda (m) (%told! signing m)))])
          (%signing-number-set! signing number)
          (unless (eq? signing (%shown-signing state)) (chai/client:cancel-sign-in! number)))))))

(commands:define-command (cancel)
  "Ends the sign-in that goes on; with none, leaves the form."
  (let* ([state (%here)] [signing (%shown-signing state)])
    (if signing
        (begin (%forget-sign-in!) (%end! signing #f))
        (commands:run ui/form:cancel))))

(commands:define-command (sign-out)
  "Signs out of the account that the form shows, after asking."
  (let* ([state (%here)] [vendor (%chosen-vendor state)] [id (chai/records:ref vendor "vendor")]
         [label (chai/records:ref vendor "label")] [account (%chosen-name state vendor)])
    (when (ask:y-or-n? (format "Sign out of the ~a account ~a? " label account))
      (%shown-note-set! state "Signing out …")
      (%shown-failed-set! state #f)
      (ui/form:update! (%shown-form state))
      (guard (c [(chai/client:refused? c) (%tell! id account #f (condition-message c))])
        (chai/client:sign-out! id account
          (lambda (m)
            (cond
              [(not m) (%tell! id account #f "The connection to Chai was lost during the sign-out")]
              [(chai/records:ref m "done")
               (%tell! id account
                 (cond
                   [(chai/records:ref m "unconfirmed")
                    => (lambda (where) (format "Signed out here. ~a did not confirm that the sign-in has ended. ~a" label where))]
                   [else #f])
                 #f)
               (%load!)]
              [(chai/records:ref m "failed") => (lambda (why) (%tell! id account #f why))])))))))

;; What is pasted is taken at once; what is typed waits for RET.
(define (%take! form)
  (let* ([state (%live)] [signing (and state (%shown-signing state))] [text (ui/form:given form 'pasted)])
    (when (and signing (%signing-number signing) text)
      (ui/form:set-values! form '((pasted . "")))
      (%signing-wrong-set! signing #f)
      (guard (c [(chai/client:refused? c) (%signing-wrong-set! signing (condition-message c))])
        (chai/client:paste! (%signing-number signing) text))
      (ui/form:update! form))))

(commands:define-command (take)
  "Sends what is in the field to the sign-in."
  (%take! (%shown-form (%here))))

(tables:define-table %paste-keymap "Keys in the field for what is pasted.")

(buffers:define-kind %paste-input (inline) (isolating) (consent ui/form:one-line?) (keymap %paste-keymap) (draw ui/form:draw-input))

(define %paste-type (ui/form:field-type %paste-input #f #f #f #f #f #f #f))

;; Not the field type's typed hook, which is not called for a paste that is the first command after the field
;; came under point by itself.
(define (%after-command command)
  (when (memq command (list editing:paste editing:yank editing:yank-pop))
    (let ([state (%live)])
      (when (and state (eq? (ui/form:in (views:current)) (%shown-form state)))
        (%take! (%shown-form state))))))

(commands:define-command (try-again)
  "Connects to Chai anew."
  (chai/client:connect!))

;;; The form

(define (%make)
  (let* ([state #f]
         [form (ui/form:make %name mode '((pasted . "") (name . ""))
                 (lambda (form)
                   (if state (%rows form) (list (ui/form:title "Chai accounts")))))])
    (set! state (%make-shown form #f #f #f #f #f))
    (set! %state state)
    ;; What is typed or pasted here is a secret, which undo, the kill ring and the recent keys are not to keep.
    (buffers:with-buffer (ui/form:buffer form) (options:set-local! keys:secret? #t))
    (ui/form:update! form)
    state))

(define (show! vendor account)
  "Shows the form of Chai's accounts, at the account ACCOUNT of VENDOR when both are strings."
  (let ([state (or (%live) (call-as-owner %self %make))])
    (unless (%shown-signing state)
      (%shown-wanted-set! state (and vendor account (cons vendor account)))
      (%shown-note-set! state #f)
      (%shown-failed-set! state #f)
      (when (%shown-vendors state) (%choose! state #t)))
    (ui/form:show! (%shown-form state))
    (ui/form:update! (%shown-form state))
    (chai/client:connect!)
    (when (chai/client:connected?) (%load!))))

;; The choices of the form are no work that closing it loses.
(define (%nothing-to-lose next form)
  (and (not (and %state (eq? form (%shown-form %state)))) (next form)))

(define (%killed b)
  (when (and %state (eq? b (ui/form:buffer (%shown-form %state))))
    (%forget-sign-in!)
    (set! %state #f)))

(define (%connection-changed)
  (let ([state (%live)])
    (when state
      (%update!)
      (when (chai/client:connected?) (%load!)))))

(advice-add! ui/form:changed? %nothing-to-lose)
(hooks:add! buffers:killed %killed)
(hooks:add! chai/client:connection-changed %connection-changed)
(hooks:add! commands:after-command %after-command)

(keys:bind! keymap "C-c C-c" continue)
(keys:bind! keymap "C-c C-k" cancel)
(keys:bind! %link-keymap "RET" open-link)
(keys:bind! %paste-keymap "RET" take)

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list open-link continue cancel sign-out take try-again))

(tables:set! web:stylesheets 'chai/accounts "accounts.css")

(on-exit (lambda () (%forget-sign-in!)))
