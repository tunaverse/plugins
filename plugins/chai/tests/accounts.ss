#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation)
        (chat-test) (buffers) (document) (views) (layout) (kill-ring) (clipboard) (files) (buffer-picker) (web) (options))

;; A vendor of Chai's that no plugin of Tuna's knows. It takes the address
;; s3cret-pasted or a code typed on its page, which a file stands for, and
;; says in a file when a sign-in ended without one.
(define vendor "#!chai
(plugin vendor)
(import (chai) (models) (tables) (ai) (only (ai request) request-model))

(define (%file name) (string-append (getenv \"HOME\") \"/vendor-\" name))
(define (%write! name) (call-with-output-file (%file name) (lambda (out) (put-string out \"x\")) 'replace))
(define (%signed-in? account) (file-exists? (%file (string-append \"in-\" account))))

(define (%accounts)
  (map (lambda (name)
         (if (%signed-in? name)
             `((\"name\" . ,name) (\"signed-in\" . #t) (\"as\" . ,(string-append name \"@example.com\")))
             `((\"name\" . ,name) (\"signed-in\" . #f))))
    (cons \"default\"
      (if (%signed-in? \"coded\") '(\"coded\") '()))))

(define (%sign-in name show pasted refuse keep)
  (when (file-exists? (%file \"refused\")) (error #f \"Vendor is closed\"))
  (let delay () (when (file-exists? (%file \"hold\")) (pasted) (delay)))
  (show (if (string=? name \"coded\")
            '((\"address\" . \"https://vendor.invalid/device\") (\"code\" . \"WXYZ\") (\"note\" . \"Type the code there.\"))
            '((\"address\" . \"https://vendor.invalid/authorize?state=s3cret-state\") (\"paste\" . \"Address\") (\"note\" . \"Or paste it.\"))))
  (guard (c [#t (%write! \"ended\") (raise c)])
    (let wait ()
      (let ([line (pasted)])
        (cond
          [(or (equal? line \"s3cret-pasted\") (and (not line) (file-exists? (%file \"approved\"))))
           (keep (lambda () (%write! (string-append \"in-\" name))))
           (string-append name \"@example.com\")]
          [line (refuse \"that address is of another sign-in\") (wait)]
          [else (wait)])))))

(define (%sign-out name)
  (let delay () (when (file-exists? (%file \"slow\")) (sleep (make-time 'time-duration 50000000 0)) (delay)))
  (delete-file (%file (string-append \"in-\" name)))
  (if (file-exists? (%file \"unconfirmed\")) \"You can end it at vendor.invalid.\" #t))

(define (%answer request)
  (unless (%signed-in? \"default\") (models:raise-signed-out \"vendor\" \"default\" \"there is no sign-in for Vendor\"))
  (json->message
    `((\"role\" . \"assistant\") (\"format\" . \"vendor\") (\"vendor\" . \"vendor\") (\"account\" . \"default\")
      (\"model\" . ,(request-model request)) (\"served-model\" . ,(request-model request))
      (\"parts\" . ,(vector '((\"type\" . \"text\") (\"text\" . \"You are signed in\")))) (\"stop\" . \"end\"))))

(define %provider (make-provider \"vendor\" %answer))
(tables:set! models:providers \"vendor\" (lambda () %provider))
(tables:set! models:sign-ins \"vendor\" (models:make-sign-in \"Vendor\" \"https://vendor.invalid/usage\" %accounts %sign-in %sign-out))
")

(chai-test:write-file! (string-append (getenv "HOME") "/.config/chai/lib/vendor.sls") vendor)
(chai-test:serve! "(import (vendor))")

(define (vendor-file name) (string-append (getenv "HOME") "/vendor-" name))
(define (touch! name) (chai-test:write-file! (vendor-file name) "x"))
(define (ended?) (file-exists? (vendor-file "ended")))

(define (screen) (test-user:element-text (test-user:screen)))
(define (on-screen part) (chai-test:waiting-for (lambda () (chai-test:contains? (screen) part))))
(define (off-screen part) (chai-test:waiting-for (lambda () (not (chai-test:contains? (screen) part)))))

(define (button label)
  (find (lambda (e) (chai-test:contains? (test-user:element-text e) label))
    (append (test-user:elements (test-user:screen) "ui-button") (test-user:elements (test-user:screen) "ui-form-choice"))))

(define (click! label)
  (chai-test:waiting-for (lambda () (button label)))
  (test-user:click-element! (button label)))

(define (links)
  (map (lambda (e) (test-user:element-attribute e "href")) (test-user:elements (test-user:screen) "chai-link")))

(define (paste! text)
  (web:post-input! (test-user:client) (list (cons "type" "paste") (cons "text" text)))
  (test-user:settle))

(define (field-text)
  (apply string-append (map test-user:element-text (test-user:elements (test-user:screen) "ui-form-input"))))

;; The page calls that opened something.
(define (opened)
  (map cdr (filter (lambda (call) (equal? "tunaOpenPrivate" (car call))) (test-user:take-page-calls!))))

(define (everything)
  (apply string-append
    (append
      (map (lambda (b) (document:text (buffers:document b) 0 (document:length (buffers:document b)))) (buffers:all))
      (let loop ([entries (kill-ring:entries)]) (if (null? entries) '() (append (car entries) (loop (cdr entries))))))))

(define (contains-bytes? file)
  (let ([text (call-with-input-file file get-string-all)])
    (and (string? text) (chai-test:contains? text "s3cret"))))

;; Every file written but the vendor's own, as source or compiled.
(define (files-with-secrets folder)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)])
             (cond
               [(member name '(".cache" "cache" "lib" "store")) '()]
               [(file-symbolic-link? path) '()]
               [(file-directory? path) (files-with-secrets path)]
               [(and (file-regular? path) (contains-bytes? path)) (list path)]
               [else '()])))
      (directory-list folder))))

(define s (chai-test:started))

(define (form-open!)
  (chat/conversation:show! s)
  (test-user:settle)
  (test-user:press! "C-c C-p a")
  (on-screen "Chai accounts"))

(test "a reply that failed for its sign-in has a button that opens the form at that account, which signs in"
  (chai/client:set-model! s "vendor/any")
  (chai-test:say! "hello")
  (on-screen "there is no sign-in for Vendor")
  (click! "Sign in")
  (on-screen "Chai accounts")
  (on-screen "Not signed in")
  (opened)
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (check-equal? '("https://vendor.invalid/authorize?state=s3cret-state") (links))
  (check-equal? (links) (opened))
  (on-screen "Or paste it.")
  (on-screen "Address")
  (click! "Cancel")
  (on-screen "Not signed in")
  (chai-test:waiting-for ended?)
  (delete-file (vendor-file "ended"))
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (paste! "s3cret-nothing")
  (on-screen "that address is of another sign-in")
  (check-equal? "" (field-text))
  (paste! "s3cret-pasted")
  (on-screen "Signed in as default@example.com")
  (check-equal? '("https://vendor.invalid/usage") (links))
  (check (not (chai-test:contains? (everything) "s3cret")))
  (check-equal? '() (files-with-secrets (getenv "HOME")))
  (chat/conversation:show! s)
  (test-user:settle)
  (chai-test:say! "again")
  (on-screen "You are signed in"))

(test "the account that the button named is not chosen again once the user has chosen another"
  (delete-file (vendor-file "in-default"))
  (chai-test:say! "signed out meanwhile")
  (chai-test:waiting-for (lambda () (button "Sign in")))
  (click! "Sign in")
  (on-screen "Chai accounts")
  (click! "Another account")
  (test-user:settle)
  (test-user:press! "TAB")
  (test-user:type! "coded")
  (test-user:settle)
  (click! "Continue with Vendor")
  (on-screen "WXYZ")
  (touch! "approved")
  (on-screen "Signed in as coded@example.com")
  (delete-file (vendor-file "approved"))
  (delete-file (vendor-file "in-coded"))
  (touch! "in-default"))

(test "another account gets a name, and a code to type is shown until the vendor says it was"
  (form-open!)
  (click! "Another account")
  (test-user:settle)
  (test-user:press! "TAB")
  (test-user:type! "coded")
  (test-user:settle)
  (click! "Continue with Vendor")
  (test-user:settle)
  (on-screen "WXYZ")
  (on-screen "Type the code there.")
  (check (not (chai-test:contains? (screen) "Address")))
  (touch! "approved")
  (on-screen "Signed in as coded@example.com")
  (delete-file (vendor-file "approved")))

(test "after a sign-in that failed the same account can be tried again, and the failure is not told of another"
  (form-open!)
  (click! "Another account")
  (test-user:settle)
  (test-user:press! "TAB")
  (test-user:type! "late")
  (test-user:settle)
  (touch! "refused")
  (click! "Continue with Vendor")
  (on-screen "Vendor is closed")
  (click! "default")
  (off-screen "Vendor is closed")
  (click! "Another account")
  (on-screen "Vendor is closed")
  (delete-file (vendor-file "refused"))
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (click! "Cancel")
  (off-screen "Open Vendor's page")
  (chai-test:waiting-for ended?)
  (delete-file (vendor-file "ended")))

(test "signing out asks first, and says when the vendor did not confirm"
  (form-open!)
  (click! "default")
  (on-screen "Signed in as default@example.com")
  (click! "Sign out")
  (on-screen "Sign out of the Vendor account default?")
  (test-user:press! "n")
  (on-screen "Signed in as default@example.com")
  (touch! "unconfirmed")
  (click! "Sign out")
  (on-screen "Sign out of the Vendor account default?")
  (test-user:press! "y")
  (on-screen "did not confirm that the sign-in has ended. You can end it at vendor.invalid.")
  (on-screen "Not signed in")
  (delete-file (vendor-file "unconfirmed")))

(test "a sign-out that ends late leaves the sign-in begun meanwhile, which C-c C-c does not begin anew"
  (touch! "in-default")
  (form-open!)
  (click! "default")
  (on-screen "Signed in as default@example.com")
  (touch! "slow")
  (click! "Sign out")
  (on-screen "Sign out of the Vendor account default?")
  (test-user:press! "y")
  (on-screen "Signing out")
  (click! "Another account")
  (test-user:settle)
  (test-user:press! "TAB")
  (test-user:type! "late")
  (test-user:settle)
  (opened)
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (check-equal? 1 (length (eval-test/caught-reports:during (lambda () (test-user:press! "C-c C-c") (test-user:settle)))))
  (delete-file (vendor-file "slow"))
  (chai-test:waiting-for (lambda () (not (file-exists? (vendor-file "in-default")))))
  (test-user:settle)
  (on-screen "Open Vendor's page")
  (check-equal? 1 (length (opened)))
  (click! "Cancel")
  (off-screen "Open Vendor's page")
  (chai-test:waiting-for ended?)
  (delete-file (vendor-file "ended"))
  (click! "default"))

(test "killing the form ends a sign-in that goes on, without asking, and keeps the account as it was"
  (form-open!)
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (test-user:press! "C-x k")
  (test-user:press! "RET")
  (chai-test:waiting-for ended?)
  (check (not (file-exists? (vendor-file "in-default"))))
  (off-screen "Chai accounts")
  (delete-file (vendor-file "ended")))

(test "a paste is taken when it is the first thing done after the page arrives"
  (form-open!)
  (click! "Vendor")
  (touch! "hold")
  (click! "Continue with Vendor")
  (on-screen "Cancel")
  (test-user:settle)
  (delete-file (vendor-file "hold"))
  (on-screen "Open Vendor's page")
  (paste! "s3cret-pasted")
  (on-screen "Signed in as default@example.com")
  (click! "Sign out")
  (on-screen "Sign out of the Vendor account default?")
  (test-user:press! "y")
  (on-screen "Not signed in")
  (test-user:press! "C-c C-k")
  (off-screen "Chai accounts"))

(test "a Chai that is gone is said in the form, which works again when it is back"
  (form-open!)
  (click! "Vendor")
  (click! "Continue with Vendor")
  (on-screen "Open Vendor's page")
  (options:set! chai/client:command (list "no-such-chai"))
  (chai-test:stop-chai!)
  (on-screen "Chai is not installed")
  (off-screen "Open Vendor's page")
  (options:set! chai/client:command (list (chai-test:program)))
  (click! "Try again")
  (on-screen "Not signed in")
  (on-screen "Continue with Vendor"))
