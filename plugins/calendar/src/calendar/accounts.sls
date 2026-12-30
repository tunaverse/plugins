#!tuna
(plugin (calendar accounts))
(import (calendar store) (calendar caldav) (calendar secrets) (calendar on-thread) (plugins) (only (base64) bytevector->base64))

(define (%passwords-folder) (string-append (plugins:data-folder) "/calendar/passwords"))

(define (password-file id)
  "Returns the path of the password file of the account numbered ID."
  (format "~a/~a" (%passwords-folder) id))

(define %fsync (begin (load-shared-object #f) (foreign-procedure "fsync" (int) int)))
(define %c-open (foreign-procedure (__varargs_after 2) "open" (string int int) int))
(define %c-close (foreign-procedure "close" (int) int))

;; Some file systems cannot flush a folder; the file is flushed anyway.
(define (%sync-folder! folder)
  (let ([fd (%c-open folder 0 0)])
    (when (fx>= fd 0)
      (%fsync fd)
      (%c-close fd))))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))
    (%sync-folder! (path-parent folder))))

;; Flushed before the rename, or the name can reach the disk before the
;; password, and the folder after it, or the name itself can be lost.
(define (%write-password! id password)
  (let* ([path (password-file id)] [temporary (format "~a.~a.new" path (get-process-id))])
    (%make-folder! (%passwords-folder))
    (chmod (%passwords-folder) #o700)
    (delete-file temporary)
    (guard (c [#t (delete-file temporary) (raise c)])
      (let ([port (open-file-output-port temporary
                    (file-options no-fail perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))])
        (dynamic-wind
          void
          (lambda ()
            (put-bytevector port (string->utf8 password))
            (flush-output-port port)
            (unless (fx= 0 (%fsync (port-file-descriptor port)))
              (errorf 'calendar "cannot write the password to disk")))
          (lambda () (close-port port))))
      (rename-file temporary path))
    (%sync-folder! (%passwords-folder))))

(define (%read-password id)
  (guard (c [(i/o-error? c) #f])
    (let ([bytes (call-with-port (open-file-input-port (password-file id)) get-bytevector-all)])
      (and (bytevector? bytes) (utf8->string bytes)))))

(define (usable-password? text)
  "Returns whether TEXT can be a password."
  (and (string? text) (< 0 (string-length text))
       (not (exists (lambda (c) (memv c '(#\nul #\newline #\return))) (string->list text)))))

(define (%base64 text)
  (bytevector->base64 (string->utf8 text)))

(define (session hosts user password)
  "Returns a CalDAV session that signs in as USER with PASSWORD to the hosts HOSTS alone."
  (let ([basic (%base64 (string-append user ":" password))])
    ;; A server has these once it was signed in to, and can repeat them.
    (calendar/secrets:note! (list password (%base64 password) basic))
    (let ([header (string-append "Basic " basic)])
      (calendar/caldav:make-session hosts (lambda (refused?) (and (not refused?) header))))))

(define (open-session account)
  "Returns the session of ACCOUNT, or #f when its password is not there."
  (let ([password (calendar/on-thread:call (lambda () (%read-password (calendar/store:account-id account))))])
    (and password
         (session (calendar/store:account-hosts account) (calendar/store:account-user account) password))))

(define (add! name url user home hosts addresses mails? calendars hidden password)
  "Adds the account and keeps PASSWORD with it, both or neither, and returns its number. The other arguments are calendar/store:add-account!'s."
  (calendar/store:add-account! name url user home hosts addresses mails? calendars hidden
    (lambda (id) (%write-password! id password))))

(define (set-password! account password)
  "Keeps PASSWORD as that of ACCOUNT."
  (unless (usable-password? password) (errorf 'calendar "That is no password"))
  (calendar/on-thread:call (lambda () (%write-password! (calendar/store:account-id account) password))))

(define (remove! account)
  "Removes ACCOUNT with its events and password from this computer. Nothing is asked of the server."
  (let ([id (calendar/store:account-id account)])
    (calendar/store:remove-account! id)
    (calendar/on-thread:call (lambda () (delete-file (password-file id))))))

;; A test names servers of its own.
(define %domain-url calendar/caldav:server-url)

(define (domain-url domain)
  "Returns the address where the calendars of an address at DOMAIN are first looked for, or #f."
  (%domain-url domain))

(define (set-domain-url! procedure)
  "Takes PROCEDURE, of a domain, to give what domain-url returns."
  (set! %domain-url procedure))

(define %icloud "https://caldav.icloud.com/")

(define (icloud-url) "Returns the address of iCloud's CalDAV server." %icloud)

(define (set-icloud-url! url)
  "Takes URL as the address of iCloud's CalDAV server."
  (set! %icloud url))

(define (icloud-hosts)
  "Returns the hosts an iCloud password may go to: iCloud sends each account to a host of its own."
  (let ([host (calendar/caldav:url-authority %icloud)])
    (if (string=? host "caldav.icloud.com")
        (list host "*.icloud.com")
        (list host))))
