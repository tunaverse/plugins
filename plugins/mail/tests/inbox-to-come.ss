#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (commands) (completion) (echo-area) (timers)
        (mail) (mail store) (mail servers) (mail sign-in) (mail accounts) (mail setup) (mail sync) (mail list) (mail compose) (mail-test maildir) (mail-test screens) (mail-test adding))

(mail-test/maildir:require-programs! '("notmuch"))

(define robin "robin@work.example")
(define dee "dee@home.example")
(define gate (mail-test/maildir:home "gate"))
(define refusal (mail-test/maildir:home "refusal"))

;; An inbox not here yet is waited for at the gate, then fails with a
;; refusal or brings one message.
(let ([path (mail-test/maildir:home "bin" "mbsync")])
  (mail-test/maildir:write-file! path
    (format "#!/bin/sh
[ \"$1\" = --version ] && { echo 'isync 1.5.1'; exit 0; }
for channel in \"$@\"; do :; done
address=${channel#*-}
inbox=~a/$address/INBOX
case $channel in
inbox-*) while [ ! -e ~a ] && [ ! -d $inbox ]; do sleep 0.05; done
  [ -e ~a ] && { cat ~a >&2; exit 1; }
  [ -d $inbox ] || { mkdir -p $inbox/cur $inbox/new $inbox/tmp; cp ~a/$address $inbox/new/; };;
esac
" (mail-test/maildir:mail-root) gate refusal refusal (mail-test/maildir:home "letters")))
  (mail-test/maildir:run! "chmod" "+x" path)
  (putenv "PATH" (string-append (mail-test/maildir:home "bin") ":" (getenv "PATH"))))

(for-each
  (lambda (address subject)
    (mail-test/maildir:write-file! (mail-test/maildir:home "letters" address) (mail-test/adding:letter subject address)))
  (list robin dee)
  '("one" "two"))

(define (account address)
  (mail/accounts:make address "Robin" (make-server "imap.home.example" 993 'tls 'whole) (make-server "smtp.home.example" 465 'tls 'whole) #f
    (mail/sign-in:make-mailbox '((archive . "Archive")) #f 1 #f)))

(define (close-gate!) (delete-file gate))
(define (open-gate!) (mail-test/maildir:write-file! gate ""))

(define (wait-until-fetched!) (test-runner:wait-until (lambda () (not (mail/sync:running?)))))

(define (wait-until-listed! name)
  (mail-test/screens:wait-until (lambda () (equal? name (mail-test/screens:shown-name)))))

(define (said) (echo-area:current-message))

(define being-fetched "The inbox is being fetched; it opens when it is here")
(define not-over "The first fetch is not over; G goes on with it")
(define not-over-line "The first fetch is not over. G goes on with it")

(define elsewhere (buffers:make "elsewhere" ""))

(define (go-elsewhere!) (layout:switch-to-buffer elsewhere))

(define (check-told! message)
  (check-equal? "*mail accounts*" (mail-test/screens:shown-name))
  (check-equal? message (said)))

(timers:hold-clock!)

(test "before an account's inbox has come, every way to a list shows the accounts in its place, and the list asked for last opens by itself"
  (mail:accounts)
  (mail/accounts:add! (account robin) "secret" (mail-test/maildir:mail-root))
  (mail-test/adding:wait-until-shows! "Fetching the inbox")
  (for-each
    (lambda (go)
      (go-elsewhere!)
      (echo-area:message! "")
      (go)
      (check-told! being-fetched)
      (check (mail-test/adding:shows? "Fetching the inbox")))
    (list
      (lambda () (mail:search "from:ann" #f))
      (lambda () (mail:go-to-list mail/list:inbox))
      (lambda () (mail:go-to-list mail/list:drafts))
      (lambda () (mail:open-folder mail/list:inbox))
      (lambda () (mail:mail))))
  (mail-test/screens:press-until-said! "RET" being-fetched)
  (check-told! being-fetched)
  (open-gate!)
  (wait-until-listed! (string-append "*mail: " robin " inbox*"))
  (check (member "Ann one" (mail-test/screens:lines)))
  (wait-until-fetched!))

(test "a second account's inbox is told of the same way, while the other accounts' mail is listed"
  (close-gate!)
  (mail:accounts)
  (mail/accounts:add! (account dee) "secret" (mail-test/maildir:mail-root))
  (mail-test/adding:wait-until-shows! "Fetching the inbox")
  (mail:search "from:ann" #f)
  (check-equal? "*mail: from:ann*" (mail-test/screens:shown-name))
  (mail:accounts)
  (mail-test/screens:goto! dee)
  (mail-test/screens:press-until-said! "RET" being-fetched)
  (check-told! being-fetched)
  (open-gate!)
  (wait-until-listed! (string-append "*mail: " dee " inbox*"))
  (check (member "Ann two" (mail-test/screens:lines)))
  (wait-until-fetched!))

(define (start-again!)
  (close-gate!)
  (for-each (lambda (a) (mail/accounts:remove! a #t)) (mail/accounts:all))
  (for-each (lambda (b) (when (mail-test/maildir:starts-with? (buffers:name b) "*mail") (buffers:kill! b))) (buffers:all))
  (mail:accounts)
  (mail/accounts:add! (account robin) "secret" (mail-test/maildir:mail-root))
  (mail-test/adding:wait-until-shows! "Fetching the inbox"))

(test "a first fetch that is stopped says that it is not over, and G fetches and opens the list asked for"
  (start-again!)
  (check-equal? #f (mail-test/adding:shows? not-over-line))
  (mail/sync:stop)
  (wait-until-fetched!)
  (mail-test/adding:wait-until-shows! not-over-line)
  (go-elsewhere!)
  (mail:mail)
  (check-told! not-over)
  (check (mail-test/adding:shows? not-over-line))
  (open-gate!)
  (test-user:press! "G")
  (wait-until-listed! "*mail: inbox*")
  (wait-until-fetched!))

(test "a first fetch that fails shows its reason, and no list is waited for in silence"
  (mail-test/maildir:write-file! refusal "Cannot resolve server 'imap.home.example': Name or service not known\n")
  (start-again!)
  (open-gate!)
  (wait-until-fetched!)
  (mail-test/adding:wait-until-shows! "failed: Cannot resolve server")
  (mail-test/adding:wait-until-shows! not-over-line)
  (go-elsewhere!)
  (mail:search "from:ann" #f)
  (check-told! not-over)
  (check (mail-test/adding:shows? "failed: Cannot resolve server"))
  (mail:go-to-list mail/list:drafts)
  (check-equal? "*mail: drafts*" (mail-test/screens:shown-name))
  (mail:accounts)
  (delete-file refusal)
  (test-user:press! "G")
  (wait-until-listed! "*mail: from:ann*")
  (wait-until-fetched!))

(test "a refused password says what to do about it, and no more"
  (mail-test/maildir:write-file! refusal "IMAP command 'AUTHENTICATE PLAIN <authdata>' returned an error: NO [AUTHENTICATIONFAILED] Authentication failed.\n")
  (start-again!)
  (open-gate!)
  (wait-until-fetched!)
  (mail-test/adding:wait-until-shows! "It is not tried again until p or G.")
  (check-equal? #f (mail-test/adding:shows? not-over-line))
  (delete-file refusal))

(define (addresses-said) (test-user:press! "TAB") (said))

(test "a draft written before the inbox has come says why it completes no address, and completes once it has"
  (start-again!)
  (mail:compose)
  (test-user:type! "ann")
  (mail-test/screens:wait-until (lambda () (equal? "No addresses to complete until the inbox is fetched" (addresses-said))))
  (open-gate!)
  (wait-until-fetched!)
  (test-user:settle)
  (echo-area:message! "")
  (test-user:press! "TAB")
  (check-equal? "Reading the addresses you write to…" (said)))
