#!tuna
(plugin (mail-test adding))
(import (processes) (options) (test-runner) (test-user) (views) (buffers) (layout) (minibuffer) (file-picker) (echo-area)
        (mail) (mail store) (mail servers) (mail accounts) (mail questions) (mail setup) (mail sync) (mail send)
        (mail-test maildir) (mail-test server) (mail-test sending) (mail-test signing) (mail-test screens))

(define robin "robin@work.example")
(define dee "dee@home.example")

(define %smtp #f)

(define (smtp) %smtp)

;; What the lookup says of each domain; nothing is asked of the network.
(define (find-servers! found) (override-set! mail/questions:find-servers (lambda (domain) (if (procedure? found) (found domain) found))))

(define (receiving) (mail-test/signing:receiving (mail-test/server:port)))

(define sending
  (case-lambda
    [() (sending %smtp)]
    [(server) (mail-test/signing:sending server)]))

(define (found named-by provider . oauth?) (make-finding (receiving) (sending) (null? oauth?) named-by provider))

;; msmtp's TLS library reads no variable that names certificates.
(define (start! . options)
  (apply mail-test/server:start! (list (cons robin mail-test/signing:password) (cons dee "secret")) options)
  (set! %smtp (mail-test/sending:start-tls! "adding" "authok"))
  (mail-test/signing:trust! (mail-test/server:certificate) (mail-test/sending:certificate))
  (options:set! mail/send:program (list "msmtp" (string-append "--tls-trust-file=" (mail-test/sending:certificate))))
  (find-servers! (found 'domain #f)))

(define (stop!)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (mail-test/server:stop!)
  (mail-test/sending:stop! %smtp))

(define (question) (let ([p (minibuffer:current-prompt)]) (and p (minibuffer:prompt-question p))))

(define (asked? start) (let ([q (question)]) (and q (mail-test/maildir:starts-with? q start))))

(define (wait-for-question! start) (mail-test/screens:wait-until (lambda () (asked? start))))

(define (input) (minibuffer:input (minibuffer:current-prompt)))

(define (%clear!) (unless (string=? "" (input)) (test-user:press! "C-a C-k")))

(define (answer! start text)
  (wait-for-question! start)
  (%clear!)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (press! start keys) (wait-for-question! start) (test-user:press! keys))

(define (lines) (let ([b (buffers:find "*mail accounts*")]) (if b (mail-test/screens:lines-of b) '())))

(define (shows? part) (exists (lambda (line) (mail-test/maildir:contains? line part)) (lines)))

(define (wait-until-shows! part) (mail-test/screens:wait-until (lambda () (shows? part))))

(define (tone part)
  (let ([line (find (lambda (e) (mail-test/maildir:contains? (test-user:element-text e) part)) (mail-test/screens:elements "mail-account-line"))])
    (and line (test-user:element-attribute line "data-tone"))))

;; Up to the question that comes after a password both servers take.
(define (to-password! address name)
  (mail:accounts)
  (test-user:press! "a")
  (answer! "Address: " address)
  (answer! "Your name" name)
  (press! "Use these servers? " "y"))

(define (choose-other-folder! path)
  (wait-for-question! "Keep mail in: ")
  (test-user:type! "Another")
  (mail-test/screens:wait-until (lambda () (asked? "Keep mail in: ")))
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (and (asked? "Keep mail in: ") (mail-test/maildir:contains? (input) "/"))) question)
  (%clear!)
  (test-user:type! path)
  (test-user:press! "RET"))

(define (wait-until-idle!)
  (mail-test/screens:wait-until (lambda () (and (not (question)) (not (mail/setup:busy?)) (not (mail/accounts:changing?)))))
  (test-runner:wait-until (lambda () (not (mail/sync:running?))) (lambda () (mail-test/screens:text-of (buffers:find "*mail-sync*"))))
  (test-user:settle))

(define (add! address password name way . folder)
  (to-password! address name)
  (answer! "Password: " password)
  (when (pair? folder) (choose-other-folder! (car folder)))
  (press! "How? " way)
  (wait-until-idle!))

(define (added address) (find (lambda (a) (string=? address (mail/accounts:address a))) (mail/accounts:all)))

(define (settings . parts) (apply string-append mail/accounts:settings-folder (map (lambda (p) (string-append "/" p)) parts)))

(define (text-of path) (utf8->string (mail-test/maildir:read-file path)))

(define (files-of id) (let ([found (mail/store:messages (list id))]) (if (null? found) '() (mail/store:message-files (car found)))))

(define (folders-of address id)
  (let ([root (string-append (mail/accounts:folder) "/" address "/")])
    (list-sort string<?
      (map (lambda (path) (let ([folder (path-parent (path-parent path))]) (substring folder (string-length root) (string-length folder))))
           (files-of id)))))

(define (letter id to) (mail-test/maildir:simple-message id "Ann <ann@example.net>" to id "Sun, 01 Nov 2026 09:00:00 +0000"))
