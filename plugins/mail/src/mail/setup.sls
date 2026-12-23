#!tuna
(import (buffers) (document) (views) (modes) (layout) (files) (commands) (hooks) (options) (tables) (web) (haml) (ui) (plugins)
        (mail store) (mail sync) (mail send) (only (mail html) clean-text))

(define %name "*mail set-up*")

(tables:define-table keymap "Keys in *mail set-up*.")

(hooks:define-hook mode-hook "Called in *mail set-up* when its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Mail") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%last-sync) (let ([r (mail/sync:last-result)]) (and r (mail/sync:result-status r))))

(define (checks)
  (append (mail/store:checks (eq? (%last-sync) 'ok)) (mail/sync:checks) (mail/send:checks)
          (if (eq? (%last-sync) 'failed)
              (list (mail/store:make-check #f
                      (format "The last sync failed: ~a. *mail-sync* holds all it said, and G tries again" (mail/sync:result-message (mail/sync:last-result)))
                      #f))
              '())))

(define (%check-checks who v)
  (unless (and (list? v) (for-all mail/store:check? v)) (assertion-violation who "not a list of checks" v)))

(define (problems checks)
  (%check-checks 'mail/setup:problems checks)
  (length (remp mail/store:check-ok? checks)))

;; A check names the folders of a mailbox, which can be many.
(define %longest-check 5000)

(define (%example-links example)
  (list " Examples: " (%example-link (list (cons 'folder "gmail") (cons 'file example)) "Gmail") ", "
        (%example-link (list (cons 'folder "imap") (cons 'file example)) "another provider")))

(define (%check-datum c i)
  (let ([text (clean-text (mail/store:check-text c) %longest-check)] [example (mail/store:check-example c)])
    (apply %check (list (cons 'key i) (cons 'ok (mail/store:check-ok? c)))
      (append (if example (cons* text "." (%example-links example)) (list text)) (list "\n")))))

(define (%datums checks)
  (append (list (%title '((key . title)) "Mail set-up\n"))
          (map %check-datum checks (iota (length checks)))
          (list (%hint '((key . hint)) "g checks again. G fetches mail once every line is right\n"))))

(define (%write! b checks)
  (buffers:reconcile! b (document:token (buffers:document b) 0) (%datums checks)))

(define (%make-buffer!)
  (let ([b (buffers:make %name (%checks '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    b))

(define (show! checks)
  (%check-checks 'mail/setup:show! checks)
  (let ([b (or (buffers:find %name) (%make-buffer!))])
    (%write! b checks)
    (layout:switch-to-buffer b)))

(define (open?) (and (buffers:find %name) #t))

(define (update! checks)
  (%check-checks 'mail/setup:update! checks)
  (let ([b (buffers:find %name)])
    (when b (%write! b checks))))

(define (%shell-word path)
  (let-values ([(out done) (open-string-output-port)])
    (put-char out #\')
    (string-for-each (lambda (c) (if (char=? c #\') (put-string out "'\\''") (put-char out c))) path)
    (put-char out #\')
    (done)))

(define (%store-password-command account)
  (format (if (memq (machine-type) '(ta6osx tarm64osx))
              "security add-generic-password -s mail -a ~a -w"
              "secret-tool store --label=\"mail ~a\" service mail account ~a")
    account account))

;; init.ss has a line for mail already, or this buffer could not show, so
;; its example is not to be added to it by a command.
(define (%what-to-do folder file path)
  (cond
    [(string=? file "init.ss")
     (list (format "Write this in ~a in place of its line for mail, then restart Tuna: M-x ending:restart-tuna"
             (files:abbreviated-path (plugins:configuration-file))))]
    [(string=? file "mbsyncrc")
     (list (format "cp -i ~a ~~/.mbsyncrc" (%shell-word path))
           (%store-password-command (cdr (assoc folder '(("gmail" . "gmail") ("imap" . "work"))))))]
    [(string=? file "msmtprc") (list (format "cp -i ~a ~~/.msmtprc" (%shell-word path)))]
    [else (list (format "cp -i ~a ~a" (%shell-word path) (%shell-word (mail/store:configuration-file))))]))

(define (%show-example! folder file)
  (let* ([path (string-append (path-parent (path-parent (module-file '(mail)))) "/examples/" folder "/" file)]
         [name (format "*mail example: ~a/~a*" folder file)]
         [text (format "~{~a\n~}\n~a" (%what-to-do folder file path) (call-with-input-file path get-string-all))]
         [b (or (buffers:find name) (buffers:make name ""))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode modes:special b)
    (buffers:reconcile! b (document:token (buffers:document b) 0) (list text))
    (buffers:set-read-only! b #t)
    (layout:switch-to-buffer b)))

(commands:define-command (%follow-example-link [link (ui:pushed-button)])
  "Shows the example file the link names."
  (%show-example! (document:node-attribute link 'folder) (document:node-attribute link 'file)))

(define (%draw-checks node view) (haml (:div.mail-setup (views:draw-children view node))))

(define (%draw-title node view) (haml (:h1.mail-setup-title (views:draw-children view node))))

(define (%draw-check node view)
  (let ([ok? (document:node-attribute node 'ok)])
    (haml (:div.mail-setup-check ([data-ok (if ok? "true" "false")])
            (:span.mail-setup-mark ([role "img"] [aria-label (if ok? "right" "wrong")]) (if ok? "✓" "✗"))
            (views:draw-children view node)))))

(define (%draw-hint node view) (haml (:div.mail-setup-hint (views:draw-children view node))))

(buffers:define-kind %checks (content nodes) (draw %draw-checks))
(buffers:define-kind %title (draw %draw-title))
(buffers:define-kind %check (draw %draw-check))
(buffers:define-kind %hint (draw %draw-hint))
(ui:define-link %example-link %follow-example-link)

(define (%set-local-options)
  (options:set-local! files:offer-save? #f))

(hooks:add! mode-hook %set-local-options)
(tables:set! web:stylesheets 'mail-setup "setup.css")
