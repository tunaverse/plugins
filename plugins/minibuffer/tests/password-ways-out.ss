#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (tables) (keys) (web) (buffers) (views) (editing) (kill-ring) (clipboard) (undo) (lossage)
        (echo-area) (ask) (saved) (isearch) (line-picker) (occur) (help) (dabbrev) (completion) (completion-popup) (actions) (flash)
        (minibuffer) (minibuffer-test reading))

(define laptop (test-user:client))

(define phone (test-user:open-client))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length text))
           (or (string=? part (substring text i (fx+ i n))) (loop (fx+ i 1)))))))

(define saved-folder (string-append (getenv "HOME") "/.local/share/tuna/saved"))

;; A file is written under a name ending in .new, which goes once it is
;; whole, so what is read here is listed without those.
(define (files-under path)
  (cond
    [(string=? "new" (path-extension path)) '()]
    [(file-directory? path) (apply append (map (lambda (name) (files-under (string-append path "/" name))) (directory-list path)))]
    [(file-exists? path) (list path)]
    [else '()]))

(define (file-text path)
  (call-with-port (open-file-input-port path (file-options) (buffer-mode block) (make-transcoder (utf-8-codec)))
    (lambda (p) (let ([text (get-string-all p)]) (if (eof-object? text) "" text)))))

;; Saved data is written in the order it was set, so once this is in its
;; file, all set before it is in theirs.
(saved:define-saved count 0 fixnum?)

(define (wait-for-saved-files!)
  (saved:set! count (fx+ (count) 1))
  (let ([written (format "~a\n" (count))])
    (test-runner:wait-until
      (lambda () (exists (lambda (path) (and (string=? "count.ss" (path-last path)) (string=? written (file-text path)))) (files-under saved-folder))))))

(define (places-holding text)
  (define (in? v) (contains? (if (string? v) v (format "~s" v)) text))
  ;; A password shown is drawn an element a character.
  (define (on-screen? client)
    (let ([inputs (test-user:elements (test-user:screen client) "minibuffer-input")])
      (or (in? (test-user:screen client)) (exists (lambda (input) (in? (test-user:element-text input))) inputs))))
  (test-user:settle)
  (wait-for-saved-files!)
  (append
    (if (exists (lambda (entry) (in? (kill-ring:text entry))) (kill-ring:entries)) '("the kill ring") '())
    (let ([selection (editing:primary-selection)]) (if (and selection (in? (kill-ring:text (list selection)))) '("the primary selection") '()))
    (if (exists in? (append (test-user:take-page-calls! laptop) (test-user:take-page-calls! phone))) '("a browser's clipboard") '())
    (if (on-screen? laptop) '("the screen") '())
    (if (on-screen? phone) '("the other browser's screen") '())
    (if (in? (lossage:recent-keys)) '("the lossage") '())
    (map buffers:name (filter (lambda (b) (in? (minibuffer-test/reading:buffer-text b))) (buffers:all)))
    (map path-last (filter (lambda (path) (in? (file-text path))) (files-under saved-folder)))))

(define (asking) (minibuffer-test/reading:start! (lambda () (ask:password "Password: "))))

(define (quit-prompts!)
  (when (minibuffer:current-prompt)
    (test-user:press! "C-g")
    (quit-prompts!)))

;; Each password is its own, so what one way let out is not found again
;; by the test of another.
(define asked 0)

(define (new-password!)
  (set! asked (fx+ asked 1))
  (format "pw~ax" (fx+ asked 100)))

;; Where the password is found while the question waits, after USE, given
;; it, was tried on it, and once it was quit.
(define (found-after type use)
  (let ([password (new-password!)])
    (test-user:show! "|some text")
    (asking)
    (let* ([reported (format "~s" (test-runner:shown-reports-during (lambda () (type password) (use password))))]
           [during (places-holding password)])
      (quit-prompts!)
      (list (if (contains? reported password) (cons "a report" during) during)
            (places-holding password)))))

(define nowhere '(() ()))

(define (after-keys . keys) (found-after test-user:type! (lambda (password) (for-each test-user:press! keys))))

(define (after-command command . keys)
  (keys:bind! keys:global "C-c w" command)
  (apply after-keys "C-c w" keys))

(define (paste! text)
  (web:post-input! laptop (list (cons "type" "paste") (cons "text" text)))
  (test-user:settle))

(test "a password typed is in no buffer, screen, message, record or saved file, while its question waits or after a quit"
  (check-equal? nowhere (after-keys)))

(test "a kill in a password question deletes and keeps nothing: neither the kill ring, its file nor a clipboard gets it"
  (let ([before (kill-ring:entries)])
    (check-equal? nowhere (after-keys "C-a C-k"))
    (check-equal? nowhere (after-keys "M-DEL"))
    (check-equal? nowhere (after-keys "C-a M-d"))
    (check-equal? nowhere (after-keys "C-S-DEL"))
    (check-equal? nowhere (after-keys "C-a C-SPC C-e C-w"))
    (check-equal? nowhere (after-keys "C-x h C-w"))
    (check-equal? before (kill-ring:entries))))

(test "a region in a password question is copied nowhere, and becomes no primary selection"
  (let ([before (kill-ring:entries)] [selection (editing:primary-selection)])
    (check-equal? nowhere (after-keys "C-a C-SPC C-e"))
    (check-equal? nowhere (after-keys "C-a C-SPC C-e M-w"))
    (check-equal? before (kill-ring:entries))
    (check-equal? selection (editing:primary-selection))))

(test "a password pasted goes in the question alone, and the same text killed elsewhere later is copied"
  (let ([before (kill-ring:entries)] [r (asking)])
    (test-user:type! "ad")
    (test-user:press! "C-b")
    (paste! "pasted")
    (check-equal? nowhere (list (places-holding "pasted") '()))
    (check-equal? before (kill-ring:entries))
    (test-user:type! "-")
    (test-user:press! "RET")
    (check-equal? "apasted-d" (minibuffer-test/reading:result r))
    (test-user:show! "|pasted")
    (test-user:press! "C-k")
    (check-equal? '("pasted") (map cdr (filter (lambda (call) (equal? "tunaCopy" (car call))) (test-user:take-page-calls! laptop))))))

(test "a password yanked from the kill ring answers, and M-y puts an older kill in its place"
  (kill-ring:push! (list "older"))
  (kill-ring:push! (list "newer"))
  (let ([r (asking)])
    (test-user:press! "C-y")
    (check-equal? "newer" (minibuffer-test/reading:input))
    (test-user:press! "M-y")
    (test-user:type! "!")
    (test-user:press! "RET")
    (check-equal? "older!" (minibuffer-test/reading:result r))))

(test "TAB shows a password in the browser that asks alone, a browser that connects later included, and hides it again"
  (let ([password (new-password!)] [r (asking)])
    (define (drawn client)
      (let ([input (car (test-user:elements (test-user:screen client) "minibuffer-input"))]) (test-user:element-text input)))
    (test-user:type! password)
    (test-user:press! "TAB")
    (check-equal? '("the screen") (places-holding password))
    (let ([tablet (test-user:open-client)])
      (test-user:settle)
      (check-equal? (list password "••••••" "••••••") (map drawn (list laptop phone tablet)))
      (test-user:press! phone "TAB")
      (check-equal? (list "••••••" password "••••••") (map drawn (list laptop phone tablet)))
      (test-user:press! phone "TAB")
      (check-equal? (list "••••••" "••••••" "••••••") (map drawn (list laptop phone tablet))))
    (quit-prompts!)
    (check-equal? '() (places-holding password))))

(test "what searches, completes, describes or acts on the text at point reads no password: not isearch's C-w and its history, M-/, C-M-/, C-M-i, C-h, C-. or C-;"
  (check-equal? nowhere (after-keys "C-a C-s C-w"))
  (check-equal? nowhere (after-keys "C-a C-s C-w RET"))
  (check-equal? nowhere (after-keys "C-a C-s C-M-w RET"))
  (check-equal? nowhere (after-keys "M-/"))
  (check-equal? nowhere (after-keys "C-M-/"))
  (check-equal? nowhere (after-keys "C-M-i"))
  (check-equal? nowhere (after-keys "C-h o"))
  (check-equal? nowhere (after-keys "C-h l"))
  (check-equal? nowhere (after-keys "C-."))
  (check-equal? nowhere (after-keys "C-. w"))
  (check-equal? nowhere (after-keys "C-. w RET"))
  (check-equal? nowhere (after-keys "C-. i" "RET"))
  (check-equal? nowhere (after-keys "C-;")))

(test "a list of the prompt's lines, as line-picker and occur show, holds no password, and flash labels none"
  (check-equal? nowhere (after-command line-picker:line))
  (check-equal? nowhere (after-command occur:occur "." "RET"))
  (check-equal? nowhere (after-command editing:count-words))
  (let ([labels #f])
    (keys:bind! keys:global "C-c w" flash:jump)
    (check-equal? nowhere
      (found-after test-user:type!
        (lambda (password)
          (test-user:press! "C-c w")
          (test-user:type! "pw1")
          (set! labels (length (test-user:elements (test-user:screen) "flash-label"))))))
    (check-equal? 0 labels)))

(test "undo and the prompt's histories get no password"
  (check-equal? nowhere (after-keys "C-/"))
  (check-equal? nowhere (after-keys "M-p"))
  (check-equal? nowhere (after-keys "M-r")))

(test "a report of an error raised while a password is typed holds none of it, though the error names the prompt"
  (let ([failing (lambda (p) (error 'password-test "failed" p (minibuffer:current-prompt)))])
    (hooks:add! minibuffer:input-changed failing)
    (let ([found (after-keys)])
      (hooks:remove! minibuffer:input-changed failing)
      (check-equal? nowhere found))))

(test "a password question that ended, by RET, C-g or a cancel of its command, gives prompt-ended's entries no input"
  (let* ([ended '()] [note (lambda (p) (set! ended (cons (minibuffer:input p) ended)))])
    (hooks:add! minibuffer:prompt-ended note)
    (let ([answered (asking)])
      (test-user:type! "abc")
      (test-user:press! "RET")
      (check-equal? "abc" (minibuffer-test/reading:result answered)))
    (after-keys)
    (let ([cancelled (asking)])
      (test-user:type! "abc")
      (cancel-task (minibuffer-test/reading:task cancelled))
      (test-user:settle))
    (hooks:remove! minibuffer:prompt-ended note)
    (check-equal? '("" "" "") ended)))

(test "every edit keeps the password typed: in the middle, over a region, transposed, copied, capitalized, which changes nothing, and cleared"
  (let ([r (asking)])
    (test-user:type! "abcdef")
    (test-user:press! "C-b C-b DEL")
    (check-equal? "abcef" (minibuffer-test/reading:input))
    (test-user:type! "•é")
    (check-equal? "abc•éef" (minibuffer-test/reading:input))
    (test-user:press! "C-d C-a C-d")
    (check-equal? "bc•éf" (minibuffer-test/reading:input))
    (test-user:press! "C-f C-t M-u C-e C-t")
    (check-equal? "cb•fé" (minibuffer-test/reading:input))
    (keys:bind! keys:global "C-c w" editing:duplicate-dwim)
    (test-user:press! "C-a C-f C-SPC C-f C-f C-c w")
    (check-equal? "cb•b•fé" (minibuffer-test/reading:input))
    (test-user:press! "C-w")
    (check-equal? "cb•fé" (minibuffer-test/reading:input))
    (test-user:press! "C-k")
    (check-equal? "c" (minibuffer-test/reading:input))
    (check-equal? "•" (test-user:element-text (car (test-user:elements (test-user:screen) "minibuffer-input"))))
    (test-user:press! "C-u")
    (check-equal? "" (minibuffer-test/reading:input))
    (test-user:type! "z y")
    (test-user:press! "RET")
    (check-equal? "z y" (minibuffer-test/reading:result r))))

(test "a question asked over a password's leaves it as typed, and minibuffer:exit answers with it"
  (let ([r (asking)])
    (test-user:type! "outer")
    (let ([inner (minibuffer-test/reading:start! (lambda () (ask:password "Inner: ")))])
      (test-user:type! "inner")
      (test-user:press! "RET")
      (check-equal? "inner" (minibuffer-test/reading:result inner)))
    (test-user:type! "!")
    (keys:bind! keys:global "C-c w" minibuffer:exit)
    (test-user:press! "C-c w")
    (check-equal? "outer!" (minibuffer-test/reading:result r))))

(define (drawn client) (test-user:element-text (car (test-user:elements (test-user:screen client) "minibuffer-input"))))

(define prompt-buffer (car (filter minibuffer:buffer? (buffers:all))))

(test "a character that reached the prompt's buffer and nothing hid yet is a dot on every screen, and part of the answer"
  (let ([r (asking)])
    (test-user:type! "ab")
    (test-user:press! phone "TAB")
    (let ([start (minibuffer:input-start (minibuffer:current-prompt))])
      (buffers:with-silent-edits prompt-buffer (buffers:replace! prompt-buffer start start "clear"))
      (test-user:settle)
      (check-equal? '("•••••••" "clearab") (map drawn (list laptop phone)))
      ;; A view drawn for no browser.
      (check-equal? '("•" "•" "•" "•" "•" "•" "•")
        (apply append
          (map (lambda (entry)
                 (map (lambda (span) (cdr (assq 'replace (caddr span))))
                      (filter (lambda (span) (assq 'replace (caddr span)))
                              ((car entry) (minibuffer:prompt-view (minibuffer:current-prompt)) #f start (fx+ start 7)))))
               (tables:entries views:span-sources)))))
    (test-user:press! "RET")
    (check-equal? "clearab" (minibuffer-test/reading:result r))))

(test "a cancel between a key's edit and what follows it shows nothing, and the question answers with what was typed"
  (let ([cancelling? #f] [screens '()] [r (asking)])
    (define (cancel b e)
      (when (and cancelling? (eq? b prompt-buffer) (not (buffers:edit-silent? e)))
        (set! cancelling? #f)
        (cancel-task (current-task))))
    (define (note-screens ended)
      (ended)
      (set! screens (cons (drawn phone) screens)))
    (test-user:type! "hunter")
    (hooks:add! buffers:after-edit cancel -50)
    (advice-add! batch-ended note-screens)
    (set! cancelling? #t)
    (test-user:type! "2")
    (check-equal? #f cancelling?)
    (check-equal? '() (places-holding "2x"))
    (check (not (contains? (minibuffer-test/reading:buffer-text prompt-buffer) "2")))
    (check-equal? '() (test-runner:shown-reports-during (lambda () (test-user:press! "C-a C-f DEL C-e") (test-user:type! "!"))))
    (advice-remove! batch-ended note-screens)
    (hooks:remove! buffers:after-edit cancel)
    (check-equal? '() (remp (lambda (text) (for-all (lambda (c) (char=? c #\•)) (string->list text))) screens))
    (test-user:press! "RET")
    (check-equal? "unter2!" (minibuffer-test/reading:result r))))

(test "a prompt opened over a password question keeps its kills and its keys' record, and the question under it is secret again after"
  (define (secret?) (buffers:with-buffer prompt-buffer (keys:secret?)))
  (let ([r (asking)])
    (test-user:type! "ab")
    (let ([inner (minibuffer-test/reading:start! (lambda () (minibuffer:read "Name: ")))])
      (check-equal? #f (secret?))
      (test-user:type! "plain")
      (test-user:press! "C-a C-k")
      (check-equal? "plain" (kill-ring:text (kill-ring:current)))
      (check-equal? '("the kill ring" "a browser's clipboard" "texts.ss") (places-holding "plain"))
      (test-user:press! "C-y RET")
      (check-equal? "plain" (minibuffer-test/reading:result inner)))
    (check-equal? #t (secret?))
    (test-user:press! "C-a C-k")
    (check-equal? "plain" (kill-ring:text (kill-ring:current)))
    (test-user:press! "C-g")
    (check-equal? #f (secret?))))
