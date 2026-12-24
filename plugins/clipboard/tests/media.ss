#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (commands) (web) (tables) (buffers) (document) (views) (layout) (minibuffer) (layout-split)
        (file-picker) (files) (auto-mode) (editing) (markdown) (markdown-test source) (files-test) (clipboard))

(define laptop (test-user:client))

(define (view) (layout:selected-view))

(define png #vu8(137 80 78 71 13 10 26 10))

(define (file type name size) (list (cons "type" type) (cons "name" name) (cons "size" size)))

(define next-id 0)

(define (item . files)
  (set! next-id (+ next-id 1))
  (list (cons "type" "clipboard-media") (cons "id" next-id) (cons "files" (list->vector files))))

(define (calls-of client name)
  (map cdr (filter (lambda (call) (equal? name (car call))) (test-user:take-page-calls! client))))

(define (field value key) (cdr (assoc key value)))

(define (calls-named calls name) (map cdr (filter (lambda (call) (equal? name (car call))) calls)))

;; Each case takes every page call before its failure and after it, so a
;; forget sent at either time is seen.
(define (asked-q! client)
  (let ([calls (test-user:take-page-calls! client)])
    (check-equal? '() (calls-named calls "tunaForgetMedia"))
    (let ([sends (calls-named calls "tunaSendMedia")])
      (check-equal? 1 (length sends))
      (check-equal? next-id (field (car sends) "id"))
      (field (car sends) "q"))))

(define (no-forget! client)
  (check-equal? '() (calls-named (test-user:take-page-calls! client) "tunaForgetMedia")))

(define (upload! client q index bytes)
  (let ([body (make-bytevector (+ 8 (bytevector-length bytes)))])
    (bytevector-u32-set! body 0 q (endianness little))
    (bytevector-u32-set! body 4 index (endianness little))
    (bytevector-copy! bytes 0 body 8 (bytevector-length bytes))
    ((tables:ref web:upload-handlers "clipboard-media") client body)))

;; A command that was given its files ends in a later batch, once the
;; job that writes them is done.
(define commands-ended 0)

(hooks:add! commands:after-command (lambda (command) (set! commands-ended (+ commands-ended 1))))

(define (report! client q sent)
  (let ([ended commands-ended])
    (web:post-report! client (list (cons "type" "clipboard-media") (cons "q" q) (cons "sent" sent)))
    (test-runner:wait-until (lambda () (> commands-ended ended)))
    (test-user:settle)))

;; A condition made by errorf holds its message unformatted.
(define (said c)
  (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (condition-message c)))

(define (post! client item)
  (map said
       (test-runner:reports-during (lambda () (web:post-input! client item) (test-user:settle)))))

(define (visit! path text)
  (files-test:write-text! path text)
  (let ([b (files:visit (string-append (getenv "HOME") "/" path))])
    (views:set-buffer! (view) b)
    (views:set-point! (view) (document:position (buffers:document b) (string-length text) (document:unit characters)))
    (markdown-test/source:settled b)
    (test-user:settle)
    b))

(define (place-mark v position)
  (format "t~a v~a.~a.~a" position (views:id v) (views:shown-count v) (buffers:version (views:buffer v))))

(files-test:folder! "~/m")

(test "a pasted PNG is sent for once a handler takes it, then written and linked; nothing is forgotten"
  (visit! "m/a.md" "See ")
  (options:set! markdown:ask-media-name? #f)
  (check-equal? '() (post! laptop (item (file "image/png" "image.png" 8))))
  (let ([q (asked-q! laptop)])
    (upload! laptop q 0 png)
    (report! laptop q #t))
  (check-equal? "See ![](image.png)|" (test-user:text))
  (check-equal? png (files-test:read-bytes "~/m/image.png"))
  (no-forget! laptop)
  (options:unset! markdown:ask-media-name?))

(test "a paste or drop larger in all than media-size-limit is refused before anything is sent, and its files are forgotten"
  (visit! "m/b.md" "")
  (check-equal? '("A paste or drop of 26.0 MB is over clipboard:media-size-limit (25.0 MB)")
    (post! laptop (item (file "image/png" "a.png" 13000000) (file "image/png" "b.png" 13000000))))
  (let ([calls (test-user:take-page-calls! laptop)])
    (check-equal? '() (filter (lambda (c) (equal? "tunaSendMedia" (car c))) calls))
    (check-equal? (list next-id) (map cdr (filter (lambda (c) (equal? "tunaForgetMedia" (car c))) calls))))
  (check-equal? "|" (test-user:text))
  (check-equal? '("A paste or drop of 25000001 bytes is over clipboard:media-size-limit (25000000 bytes)")
    (post! laptop (item (file "image/png" "a.png" 25000001))))
  (check-equal? (list next-id) (calls-of laptop "tunaForgetMedia")))

(test "a type no handler takes is refused before anything is sent, and its files are forgotten"
  (test-user:show! "plain|")
  (check-equal? '("No handler in this buffer for image/png") (post! laptop (item (file "image/png" "a.png" 8))))
  (let ([calls (test-user:take-page-calls! laptop)])
    (check-equal? '() (filter (lambda (c) (equal? "tunaSendMedia" (car c))) calls))
    (check-equal? (list next-id) (map cdr (filter (lambda (c) (equal? "tunaForgetMedia" (car c))) calls)))))

(test "C-g at the name question writes nothing and forgets the files"
  (visit! "m/c.md" "")
  (post! laptop (item (file "image/png" "image.png" 8)))
  (check (minibuffer:current-prompt))
  (test-runner:reports-during (lambda () (test-user:press! "C-g") (test-user:settle)))
  (check-equal? #f (minibuffer:current-prompt))
  (check-equal? (list next-id) (calls-of laptop "tunaForgetMedia"))
  (check-equal? '("a.md" "b.md" "c.md" "image.png") (files-test:folder-files "~/m")))

(test "a page that cannot send, sends bodies of another length or for another question, or never answers, has nothing written and, asked, is not told to forget"
  (visit! "m/d.md" "")
  (options:set! markdown:ask-media-name? #f)
  (post! laptop (item (file "image/png" "x.png" 8)))
  (let ([q (asked-q! laptop)])
    (check-equal? '("the page could not send the files")
      (map said (test-runner:reports-during (lambda () (report! laptop q #f))))))
  (no-forget! laptop)
  (post! laptop (item (file "image/png" "x.png" 8)))
  (let ([q (asked-q! laptop)])
    (upload! laptop q 0 #vu8(1 2 3))
    (upload! laptop (+ q 1) 0 png)
    (check-equal? '("the page did not send every file")
      (map said (test-runner:reports-during (lambda () (report! laptop q #t))))))
  (no-forget! laptop)
  (options:set! clipboard:media-seconds 1)
  (let ([ended commands-ended])
    (check-equal? '("its page did not answer in 1 s")
      (map said
           (test-runner:reports-during
             (lambda ()
               (web:post-input! laptop (item (file "image/png" "x.png" 8)))
               (test-runner:wait-until (lambda () (> commands-ended ended)))
               (test-user:settle))))))
  (asked-q! laptop)
  (options:unset! clipboard:media-seconds)
  (check-equal? "|" (test-user:text))
  (check-equal? '("a.md" "b.md" "c.md" "d.md" "image.png") (files-test:folder-files "~/m"))
  (options:unset! markdown:ask-media-name?))

(test "a page that goes while its files are waited for has nothing written"
  (let ([phone (test-user:open-client)])
    (visit! "m/e.md" "")
    (options:set! markdown:ask-media-name? #f)
    (post! phone (item (file "image/png" "y.png" 8)))
    (check-equal? 1 (length (calls-of phone "tunaSendMedia")))
    (test-runner:reports-during (lambda () (web:close-client! phone) (test-user:settle)))
    (check-equal? "|" (test-user:text))
    (check (not (files-test:exists? "~/m/y.png")))
    (options:unset! markdown:ask-media-name?)))

(test "a drop goes in at the position it names, in the view it names; one naming no view goes to point; a stale one writes nothing"
  (visit! "m/f.md" "one two")
  (options:set! markdown:ask-media-name? #f)
  (let ([v (view)])
    (views:set-point! v 1)
    (post! laptop (cons (cons "at" (vector (place-mark v 4))) (item (file "image/png" "drop.png" 8))))
    (let ([q (field (car (calls-of laptop "tunaSendMedia")) "q")])
      (upload! laptop q 0 png)
      (report! laptop q #t))
    (check-equal? "one![](drop.png)| two" (test-user:text))
    (views:set-point! v 1)
    (post! laptop (cons (cons "at" (vector "part:status")) (item (file "image/png" "here.png" 8))))
    (let ([q (field (car (calls-of laptop "tunaSendMedia")) "q")])
      (upload! laptop q 0 png)
      (report! laptop q #t))
    (check-equal? "![](here.png)|one![](drop.png) two" (test-user:text))
    (let ([stale (format "t4 v~a.~a.~a" (views:id v) (+ 1 (views:shown-count v)) (buffers:version (views:buffer v)))])
      (check-equal? '("Stale place: what the page pointed at is gone")
        (post! laptop (cons (cons "at" (vector stale)) (item (file "image/png" "gone.png" 8))))))
    (check-equal? (list next-id) (calls-of laptop "tunaForgetMedia"))
    (check (not (files-test:exists? "~/m/gone.png"))))
  (options:unset! markdown:ask-media-name?))

(test "an item without its files, or with a file that is not one, is reported as no clipboard item, and the files of an item with an id are forgotten"
  (for-each
    (lambda (bad)
      (check-equal? '((clipboard "not a clipboard item"))
        (map (lambda (c) (list (condition-who c) (condition-message c)))
             (test-runner:reports-during (lambda () (web:post-input! laptop bad) (test-runner:wait-for-batch)))))
      (check-equal? '(1) (calls-of laptop "tunaForgetMedia")))
    (list '(("type" . "clipboard-media") ("id" . 1))
          (list (cons "type" "clipboard-media") (cons "id" 1) (cons "files" (vector)))
          (list (cons "type" "clipboard-media") (cons "id" 1) (cons "files" (vector (file "Image/PNG" "a" 1))))
          (list (cons "type" "clipboard-media") (cons "id" 1) (cons "files" (vector (file "image/png" "a" -1)))))))

(test "pages listen for drags and drops of files on the window"
  (check-equal? "@tunaDragOver(evt)" (tables:ref web:page-attributes "data-on:dragover__window"))
  (check-equal? "@tunaDrop(evt)" (tables:ref web:page-attributes "data-on:drop__window")))

(test "a drop in a locked view does nothing, and its files are forgotten"
  (visit! "m/g.md" "locked")
  (let ([locked (find (lambda (v) (layout:locked? (layout:view-node v))) (layout:views))])
    (check (views:view? locked))
    (check-equal? '() (post! laptop (cons (cons "at" (vector (place-mark locked 1))) (item (file "image/png" "no.png" 8)))))
    (let ([calls (test-user:take-page-calls! laptop)])
      (check-equal? '() (filter (lambda (c) (equal? "tunaSendMedia" (car c))) calls))
      (check-equal? (list next-id) (map cdr (filter (lambda (c) (equal? "tunaForgetMedia" (car c))) calls))))
    (check-equal? "locked|" (test-user:text))))

(test "a drop selects the view it names, drops its other cursors and its mark, and with no position leaves point"
  (options:set! markdown:ask-media-name? #f)
  (visit! "m/h.md" "one two three")
  (let* ([first (view)] [second (layout-split:split-view! first (layout-split:direction row))] [b (views:buffer first)])
    (layout:select! first)
    (test-user:settle)
    (views:set-point! second 9)
    (views:add-cursor! second 2)
    (views:set-mark! second 5)
    (post! laptop (cons (cons "at" (vector (place-mark second 4))) (item (file "image/png" "two.png" 8))))
    (let ([q (field (car (calls-of laptop "tunaSendMedia")) "q")])
      (upload! laptop q 0 png)
      (report! laptop q #t))
    (check (eq? second (layout:selected-view)))
    (check-equal? '(#f 1) (list (views:mark second) (length (views:cursors second))))
    (check-equal? "one![](two.png)| two three" (test-user:text))
    (views:set-point! second 1)
    (post! laptop (cons (cons "at" (vector (format "v~a.~a.~a" (views:id second) (views:shown-count second) (buffers:version b))))
                        (item (file "image/png" "there.png" 8))))
    (let ([q (field (car (calls-of laptop "tunaSendMedia")) "q")])
      (upload! laptop q 0 png)
      (report! laptop q #t))
    (check-equal? "![](there.png)|one![](two.png) two three" (test-user:text)))
  (options:unset! markdown:ask-media-name?))
