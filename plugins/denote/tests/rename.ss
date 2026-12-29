#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (hooks) (buffers) (document) (commands) (undo) (files) (files-test) (jobs)
        (denote notes))

(define folder (files-test:expand "~/n"))

(options:set! denote/notes:folders '("~/n"))

(define (home name) (string-append folder "/" name))

(define (fresh!)
  (for-each buffers:kill-unasked (filter files:path (buffers:all)))
  (when (file-exists? folder)
    (let remove! ([path folder])
      (if (and (file-directory? path) (not (file-symbolic-link? path)))
          (begin (for-each (lambda (n) (remove! (string-append path "/" n))) (directory-list path))
                 (delete-directory path))
          (delete-file path))))
  (files-test:folder! folder)
  (denote/notes:refresh!))

(define (buffers:kill-unasked b)
  (buffers:set-modified! b #f)
  (buffers:kill! b))

(define (write! name text) (files-test:write-text! (home name) text))

(define (read name) (files-test:read-text (home name)))

(define (there? name) (file-exists? (home name)))

(define (text b) (document:text (buffers:document b)))

(define (with fields) (lambda (note) fields))

(define (plan names change)
  (denote/notes:rename-plan (map home names) change))

(define (skips plan) (map denote/notes:entry-skipped (denote/notes:plan-entries plan)))

(define (apply-all! plan)
  (let-values ([(results links) (denote/notes:apply-plan! plan #t)])
    (values (map cdr results) links)))

(define (apply! plan)
  (let-values ([(results links) (apply-all! plan)])
    results))

(define (root?) (let ([p (home "probe")])
                  (write! "probe" "x")
                  (files-test:set-mode! p #o400)
                  (let ([writable (guard (c [#t #f]) (close-port (open-file-output-port p (file-options no-create no-truncate))) #t)])
                    (files-test:set-mode! p #o600)
                    (delete-file p)
                    writable)))

;; Root writes what its mode forbids.
(define-syntax unless-root
  (syntax-rules ()
    [(_ name body1 body2 ...)
     (if (root?)
         (test-runner:skip-test name "running as root")
         (let () body1 body2 ...))]))

(define org "#+title:      Old Title\n#+date:       [2024-03-05 Tue 14:30]\n#+filetags:   :a:\n#+identifier: 20240305T143009\n\nBody\n")

(define old "20240305T143009--old-title__a.org")

(define new "20240305T143009--new-title__a.org")

(define retitle (with '((title . "New Title"))))

(define (retitled) (string-append "#+title:      New Title\n" (substring org (string-length "#+title:      Old Title\n") (string-length org))))

(test "a file not open is renamed, its front matter rewritten and saved, and no buffer is left"
  (fresh!)
  (write! old org)
  (let ([p (plan (list old) retitle)])
    (check-equal? (list (list (home old) (home new) '(("#+title:      Old Title" . "#+title:      New Title")) #f #f #f #f))
                  (map (lambda (e) (list (denote/notes:entry-old-path e) (denote/notes:entry-new-path e)
                                         (denote/notes:entry-lines e) (denote/notes:entry-adds-block? e)
                                         (denote/notes:entry-unsaved? e) (denote/notes:entry-modified? e)
                                         (denote/notes:entry-skipped e)))
                       (denote/notes:plan-entries p)))
    (check-equal? org (read old))
    (check-equal? '(#t) (apply! p))
    (check-equal? #f (there? old))
    (check-equal? (retitled) (read new))
    (check-equal? #f (find files:path (buffers:all)))))

(test "CR LF line ends, trailing blanks, a byte order mark and bytes that are not UTF-8 survive a rewrite"
  (fresh!)
  (let ([bytes (lambda (title) (u8-list->bytevector
                                 (append '(#xEF #xBB #xBF)
                                         (bytevector->u8-list (string->utf8 (string-append "#+title:      " title "\r\n\r\ntrailing   \r\n")))
                                         '(#xE9 #xFF 13 10 13 10))))])
    (files-test:write-bytes! (home old) (bytes "Old Title"))
    (options:set! files:trim-trailing-whitespace? #t files:require-final-newline #t)
    (check-equal? '(#t) (apply! (plan (list old) retitle)))
    (options:unset! files:trim-trailing-whitespace? files:require-final-newline)
    (check-equal? (bytes "New Title") (files-test:read-bytes (home new)))))

(test "an open, unmodified file is renamed, edited and saved, and its buffer follows"
  (fresh!)
  (write! old org)
  (let ([b (files:visit (home old))])
    (check-equal? '(#t) (apply! (plan (list old) retitle)))
    (check-equal? (home new) (files:path b))
    (check-equal? #f (buffers:modified? b))
    (check-equal? (retitled) (read new))
    (check-equal? (retitled) (text b))
    (buffers:kill! b)))

(test "an open, modified file is renamed, its front matter changed in the buffer only and not saved, and one undo takes the change back"
  (fresh!)
  (write! old org)
  (let ([b (files:visit (home old))])
    (buffers:replace! b (- (document:length (buffers:document b)) 1) (- (document:length (buffers:document b)) 1) "typed\n")
    (let ([p (plan (list old) (with '((title . "New Title") (keywords "z"))))])
      (check-equal? '(#t) (map denote/notes:entry-modified? (denote/notes:plan-entries p)))
      (check-equal? '(#t) (apply! p)))
    (check (buffers:modified? b))
    (check-equal? org (read "20240305T143009--new-title__z.org"))
    (let ([after (text b)])
      (check (and (string=? (substring after 0 24) "#+title:      New Title\n") #t))
      (buffers:with-buffer b (commands:run undo:undo))
      (check-equal? (string-append org "typed\n") (text b)))
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "a note never saved is written under its new name, and its old name never exists"
  (fresh!)
  (let ([b (denote/notes:create (list (cons 'title "Old Title") (cons 'date (make-date 0 9 30 14 5 3 2024)) (cons 'file-type 'org)))]
        [first (home "20240305T143009--old-title.org")])
    (let ([p (plan (list "20240305T143009--old-title.org") retitle)])
      (check-equal? '(#f) (skips p))
      (check-equal? '(#t) (map denote/notes:entry-unsaved? (denote/notes:plan-entries p)))
      (check-equal? '(#t) (apply! p)))
    (check-equal? #f (file-exists? first))
    (check-equal? #f (there? "20240305T143009--old-title.org"))
    (check-equal? (home "20240305T143009--new-title.org") (files:path b))
    (check (file-exists? (files:path b)))
    (check-equal? "#+title:      New Title\n" (substring (read "20240305T143009--new-title.org") 0 24))
    (buffers:kill! b)))

(test "a read-only file whose front matter would change is skipped, and one whose name alone changes is renamed"
  (unless-root "a read-only file"
    (fresh!)
    (write! old org)
    (files-test:set-mode! (home old) #o400)
    (let ([p (plan (list old) retitle)])
      (check-equal? '("read-only") (skips p))
      (check-equal? '("read-only") (apply! p)))
    (check-equal? org (read old))
    (write! "20240306T000000--stale.org" "#+title:      Fresh\n")
    (files-test:set-mode! (home "20240306T000000--stale.org") #o400)
    (check-equal? '(#t) (apply! (denote/notes:from-front-matter (list (home "20240306T000000--stale.org")))))
    (check (there? "20240306T000000--fresh.org"))
    (let ([b (files:visit (home old))])
      (check-equal? '("read-only") (skips (plan (list old) retitle)))
      (buffers:kill! b))))

(test "a folder that cannot be written gives the system's reason, and the file is as it was"
  (unless-root "a folder that cannot be written"
    (fresh!)
    (write! old org)
    (let ([p (plan (list old) retitle)])
      (files-test:set-mode! folder #o500)
      (let ([result (car (apply! p))])
        (files-test:set-mode! folder #o700)
        (check (and (string? result) (> (string-length result) 0)))
        (check-equal? org (read old))))))

(test "a new name that exists, that a buffer visits or that another file of the plan takes is refused"
  (fresh!)
  (write! old org)
  (write! new "other")
  (check-equal? (list (string-append new " already exists")) (skips (plan (list old) retitle)))
  (delete-file (home new))
  (let ([b (files:visit (home new))])
    (check-equal? (list (string-append new " already exists")) (skips (plan (list old) retitle)))
    (buffers:kill! b))
  (let ([p (plan (list old) retitle)])
    (write! new "made meanwhile")
    (check-equal? (list (string-append new " already exists")) (apply! p))
    (check-equal? org (read old))
    (check-equal? "made meanwhile" (read new)))
  (fresh!)
  (write! "--same__a.pdf" "1")
  (write! "--same__b.pdf" "2")
  (let ([p (plan '("--same__a.pdf" "--same__b.pdf") (lambda (note) '((keywords "c"))))])
    (check-equal? 2 (length (denote/notes:plan-entries p)))))

(test "a file changed on disk since the plan was made is left as it is, and the others go on"
  (fresh!)
  (write! old org)
  (write! "20240307T000000--second.org" "#+title:      Second\n")
  (let ([p (plan (list old "20240307T000000--second.org") (lambda (note) (list (cons 'title (string-append "New " (denote/notes:note-title note))))))])
    (write! old (string-append org "added by another program\n"))
    (check-equal? '("changed on disk" #t) (apply! p))
    (check-equal? (string-append org "added by another program\n") (read old))
    (check-equal? "#+title:      New Second\n" (read "20240307T000000--new-second.org"))))

(test "an open, unmodified buffer whose file another program changed is read again before the plan"
  (fresh!)
  (write! old org)
  (let ([b (files:visit (home old))])
    (write! old (string-append org "added by another program\n"))
    (check-equal? '(#t) (apply! (plan (list old) retitle)))
    (check-equal? (string-append (retitled) "added by another program\n") (read new))
    (buffers:kill! b)))

(test "a quit while a plan is applied stops between files, never inside one"
  (fresh!)
  (write! old org)
  (write! "20240307T000000--second.org" "#+title:      Second\n")
  (let ([p (plan (list old "20240307T000000--second.org") retitle)]
        [applying #f])
    (define (quit-during next . arguments)
      (cancel-task applying 'quit)
      (apply next arguments))
    (advice-add! files:rename-file quit-during)
    (set! applying (spawn-task (lambda (restore) (denote/notes:apply-plan! p #t))))
    (let-values ([(how detail) (join-task applying)])
      (check-equal? 'cancelled how))
    (advice-remove! files:rename-file quit-during)
    (test-runner:wait-until (lambda () (and (there? new) (equal? (retitled) (read new)))))
    (check (there? "20240307T000000--second.org"))))

(test "a save that fails after a rename says so"
  (unless-root "a failed save"
    (fresh!)
    (write! old org)
    (let ([p (plan (list old) retitle)])
      (files-test:set-mode! (home old) #o400)
      (let ([result (car (apply! p))])
        (check (string? result))
        (check-equal? "Renamed; front matter not saved: " (substring result 0 33)))
      (check-equal? org (read new))
      (files-test:set-mode! (home new) #o600))))

(test "links are updated in a renamed file at its new path, though its front matter could not be saved"
  (unless-root "a failed save before link updates"
    (fresh!)
    (write! old org)
    (write! "20240402T000000--source.org" "#+title:      Source\n\n[[denote:20240305T143009][Old Title]]\n")
    (let ([p (plan (list old "20240402T000000--source.org") (lambda (note) (list (cons 'title (string-append "New " (denote/notes:note-title note))))))])
      (files-test:set-mode! (home "20240402T000000--source.org") #o400)
      (let-values ([(results links) (denote/notes:apply-plan! p #t)])
        (check-equal? (list (home old) (home "20240402T000000--source.org") (home "20240402T000000--new-source.org"))
                      (map car results))
        (check-equal? "read-only" (cdr (caddr results)))
        (check-equal? 0 links))
      (files-test:set-mode! (home "20240402T000000--new-source.org") #o600))))

(test "a file the user opened literally keeps its bytes, and is skipped"
  (fresh!)
  (write! old org)
  (let ([b (files:visit-literally (home old))])
    (check-equal? '("opened literally") (skips (plan (list old) retitle)))
    (buffers:kill! b)))

(test "an attachment or an encrypted note is only renamed, its bytes kept"
  (fresh!)
  (write! "report.pdf" "%PDF bytes")
  (write! "20240101T000000--secret.org.gpg" "#+title: x\nbinary")
  (let ([p (plan '("report.pdf" "20240101T000000--secret.org.gpg") (with '((keywords "k"))))])
    (check-equal? '(() ()) (map denote/notes:entry-lines (denote/notes:plan-entries p)))
    (check-equal? '(#t #t) (apply! p)))
  (check-equal? "#+title: x\nbinary" (read "20240101T000000--secret__k.org.gpg"))
  (let ([renamed (find (lambda (n) (string=? (path-extension n) "pdf")) (directory-list folder))])
    (check-equal? "--report__k.pdf" (substring renamed 15 (string-length renamed)))
    (check-equal? "%PDF bytes" (read renamed))))

(test "a path on another computer is refused"
  (check-equal? '("Not on this computer")
                (skips (denote/notes:rename-plan (list "/ssh:box:/tmp/x.org") retitle))))

(define (date-of name)
  (string-append (substring name 0 4) "-" (substring name 4 6) "-" (substring name 6 8)))

(test "a file without an identifier gets one from its modification time, and its base name as title"
  (fresh!)
  (write! "My Draft.txt" "no block here\n")
  (let* ([p (plan '("My Draft.txt") (with '()))]
         [entry (car (denote/notes:plan-entries p))]
         [name (path-last (denote/notes:entry-new-path entry))])
    (check (denote/notes:entry-adds-block? entry))
    (check-equal? "--my-draft.txt" (substring name 15 (string-length name)))
    (check-equal? '(#t) (apply! p))
    (check-equal? (string-append "title:      My Draft\ndate:       " (date-of name) "\ntags:       \nidentifier: "
                                 (substring name 0 15) "\n---------------------------\n\nno block here\n")
                  (read name))))

(test "a plan that changes nothing has no entries, and a file without front matter gets a block only when it is renamed"
  (fresh!)
  (write! old org)
  (write! "20240308T000000--plain__k.md" "plain\n")
  (check-equal? '() (denote/notes:plan-entries (plan (list old "20240308T000000--plain__k.md") (lambda (note) '()))))
  (check-equal? '() (denote/notes:plan-entries (plan (list old) (with '((title . "Old Title") (keywords "a")))))))

(test "the front matter keeps its spelling where the values are the same, and only asked fields are written"
  (fresh!)
  (write! "20240308T000000--old__a.md" "---\ntitle: 'Old'\ntags: [A]\ncustom: 1\n---\nx\n")
  (check-equal? '(#t) (apply! (plan '("20240308T000000--old__a.md") (lambda (note) (list (cons 'title "New") (cons 'keywords (denote/notes:note-keywords note)))))))
  (check-equal? "---\ntitle: \"New\"\ntags: [A]\ncustom: 1\n---\nx\n" (read "20240308T000000--new__a.md")))

(test "rename from front matter makes the name follow it, keeps the identifier and writes it back, and skips files with no block"
  (fresh!)
  (write! "20240305T143009--old__a.org" "#+title:      Now This\n#+filetags:   :y:x:\n#+signature:  2\n#+identifier: 19990101T000000\n")
  (write! "20240306T000000--bare.org" "no block\n")
  (let ([p (denote/notes:from-front-matter (list (home "20240305T143009--old__a.org") (home "20240306T000000--bare.org")))])
    (check-equal? '(#f "no front matter") (skips p))
    (check-equal? '(("#+identifier: 19990101T000000" . "#+identifier: 20240305T143009"))
                  (denote/notes:entry-lines (car (denote/notes:plan-entries p))))
    (check-equal? '(#t "no front matter") (apply! p)))
  (check-equal? "#+title:      Now This\n#+filetags:   :y:x:\n#+signature:  2\n#+identifier: 20240305T143009\n"
                (read "20240305T143009==2--now-this__x_y.org")))

(define (linking!)
  (fresh!)
  (write! old org)
  (write! "20240401T000000--source.md" "---\ntitle: S\n---\n[Old Title](denote:20240305T143009::*H) [mine](denote:20240305T143009) [[denote:20240305T143009]]\n")
  (write! "20240402T000000--source.org" "[[denote:20240305T143009][Old Title]] [[denote:20240101T000000][Old Title]]\n"))

(define (source-md link)
  (string-append "---\ntitle: S\n---\n[" link "](denote:20240305T143009::*H) [mine](denote:20240305T143009) [[denote:20240305T143009]]\n"))

(define (source-org link)
  (string-append "[[denote:20240305T143009][" link "]] [[denote:20240101T000000][Old Title]]\n"))

(test "link text that is the old title is updated, in every form, and no other text, identifier or search"
  (linking!)
  (let ([p (plan (list old) (with '((title . "New [x] Title"))))])
    (check-equal? (list (list (home "20240401T000000--source.md") 4 "Old Title" "New [x] Title")
                        (list (home "20240402T000000--source.org") 1 "Old Title" "New [x] Title"))
                  (list-sort (lambda (a b) (string<? (car a) (car b)))
                    (map (lambda (u) (list (denote/notes:update-path u) (denote/notes:update-line u)
                                           (denote/notes:update-old u) (denote/notes:update-new u)))
                         (denote/notes:plan-link-updates p))))
    (let-values ([(results links) (apply-all! p)])
      (check-equal? '(#t) results)
      (check-equal? 2 links)))
  (check-equal? (source-md "New [x] Title") (read "20240401T000000--source.md"))
  (check-equal? (source-org "New [x] Title") (read "20240402T000000--source.org")))

(test "links are left alone when the caller says so, or update-link-text is never"
  (linking!)
  (let-values ([(results links) (denote/notes:apply-plan! (plan (list old) retitle) #f)])
    (check-equal? 0 links))
  (check-equal? (source-org "Old Title") (read "20240402T000000--source.org"))
  (linking!)
  (options:set! denote/notes:update-link-text 'never)
  (check-equal? '() (denote/notes:plan-link-updates (plan (list old) retitle)))
  (options:unset! denote/notes:update-link-text))

(test "a link source open with unsaved edits is edited and not saved, an unmodified one saved, a changed one left alone"
  (linking!)
  (let ([b (files:visit (home "20240402T000000--source.org"))])
    (buffers:replace! b 1 1 "typed ")
    (let ([p (plan (list old) retitle)])
      (write! "20240401T000000--source.md" "changed [Old Title](denote:20240305T143009)\n")
      (let-values ([(results links) (denote/notes:apply-plan! p #t)])
        (check-equal? (list (cons (home old) #t) (cons (home "20240401T000000--source.md") "changed on disk")) results)
        (check-equal? 1 links)))
    (check (buffers:modified? b))
    (check-equal? (string-append "typed " (source-org "New Title")) (text b))
    (check-equal? (source-org "Old Title") (read "20240402T000000--source.org"))
    (check-equal? "changed [Old Title](denote:20240305T143009)\n" (read "20240401T000000--source.md"))
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "a read-only link source is left alone and named"
  (unless-root "a read-only link source"
    (linking!)
    (files-test:set-mode! (home "20240402T000000--source.org") #o400)
    (let-values ([(results links) (denote/notes:apply-plan! (plan (list old) retitle) #t)])
      (check-equal? (list (cons (home "20240402T000000--source.org") "read-only")) (cdr results))
      (check-equal? 1 links))
    (check-equal? (source-org "Old Title") (read "20240402T000000--source.org"))))

(test "a renamed note that links to itself has that link text updated too"
  (fresh!)
  (write! old (string-append org "[[denote:20240305T143009][Old Title]]\n"))
  (let-values ([(results links) (apply-all! (plan (list old) retitle))])
    (check-equal? '(#t) results)
    (check-equal? 1 links))
  (check-equal? (string-append (retitled) "[[denote:20240305T143009][New Title]]\n") (read new)))

(define renamed-hooked '())

(hooks:add! denote/notes:renamed (lambda (entry) (set! renamed-hooked (cons (denote/notes:entry-new-path entry) renamed-hooked))))

(test "renaming many files keeps them out of the recent files, and renamed is called with each"
  (fresh!)
  (write! old org)
  (write! "20240307T000000--second.org" "#+title:      Second\n")
  (set! renamed-hooked '())
  (apply! (plan (list old "20240307T000000--second.org") (with '((keywords "q")))))
  (check-equal? 2 (length renamed-hooked))
  (check-equal? '() (filter (lambda (p) (member (path-last p) '("20240305T143009--old-title__q.org" "20240307T000000--second__q.org")))
                            (files:recent-files)))
  (check-equal? '("20240305T143009--old-title__q.org" "20240307T000000--second__q.org")
                (list-sort string<? (map (lambda (n) (path-last (denote/notes:note-path n))) (denote/notes:notes)))))

(define (keywords-added . added)
  (lambda (note) (list (cons 'keywords (append (denote/notes:note-keywords note) added)))))

(test "a change of keywords starts from the name's and the front matter's together"
  (fresh!)
  (write! "20240305T143009--a__alpha_beta.org" "#+title: a\n#+filetags: :alpha:gamma:\n")
  (check-equal? '(#t) (apply! (plan '("20240305T143009--a__alpha_beta.org") (keywords-added "delta"))))
  (check-equal? "#+title: a\n#+filetags: :alpha:beta:delta:gamma:\n" (read "20240305T143009--a__alpha_beta_delta_gamma.org")))

(test "rename from front matter lets the front matter's keywords alone decide"
  (fresh!)
  (write! "20240305T143009--a__alpha_beta.org" "#+title: a\n#+filetags: :alpha:\n")
  (check-equal? '(#t) (apply! (denote/notes:from-front-matter (list (home "20240305T143009--a__alpha_beta.org")))))
  (check (there? "20240305T143009--a__alpha.org")))

(test "a title whose bytes are not UTF-8 leaves the name's title, and the bytes"
  (fresh!)
  (let ([bytes (lambda (keywords)
                 (u8-list->bytevector
                   (append (bytevector->u8-list (string->utf8 "#+title:      Caf"))
                           '(#xE9 32 99 114 #xE8 109 101 10)
                           (bytevector->u8-list (string->utf8 (string-append "#+filetags:   " keywords "\n"))))))])
    (files-test:write-bytes! (home "20240305T143009--cafe-creme__a.org") (bytes ":a:"))
    (check-equal? '(#t) (apply! (plan '("20240305T143009--cafe-creme__a.org") (keywords-added "b"))))
    (check-equal? (bytes ":a:b:") (files-test:read-bytes (home "20240305T143009--cafe-creme__a_b.org")))
    (check-equal? '() (denote/notes:plan-entries (denote/notes:from-front-matter (list (home "20240305T143009--cafe-creme__a_b.org")))))))

(test "a UTF-16 file, one holding NULs, and one whose block cannot be read are skipped, and never get a second block"
  (fresh!)
  (let ([files (list (cons "20240101T000000--utf16.org"
                           (string->bytevector "#+title: Ab\n" (make-transcoder (utf-16-codec))))
                     (cons "20240102T000000--nul.org" #vu8(35 43 116 105 116 108 101 58 32 97 0 10))
                     (cons "20240103T000000--prose.md" (string->utf8 "---\nProse.\n---\n"))
                     (cons "20240104T000000--wide.org" #vu8(255 254 1 78 2 79)))])
    (for-each (lambda (file) (files-test:write-bytes! (home (car file)) (cdr file))) files)
    (denote/notes:refresh!)
    (let ([names (map car files)])
      (check-equal? (make-list 4 "front matter not understood") (skips (plan names retitle)))
      (check-equal? (make-list 4 "front matter not understood")
                    (skips (denote/notes:from-front-matter (map home names)))))
    (for-each (lambda (file) (check-equal? (cdr file) (files-test:read-bytes (home (car file))))) files)))

(test "an Org note with a property drawer keeps one block, after the drawer"
  (fresh!)
  (write! "20240305T143009--drawer.org" ":PROPERTIES:\n:ID:       1f\n:END:\n#+title: My real title\n#+filetags: :x:\n")
  (check-equal? '(#t) (apply! (plan '("20240305T143009--drawer.org") retitle)))
  (check-equal? ":PROPERTIES:\n:ID:       1f\n:END:\n#+title: New Title\n#+filetags: :x:\n"
                (read "20240305T143009--new-title__x.org"))
  (write! "20240306T000000--bare.org" ":PROPERTIES:\n:ID:       2f\n:END:\nbody\n")
  (check-equal? '(#t) (apply! (plan '("20240306T000000--bare.org") retitle)))
  (let ([text (read "20240306T000000--new-title.org")])
    (check-equal? ":PROPERTIES:\n:ID:       2f\n:END:\n#+title:      New Title\n" (substring text 0 57))
    (check-equal? "\nbody\n" (substring text (- (string-length text) 6) (string-length text)))))

(test "a file another program moved or deleted, though open, is skipped and not written again"
  (fresh!)
  (write! old org)
  (write! "20240307T000000--second.org" "#+title:      Second\n")
  (let ([b (files:visit (home old))]
        [c (files:visit (home "20240307T000000--second.org"))])
    (files-test:folder! (home "moved"))
    (rename-file (home old) (home (string-append "moved/" old)))
    (delete-file (home "20240307T000000--second.org"))
    (denote/notes:refresh!)
    (check-equal? '("no such file" "no such file") (skips (plan (list old "20240307T000000--second.org") retitle)))
    (check-equal? #f (there? old))
    (check-equal? #f (there? new))
    (buffers:kill! b)
    (buffers:kill! c)))

(test "planning inspects every file in one job, and applying scans once, after the whole batch"
  (fresh!)
  (let ([names (map (lambda (i) (format "20240305T1430~2,'0d--n~a.org" i i)) (iota 4))])
    (for-each (lambda (name) (write! name (format "#+title:      ~a\n" name))) names)
    (write! "20240101T000000--index.org"
            (apply string-append (map (lambda (name) (format "[[denote:~a][~a]]\n" (substring name 0 15) name)) names)))
    (denote/notes:refresh!)
    (let ([jobs 0] [scans 0] [reported '()])
      (define (count start . arguments) (set! jobs (+ jobs 1)) (apply start arguments))
      (define (scanned) (set! scans (+ scans 1)))
      (advice-add! jobs:call count)
      (let ([p (plan names (lambda (note) (list (cons 'title (string-append "New " (denote/notes:note-title note))))))])
        (check-equal? 1 jobs)
        (check-equal? 4 (length (denote/notes:plan-link-updates p)))
        (hooks:add! denote/notes:changed scanned)
        (let-values ([(results links)
                      (denote/notes:apply-plan! p #t (lambda (what done total) (set! reported (cons (list what done total) reported))))])
          (check-equal? 4 links))
        (test-runner:wait-until (lambda () (> scans 0)))
        (check-equal? 1 scans))
      (advice-remove! jobs:call count)
      (check-equal? '((files 0 4) (files 1 4) (files 2 4) (files 3 4) (files 4 4) (links 0 1) (links 1 1)) (reverse reported)))))

(define (thread-milliseconds)
  (let ([t (current-time 'time-thread)])
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))

;; Attachments are renamed by their names alone, so the files cost little
;; and the time is the batch's own.
(test "what follows the files of a large batch takes time in proportion to it"
  (fresh!)
  (let ([names (map (lambda (i) (format "20240305T14~2,'0d~2,'0d--n~a.pdf" (quotient i 60) (mod i 60) i)) (iota 800))])
    (for-each (lambda (name) (write! name "%PDF")) names)
    (denote/notes:refresh!)
    (let ([p (plan names (with '((keywords "k"))))]
          [renamed-at #f])
      (let-values ([(results links)
                    (denote/notes:apply-plan! p #t
                      (lambda (what done total) (when (= done total) (set! renamed-at (thread-milliseconds)))))])
        (check-equal? (make-list 800 #t) (map cdr results)))
      (check (< (- (thread-milliseconds) renamed-at) 1500)))))
