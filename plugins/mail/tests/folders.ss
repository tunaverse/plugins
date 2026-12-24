#!tuna
(import (tuna) (plugins) (test) (eval-test caught-reports) (test-user) (test-runner) (buffers) (views) (layout) (layout-tabs) (sidebar) (options) (tables) (hooks) (timers)
        (mail) (mail store) (mail sync) (mail list) (mail folders) (mail-test maildir) (mail-test screens) (mail-test panel))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define shown mail-test/panel:shown)
(define shown-name mail-test/screens:shown-name)

(define notes (buffers:make "notes" "some notes\n"))
(define main (layout:selected-view))

(define entries 0)

(define (count-entry) (set! entries (+ entries 1)))

(define (inbox!)
  (test-user:press! "M-x")
  (test-user:type! "mail")
  (mail-test/screens:press-until-shown! "RET" "*mail: inbox*"))

(define (go-to-notes!)
  (layout:select! main)
  (layout:switch-to-buffer notes)
  (test-user:settle))

(sidebar:add! "Notes" 'file (let ([b (buffers:make " *Other*" "other\n")]) (lambda () b)))
(sidebar:add! "Mail" 'mail mail/folders:buffer)
(hooks:add! mail:entered mail:show-folders)
(hooks:add! mail:entered count-entry)
(tables:set! mail/list:saved-searches "p" (mail/list:saved-search "purelymail inbox" "folder:purelymail/INBOX" #f))
(tables:set! mail/list:saved-searches "x" (mail/list:saved-search "refused" "date:foo..bar" #f))
(tables:set! mail/list:saved-searches "z" (mail/list:saved-search "faulty" (lambda () (car '())) #f))
(tables:set! mail/list:saved-searches "y" (mail/list:saved-search "either" "from:dan or from:gail" #f))
(timers:sleep 0)

(define (all-counts inbox) `(("inbox" ,inbox) ("unread" "4") ("starred") ("sent") ("drafts" "1") ("all mail" "4") ("trash" "1") ("spam" "1")
                             ("purelymail inbox" "3") ("refused") ("faulty") ("either" "2")))

(test "turning to mail opens the panel of every list in the order of the table, the user's own last, and leaves the list selected"
  (go-to-notes!)
  (check-equal? #f (mail-test/panel:open?))
  (inbox!)
  (check (mail-test/panel:open?))
  (mail-test/screens:wait-until (lambda () (equal? (map car (all-counts "")) (map car (shown)))))
  (check-equal? 1 entries))

(test "each list with unread messages shows how many, the trash and spam too, the drafts' how many drafts, and one that notmuch refuses or whose query cannot be made shows none"
  (mail-test/panel:wait-for (all-counts "4")))

(test "a count follows a change to the mail"
  (mail/store:tag! '("m5@example.net") '("-unread"))
  (mail-test/screens:wait-until (lambda () (member '("inbox" "3") (shown))))
  (mail/store:tag! '("m5@example.net") '("+unread"))
  (mail-test/screens:wait-until (lambda () (member '("inbox" "4") (shown)))))

(test "a change while the sidebar is collapsed is counted when it opens"
  (mail-test/panel:collapse!)
  (mail/store:tag! '("m5@example.net") '("-unread"))
  (test-user:settle)
  (sidebar:toggle)
  (mail-test/screens:wait-until (lambda () (member '("inbox" "3") (shown))))
  (mail/store:tag! '("m5@example.net") '("+unread"))
  (mail-test/screens:wait-until (lambda () (member '("inbox" "4") (shown)))))

(test "the list on screen is marked, and stays so while a thread of it is read, and the panel's point is on it"
  (check-equal? '(("inbox") ("inbox")) (list (mail-test/panel:marked) (mail-test/panel:at-point)))
  (mail-test/screens:press-until-shown! "j p" "*mail: purelymail inbox*")
  (check-equal? '(("purelymail inbox") ("purelymail inbox")) (list (mail-test/panel:marked) (mail-test/panel:at-point)))
  (mail-test/screens:open-thread! "Broken")
  (check-equal? '("purelymail inbox") (mail-test/panel:marked))
  (mail-test/screens:press-until-shown! "q" "*mail: purelymail inbox*")
  (test-user:press! "s")
  (test-user:type! "from:eve")
  (mail-test/screens:press-until-shown! "RET" "*mail: from:eve*")
  (check-equal? '() (mail-test/panel:marked))
  (mail-test/screens:press-until-shown! "q" "*mail: purelymail inbox*")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "a panel's point moved while a list is selected, as scrolling moves it, stays until another list is marked"
  (views:set-point! (mail-test/panel:view) (mail-test/screens:position-of (mail/folders:buffer) "either"))
  (test-user:settle)
  (test-user:press! "n")
  (check-equal? '(("inbox") ("either")) (list (mail-test/panel:marked) (mail-test/panel:at-point)))
  (mail-test/screens:press-until-shown! "j u" "*mail: unread*")
  (check-equal? '(("unread") ("unread")) (list (mail-test/panel:marked) (mail-test/panel:at-point)))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "a sidebar collapsed in mail stays so through a question, another list, a thread and the panel, and opens when mail is turned to from another buffer"
  (mail-test/panel:collapse!)
  (test-user:press! "M-x")
  (test-user:press! "C-g")
  (mail-test/screens:press-until-shown! "j u" "*mail: unread*")
  (mail-test/screens:open-thread! "Report")
  (mail-test/screens:press-until-shown! "q" "*mail: unread*")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? '(#f 1) (list (mail-test/panel:open?) entries))
  (sidebar:focus)
  (test-user:settle)
  (layout:select! main)
  (mail-test/panel:collapse!)
  (test-user:settle)
  (check-equal? '(#f 1) (list (mail-test/panel:open?) entries))
  (go-to-notes!)
  (check-equal? #f (mail-test/panel:open?))
  (inbox!)
  (check-equal? (list #t 2 main) (list (mail-test/panel:open?) entries (layout:selected-view))))

(define (panel-title) (exists (lambda (tab) (and (layout:shown? tab) (layout:part-title tab))) (layout-tabs:tabs (mail-test/panel:sidebar))))

(define (click-tab! title)
  (test-user:click-element!
    (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (test-user:elements (test-user:screen) "layout-tabs-label")))
  (test-user:settle))

(test "another panel of the sidebar opened in mail stays when the list is selected again, and collapses the sidebar when it is closed"
  (click-tab! "Notes")
  (check-equal? "Notes" (panel-title))
  (layout:select! main)
  (test-user:settle)
  (check-equal? '("Notes" 2) (list (panel-title) entries))
  (click-tab! "Notes")
  (check-equal? (list #f 2 main) (list (panel-title) entries (layout:selected-view)))
  (click-tab! "Mail")
  (check-equal? '("Mail" 2) (list (panel-title) entries))
  (layout:select! main)
  (test-user:settle))

(define (row name)
  (find (lambda (row) (equal? (list name) (map test-user:element-text (test-user:elements row "mail-folder")))) (mail-test/panel:rows)))

(test "RET and a click open a list in the view that showed mail last, whatever it shows now, and not in the panel"
  (let ([other (layout:display-buffer (buffers:make "other" "other\n") layout:display-in-other-view)])
    (layout:select! other)
    (test-user:settle)
    (mail-test/panel:go-to-row! "starred")
    (mail-test/screens:press-until-shown! "RET" "*mail: starred*")
    (check-equal? (list main "other") (list (layout:selected-view) (buffers:name (views:buffer other))))
    (go-to-notes!)
    (layout:select! other)
    (test-user:settle)
    (test-user:click-element! (car (test-user:elements (row "spam") "mail-folder")))
    (mail-test/screens:wait-until (lambda () (equal? "*mail: spam*" (shown-name))))
    (check-equal? (list main "other" '("spam")) (list (layout:selected-view) (buffers:name (views:buffer other)) (mail-test/panel:marked)))
    (check-equal? '("Jay B You won") (mail-test/screens:lines))
    (check (eq? (mail/folders:buffer) (views:buffer (mail-test/panel:view))))
    (layout:delete-part! (layout:view-node other))
    (test-user:settle)))

(test "a list notmuch refuses says why, and leaves the panel selected and the mail there was on screen"
  (mail-test/panel:go-to-row! "refused")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "RET") "date"))
  (check-equal? (list (mail-test/panel:view) "*mail: spam*") (list (layout:selected-view) (buffers:name (views:buffer main)))))

(test "G in the panel fetches mail, which its counts follow"
  (mail-test/maildir:add-message! "purelymail/INBOX" (mail-test/screens:letter "fetched1" "Cy" "Fetched" 1796500000))
  (mail-test/panel:go-to-row! "inbox")
  (mail-test/screens:wait-until (lambda () (member '("inbox" "3") (shown))))
  (test-user:press! "G")
  (mail-test/screens:wait-until (lambda () (member '("inbox" "4") (shown)))))

(test "a list added once the panel is on screen has its row when the configuration has loaded"
  (tables:set! mail/list:saved-searches "e" (mail/list:saved-search "from Eve" "from:eve" #f))
  (check-equal? #f (member '("from Eve") (shown)))
  (plugins:configuration-loaded)
  (mail-test/screens:wait-until (lambda () (member '("from Eve") (shown)))))
