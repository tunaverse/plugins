#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (options) (tables) (views) (layout) (sidebar) (timers)
        (mail) (mail store) (mail sync) (mail list) (mail folders) (mail-test maildir) (mail-test screens) (mail-test panel) (mail-test marked)
        (views-test settled))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)
(tables:set! mail/list:saved-searches "l"
  (mail/list:saved-search "the newsletters of every account, and what comes from their senders" "folder:purelymail/INBOX" #f))
(sidebar:add! "Mail" 'mail mail/folders:buffer)
(timers:sleep 0)

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(define main (layout:selected-view))

(mail:mail)
(mail:show-folders)
(layout:select! (mail-test/panel:view))
(mail-test/screens:wait-until (lambda () (member '("inbox" "4") (mail-test/panel:shown))))
(settle!)

(define (rows part)
  (vector->list
    (evaluate
      (string-append "[...document.querySelectorAll('.ui-tree-row')].map((row) => { const box = row.getBoundingClientRect();"
        " const name = row.querySelector('.mail-folder').getBoundingClientRect(); const unread = row.querySelector('.mail-folder-unread')?.getBoundingClientRect();"
        " return " part "; })"))))

(define (same? items) (for-all (lambda (item) (equal? item (car items))) items))

(define (places) (rows "[name.left, name.top, unread?.left ?? 0, unread?.right ?? 0]"))

(test "the names start in one column and the counts end in one, and a name too long ends before its count"
  (check (same? (rows "[name.left, box.height]")))
  (check (same? (filter values (rows "unread ? unread.right : false"))))
  (check (for-all values (rows "!unread || name.right <= unread.left")))
  (check (evaluate "(() => { const line = [...document.querySelectorAll('.mail-folder .line')].at(-1); return line.scrollWidth > line.clientWidth; })()")))

(test "a jump and M-s l leave names and counts where they stand, and a jump labels every match in them"
  (let ([before (places)] [labels (lambda () (evaluate "document.querySelectorAll('.mail-folder [data-flash-label]').length"))])
    (check-equal? (cons before 2)
      (mail-test/marked:during-jump! page "r a" "ra" 3 (lambda () (cons (places) (labels)))))
    (check-equal? before (mail-test/marked:during-line-picker! page "s e n" places))))

(define (style-of name property)
  (evaluate
    (format "getComputedStyle([...document.querySelectorAll('.mail-folder')].find((e) => e.textContent.trim() === ~s).querySelector('.line')).~a"
      name property)))

(test "the name of the list on screen is told by its colour and its weight, in light and in dark"
  (for-each
    (lambda (scheme)
      (test-browser:call
        (lambda ()
          (cdp-call (page-session page) "Emulation.setEmulatedMedia"
            (list (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" scheme))))))))
      (settle!)
      (check-equal? '("600" "400") (map (lambda (name) (style-of name "fontWeight")) '("inbox" "sent")))
      (check-equal? #f (equal? (style-of "inbox" "color") (style-of "sent" "color"))))
    '("light" "dark")))

(define (first-top) (evaluate "document.querySelector('.ui-tree-row').getBoundingClientRect().top"))

(test "the wheel scrolls the panel while a list of mail is selected"
  (do ([i 0 (+ i 1)]) ((= i 40))
    (tables:set! mail/list:saved-searches (string (integer->char (+ i 200)))
      (mail/list:saved-search (format "list ~a" i) "folder:purelymail/INBOX" #f)))
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (assoc "list 5" (mail-test/panel:shown))))
  (layout:select! main)
  (settle!)
  (let ([before (first-top)])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          '(("type" . "mouseWheel") ("x" . 150) ("y" . 300) ("deltaX" . 0) ("deltaY" . 200)))))
    (mail-test/screens:wait-until (lambda () (not (equal? '("inbox") (mail-test/panel:at-point)))))
    (settle!)
    (check (< (first-top) (- before 100)))
    (check-equal? '("inbox") (mail-test/panel:marked))))
