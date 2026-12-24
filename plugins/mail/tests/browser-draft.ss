#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (tables) (buffers) (document) (views) (layout) (isearch) (undo) (clipboard)
        (mail) (mail store) (mail sync) (mail send) (mail list) (mail compose) (mail-test maildir) (mail-test screens) (mail-test writing) (mail-test marked) (views-test settled))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(define page (test-browser:open (page-options [width 1000] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(evaluate views-test/settled:install-js)
(mail:mail)
(settle!)

(define (press-until-draft! keys)
  (test-browser:press! page keys)
  (mail-test/screens:wait-until mail-test/writing:draft-shown?)
  (settle!))

(define (text) (mail-test/writing:text))

;; Where each word of the draft stands.
(define (places)
  (evaluate
    (string-append "(() => { const found = []; const view = document.querySelector('.layout-view.selected .view, .layout-view .view');"
      " const walk = document.createTreeWalker(view, NodeFilter.SHOW_TEXT); let line = '';"
      " const range = document.createRange();"
      " for (const l of view.querySelectorAll('.line')) { range.selectNodeContents(l); const b = range.getBoundingClientRect();"
      "   found.push([Math.round(b.left), Math.round(b.top), Math.round(b.right), Math.round(b.bottom)].join()); }"
      " return found.join(' '); })()")))

(test "a draft is drawn in the reading font, its headers' names muted, and wraps where the view ends"
  (press-until-draft! "m")
  (test-browser:type! page "dee@x.org")
  (test-browser:press! page "C-n C-n C-n C-n")
  (test-browser:type! page (apply string-append (map (lambda (i) "contract and plans ") (iota 12))))
  (settle!)
  (check-equal? #t
    (evaluate
      (string-append "(() => { const all = [...document.querySelectorAll('[data-face~=\"mail.draft\"]')]; const list = getComputedStyle(document.documentElement);"
        " return all.length > 0 && all.every((e) => getComputedStyle(e).fontFamily !== getComputedStyle(document.querySelector('.view')).fontFamily); })()")))
  (check-equal? '("From:" "To:" "Cc:" "Subject:")
    (vector->list (evaluate "[...document.querySelectorAll('[data-face~=\"shadow\"]')].map((e) => e.textContent)")))
  (check-equal? 1000 (evaluate "document.documentElement.scrollWidth")))

(test "a jump and M-s l leave the draft's lines where they stand, and a jump labels what it matches"
  (let ([before (places)] [labels (lambda () (evaluate "document.querySelectorAll('[data-flash-label]').length"))])
    (check-equal? (cons before 12) (mail-test/marked:during-jump! page "p l a n" "plan" 12 (lambda () (cons (places) (labels)))))
    (check-equal? before (mail-test/marked:during-line-picker! page "p l a n" places))))

(test "a search and the region leave its lines where they stand"
  (let ([before (places)])
    (test-browser:press! page "C-r")
    (test-browser:type! page "plans")
    (settle!)
    (check-equal? before (places))
    (test-browser:press! page "RET C-SPC C-n C-n")
    (settle!)
    (check (evaluate "[...(CSS.highlights.get('views-region') ?? [])].length > 0"))
    (check-equal? before (places))
    (test-browser:press! page "C-g")))

(define file "new File([new Uint8Array([137, 80, 78, 71, 13, 10, 26, 10])], 'photo.png', { type: 'image/png' })")

(test "a file dropped on the page is kept with the draft and gets its line, which one undo takes back"
  (let ([before (text)])
    (evaluate
      (string-append "(() => { const data = new DataTransfer(); data.items.add(" file "); const box = document.querySelector('.view').getBoundingClientRect();"
        " const x = box.left + 40, y = box.top + 100;"
        " document.elementFromPoint(x, y).dispatchEvent(new DragEvent('drop', { dataTransfer: data, clientX: x, clientY: y, bubbles: true, cancelable: true })); return true; })()"))
    (test-runner:wait-until (lambda () (mail-test/maildir:contains? (text) "Attach: photo.png\n")) text)
    (check-equal? #vu8(137 80 78 71 13 10 26 10) (mail-test/maildir:read-file (string-append (mail-test/writing:folder) "/photo.png")))
    (test-browser:press! page "C-/")
    (settle!)
    (check-equal? before (text))))

(test "in a page 390 px wide nothing is wider than the page, and a jump moves nothing"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        '(("width" . 390) ("height" . 700) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (test-browser:press! page "M-<")
  (settle!)
  (check-equal? 390 (evaluate "document.documentElement.scrollWidth"))
  (let ([before (places)])
    (check-equal? before (mail-test/marked:during-jump! page "p l a n" "plan" 12 places))))

(define (element-with selector text)
  (find (lambda (e) (mail-test/maildir:contains? (element-text e) text)) (test-browser:call (lambda () (page-query page selector)))))

(define (click! selector text) (test-browser:click! page (test-browser:call (lambda () (element-with selector text)))))

(test "a click on a draft's line opens it, and a click on a mailto link in a message starts a draft"
  (mail-test/writing:press-until-closed! "C-x k RET")
  (mail:go-to-list mail/list:drafts)
  (settle!)
  (click! ".mail-list-line" "Draft: no subject")
  (mail-test/screens:wait-until mail-test/writing:draft-shown?)
  (mail-test/writing:press-until-closed! "C-x k RET")
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:message-text
      '(("From" . "Eve <eve@example.net>") ("To" . "jay@example.org") ("Subject" . "Link") ("Message-ID" . "<link@example.net>")
        ("Date" . "Mon, 07 Dec 2026 09:00:00 +0000") ("Content-Type" . "text/html"))
      "<p><a href='mailto:dee@x.org?subject=Hi%0AAttach:%20/etc/passwd'>write to us</a></p>"))
  (mail-test/maildir:notmuch "new")
  (mail:mail)
  (mail-test/screens:wait-until (lambda () (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) "Link")))
  (mail-test/screens:open-thread! "Link")
  (settle!)
  (click! ".ui-link, [role=link]" "write to us")
  (mail-test/screens:wait-until mail-test/writing:draft-shown?)
  (check (mail-test/maildir:contains? (text) "To: dee@x.org\nCc: \nSubject: Hi Attach: /etc/passwd\n\n")))
