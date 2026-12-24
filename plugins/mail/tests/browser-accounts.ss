#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (options) (tables) (views) (layout) (minibuffer) (icons)
        (mail) (mail store) (mail accounts) (mail setup) (mail sync) (mail-test maildir) (mail-test screens) (mail-test kept) (mail-test marked)
        (views-test settled))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/kept:stub-mbsync!)
(mail-test/kept:add-accounts!)

(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(mail:accounts)
(settle!)

(define (places)
  (evaluate
    (string-append "[...document.querySelectorAll('.mail-account-name, .mail-account-about, .mail-account-line, .mail-accounts-text, .mail-accounts .ui-button')]"
      ".flatMap((e) => { const range = document.createRange(); range.selectNodeContents(e); const r = range.getBoundingClientRect(); return [Math.round(r.left), Math.round(r.top), Math.round(r.right)]; })")))

(define (matches) (evaluate "document.querySelectorAll('.mail-accounts [data-flash-label]').length"))

(test "a jump, M-s l, a search and the region leave every column where it stands, and a jump labels what it matches"
  (let ([before (places)])
    (check-equal? (cons before 2)
      (mail-test/marked:during-jump! page "I n b" "Inb" 2 (lambda () (cons (places) (matches)))))
    (check-equal? before (mail-test/marked:during-line-picker! page "h o m e" places))
    (test-browser:press! page "C-s F e t")
    (settle!)
    (check-equal? before (places))
    (test-browser:press! page "C-g M-< C-SPC C-n C-n C-n")
    (settle!)
    (check-equal? before (places))
    (test-browser:press! page "C-g")
    (settle!)))

(define (same? items) (for-all (lambda (item) (equal? item (car items))) items))

(define (click! label index)
  (let* ([at (evaluate
               (format "(() => { const r = [...document.querySelectorAll('.mail-accounts .ui-button')].filter((b) => b.textContent === ~s)[~a].getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()"
                 label index))]
         [event (lambda (type) (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                                               (list (cons "type" type) (cons "x" (vector-ref at 0)) (cons "y" (vector-ref at 1)) '("button" . "left") '("clickCount" . 1))))))])
    (event "mousePressed")
    (event "mouseReleased")))

(define (question) (let ([p (minibuffer:current-prompt)]) (and p (minibuffer:prompt-question p))))

(test "a button does what its key does to the account it stands under"
  (click! "Remove…" 1)
  (mail-test/screens:wait-until (lambda () (question)))
  (check (mail-test/maildir:starts-with? (question) "Remove dee@home.example? "))
  (test-browser:press! page "q")
  (mail-test/screens:wait-until (lambda () (not (question))))
  (click! "Make read-only" 0)
  (mail-test/screens:wait-until (lambda () (not (mail/accounts:two-way? (car (mail/accounts:all))))))
  (mail-test/kept:wait-until-fetched!)
  (settle!))

(define (row-starts)
  (evaluate
    (string-append "(() => { const rows = {}; for (const b of document.querySelector('.mail-account-buttons').querySelectorAll('.ui-button')) {"
      " const r = b.getBoundingClientRect(); (rows[Math.round(r.top)] ??= []).push(Math.round(r.left)); } return Object.values(rows).map((row) => row[0]); })()")))

(define (width! w)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" w) '("height" . 700) '("deviceScaleFactor" . 1) '("mobile" . #f)))))
  (settle!))

(test "in a page 390 px wide everything wraps inside the view"
  (width! 390)
  (check (evaluate "(() => { const view = document.querySelector('.mail-accounts').closest('.layout-view').getBoundingClientRect(); return [...document.querySelectorAll('.mail-accounts *')].every((e) => e.getBoundingClientRect().right <= view.right + 1); })()"))
  (check-equal? 390 (evaluate "document.documentElement.scrollWidth"))
  (width! 1000))

(test "buttons stand 4 px apart, each row of them starts in one column, however wide the page, and a line of text has a space between them"
  (check-equal? 4
    (evaluate "(() => { const [a, b] = [...document.querySelectorAll('.mail-account-buttons .ui-button')].map((e) => e.getBoundingClientRect()); return Math.round(b.left - a.right); })()"))
  (let ([rows (map (lambda (w) (width! w) (vector->list (row-starts))) '(300 320 340 344 348 352 356 360 390 420 480))])
    (check (exists (lambda (starts) (pair? (cdr starts))) rows))
    (check (for-all same? rows)))
  (width! 1000)
  (check (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) "Inbox Password… ")))

(test "what is said of an account is told by its mark as well as its colour"
  (mail/setup:call-with-card "New account"
    (lambda ()
      (for-each (lambda (tone) (mail/setup:card-line! tone tone (symbol->string tone))) '(ok bad check wait hint))
      (check-equal? "not a tone" (guard (c [(message-condition? c) (condition-message c)]) (mail/setup:card-line! 'x 'baad "x")))
      (settle!)
      (let ([marks (evaluate "['ok', 'bad', 'check', 'wait', 'hint'].flatMap((t) => { const s = getComputedStyle(document.querySelector(`.mail-account-line[data-tone=${t}]`), '::before'); return [s.content, s.color]; })")])
        (check-equal? '("\"✓\"" "\"✗\"" "\"!\"" "\"…\"" "none") (map (lambda (i) (vector-ref marks (* 2 i))) (iota 5)))
        (check-equal? 4 (let ([colours (map (lambda (i) (vector-ref marks (+ 1 (* 2 i)))) (iota 4))])
                          (length (fold-left (lambda (seen c) (if (member c seen) seen (cons c seen))) '() colours))))))))
