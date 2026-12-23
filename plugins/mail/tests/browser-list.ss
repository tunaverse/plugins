(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (views) (layout) (echo-area) (commands)
        (mail) (mail store) (mail sync) (mail list) (mail setup) (mail-test maildir) (mail-test screens) (mail-test marked) (views-test settled))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! id headers)
  (mail-test/maildir:add-message! "purelymail/Lists"
    (mail-test/maildir:message-text (append headers (list (cons "To" "jay@example.org") (cons "Message-ID" (format "<~a>" id)))) "x\n")))

(define (dated n) (mail-test/screens:date-at (- now (* n 3600))))

(add! "o1" `(("From" . "=?utf-8?q?=D7=93=D7=A0=D7=94_=D7=9B=D7=94=D7=9F?= <d@example.net>")
             ("Subject" . "=?utf-8?q?=D7=A4=D7=92=D7=99=D7=A9=D7=94_12_=D7=91?=") ("Date" . ,(dated 1))))
(add! "o2" `(("From" . "=?utf-8?q?Mal=E2=80=AElory?= <m@example.net>") ("Subject" . "=?utf-8?q?invoice=E2=80=AEfdp=2Eexe?=") ("Date" . ,(dated 2))))
(add! "o3" `(("From" . ,(string-append (make-string 80 #\w) " <l@example.net>")) ("Subject" . ,(make-string 400 #\m)) ("Date" . ,(dated 3))))
(for-each
  (lambda (n) (add! (format "t~a" n) `(("From" . "Ann <a@example.net>") ("Subject" . ,(format "Thread ~2,'0d" n)) ("Date" . ,(dated (+ n 4))))))
  (iota 60))
(mail-test/maildir:notmuch "new")
(mail/store:tag! '("o1") (list (string-append "+" (make-string 150 #\t)) "+work"))

(define page (test-browser:open (page-options [width 1000] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(settle!)

(define (rows part)
  (vector->list
    (evaluate
      (string-append "[...document.querySelectorAll('.mail-row')].map((row) => {"
        " const box = row.getBoundingClientRect(); const of = (name) => row.querySelector('.mail-row-' + name).getBoundingClientRect();"
        " return " part "; })"))))

(define (starts? s start) (string=? start (substring s 0 (string-length start))))

(define (same? items) (for-all (lambda (item) (equal? item (car items))) items))

(test "every row's senders, subject and date stand in the same columns, whatever they are written in and however long"
  (check (same? (rows "[of('senders').left, of('senders').right, of('subject').left, of('date').right, box.height]")))
  (check (for-all values (rows "of('senders').right <= of('subject').left + 1 && of('subject').right <= of('end').left + 1 && of('date').right <= box.right")))
  (check (for-all values (rows "[...row.querySelectorAll('.mail-row-tag')].every((t) => t.getBoundingClientRect().right <= of('date').left)"))))

(define (places) (rows "[of('senders').left, of('senders').right, of('subject').left, of('date').right]"))

(test "a jump and M-s l leave the columns where they stand, and a jump labels every match in them"
  (let ([before (places)] [labels (lambda () (evaluate "document.querySelectorAll('.mail-row-subject [data-flash-label]').length"))])
    (check-equal? (cons before 10)
      (mail-test/marked:during-jump! page "e a d SPC 0" "ead 0" 10 (lambda () (cons (places) (labels)))))
    (check-equal? before (mail-test/marked:during-line-picker! page "e a d SPC 0" places))))

(define (style-of selector property)
  (evaluate (format "getComputedStyle(document.querySelector(~s)).~a" selector property)))

(test "an unread row is bold, and a read one is not"
  (check-equal? "600" (style-of ".mail-row[data-unread] .mail-row-subject" "fontWeight"))
  (mail/store:tag! '("o2") '("-unread"))
  (mail-test/screens:wait-until (lambda () (fx= 1 (length (filter not (rows "row.dataset.unread === 'true'"))))))
  (settle!)
  (check-equal? "400" (style-of ".mail-row:not([data-unread]) .mail-row-subject" "fontWeight")))

(define (element selector) (car (test-browser:call (lambda () (page-query page selector)))))

(test "a click on a row's date, outside its text, takes point to that row and acts on it"
  (test-browser:click! page (element ".mail-row[data-unread]:not([aria-current]) .mail-row-date"))
  (mail-test/screens:wait-until mail-test/screens:thread?)
  (check (starts? (mail-test/screens:heading-at-point) "www"))
  (test-browser:press! page "q")
  (settle!)
  (check (starts? (mail-test/screens:line-at-point) "www")))

(define (row-tops) (rows "[row.querySelector('.mail-row-subject').textContent, box.top]"))

(define (top-of name) (exists (lambda (r) (and (string=? name (vector-ref r 0)) (vector-ref r 1))) (row-tops)))

(test "mail that arrives above what is on screen moves no row there, and point stays in its row"
  (views:set-point! (layout:selected-view) (mail-test/screens:position-of b "Thread 40"))
  (settle!)
  (test-browser:press! page "C-l")
  (settle!)
  (let ([before (top-of "Thread 40")])
    (add! "new" `(("From" . "Bob <b@example.net>") ("Subject" . "Arrived") ("Date" . ,(mail-test/screens:date-at now))))
    (mail/store:index!)
    (mail/list:refresh! b)
    (check-equal? "Bob Arrived" (car (mail-test/screens:lines)))
    (settle!)
    (check (< (abs (- before (top-of "Thread 40"))) 1))
    (check-equal? "Ann Thread 40" (mail-test/screens:line-at-point))))

(test "in a page 390 px wide a row has its subject under its senders, and nothing is wider than the row"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        '(("width" . 390) ("height" . 700) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (test-browser:press! page "M-<")
  (settle!)
  (check (for-all values (rows "of('subject').top >= of('senders').bottom - 1 && of('subject').left === of('senders').left")))
  (check (for-all values (rows "of('subject').right <= of('end').left + 1 && of('date').right <= box.right && box.right <= 390")))
  (check-equal? 390 (evaluate "document.documentElement.scrollWidth")))

(test "in the set-up each check has its mark before it, in the colour of right or of wrong"
  (mail/setup:show! (list (mail/store:make-check #t "right" #f) (mail/store:make-check #f "wrong" "mbsyncrc")))
  (settle!)
  (let ([marks (vector->list
                 (evaluate
                   (string-append "[...document.querySelectorAll('.mail-setup-check')].map((c) => { const mark = c.querySelector('.mail-setup-mark');"
                     " const text = document.createRange(); text.selectNodeContents(c.querySelector('.line'));"
                     " return [mark.textContent, mark.getBoundingClientRect().right < text.getBoundingClientRect().left,"
                     " getComputedStyle(mark).color]; })")))])
    (check-equal? '("✓" "✗") (map (lambda (m) (vector-ref m 0)) marks))
    (check (for-all (lambda (m) (vector-ref m 1)) marks))
    (check-equal? #f (equal? (vector-ref (car marks) 2) (vector-ref (cadr marks) 2)))))
