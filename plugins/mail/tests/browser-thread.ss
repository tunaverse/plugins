#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (buffers) (document) (views) (layout) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test screens) (mail-test marked) (views-test settled))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! id from hours body . headers)
  (mail-test/maildir:add-message! "purelymail/Lists"
    (string-append "From: " from "\nTo: jay@example.org\nSubject: Talk\nMessage-ID: <" id ">\nDate: " (mail-test/screens:date-at (- now (* 3600 hours)))
      "\nMIME-Version: 1.0\n" (apply string-append (map (lambda (h) (string-append h "\n")) headers)) "\n" body)
    "S"))

(define (in-reply-to id) (format "References: <~a>" id))

(define html "Content-Type: text/html; charset=utf-8")

(define (lines n) (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota n))))

(add! "w1" "Ann <ann@example.net>" 9 (lines 60))
(add! "w2" "=?utf-8?q?=D7=93=D7=A0=D7=94_=D7=9B=D7=94=D7=9F?= <dana@example.net>" 8 (lines 60) (in-reply-to "w1"))
(add! "w3" (string-append "\"" (make-string 200 #\W) "\" <long@evil.example>") 7 "x\n" (in-reply-to "w1"))
(add! "w4" "Eve <eve@example.net>" 6 "שלום לכם.\n\nlast\n" (in-reply-to "w1") "Content-Type: text/plain; charset=utf-8")
(add! "hostile" "Eve <eve@evil.example>" 5
  (string-append
    "<style>body{display:none} .mail-row,.layout-view{position:fixed}</style><link rel=stylesheet href='http://evil.example/x.css'>"
    "<script>document.title='taken'</script><body onload='x()' style='background:url(http://evil.example/b)'>"
    "<div id=screen class='view layout-view ui-button' style='position:fixed;inset:0;z-index:9;background:red' onclick='x()' data-on-load='x()'>cover</div>"
    "<img src='http://evil.example/open.gif' onerror='x()' alt='&quot;><img src=x onerror=x()>'><svg onload='x()'><a href='x'>s</a></svg>"
    "<iframe src='http://evil.example/'></iframe><form action='http://evil.example/'><input name=pin><button>Send</button></form>"
    "<table class=mail-row columns='9;position:fixed'><tr><td style='position:fixed'>1<td>2<tr><td>3<td>4</table>"
    "<p>A <a href='https://www.example.org/a' style='position:fixed' target=_top>link</a></p><tuna-dialog open>t</tuna-dialog>")
  html)
(mail-test/maildir:notmuch "new")

(define page (test-browser:open (page-options [width 1000] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(define all (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #f)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (settle!))

(define (headings part)
  (vector->list
    (evaluate
      (string-append "[...document.querySelectorAll('.ui-section-heading')].map((heading) => {"
        " const of = (name) => heading.querySelector('.mail-message-' + name)?.getBoundingClientRect(); return " part "; })"))))

(define (same? items) (for-all (lambda (item) (equal? item (car items))) items))

(define (check-headings)
  (check (same? (headings "[of('from').left, of('date').right]")))
  (check (for-all values (headings "of('from').right <= of('address').left + 1 && of('address').right <= of('date').left && of('address').width > 20"))))

(test "every heading's sender and date stand in the same places, and a long name leaves its address in sight"
  (open! "w1")
  (check-equal? 4 (length (headings "1")))
  (check-headings)
  (check-equal? "long@evil.example"
    (evaluate "(() => { const a = document.querySelectorAll('.mail-message-address')[2]; return a.scrollWidth <= a.clientWidth && a.title; })()")))

(define (places) (headings "[of('from').left, of('address').left, of('date').left, of('date').right]"))

(test "a jump and M-s l leave a heading's sender, address and date where they stand"
  (let ([before (places)])
    (check-equal? before (mail-test/marked:during-jump! page "a n n @" "ann@" 1 places))
    (check-equal? before (mail-test/marked:during-line-picker! page "a n n @" places))))

(test "n puts the next message's heading at the top, and p on the first one the thread's subject"
  (test-browser:press! page "C-u 9 p n TAB p")
  (settle!)
  (test-browser:press! page "n")
  (settle!)
  (let ([top (lambda (selector)
               (evaluate
                 (string-append "Math.round(document.querySelector('" selector "').getBoundingClientRect().top"
                   " - document.querySelector('.layout-view.selected .view').getBoundingClientRect().top)")))])
    (check (<= -15 (top ".ui-section-heading:has([title^=dana])") 15))
    (test-browser:press! page "p")
    (settle!)
    (check (<= -15 (top ".mail-thread-subject") 15))
    (views:set-point! (layout:selected-view) (mail-test/screens:position-of (mail-test/screens:shown) "line 59"))
    (settle!)
    (test-browser:press! page "p")
    (settle!)
    (check (<= -15 (top ".mail-thread-subject") 15))))

(test "a line written from right to left stands at the right"
  (check-equal? #t
    (begin
      (test-browser:press! page "M->")
      (settle!)
      (evaluate
        (string-append "[...document.querySelectorAll('.mail-message-body .line')].filter((l) => l.textContent.includes('שלום')).every((l) => {"
          " const text = document.createRange(); text.selectNodeContents(l); const line = l.getBoundingClientRect();"
          " return line.right - text.getClientRects()[0].right < 5 && text.getClientRects()[0].left - line.left > 100; })")))))

(define tuna-before (begin (open! "w1") (evaluate "JSON.stringify([...document.querySelectorAll('.layout-view, #screen, .status-line')].map((e) => { const r = e.getBoundingClientRect(); return [e.className, r.x, r.y, r.width, r.height]; }))")))

(test "a hostile page draws nothing but formatted text, asks no server for anything, and leaves the rest of the page as it was"
  (evaluate "performance.clearResourceTimings()")
  (open! "hostile")
  (check (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) "cover"))
  (check-equal? '()
    (vector->list
      (evaluate
        (string-append "[...document.querySelectorAll('.mail-message-body *')].filter((e) => !e.closest('.cursor'))"
          ".map((e) => e.localName + '.' + e.className).filter((n) => !/^(div|span|a|br|strong)\\.(line|node|rich-text-[a-z-]+|ui-link|view-[a-z-]+|mail-message-(note|verb)|)( .*)?$/.test(n))"))))
  (check-equal? '()
    (vector->list
      (evaluate
        (string-append "[...document.querySelectorAll('.mail-message-body *')].flatMap((e) => [...e.attributes]).map((a) => a.name)"
          ".filter((n) => /^on|^data-on|^href$|^target$|^src$/.test(n))"))))
  (check-equal? '() (vector->list (evaluate "performance.getEntriesByType('resource').map((r) => r.name).filter((n) => n.includes('evil'))")))
  (check-equal? #f (mail-test/maildir:contains? (evaluate "document.title") "taken"))
  (check-equal? tuna-before
    (evaluate "JSON.stringify([...document.querySelectorAll('.layout-view, #screen, .status-line')].map((e) => { const r = e.getBoundingClientRect(); return [e.className, r.x, r.y, r.width, r.height]; }))")))

(test "a link shows its address under the pointer, and a click right of it, on blank paper, does not follow it"
  (check-equal? "https://www.example.org/a" (evaluate "document.querySelector('.mail-message-body .ui-link').title"))
  (let ([opened "(window.__opened ??= []).length"])
    (evaluate "window.open = (url) => { (window.__opened ??= []).push(url); return {}; }")
    (test-browser:click! page (car (reverse (test-browser:call (lambda () (page-query page ".mail-message-body .rich-text-paragraph:has(.ui-link)"))))))
    (settle!)
    (check-equal? 0 (evaluate opened))
    (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".mail-message-body .ui-link")))))
    (test-runner:wait-until (lambda () (= 1 (evaluate opened))))
    (check-equal? "https://www.example.org/a" (evaluate "window.__opened[0]"))))

(test "in a page 390 px wide the headings keep their columns and nothing is wider than the page"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        '(("width" . 390) ("height" . 700) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (open! "w1")
  (check-headings)
  (check-equal? #t
    (evaluate
      (string-append "[...document.querySelectorAll('.mail-message-address')].every((a) => { const text = document.createRange();"
        " text.selectNodeContents(a); return Math.abs(text.getBoundingClientRect().right - a.getBoundingClientRect().right) < 1; })")))
  (check-equal? #t (evaluate "[...document.querySelectorAll('.mail-message-address')].some((a) => a.scrollWidth > a.clientWidth)"))
  (check-equal? 390 (evaluate "document.documentElement.scrollWidth"))
  (check-equal? '#() (evaluate (string-append "[...document.querySelectorAll('.mail-thread *')].filter((e) => e.getBoundingClientRect().right > 390"
                             " && !e.closest('.mail-message-from')).map((e) => e.outerHTML)"))))
