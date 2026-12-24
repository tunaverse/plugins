#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web))

(define page (test-browser:open))

(define (field alist name) (cond [(assoc name alist) => cdr] [else #f]))

(define (cdp method . parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (evaluate expression)
  (field (field (cdp "Runtime.evaluate" (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)) "result")
         "value"))

(cdp "Page.setDownloadBehavior" '("behavior" . "deny"))

(define (publish text type) (web:publish! (string->utf8 text) type "invoice"))

(define run "localStorage.setItem('ran', location.pathname); fetch('/goodbye', { method: 'POST', body: '{}' });")

(define html (format "<!doctype html><title>ran</title><script>~a</script><img src=x onerror=\"~a\">" run run))

(define svg
  (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"30\" height=\"20\" onload=\"~a\"><script>~a</script><rect width=\"30\" height=\"20\"/></svg>"
    run run))

(define xml
  (format "<?xml version=\"1.0\"?><a><script xmlns=\"http://www.w3.org/1999/xhtml\">~a</script></a>" run))

(define (answer-to path)
  (cdp "Page.navigate" (cons "url" (string-append (evaluate "location.origin") path))))

(define (ran) (evaluate "localStorage.getItem('ran') ?? 'nothing'"))

(test "an HTML, an SVG and an XML attachment opened in a tab are downloaded, whatever type of their kind they claim, and no script of theirs runs"
  (for-each
    (lambda (attachment)
      (check-equal? #t (field (answer-to (publish (car attachment) (cdr attachment))) "isDownload"))
      (check-equal? "text/html" (evaluate "document.contentType"))
      (check-equal? "/" (evaluate "location.pathname")))
    (list (cons html "text/html") (cons html "application/xhtml+xml") (cons html "text/plain") (cons html "application/octet-stream")
          (cons html "multipart/x-mixed-replace") (cons svg "image/svg+xml") (cons xml "text/xml") (cons xml "application/xml")))
  (check-equal? "nothing" (ran)))

(test "a picture's <img> draws a published SVG, whose script stays off"
  (check-equal? 30
    (evaluate (format "new Promise((done) => { const i = new Image(); i.onload = () => done(i.naturalWidth); i.onerror = () => done('refused'); i.src = '~a'; })"
                (publish svg "image/svg+xml"))))
  (check-equal? "nothing" (ran)))

(test "a published script of any other type runs in no page: a <script> that names it is refused"
  (check-equal? "refused"
    (evaluate (format "new Promise((done) => { const s = document.createElement('script'); s.onload = () => done('loaded'); s.onerror = () => done('refused'); s.src = '~a'; document.head.append(s); })"
                (publish run "application/octet-stream"))))
  (check-equal? "nothing" (ran)))

;; Last, since these leave Tuna's page.
(test "HTML that claims to be a picture is shown as a broken picture, and no script of it runs"
  (for-each
    (lambda (type)
      (check-equal? #f (field (answer-to (publish html type)) "isDownload"))
      (test-runner:wait-until (lambda () (equal? type (evaluate "document.contentType"))))
      (check-equal? "nothing" (ran)))
    '("image/png" "image/jpeg" "image/gif" "image/webp")))
