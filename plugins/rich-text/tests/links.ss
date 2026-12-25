#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (keys) (commands) (options) (ask) (minibuffer)
        (rich-text) (buffers-test) (minibuffer-test screen) (rich-text-test page))

(keys:bind! rich-text:link-keys "C-c C-o" rich-text:follow-link)

(define (view) (layout:selected-view))

(define (show-link! attributes . content)
  (show-link-after! "See " attributes content))

(define (show-link-after! before attributes content)
  (let ([b (rich-text-test/page:make (buffers:free-name "links")
             (rich-text:paragraph '() before (apply rich-text:link attributes content) " or not\n"))])
    (views:set-buffer! (view) b)
    (views:set-point! (view) 2)
    (test-user:settle)
    b))

(define (browsed) (map cdr (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!))))

(define (asked text href) (asked-after "See " text href))

(define (asked-after before text href)
  (let ([question #f])
    (show-link-after! before `((href . ,href)) (list text))
    (views:set-point! (view) (+ (string-length before) 3))
    (options:set! ask:y-or-n-reader (lambda (q) (set! question q) #t))
    (test-user:press! "RET")
    (options:unset! ask:y-or-n-reader)
    (check-equal? (list href) (browsed))
    question))

(define (says says goes) (format "The link says ~a but goes to ~a. Open ~a? " says goes goes))

(define (starts name goes) (format "The address starts with ~a but goes to ~a. Open ~a? " name goes goes))

(test "RET, a click and the configuration's key follow a link in the browser that asked; a press on it leaves point where it is"
  (show-link! '((href . "https://l.example/a")) "link")
  (views:set-point! (view) 8)
  (test-user:press! "RET")
  (test-user:press! "C-c C-o")
  (check-equal? '("https://l.example/a" "https://l.example/a") (browsed))
  (views:set-point! (view) 3)
  (test-user:settle)
  (test-user:click! (view) 8)
  (check-equal? 3 (views:point (view)))
  (check-equal? '("https://l.example/a") (browsed)))

(test "a link that names one site and goes to another asks, opens on y and stays on n"
  (show-link! '((href . "https://login.attacker.test/in")) "www.yourbank.example")
  (test-user:click! (view) 8)
  (check-equal? '("The link says www.yourbank.example but goes to login.attacker.test. Open login.attacker.test? (y or n) ")
                (minibuffer-test/screen:questions))
  (check-equal? '() (browsed))
  (test-user:press! "n")
  (check-equal? '() (browsed))
  (test-user:click! (view) 8)
  (test-user:press! "y")
  (check-equal? '("https://login.attacker.test/in") (browsed)))

(test "a text that is an address or a site's name asks when it names another site"
  (check-equal? (says "www.yourbank.example" "evil.test") (asked "https://www.yourbank.example/login" "https://evil.test/"))
  (check-equal? (says "paypal.com" "evil.test") (asked "paypal.com" "http://evil.test/"))
  (check-equal? (says "paypal.com" "evil.test") (asked "PayPal.com/signin" "http://evil.test/"))
  (check-equal? (says "paypal.co.uk" "evil.co.uk") (asked "paypal.co.uk" "http://evil.co.uk/"))
  (check-equal? (says "paypal.com" "xn--pypal-4ve.com") (asked "paypal.com" "https://p\x430;ypal.com/"))
  (check-equal? (says "paypal.com" "paypal.com.evil.test") (asked "paypal.com" "https://paypal.com.evil.test/"))
  (check-equal? (says "paypal.com" "evil.com") (asked "paypal.com" "https://evil.com./"))
  (check-equal? (says "10.0.0.1" "99.0.0.1") (asked "http://10.0.0.1/" "http://99.0.0.1/")))

(test "a bare name asks under each ending that names a site"
  (for-each (lambda (name) (check-equal? (says name "evil.test") (asked name "https://evil.test/")))
            '("bank.com" "bank.net" "bank.org" "bank.edu" "bank.gov" "bank.co.uk" "bank.com.au" "www.bank.example")))

(test "a link whose letters are shown in another order asks, whether the character that turns them is in it or before it in its line"
  (let ([question "The link's text hides its real order and goes to evil.test. Open evil.test? "])
    (check-equal? question (asked "\x202e;moc.knab.www" "https://evil.test/"))
    (check-equal? question (asked "www.bank.com\x202d;" "https://evil.test/"))
    (check-equal? question (asked-after "See \x202e;" "moc.knab.www" "https://evil.test/"))
    (check-equal? #f (asked-after "\x202e;turned\n" "Read more" "https://evil.test/"))
    (check-equal? #f (asked "\x5e9;\x5dc;\x5d5;\x5dd;" "https://evil.test/"))))

(test "a question holds no character of the address that turns or hides letters"
  (check-equal? (starts "%E2%80%AEmoc.knab" "xn--pypal-4ve.com") (asked "Read more" "https://\x202e;moc.knab@p\x430;ypal.com/")))

(test "a site's name asks through what stands around it and what nobody sees in it"
  (for-each (lambda (text) (check-equal? (says "www.bank.com" "evil.test") (asked text "https://evil.test/")))
            '(" www.bank.com " "(www.bank.com)." "\x2192; www.bank.com" "www.ba\x200b;nk.com" "\x202a;www.bank.com\x202c;" "www.bank\xad;.com" "www.ba\x2066;nk.com")))

(test "a text of the site it goes to, and one that names no site, ask nothing"
  (for-each (lambda (link) (check-equal? (cons link #f) (cons link (asked (car link) (cdr link)))))
            '(("www.paypal.com" . "https://paypal.com/a") ("paypal.com" . "https://www.paypal.com/a") ("paypal.com." . "https://paypal.com/")
              ("www.dhl.de" . "https://dhl.de/") ("a.bbc.co.uk" . "https://www.bbc.co.uk/") ("https://10.0.0.1/a" . "https://10.0.0.1/b")
              ("README.md" . "https://github.com/a/b") ("0.4.0" . "https://github.com/a/b") ("Node.js" . "https://nodejs.org/")
              ("http.request" . "https://nodejs.org/") ("jquery.min.js" . "https://cdn.test/") ("Read more" . "https://evil.test/")
              ("Ask www.bank.com now" . "https://evil.test/"))))

(test "an address that hides its site behind a name asks, whatever the text"
  (let ([address "https://www.yourbank.example@attacker.test/"])
    (check-equal? (starts "www.yourbank.example" "attacker.test") (asked "Click here" address))
    (check-equal? (says "www.yourbank.example" "attacker.test") (asked "www.yourbank.example" address))
    (check-equal? (starts "www.yourbank.example" "attacker.test") (asked "attacker.test" "https://:www.yourbank.example@attacker.test/"))))

(test "a question ends with the site it opens, however long the names are"
  (let* ([long (apply string-append (map (lambda (i) "www.yourbank.example.") (iota 10)))]
         [question (asked "www.bank.com" (string-append "https://" long "evil.test/"))])
    (check (< (string-length question) 300))
    (check (string=? "example.evil.test? " (substring question (- (string-length question) 19) (string-length question))))
    (check (< (string-length (asked "Click" (string-append "https://" long "@evil.test/"))) 200))))

(test "an address Tuna does not open is refused, as is a link with none"
  (for-each
    (lambda (case)
      (show-link! (car case) "www.bank.com")
      (views:set-point! (view) 8)
      (check-equal? (cdr case) (map condition-message (test-runner:reports-during (lambda () (test-user:press! "RET")))))
      (check-equal? '() (browsed)))
    '((((href . "javascript:alert(1)")) "Tuna does not open this kind of address")
      (((href . "file:///etc/passwd")) "Tuna does not open this kind of address")
      (((href . 7)) "not a string")
      (() "not a string"))))

(test "a link shows its title under the pointer"
  (show-link! '((href . "https://l.example/a") (title . "https://l.example/a")) "link")
  (check-equal? '("https://l.example/a")
                (filter values (map (lambda (e) (test-user:element-attribute e "title")) (test-user:elements (test-user:screen) "ui-link")))))

(test "follow-link needs a link"
  (let ([b (show-link! '((href . "https://l.example/a")) "link")])
    (check-equal? '((ui:pushed-button "no button is at the click or at point"))
                  (map (lambda (c) (list (condition-who c) (condition-message c)))
                       (test-runner:reports-during (lambda () (views:call-with-view (view) (lambda () (commands:run rich-text:follow-link)))))))
    (check-raises (buffers-test:raised? 'rich-text:follow-link "not a link") (rich-text:follow-link (document:token (buffers:document b) 1)))))

;; Of no kind of rich-text's, as a link of a page drawn as its sender
;; designed it is.
(buffers:define-kind own-link (inline))

(test "a link of another plugin's kind, a node with an address, is followed with the same question"
  (let* ([link! (lambda (href text)
                  (let ([b (rich-text-test/page:make (buffers:free-name "own links")
                             (rich-text:paragraph '() (own-link (if href (list (cons 'href href)) '()) text) "\n"))])
                    (views:set-buffer! (view) b)
                    (document:token (buffers:document b) 2)))]
         [followed (lambda (href text)
                     (let ([question #f] [link (link! href text)])
                       (options:set! ask:y-or-n-reader (lambda (q) (set! question q) #f))
                       (rich-text:follow-link link)
                       (options:unset! ask:y-or-n-reader)
                       question))])
    (check-equal? "The link says www.yourbank.example but goes to login.attacker.test. Open login.attacker.test? "
      (followed "https://login.attacker.test/" "www.yourbank.example"))
    (check-raises (buffers-test:raised? 'rich-text:follow-link "not a link") (rich-text:follow-link (link! #f "no address")))))
