#!tuna
(import (tuna) (test) (test-runner) (test-user) (web) (keys) (options) (tables) (buffers) (document) (ask) (editing) (minibuffer)
        (browse-url) (native) (minibuffer-test screen))

(define laptop (test-user:client))

(define phone (test-user:open-client))

(define (opened client)
  (map cdr (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls! client))))

(define refused (test-runner:raised-with 'browse-url:open "Tuna does not open this kind of address"))

;; A module's entry ranks below the configuration's, as a plugin's does,
;; where a test file's would rank above it.
(define plugin '(editing))

(define (with-handler scheme handler thunk)
  (call-as-owner plugin (lambda () (tables:set! browse-url:handlers scheme handler)))
  (thunk)
  (call-as-owner plugin (lambda () (tables:remove! browse-url:handlers scheme))))

(define (handler-calls scheme thunk)
  (let ([calls '()])
    (with-handler scheme (lambda (address client) (set! calls (cons (list address client (current-owner)) calls))) thunk)
    (reverse calls)))

(define (ignore address client) #f)

(define (text-at buffer offset)
  (let-values ([(start end) (browse-url:url-at buffer (document:position (buffers:document buffer) offset (document:unit characters)))])
    (and start (document:text (buffers:document buffer) start end))))

(keys:bind! keys:global "C-c u" browse-url:open)

(test "run by a key, browse-url:open asks URL: and opens the answer in a new tab of the browser whose key ran it, and no other"
  (let ([asked '()])
    (options:set! ask:line-reader
      (lambda (question default) (set! asked (cons question asked)) "https://tuna.example/guide"))
    (test-user:press! phone "C-c u")
    (options:unset! ask:line-reader)
    (check-equal? '("URL: ") asked)
    (check-equal? '("https://tuna.example/guide") (opened phone))
    (check-equal? '() (opened laptop))))

(test "code names the client, and an http, https or mailto address opens in any case"
  (browse-url:open "mailto:jay@example.org" laptop)
  (browse-url:open "HTTP://TUNA.EXAMPLE" laptop)
  (browse-url:open "https://tuna.example/a" phone)
  (check-equal? '("mailto:jay@example.org" "HTTP://TUNA.EXAMPLE") (opened laptop))
  (check-equal? '("https://tuna.example/a") (opened phone)))

(test "a private address has its own call of the page, and no error names it"
  (browse-url:open-private "https://tuna.example/in?state=s3cret" laptop)
  (check-equal? '(("tunaOpenPrivate" . "https://tuna.example/in?state=s3cret")) (test-user:take-page-calls! laptop))
  (let ([refused (guard (c [#t c]) (browse-url:open-private "file:///s3cret" laptop) #f)])
    (check-equal? '() (if (irritants-condition? refused) (condition-irritants refused) '()))))

(define (asked-of-app client)
  (filter (lambda (message) (not (equal? '(("type" . "hello")) message)))
          (map cdr (filter (lambda (call) (equal? "tunaTellApp" (car call))) (test-user:take-page-calls! client)))))

(define (in-app! client abilities)
  (web:post-report! client
    (list (cons "type" "native")
          (cons "message" (list (cons "type" "app") (cons "system" "macos") (cons "abilities" abilities) (cons "buttons" 'null)))))
  (test-user:settle))

(test "a client whose app opens links has it open the address, by an entry in browse-url:handlers all the same, and other clients open tabs"
  (let ([tablet (test-user:open-client)])
    (in-app! tablet '#("open-url"))
    (browse-url:open "https://tuna.example/app" tablet)
    (check-equal? '((("type" . "open-url") ("url" . "https://tuna.example/app"))) (asked-of-app tablet))
    (check-equal? '(("man:ls" #t (editing)))
      (map (lambda (call) (list (car call) (eq? tablet (cadr call)) (caddr call)))
           (handler-calls "man" (lambda () (browse-url:open "man:ls" tablet)))))
    (check-equal? '() (asked-of-app tablet))
    (browse-url:open "https://tuna.example/tab" phone)
    (check-equal? '("https://tuna.example/tab") (opened phone))
    (in-app! tablet '#())
    (browse-url:open "https://tuna.example/tab" tablet)
    (check-equal? '("https://tuna.example/tab") (opened tablet))
    (web:close-client! tablet)))

(test "with point on an address, browse-url:open offers it, so RET opens it"
  (test-user:show! "see https://tuna.example/gu|ide here")
  (test-user:press! "C-c u")
  (check-equal? '("URL: ") (minibuffer-test/screen:questions))
  (test-user:press! "RET")
  (check-equal? '("https://tuna.example/guide") (opened laptop)))

(test "with a region, browse-url:open offers the region's text over the address at point"
  (test-user:show! "|https://tuna.example/a b")
  (test-user:press! "C-SPC C-e C-c u RET")
  (check-equal? '("https://tuna.example/a b") (opened laptop)))

(test "an address of a kind Tuna does not open is refused with a message, the address its irritant, and nothing opens"
  (test-user:show! "|")
  (test-user:press! "C-c u")
  (test-user:type! "ftp://x.example/f")
  (check-equal? '((browse-url:open "Tuna does not open this kind of address" "ftp://x.example/f"))
                (test-runner:shown-reports-during (lambda () (test-user:press! "RET"))))
  (check-equal? '() (opened laptop)))

(test "a refused address of any length, or holding controls, is the report's irritant, so the echo area shows the refusal's words first"
  (let ([long (string-append "ftp://x.example/" (make-string 100000 #\a))]
        [reversing "ftp://x.example/\x202e;gpj.exe"])
    (for-each
      (lambda (address)
        (check-equal? (list (list 'browse-url:open "Tuna does not open this kind of address" address))
                      (test-runner:shown-reports-during
                        (lambda () (spawn-task (lambda (restore) (browse-url:open address laptop))) (test-runner:wait-for-batch)))))
      (list long reversing))
    (check-equal? '() (opened laptop))))

(test "javascript:, data:, file:, ftp:, relative and scheme-relative addresses are refused, arguments are checked, and nothing opens"
  (for-each (lambda (address) (check-raises refused (browse-url:open address laptop)))
            '("javascript:alert(1)" "data:text/html,x" "file:///etc/passwd" "ftp://x.example/f" "a/b.html" "//evil.example/x"))
  (check-raises (test-runner:raised-with 'browse-url:open "not a string") (browse-url:open 'tuna laptop))
  (check-raises (test-runner:raised-with 'browse-url:open "not a client") (browse-url:open "https://tuna.example" "laptop"))
  (check-raises (test-runner:raised-with 'browse-url:open "no browser to open it in") (browse-url:open "https://tuna.example" #f))
  (check-equal? '() (opened laptop)))

(test "an http or https address a browser cannot parse is refused, so the page is never asked to open it"
  (for-each (lambda (address) (check-raises refused (browse-url:open address laptop)))
            '("https://" "http://a b/" "https://[::1" "http://user@/www.example.com" "http:"))
  (check-equal? '() (opened laptop)))

(test "http, https and mailto addresses open in any case of their scheme"
  (check-equal? '(#t #t #t #t)
    (map browse-url:openable? '("https://a.example" "HTTP://A.EXAMPLE" "mailto:j@example.org" "MailTo:j@example.org"))))

(test "javascript:, data:, file:, other schemes, relative and scheme-relative addresses, a scheme alone and non-strings do not open"
  (check-equal? '()
    (filter browse-url:openable?
      '("javascript:alert(1)" "data:text/html,x" "file:///etc/passwd" "vbscript:x" "blob:x" "ftp://x.example/f"
        "a/b.html" "#top" "" "http" "//evil.example/x" "java\tscript:x" "javascript:http://a.example" tuna 7))))

(test "an address opens as the browser reads it, past leading and trailing spaces and controls and with tabs and newlines dropped"
  (check-equal? '(#t #t #t #f)
    (map browse-url:openable? '(" https://a.example" "https://a.example\n" "ht\ttps://a.exa\nmple" "\x0;https://a.example x"))))

(test "a mailto address with any header fields opens, and reaches the page unchanged"
  (let ([address "mailto:a@b.org?subject=Hi&cc=c@d.org&body=Hello%20there&attach=/etc/passwd&bcc=e@f.org&X-Evil=1"])
    (check (browse-url:openable? address))
    (browse-url:open address laptop)
    (check-equal? (list address) (opened laptop))))

(test "addresses with international hosts, IP literals, Tuna's own address and user names open"
  (let ([addresses '("https://p\x430;ypal.com/" "https://xn--pypal-4ve.com/" "http://127.0.0.1:7339/" "http://[::1]/"
                     "http://0x7f.1/" "https://paypal.com@evil.example/" "https://user:pass@a.example/")])
    (check-equal? '() (filter (lambda (address) (not (browse-url:openable? address))) addresses))
    (for-each (lambda (address) (browse-url:open address laptop)) addresses)
    (check-equal? addresses (opened laptop))))

(test "a very long address opens, and a malformed one does not"
  (let ([long (string-append "https://a.example/" (make-string 100000 #\a))])
    (check (browse-url:openable? long))
    (browse-url:open long laptop)
    (check-equal? (list long) (opened laptop))
    (check-equal? '(#f #f) (map browse-url:openable? (list (string-append "https://[" (make-string 100000 #\1)) "http://%zz/")))))

(test "browse-url:openable? answers the same on another thread"
  (let ([addresses '("https://a.example" "MAN:ls(1)" "javascript:x" "https://" "file:///")])
    (with-handler "man" ignore
      (lambda ()
        (let ([there #f])
          (join-task (fork-task (lambda (restore) (set! there (map browse-url:openable? addresses)))))
          (check-equal? '(#t #t #f #f #f) (map browse-url:openable? addresses))
          (check-equal? '(#t #t #f #f #f) there))))))

(test "a plugin's handler makes its scheme open in any case, and the configuration's removal refuses the scheme again"
  (call-as-owner plugin (lambda () (tables:set! browse-url:handlers "irc" ignore)))
  (check (browse-url:openable? "IRC://irc.example/tuna"))
  (call-as-owner '(init) (lambda () (tables:remove! browse-url:handlers "irc")))
  (check-equal? #f (browse-url:openable? "irc://irc.example/tuna"))
  (check-raises refused (browse-url:open "irc://irc.example/tuna" laptop))
  (call-as-owner plugin (lambda () (tables:remove! browse-url:handlers "irc"))))

(test "an entry for file opens nothing, so a file: address is refused and its procedure never called"
  (check-equal? '()
    (handler-calls "file"
      (lambda ()
        (check-equal? #f (browse-url:openable? "file:///etc/passwd"))
        (check-raises refused (browse-url:open "file:///etc/passwd" laptop))
        (check-equal? #f (text-at (buffers:make "files" "see file:///etc/passwd here") 8)))))
  (check-equal? '() (opened laptop)))

(test "an entry whose value is not a procedure opens nothing: its scheme stays refused, or for http, https and mailto opens a tab"
  (with-handler "javascript" #f
    (lambda ()
      (check-equal? #f (browse-url:openable? "javascript:alert(1)"))
      (check-raises refused (browse-url:open "javascript:alert(1)" laptop))))
  (call-as-owner plugin (lambda () (tables:set! browse-url:handlers "gopher")))
  (check-equal? #f (browse-url:openable? "gopher://gopher.example/"))
  (call-as-owner plugin (lambda () (tables:remove! browse-url:handlers "gopher")))
  (with-handler "mailto" #f (lambda () (browse-url:open "mailto:j@example.org" laptop)))
  (check-equal? '("mailto:j@example.org") (opened laptop)))

(test "an entry whose key is not a string opens nothing, and finding an address at point ignores it"
  (with-handler 'man ignore
    (lambda ()
      (check-equal? #f (browse-url:openable? "man:x"))
      (check-equal? #f (text-at (buffers:make "symbol-key" "see man:x here") 6)))))

(test "a handler's key is the scheme in lower case without its colon; another spelling never matches"
  (with-handler "TEL" ignore
    (lambda ()
      (with-handler "tel:" ignore
        (lambda () (check-equal? '(#f #f) (map browse-url:openable? '("tel:5" "TEL:5"))))))))

(test "browse-url:open calls the scheme's handler once, as the handler's owner, with the address unchanged and the client, and opens no tab"
  (check-equal? '(("MailTo:j@example.org" laptop (editing)))
    (map (lambda (call) (list (car call) (if (eq? (cadr call) laptop) 'laptop (cadr call)) (caddr call)))
         (handler-calls "mailto" (lambda () (browse-url:open "MailTo:j@example.org" laptop)))))
  (check-equal? '() (opened laptop)))

(test "without a handler for its scheme, a mailto address opens in a tab"
  (browse-url:open "mailto:j@example.org" laptop)
  (check-equal? '("mailto:j@example.org") (opened laptop)))

(test "with no client, a handler is still called, with #f, and without one nothing opens"
  (check-equal? '(("mailto:j@example.org" #f (editing)))
    (handler-calls "mailto" (lambda () (browse-url:open "mailto:j@example.org" #f))))
  (check-raises (test-runner:raised-with 'browse-url:open "no browser to open it in") (browse-url:open "mailto:j@example.org" #f)))

(test "arguments are checked before a handler is called"
  (check-equal? '()
    (handler-calls "mailto"
      (lambda ()
        (check-raises (test-runner:raised-with 'browse-url:open "not a client") (browse-url:open "mailto:j@example.org" "laptop"))
        (check-raises (test-runner:raised-with 'browse-url:open "not a string") (browse-url:open 'mailto laptop))))))

(test "a handler's exception reaches the caller, and no tab opens in its place"
  (with-handler "mailto" (lambda (address client) (error 'compose "no account"))
    (lambda () (check-raises (test-runner:raised-with 'compose "no account") (browse-url:open "mailto:j@example.org" laptop))))
  (check-equal? '() (opened laptop)))

(test "an https handler takes https addresses, and http ones still open in a tab"
  (check-equal? '("https://a.example/")
    (map car (handler-calls "https"
               (lambda () (browse-url:open "https://a.example/" laptop) (browse-url:open "http://a.example/" laptop)))))
  (check-equal? '("http://a.example/") (opened laptop)))

(test "run by a key, browse-url:open asks URL: and gives a typed mailto address to its handler"
  (check-equal? '("mailto:j@example.org")
    (map car (handler-calls "mailto"
               (lambda ()
                 (test-user:show! "|")
                 (test-user:press! "C-c u")
                 (check-equal? '("URL: ") (minibuffer-test/screen:questions))
                 (test-user:type! "mailto:j@example.org")
                 (test-user:press! "RET")))))
  (check-equal? '() (opened laptop)))

;; The configuration's removal of mailto outranks every later plugin entry
;; for it, so this test comes after the others that set one.
(test "the configuration's handler outranks a plugin's whichever was set first, and its removal sends the scheme back to a tab"
  (let ([called '()])
    (call-as-owner '(init) (lambda () (tables:set! browse-url:handlers "mailto" (lambda (address client) (set! called (cons 'init called))))))
    (call-as-owner plugin (lambda () (tables:set! browse-url:handlers "mailto" (lambda (address client) (set! called (cons 'plugin called))))))
    (browse-url:open "mailto:j@example.org" laptop)
    (call-as-owner '(init) (lambda () (tables:remove! browse-url:handlers "mailto")))
    (browse-url:open "mailto:j@example.org" laptop)
    (call-as-owner plugin (lambda () (tables:remove! browse-url:handlers "mailto")))
    (check-equal? '(init) called)
    (check-equal? '("mailto:j@example.org") (opened laptop))))

(define (opened-published client)
  (map cdr (filter (lambda (call) (equal? "tunaOpenPublished" (car call))) (test-user:take-page-calls! client))))

(test "a path web:publish! returned opens in the named client's browser, or by its app when that opens links, and no other client is told"
  (let ([path (web:publish! (string->utf8 "%PDF") "application/pdf" "a.pdf")] [tablet (test-user:open-client)])
    (browse-url:open-published path phone)
    (in-app! tablet '#("open-url"))
    (browse-url:open-published path tablet)
    (check-equal? (list (list (cons "path" path) (cons "app" #f))) (opened-published phone))
    (check-equal? (list (list (cons "path" path) (cons "app" #t))) (opened-published tablet))
    (check-equal? '() (opened-published laptop))
    (web:close-client! tablet)))

(test "browse-url:open-published refuses a path web never published or has withdrawn, and any address, and checks the client"
  (let ([path (web:publish! #vu8() "image/png" #f)]
        [refused (test-runner:raised-with 'browse-url:open-published "not a path web:publish! returned, or one withdrawn")])
    (check-raises (test-runner:raised-with 'browse-url:open-published "not a client") (browse-url:open-published path #f))
    (web:withdraw! path)
    (for-each (lambda (path) (check-raises refused (browse-url:open-published path laptop)))
              (list path "/" "/web/tuna.js" "//evil.example/" "https://a.example/" "javascript:alert(1)" #f))
    (check-equal? '() (opened-published laptop))))

(test "a published path is no address a text can name: browse-url:open refuses it, and none is found at point"
  (let ([path (web:publish! #vu8() "image/png" #f)])
    (check-equal? #f (browse-url:openable? path))
    (check-raises refused (browse-url:open path laptop))
    (check-equal? #f (text-at (buffers:make "path" (string-append "see " path)) 8))
    (check-equal? '() (opened laptop))))

(test "a browser that blocks the new tab says so, and the plugin warns with the address"
  (let ([reported (test-runner:reports-during
                    (lambda () (web:post-input! phone '(("type" . "browse-url") ("url" . "https://tuna.example/guide"))) (test-runner:wait-for-batch)))])
    (check-equal? 1 (length reported))
    (check (warning? (car reported)))
    (check-equal? "The browser blocked the new tab for https://tuna.example/guide" (condition-message (car reported)))))

(test "a browse-url item without an address is reported as not one"
  (let ([reported (test-runner:reports-during (lambda () (web:post-input! phone '(("type" . "browse-url"))) (test-runner:wait-for-batch)))])
    (check-equal? 1 (length reported))
    (check-equal? '(browse-url "not a browse-url item")
                  (list (condition-who (car reported)) (condition-message (car reported))))))

(test "pages load the plugin's script, which opens the tab"
  (check-equal? "browse-url/browse-url.js" (tables:ref web:scripts 'browse-url #f)))

(test "an http or https address's host is the browser's: ASCII, lower case, its IPv4 address in decimal, its IPv6 address in brackets"
  (check-equal? '("xn--pypal-4ve.com" "evil.example" "paypal.com" "127.0.0.1" "[::1]" "a.example.")
    (map browse-url:url-host
         '("https://P\x430;ypal.com/" "https://paypal.com@evil.example/" "https://paypal.com\\@evil.example" "http://0x7f.1/"
           "http://[::1]:7339/" "HTTPS://A.EXAMPLE./"))))

(test "an address that is not http or https, or does not parse, or is not a string, has no host"
  (check-equal? '(#f #f #f #f #f #f)
    (map browse-url:url-host '("mailto:j@example.org" "https://" "http://a b/" "ftp://x.example/f" "//a.example/" tuna))))

(define notes (buffers:make "notes" "See https://tuna.example/a_(b), (or mailto:jay@example.org). http: alone"))

(define (url-at offset) (text-at notes offset))

(test "the address at a position, or just after it, is found; punctuation after it and a bracket opened before it are not part of it"
  (check-equal? '(#f "https://tuna.example/a_(b)" "https://tuna.example/a_(b)" "https://tuna.example/a_(b)"
                  "https://tuna.example/a_(b)" "mailto:jay@example.org" "mailto:jay@example.org" #f #f)
                (map url-at '(0 4 10 29 30 36 58 60 71)))
  (let ([aside (buffers:make "aside" "(see https://tuna.example/a)")])
    (check-equal? "https://tuna.example/a"
      (let-values ([(start end) (browse-url:url-at aside 10)])
        (document:text (buffers:document aside) start end)))))

(test "www. and ftp: text is no address"
  (let ([other (buffers:make "other" "www.foo.com ftp://x.example/f")])
    (check-equal? '((#f #f) (#f #f))
      (map (lambda (at) (call-with-values (lambda () (browse-url:url-at other at)) list)) '(4 16)))))

(test "an address of a scheme a handler takes is found, but not that scheme alone"
  (let ([page (buffers:make "page" "see man:ls(1) here, man: alone")])
    (check-equal? '(#f #f) (list (text-at page 9) (text-at page 21)))
    (with-handler "man" ignore (lambda () (check-equal? '("man:ls(1)" #f) (list (text-at page 9) (text-at page 21)))))))

(test "a scheme starts an address only at the start of a word"
  (let ([page (buffers:make "words" "xhttps://a.example hotel:5 a.https://b.example")])
    (with-handler "tel" ignore
      (lambda () (check-equal? '(#f #f "https://b.example") (map (lambda (offset) (text-at page offset)) '(10 25 40)))))))

(test "an address at point that a browser cannot parse is not found"
  (let ([page (buffers:make "broken" "see https://[::1 and http://user@/x")])
    (check-equal? '(#f #f) (map (lambda (offset) (text-at page offset)) '(10 30)))))

(test "a long word of dotted parts ending in a scheme-like colon holds no address"
  (let ([page (buffers:make "dots" (string-append (apply string-append (make-list 20000 "a.")) "b:x"))])
    (check-equal? #f (text-at page 40001))))

(test "browse-url:url-at checks its arguments"
  (check-raises (lambda (c) (and (who-condition? c) (eq? 'browse-url:url-at (condition-who c)))) (browse-url:url-at 'notes 0))
  (check-raises (lambda (c) (and (who-condition? c) (eq? 'browse-url:url-at (condition-who c)))) (browse-url:url-at notes 1000)))
