#!tuna
(import (tuna) (test) (test-runner) (web) (options) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define script "<script>localStorage.ran = 1</script>")

(define (publish type name) (web:publish! (string->utf8 script) type name))

(define (status path . headers) (web-test/http:status (web-test/http:get path headers)))

(define (disposition type name)
  (web-test/http:header (web-test/http:get (publish type name)) "content-disposition"))

(define (refused message) (test-runner:raised-with 'web:publish! message))

(define refused-type (refused "not a media type without parameters, such as image/png"))

(test "published bytes are served as they are, under their type, with a header that forbids guessing another"
  (let ([r (web-test/http:get (publish "text/html" "a.html"))])
    (check-equal? (list 200 "text/html" "nosniff" "private, max-age=86400, immutable" script)
      (cons (web-test/http:status r)
            (append (map (lambda (name) (web-test/http:header r name)) '("content-type" "x-content-type-options" "cache-control"))
                    (list (web-test/http:body r)))))))

(test "PNG, JPEG, GIF, WebP and PDF, in any case, are shown in a tab, and every other type is saved"
  (check-equal? '("inline" "inline" "inline" "inline" "inline" "inline")
    (map (lambda (type) (disposition type #f))
         '("image/png" "image/jpeg" "image/gif" "image/webp" "application/pdf" "IMAGE/Png")))
  (check-equal? '()
    (remp (lambda (type) (equal? "attachment" (disposition type #f)))
          '("text/html" "TEXT/HTML" "image/svg+xml" "text/xml" "application/xml" "application/xhtml+xml" "application/rss+xml"
            "text/plain" "text/javascript" "text/css" "application/octet-stream" "multipart/x-mixed-replace" "message/rfc822"
            "image/x-icon" "image/pngx" "x/image" "*/*"))))

(test "a file's name goes into the header percent-encoded, so none ends the header or adds one"
  (check-equal? "inline; filename*=UTF-8''r%C3%A9sum%C3%A9%20%231.pdf" (disposition "application/pdf" "résumé #1.pdf"))
  (check-equal? "attachment; filename*=UTF-8''a%22%3B%20filename%3Db.html%0D%0Aset-cookie%3A%20a%3Db%00"
    (disposition "text/html" "a\"; filename=b.html\r\nset-cookie: a=b\x0;")))

(test "a type that is not two tokens and a slash is refused, one with a line break, a parameter or a blank included, and nothing is published"
  (for-each
    (lambda (type) (check-raises refused-type (publish type #f)))
    '("" "image" "/" "image/" "/png" "image/png/x" "image/png\r\nset-cookie: a=b" "image/png\n" "image/\rpng" "image/png\x0;"
      "text/html; charset=utf-8" "image/png " " image/png" "image png" "image/pn\xe9;" "image/\"png\"" "image/png,text/html"
      image/png #f)))

(test "bytes and the name are checked"
  (check-raises (refused "not a bytevector") (web:publish! "text" "text/plain" #f))
  (check-raises (refused "not a file name or #f") (web:publish! #vu8() "text/plain" 'a.txt))
  (check-raises (test-runner:raised-with 'web:withdraw! "not a string") (web:withdraw! #f)))

(test "a path ends in 128 random bits, another each time, also for the same bytes"
  (let ([paths (map (lambda (i) (publish "text/plain" "a.txt")) (iota 100))])
    (check (for-all (lambda (path)
                      (and (fx= (string-length path) (fx+ 11 32))
                           (string=? "/published/" (substring path 0 11))
                           (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))
                                    (string->list (substring path 11 43)))))
                    paths))
    (let ([seen (make-hashtable string-hash string=?)])
      (for-each (lambda (path) (hashtable-set! seen path #t)) paths)
      (check-equal? 100 (hashtable-size seen)))))

(test "a path never published, a part of one, more than one and the folder itself are a plain 404 that tells nothing of the rest"
  (let ([path (publish "text/plain" "a.txt")])
    (check-equal? 200 (status path))
    (for-each
      (lambda (path)
        (let ([r (web-test/http:get path)])
          (check-equal? '(404 "text/plain" #f "Not found\n")
            (list (web-test/http:status r) (web-test/http:header r "content-type")
                  (web-test/http:header r "content-disposition") (web-test/http:body r)))))
      (list "/published" "/published/" "/published/00000000000000000000000000000000"
            (substring path 0 42) (string-append path "0") (string-append path "/") (string-append path "/a.txt")
            (string-append "/files" path)))))

(test "a withdrawn path is a 404 and no other goes with it; withdrawing it again does nothing"
  (let ([gone (publish "image/png" "a.png")] [kept (publish "image/png" "b.png")])
    (check-equal? '(#t #t) (map web:published? (list gone kept)))
    (web:withdraw! gone)
    (web:withdraw! gone)
    (check-equal? '(404 200) (list (status gone) (status kept)))
    (check-equal? '(#f #t) (map web:published? (list gone kept)))))

(test "web:published? is #f for anything web:publish! did not return"
  (check-equal? '() (filter web:published? (list "/published/" "/published/00000000000000000000000000000000" "" #f 'a "https://a.example/"))))

(test "another thread publishes and withdraws"
  (let ([path #f])
    (test-runner:join (fork-task (lambda (restore) (set! path (publish "text/plain" #f)))))
    (check-equal? 200 (status path))
    (test-runner:join (fork-task (lambda (restore) (web:withdraw! path))))
    (check-equal? 404 (status path))))

(test "a page of another site, and a host that is not Tuna's, get 403 even with the path"
  (let ([path (publish "image/png" "a.png")])
    (check-equal? '(403 403) (list (status path '("origin" . "http://evil.example")) (status path '("host" . "evil.example"))))))

(test "through a proxy the path is served under the proxy's name, only with its secret"
  (let ([path (publish "image/png" "a.png")] [secret (string-append (getenv "HOME") "/proxy-secret")])
    (call-with-output-file secret (lambda (p) (put-string p "0123456789abcdef-secret")) 'replace)
    (chmod secret #o600)
    (options:set! web:hosts '("tuna.example.org") web:proxy-secret-file "~/proxy-secret")
    (test-runner:wait-for-batch)
    (web-test/http:from-address "127.0.0.2"
      (lambda ()
        (check-equal? '(200 403)
          (list (status path '("host" . "tuna.example.org") '("tuna-proxy-secret" . "0123456789abcdef-secret"))
                (status path '("host" . "tuna.example.org"))))))))
