#!tuna
(import (tuna) (test) (test-runner) (web) (tables) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(define (write-file! path text)
  (call-with-output-file (home-file path) (lambda (p) (put-string p text)) 'replace))

(mkdir (home-file "lib/pictures"))
(mkdir (home-file "lib/pictures/flags"))
(write-file! "lib/pictures/cat.svg" "<svg>cat</svg>")
(write-file! "lib/pictures/flags/red flag.svg" "<svg>red</svg>")
(write-file! "lib/secret.txt" "secret")
(write-file! "lib/logo.png" "PNG")
(write-file! "lib/painter.sls"
  "#!tuna\n(plugin painter)\n(import (web) (tables))\n\n(tables:set! web:files 'painter-pictures \"pictures\")\n(tables:set! web:files 'painter-logo \"logo.png\")\n")
(write-file! "notes.txt" "notes")
(system (format "ln -s ~a ~a" (home-file "lib/secret.txt") (home-file "lib/pictures/linked.txt")))

(load-module! '(painter))
(test-runner:wait-for-batch)

(define (file url)
  (let ([r (web-test/http:get url)])
    (list (web-test/http:status r) (web-test/http:header r "content-type") (web-test/http:body r))))

(define (status url) (web-test/http:status (web-test/http:get url)))

(define (raised-message thunk)
  (guard (c [(assertion-violation? c) (condition-message c)]) (thunk) #f))

(test "a module's entry names a folder beside the module, and web:file-url gives the URL of a file inside it"
  (check-equal? '(200 "image/svg+xml" "<svg>cat</svg>") (file (web:file-url 'painter-pictures "cat.svg")))
  (check-equal? '(200 "image/svg+xml" "<svg>red</svg>") (file (web:file-url 'painter-pictures "flags/red flag.svg"))))

(test "web:file-path gives the same file on disk"
  (check-equal? (home-file "lib/pictures/cat.svg") (web:file-path 'painter-pictures "cat.svg"))
  (check-equal? (home-file "lib/pictures") (web:file-path 'painter-pictures)))

(test "an entry may name one file, which its URL serves"
  (check-equal? '(200 "image/png" "PNG") (file (web:file-url 'painter-logo)))
  (check-equal? (home-file "lib/logo.png") (web:file-path 'painter-logo)))

(test "nothing outside the entry is served under its URL, a sibling of its folder included"
  (let* ([url (web:file-url 'painter-pictures "cat.svg")]
         [prefix (substring url 0 (- (string-length url) (string-length "pictures/cat.svg")))])
    (check-equal? '(404 404 404 404 404)
      (map status (list (string-append prefix "secret.txt") (string-append prefix "pictures/../secret.txt")
                        (string-append prefix "pictures/%2e%2e/secret.txt") (string-append prefix "logo.png")
                        (string-append prefix "pictures"))))))

(test "a symlink inside the entry is followed, since what the folder holds is its plugin's choice"
  (check-equal? '(200 "text/plain; charset=utf-8" "secret") (file (web:file-url 'painter-pictures "linked.txt"))))

(test "web:file-url and web:file-path refuse a path that leaves the entry's folder"
  (check-equal? '("not a relative path that stays inside its folder" "not a relative path that stays inside its folder"
                  "not a relative path that stays inside its folder")
    (list (raised-message (lambda () (web:file-url 'painter-pictures "../secret.txt")))
          (raised-message (lambda () (web:file-url 'painter-pictures "/etc/passwd")))
          (raised-message (lambda () (web:file-path 'painter-pictures "flags/../../secret.txt"))))))

(test "an entry that leaves its owner's folder is reported, left out, and has no URL"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (tables:set! web:files 'outside "../secret.txt")
                      (tables:set! web:files 'absolute (home-file "lib/secret.txt"))
                      (test-runner:wait-for-batch)))])
    (check-equal? '((web:files "~s is not a path inside its plugin's folder" ("../secret.txt")))
                  (map (lambda (c) (list (condition-who c) (condition-message c) (condition-irritants c))) (list-head reported 1)))
    (check-equal? 2 (length reported))
    (check (for-all warning? reported)))
  (check-equal? "no path inside its plugin's folder is in web:files under the name"
                (raised-message (lambda () (web:file-url 'outside))))
  (check-equal? "no path inside its plugin's folder is in web:files under the name"
                (raised-message (lambda () (web:file-url 'absolute)))))

(test "the configuration's entries are relative to the configuration folder"
  (tables:set! web:files 'notes "notes.txt")
  (check-equal? '(200 "text/plain; charset=utf-8" "notes") (file (web:file-url 'notes))))

(test "a removed entry is no longer served"
  (let ([url (web:file-url 'notes)])
    (tables:remove! web:files 'notes)
    (test-runner:wait-for-batch)
    (check-equal? 404 (status url))))
