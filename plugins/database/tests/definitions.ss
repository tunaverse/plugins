#!tuna
(import (tuna) (test) (test-runner) (hooks) (only (host) host-path-owner-and-mode) (database definitions) (database passwords))

(define (read-url text)
  (guard (c [(error? c) (condition-message c)])
    (let-values ([(settings password) (database/definitions:read-url text)]) (list settings password))))

(test "a URL gives what psql reads in it, its password apart"
  (check-equal? '((("host" . "db.shop.example") ("user" . "app") ("dbname" . "shop") ("sslmode" . "verify-full")) #f)
    (read-url "postgresql://app@db.shop.example/shop?sslmode=verify-full"))
  (check-equal? '((("host" . "::1") ("port" . "5433") ("user" . "a@b") ("dbname" . "x/y")) "p:w d%")
    (read-url "postgres://a%40b:p%3Aw%20d%25@[::1]:5433/x%2Fy"))
  (check-equal? '((("host" . "a,b") ("port" . "1,2") ("dbname" . "d") ("target_session_attrs" . "read-write")) #f)
    (read-url "postgresql://a:1,b:2/d?target_session_attrs=read-write"))
  (check-equal? '((("dbname" . "d") ("host" . "/var/run/postgresql")) "s") (read-url "postgresql:///d?host=/var/run/postgresql&password=s"))
  (check-equal? '((("sslmode" . "require")) #f) (read-url "postgresql://?ssl=true"))
  (check-equal? "The URL does not begin with postgresql://" (read-url "mysql://x"))
  (check-equal? "The URL has something other than a port after a colon" (read-url "postgresql://h:99999/d"))
  ;; A password with a slash or a question mark in it is read as something
  ;; else, and is not to be in what is said of that.
  (check-equal? "The URL has something other than a port after a colon" (read-url "postgresql://me:hunter/two@host/db"))
  (check-equal? "The URL has an @ after a slash or a question mark. In a password write / as %2F and ? as %3F, and elsewhere @ as %40" (read-url "postgresql://me:123?Hunter=two@host/db"))
  (check-equal? "The URL has a % that two hexadecimal digits do not follow" (read-url "postgresql://u:%zz@h/d"))
  (check-equal? "The URL sets sslpassword, which cannot be kept with a connection" (read-url "postgresql://h/d?sslpassword=x")))

(define (shop . changes)
  (define (change name default) (cond [(assq name changes) => cdr] [else default]))
  (database/definitions:make (change 'name "shop") (change 'kind 'postgres) (change 'settings '(("host" . "localhost") ("dbname" . "shop")))
    (change 'reach 'direct) (change 'environment #f) (change 'password 'ask)))

(test "a definition is checked: no password in it, no option for ssh, a file by its whole path"
  (check (database/definitions:definition? (shop)))
  (for-each
    (lambda (changes) (check-raises assertion-violation? (apply shop changes)))
    '(((name . "")) ((name . "a/b")) ((name . " a")) ((kind . oracle)) ((settings . (("password" . "x")))) ((settings . (("host" . 5)))) ((reach . (ssh "-oProxyCommand=x")))
      ((reach . (ssh "a b"))) ((reach . (container "a;b"))) ((environment . live)) ((password . "secret"))
      ((kind . sqlite) (settings . (("path" . "shop.db")))) ((kind . sqlite) (settings . (("path" . "/shop.db"))) (reach . (ssh "x")))))
  (check-equal? '(#f "A connection needs a name" "A name cannot have a slash in it" "A name cannot begin or end with a space")
    (map database/definitions:name-problem '("shop live" "" "a/b" "x "))))

(test "definitions are kept, changed by name and removed, and each change is told"
  (let ([told 0])
    (hooks:add! database/definitions:changed (lambda () (set! told (+ told 1))))
    (database/definitions:put! (shop))
    (database/definitions:put! (shop '(name . "live") '(environment . production) '(reach ssh "bastion") '(password . kept)))
    (database/definitions:put! (shop '(environment . staging)))
    (check-equal? '(("shop" staging) ("live" production))
      (map (lambda (d) (list (database/definitions:name d) (database/definitions:environment d))) (database/definitions:all)))
    (check-equal? '(ssh "bastion") (database/definitions:reach (database/definitions:named "live")))
    (check-equal? "localhost" (database/definitions:setting (database/definitions:named "live") "host"))
    (database/definitions:remove! (database/definitions:named "shop"))
    (check-equal? '(#f 4) (list (database/definitions:named "shop") told))))

(test "a kept password goes with its definition, or once that keeps none"
  (define d (shop '(name . "keeper") '(password . kept)))
  (for-each
    (lambda (end!)
      (database/passwords:keep! "keeper" (database/definitions:identity d) "secret")
      (database/definitions:put! d)
      (check-equal? "secret" (database/passwords:kept "keeper" (database/definitions:identity d)))
      (end!)
      (check-equal? #f (database/passwords:kept "keeper" (database/definitions:identity d))))
    (list (lambda () (database/definitions:put! (shop '(name . "keeper")))) (lambda () (database/definitions:remove! d)))))

(define (permissions path) (fxand #o777 (cdr (host-path-owner-and-mode path))))

(test "a password kept is in a file only the user can read, under any name"
  (let ([folder (string-append (getenv "HOME") "/.local/share/tuna/database/passwords")])
    (for-each
      (lambda (name)
        (check-equal? #f (database/passwords:kept name '(direct ("host" . "é"))))
        (database/passwords:keep! name '(direct ("host" . "é")) "geheim é")
        (database/passwords:keep! name '(direct ("host" . "é")) (string-append "é \"" name))
        (check-equal? #f (database/passwords:kept name '((ssh "é") ("host" . "é"))))
        (check-equal? (string-append "é \"" name) (database/passwords:kept name '(direct ("host" . "é")))))
      '("shop" ".." "a b.c" "é" "%2E"))
    (check-equal? '(#o700 (#o600 #o600 #o600 #o600 #o600))
      (list (permissions folder) (map (lambda (name) (permissions (string-append folder "/" name))) (directory-list folder))))
    (for-each database/passwords:forget! '("shop" ".." "a b.c" "é" "%2E"))
    (check-equal? '() (directory-list folder))))

(test "definitions are there after a restart"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)]) (check-equal? '(0 "") (list status errors))))
      '("definitions/first.ss" "definitions/second.ss"))))

(test "a URL is shown without its password, wherever that stands, and as it is without one"
  (check-equal? '("postgresql://app@h/d" "postgresql://app@h/d?sslmode=require&connect_timeout=2" "postgres://h:5433/d" "postgresql://h/d" "postgresql://app@h" "nonsense")
    (map database/definitions:shown-url
      '("postgresql://app:se:cr@h/d" "postgresql://app@h/d?sslmode=require&password=x&connect_timeout=2" "postgres://h:5433/d?a=b" "postgresql://h/d?p%61ssword=x&sslpassword=y" "postgresql://app:@h" "nonsense"))))
