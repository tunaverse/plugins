#!tuna
(import (tuna) (test) (files) (files paths) (files-test))

(define home (getenv "HOME"))

(test "files:abbreviated-path writes the home folder as ~, and leaves whole a name that only starts as the home folder's does"
  (check-equal? (list "~" "~/" "~/a/b.txt" (string-append home "x/a") "/etc/hosts")
    (map files:abbreviated-path
         (list home (string-append home "/") (string-append home "/a/b.txt") (string-append home "x/a") "/etc/hosts")))
  (check-raises assertion-violation? (files:abbreviated-path 'notes))
  (check-raises assertion-violation? (files:portable-path 'notes)))

(define (with-home folder thunk)
  (dynamic-wind (lambda () (putenv "HOME" folder)) thunk (lambda () (putenv "HOME" home))))

(define (round-trip path) (files:expanded-path (files:portable-path path)))

(define names '("a" "notes.txt" "~" "~x" "x~" "..." ".hidden" "with  spaces " "naïve ☕ 日本語" "e\x301;" "ssh:box:" "a\\b" "new\nline" "$HOME" "'\"" "%2F"))

(define (generated-path)
  (let ([folder (list-ref (list "" home (string-append home "yne") (path-parent home) (string-append home "/~x") (string-append "/ssh:box:" home) "/~")
                          (random 7))]
        [parts (map (lambda (i) (list-ref names (random (length names)))) (iota (random 5)))])
    (let ([path (string-append folder (apply string-append (map (lambda (part) (string-append "/" part)) parts)))])
      (cond
        [(member path '("" "/ssh:box:")) (string-append path "/")]
        [(= (random 2) 0) (string-append path "/")]
        [else path]))))

(test "files:expanded-path gives back every whole path files:portable-path was given, which starts with ~ in the home folder alone"
  (check-equal? '("~" "~/" "~/~x/a" "~/~" "/~x" "/ssh:box:/a" "/ssh:box:~/a")
    (map files:portable-path
         (list home (string-append home "/") (string-append home "/~x/a") (string-append home "/~") "/~x" "/ssh:box:/a" "/ssh:box:~/a")))
  (for-each
    (lambda (folder)
      (with-home folder
        (lambda ()
          (for-each
            (lambda (path)
              (check-equal? path (round-trip path))
              (check-equal? (and (not (string=? folder "/")) (files:renamed-path path home "") #t)
                            (char=? (string-ref (files:portable-path path) 0) #\~)))
            (append (list home (string-append home "yne/a") "/" "/~x/a")
                    (map (lambda (i) (generated-path)) (iota 1000)))))))
    (list home (string-append home "/") "/")))

(test "a path under home saved before home moved is read as one under the home there is"
  (let ([saved (files:portable-path (string-append home "/a/~x/b c.txt"))])
    (check-equal? "/elsewhere/me/a/~x/b c.txt" (with-home "/elsewhere/me" (lambda () (files:expanded-path saved))))))

(test "a home of / is left alone, as Emacs leaves it"
  (putenv "HOME" "/")
  (let ([abbreviated (files:abbreviated-path "/")])
    (putenv "HOME" home)
    (check-equal? "/" abbreviated)))

(test "a home reached through a symbolic link is written as ~ in a buffer's path and in the message of a job's failure"
  (let ([linked (string-append home "-link")])
    (files-test:symlink! home linked)
    (putenv "HOME" linked)
    (files-test:write-text! "~/notes.txt" "n\n")
    (let ([notes (files:visit "~/notes.txt")])
      (check-equal? (string-append home "/notes.txt") (files:path notes))
      (check-equal? '("~/notes.txt" "~/notes.txt" "~")
        (map files:abbreviated-path (list (files:path notes) (string-append linked "/notes.txt") linked)))
      (check-equal? '("~/notes.txt" "~/notes.txt" "~")
        (map files:portable-path (list (files:path notes) (string-append linked "/notes.txt") linked)))
      (check-equal? (list (files:path notes) (files:path notes) home)
        (map round-trip (list (files:path notes) (string-append linked "/notes.txt") linked))))
    (check-equal? (list (string-append home "/none") "failed for ~/none: no such file or directory")
      (guard (c [(i/o-filename-error? c) (list (i/o-error-filename c) (condition-message c))])
        (files:rename-file "~/none" "~/other")))
    (putenv "HOME" home)))

(define (by-link abbreviate path)
  (abbreviate (or (files:renamed-path path (string-append home "/data") (string-append home "/code")) path)))

(test "advice on files:abbreviated-path names other folders in every message, as Emacs's directory-abbrev-alist does"
  (files-test:folder! "~/data")
  (files-test:symlink! (files-test:expand "~/data") "~/code")
  (advice-add! files:abbreviated-path by-link)
  (check-equal? "~/code/tuna" (files:abbreviated-path (string-append home "/data/tuna")))
  (check-equal? "~/data/tuna" (files:portable-path (string-append home "/data/tuna")))
  (check-equal? "failed for ~/code/none: no such file or directory"
    (guard (c [(i/o-filename-error? c) (condition-message c)]) (files:rename-file "~/code/none" "~/code/other")))
  (advice-remove! files:abbreviated-path by-link))

(test "true-path makes a path absolute, from ~ too, and resolves the links in the folders that exist"
  (files-test:folder! "~/real")
  (files-test:symlink! (files-test:expand "~/real") "~/alias")
  (check-equal? (list (string-append home "/real/new.txt") home) (list (true-path "~/alias/new.txt") (true-path "~"))))

(test "files:expanded-path is as Emacs's expand-file-name: ~ from HOME, a relative path against a folder, . and .. removed without reading the disk, a final / kept"
  (check-equal? (list "/a/b/c" "/a/b/c/" "/a/b/d" "/a" "/x" "/a/c" "/a/b/c/" "/a/b/" "/a/b" home (string-append home "/x/"))
    (map (lambda (p) (files:expanded-path p "/a/b"))
         (list "c" "c/" "./c/../d" ".." "../../../x" "/a/b/../c" "/a/./b//c/" "" "." "~" "~/src/../x/")))
  (check-equal? (string-append (current-directory) "/x") (files:expanded-path "x"))
  (check-raises assertion-violation? (files:expanded-path "~root/x"))
  (check-raises assertion-violation? (files:expanded-path "x" "relative")))
