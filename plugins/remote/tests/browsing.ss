#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (tables) (jobs) (files) (buffers) (views) (layout) (minibuffer) (completion) (file-picker) (dired) (remote) (remote-test)
        (minibuffer-test reading) (completion-test picking))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(define home (getenv "HOME"))
(define (path name) (string-append "/ssh:box:" remote-test:box "/" name))

(mkdir (string-append home "/.ssh"))
(remote-test:write-text! (string-append home "/.ssh/config")
  "Host box build-1 *.example.org !no\n  HostName 10.0.0.1\n# Host commented\nhost=equals # Host after\nHost Box?\nMatch host matched\n\tHOST\ttabbed box\n")
(mkdir (string-append remote-test:box "/src"))
(mkdir (string-append remote-test:box "/src/lib"))
(remote-test:write-text! (string-append remote-test:box "/src/a name.txt") "one\n")

(define (choices) (completion-test/picking:choices))
(define (sorted-choices) (list-sort string<? (choices)))
(define (shown-buffer) (views:buffer (layout:selected-view)))
(define (retype! text) (test-user:press! "C-a C-k") (test-user:type! text))

(define (input-shown) (test-user:settle) (map test-user:element-text (test-user:elements (test-user:screen) "minibuffer-input")))

(define (start!) (minibuffer-test/reading:start! (lambda () (file-picker:read-file-name "File: " "~/"))))

(define question "Log in to box, and put Tuna's remote server there? ")

(test "after /ssh: the prompt offers the plain names of ssh's configuration, and typing logs in nowhere and asks nothing"
  (let ([r (start!)])
    (retype! "/ssh:")
    (check-equal? '("box:/" "build-1:/" "equals:/" "tabbed:/") (sorted-choices))
    (test-user:type! "box")
    (check-equal? '("box:/") (choices))
    (test-user:press! "TAB")
    (check-equal? '("/ssh:box:/ [TAB logs in to box]") (input-shown))
    (test-user:type! "src/li")
    (check-equal? '() (choices))
    (check-equal? '(0 ()) (list (remote-test:logins) (remote-test:take-asked!)))
    (minibuffer-test/reading:quit! r)))

;; The question as a prompt of its own, over the one that reads the name.
(define asking-reader (ask:yes-or-no-reader))
(options:set! ask:yes-or-no-reader minibuffer:ask-yes-or-no)

(define (asked?) (string=? (string-append question "(yes or no) ") (minibuffer:prompt-question (minibuffer:current-prompt))))
(define (answer-question! text)
  (test-runner:wait-until asked?)
  (check-equal? "" (minibuffer-test/reading:input))
  (test-user:type! text)
  (test-user:press! "RET"))

(test "TAB asks; a no leaves the prompt as it was and typing asks nothing, C-g too, and after a yes the prompt has its text and lists"
  (let* ([r (start!)] [typed (path "src/")] [hint " [TAB logs in to box]"])
    (retype! typed)
    (test-user:press! "TAB")
    (answer-question! "no")
    (check-equal? (list (string-append typed hint)) (input-shown))
    (test-user:type! "lib/")
    (test-user:settle)
    (check-equal? (list (string-append typed "lib/" hint)) (input-shown))
    (test-user:press! "TAB")
    (test-runner:wait-until asked?)
    (test-user:press! "C-g")
    (test-user:press! "DEL DEL DEL DEL")
    (check-equal? (list (string-append typed hint)) (input-shown))
    (check-equal? 0 (remote-test:logins))
    (test-user:press! "TAB")
    (answer-question! "yes")
    (test-user:settle)
    (check-equal? (list typed '("a name.txt" "lib/")) (list (minibuffer-test/reading:input) (sorted-choices)))
    (check-equal? (list typed) (input-shown))
    (check-equal? 1 (remote-test:logins))
    (test-user:type! "li")
    (check-equal? '("lib/") (choices))
    (test-user:press! "TAB")
    (check-equal? (path "src/lib/") (minibuffer-test/reading:input))
    (minibuffer-test/reading:quit! r)))

(test "a computer said yes to is listed as its path is typed, from the colon after its name"
  (let ([r (start!)])
    (retype! "/ssh:box:")
    (check (member "/tmp/" (choices)))
    (check-equal? #f (jobs:computer-state "/ssh:box:/"))
    (minibuffer-test/reading:quit! r)))

(options:set! ask:yes-or-no-reader asking-reader)

(test "a folder there opens in dired by the real link, and RET there opens a file"
  (layout:switch-to-buffer (files:visit (path "src")))
  (check-equal? (list (path "src/") '("a name.txt" "lib"))
    (list (dired:folder (shown-buffer)) (map (lambda (e) (path-last (dired:entry-path e))) (dired:entries (shown-buffer)))))
  (check-compare eq? (shown-buffer) (files:visit (path "src")))
  (dired:find-file (dired:entry-path (car (dired:entries (shown-buffer)))))
  (check-equal? (path "src/a name.txt") (files:path (shown-buffer))))

(test "while the computer is away the prompt says so, C-g leaves it, and folders are listed again when it is back"
  (define waiting-text (string-append (path "") " [box waiting]"))
  (remote-test:ssh-first! "sleep 3")
  (test-runner:reports-during
    (lambda ()
      (let ([r (start!)])
        (remote-test:kill-server!)
        (retype! (path ""))
        (test-runner:wait-until (lambda () (member waiting-text (input-shown))))
        (check-equal? 'cancelled (minibuffer-test/reading:quit! r)))
      (test-runner:wait-until (lambda () (not (jobs:computer-state (path "")))))
      (let ([r (start!)])
        (retype! (path "src/"))
        (check-equal? '("a name.txt" "lib/") (sorted-choices))
        (check-equal? #f (exists (lambda (text) (string=? (string-append (path "src/") " [box waiting]") text)) (input-shown)))
        (minibuffer-test/reading:quit! r)))))

(test "a whole path to a new computer typed in one go reaches the prompt letter for letter, and RET asks once and opens the file"
  (let ([typed (string-append "/ssh:new:" remote-test:box "/src/a name.txt")] [before (remote-test:logins)])
    (remote-test:ssh-first! ":")
    (options:set! ask:yes-or-no-reader minibuffer:ask-yes-or-no)
    (test-user:press! "C-x C-f")
    (retype! typed)
    (check-equal? (list (string-append typed " [TAB logs in to new]")) (input-shown))
    (check-equal? before (remote-test:logins))
    (test-user:press! "RET")
    (test-runner:wait-until minibuffer:current-prompt)
    (check-equal? "Log in to new, and put Tuna's remote server there? (yes or no) " (minibuffer:prompt-question (minibuffer:current-prompt)))
    (test-user:type! "yes")
    (test-user:press! "RET")
    (check-equal? #f (minibuffer:current-prompt))
    (test-runner:wait-until (lambda () (or (minibuffer:current-prompt) (equal? typed (files:path (shown-buffer))))))
    (check-equal? (list #f (+ before 1)) (list (minibuffer:current-prompt) (remote-test:logins)))
    (options:set! ask:yes-or-no-reader asking-reader)))

(test "a computer logged in to is offered though no configuration names it"
  (delete-file (string-append home "/.ssh/config"))
  (let ([r (start!)])
    (retype! "/ssh:")
    (check-equal? '("box:/" "new:/") (sorted-choices))
    (minibuffer-test/reading:quit! r)))

(test "a no at RET is asked about again at the next RET"
  (remote-test:answer! (lambda () #f))
  (remote-test:take-asked!)
  (for-each
    (lambda (i)
      (let ([r (start!)])
        (retype! "/ssh:other:/a/b/")
        (test-user:press! "RET")
        (check-equal? "/ssh:other:/a/b/" (minibuffer-test/reading:result r))
        (check-equal? 1 (length (remote-test:take-asked!)))))
    '(1 2)))

(test "a computer that refuses the login is said in the prompt to have refused"
  (remote-test:answer! (lambda () #t))
  (remote-test:ssh-first! "echo 'me@shut: Permission denied (publickey).' >&2; exit 255")
  (test-runner:reports-during
    (lambda ()
      (let ([r (start!)])
        (retype! "/ssh:shut:/")
        (test-user:press! "TAB")
        (test-runner:wait-until (lambda () (jobs:computer-state "/ssh:shut:/")))
        (check-equal? '() (choices))
        (check-equal? '("/ssh:shut:/ [shut refused]") (input-shown))
        (minibuffer-test/reading:quit! r)))))
