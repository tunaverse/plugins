#!tuna
(import (tuna) (test) (test-user) (test-runner) (completion) (chat) (chat conversation) (chat-test) (chat-test picking) (chat-test fake-talks)
        (chat-test fake-agents) (chat-test fake-workers) (projects) (projects-test trees) (timers))

(define project (string-append (getenv "HOME") "/src/tuna"))

(define (write-file! path text) (call-with-output-file (string-append project "/" path) (lambda (p) (put-string p text))))

(system (string-append "mkdir -p " project "/lib/deep " project "/.hidden && git init -q " project))

(for-each (lambda (f) (write-file! (car f) (cadr f)))
  '(("lib/a.txt" "one\n") ("lib/deep/b.txt" "b\n") ("README" "r\n") (".hidden/secret" "s\n") (".hidden/deep.txt" "d\n")
    (".gitignore" "*.log\n") ("lib/run.log" "l\n")))

(define chat (chat-test/fake-talks:start 'echo (string-append project "/")))

(chat/conversation:show! chat)

(define (clear!) (chat/conversation:set-prompt! chat ""))

(test "TAB in the prompt completes @ and a path from the files of the chat folder's project, as git lists them, and the folders holding them"
  (test-user:type! "see @")
  (test-user:press! "TAB")
  (check-equal? '("lib/" "README" ".hidden/" "lib/a.txt" "lib/deep/" ".gitignore" ".hidden/secret" "lib/deep/b.txt" ".hidden/deep.txt")
                (chat-test/picking:texts))
  (check-equal? (list completion:relative-file-category) (completion:session-categories (chat-test/picking:session)))
  (let ([s (chat-test/picking:session)])
    (test-user:type! "l/")
      (check-equal? '("lib/" "lib/a.txt" "lib/deep/" "lib/deep/b.txt") (chat-test/picking:texts))
    (test-user:type! "d")
      (check-equal? '("lib/deep/" "lib/deep/b.txt") (chat-test/picking:texts))
    (test-user:press! "TAB")
    (check-equal? "see @lib/deep/" (chat-test:prompt-text chat))
    (check (eq? s (chat-test/picking:session))))
  (test-user:type! "b")
  (test-runner:wait-until (lambda () (equal? '("lib/deep/b.txt") (chat-test/picking:texts))))
  (test-user:press! "TAB")
  (test-runner:wait-until (lambda () (not (chat-test/picking:session))))
  (check-equal? "see @lib/deep/b.txt" (chat-test:prompt-text chat))
  (clear!))

(test "C-g while the project is found lists none of its files"
  (let ([listed 0])
    (define (count next . arguments) (set! listed (+ listed 1)) (apply next arguments))
    (advice-add! projects:list-files count)
    (projects-test/trees:finding-slowly
      (lambda ()
        (test-user:type! "see @")
        (test-user:press! "TAB")
        (check (chat-test/picking:session))
        (test-user:press! "C-g")
        (timers:sleep .6)))
    (advice-remove! projects:list-files count)
    (check-equal? '(0 #f) (list listed (chat-test/picking:session)))
    (clear!)))

(test "an @ inside a word starts nothing"
  (test-user:type! "x@de")
  (test-user:press! "TAB")
  (check-equal? #f (chat-test/picking:session))
  (clear!))

(test "TAB completes / and a name at the prompt's start: the agent's commands with their descriptions, then what every chat has and the source has the clauses for; a sole one is put in"
  (test-user:type! "/")
  (test-user:press! "TAB")
  (check-equal? '(("/new" (shadow . "Goes on in a new session")) ("/copy" (shadow . "Copies the last reply")) ("/echo" (shadow . "Says it again"))
                  ("/fork" (shadow . "Goes on in a copy of the conversation before one of your messages")) ("/plain"))
    (chat-test/picking:rows))
  (test-user:press! "C-g")
  (clear!)
  (test-user:type! "/ec")
  (test-user:press! "TAB")
  (test-runner:wait-until (lambda () (not (chat-test/picking:session))))
  (check-equal? "/echo" (chat-test:prompt-text chat))
  (clear!))

(test "a source's settings and actions are offered by their slash names"
  (let ([worker (chat-test/fake-talks:start 'worker (string-append project "/"))])
    (chat/conversation:show! worker)
    (test-user:type! "/")
    (test-user:press! "TAB")
    (check-equal? '("/clone" "/commit" "/compact" "/copy" "/fork" "/model" "/name" "/new" "/plan" "/resume" "/review" "/wave")
      (list-sort string<? (chat-test/picking:texts)))
    (test-user:press! "C-g")
    (chat/conversation:set-prompt! worker "")
    (chat/conversation:show! chat)))

(test "a / after the prompt's start starts nothing"
  (test-user:type! "see /re")
  (test-user:press! "TAB")
  (check-equal? #f (chat-test/picking:session))
  (clear!))
