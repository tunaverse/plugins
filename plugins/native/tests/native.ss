(import (tuna) (test) (test-runner) (test-user) (web) (native) (hooks))

(define laptop (test-user:client))

(define phone (test-user:open-client))

(define open-url (native:ability open-url))

(define (told client)
  (map cdr (filter (lambda (call) (equal? "tunaTellApp" (car call))) (test-user:take-page-calls! client))))

(define (app system abilities buttons . more)
  (append (list (cons "type" "app") (cons "system" system) (cons "abilities" abilities) (cons "buttons" buttons)) more))

(define (answer! client message)
  (web:post-report! client (list (cons "type" "native") (cons "message" message)))
  (test-user:settle))

(define (space left right height) (list (cons "left" left) (cons "right" right) (cons "height" height)))

(define (known client)
  (let ([buttons (native:buttons client)])
    (list (native:system client) (native:can? client open-url)
          (and buttons (list (native:buttons-left buttons) (native:buttons-right buttons) (native:buttons-height buttons))))))

(test "a client in no app has no system, ability or buttons, and telling its app raises"
  (check-equal? '(#f #f #f) (known laptop))
  (check-raises (test-runner:raised-with 'native:tell! "the client's app does not take this")
    (native:tell! laptop open-url '(("url" . "https://tuna.example/")))))

(test "a page whose stream opens again is told to say hello again"
  (check-equal? '() (told phone))
  (web:client-connected phone)
  (check-equal? '((("type" . "hello"))) (told phone)))

(test "an app's answer says what its own client's app is and can do, and no other's"
  (answer! laptop (app "macos" '#("open-url") (space 78 0 32)))
  (check-equal? '(macos #t (78 0 32)) (known laptop))
  (check (native:buttons? (native:buttons laptop)))
  (check-equal? '(#f #f #f) (known phone))
  (native:tell! laptop open-url '(("url" . "https://tuna.example/")))
  (check-equal? '((("type" . "open-url") ("url" . "https://tuna.example/"))) (told laptop)))

(test "a later answer replaces the one before whole"
  (answer! laptop (app "macos" '#() 'null))
  (check-equal? '(macos #f #f) (known laptop)))

(test "an unknown system is none, and unknown abilities, fields and types of message change nothing and raise nothing"
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (answer! laptop (app "plan9" '#("menu" "open-url") (append (space 52 0 21.3) '(("shape" . "round"))) '("zoom" . 1.5)))
        (answer! laptop '(("type" . "menu-picked") ("system" . "macos"))))))
  (check-equal? '(#f #t (52 0 21.3)) (known laptop)))

(test "an answer of a wrong shape is reported and leaves what was known"
  (let ([wrong (list (app "macos" '#() (space -1 0 32)) (app "macos" '#() (space "78" 0 32)) (app "macos" '#() '(("left" . 78)))
                     (app "macos" '#(1) 'null) (app "macos" "open-url" 'null) (app 5 '#() 'null)
                     '(("type" . "app") ("system" . "macos") ("abilities" . #())) '(("system" . "macos")) "app")])
    (check-equal? (map (lambda (message) 'native) wrong)
      (map condition-who (test-runner:reports-during (lambda () (for-each (lambda (message) (answer! laptop message)) wrong)))))
    (check-equal? '(#f #t (52 0 21.3)) (known laptop))))

(define opened '())
(hooks:add! native:open-files
  (lambda (client paths) (set! opened (cons (list client (web:current-client) paths) opened))))

(define (open-files paths) (list (cons "type" "open-files") (cons "paths" paths)))

(test "files opened with an app are told with its client, and only once the app has said what it is"
  (answer! laptop (open-files '#("/a b/c.txt" "/--eval=x")))
  (check-equal? (list (list laptop laptop '("/a b/c.txt" "/--eval=x"))) opened)
  (let ([wrong (list (open-files '#("a.txt")) (open-files '#("~/a.txt")) (open-files '#(1)) (open-files "/a.txt") '(("type" . "open-files")))])
    (check-equal? (map (lambda (message) 'native) wrong)
      (map condition-who (test-runner:reports-during (lambda () (for-each (lambda (message) (answer! laptop message)) wrong))))))
  (check-equal? 1 (length (test-runner:reports-during (lambda () (answer! phone (open-files '#("/a.txt")))))))
  (check-equal? 1 (length opened)))

(test "the procedures refuse what is not a client, an ability or fields"
  (check-raises (test-runner:raised-with 'native:can? "not a client") (native:can? 'laptop open-url))
  (check-raises (test-runner:raised-with 'native:can? "not an ability") (native:can? laptop 'menu))
  (check-raises (test-runner:raised-with 'native:system "not a client") (native:system #f))
  (check-raises (test-runner:raised-with 'native:buttons "not a client") (native:buttons #f))
  (check-raises (test-runner:raised-with 'native:tell! "not an ability") (native:tell! laptop 'menu '()))
  (check-raises (test-runner:raised-with 'native:tell! "not an association list with string keys") (native:tell! laptop open-url '((url . "a")))))
