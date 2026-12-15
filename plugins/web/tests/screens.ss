(import (tuna) (test) (test-runner) (web) (haml) (json) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define p (web-test/http:page))

(test "a client is connected while its stream is open"
  (check-equal? '() (web:clients))
  (web-test/http:connect! p)
  (check-equal? 1 (length (web:clients))))

(define c (car (web:clients)))

(define (next) (web-test/http:next p))

(define (nothing-sent?) (eq? 'timeout (web-test/http:next p 0.2)))

(test "a screen goes to the page as given, and a screen whose bytes equal the last one given does not"
  (web:send-screen! c (haml (:p "one")) "Tuna")
  (check-equal? '(screen 1 0 ((p "one"))) (next))
  (web:send-screen! c (string->utf8 "<p>one</p>") "Tuna")
  (check (nothing-sent?)))

(test "one screen is in flight: one given meanwhile waits, replacing any already waiting, and goes when the page confirms"
  (web:send-screen! c (haml (:p "two")) "Tuna")
  (web:send-screen! c (haml (:p "three")) "Tuna")
  (check (nothing-sent?))
  (check-equal? 204 (web-test/http:confirm! p 1))
  (check-equal? '(screen 2 0 ((p "three"))) (next)))

(test "a confirmation of another screen than the one in flight lets nothing go"
  (check-equal? 204 (web-test/http:confirm! p 1))
  (web:send-screen! c (haml (:p "four")) "Tuna")
  (check (nothing-sent?)))

;; The rule is about time: a page that has not confirmed within a second
;; is sent the next screen anyway, the one waiting when the second ends,
;; or one given after it at once.
(test "a screen waiting behind one in flight goes a second after that one was sent, and one given later than that goes at once"
  (check-equal? '(screen 3 0 ((p "four"))) (next))
  (timers:sleep 1.1)
  (web:send-screen! c (haml (:p "five")) "Tuna")
  (check-equal? '(screen 4 0 ((p "five"))) (next)))

(test "screens given one after another are numbered in turn"
  (web-test/http:confirm! p 4)
  (web:send-screen! c (haml (:p "six")) "Tuna")
  (web:send-screen! c (haml (:p "seven")) "Tuna")
  (check-equal? '(screen 5 0 ((p "six"))) (next))
  (check (nothing-sent?))
  (web-test/http:confirm! p 5)
  (check-equal? '(screen 6 0 ((p "seven"))) (next))
  (web-test/http:confirm! p 6))

(test "a screen records the last item of its client that ran before it"
  (tables:set! web:input-handlers "draw" (lambda (client item) (web:send-screen! client (haml (:p "drawn")) "Tuna")))
  (tables:set! web:input-handlers "noop" (lambda (client item) (void)))
  (check-equal? 204 (web-test/http:send-numbered! p 2 '(("type" . "draw"))))
  (check-equal? 204 (web-test/http:send-numbered! p 1 '(("type" . "noop"))))
  (check-equal? '(screen 7 2 ((p "drawn"))) (next))
  (web-test/http:confirm! p 7)
  (tables:remove! web:input-handlers "draw")
  (tables:remove! web:input-handlers "noop"))

(test "web:send-screen! and web:call-page! check their arguments; an action's name is 1 to 64 letters and digits, the first a letter"
  (check-raises (test-runner:raised-with 'web:send-screen! "not a client") (web:send-screen! 'nobody (haml (:p "x")) "Tuna"))
  (check-raises (test-runner:raised-with 'web:send-screen! "not html or a bytevector") (web:send-screen! c "<p>x</p>" "Tuna"))
  (check-raises (test-runner:raised-with 'web:call-page! "not a client") (web:call-page! 'nobody "tunaCopy" 1))
  (for-each
    (lambda (name)
      (check-raises (test-runner:raised-with 'web:call-page! "not 1 to 64 letters and digits, the first a letter") (web:call-page! c name 1)))
    (list "copy text" "" (make-string 65 #\a) "tuna-copy" "2copy" 'tunaCopy))
  (check-raises (test-runner:raised-with 'web:call-page! "(json) cannot write it") (web:call-page! c "tunaCopy" car))
  (check (nothing-sent?)))

(test "a screen larger than the stream can hold is not sent and is reported, and the page keeps its last"
  (let ([reported (test-runner:reports-during
                    (lambda () (web:send-screen! c (make-bytevector (* 5 1024 1024) (char->integer #\x)) "Tuna") (test-runner:wait-for-batch))
                    1)])
    (check-equal? 1 (length reported))
    (check (warning? (car reported)))
    (check-equal? "a screen of ~a bytes is larger than the stream's limit of ~a, so page ~a keeps the last" (condition-message (car reported))))
  (check (nothing-sent?)))

(define (x-screen mebibytes) (make-bytevector (* mebibytes 1024 1024) (char->integer #\x)))

;; The rule is about time too: the second screen would go at once were
;; the first sent under a second before.
(test "a screen waits for the page to confirm the last while the screens it has not confirmed and the new one would pass what the stream holds"
  (web:send-screen! c (x-screen 3) "Tuna")
  (check-equal? '(screen 8 2) (list-head (next) 3))
  (timers:sleep 1.1)
  (web:send-screen! c (x-screen 2) "Tuna")
  (check (nothing-sent?))
  (web-test/http:confirm! p 8)
  (check-equal? '(screen 9 2) (list-head (next) 3))
  (web-test/http:confirm! p 9))

(test "a question to the page goes after the screen of its batch, and the page's answer, on its own route, resumes the asking task"
  (let ([asker (spawn-task (lambda (restore) (web:ask-page c "size" 5)))])
    (test-runner:wait-for-batch)
    (web:send-screen! c (haml (:p "asked")) "Tuna")
    (check-equal? '((screen 10 2 ((p "asked"))) (script "tuna.ask(1, \"size\", 5)")) (web-test/http:take p 2))
    (check-equal? 204
      (web-test/http:status
        (web-test/http:post "/answer" '()
          (format "{\"client\":\"~a\",\"id\":1,\"value\":{\"rows\":24}}" (web-test/http:id p)))))
    (test-runner:wait-until (lambda () (eq? 'done (task-state asker))))
    (check-equal? '(returned ((("rows" . 24)))) (let-values ([(how detail) (join-task asker)]) (list how detail))))
  (web-test/http:confirm! p 10))

(define (call-element n action json)
  `(div (\x40; (id ,(format "tuna-call-~a" n)) (hidden "")
               (data-init ,(format "@~a(JSON.parse(el.textContent)); @tunaReport({type: 'ran', call: ~a})" action n)))
        ,json))

;; Tuna learns that a stream has closed when it next writes to it, and it
;; writes a title it has not sent at once; the screen is the one the page
;; has, so no screen is sent.
(define (written-until-closed! shown)
  (let ([n 0])
    (test-runner:wait-until
      (lambda ()
        (set! n (+ n 1))
        (web:send-screen! c shown (format "Closed? ~a" n))
        (null? (web:clients))))))

(test "a client whose stream has closed is not connected, is sent no screen, and its questions are answered #f"
  (web-test/http:close! p)
  (written-until-closed! (haml (:p "asked")))
  (web:send-screen! c (haml (:p "unseen")) "Tuna")
  (web:call-page! c "tunaCopy" "unseen")
  (web:call-page! c "tunaOpen" "https://tuna.example/")
  (check-equal? #f (web:ask-page c "size" 1))
  (check-equal? '() (web:clients)))

(define (drawing ended)
  (ended)
  (for-each (lambda (client) (web:send-screen! client (haml (:p "drawn")) "Tuna")) (web:clients)))

(test "when a client's stream opens again, the next screen and title are sent though unchanged, and a batch ends, so a display that draws after each batch sends them"
  (advice-add! batch-ended drawing)
  (let ([title (web-test/http:connect-and-next! p)])
    (check-equal? '(patch #f #f) (list-head title 3))
    (check-equal? '("Tuna") (map web-test/http:element-text (web-test/http:elements-named (cadddr title) 'title))))
  (check-equal? `(screen 11 2 ((p "drawn") ,(call-element 1 "tunaCopy" "\"unseen\"")
                                ,(call-element 2 "tunaOpen" "\"https://tuna.example/\"")))
                (next))
  (check (nothing-sent?))
  (advice-remove! batch-ended drawing))

(test "a call the page says it ran is drawn no more: not in the next screen, nor in the screen its stream is sent when it opens again"
  (web-test/http:confirm! p 11)
  (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 2))))
  (web:send-screen! c (haml (:p "drawn")) "Tuna")
  (check-equal? '(screen 12 2 ((p "drawn"))) (next))
  (web-test/http:confirm! p 12)
  (web-test/http:close! p)
  (written-until-closed! (haml (:p "drawn")))
  (advice-add! batch-ended drawing)
  (web-test/http:connect-and-next! p)
  (check-equal? '(screen 13 2 ((p "drawn"))) (next))
  (advice-remove! batch-ended drawing)
  (web-test/http:confirm! p 13))

(test "a call goes in the next screen given, after the screens already given, and a call alone makes that screen go"
  (web:send-screen! c (haml (:p "six")) "Tuna")
  (web:send-screen! c (haml (:p "seven")) "Tuna")
  (web:call-page! c "tunaCopy" "text")
  (check-equal? '(screen 14 2 ((p "six"))) (next))
  (check (nothing-sent?))
  (web-test/http:confirm! p 14)
  (check-equal? '(screen 15 2 ((p "seven"))) (next))
  (web-test/http:confirm! p 15)
  (web:send-screen! c (haml (:p "seven")) "Tuna")
  (check-equal? `(screen 16 2 ((p "seven") ,(call-element 3 "tunaCopy" "\"text\""))) (next))
  (web-test/http:confirm! p 16))

(test "a call is drawn in every screen until the page says it ran, with a call made after it, and a name of 64 letters is an action's name"
  (let ([name (make-string 64 #\a)])
    (web:call-page! c name 1)
    (web:send-screen! c (haml (:p "eight")) "Tuna")
    (check-equal? `(screen 17 2 ((p "eight") ,(call-element 3 "tunaCopy" "\"text\"") ,(call-element 4 name "1"))) (next))
    (web-test/http:confirm! p 17)
    (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 3))))
    (web:send-screen! c (haml (:p "eight")) "Tuna")
    (check-equal? `(screen 18 2 ((p "eight") ,(call-element 4 name "1"))) (next))
    (web-test/http:confirm! p 18)
    (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 4))))
    (web:send-screen! c (haml (:p "eight")) "Tuna")
    (check-equal? '(screen 19 2 ((p "eight"))) (next))
    (web-test/http:confirm! p 19)))

(test "a call's value goes as JSON in the element's text, so no value can end the element or make markup of its own"
  (let ([value '(("a" . "</script>") ("b" . #(1 2.5 #t null)) ("c" . "</div><b class=\"x\">'&amp;'</b>") ("d" . "<!-- -->"))])
    (web:call-page! c "tunaShow" value)
    (web:send-screen! c (haml (:p "nine")) "Tuna")
    (let ([screen (next)])
      (check-equal? '(screen 20 2) (list-head screen 3))
      (check-equal? 2 (length (cadddr screen)))
      (let ([call (cadr (cadddr screen))])
        (check-equal? (call-element 5 "tunaShow" (cadr (cdr call))) call)
        (check-equal? value (string->json (cadr (cdr call))))))
    (web-test/http:confirm! p 20)
    (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 5))))))

(test "a call the page was drawn and did not say it ran is drawn again as the same element when its stream opens again, so the page does not run it twice"
  (web:call-page! c "tunaCopy" "kept")
  (web:send-screen! c (haml (:p "drawn")) "Tuna")
  (check-equal? `(screen 21 2 ((p "drawn") ,(call-element 6 "tunaCopy" "\"kept\""))) (next))
  (web-test/http:confirm! p 21)
  (web-test/http:close! p)
  (written-until-closed! (haml (:p "drawn")))
  (advice-add! batch-ended drawing)
  (web-test/http:connect-and-next! p)
  (check-equal? `(screen 22 2 ((p "drawn") ,(call-element 6 "tunaCopy" "\"kept\""))) (next))
  (advice-remove! batch-ended drawing)
  (web-test/http:confirm! p 22)
  (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 6)))))

(test "a call that cannot fit in a screen with its content is not drawn and is reported once, by its action and size, and later screens and calls go"
  (let ([reported
          (test-runner:reports-during
            (lambda ()
              (web:call-page! c "tunaCopy" (make-string (* 4 1024 1024) #\a))
              (web:send-screen! c (haml (:p "ten")) "Tuna")
              (check-equal? '(screen 23 2 ((p "ten"))) (next))
              (web-test/http:confirm! p 23)
              (web:call-page! c "tunaCopy" "small")
              (web:send-screen! c (haml (:p "eleven")) "Tuna")
              (check-equal? `(screen 24 2 ((p "eleven") ,(call-element 8 "tunaCopy" "\"small\""))) (next))
              (web-test/http:confirm! p 24)
              (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 8))))
              (test-runner:wait-for-batch))
            1)])
    (check-equal? 1 (length reported))
    (check (warning? (car reported)))
    (check-equal? "a call to ~a of ~a bytes cannot go in a screen to page ~a under the stream's limit of ~a, so it is not made"
                  (condition-message (car reported)))
    (check-equal? "tunaCopy" (car (condition-irritants (car reported))))
    (check (> (cadr (condition-irritants (car reported))) (* 4 1024 1024)))))

(test "a call that fits in a screen with its content, just under the stream's limit, is drawn"
  (let ([value (make-string (- (* 4 1024 1024) 4096) #\a)])
    (web:call-page! c "tunaCopy" value)
    (web:send-screen! c (haml (:p "twelve")) "Tuna")
    (let ([screen (next)])
      (check-equal? '(screen 25 2) (list-head screen 3))
      (check-equal? 2 (length (cadddr screen)))
      (check (equal? (call-element 9 "tunaCopy" (string-append "\"" value "\"")) (cadr (cadddr screen)))))
    (web-test/http:confirm! p 25)
    (check-equal? 204 (web-test/http:send-report! p '(("type" . "ran") ("call" . 9))))))

(test "a call that would fit in a screen alone but not beside its content is not drawn, is reported, and the content goes"
  (let ([reported
          (test-runner:reports-during
            (lambda ()
              (web:call-page! c "tunaCopy" (make-string (* 7 512 1024) #\a))
              (web:send-screen! c (x-screen 1) "Tuna")
              (let ([screen (next)])
                (check-equal? '(screen 26 2) (list-head screen 3))
                (check (equal? (list (utf8->string (x-screen 1))) (cadddr screen))))
              (web-test/http:confirm! p 26))
            1)])
    (check-equal? '("tunaCopy") (map (lambda (r) (car (condition-irritants r))) reported))))
