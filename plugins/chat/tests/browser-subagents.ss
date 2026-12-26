#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (agents) (views) (buffers) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled))

(define home (getenv "HOME"))

(define t (chat-test/fake-talks:start 'echo home))

(chat/conversation:show! t)

(define (sub title activity doing . below)
  (agents:facts [title title] [program "Sub"] [folder home] [activity activity] [doing doing] [subagents below]))

(define long "Review the parser and everything it reads for faults of every kind")

(chat-test/fake-talks:subagents! t
  (list (cons "w" (sub long (agents:activity working) "bash: cargo test --all-features --no-fail-fast"
                       (cons "c" (sub (string-append "Below: " long) (agents:activity working) "read"))))
        (cons "f" (agents:facts [title "Fix"] [program "Sub"] [folder home] [activity (agents:activity idle)]
                    [turn (agents:turn (agents:outcome failed) (current-time 'time-utc) "No network, and nothing answers at the address")]))))

(define child (chat-test/fake-talks:hidden 'echo home))

(chat-test/fake-talks:talk-items-set! child (list (vector 0 'reply "The child's answer")))

(chat-test/fake-talks:talk-views-set! t (lambda (keys) (and (equal? keys '("w")) child)))

(define (open-page width)
  (let ([page (test-browser:open (page-options [width width] [height 700]))])
    (test-browser:wait-for-applied page)
    page))

(define (boxes page selector)
  (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (right box) (+ (rectangle-x box) (rectangle-width box)))

(define (cut page selector)
  (views-test/settled:evaluate page (format "[...document.querySelectorAll('~a')].filter(e => e.scrollWidth > e.clientWidth).length" selector)))

(define narrow (open-page 320))

(define phone (open-page 390))

(define wide (open-page 1000))

(test "a subagent's row is one row at 320, 390 and 1000 px inside the chat's edge, its age never cut; with room, its title and what it does are cut, its state never"
  (for-each
    (lambda (page)
      (let ([rows (boxes page ".chat-subagent")] [chat-right (right (car (boxes page ".chat")))]
            [kept (boxes page ".chat-subagent-age")])
        (check-equal? 3 (length rows))
        ;; One line each, whatever its mark's height.
        (check (for-all (lambda (r) (< (rectangle-height r) 28)) rows))
        (check (for-all (lambda (x) (<= (right x) (+ chat-right 1))) (append rows kept)))
        (check (for-all (lambda (x) (> (rectangle-width x) 0)) kept))
        (check-equal? 0 (cut page ".chat-subagent-age"))))
    (list narrow phone wide))
  (check-equal? 0 (cut wide ".chat-subagent-state"))
  (check (> (cut phone ".chat-subagent-title, .chat-subagent-detail") 0)))

(test "a click on a row opens its subagent, and one on Back goes to its agent's chat"
  (test-browser:click! phone (car (test-browser:call (lambda () (page-query phone ".chat-subagent-title")))))
  (test-browser:wait-for-applied phone)
  (check-equal? "*echo subagent: Review the parser and everything it reads for faults of every kind*" (buffers:name (views:buffer (chat-test:view))))
  (test-browser:click! phone (car (test-browser:call (lambda () (page-query phone ".chat-parent-line .ui-button")))))
  (test-browser:wait-for-applied phone)
  (check (eq? (chat/conversation:buffer t) (views:buffer (chat-test:view)))))

(test "where there is little room a short title stays whole, and what is said of it gives way"
  (chat-test/fake-talks:subagents! t
    (list (cons "a" (sub "delegate" (agents:activity working) "bash" (cons "b" (sub "delegate below" (agents:activity working) #f))))))
  ;; As narrow as a 320 px page with a bar beside its view leaves.
  (let ([slim (open-page 250)])
    (check-equal? 0 (cut slim ".chat-subagent-title"))
    (check (for-all (lambda (x) (<= (right x) (+ (right (car (boxes slim ".chat"))) 1))) (boxes slim ".chat-subagent-age")))))

(test "a short title is whole beside however much is said of it"
  (chat-test/fake-talks:subagents! t
    (list (cons "a" (sub "count py files" (agents:activity working) (apply string-append (map (lambda (i) "sleep 25 && ls *.py; ") (iota 60)))))))
  (test-browser:wait-for-applied wide)
  (check-equal? '(0 1) (list (cut wide ".chat-subagent-title") (cut wide ".chat-subagent-detail"))))
