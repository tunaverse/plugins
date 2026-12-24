#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (ask) (buffers) (layout) (pi client) (chat) (chat conversation) (pi) (test-pi) (pi-test chat))

(define home (getenv "HOME"))

(define chat (pi-test/chat:shown-chat home))

(define f (pi-test/chat:fake chat))

(define ref pi-test/chat:ref)

(define (calls) (pi-test/chat:texts "chat-tool-call"))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0]) (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (until thunk)
  (test-runner:wait-until (lambda () (test-user:settle) (thunk)) (lambda () (list (calls) (pi-test/chat:prompt-text chat) (pi-test/chat:texts "chat-notice")))))

(define (run! text)
  (test-user:type! text)
  (test-user:press! "RET")
  (test-pi:take-held! f "bash"))

(define (output! text) (test-pi:say! f (test-pi:event "bash_execution_update" (cons "delta" text))))

(define (result output exit stopped?) (list (cons "output" output) (cons "exitCode" exit) (cons "cancelled" stopped?) '("truncated" . #f)))

(define (saved! id parent command . fields)
  (test-pi:append-entry! f (test-pi:entry id parent (append (list '("role" . "bashExecution") (cons "command" command)) fields))))

(define (requests type) (filter (lambda (r) (equal? type (ref r "type"))) (test-pi:requests f)))

(test-pi:hold! f "bash")

(test "!COMMAND runs in Pi's shell and not as a message: its output comes as it is written, and the entry Pi saves takes its place"
  (let ([r (run! "! make test")])
    (check-equal? '("make test" #f) (list (ref r "command") (ref r "excludeFromContext")))
    (check-equal? '(() "" ("! make test")) (list (requests "prompt") (pi-test/chat:prompt-text chat) (pi:prompt-history)))
    (until (lambda () (equal? '("! make test · running") (calls))))
    (output! "one\n")
    (output! "two\n")
    (until (lambda () (equal? '("! make test · runningonetwo") (calls))))
    (saved! "s1" #f "make test" '("output" . "one\ntwo\n") '("exitCode" . 2) '("cancelled" . #f))
    (test-pi:respond! f r (result "one\ntwo\n" 2 #f))
    (until (lambda () (equal? '("! make test · exit 2onetwo") (calls))))))

(test "!!COMMAND is said to be untold to the model; another is refused while it runs, and comes back"
  (let ([r (run! "!!ls")])
    (check-equal? '("ls" #t) (list (ref r "command") (ref r "excludeFromContext")))
    (test-user:type! "!pwd")
    (test-user:press! "RET")
    (until (lambda () (equal? "!pwd" (pi-test/chat:prompt-text chat))))
    (check-equal? '("Pi refused the prompt: a shell command is running already; C-c C-k stops it") (pi-test/chat:texts "chat-notice"))
    (test-user:press! "C-a C-k")
    (saved! "s2" "s1" "ls" '("output" . "a") '("exitCode" . 0) '("cancelled" . #f) '("excludeFromContext" . #t))
    (test-pi:respond! f r (result "a" 0 #f))
    (until (lambda () (member "! ls · the model is not tolda" (calls))))))

(define (stopped-by! keys)
  (let ([r (run! "!sleep 60")] [before (length (requests "abort_bash"))])
    (output! "started\n")
    (until (lambda () (member "! sleep 60 · runningstarted" (calls))))
    (test-user:press! keys)
    (until (lambda () (member "! sleep 60 · stoppingstarted" (calls))))
    (until (lambda () (= (+ before 1) (length (requests "abort_bash")))))
    (output! "late")
    (test-pi:say! f (test-pi:ui-request "s" "setStatus" '("statusKey" . "k") (cons "statusText" keys)))
    (until (lambda () (member (cons "k" keys) (pi/client:chat-statuses chat))))
    (check (member "! sleep 60 · stoppingstarted" (calls)))
    (test-pi:respond! f r (result "started\n" 'null #t))
    (until (lambda () (member "! sleep 60 · stoppedstarted" (calls))))
    (check-equal? "" (pi-test/chat:prompt-text chat))))

(test "C-g in the chat stops the command, which says at once that it is stopping"
  (stopped-by! "C-g"))

(test "C-c C-k stops it too"
  (saved! "s3" "s2" "sleep 60" '("output" . "started\n") '("cancelled" . #t))
  (test-pi:say! f (test-pi:event "entry_appended" '("entry" . ())))
  (until (lambda () (= 3 (length (calls)))))
  (stopped-by! "C-c C-k"))

(test "while one runs the chat works: C-g and ESC in another buffer leave it, and closing the chat asks"
  (saved! "s4" "s3" "sleep 60" '("output" . "started\n") '("cancelled" . #t))
  (test-pi:say! f (test-pi:event "entry_appended" '("entry" . ())))
  (until (lambda () (= 4 (length (calls)))))
  (let ([r (run! "!make")] [before (length (requests "abort_bash"))])
    (layout:switch-to-buffer (buffers:make "elsewhere" "text\n"))
    (test-user:settle)
    (test-user:press! "C-g")
    (test-user:press! "ESC")
    (test-user:settle)
    (check-equal? before (length (requests "abort_bash")))
    (chat/conversation:show! chat)
    (test-user:settle)
    (check (pi/client:chat-working? chat))
    (let ([asked '()])
      (options:with ([ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f)])
        (buffers:kill! (chat/conversation:buffer chat)))
      (check-equal? '("Pi is working; stop it and kill the chat? ") asked))
    (saved! "s5" "s4" "make" '("output" . "") '("exitCode" . 0) '("cancelled" . #f))
    (test-pi:respond! f r (result "" 0 #f))
    (until (lambda () (and (= 5 (length (calls))) (not (pi/client:chat-working? chat)))))))

(test "of much output the beginning and the end are kept, with how much is left out between, and Pi's file that has all of it"
  (let ([r (run! "!yes")] [piece (make-string 60000 #\a)])
    (output! "begins ")
    (do ([i 0 (+ i 1)]) ((= i 40)) (output! piece))
    (output! " ends")
    (until (lambda () (exists (lambda (text) (contains? text " ends")) (calls))))
    (let* ([shell (car (reverse (filter pi/client:shell-command? (pi/client:chat-transcript chat))))] [text (pi/client:shell-command-output shell)])
      (check (< (string-length text) 41000))
      (check (contains? text "begins aaa"))
      (check (contains? text (format "[~a characters are left out here]" (- (+ 7 (* 40 60000) 5) 40000)))))
    (saved! "s6" "s5" "yes" '("output" . "the end") '("exitCode" . 0) '("cancelled" . #f) '("truncated" . #t) '("fullOutputPath" . "/tmp/pi-bash-1.log"))
    (test-pi:respond! f r '(("output" . "the end") ("exitCode" . 0) ("cancelled" . #f) ("truncated" . #t) ("fullOutputPath" . "/tmp/pi-bash-1.log")))
    (until (lambda () (member "! yesthe end[Pi kept the end alone; all of it is in /tmp/pi-bash-1.log]" (calls))))))

(test "a line above the prompt says that RET will run a shell command, and whether the model is told"
  (define (line) (pi-test/chat:texts "chat-place"))
  (test-user:type! "!")
  (test-user:settle)
  (check-equal? '() (line))
  (test-user:type! "ls")
  (until (lambda () (equal? '("RET runs this in your shell; the model is told of it with your next message") (line))))
  (test-user:press! "C-a")
  (test-user:type! "!")
  (until (lambda () (equal? '("RET runs this in your shell; the model is not told") (line))))
  (test-user:press! "C-a C-k")
  (until (lambda () (null? (line)))))

(test "one run while the model works stands beside its reply, and stays until the end of the turn has saved it"
  (test-pi:say! f (test-pi:event "agent_start")
    (test-pi:event "message_start" (cons "message" (test-pi:assistant-message "pending"))))
  (until (lambda () (and (= 6 (length (calls))) (pi/client:chat-working? chat))))
  (let ([r (run! "!date")])
    (test-pi:say! f (test-pi:update '(("type" . "text_delta") ("contentIndex" . 0) ("delta" . "Thinking about it"))))
    (output! "today")
    (until (lambda () (and (member "! date · runningtoday" (calls)) (member "Thinking about it" (pi-test/chat:texts "chat-reply")))))
    (test-pi:respond! f r (result "today" 0 #f))
    (until (lambda () (member "! datetoday" (calls))))
    (test-pi:append-entry! f (test-pi:entry "a1" "s6" (test-pi:assistant-message "stop" (test-pi:text-block "Thinking about it"))))
    (test-pi:say! f (test-pi:event "message_end" (cons "message" (test-pi:assistant-message "stop" (test-pi:text-block "Thinking about it"))))
      (test-pi:event "entry_appended" '("entry" . ())))
    (until (lambda () (= 1 (length (filter pi/client:item-entry-id (filter pi/client:reply? (pi/client:chat-transcript chat)))))))
    (check (member "! datetoday" (calls)))
    (saved! "s7" "a1" "date" '("output" . "today") '("exitCode" . 0) '("cancelled" . #f))
    (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
    (until (lambda () (not (pi/client:chat-working? chat))))
    (until (lambda () (for-all pi/client:item-entry-id (filter pi/client:shell-command? (pi/client:chat-transcript chat)))))
    (check-equal? 1 (length (filter (lambda (text) (string=? text "! datetoday")) (calls))))))

(test "M-RET does not hold a shell command until the turn ends, and says so"
  (test-pi:say! f (test-pi:event "agent_start"))
  (until (lambda () (pi/client:chat-working? chat)))
  (test-user:type! "!ls")
  (test-user:press! "M-RET")
  (until (lambda () (member "a shell command does not wait for the turn's end; RET runs it now" (pi-test/chat:texts "chat-notice"))))
  (check-equal? "!ls" (pi-test/chat:prompt-text chat))
  (test-user:press! "C-a C-k")
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (not (pi/client:chat-working? chat)))))

(test "a lone ! is a message"
  (test-pi:hold! f "prompt")
  (test-user:type! "!")
  (test-user:press! "RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? "!" (ref r "message"))
    (test-pi:refuse! f r "no")))

(test "one that Pi's end cuts off is told of, and does not come back into what you typed meanwhile"
  (until (lambda () (equal? "!" (pi-test/chat:prompt-text chat))))
  (test-user:press! "C-a C-k")
  (run! "!make test")
  (output! "one\n")
  (test-user:type! "remove the old logs")
  (test-pi:exit! f 1 "")
  (until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
  (check-equal? "remove the old logs" (pi-test/chat:prompt-text chat))
  (check (member "make test was running, and ended with Pi" (pi-test/chat:texts "chat-notice")))
  (check (member "! make test · stoppedone" (calls))))
