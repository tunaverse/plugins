#!tuna
(import (echo-area-test beneath) (tuna) (test) (test-user) (test-runner) (options) (keys) (commands)
        (timers) (editing) (echo-area) (minibuffer) (minibuffer-test reading) (minibuffer-test screen))

(define (echo) (minibuffer-test/screen:echo (test-user:client)))

(test "while a prompt waits, messages show in the echo area and none in the prompt; the next typed key clears one"
  (let ([r (minibuffer-test/reading:start! (lambda () (echo-area:message! "Saved") (minibuffer:read "Name: ")))])
    (check-equal? (list "Saved" #f) (list (echo) (minibuffer-test/screen:bracket)))
    (echo-area:message! "Wrote ~a" "notes.org")
    (test-user:settle)
    (check-equal? (list "Wrote notes.org" #f) (list (echo) (minibuffer-test/screen:bracket)))
    (test-user:type! "a")
    (check-equal? (list "" "a") (list (echo) (minibuffer-test/reading:input)))
    (minibuffer-test/reading:quit! r)))

(test "a command's error at a prompt shows in the echo area"
  (let ([r (minibuffer-test/reading:start! (lambda () (minibuffer:read "Name: " #f)))])
    (echo-area-test/beneath:reports-during (lambda () (test-user:press! "M-p")))
    (check-equal? (list "beginning of history" #f) (list (echo) (minibuffer-test/screen:bracket)))
    (minibuffer-test/reading:quit! r)))

(test "the prompt's own message shows after its input until the next key, beside a message in the echo area"
  (let ([r (minibuffer-test/reading:start! (lambda () (minibuffer:read "Name: ")))])
    (echo-area:message! "Saved")
    (minibuffer:message! (minibuffer-test/reading:prompt) "No match")
    (test-user:settle)
    (check-equal? (list "Saved" " [No match]") (list (echo) (minibuffer-test/screen:bracket)))
    (test-user:press! "C-a")
    (check-equal? (list "" #f) (list (echo) (minibuffer-test/screen:bracket)))
    (minibuffer-test/reading:quit! r)))

(commands:define-command (greet [name (minibuffer:read "Name: ")])
  "Greets NAME."
  (echo-area:message! "Hello, ~a" name))

(test "what a command shows after reading shows in the echo area"
  (keys:bind! keys:global "C-c g" greet)
  (test-user:press! "C-c g")
  (test-user:type! "Zeppo")
  (test-user:press! "RET")
  (check-equal? "Hello, Zeppo" (echo))
  (keys:unbind! keys:global "C-c g"))

(commands:define-command (ask-name)
  "Reads a name."
  (minibuffer:read "Name: "))

(test "the keys that ran a command that prompts are not echoed again once the prompt is answered"
  (options:set! echo-area:echo-keystrokes 0.2)
  (keys:bind! keys:global "C-x r" ask-name)
  (test-user:press! "C-x")
  (test-runner:wait-until (lambda () (equal? "C-x-" (echo-area:keys-text (test-user:client)))))
  (test-user:press! "r")
  (test-user:type! "abc")
  (test-user:press! "RET")
  (timers:sleep 0.3)
  (check-equal? (list #f #f) (list (minibuffer:current-prompt) (echo-area:keys-text (test-user:client))))
  (keys:unbind! keys:global "C-x r")
  (options:unset! echo-area:echo-keystrokes))

(define key-read #f)

(commands:define-command (read-a-key)
  "Reads a key with a prompt, as an action is read in a prompt."
  (set! key-read (keys:read-key "Act on notes: ")))

(test "a key read's prompt shows in the reading client's echo area while a prompt waits"
  (keys:bind! keys:global "C-c k" read-a-key)
  (let ([r (minibuffer-test/reading:start! (lambda () (minibuffer:read "Name: ")))] [other (test-user:open-client)])
    (test-user:type! "ab")
    (test-user:press! "C-c k")
    (check-equal? (list "Act on notes: " "") (list (echo) (minibuffer-test/screen:echo other)))
    (test-user:press! "x")
    (check-equal? (list "x" "ab") (list key-read (minibuffer-test/reading:input)))
    (minibuffer-test/reading:quit! r))
  (keys:unbind! keys:global "C-c k"))
