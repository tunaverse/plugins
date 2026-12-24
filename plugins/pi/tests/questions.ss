#!tuna
(import (tuna) (test) (test-runner) (pi client) (test-pi) (pi-test))

(define chat (pi-test:started (getenv "HOME")))

(define f (pi-test:fake chat))

(define (ref object key) (let ([pair (assoc key object)]) (and pair (cdr pair))))

(define (responses) (filter (lambda (r) (equal? (ref r "type") "extension_ui_response")) (test-pi:requests f)))

(test "each question Pi waits on is a record, oldest first"
  (test-pi:say! f (test-pi:ui-request "d1" "select" '("title" . "Allow rm?") '("options" . #("Allow" "Block")))
                (test-pi:ui-request "d2" "confirm" '("title" . "Clear session?") '("message" . "All messages will be lost."))
                (test-pi:ui-request "d3" "input" '("title" . "Name") '("placeholder" . "a name"))
                (test-pi:ui-request "d4" "editor" '("title" . "Edit") '("prefill" . "Line 1\nLine 2")))
  (test-runner:wait-until (lambda () (= 4 (length (pi/client:chat-dialogs chat)))))
  (check-equal? '((#t select "Allow rm?" #f ("Allow" "Block") #f #f)
                  (#t confirm "Clear session?" "All messages will be lost." () #f #f)
                  (#t input "Name" #f () "a name" #f)
                  (#t editor "Edit" #f () "Line 1\nLine 2" #f))
    (map (lambda (d) (list (pi/client:dialog? d) (pi/client:dialog-method d) (pi/client:dialog-title d) (pi/client:dialog-message d) (pi/client:dialog-options d)
                           (pi/client:dialog-text d) (pi/client:dialog-deadline d)))
         (pi/client:chat-dialogs chat)))
  (check-equal? '("d1" "d2" "d3" "d4") (map pi/client:dialog-id (pi/client:chat-dialogs chat))))

(test "an answer is a string, or a boolean for a confirm, and cancelling is no answer; each question leaves the chat"
  (let ([ds (pi/client:chat-dialogs chat)])
    (pi/client:answer! chat (car ds) "Block")
    (pi/client:answer! chat (cadr ds) #t)
    (pi/client:answer! chat (caddr ds) "Zeppo")
    (pi/client:cancel! chat (cadddr ds))
    (check-equal? '() (pi/client:chat-dialogs chat))
    (test-runner:wait-until (lambda () (= 4 (length (responses)))))
    (check-equal? '((("id" . "d1") ("value" . "Block")) (("id" . "d2") ("confirmed" . #t)) (("id" . "d3") ("value" . "Zeppo"))
                    (("id" . "d4") ("cancelled" . #t)))
      (map (lambda (r) (list-tail r 1)) (responses)))
    (pi/client:answer! chat (car ds) "again")
    (check-equal? '(pi/client:answer! "not a boolean") (pi-test:violation (lambda () (pi/client:answer! chat (cadr ds) "yes"))))
    (check-equal? '(pi/client:answer! "not a string") (pi-test:violation (lambda () (pi/client:answer! chat (car ds) #t))))
    (pi-test:barrier f)
    (check-equal? 4 (length (responses)))))

(test "a question leaves at its deadline, when Pi stops waiting"
  (test-pi:say! f (test-pi:ui-request "d5" "confirm" '("title" . "Quick?") '("timeout" . 300)))
  (test-runner:wait-until (lambda () (= 1 (length (pi/client:chat-dialogs chat)))))
  (check (time? (pi/client:dialog-deadline (car (pi/client:chat-dialogs chat)))))
  (test-runner:wait-until (lambda () (null? (pi/client:chat-dialogs chat)))))

(test "extensions' status texts and widgets are the latest per key, and an absent text or lines clears one"
  (test-pi:say! f (test-pi:ui-request "s1" "setStatus" '("statusKey" . "pool") '("statusText" . "1 pool(s)"))
                (test-pi:ui-request "s2" "setStatus" '("statusKey" . "stash") '("statusText" . "2 stashed"))
                (test-pi:ui-request "s3" "setStatus" '("statusKey" . "pool") '("statusText" . "3 pool(s)"))
                (test-pi:ui-request "s4" "setStatus" '("statusKey" . "stash"))
                (test-pi:ui-request "w1" "setWidget" '("widgetKey" . "plan") '("widgetLines" . #("Step 1" "Step 2")))
                (test-pi:ui-request "w2" "setWidget" '("widgetKey" . "foot") '("widgetLines" . #("below"))
                                    '("widgetPlacement" . "belowEditor"))
                (test-pi:ui-request "w3" "setWidget" '("widgetKey" . "gone") '("widgetLines" . #("x")))
                (test-pi:ui-request "w4" "setWidget" '("widgetKey" . "gone"))
                (test-pi:ui-request "t1" "setTitle" '("title" . "pi - x")))
  (pi-test:barrier f)
  (check-equal? '(("pool" . "3 pool(s)")) (pi/client:chat-statuses chat))
  (check-equal? '((#t "plan" above ("Step 1" "Step 2")) (#t "foot" below ("below")))
    (map (lambda (w) (list (pi/client:widget? w) (pi/client:widget-key w) (pi/client:widget-placement w) (pi/client:widget-lines w))) (pi/client:chat-widgets chat))))

(test "a widget's lines hold no machine data, a name in capitals, a colon and a JSON object or array; one of only that is no widget to draw"
  (test-pi:say! f (test-pi:ui-request "w5" "setWidget" '("widgetKey" . "subagent-async")
                    '("widgetLines" . #("PI_SUBAGENT_ASYNC_JSON:{\"kind\":\"pi-subagents.async-status-snapshot\",\"version\":1,\"runs\":[{\"id\":\"a1b2c3\",\"children\":[{\"id\":\"step:0\"}]}]}")))
                (test-pi:ui-request "w6" "setWidget" '("widgetKey" . "mixed") '("widgetLines" . #("Running 1 run" "RUN_2:[1, 2]" "done")))
                (test-pi:ui-request "w7" "setWidget" '("widgetKey" . "named")
                  '("widgetLines" . #("NOTE: {not json}" "TODO:" "COUNT:3" "Note:{\"a\": 1}" "X:{\"a\": 1} trailing")))
                (test-pi:ui-request "w8" "setWidget" '("widgetKey" . "bare") '("widgetLines" . #("{\"a\": 1}" "[1]"))))
  (pi-test:barrier f)
  (check-equal? '(("plan" ("Step 1" "Step 2")) ("foot" ("below")) ("mixed" ("Running 1 run" "done"))
                  ("named" ("NOTE: {not json}" "TODO:" "COUNT:3" "Note:{\"a\": 1}" "X:{\"a\": 1} trailing"))
                  ("bare" ("{\"a\": 1}" "[1]")))
    (map (lambda (w) (list (pi/client:widget-key w) (pi/client:widget-lines w))) (pi/client:chat-widgets chat)))
  (test-pi:say! f (test-pi:ui-request "w9" "setWidget" '("widgetKey" . "mixed") '("widgetLines" . #("RUN_2:[3]"))))
  (pi-test:barrier f)
  (check-equal? '("plan" "foot" "named" "bare") (map pi/client:widget-key (pi/client:chat-widgets chat))))

(test "pi/client:chat-data gives what an extension last wrote under a name, and #f once its widget goes"
  (check-equal? '("a1b2c3" #(3) #f #f)
    (list (cdr (assoc "id" (vector-ref (cdr (assoc "runs" (pi/client:chat-data chat "PI_SUBAGENT_ASYNC_JSON"))) 0)))
          (pi/client:chat-data chat "RUN_2") (pi/client:chat-data chat "COUNT") (pi/client:chat-data chat "NOTE")))
  (test-pi:say! f (test-pi:ui-request "w10" "setWidget" '("widgetKey" . "mixed")))
  (pi-test:barrier f)
  (check-equal? #f (pi/client:chat-data chat "RUN_2"))
  (check-equal? '(pi/client:chat-data "not a string") (pi-test:violation (lambda () (pi/client:chat-data chat 'x)))))

(test "an extension that sets the editor's text calls pi/client:editor-text-requested"
  (test-pi:say! f (test-pi:ui-request "e1" "set_editor_text" '("text" . "/review")))
  (pi-test:barrier f)
  (check-equal? '("/review") (pi-test:editor-texts)))

