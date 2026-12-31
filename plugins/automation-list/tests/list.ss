#!tuna
(import (tuna) (test) (test-runner) (test-user) (automations) (automations runs) (automation-list)
        (automations prompt) (pi) (pi client) (chat conversation) (buffers) (views) (layout) (layout-split) (commands) (test-pi) (file-picker))

(define ran 0)

(commands:define-command (count-run)
  "Counts a run."
  (set! ran (+ ran 1)))

(define ran-name
  (symbol->string (find (lambda (name) (eq? (commands:command-named name) count-run)) (commands:public-command-names))))

(define (rows class)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (names) (rows "automation-list-name"))

(define (only) (car (automations:all)))

(define (finished? text) (and (> (string-length text) 9) (string=? (substring text 0 9) "finished ")))

(define (open!)
  (layout:reset-layout)
  (commands:run automation-list:automations)
  (test-user:settle))

(define (clean!)
  (for-each (lambda (a) (automations:remove! (automations:automation-id a))) (automations:all))
  (set! ran 0))

(test "an empty list says how to add one"
  (clean!)
  (open!)
  (check-equal? '("No automations. a adds one.") (rows "automation-list-note")))

(test "a adds a command automation, naming it after the command"
  (clean!)
  (open!)
  (test-user:press! "a")
  (test-user:press! "S-TAB SPC TAB")
  (test-user:type! ran-name)
  (test-user:press! "C-c C-c")
  (check-equal? (list ran-name "weekdays 9:00" `(command ,(string->symbol ran-name)))
    (list (automations:automation-name (only)) (automations:automation-when (only)) (automations:automation-action (only))))
  (check-equal? (list ran-name) (names))
  (check-equal? '("never run") (rows "automation-list-last")))

(test "r runs the automation at point, and the list shows how its run ended"
  (test-user:press! "r")
  (test-runner:wait-for-value 1 (lambda () ran))
  (test-runner:wait-until (lambda () (finished? (car (rows "automation-list-last")))))
  (check-equal? 1 ran))

(test "TAB shows what it does and its runs, and g keeps them"
  (test-user:press! "TAB")
  (check-equal? (list (string-append "M-x " ran-name)) (rows "automation-list-note"))
  ;; A line in some rows alone would leave the browser's view showing nothing.
  (check-equal? '()
    (apply append (map (lambda (tree) (test-user:elements tree "line")) (test-user:elements (test-user:screen) "ui-tree"))))
  (check-equal? '("finished") (rows "automation-list-status"))
  (test-user:press! "g")
  (check-equal? '("finished") (rows "automation-list-status")))

(test "P pauses it and lets it run again"
  (test-user:press! "P")
  (check-equal? '(#t ("paused")) (list (automations:automation-paused? (only)) (rows "automation-list-next")))
  (test-user:press! "P")
  (check (not (automations:automation-paused? (only)))))

(test "d deletes it once you say so"
  (test-user:press! "d")
  (test-user:type! "n")
  (test-user:settle)
  (check-equal? 1 (length (automations:all)))
  (test-user:press! "d")
  (test-user:type! "y")
  (test-runner:wait-until (lambda () (null? (automations:all))))
  (check-equal? '("No automations. a adds one.") (rows "automation-list-note")))

(test "the buttons above the list act on it though another view is selected"
  (clean!)
  (open!)
  (automations:add! "Mail" "weekdays 9:00" (list 'prompt "Summarize my unread mail" "~/" '(agent pi)))
  (test-user:settle)
  (let ([button (lambda (label) (find (lambda (e) (equal? label (test-user:element-text e))) (test-user:elements (test-user:screen) "automation-list-button")))]
        [title (lambda () (car (rows "ui-form-title")))])
    (let ([list (layout:selected-view)])
      (commands:run layout-split:split-below)
      (commands:run layout:other-view 1)
      (check (not (eq? list (layout:selected-view))))
      (layout:switch-to-buffer (buffers:make "other" ""))
      (test-user:settle)
      (test-user:click-element! (button "Edite"))
      (check-equal? "Change automation" (title))
      (test-user:press! "C-g")
      (test-user:click-element! (button "Newa"))
      (check-equal? "New automation" (title))
      (test-user:press! "C-g"))))

(test "one whose prompt has full access is marked"
  (clean!)
  (open!)
  (automations:add! "Mail" "weekdays 9:00" (list 'prompt "Summarize my unread mail" "~/" '(agent pi)))
  (check-equal? '("") (rows "automation-list-mark"))
  (automations:edit! (automations:automation-id (only)) 'action (list 'prompt "Summarize my unread mail" "~/" '(agent pi) '(access full)))
  (check-equal? '("full access") (rows "automation-list-mark")))

(define (last-run) (automations/runs:last-of (automations:automation-id (only))))

(define (button label) (find (lambda (e) (equal? label (test-user:element-text e))) (test-user:elements (test-user:screen) "automation-list-button")))

(define (push! label) (test-user:settle) (test-user:click-element! (button label)) (test-user:settle))

(define all-buttons '("Edite" "Run nowr" "PauseP" "Stopk" "Open chatRET" "Deleted"))

(define (on) (test-user:settle) (filter (lambda (label) (let ([b (button label)]) (and b (not (test-user:element-attribute b "aria-disabled"))))) all-buttons))

(define (shown-chat) (find (lambda (chat) (eq? (chat/conversation:buffer chat) (views:buffer (layout:selected-view)))) (pi/client:chats)))

(test "the buttons run, stop, open, pause and delete the automation at point, and are off where they would do nothing"
  (check-equal? '("Edite" "Run nowr" "PauseP" "Deleted") (on))
  (push! "Run nowr")
  (test-runner:wait-until (lambda () (and (last-run) (automations/runs:run-data (last-run)))))
  (check-equal? all-buttons (on))
  (push! "Stopk")
  (check-equal? 'stopped (automations/runs:run-status (last-run)))
  (check-equal? #f (and (member "Stopk" (on)) #t))
  (push! "Open chatRET")
  (test-runner:wait-until shown-chat)
  (commands:run automation-list:automations)
  (push! "PauseP")
  (check-equal? '(#t #t) (list (automations:automation-paused? (only)) (and (button "ResumeP") #t)))
  (push! "Deleted")
  (test-user:type! "y")
  (test-runner:wait-until (lambda () (null? (automations:all))))
  (check-equal? #f (button "Deleted"))
  (for-each pi/client:stop! (pi/client:chats)))

(test "the whole error of a run that could not start is under its automation"
  (open!)
  (automations:add! "Mail" "weekdays 9:00" (list 'prompt "Summarize my unread mail" "~/" '(agent pi) '(model "gone")))
  (test-user:press! "TAB")
  (test-runner:reports-during
    (lambda ()
      (push! "Run nowr")
      (test-runner:wait-until (lambda () (memq (automations/runs:run-status (last-run)) '(failed))))))
  (check-equal? '("a model of Pi's is written PROVIDER/ID, not gone") (rows "automation-list-detail"))
  (clean!))
