#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (ask) (commands) (timers) (jobs) (document) (buffers) (undo)
        (files) (files-test))

(define (canceled-by who) (lambda (c) (and (files:canceled-condition? c) (eq? who (condition-who c)))))

(files-test:write-text! "~/notes.txt" "notes\n")
(files-test:write-text! "~/todo.txt" "todo\n")

(define notes (files:visit "~/notes.txt"))
(define todo (files:visit "~/todo.txt"))

(define (edit-both!)
  (buffers:replace! notes 1 1 "mine ")
  (buffers:replace! todo 1 1 "mine ")
  (files-test:write-text! "~/notes.txt" "theirs\n"))

(test "files:save-buffer called from code on a buffer whose file changed on disk asks y, n or r, naming the file as files:abbreviated-path writes it; n raises files:&canceled and writes nothing"
  (edit-both!)
  (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
  (check-raises (canceled-by 'files:save-buffer) (files:save-buffer notes))
  (check-equal? '("~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
  (check-equal? '(("y" "yes") ("n" "no") ("r" "reload and discard your edits")) (files-test:offered))
  (check-equal? '("theirs\n" #t) (list (files-test:read-text "~/notes.txt") (buffers:modified? notes))))

(test "y writes over the file and marks the buffer unmodified; the next save asks nothing"
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (files:save-buffer notes)
  (check-equal? '("~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
  (check-equal? '("mine notes\n" #f) (list (files-test:read-text "~/notes.txt") (buffers:modified? notes)))
  (buffers:replace! notes 1 1 "+")
  (files:save-buffer notes)
  (check-equal? '() (files-test:questions)))

(test "C-x s answered y for two buffers, the first stale: it asks save anyway; n ends the command, so the second is not offered"
  (files:save-buffer notes)
  (edit-both!)
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
  (check-raises (canceled-by 'files:save-buffer) (files:save-some-buffers (lambda (buffer) #t)))
  (check-equal? '("Save file ~/notes.txt? " "~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
  (check-equal? '(#t #t) (map buffers:modified? (list notes todo))))

(test "with y, it saves the stale one and offers the rest"
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (files:save-some-buffers (lambda (buffer) #t))
  (check-equal? '("Save file ~/notes.txt? " "~/notes.txt changed on disk since it was read; save anyway? " "Save file ~/todo.txt? ")
    (files-test:questions))
  (check-equal? '("mine +mine notes\n" "mine mine todo\n") (map files-test:read-text '("~/notes.txt" "~/todo.txt")))
  (options:unset! ask:y-or-n-reader ask:multiple-choice-reader))

(test "r reads the file again in place of the edits, as one edit undo takes back, writes nothing and says Reverted; C-x s goes on to the next buffer"
  (edit-both!)
  (test-user:settle)
  (files-test:take-said!)
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (options:set! ask:multiple-choice-reader (files-test:pressing "r"))
  (files:save-some-buffers (lambda (buffer) #t))
  (check-equal? '("Save file ~/notes.txt? " "~/notes.txt changed on disk since it was read; save anyway? " "Save file ~/todo.txt? ")
    (files-test:questions))
  (check-equal? '(("Reverted notes.txt" "Wrote ~/todo.txt") "theirs\n" #f "theirs\n" "mine mine mine todo\n")
    (list (files-test:take-said!) (files-test:text notes) (buffers:modified? notes)
          (files-test:read-text "~/notes.txt") (files-test:read-text "~/todo.txt")))
  (test-user:settle)
  (buffers:with-buffer notes (commands:run undo:undo 1))
  (check-equal? '("mine mine +mine notes\n" #t) (list (files-test:text notes) (buffers:modified? notes)))
  (files:revert-from-file notes)
  (options:unset! ask:y-or-n-reader ask:multiple-choice-reader))

(test "a timer's save asks too, since the question belongs to every save"
  (buffers:replace! notes 1 1 "timer ")
  (files-test:write-text! "~/notes.txt" "theirs again\n")
  (let ([asked '()])
    (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
    (timers:run-after 0 (lambda () (guard (c [(files:canceled-condition? c) #f]) (files:save-buffer notes))))
    (test-runner:wait-until (lambda () (set! asked (append asked (files-test:questions))) (pair? asked)))
    (check-equal? '("~/notes.txt changed on disk since it was read; save anyway? ") asked)
    (options:unset! ask:multiple-choice-reader)))

(test "a file that holds the text being saved already is no change to ask about, as when the answer to a save was lost"
  (files:revert-from-file notes)
  (buffers:replace! notes 1 1 "same ")
  (files-test:write-text! "~/notes.txt" (files-test:text notes))
  (files:save-buffer notes)
  (check-equal? '(() #f) (list (files-test:questions) (buffers:modified? notes))))

(test "a yes is for the text the question was about: another change made while it was asked is asked about too"
  (buffers:replace! notes 1 1 "mine ")
  (files-test:write-text! "~/notes.txt" "first\n")
  (options:set! ask:multiple-choice-reader
    (let ([yes (files-test:pressing "y")] [changes '("second\n")])
      (lambda (question options)
        (for-each (lambda (text) (files-test:write-text! "~/notes.txt" text)) changes)
        (set! changes '())
        (yes question options))))
  (files:save-buffer notes)
  (check-equal? (make-list 2 "~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
  (check-equal? (files-test:text notes) (files-test:read-text "~/notes.txt"))
  (options:unset! ask:multiple-choice-reader))

(if (= 0 ((foreign-procedure "geteuid" () unsigned-32)))
    (test-runner:skip-test "a file that can no longer be read is asked about" "root may read any file")
    (test "a file that can no longer be read is asked about, since what it holds is not known"
      (buffers:replace! notes 1 1 "mine ")
      (files-test:set-mode! "~/notes.txt" #o200)
      (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
      (check-raises (canceled-by 'files:save-buffer) (files:save-buffer notes))
      (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
      (files:save-buffer notes)
      (check-equal? (make-list 2 "~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
      (options:unset! ask:multiple-choice-reader)
      (files-test:set-mode! "~/notes.txt" #o644)
      (check-equal? (files-test:text notes) (files-test:read-text "~/notes.txt"))))

(define before-saves 0)

(define (count-before-save buffer) (set! before-saves (+ before-saves 1)))

(test "files:before-save runs before the question, once, whatever the answer, since the job that finds the change is the one that writes"
  (files:revert-from-file notes)
  (hooks:add! files:before-save count-before-save)
  (buffers:replace! notes 1 1 "again ")
  (files-test:write-text! "~/notes.txt" "theirs, again\n")
  (options:set! ask:multiple-choice-reader (files-test:pressing "n"))
  (check-raises (canceled-by 'files:save-buffer) (files:save-buffer notes))
  (check-equal? 1 before-saves)
  (set! before-saves 0)
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (files:save-buffer notes)
  (check-equal? 1 before-saves)
  (check-equal? (make-list 2 "~/notes.txt changed on disk since it was read; save anyway? ") (files-test:questions))
  (hooks:remove! files:before-save count-before-save))

(define held '())
(define writes 0)

;; The write's job runs, but what it reports is held, so its save stays
;; under way with the file written and its fingerprint not yet recorded.
(define (hold-write next worker . arguments)
  (if (and (= 4 (length arguments)) (pair? (cadr arguments)) (bytevector? (car (cadr arguments))))
      (let-values ([(path input on-result on-end) (apply values arguments)])
        (set! writes (+ writes 1))
        (next worker path input
          (lambda (v) (set! held (append held (list (lambda () (on-result v))))))
          (lambda (ended) (set! held (append held (list (lambda () (on-end ended))))))))
      (apply next worker arguments)))

(test "a second save while the first one writes starts only once the first is recorded, and asks nothing about Tuna's own write"
  (files:revert-from-file notes)
  (buffers:replace! notes 1 1 "twice ")
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (advice-add! jobs:start hold-write)
  (let ([first (spawn-task (lambda (restore) (files:save-buffer notes)))])
    (test-runner:wait-until (lambda () (= 2 (length held))))
    (let ([second (spawn-task (lambda (restore) (files:save-buffer notes)))])
      (test-runner:wait-until (lambda () (eq? 'paused (task-state second))))
      (check-equal? 1 writes)
      (for-each (lambda (release) (release)) held)
      (test-runner:join first)
      (test-runner:join second)))
  (advice-remove! jobs:start hold-write)
  (check-equal? '(() 1 #f) (list (files-test:questions) writes (buffers:modified? notes)))
  (check-equal? (files-test:text notes) (files-test:read-text "~/notes.txt"))
  (options:unset! ask:multiple-choice-reader))

(test "a save that waited for one under way asks nothing when that one left the buffer unmodified, even if another program has changed the file since"
  (set! held '())
  (set! writes 0)
  (buffers:replace! notes 1 1 "thrice ")
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (advice-add! jobs:start hold-write)
  (let ([first (spawn-task (lambda (restore) (files:save-buffer notes)))])
    (test-runner:wait-until (lambda () (= 2 (length held))))
    (let ([second (spawn-task (lambda (restore) (files:save-buffer notes)))])
      (test-runner:wait-until (lambda () (eq? 'paused (task-state second))))
      (files-test:write-text! "~/notes.txt" "theirs, after the save\n")
      (for-each (lambda (release) (release)) held)
      (test-runner:join first)
      (test-runner:join second)))
  (advice-remove! jobs:start hold-write)
  (check-equal? '(() 1 #f) (list (files-test:questions) writes (buffers:modified? notes)))
  (check-equal? "theirs, after the save\n" (files-test:read-text "~/notes.txt"))
  (options:unset! ask:multiple-choice-reader))
