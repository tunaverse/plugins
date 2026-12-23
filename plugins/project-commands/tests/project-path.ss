(import (tuna) (test) (test-runner) (test-user) (projects) (options) (timers) (web) (completion) (layout) (views) (buffers) (files) (hooks) (tables) (status-line) (status-line-test) (project-commands)
        (projects-test trees))

(projects-test/trees:make!)

(define (view) (layout:selected-view))

(define (shown) (status-line-test:segment-text (view) project-commands:project-path))

(define (visit! path) (layout:switch-to-buffer (files:visit (projects-test/trees:path path))))

(test "until its segment is placed the project's path is not shown"
  (visit! "src/app/lib/a.ss")
  (check-equal? #f (shown)))

(tables:set! status-line:segments project-commands:project-path (status-line:left 25))

(test "a file in a project shows the project's name and the file's path from the root"
  (visit! "src/app/lib/deep/b.ss")
  (test-runner:wait-for-value "app/lib/deep/b.ss" shown)
  (visit! "src/app/README")
  (test-runner:wait-for-value "app/README" shown))

(test "a buffer with no file whose folder is in a project shows the project's name"
  (let* ([b (buffers:make "listing" "")]
         [folder (lambda (buffer) (and (eq? buffer b) (projects-test/trees:path "src/app/lib/")))])
    (hooks:add! files:directory-finders folder)
    (layout:switch-to-buffer b)
    (test-runner:wait-for-value "app" shown)
    (hooks:remove! files:directory-finders folder)))

(test "a file in no project shows nothing"
  (visit! "notes/n.txt")
  (check-equal? "" (shown)))

(test "the status line is drawn while the project is looked for, and shows it once it is found"
  (visit! "src/app/lib/a.ss")
  (projects-test/trees:finding-slowly
    (lambda ()
      (visit! "src/app/pkg/main.go")
      (test-runner:wait-for-batch)
      (check-equal? "" (shown))
      (test-runner:wait-for-value "app/pkg/main.go" shown))))

(test "a move in a file whose project is known asks for none and takes no more batches than without the segment"
  (let ([batches 0] [asked 0])
    (define (count-batch ended) (set! batches (+ batches 1)) (ended))
    (define (count-asked folders) (set! asked (+ asked 1)) (map (lambda (folder) #f) folders))
    (define (moves)
      (test-user:settle)
      (set! batches 0)
      (test-user:press! "<right> <left> <right> <left>")
      batches)
    (visit! "src/app/lib/deep/b.ss")
    (test-runner:wait-for-value "app/lib/deep/b.ss" shown)
    (projects:find (files:directory (views:buffer (view))))
    (hooks:add! projects:finders count-asked)
    (advice-add! batch-ended count-batch)
    (let ([with-segment (moves)])
      (tables:remove! status-line:segments project-commands:project-path)
      (let ([without (moves)])
        (hooks:remove! projects:finders count-asked)
        (advice-remove! batch-ended count-batch)
        (check-equal? (list without 0) (list with-segment asked))))))

(tables:set! status-line:segments project-commands:project-path (status-line:left 25))

;; The segment's answer turns 5 s old as the command waits, so the draw of
;; its error asks again, and must leave the command's search to the next.
(test "C-x p f opens at the second try on a disk slower than the limit, with the project in the status line"
  (projects-test/trees:write-file! "slow/.hg/store" "")
  (projects-test/trees:write-file! "slow/a.txt" "")
  (projects-test/trees:write-file! "slow/b/c.txt" "")
  (visit! "slow/a.txt")
  (options:set! web:answer-seconds 1)
  (test-runner:wait-for-value "slow/a.txt" shown)
  (let ([prompt (lambda () (exists (lambda (v) (views:call-with-view v completion:current-session)) (cons (view) (layout:views))))])
    (projects-test/trees:finding-slowly 1.6
      (lambda ()
        (timers:sleep 4.3)
        (check-equal? '("no answer in 1 s") (map condition-message (test-runner:reports-during (lambda () (test-user:press-together! "C-x p f") (timers:sleep 1.3)))))
        (test-user:press! "C-a")
        (check-equal? '() (map condition-message (test-runner:reports-during (lambda () (test-user:press-together! "C-x p f") (timers:sleep 1)))))
        (check (prompt)))))
  (test-user:press! "C-g")
  (options:unset! web:answer-seconds))
