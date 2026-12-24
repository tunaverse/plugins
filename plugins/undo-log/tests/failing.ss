#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (buffers) (document) (files) (hooks) (undo) (undo-log disk)
        (undo-log-test session) (undo-log-test logs))

(define as-visited #f)

(define (visited name)
  (let ([path (undo-log-test/session:home-path name)])
    (undo-log-test/logs:write-text! path "echo\n")
    (let ([b (files:visit path)])
      (set! as-visited (buffers:document b))
      b)))

(define (type! b text)
  (buffers:replace! b 1 1 text)
  (test-user:settle))

(define (text b) (document:text (buffers:document b)))
(define (kept? b) (exists (lambda (entry) (and (entry b) #t)) (hooks:entries files:unsaved-kept)))

(define (log-file b) (undo-log-test/logs:log-of (files:path b)))

(define (logged-text b)
  (let-values ([(records torn?) (read-log (log-file b))])
    (let-values ([(h fits?) (undo:records->history (remp (lambda (r) (eq? (car r) 'saved)) records))])
      (and h fits? (not torn?)
           (let ([shown (undo:current-document h 0 as-visited)])
             (and shown (document:text shown)))))))

(define (wait-for-log b)
  (test-runner:wait-until (lambda () (and (undo-log-test/logs:logged? (files:path b)) (equal? (text b) (logged-text b))))))

;; Not dynamic-wind, whose exit runs whenever the task waits.
(define (without-writes b thunk)
  (let* ([file (log-file b)] [folder (path-parent file)]
         [restore! (lambda ()
                     (chmod folder #o700)
                     (chmod file #o600))])
    (chmod file #o400)
    (chmod folder #o500)
    (guard (c [#t (restore!) (raise c)]) (thunk))
    (restore!)))

(test "a log that could not be written is reported once, is not said to keep the edits, and has them all once it can be written"
  (let ([b (visited "a.txt")])
    (type! b "one ")
    (wait-for-log b)
    (without-writes b
      (lambda ()
        (check-equal? 1
          (length (test-runner:reports-during
                    (lambda ()
                      (type! b "two ")
                      (test-runner:wait-until (lambda () (not (kept? b))))
                      (type! b "three ")
                      (timers:sleep 2.5))
                    1)))
        (check (not (kept? b)))
        (check-equal? "one echo\n" (logged-text b))))
    (test-runner:wait-until (lambda () (kept? b)))
    (check-equal? "three two one echo\n" (logged-text b))
    (type! b "four ")
    (wait-for-log b)))

(test "a rename while the log cannot be written leaves a whole log under the new name"
  (let ([b (visited "b.txt")])
    (type! b "one ")
    (wait-for-log b)
    (chmod (log-file b) #o400)
    (test-runner:reports-during
      (lambda ()
        (type! b "two ")
        (files:rename-file (files:path b) (undo-log-test/session:home-path "c.txt")))
      1)
    (type! b "three ")
    (wait-for-log b)
    (test-runner:wait-until (lambda () (kept? b)))))

(define (failed-then-mended name)
  (let ([b (visited name)])
    (type! b "one ")
    (wait-for-log b)
    (without-writes b
      (lambda ()
        (test-runner:reports-during (lambda () (type! b "two ")) 1)))
    b))

(define (killed-and-visited b)
  (let ([path (files:path b)])
    (buffers:kill! b)
    (test-user:settle)
    (let ([b (files:visit path)])
      (list (text b) (buffers:modified? b)))))

(test "undone text does not come back after a kill whose log had failed"
  (let ([b (failed-then-mended "undone.txt")])
    (undo:go-to! b 0)
    (check-equal? '("echo\n" #f) (killed-and-visited b))))

(test "discarded text does not come back after a kill whose log had failed"
  (check-equal? '("echo\n" #f) (killed-and-visited (failed-then-mended "discarded.txt"))))

(test "a file saved and killed after its log had failed keeps its history"
  (let* ([b (failed-then-mended "kept.txt")] [path (files:path b)])
    (files:save-buffer b)
    (check-equal? '("two one echo\n" #f) (killed-and-visited b))
    (check-equal? 3 (length (cddr (undo:history (files:buffer-visiting path)))))))

(test "a log grown with no room to write it again goes on taking edits"
  (let* ([b (visited "grown.txt")] [long (make-string 70000 #\x)])
    (type! b "one ")
    (wait-for-log b)
    (let ([folder (path-parent (log-file b))])
      (chmod folder #o500)
      (guard (c [#t (chmod folder #o700) (raise c)])
        (test-runner:reports-during
          (lambda ()
            (type! b long)
            (type! b "two "))
          1)
        (type! b "three ")
        (wait-for-log b)
        (check (kept? b)))
      (chmod folder #o700))))

(test "a renamed folder's files with no log still have none"
  (let ([from (undo-log-test/session:home-path "from")] [to (undo-log-test/session:home-path "to")])
    (mkdir from)
    (let ([b (visited "from/a.txt")])
      (files:rename-file from to)
      (test-user:settle)
      (type! b "one ")
      (wait-for-log b)
      (let ([other (visited "to/b.txt")])
        (files:rename-file to from)
        (test-user:settle)
        (type! b "two ")
        (wait-for-log b)
        (check (not (undo-log-test/logs:logged? (files:path other))))))))
