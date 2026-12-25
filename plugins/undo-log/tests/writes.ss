#!tuna
(import (tuna) (test) (test-user) (options) (buffers) (document) (files) (hooks) (undo) (undo-log-test session) (undo-log-test logs))

(define names 0)

(define (new-file!)
  (set! names (+ names 1))
  (let ([path (undo-log-test/session:home-path (format "write-~a.txt" names))])
    (undo-log-test/logs:write-text! path "echo\n")
    (files:visit path)))

(define (type! b text) (buffers:replace! b 1 1 text))
(define (text b) (document:text (buffers:document b)))
(define (disk b) (undo-log-test/logs:read-text (files:path b)))
(define (kept? b) (exists (lambda (entry) (and (entry b) #t)) (hooks:entries files:unsaved-kept)))

(define (during-write! edit!)
  (define (entry b)
    (hooks:remove! files:write-begins entry)
    (spawn-task (lambda (restore) (edit!))))
  (hooks:add! files:write-begins entry))

;; What the next start does: it takes the file's text and goes from the
;; saved state to the last.
(define (rebuilds? b)
  (let ([last (car (undo:history b))] [saved (cadr (undo:history b))])
    (and saved
         (begin
           (undo:go-to! b saved)
           (let ([fits? (and (string=? (text b) (disk b)) (not (buffers:modified? b)))])
             (undo:go-to! b last)
             fits?)))))

(define (save-during! b edit!)
  (type! b "one ")
  (test-user:settle)
  (during-write! edit!)
  (files:save-buffer b)
  (test-user:settle)
  (check-equal? "one echo\n" (disk b)))

(test "a key typed during a write, and what follows it, can be rebuilt from the file"
  (let ([b (new-file!)])
    (save-during! b (lambda () (type! b "two ")))
    (type! b "three ")
    (test-user:settle)
    (check-equal? '("three two one echo\n" #t #t #t) (list (text b) (buffers:modified? b) (kept? b) (rebuilds? b)))))

(test "undo during a write to the text saved before leaves the buffer modified, and what follows can be rebuilt"
  (let ([b (new-file!)])
    (save-during! b (lambda () (undo:go-to! b 0)))
    (check-equal? '("echo\n" #t) (list (text b) (buffers:modified? b)))
    (type! b "three ")
    (test-user:settle)
    (check-equal? '("three echo\n" #t #t) (list (text b) (kept? b) (rebuilds? b)))))

(test "undo and redo during a write, back to the text written, leave the buffer unmodified"
  (let ([b (new-file!)])
    (save-during! b (lambda () (undo:go-to! b 0) (undo:go-to! b 1)))
    (check-equal? '("one echo\n" #f) (list (text b) (buffers:modified? b)))
    (type! b "two ")
    (test-user:settle)
    (check-equal? '("two one echo\n" #t #t) (list (text b) (kept? b) (rebuilds? b)))))

(test "a silent edit during a write leaves the buffer modified, though its history is where the write began"
  (define (silently! b text) (buffers:with-silent-edits b (type! b text)))
  (let ([b (new-file!)])
    (save-during! b (lambda () (silently! b "S")))
    (check-equal? '("Sone echo\n" #t) (list (text b) (buffers:modified? b))))
  (let ([b (new-file!)])
    (save-during! b (lambda () (type! b "t") (silently! b "S") (undo:go-to! b 1)))
    (check-equal? '("Sone echo\n" #t) (list (text b) (buffers:modified? b)))))

(test "after a save with nothing typed during it, a history stays within its limit"
  (let ([b (new-file!)])
    (buffers:with-buffer b (options:set-local! undo:limit 1000))
    (save-during! b void)
    (for-each
      (lambda (i)
        (undo-log-test/logs:write-text! (files:path b) (string-append (make-string 100 (integer->char (+ 97 i))) "\n"))
        (files:revert-from-file b)
        (test-user:settle))
      (iota 20))
    (check (<= (length (cddr (undo:history b))) 6))))

(test "a history that starts again during a write is not said to keep the edits"
  (let ([b (new-file!)])
    (save-during! b (lambda () (undo:forget! b) (type! b "two ")))
    (check-equal? '("two one echo\n" #t #f) (list (text b) (buffers:modified? b) (kept? b)))))

(test "a silent edit during a write is not said to be kept, until the next save"
  (let ([b (new-file!)])
    (save-during! b
      (lambda ()
        (type! b "two ")
        (buffers:set-silent! b #t)
        (type! b "silent ")
        (buffers:set-silent! b #f)))
    (check (not (kept? b)))
    (files:save-buffer b)
    (type! b "three ")
    (test-user:settle)
    (check (kept? b))))

(test "a save inside an edit group, with a key during the write, is not said to keep the edits"
  (let ([b (new-file!)])
    (undo:with-edit-group b (save-during! b (lambda () (type! b "two "))))
    (test-user:settle)
    (check-equal? '("two one echo\n" #t #f) (list (text b) (buffers:modified? b) (kept? b)))))

(test "a save that fails leaves no mark for a revert to take"
  (let* ([b (new-file!)] [folder (undo-log-test/session:home-path "locked")] [path (string-append folder "/a.txt")])
    (mkdir folder)
    (undo-log-test/logs:write-text! path "echo\n")
    (let ([b (files:visit path)])
      (type! b "one ")
      (test-user:settle)
      (chmod path #o444)
      (chmod folder #o555)
      (check (guard (c [(not (cancelled? c)) #t]) (files:save-buffer b) #f))
      (chmod folder #o755)
      (chmod path #o644)
      (files:revert-from-file b)
      (test-user:settle)
      (type! b "three ")
      (test-user:settle)
      (check-equal? '("three echo\n" #t #t) (list (text b) (kept? b) (rebuilds? b))))))
