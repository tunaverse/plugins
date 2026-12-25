#!tuna
(import (tuna) (test) (property) (test-runner) (options) (commands) (buffers) (files) (undo) (undo-log)
        (undo-log-test edits) (undo-log-test logs) (undo-log-test steps))

(options:set! undo-log:keep-log? (lambda (path) #t))

(property-cases 60)

(define names 0)

(define (new-path)
  (set! names (+ names 1))
  (undo-log-test/logs:home-path (format "~a.txt" names)))

(define (visited text)
  (let ([path (new-path)])
    (undo-log-test/logs:write-text! path text)
    (files:visit path)))

(define (copy! from to)
  (let ([bytes (call-with-port (open-file-input-port from) get-bytevector-all)])
    (call-with-port (open-file-output-port to)
      (lambda (p) (unless (eof-object? bytes) (put-bytevector p bytes))))))

;; A log does not name its file, so a copy of the two under another name
;; is what a start after a kill at this moment finds.
(define (copy-as-killed! b)
  (let ([from (files:path b)] [to (new-path)])
    (copy! from to)
    (when (undo-log-test/logs:logged? from)
      (copy! (undo-log-test/logs:log-of from) (undo-log-test/logs:log-of to)))
    to))

(define (start-again path)
  (commands:run undo-log-test/steps:rest)
  (files:visit path))

(define (redone-and-session b)
  (let ([redone (undo-log-test/steps:redone b)])
    (list redone (undo-log-test/steps:session b))))

(define (check-each-start limit start steps)
  (let ([b #f])
    (after-case
      (lambda ()
        (when b (buffers:kill! b))
        (options:set! undo:limit (options:default undo:limit))))
    (options:set! undo:limit limit)
    (check-equal? '()
      (test-runner:shown-reports-during
        (lambda ()
          (commands:run undo-log-test/steps:rest)
          (set! b (visited start))
          (for-each
            (lambda (step)
              (cond
                [(eq? (car step) 'save-killed)
                 (let ([left #f] [killed #f] [saves #f])
                   (define (note-left!) (set! left (redone-and-session b)))
                   (undo-log-test/steps:save-killed! files:save-buffer b (cadr step) (caddr step)
                     (lambda (logged)
                       (set! saves logged)
                       (set! killed (copy-as-killed! b))
                       (when (eq? (cadr step) 'before-write) (note-left!))))
                   (test-runner:wait-for-batch)
                   (unless left (note-left!))
                   (let* ([file-text (undo-log-test/logs:read-text killed)] [next (start-again killed)])
                     (buffers:kill! b)
                     (set! b next)
                     (test-runner:wait-for-batch)
                     (let* ([started (redone-and-session b)]
                           [expected (undo-log-test/steps:left-with-file (cadr left) file-text saves)]
                           [texts (cadddr expected)])
                       (check-equal? (list (if (null? (cdr texts)) texts (car left)) expected)
                                     (list (car started) (undo-log-test/steps:with-saved-text (cadr started)))))))]
                [(eq? (car step) 'crash)
                 (undo-log-test/steps:wait-for-writes b)
                 (let ([left (redone-and-session b)])
                   (undo-log-test/steps:take-all! b (cdr step))
                   (let ([next (start-again (copy-as-killed! b))])
                     (buffers:kill! b)
                     (set! b next)
                     (check-equal? left (redone-and-session b))))]
                [else
                 (undo-log-test/steps:take! b step)
                 (test-runner:wait-for-batch)]))
            (append steps '((crash)))))))))

(define start (string-of undo-log-test/steps:letter 0 3))

(define (steps edit . more)
  (list-of (apply weighted (cons 5 edit) (cons 2 (undo-log-test/steps:save-during edit)) (cons 1 undo-log-test/steps:crash) more) 1 20))

(test "the next start shows the text as it was left, with its history"
  (check-property ([start start]
                   [steps (steps undo-log-test/steps:edit (cons 1 undo-log-test/steps:save-killed))])
    (check-each-start (options:default undo:limit) start steps)))

;; A start trims at once what the buffer itself trims only as its next edit
;; ends, or once no save is writing, so a kill during a save leaves the two
;; with different states.
(test "a history trimmed to its limit still gives the next start the text as it was left"
  (check-property ([start start] [steps (steps undo-log-test/steps:separate-edit)])
    (check-each-start 100 start steps)))

(define (run-steps! b steps)
  (for-each (lambda (step) (undo-log-test/steps:take! b step) (test-runner:wait-for-batch)) steps))

(define (shown b) (list (undo-log-test/steps:text b) (buffers:modified? b)))

(define (after-steps steps)
  (let ([b (visited "")])
    (run-steps! b steps)
    b))

;; A log that does not fit its file is set aside with a warning.
(define (set-aside-during thunk)
  (check-equal? '(undo-log) (map condition-who (test-runner:reports-during thunk 1))))

(define (next-after steps)
  (let ([b (after-steps steps)])
    (undo-log-test/steps:wait-for-writes b)
    (start-again (copy-as-killed! b))))

(define (shown-next-after steps)
  (let ([next #f])
    (set-aside-during (lambda () (set! next (next-after steps))))
    (shown next)))

(test "known: files reads back a byte-order mark typed first, or a CR typed before every line feed, as no text, so what is typed after the save is set aside"
  (check-equal? '("" #f) (shown-next-after '((type "\xFEFF;") (save) (type "a"))))
  (check-equal? '("\n" #f) (shown-next-after '((type "\r\n") (save) (type "a")))))

(test "what is typed during a save, after undo has left the text being written, comes back though the history is over its limit"
  (options:set! undo:limit 60)
  (check-equal? '("b" #t) (shown (next-after '((insert 0 "a") (save (undo 1) (insert 0 "b"))))))
  (options:set! undo:limit (options:default undo:limit)))

(define (killed-during-save b point . edits)
  (let ([killed #f])
    (undo-log-test/steps:save-killed! files:save-buffer b point edits (lambda (saves) (set! killed (copy-as-killed! b))))
    killed))

(define (file-and-shown path) (cons (undo-log-test/logs:read-text path) (shown (start-again path))))

(test "what is typed during a save comes back after a kill, once the file is written and before"
  (for-each
    (lambda (limit)
      (options:set! undo:limit limit)
      (check-equal? '("a" "ab" #t) (file-and-shown (killed-during-save (after-steps '((type "a"))) 'after-write '(type "b"))))
      (check-equal? '("" "ab" #t) (file-and-shown (killed-during-save (after-steps '((type "a"))) 'before-write '(type "b")))))
    (list 34 (options:default undo:limit)))
  (options:set! undo:limit (options:default undo:limit)))

(test "a kill after a save wrote the file leaves the buffer unmodified with its history when nothing was typed"
  (let ([b (start-again (killed-during-save (after-steps '((type "a"))) 'after-write))])
    (check-equal? '("a" #f) (shown b))
    (undo-log-test/steps:take! b '(undo 1))
    (check-equal? '("" #t) (shown b))))

(test "a kill during the second of two saves close together gives back all that was typed"
  (for-each
    (lambda (point file)
      (let ([b (after-steps '((type "a")))])
        (undo-log-test/steps:take! b '(save (type "b")))
        (check-equal? (list file "abc" #t) (file-and-shown (killed-during-save b point '(type "c"))))))
    '(before-write after-write) '("a" "ab")))

(test "a save that fails leaves the edits made before and during it to come back"
  (let* ([folder (undo-log-test/logs:home-path "locked")] [path (string-append folder "/a.txt")])
    (mkdir folder)
    (undo-log-test/logs:write-text! path "")
    (let ([b (files:visit path)])
      (undo-log-test/steps:take! b '(type "a"))
      (chmod folder #o555)
      (chmod path #o444)
      (check (guard (c [(not (cancelled? c)) #t]) (undo-log-test/steps:take! b '(save (type "b"))) #f))
      (chmod folder #o755)
      (chmod path #o644)
      (undo-log-test/steps:take! b '(type "c"))
      (undo-log-test/steps:wait-for-writes b)
      (check-equal? '("" "abc" #t) (file-and-shown (copy-as-killed! b))))))

(test "a file another program changed after a kill during a save is shown as it is, and the log of the edits is set aside"
  (for-each
    (lambda (point edits)
      (let ([killed (apply killed-during-save (after-steps '((type "a"))) point edits)])
        (undo-log-test/logs:write-text! killed "other")
        (set-aside-during (lambda () (check-equal? '("other" #f) (shown (start-again killed)))))
        (undo-log-test/steps:wait-for-writes (files:buffer-visiting killed))
        (check (file-exists? (string-append (undo-log-test/logs:log-of killed) ".stale")))))
    '(before-write before-write after-write) '(() ((type "b")) ((type "b")))))

(test "after a kill during a save, an undo to the text saved before counts as an unsaved edit"
  (let ([b (start-again (killed-during-save (after-steps '((type "a"))) 'after-write))])
    (undo-log-test/steps:take! b '(undo 1))
    (undo-log-test/steps:wait-for-writes b)
    (let ([killed (copy-as-killed! b)])
      (undo-log-test/logs:write-text! killed "other")
      (set-aside-during (lambda () (check-equal? '("other" #f) (shown (start-again killed))))))))

(test "a file whose text is put back to an earlier saved one after a kill during a save shows the newest edits, unsaved"
  (let ([b (after-steps '((type "a") (save) (type "b") (save) (type "c")))])
    (let ([killed (killed-during-save b 'after-write '(type "d"))])
      (undo-log-test/logs:write-text! killed "a")
      (check-equal? '("a" "abcd" #t) (file-and-shown killed)))))

(test "a kill halfway through writing a file in place shows what the file holds and sets the log aside"
  (let ([killed (killed-during-save (after-steps '((type "one two"))) 'before-write '(type "!"))])
    (undo-log-test/logs:write-text! killed "one")
    (set-aside-during (lambda () (check-equal? '("one" #f) (shown (start-again killed)))))))

(test "a kill during a save under another name shows the text written there, and the old name keeps every edit"
  (let* ([b (after-steps '((type "a")))] [from (files:path b)] [old (new-path)] [new (new-path)] [to (new-path)])
    (undo-log-test/steps:save-killed! (lambda (b) (files:write-file to b)) b 'after-write '((type "b") (type "c"))
      (lambda (saves)
        (copy! from old)
        (copy! (undo-log-test/logs:log-of from) (undo-log-test/logs:log-of old))
        (copy! to new)
        (check (not (undo-log-test/logs:logged? to)))))
    (check-equal? '(("" "abc" #t) ("a" "a" #f)) (list (file-and-shown old) (file-and-shown new)))))

(test "a buffer killed while its save writes opens at the text saved"
  (let* ([b (after-steps '((type "a")))] [path (files:path b)])
    (undo-log-test/steps:save-during! b (lambda () (buffers:kill! b)))
    (check-equal? '("a" "a" #f) (file-and-shown path))))

(define (known-after-kill text edits)
  (let ([path (new-path)])
    (undo-log-test/logs:write-text! path text)
    (let ([b (files:visit path)])
      (undo-log-test/steps:take! b '(insert 0 "é"))
      (cdr (file-and-shown (apply killed-during-save b 'after-write edits))))))

(test "a kill during a save of a file with CR LF line ends or a byte-order mark gives back what was typed"
  (check-equal? '("éone\ntwo\n" #f) (known-after-kill "one\r\ntwo\r\n" '()))
  (check-equal? '("éone\n" #f) (known-after-kill "\xFEFF;one\n" '()))
  (check-equal? '("éone\n!" #t) (known-after-kill "\xFEFF;one\r\n" '((type "!")))))

(define (replaced text at with)
  (let ([at (mod at (string-length text))])
    (string-append (substring text 0 at) with (substring text (+ at 1) (string-length text)))))

(test "a change another program makes to the file after a kill during a save is never taken for a save"
  (property-cases 25)
  (check-property ([start (string-of undo-log-test/steps:letter 1 6)] [edits (list-of undo-log-test/steps:separate-edit 1 6)]
                   [typed (list-of undo-log-test/steps:separate-edit 0 2)] [at (integer-in 0 40)] [with (string-of undo-log-test/steps:letter 0 2)])
    (let ([b (visited start)])
      (for-each (lambda (step) (undo-log-test/steps:take! b step)) edits)
      (let* ([killed (apply killed-during-save b 'after-write typed)] [texts (cadddr (undo-log-test/steps:session b))]
             [file-text (undo-log-test/logs:read-text killed)])
        (assume (> (string-length file-text) 0))
        (let ([changed (replaced file-text at with)])
          (assume (not (member changed texts)))
          (undo-log-test/logs:write-text! killed changed)
          (test-runner:shown-reports-during
            (lambda ()
              (let ([next (start-again killed)])
                (check-equal? (list changed #f '(0 0 (0 #f)) (list changed)) (undo-log-test/steps:session next))
                (undo-log-test/steps:wait-for-writes next)
                (for-each buffers:kill! (list b next))))))))))

(test "after the next start, redo takes the branch undo last left"
  (let ([next (next-after '((insert 0 "a") (undo 1) (insert 0 "b") (go-to 1) (undo 1)))])
    (undo-log-test/steps:take! next '(redo 1))
    (check-equal? '("a" #t) (shown next))))
