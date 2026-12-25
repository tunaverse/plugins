#!tuna
(plugin (undo-log-test steps))
(import (test-runner) (hooks) (commands) (buffers) (document) (files) (undo) (property) (undo-log-test edits))

;; files reads a byte-order mark, and a CR before every line feed, as no
;; part of the text, so neither is typed; a test in next-start.ss shows
;; what becomes of them.
(define letter (such-that (lambda (c) (not (memv c '(#\xFEFF #\return)))) char))

(define index (integer-in 0 40))

(define type (tuple (constant 'type) (string-of letter 1 2)))

;; Every group these make is small, where typing joins the group before.
(define separate-edit
  (one-of
    (tuple (constant 'insert) index (string-of letter 1 3))
    (tuple (constant 'delete) index (integer-in 1 4))
    (tuple (constant 'undo) (integer-in 1 3))
    (tuple (constant 'redo) (integer-in 1 3))
    (tuple (constant 'go-to) index)))

(define edit (weighted (cons 1 type) (cons 2 separate-edit)))

(define (followed-by name edits) (mapped (lambda (edits) (cons name edits)) edits))

(define (save-during edit) (followed-by 'save (list-of edit 0 2)))
(define crash (followed-by 'crash (list-of separate-edit 0 1)))
(define end (one-of (followed-by 'exit (list-of edit 0 1)) crash))

(commands:define-command (rest)
  "Does nothing, so that the next command does not go on from the one before."
  (void))

(define (text b) (document:text (buffers:document b)))

(define (place b i)
  (+ 1 (mod i (- (document:length (buffers:document b)) 1))))

(define (undoable b)
  (let ([h (undo:history b)])
    (let loop ([id (car h)] [n 0])
      (let ([parent (cadr (assv id (cddr h)))])
        (if parent (loop parent (+ n 1)) n)))))

(define (redoable? b)
  (let ([h (undo:history b)])
    (exists (lambda (state) (eqv? (cadr state) (car h))) (cddr h))))

(define (take! b step)
  (define (run command . arguments) (apply undo-log-test/edits:run-in b command arguments))
  (case (car step)
    [(type) (run undo-log-test/edits:type (cadr step))]
    [(insert) (run undo-log-test/edits:insert (place b (cadr step)) (caddr step))]
    [(delete)
     (let* ([start (place b (cadr step))] [end (min (+ start (caddr step)) (undo-log-test/edits:end b))])
       (when (< start end) (run undo-log-test/edits:delete start end)))]
    [(undo)
     (let ([n (min (cadr step) (undoable b))])
       (when (> n 0) (run undo:undo n)))]
    [(redo)
     (let loop ([n (cadr step)])
       (when (and (> n 0) (redoable? b))
         (run undo:redo 1)
         (loop (- n 1))))]
    [(go-to)
     (let ([states (cddr (undo:history b))])
       (undo:go-to! b (car (list-ref states (mod (cadr step) (length states))))))]
    [(save) (save-during! b (lambda () (take-all! b (cdr step))))]))

(define (take-all! b steps) (for-each (lambda (step) (take! b step)) steps))

;; An entry of files:write-begins may not edit, so a task it starts does,
;; which runs once the save waits for its job.
(define (save-during! b edit!)
  (let ([typing #f])
    (define (start-typing! b) (set! typing (spawn-task (lambda (restore) (edit!)))))
    (hooks:add! files:write-begins start-typing!)
    (files:save-buffer b)
    (hooks:remove! files:write-begins start-typing!)
    (when typing (test-runner:join typing))))

;; A log's reads and writes keep their order, so once files has read the
;; file through undo-log, every earlier write of its log is on the disk.
;; A log that does not fit its file is set aside after the first read, and
;; so before the second.
(define (wait-for-writes b)
  (test-runner:wait-for-batch)
  (files:read-document (files:path b))
  (files:read-document (files:path b)))

(define (session b)
  (let* ([h (undo:history b)] [shown (list (text b) (buffers:modified? b) (undo-log-test/edits:tree b))]
         [texts (map (lambda (state) (undo:go-to! b (car state)) (text b)) (cddr h))])
    (undo:go-to! b (car h))
    (append shown (list texts))))

;; An exit waits only so long for the disk, and says when it stopped
;; waiting: what a slow disk did not take is then lost, as it said.
(define (writes-finished? errors)
  (let ([said "did not finish within"])
    (let loop ([i (- (string-length errors) (string-length said))])
      (or (< i 0)
          (and (not (string=? said (substring errors i (+ i (string-length said))))) (loop (- i 1)))))))

(define (write-session! b file) (call-with-output-file file (lambda (p) (write (session b) p))))

;; What redo gives from each state, parents first, since undo from a child
;; is what redo then follows: these moves change it, as session's do.
(define (redone b)
  (let ([h (undo:history b)])
    (let loop ([states (cddr h)] [texts '()])
      (if (null? states)
          (begin
            (undo:go-to! b (car h))
            (reverse texts))
          (begin
            (undo:go-to! b (caar states))
            (take! b '(redo 1))
            (loop (cdr states) (cons (text b) texts)))))))
