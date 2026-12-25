#!tuna
(import (tuna) (test) (property) (test-runner) (test-user) (options) (buffers) (document) (undo)
        (undo-log disk) (undo-test edits) (buffers-test edits))

(define some-text
  (string-of (element-of (string->list "ab \n\"\\|#(λ\x0;")) 0 4))

(define (length-of b) (string-length (undo-test/edits:text b)))

(define (ids b) (map car (cddr (undo:history b))))

;; A position counts the root's opening, a string index does not.
(define (position b) (integer-in 1 (+ (length-of b) 1)))

(define (log-bytes file bytes)
  (call-with-port (open-file-output-port file (file-options no-fail))
    (lambda (p) (put-bytevector p bytes))))

(define (taken-after taken records)
  (cond
    [(not records) taken]
    [(and (pair? records) (eq? (caar records) 'undo-history)) records]
    [else (append taken records)]))

(define (no-further? reports)
  (or (null? reports)
      (equal? reports '((undo:undo "no further undo information")))
      (equal? reports '((undo:redo "no further redo information")))))

(define (buffer-of name content)
  (buffers-test/edits:killed-after-case (buffers:make (buffers:free-name name) content)))

(define (text-at b id)
  (undo:go-to! b id)
  (undo-test/edits:text b))

(define (history-from records)
  (let-values ([(h fits?) (undo:records->history records)])
    (check fits?)
    h))

;; A case averages eight steps, so a history a limit has trimmed, or one
;; taken with a group open, comes up in few of them.
(property-cases 2000)

(test "the records of a history, written to bytes and read back, give back the text of every state and what redo gives from it"
  (check-property ([start some-text]
                   [limit (element-of '(4000000 200 400))])
    (test-user:press! "C-g")
    (options:set! undo:limit limit)
    (after-case (lambda () (options:unset! undo:limit)))
    (let* ([b (buffer-of "*history*" start)]
           [taken '()]
           ;; Each state's text as last seen current, which only a silent
           ;; edit changes afterwards.
           [seen (make-eqv-hashtable)]
           [silenced? #f])
      (define (take!) (set! taken (taken-after taken (undo:take-records! b))))
      (define (see!) (hashtable-set! seen (car (undo:history b)) (undo-test/edits:text b)))
      (define (move b command n)
        (check (no-further? (undo-test/edits:reports-during (lambda () (undo-test/edits:run-in b command n))))))
      (take!)
      (see!)
      (do-steps 25
        [(insert [at (position b)] [s some-text])
         (undo-test/edits:run-in b undo-test/edits:insert at s)]
        [(delete [at (position b)] [n (integer-in 0 4)])
         (undo-test/edits:run-in b undo-test/edits:delete at (min (+ at n) (+ (length-of b) 1)))]
        ;; Typing joins one group, which a small limit would refuse with a
        ;; warning.
        [(type [s some-text]) (where (= limit 4000000))
         (undo-test/edits:run-in b undo-test/edits:type s)]
        ;; Records taken while a group is open get the rest of it later.
        [(group [at (position b)] [s some-text] [t some-text] [taken-between boolean])
         (undo:with-edit-group b
           (buffers:replace! b at at s)
           (when taken-between (take!))
           (buffers:replace! b 1 1 t)
           (buffers:replace! b (+ (string-length t) 1) (+ (string-length t) 1) s))]
        [(undo [n (integer-in 1 3)])
         (move b undo:undo n)]
        [(redo [n (integer-in 1 3)])
         (move b undo:redo n)]
        [(go-to [id (element-of (ids b))])
         (undo:go-to! b id)]
        [(silent-edit [at (position b)] [n (integer-in 0 3)] [s some-text])
         (set! silenced? #t)
         (buffers:with-silent-edits b
           (buffers:replace! b at (min (+ at n) (+ (length-of b) 1)) s))]
        [(take-records)
         (take!)]
        [(end-batch)
         (test-runner:wait-for-batch)]
        [always (see!)])
      (take!)
      (let* ([bytes (records->bytes taken)]
             [file (string-append (getenv "HOME") "/history-records")])
        (log-bytes file bytes)
        (let-values ([(records torn?) (read-log file)])
          (check-equal? #f torn?)
          (check-equal? bytes (records->bytes records))
          (let* ([states (ids b)]
                 [current (undo-test/edits:text b)]
                 [copy (buffer-of "*copy*" current)]
                 [apart (history-from records)])
            (check (undo:install! copy (history-from records) (buffers:version copy)))
            (check-equal? states (ids copy))
            (for-each
              (lambda (id)
                (let ([text (text-at b id)])
                  (unless silenced?
                    (check-equal? (hashtable-ref seen id text) text))
                  (check-equal? text (text-at copy id))
                  (let ([given (undo:current-document apart id (document:from-datum (list 'buffers:text '() text)))])
                    (check-equal? current (and given (document:text given)))))
                (for-each (lambda (b) (move b undo:redo 1)) (list b copy))
                (check-equal? (undo-test/edits:text b) (undo-test/edits:text copy)))
              states)))))))
