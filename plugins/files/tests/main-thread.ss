#!tuna
(import (tuna) (test) (test-runner) (buffers) (files) (files-test))

(define main-thread (get-thread-id))

(define calls '())

;; Chez's own disk procedures, which every plugin's code calls through
;; their symbols.
(define procedures
  '(file-exists? file-regular? file-directory? file-symbolic-link? get-mode chmod directory-list mkdir rename-file delete-file
    delete-directory file-modification-time file-change-time file-access-time open-file-input-port open-file-output-port
    open-input-file open-output-file call-with-input-file call-with-output-file))

(define set-chez! (eval '($primitive $set-top-level-value!) (scheme-environment)))

(define originals (map (lambda (name) (cons name (eval name (scheme-environment)))) procedures))

(define (noting name procedure)
  (lambda arguments
    (when (and (eqv? main-thread (get-thread-id)) (string? (car arguments)) (files:renamed-path (car arguments) (files-test:expand "~/disk") ""))
      (set! calls (cons name calls)))
    (apply procedure arguments)))

(define (calls-during thunk)
  (set! calls '())
  (dynamic-wind
    (lambda () (for-each (lambda (o) (set-chez! (car o) (noting (car o) (cdr o)))) originals))
    thunk
    (lambda () (for-each (lambda (o) (set-chez! (car o) (cdr o))) originals)))
  calls)

(test "a visit and a save ask the disk nothing on the main thread"
  (files-test:folder! "~/disk")
  (files-test:write-text! "~/disk/a.txt" "a\n")
  (check-equal? '(file-exists?) (calls-during (lambda () (file-exists? (files-test:expand "~/disk/a.txt")))))
  (let ([b #f])
    (check-equal? '() (calls-during (lambda () (set! b (files:visit "~/disk/a.txt")))))
    (buffers:replace! b 1 1 "b")
    (check-equal? '() (calls-during (lambda () (files:save-buffer b))))
    (check-equal? '() (calls-during (lambda () (files:visit "~/disk/a.txt"))))
    (check-equal? '() (calls-during (lambda () (files:visit "~/disk/new.txt"))))
    (check-equal? "ba\n" (files-test:read-text "~/disk/a.txt"))))
