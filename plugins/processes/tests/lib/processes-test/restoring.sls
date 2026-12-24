#!tuna
(plugin (processes-test restoring))
(import (processes))

;; A test's file runs once the configuration has loaded, later than a
;; plugin takes its programs back, so this task stands for a plugin that
;; still does until the file has.
(define %release #f)

(define (release!) (%release void))

(define (fail!) (%release (lambda () (error 'restoring "cannot take the programs back"))))

(define (restoring?) (and %release #t))

(call-as-owner '(processes-test holding)
  (lambda ()
    (spawn-task
      (lambda (restore)
        (processes:held)
        (suspend (lambda (resume) (set! %release resume)))))))
