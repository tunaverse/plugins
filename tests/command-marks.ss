#!tuna
(import (tuna) (test) (test-runner) (plugins-test) (commands) (keys) (modes) (tables))

;; start and console take over the process they are loaded in.
(define plugins
  (remp (lambda (name) (memq name '(start console)))
    (map string->symbol
      (filter (lambda (name) (file-exists? (format "~a/~a/src/~a.sls" (test-runner:plugins-folder) name name)))
        (directory-list (test-runner:plugins-folder))))))

(define reports
  (test-runner:reports-during
    (lambda ()
      (plugins-test:load-configuration! (cons '(import (tuna)) (map (lambda (name) `(use-plugin ,name)) plugins))))))

(define (global-commands)
  (let ([found (make-eq-hashtable)])
    (let walk ([keymap keys:global] [path '()])
      (unless (memq keymap path)
        (for-each
          (lambda (entry)
            (let ([v (cdr entry)])
              (cond
                [(tables:table? v) (walk v (cons keymap path))]
                [(commands:command? v) (eq-hashtable-set! found v #t)])))
          (tables:entries keymap))))
    found))

(define (unplaced)
  (let ([global (global-commands)])
    (filter
      (lambda (name)
        (let ([command (commands:command-named name)])
          (and (eq? 'unmarked (tables:ref commands:command-modes command 'unmarked))
               (eq? #t (modes:command-modes command))
               (not (eq-hashtable-contains? global command)))))
      (commands:public-command-names))))

(test "every plugin loads beside the others"
  (check-equal? '() (map (lambda (c) (call-with-string-output-port (lambda (p) (display-condition c p)))) reports)))

(test "each command that no key of its plugin places, in a mode or everywhere, says in commands:command-modes where M-x offers it"
  (check-equal? '() (unplaced)))
