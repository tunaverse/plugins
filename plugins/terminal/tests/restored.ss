#!tuna
(import (tuna) (test) (test-runner) (hooks) (buffers) (processes) (terminal))

(define calls 0)

(hooks:add! terminal:restored (lambda () (set! calls (+ calls 1))))

(define restore! (eval-in-module '%restore! '(terminal)))

(define (refusing next) (error 'restored "no holders to ask"))

(define (refusing-to-start next . arguments) (error 'restored "no programs"))

(define saved! (eval-in-module '(lambda (entries) (saved:set! %terminals entries)) '(terminal)))

(define (calls-of-a-restore!)
  (set! calls 0)
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (restore!)
                      (test-runner:wait-until (lambda () (> calls 0)))
                      (test-runner:wait-for-batch)))])
    (list calls (map condition-message reported))))

;; The restore that loading terminal began.
(test-runner:wait-until (lambda () (> calls 0)))

(test "terminal:restored is called once with nothing to take back, with holders that cannot be asked, and after a restore that raised"
  (check-equal? '(1 ()) (calls-of-a-restore!))
  (advice-add! processes:held-anywhere refusing)
  (check-equal? '(1 ("no holders to ask")) (calls-of-a-restore!))
  (advice-remove! processes:held-anywhere refusing)
  (saved! (list (vector "*broken*" "0123456789abcdef" #f "/tmp" 'semi-char)))
  (advice-add! processes:start refusing-to-start)
  (check-equal? '(1 ("no programs")) (calls-of-a-restore!))
  (advice-remove! processes:start refusing-to-start))
