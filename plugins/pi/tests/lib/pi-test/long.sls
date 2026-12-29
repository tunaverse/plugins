#!tuna
(plugin (pi-test long))
(import (tuna) (test-pi))

(define (entries name n from parent)
  (let loop ([i from] [parent parent] [acc '()])
    (if (= i (+ from n))
        (reverse acc)
        (let ([asked (format "q~a" i)] [answered (format "a~a" i)])
          (loop (+ i 1) answered
            (cons* (test-pi:entry answered asked
                     (test-pi:assistant-message "stop"
                       (test-pi:text-block (format "~a answer **~a** begins\n\n- one of ~a\n- two of ~a\n\n```sh\nmake ~a\n```\n\n~a answer ~a ends" name i i i i name i))))
                   (test-pi:entry asked parent (test-pi:user-message (format "~a question ~a" name i)))
                   acc))))))

(define (save! session name)
  (test-pi:save-session! session (entries name 12 1 #f)))

;; What get_entries is answered with, for a test that holds the answer.
(define answer
  (case-lambda
    [(name) (answer name 12)]
    [(name n) `(("entries" . ,(list->vector (entries name n 1 #f))) ("leafId" . ,(format "a~a" n)))]))
