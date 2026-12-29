#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (saved) (hooks) (pi client) (chat) (pi) (test-pi))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (saved-text module name)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file module name))])
    (if (file-exists? file) (call-with-input-file file get-string-all) "")))

(define (holds? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (forgotten? module name) (not (holds? (saved-text module name) "\"*gone*\"")))

(test "at the first idle what is saved under a name no buffer has or is promised goes, and what the chats' names hold stays"
  (test-runner:wait-until (lambda () (= 3 (length (pi/client:chats)))))
  (test-user:settle)
  (timers:set-idle! #t)
  (test-runner:wait-until (lambda () (and (forgotten? '(views) 'histories) (forgotten? '(buffers) 'saved-order))))
  (check (holds? (saved-text '(views) 'histories) "*pi: ")))

(call-with-output-file "during" (lambda (p) (void)) (quote replace))

;; The test that started this Tuna kills it here.
(test-runner:wait-until (lambda () #f))
