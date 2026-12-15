(import (tuna) (test) (test-runner) (test-browser) (cdp page) (commands) (keys) (views) (layout) (editing) (minibuffer) (completion)
        (completion-list) (web-test relay) (views-test settled))

(define page (test-browser:open (page-options [width 700] [height 600]) web-test/relay:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(define answer 'waiting)

(commands:define-command (read-word)
  "Reads one of three words and keeps it."
  (set! answer (completion:read "Word: " (list (completion:source (candidates '#("alpha" "apple" "banana")))) #f)))

(keys:bind! keys:global "C-c w" read-word)

(define (count-line) (test-browser:call (lambda () (map element-text (page-query page ".completion-list-count")))))

;; The questions the page's scrollers have answered.
(define (answers)
  (length (filter (lambda (body) (and (string? body) (string-contains body "\"q\":")))
                  (vector->list (evaluate "window.__relay.log")))))

(define (string-contains s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

(test "Down and Up in a read that lists its candidates select the next and the one before, and ask the page nothing about the prompt's rows: the list takes the keys from the commands that move by rows"
  (test-browser:press! page "C-c w")
  (test-runner:wait-until (lambda () (equal? '("1/3") (count-line))) count-line)
  (let ([before (answers)])
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (test-browser:press! page "<down>")
          (check-equal? '("2/3") (count-line))
          (test-browser:press! page "<down>")
          (check-equal? '("3/3") (count-line))
          (test-browser:press! page "<up>")
          (check-equal? '("2/3") (count-line)))))
    (check-equal? before (answers)))
  (test-browser:press! page "RET")
  (check-equal? "apple" answer))
