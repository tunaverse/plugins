#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (json) (buffers) (layout) (files) (minibuffer) (completion)
        (completion-list) (buffer-picker) (editing) (web-test relay) (views-test settled) (files-test))

(define page (test-browser:open (page-options [width 700] [height 600]) web-test/relay:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (questions) (test-browser:call (lambda () (map element-text (page-query page ".minibuffer-question")))))

(define question "Buffer kept.txt has unsaved text; kill anyway? [y]es, [n]o, or [s]ave and then kill ")

(define (visit!)
  (files-test:write-text! "~/kept.txt" "one\ntwo\nthree\n")
  (let ([b (files:visit "~/kept.txt")])
    (layout:switch-to-buffer b)
    (buffers:replace! b 1 1 "x")
    (test-browser:wait-for-applied page)
    b))

(define (ask!)
  (test-browser:press! page "C-x k RET")
  (test-runner:wait-until (lambda () (equal? (list question) (questions))) questions))

(define (failures thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

;; What the page has posted since FROM, in the order made: a key, or
;; the state its scroller answered a question with.
(define (posted from)
  (let loop ([bodies (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))] [acc '()])
    (if (null? bodies)
        (reverse acc)
        (let* ([post (string->json (car bodies))]
               [event (assoc "event" post)] [report (assoc "report" post)]
               [q? (and report (pair? (cdr report)) (assoc "q" (cdr report)))])
          (loop (cdr bodies)
                (cond
                  [(and event (pair? (cdr event)) (equal? "key" (cdr (assoc "type" (cdr event))))) (cons 'key acc)]
                  [q? (cons (string->symbol (cdr (assoc "state" (cdr report)))) acc)]
                  [else acc]))))))

(test "Down and Up at the one-key question about a modified buffer say that the buffer ends and begins, as with no question, and the question goes on waiting for its key"
  (let ([kept (visit!)])
    (ask!)
    (check-equal? '((editing:next-line "end of buffer")) (failures (lambda () (test-browser:press! page "<down>"))))
    (check-equal? '((editing:previous-line "beginning of buffer")) (failures (lambda () (test-browser:press! page "<up>"))))
    (check-equal? (list (list question) #t) (list (questions) (buffers:live? kept)))
    (test-browser:press! page "n")
    (check-equal? '(() #t) (list (questions) (buffers:live? kept)))
    (buffers:kill! kept)))

(test "a key that answers the question, typed behind Down while the page's word of where Down lands is on its way, answers it once Down has ended"
  (let ([kept (visit!)] [from (evaluate "window.__relay.log.length")] [held (lambda () (vector-length (relay "bodies()")))])
    (ask!)
    (relay "hold('\"q\":')")
    (let ([reports (failures
                     (lambda ()
                       (test-browser:press! page "<down>")
                       (test-runner:wait-until (lambda () (= 1 (held))))
                       (test-browser:press! page "y")
                       (check-equal? (list 1 (list question) #t) (list (held) (questions) (buffers:live? kept)))
                       (relay "hold(null)")
                       (relay "send(0)")))])
      (check-equal? '((editing:next-line "end of buffer")) reports))
    (test-runner:wait-until (lambda () (not (buffers:live? kept))))
    (test-browser:wait-for-applied page)
    (check-equal? '((key key key key end key) ()) (list (posted from) (questions)))))
