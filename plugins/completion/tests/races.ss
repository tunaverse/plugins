#!tuna
(import (tuna) (test) (test-user) (test-runner) (jobs) (buffers) (minibuffer) (completion) (editing) (completion-test sessions) (minibuffer-test reading))

(import (completion-list))

(define items (list->vector (map (lambda (i) (format "item-~a" i)) (iota 20000))))

(define (contains? text piece)
  (let loop ([i 0])
    (and (<= (+ i (string-length piece)) (string-length text))
         (or (string=? (substring text i (+ i (string-length piece))) piece) (loop (+ i 1))))))

(define (completions-buffers)
  (filter (lambda (name) (contains? name "*Completions")) (map buffers:name (buffers:all))))

(define (quit! r)
  (test-user:press! "C-g")
  (check-raises cancelled? (minibuffer-test/reading:result r)))

(test "keys typed faster than a job matches keep only the newest input's matches, exactly those of the final input"
  (let* ([r (minibuffer-test/reading:start! (lambda () (completion:read "Item: " (list (completion:source (candidates items) (styles (list completion:substring)))) #f)))]
         [s (completion-test/sessions:session)])
    (test-user:type! "1234")
    (completion-test/sessions:wait-matches s)
    (check-equal? '("item-1234" "item-11234" "item-12340" "item-12341" "item-12342" "item-12343" "item-12344" "item-12345"
                    "item-12346" "item-12347" "item-12348" "item-12349")
      (completion-test/sessions:texts s))
    (test-user:press! "DEL DEL")
    (test-user:type! "99")
    (completion-test/sessions:wait-matches s)
    (check-equal? 12 (length (completion-test/sessions:texts s)))
    (check (for-all (lambda (text) (contains? text "1299")) (completion-test/sessions:texts s)))
    (quit! r)))

(jobs:define-worker (one-at-a-time count emit receive)
  (let ([n (car (receive))])
    (do ([i 0 (+ i 1)]) ((= i count)) (emit (cons n (vector (format "item-~a" i)))))))

(test "a job that emits its candidates one at a time has every one matched, in order once it ends, while typing keeps the newest input's"
  (let* ([r (minibuffer-test/reading:start! (lambda () (completion:read "Item: " (list (completion:source (job one-at-a-time 5000) (styles (list completion:substring)))) #f)))]
         [s (completion-test/sessions:session)])
    (test-user:type! "49")
    (completion-test/sessions:wait-matches s)
    (let ([found (completion-test/sessions:texts s)])
      (check-equal? 199 (length found))
      (check-equal? '("item-49" "item-149" "item-249" "item-349") (list-head found 4))
      (check-equal? found
        (list-sort (lambda (a b) (or (< (string-length a) (string-length b)) (and (= (string-length a) (string-length b)) (string<? a b)))) found)))
    (test-user:press! "DEL DEL")
    (completion-test/sessions:wait-matches s)
    (check-equal? 5000 (length (completion-test/sessions:texts s)))
    (quit! r)))

(test "a storm of quits while reads over a job start, match and end leaves no session, prompt or list behind"
  (let* ([stop #f]
         [askers (map (lambda (i)
                        (spawn-task
                          (lambda (restore)
                            (let loop ([n 0])
                              (unless (or stop (= n 100))
                                (guard (c [(cancelled? c) #f])
                                  (completion:read "Storm: " (list (completion:source (candidates items))) #f))
                                (loop (+ n 1)))))))
                      (iota 3))]
         [drop-quits (lambda (next c) (unless (cancelled? c) (next c)))])
    (advice-add! report drop-quits)
    (let loop ([n 0])
      (unless (= n 200)
        (test-user:type! (string (string-ref "0123456789" (mod n 10))))
        (when (= (mod n 3) 0) (for-each (lambda (t) (cancel-task t)) askers))
        (loop (+ n 1))))
    (set! stop #t)
    (for-each (lambda (t) (cancel-task t)) askers)
    (test-runner:wait-until (lambda () (for-all (lambda (t) (eq? (task-state t) 'done)) askers)))
    (test-user:settle)
    (advice-remove! report drop-quits)
    (check-equal? #f (completion-test/sessions:session))
    (check-equal? #f (minibuffer:current-prompt))
    (check-equal? '() (completions-buffers))
    (check-equal? '() (test-user:elements (test-user:screen) "completion-list"))))

(define (after-slash input)
  (let loop ([i (string-length input)])
    (cond [(= i 0) 0] [(char=? (string-ref input (- i 1)) #\/) i] [else (loop (- i 1))])))

;; It answers a prefix only when the next value comes, a newer prefix or
;; release, so its answer to the first prefix comes after the second is
;; sent, as a slow job's queued answer does.
(jobs:define-worker (held-answers input emit receive)
  (let loop ([held (receive)])
    (let ([next (receive)])
      (for-each (lambda (v) (emit (cons (car held) v)))
                (list 'clear (vector (string-append "under-" (cdr held))) 'done))
      (loop (if (pair? next) next (receive))))))

(test "a job's answer to an older prefix, coming after a newer prefix is sent, neither shows nor ends the session's wait"
  (let* ([held-job #f] [arrived '()]
         [watch (lambda (start worker input on-result . on-end)
                  (if (eq? worker held-answers)
                      (let ([j (apply start worker input (lambda (v) (on-result v) (set! arrived (cons v arrived))) on-end)])
                        (set! held-job j)
                        j)
                      (apply start worker input on-result on-end)))])
    (advice-add! jobs:start watch)
    (let* ([r (minibuffer-test/reading:start! (lambda () (completion:read "? " (list (completion:source (job held-answers #f) (split after-slash))) #f)))]
           [s (completion-test/sessions:session)])
      (test-user:type! "new/")
      (test-runner:wait-until (lambda () (exists (lambda (v) (eq? (cdr v) 'done)) arrived)))
      (check-equal? #t (completion:session-busy? s))
      (check-equal? '() (completion-test/sessions:texts s))
      (jobs:send! held-job 'release)
      (completion-test/sessions:wait-matches s)
      (check-equal? '("under-new/") (completion-test/sessions:texts s))
      (quit! r))
    (advice-remove! jobs:start watch)))

;; Its answer to the empty prefix waits for the next prefix, which it
;; never reads, so it ends with a newer prefix unanswered, as a one-shot
;; worker overtaken by typing does.
(jobs:define-worker (answers-once how emit receive)
  (let ([request (receive)])
    (when (string=? (cdr request) "") (receive))
    (if (eq? how 'answer)
        (emit (cons (car request) (vector (string-append "under-" (cdr request)))))
        (error 'answers-once "no answer" (cdr request)))))

(define (reading-answers-once how)
  (let* ([starts 0]
         [count-starts (lambda (start worker input . rest)
                         (when (eq? worker answers-once) (set! starts (+ starts 1)))
                         (apply start worker input rest))])
    (advice-add! jobs:start count-starts)
    (let* ([r (minibuffer-test/reading:start! (lambda () (completion:read "? " (list (completion:source (job answers-once how) (split after-slash))) #f)))]
           [s (completion-test/sessions:session)])
      (test-user:type! "new/")
      (completion-test/sessions:wait-matches s)
      (let ([texts (completion-test/sessions:texts s)])
        (quit! r)
        (advice-remove! jobs:start count-starts)
        (list starts texts)))))

(test "a job that ends with a newer prefix unanswered starts again on it, once"
  (check-equal? '(2 ("under-new/")) (reading-answers-once 'answer))
  (let* ([reported '()]
         [keep (lambda (next c) (set! reported (cons (condition-message c) reported)))])
    (advice-add! report keep)
    (let ([seen (reading-answers-once 'raise)])
      (advice-remove! report keep)
      (check-equal? '(2 ()) seen)
      (check-equal? '("no answer" "no answer") reported))))
