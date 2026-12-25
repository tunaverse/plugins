#!tuna
(import (tuna) (test) (test-runner) (timers) (jobs) (tables) (processes) (processes-test recorder) (test-remote))

;; The pretended computer, whose programs may be long in joining: what a job
;; says is held while HELD? is true.
(define held? #f)
(define held '())
(define start-there (tables:ref jobs:computers "test"))
(tables:set! jobs:computers "test"
  (lambda (name job on-value on-end)
    (let*-values ([(cut?) #f]
                  [(send stop go-on)
                   (start-there name job (lambda (v) (if held? (set! held (cons (lambda () (on-value v)) held)) (on-value v)))
                     (lambda (ended) (on-end (if cut? (condition (jobs:make-unanswered) (make-message-condition "the server ended")) ended))))])
      (set! cut-last-job! (lambda () (set! cut? #t) (stop)))
      (values send stop go-on))))
;; Ends the job started last, as the end of its server does.
(define cut-last-job! #f)
(define (release!)
  (set! held? #f)
  (for-each (lambda (thunk) (thunk)) (reverse held))
  (set! held '()))

(define folder (test-remote:there (string-append (getenv "HOME") "/")))

(define start
  (case-lambda
    [(r line) (start r line '(24 . 80))]
    [(r line size)
     (processes:start "sh" (list "-c" line) (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
       (processes:options [directory folder] [held (processes:held-mode wait)] [terminal size]))]))

(define (output r) (apply string-append (map cadr (filter (lambda (e) (eq? 'output (car e))) (processes-test/recorder:events r)))))
(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))
(define (wait-for r part) (test-runner:wait-until (lambda () (contains? (output r) part)) (lambda () (output r))))
(define (end! r p) (processes:stop! p) (processes-test/recorder:wait-for-exit r))

(test "what is typed into cat there comes back, in order, and its terminal has the size told last"
  (let* ([r (processes-test/recorder:make)] [p (start r "stty size; stty -echo; echo ready; cat; stty size; cat")])
    (wait-for r "24 80\r\nready\r\n")
    (for-each (lambda (c) (processes:send! p (string c))) (string->list "typed there\n"))
    (wait-for r "typed there\r\n")
    (processes:resize! p 30 100)
    (processes:send! p "\x4;")
    (wait-for r "30 100\r\n")
    (check-equal? (processes:own-host-name (processes:start "true" '() (lambda (bytes end) (void)))) (processes:own-host-name p))
    (end! r p)))

(test "what is typed before the program has joined reaches it afterwards, after its newest size"
  (set! held? #t)
  (let* ([r (processes-test/recorder:make)] [p (start r "stty -echo; read x; stty size; echo \"got $x\"; cat")])
    (check-equal? #f (processes:own-host-name p))
    (processes:resize! p 31 101)
    (for-each (lambda (s) (processes:send! p s)) '("a" "b" "c\n"))
    (timers:sleep .5)
    ;; They may be long on their way from here.
    (let ([ages '()])
      (define (note next job value age on-lost) (set! ages (cons age ages)) (next job value age on-lost))
      (advice-add! jobs:send-in-time! note)
      (release!)
      (wait-for r "31 101\r\ngot abc\r\n")
      (advice-remove! jobs:send-in-time! note)
      (check-equal? '(#t #t #t) (map (lambda (age) (>= age .5)) ages)))
    (end! r p)))

(test "a key that waits for ten seconds for its program to join is lost with those after it, its sender hears, and none is taken until the user goes on"
  (set! held? #t)
  (let* ([r (processes-test/recorder:make)] [p (start r "stty -echo; while read x; do echo \"got $x\"; done")] [lost '()])
    (define (type! key age) (processes:send! p key age (lambda (how) (set! lost (append lost (list (cons key how)))))))
    (type! "old\n" 9)
    (type! "young\n" 0)
    (processes:send-or-drop! p "answer\n")
    (test-runner:wait-until (lambda () (= 2 (length lost))))
    (check-equal? '(("old\n" . not-done) ("young\n" . not-done)) lost)
    (check-equal? #t (processes:refuses-input? p))
    (type! "blind\n" 0)
    (test-runner:wait-until (lambda () (= 3 (length lost))))
    (release!)
    (wait-for r "got answer\r\n")
    (type! "still blind\n" 0)
    (test-runner:wait-until (lambda () (= 4 (length lost))))
    (processes:take-input-again! p)
    (check-equal? #f (processes:refuses-input? p))
    (type! "seen\n" 0)
    (wait-for r "got seen\r\n")
    (type! "typed long ago\n" 12)
    (test-runner:wait-until (lambda () (= 5 (length lost))))
    (check-equal? #t (processes:refuses-input? p))
    (check-equal? "got answer\r\ngot seen\r\n" (output r))
    (end! r p)))

(test "the group in front of its terminal is found and signalled there"
  (let* ([r (processes-test/recorder:make)]
         [p (start r "exec bash --norc --noprofile -i")])
    (test-runner:wait-until (lambda () (processes:pid p)))
    (processes:send! p "sleep 600; echo \"ended $?\"\n")
    (test-runner:wait-until (lambda () (not (eqv? (processes:pid p) (processes:foreground-group p)))))
    (check-equal? #t (processes:signal-foreground! p (processes:signal kill)))
    (wait-for r "ended 137\r\n")
    (processes:signal! p (processes:signal hup))
    (check-equal? '(exit -1) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (check-equal? #f (processes:signal-foreground! p (processes:signal int)))))

(test "programs are looked for on the folder's computer, several at one question"
  (check-equal? (list #f (string-append "/test:self:" (processes:program-path "sh"))) (processes:program-path '("no-such-program" "sh") folder))
  (check-equal? (processes:program-path "sh") (processes:program-path "sh" "/tmp/")))

(test "a paste longer than a holder takes is refused whole, and the program goes on"
  (let* ([r (processes-test/recorder:make)] [p (start r "stty -echo; echo ready; read x; echo \"got $x\"")] [lost #f])
    (wait-for r "ready\r\n")
    (processes:send! p (make-bytevector (+ 1 (* 16 1024 1024)) 97) 0 (lambda (how) (set! lost how)))
    (test-runner:wait-until (lambda () lost))
    (check-equal? #t (processes:refuses-input? p))
    (processes:take-input-again! p)
    (processes:send! p "on\n")
    (wait-for r "got on\r\n")
    (check-equal? '(exit 0) (car (reverse (processes-test/recorder:wait-for-exit r))))))

(define (typist p note!) (lambda (name bytes) (processes:send! p bytes 0 (lambda (how) (note! name)))))

(define looping "stty -echo; while read x; do echo \"got $x\"; done")

(define too-long (make-bytevector (+ 1 (* 16 1024 1024)) 97))

(test "keys that wait for their program to join when something typed after them is lost are lost with it, and told of at once"
  (set! held? #t)
  (let* ([r (processes-test/recorder:make)] [p (start r looping)] [lost '()] [type! (typist p (lambda (name) (set! lost (append lost (list name)))))])
    (type! 'kept "kept\n")
    (type! 'long too-long)
    (timers:sleep .5)
    (check-equal? '(kept long) lost)
    ;; What the user types next he types knowing of the loss.
    (processes:take-input-again! p)
    (type! 'next "next\n")
    (release!)
    (wait-for r "got next\r\n")
    (check-equal? "got next\r\n" (output r))
    (end! r p)))

(test "so they are when a key on its way through the old connection is told of as lost only while the next is awaited"
  (let* ([r (processes-test/recorder:make)] [on-lost #f] [lost '()])
    (define (keep next job value age lost) (set! on-lost lost))
    (let* ([p (start r looping)] [type! (typist p (lambda (name) (set! lost (append lost (list name)))))])
      (test-runner:wait-until (lambda () (processes:pid p)))
      (advice-add! jobs:send-in-time! keep)
      (type! 'on-its-way "one\n")
      (advice-remove! jobs:send-in-time! keep)
      ;; The connection is lost, and the program not joined again yet.
      (set! held? #t)
      (test-runner:reports-during (lambda () (cut-last-job!) (timers:sleep .2)))
      (type! 'kept "two\n")
      (check-equal? '() lost)
      (on-lost (jobs:loss not-done))
      (timers:sleep .2)
      (check-equal? '(on-its-way kept) lost)
      (release!)
      (processes:take-input-again! p)
      (type! 'next "next\n")
      (wait-for r "got next\r\n")
      (check-equal? "got next\r\n" (output r))
      (end! r p))))
