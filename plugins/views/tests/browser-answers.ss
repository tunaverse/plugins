(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (views) (layout) (buffers) (document) (editing)
        (echo-area) (options) (timers) (web-test relay) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (number->string (views:id v)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define answers "hold('\"q\":')")

(define facts "hold('\"type\":\"view\"')")

(define keys "hold('\"type\":\"key\"')")

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

;; A key the page takes as a user's, sent without waiting for what Tuna
;; makes of it: test-browser:press! returns only once the key has run,
;; which a key held behind a waiting command has not.
(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(define (text) (document:text (buffers:document b)))

;; The positions of CHAR, which no line of the buffer holds until a test
;; types it.
(define (typed char)
  (let ([text (text)])
    (let loop ([i (- (string-length text) 1)] [found '()])
      (cond
        [(< i 0) found]
        [(char=? (string-ref text i) char) (loop (- i 1) (cons (+ i 1) found))]
        [else (loop (- i 1) found)]))))

(define (line-of position) (document:line (buffers:document b) position))

(define (scroll-top) (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" id)))

;; Whether the screen leaves an input the page has posted unended, as
;; one held behind a waiting command.
(evaluate
  (string-append
    "(() => { window.__lastInput = 0;"
    " document.body.addEventListener('tuna-post', (e) => {"
    "   const n = e.detail?.event?.n; if (n > window.__lastInput) window.__lastInput = n; });"
    " return true; })()"))

(define (held-shown?)
  (evaluate
    (string-append
      "(() => { const [finished, runs] = JSON.parse(document.querySelector('main#screen').dataset.inputs);"
      " let n = finished + 1;"
      " for (const [first, last] of runs) { if (last < n) continue; if (first > n) break; n = last + 1; }"
      " return n <= window.__lastInput; })()")))

;; The lines the view shows, first and last, read from the page.
(define (lines-in-view)
  (vector->list
    (evaluate
      (format
        (string-append
          "(() => { const v = document.getElementById('view-~a'); const box = v.getBoundingClientRect();"
          " const shown = [...v.querySelectorAll('.line')].filter((l) => { const r = l.getBoundingClientRect();"
          "   return r.bottom > box.top + 1 && r.top < box.bottom - 1; });"
          " const number = (l) => Number(/line (\\d+)/.exec(l.textContent)[1]);"
          " return [number(shown[0]), number(shown[shown.length - 1])]; })()")
        id))))

(define (in-view? position)
  (let ([shown (lines-in-view)] [line (line-of position)])
    (<= (car shown) line (cadr shown))))

(define (start!)
  (relay "hold(null)")
  (test-browser:press! page "M-<")
  (settle!))

(settle!)

(test "M-r whose answer comes late holds the key typed after it, which then runs at the row the page named"
  (start!)
  (relay answers)
  (test-browser:press! page "M-r")
  (wait-held 1)
  (test-browser:press! page "x")
  (check-equal? (list '() #t) (list (typed #\x) (held-shown?)))
  (relay "send(0)")
  (test-runner:wait-until (lambda () (pair? (typed #\x))))
  (settle!)
  (check-equal? (list (- (views:point v) 1)) (typed #\x))
  (check (< 5 (line-of (views:point v)) 40))
  (check-equal? #f (held-shown?)))

(test "C-v whose answer comes late holds the key typed after it, which then runs in the view the step left"
  (start!)
  (relay answers)
  (test-browser:press! page "C-v")
  (wait-held 1)
  (test-browser:press! page "y")
  (let ([top (scroll-top)])
    (check (> top 0))
    (check-equal? (list '() #t) (list (typed #\y) (held-shown?)))
    (relay "send(0)")
    (test-runner:wait-until (lambda () (pair? (typed #\y))))
    (settle!)
    (check-equal? (list (- (views:point v) 1)) (typed #\y))
    (check (in-view? (views:point v)))
    (check-equal? (list top #f) (list (scroll-top) (held-shown?)))))

(define (posts) (evaluate "window.__relay.log.length"))

(define (screen-number) (evaluate "Number(document.querySelector('main#screen').dataset.count)"))

;; What the page posted since FROM: each view's facts as whether they
;; name a placement, whether rows are asked for, and the state of the
;; answer they carry or #f; and the screens it said it applied.
(define (facts-since from)
  (map vector->list
       (vector->list
         (evaluate
           (format "window.__relay.log.slice(~a).map((b) => JSON.parse(b).report).filter((r) => r && r.type === 'view').map((r) => [r.placed !== undefined, r.ask !== undefined, r.q === undefined ? false : r.state])"
             from)))))

(define (applied-since from)
  (vector->list
    (evaluate
      (format "window.__relay.log.slice(~a).map((b) => JSON.parse(b)).filter((s) => !s.event && !s.report).map((s) => s.applied)" from))))

(define (answered? body) (and (string-search body "\"state\":\"ok\"") #t))

(define (string-search s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

;; What the page tells is sent on one post at a time until the answer
;; that reads the view the step left is held; the value is how many
;; were sent on.
(define (send-until-answer!)
  (let loop ([sent 0])
    (test-runner:wait-until (lambda () (pair? (held))))
    (if (answered? (car (held)))
        sent
        (begin (relay "send(0)") (loop (+ sent 1))))))

(test "C-v into rows the page has not been drawn scrolls once; the answer that says so asks for the rows and passes the key held behind the command, the view is read by a second question once the rows cover it, and nothing is sent after that"
  (start!)
  (let ([from (posts)])
    (relay facts)
    (test-browser:press! page "C-u 5 0 0 C-v")
    (wait-held 1)
    (check-equal? '((#t #t "short")) (facts-since from))
    (test-browser:press! page "z")
    (let ([top (scroll-top)])
      (check (> top 5000))
      (check (> (send-until-answer!) 0))
      (check-equal? (list '() top 501) (list (typed #\z) (scroll-top) (car (lines-in-view))))
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (pair? (typed #\z))))
      (settle!)
      (check-equal? (list (- (views:point v) 1)) (typed #\z))
      (check (in-view? (views:point v)))
      (check-equal? 501 (car (lines-in-view)))
      (check-equal? '("short" "ok") (filter values (map caddr (facts-since from))))
      (let ([sent (posts)] [screen (screen-number)])
        (test-runner:wait-for-batch)
        (settle!)
        (check-equal? (list sent screen) (list (posts) (screen-number)))))))

(define (touch-and-scroll! to)
  (evaluate (format "(() => { const v = document.getElementById('view-~a'); scrollBox(v).dispatchEvent(new Event('touchstart')); scrollBox(v).scrollTop = ~a; return true; })()" id to)))

(define (lift-touch!)
  (evaluate
    (format "(() => { const lifted = new Event('touchend'); Object.defineProperty(lifted, 'touches', { value: [] }); scrollBox(document.getElementById('view-~a')).dispatchEvent(lifted); return true; })()"
      id)))

(test "a step that reaches the page while a hand holds the view is not carried out and is answered all the same: the command ends, the view stays where the hand has it, and point comes into it"
  (start!)
  (touch-and-scroll! 6000)
  (key! "v" "KeyV" "ctrl")
  (test-runner:wait-until (lambda () (> (line-of (views:point v)) 300)))
  (check-equal? 6000 (scroll-top))
  (lift-touch!)
  (settle!)
  (check-equal? 6000 (scroll-top))
  (check (in-view? (views:point v))))

(test "a step whose screen arrives after a hand took the view does not move it"
  (start!)
  (relay "holdStream()")
  (key! "v" "KeyV" "ctrl")
  (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 0)))
  (touch-and-scroll! 9000)
  (relay "sendStream()")
  (test-runner:wait-until (lambda () (> (line-of (views:point v)) 400)))
  (check-equal? 9000 (scroll-top))
  (lift-touch!)
  (settle!)
  (check-equal? 9000 (scroll-top))
  (check (in-view? (views:point v))))

(define (wheel! dy)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" id))))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 200)) 0 dy)))))

(define (rest-held?) (exists (lambda (body) (string-search body "\"rest\":true")) (held)))

(test "a wheel turned while the rows a step needs are on their way is kept: the screens that still carry the step do not put the view back, and the step is not carried out again"
  (start!)
  (relay facts)
  (test-browser:press! page "C-u 5 0 0 C-v")
  (wait-held 1)
  (let ([stepped (scroll-top)])
    (wheel! 900)
    (test-runner:wait-until rest-held?)
    (let ([wheeled (scroll-top)])
      (check (> wheeled stepped))
      (send-until-answer!)
      (check-equal? wheeled (scroll-top))
      (relay "hold(null)")
      (let send ()
        (when (pair? (held))
          (relay "send(0)")
          (send)))
      (test-runner:wait-until (lambda () (in-view? (views:point v))))
      (settle!)
      (check-equal? wheeled (scroll-top))
      (check (in-view? (views:point v))))))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(test "an answer that is lost fails the command at the limit, by name and with the count; the key held behind it never runs, the answer changes nothing if it comes late, and the page types again"
  (start!)
  (relay answers)
  (timers:hold-clock!)
  (test-browser:press! page "M-r")
  (wait-held 1)
  (test-browser:press! page "w")
  (check-equal? '((views:move-to-window-line-top-bottom "its page did not answer in 5 s, so 1 input typed after it was not run"))
    (failure (lambda () (timers:advance! 5.1))))
  (timers:release-clock!)
  (settle!)
  (let ([at (views:point v)] [ignored (web:ignored-answers)])
    (check-equal? (list '() #f) (list (typed #\w) (held-shown?)))
    (relay "hold(null)")
    (relay "send(0)")
    (check-equal? (+ ignored 1) (web:ignored-answers))
    (test-runner:wait-for-batch)
    (check-equal? (list '() at) (list (typed #\w) (views:point v)))
    (test-browser:press! page "k")
    (check-equal? (list at) (typed #\k))))

(test "an answer that arrives twice moves point once, and an old answer resumes no later question"
  (start!)
  (relay answers)
  (test-browser:press! page "M-r")
  (wait-held 1)
  (let ([body (car (held))] [ignored (web:ignored-answers)] [before (views:point v)])
    (relay "send(0)")
    (test-runner:wait-until (lambda () (not (= before (views:point v)))))
    (let ([at (views:point v)])
      (relay (format "repeat(~s)" body))
      (check-equal? (list (+ ignored 1) at) (list (web:ignored-answers) (views:point v)))
      (test-browser:press! page "M-r")
      (wait-held 1)
      (relay (format "repeat(~s)" body))
      (test-runner:wait-for-batch)
      (check-equal? (list (+ ignored 2) at #t) (list (web:ignored-answers) (views:point v) (held-shown?)))
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (not (= at (views:point v)))))
      (settle!)
      (check-equal? #f (held-shown?)))))

(test "keys whose posts arrive in the other order run in the order typed"
  (start!)
  (relay keys)
  (key! "a" "KeyA")
  (key! "b" "KeyB")
  (wait-held 2)
  (relay "send(1)")
  (test-runner:wait-for-batch)
  (check-equal? '() (append (typed #\a) (typed #\b)))
  (relay "hold(null)")
  (relay "send(0)")
  (test-runner:wait-until (lambda () (pair? (typed #\b))))
  (check-equal? '((1) (2)) (list (typed #\a) (typed #\b)))
  (settle!))

(test "two screens that reach the page in one chunk are applied in one turn: the page says it applied the second and never the first, and carries the step out once and answers it once"
  (start!)
  (timers:hold-clock!)
  (relay "holdStream()")
  (let ([from (posts)] [first (+ (screen-number) 1)])
    (key! "v" "KeyV" "ctrl")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 0)))
    (echo-area:message! "second")
    (test-runner:wait-for-batch)
    (timers:advance! 1.1)
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 1)))
    (check (> (relay "sendStream()") 1))
    (test-runner:wait-until (lambda () (> (line-of (views:point v)) 20)))
    (timers:release-clock!)
    (settle!)
    (let ([applied (applied-since from)])
      (check-equal? (list #f #t) (list (and (memv first applied) #t) (and (memv (+ first 1) applied) #t))))
    (check-equal? '("ok") (filter values (map caddr (facts-since from))))
    (check (in-view? (views:point v)))
    (check (< 20 (car (lines-in-view)) 60))))

(test "a stream cut while a command waits is opened again and the page answers: the step is not carried out again and the key held behind it runs once"
  (start!)
  (relay answers)
  (test-browser:press! page "C-v")
  (wait-held 1)
  (test-browser:press! page "d")
  (let ([top (scroll-top)] [streams (evaluate "window.__relay.streams")])
    (relay "cutStream()")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.streams") streams)))
    (test-browser:wait-for-applied page)
    (check-equal? (list top '() #t) (list (scroll-top) (typed #\d) (held-shown?)))
    (relay "hold(null)")
    (relay "send(0)")
    (test-runner:wait-until (lambda () (pair? (typed #\d))))
    (settle!)
    (check-equal? (list (- (views:point v) 1)) (typed #\d))
    (check-equal? top (scroll-top))))

(test "a quit ends the waiting command and says so with the count; the key held behind it never runs, a key typed after the quit runs, and the answer changes nothing when it comes"
  (start!)
  (relay answers)
  (test-browser:press! page "M-r")
  (wait-held 1)
  (test-browser:press! page "f")
  (check-equal? '((views:move-to-window-line-top-bottom "a quit ended it, so 1 input typed after it was not run"))
    (failure (lambda () (test-browser:press! page "C-g"))))
  (test-browser:press! page "j")
  (test-runner:wait-until (lambda () (pair? (typed #\j))))
  (settle!)
  (let ([at (views:point v)] [ignored (web:ignored-answers)])
    (check-equal? (list '() '(1) #f) (list (typed #\f) (typed #\j) (held-shown?)))
    (relay "hold(null)")
    (relay "send(0)")
    (check-equal? (+ ignored 1) (web:ignored-answers))
    (test-runner:wait-for-batch)
    (check-equal? (list '() at) (list (typed #\f) (views:point v)))))

;; Last in the file: the page's asks went with the facts dropped here,
;; so the aid that waits for the screen after each ask would wait for one
;; that never comes.
(test "facts that never arrive hold the key typed after them for a tenth of a second and no longer, and no input is reported lost"
  (start!)
  (timers:hold-clock!)
  (relay facts)
  (touch-and-scroll! 6000)
  (lift-touch!)
  (key! "c" "KeyC")
  (let drop ()
    (when (pair? (held))
      (relay "drop(0)")
      (drop)))
  (test-runner:wait-for-batch)
  (check-equal? '() (typed #\c))
  (timers:advance! 0.11)
  (test-runner:wait-until (lambda () (pair? (typed #\c))))
  (timers:release-clock!)
  (relay "hold(null)")
  (test-browser:wait-for-applied page)
  (check-equal? (list (- (views:point v) 1)) (typed #\c)))
