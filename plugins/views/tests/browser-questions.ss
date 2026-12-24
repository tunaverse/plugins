#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (echo-area) (options) (timers) (web-test relay) (views-test settled) (views-test box))

;; Run before the page's own scripts, so every error the page reports is
;; kept.
(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"))

(define page (test-browser:open (page-options [width 1000] [height 700]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define (settle!) (views-test/settled:settle! page id))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define answers "hold('\"q\":')")

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (posts) (evaluate "window.__relay.log.length"))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

;; The view reports the page has posted since FROM, held ones among
;; them, in the order made.
(define (reports-since from)
  (filter (lambda (item) (and item (equal? "view" (field item "type"))))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define (answers-since from) (filter (lambda (item) (field item "q")) (reports-since from)))

(define (posted-types from)
  (map (lambda (body)
         (let ([post (string->json body)])
           (cond
             [(field post "event") => (lambda (e) (field e "type"))]
             [(field post "report") => (lambda (r) (if (field r "q") "answer" (field r "type")))]
             [else "applied"])))
       (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))))

(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(define (line-of position) (document:line (buffers:document (views:buffer v)) position))

(define (scroll-top) (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" id)))

(define (screen-number) (evaluate "Number(document.querySelector('main#screen').dataset.count)"))

(define (applied-since from)
  (vector->list
    (evaluate
      (format "window.__relay.log.slice(~a).map((b) => JSON.parse(b)).filter((s) => !s.event && !s.report).map((s) => s.applied)" from))))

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

(define (touch-and-scroll! to)
  (evaluate (format "(() => { const v = document.getElementById('view-~a'); scrollBox(v).dispatchEvent(new Event('touchstart')); scrollBox(v).scrollTop = ~a; return true; })()" id to)))

(define (lift-touch!)
  (evaluate
    (format "(() => { const lifted = new Event('touchend'); Object.defineProperty(lifted, 'touches', { value: [] }); scrollBox(document.getElementById('view-~a')).dispatchEvent(lifted); return true; })()"
      id)))

(define rounds 0)

(advice-add! web:await-all
  (lambda (next client who count ask)
    (next client who count (lambda (questions) (set! rounds (+ rounds 1)) (ask questions)))))

(settle!)

(test "M-r takes the key's post and one answer, which names the row by its marks and the caret in it, and no other post but those that say a screen was applied"
  (start!)
  (let ([from (posts)] [before (views:point v)])
    (test-browser:press! page "M-r")
    (test-runner:wait-until (lambda () (not (= before (views:point v)))))
    (settle!)
    (check-equal? '("key" "answer") (remp (lambda (type) (equal? type "applied")) (posted-types from)))
    (let ([answer (car (answers-since from))])
      (check-equal? "ok" (field answer "state"))
      (check (vector? (field (field answer "result") "at")))
      (check-equal? 0 (vector-ref (field (field answer "result") "caret") 1)))
    (check (< 5 (line-of (views:point v)) 40))))

(test "a row asked for past the end of a short text is answered as the text's end with its last row, and point goes there"
  (let ([short (buffers:make (buffers:free-name "short") "one\ntwo\nthree\nfour\nfive")])
    (layout:switch-to-buffer short)
    (settle!)
    (let ([from (posts)])
      (test-browser:press! page "C-u 3 0 M-r")
      (test-runner:wait-until (lambda () (pair? (answers-since from))))
      (settle!)
      (check-equal? '("end") (map (lambda (a) (field a "state")) (answers-since from)))
      (check-equal? 5 (line-of (views:point v))))
    (layout:switch-to-buffer b)
    (settle!)))

(test "a question whose screen the page is never sent, a newer one taking its place, is answered once from the screen that survives"
  (start!)
  (timers:hold-clock!)
  (evaluate (string-append "(() => { window.__answered = []; document.addEventListener('tuna-facts', (e) => {"
                           " if (e.detail.q !== undefined) window.__answered.push([Number(document.querySelector('main#screen').dataset.count),"
                           "   document.body.textContent.includes('third')]); }, true); return true; })()"))
  (relay "holdStream()")
  (let ([from (posts)] [first (+ (screen-number) 1)] [before (views:point v)] [asked rounds])
    (echo-area:message! "first")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 0)))
    (key! "r" "KeyR" "alt")
    (test-runner:wait-until (lambda () (> rounds asked)))
    (test-runner:wait-for-batch)
    (echo-area:message! "third")
    (test-runner:wait-for-batch)
    (relay "sendStream()")
    (test-runner:wait-until (lambda () (not (= before (views:point v)))))
    (timers:release-clock!)
    (settle!)
    (check-equal? (vector (vector (+ first 1) #t)) (evaluate "window.__answered"))
    (check-equal? '("ok") (map (lambda (a) (field a "state")) (answers-since from)))))

(test "a view drawn again with the same question while its answer is on the way answers no second time"
  (start!)
  (relay answers)
  (let ([from (posts)] [before (views:point v)])
    (test-browser:press! page "M-r")
    (wait-held 1)
    (buffers:replace! b 1 1 "new ")
    (test-browser:wait-for-applied page)
    (evaluate (format "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))"))
    (check-equal? 1 (length (answers-since from)))
    (relay "hold(null)")
    (relay "send(0)")
    (test-runner:wait-until (lambda () (not (= before (views:point v)))))
    (settle!)
    (check-equal? 1 (length (answers-since from)))
    (buffers:replace! b 1 5 "")
    (settle!)))

(test "a stream cut before the page has the screen that carries a step opens again with the step and its question: the page steps once and answers once"
  (start!)
  (relay "holdStream()")
  (let ([from (posts)] [streams (evaluate "window.__relay.streams")])
    (key! "v" "KeyV" "ctrl")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 0)))
    (check-equal? 0 (scroll-top))
    (relay "cutStream()")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.streams") streams)))
    (test-runner:wait-until (lambda () (> (line-of (views:point v)) 20)))
    (settle!)
    (check-equal? '("ok") (map (lambda (a) (field a "state")) (answers-since from)))
    (check (< 20 (car (lines-in-view)) 60))
    (check (in-view? (views:point v)))))

(test "a view's element made anew while its step is on the way lays the place the step started from and steps from there, so the view ends where one step leads"
  (start!)
  (test-browser:press! page "C-v")
  (settle!)
  (relay answers)
  (let ([ignored (web:ignored-answers)] [first (scroll-top)])
    (test-browser:press! page "C-v")
    (wait-held 1)
    (let ([second (scroll-top)])
      (check (> second (+ first 200)))
      (evaluate (format "(() => { const v = document.getElementById('view-~a'); const p = v.parentNode; const next = v.nextSibling; v.remove(); p.insertBefore(v, next); return true; })()" id))
      (wait-held 2)
      (check (< (abs (- second (scroll-top))) 2))
      (relay "hold(null)")
      (relay "send(0)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (= (+ ignored 1) (web:ignored-answers))))
      (settle!)
      (check (< (abs (- second (scroll-top))) 2))
      (check (in-view? (views:point v))))))

;; A question set on the element by hand stands for one a server newer
;; than the page's code would draw. The server takes its answer for one
;; nobody asked, which it counts.
(define (answer-to question)
  (let ([from (posts)] [ignored (web:ignored-answers)])
    (evaluate (format "(() => { document.getElementById('view-~a').setAttribute('question', ~s); return true; })()" id question))
    (test-runner:wait-until (lambda () (= (+ ignored 1) (web:ignored-answers))))
    (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
    (map (lambda (a) (list (field a "q") (field a "state"))) (answers-since from))))

(test "a question the element cannot answer is answered once, as that: a kind it does not know, a row from an edge it does not know, and a placement that is not the one it laid"
  (start!)
  (check-equal? '((987654321 "unsupported")) (answer-to "{\"q\": 987654321, \"kind\": \"later\"}"))
  (check-equal? '((987654322 "unsupported")) (answer-to "{\"q\": 987654322, \"kind\": \"row\", \"at\": \"middle\", \"off\": 0}"))
  (check-equal? '((987654323 "unsupported")) (answer-to "{\"q\": 987654323, \"kind\": \"row\", \"at\": \"start\"}"))
  (check-equal? '((987654324 "unsupported")) (answer-to "{\"q\": 987654324, \"kind\": \"settled\", \"n\": 1}"))
  (buffers:replace! b 1 1 "x")
  (settle!)
  (buffers:replace! b 1 2 "")
  (settle!))

(test "a row asked of a view that holds no marked text is answered as one the element cannot answer"
  (let ([empty (buffers:make (buffers:free-name "empty") "")])
    (layout:switch-to-buffer empty)
    (settle!)
    (evaluate (format (string-append "(() => { for (const el of document.getElementById('view-~a').querySelectorAll('[data-tuna-at]')) {"
                                     " el.removeAttribute('data-tuna-at'); el.removeAttribute('data-tuna-row'); } return true; })()")
                      id))
    (check-equal? '((987654325 "unsupported")) (answer-to "{\"q\": 987654325, \"kind\": \"row\", \"at\": \"start\", \"off\": 0}"))
    (layout:switch-to-buffer b)
    (settle!)))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(define (states from) (map (lambda (a) (field a "state")) (answers-since from)))

(test "C-v at the text's end is answered as the end: the command raises that the buffer ends, and neither point nor the view moves"
  (relay "hold(null)")
  (test-browser:press! page "M->")
  (settle!)
  (let ([from (posts)] [at (views:point v)] [top (scroll-top)])
    (check-equal? '((views:scroll-up "end of buffer")) (failure (lambda () (test-browser:press! page "C-v"))))
    (settle!)
    (check-equal? '("end") (states from))
    (check-equal? (list at top) (list (views:point v) (scroll-top)))))

;; The hand leaves the view at the end of its range, where no row is
;; drawn yet, and the facts that would ask for them are kept from Tuna.
(test "a step from the end of the range, where the rows are not drawn yet, is answered first as not drawn enough and, once they are, as the end; it is not carried out again"
  (start!)
  (relay "hold('\"rest\":true')")
  (touch-and-scroll! 100000000)
  (lift-touch!)
  (wait-held 1)
  (let ([from (posts)] [top (scroll-top)])
    (check-equal? '((views:scroll-up "end of buffer"))
      (failure (lambda ()
                 (key! "v" "KeyV" "ctrl")
                 (test-runner:wait-until (lambda () (= 2 (length (states from))))))))
    (settle!)
    (check-equal? '("short" "end") (states from))
    (check (> (line-of (views:edges-start (views:edges v (test-browser:client page)))) 2900))
    (check (< (abs (- (scroll-top) top)) (* 0.2 top))))
  (relay "drop(0)")
  (relay "hold(null)")
  (settle!))

(test "a rest is told while a row goes on changing size, and the element reports no error"
  (start!)
  (evaluate (string-append "(() => { const style = document.createElement('style');"
                           " style.textContent = '@keyframes swell { from { padding-block: 0 } to { padding-block: 60px } }"
                           " .line:nth-child(3) { animation: swell 20s linear }';"
                           " document.head.append(style); window.__swell = style; return true; })()"))
  (let ([from (posts)])
    (touch-and-scroll! 400)
    (lift-touch!)
    (test-runner:wait-until (lambda () (exists (lambda (r) (field r "rest")) (reports-since from))))
    (check (evaluate "document.getAnimations().some((a) => a.playState === 'running')"))
    (evaluate "new Promise((done) => { let n = 0; const frame = () => (++n < 150 ? requestAnimationFrame(frame) : done(true)); requestAnimationFrame(frame); })")
    (check-equal? '#() (evaluate "window.__errors"))
    (evaluate "(() => { window.__swell.remove(); return true; })()")
    (settle!)))

;; Last in the file: the page's ask goes with the post dropped here.
(test "an ask whose post is lost, in a view nothing else changes, is raised again with the rest told with it, and the rows come"
  (start!)
  (relay "hold('\"ask\":')")
  (let ([from (posts)])
    (touch-and-scroll! 30000)
    (lift-touch!)
    (wait-held 1)
    (check (field (string->json (car (held))) "report"))
    (relay "drop(0)")
    (relay "hold(null)")
    (test-runner:wait-until (lambda () (> (length (filter (lambda (r) (field r "ask")) (reports-since from))) 1)))
    (settle!)
    (check-equal? '(#t #t) (map (lambda (r) (and (field r "rest") #t)) (filter (lambda (r) (field r "ask")) (reports-since from))))
    (check (> (car (lines-in-view)) 500))
    (check (in-view? (views:point v)))))
