(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (commands) (keys) (options) (ask) (views-test settled) (views-test box) (views-test prose) (views-test previews))

(define early
  (string-append views-test/previews:script
    ";(() => { window.__relay.answers = () => window.__relay.log.filter((b) => JSON.parse(b).report?.q !== undefined).length; })();"))

(define page (test-browser:open (page-options [width 1000] [height 650]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(options:set! ask:message-writer (lambda (message) (void)))

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (delay! ms) (views-test/previews:delay! page ms))

(define (text) (document:text (buffers:document (views:buffer v))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (width! n)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" n) (cons "height" 650) (cons "deviceScaleFactor" 1) (cons "mobile" #f))))))

;; Each run has a buffer of its own, so an undone edit leaves nothing
;; behind it.
(define (show! lines point)
  (width! 1000)
  (layout:switch-to-buffer (buffers:make (buffers:free-name "prose") (views-test/prose:text lines)))
  (views:set-point! v point)
  (test-browser:wait-for-applied page)
  (settle!)
  (evaluate "(window.__relay.log.splice(0), true)"))

(define (questions) (evaluate "window.__relay.answers()"))

;; The keys the page posted, each with the count and moves of the
;; landing it carried, or #f: a landing's other fields name its screen.
(define (keys-posted)
  (filter values
    (map (lambda (body)
           (let ([event (field (string->json body) "event")])
             (and event (equal? "key" (field event "type"))
                  (let ([landing (field event "landing")])
                    (list (field event "key") (and landing (list (field landing "count") (field landing "moves"))))))))
         (vector->list (evaluate "window.__relay.log")))))

;; Two frames apart, about as fast as a held key repeats.
(define (type! keys)
  (evaluate (format "window.__keys(~a, [~a], 2).then(() => true)" (views:id v)
                    (apply string-append (map (lambda (k i) (format "~a~s" (if (= i 0) "" ",") k)) keys (iota (length keys)))))))

(define (wait-for-inputs!) (views-test/previews:wait-for-inputs! page v))

(define (state) (let ([c (car (views:cursors v))]) (list (text) (views:cursor-point c) (views:cursor-side c) (views:mark v))))

;; KEYS typed at 400 ms, WHILE run before any reaches Tuna: where they
;; leave the text and cursor, how many questions the page answered, and
;; what it posted.
(define (typed start keys while)
  (show! 120 start)
  (delay! 400)
  (type! keys)
  (while)
  (wait-for-inputs!)
  (delay! 0)
  (list (state) (questions) (keys-posted)))

;; The same with previews on and off; the value is what each gave.
(define (both-ways start keys while)
  (let ([on (typed start keys while)])
    (options:set! views:show-previews? #f)
    (let ([off (typed start keys while)])
      (options:set! views:show-previews? #t)
      (settle!)
      (check-equal? off on)
      on)))

(define (answers run) (cadr run))

(define (carried run) (map (lambda (k) (and (cadr k) #t)) (caddr run)))

;; Where KEYS, in Tuna's names, leave the text and cursor pressed one at
;; a time, each Down after a count, of which the page is asked.
(define (asked start keys)
  (show! 120 start)
  (for-each (lambda (k) (test-browser:press! page k) (settle!)) keys)
  (state))

(test "Down, Down and a character land by what the page showed, with no question, where the same moves asked of the page do"
  (let ([run (both-ways 5 '("ArrowDown" "ArrowDown" "x") void)])
    (check-equal? '(0 (#t #t #f)) (list (answers run) (carried run)))
    (check-equal? (asked 5 '("M-1 <down>" "M-1 <down>" "x")) (car run))))

(test "Up and Shift with Down carry their landings too"
  (let ([run (both-ways 400 '("ArrowUp" "ArrowDown" "ArrowUp") void)])
    (check-equal? '(0 (#t #t #t)) (list (answers run) (carried run))))
  (show! 120 5)
  (test-browser:press! page "S-<down>")
  (settle!)
  (check-equal? 0 (questions))
  (check-equal? 5 (views:mark v)))

(test "a Down behind a character that has not been confirmed carries no landing, since the character may break the rows elsewhere, and is asked"
  (let ([run (both-ways 5 '("W" "ArrowDown" "ArrowDown" "x") void)])
    (check-equal? '(2 (#f #f #f #f)) (list (answers run) (carried run)))
    (check-equal? (asked 5 '("W" "M-1 <down>" "M-1 <down>" "x")) (car run))))

(define (with-advice! advice thunk)
  (advice-add! editing:next-line advice)
  (let ([value (thunk)])
    (advice-remove! editing:next-line advice)
    value))

(test "advice that has a Down move another count asks the page of that one"
  (let ([run (with-advice! (lambda (next n) (next 3)) (lambda () (both-ways 5 '("ArrowDown") void)))])
    (check-equal? '(1 (#t)) (list (answers run) (carried run)))
    (check-equal? (asked 5 '("M-3 <down>")) (car run))))

(test "two Downs that move as one of two rows ask the page once"
  (let* ([first? #t]
         [run (with-advice! (lambda (next n) (set! first? (not first?)) (when first? (next 2)))
                (lambda () (both-ways 5 '("ArrowDown" "ArrowDown") void)))])
    (check-equal? '(1 (#t #t)) (list (answers run) (carried run)))
    (check-equal? (asked 5 '("M-2 <down>")) (car run))))

(define (write-above!)
  (buffers:insert! (views:buffer v) 1 "Some words another hand puts in, which move where the rows break. "))

(test "a Down whose text another writer changed before it ran is asked, by the rows of the text as it is"
  (let ([run (both-ways 5 '("ArrowDown" "x") write-above!)])
    (check-equal? '(1 (#t #f)) (list (answers run) (carried run)))
    (show! 120 5)
    (write-above!)
    (settle!)
    (test-browser:press! page "M-1 <down>")
    (settle!)
    (test-browser:press! page "x")
    (settle!)
    (check-equal? (state) (car run))))

(test "a Down pressed before the window is resized lands where it was shown, with no question"
  (let ([run (both-ways 5 '("ArrowDown" "ArrowDown" "x") (lambda () (width! 700)))])
    (check-equal? 0 (answers run))
    (check-equal? (asked 5 '("M-1 <down>" "M-1 <down>" "x")) (car run)))
  (show! 120 5)
  (let ([before (begin (test-browser:press! page "M-2 <down>") (settle!) (views:point v))])
    (show! 120 5)
    (width! 700)
    (test-browser:press! page "M-2 <down>")
    (settle!)
    (check (not (= before (views:point v)))))
  (width! 1000))

(test "Down held 150 times and a character at 400 ms, far past the rows first drawn: every key carries its landing, no question is asked, nothing is discarded and the character lands past them all"
  (show! 120 1)
  (let ([rows (let loop ([k 0]) (when (< k 150) (test-browser:press! page "M-1 <down>") (loop (+ k 1))) (settle!) (state))])
    (test-browser:press! page "x")
    (settle!)
    (let ([want (state)])
      (show! 120 1)
      (delay! 400)
      (type! (append (map (lambda (i) "ArrowDown") (iota 150)) '("x")))
      (wait-for-inputs!)
      (delay! 0)
      (check-equal? 0 (questions))
      (check-equal? '() (filter (lambda (k) (not (or (cadr k) (equal? "x" (car k))))) (keys-posted)))
      (check-equal? '#() (evaluate "JSON.parse(document.querySelector('main#screen').dataset.inputs)[1]"))
      (check-equal? want (state)))))

;; A run that reaches Tuna in one batch puts the cursor far past what the
;; page last told of the view.
(test "Downs that Tuna runs all at once leave the view where the page followed them; a far jump by a command centres it"
  (define (scroll-top) (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" (views:id v))))
  (define (row) (vector-ref (views-test/previews:caret page v) 1))
  (define (caret-in-view)
    (evaluate (format "(() => { const v = document.getElementById('view-~a'); const s = v.shadowRoot.getElementById('scroller').getBoundingClientRect(); const r = v.shadowRoot.querySelector('#carets > [part~~=\"primary\"]').getBoundingClientRect(); return (r.top - s.top) / s.height; })()" (views:id v))))
  (show! 120 1)
  (evaluate "window.__relay.hold('\"key\":\"ArrowDown\"')")
  (type! (map (lambda (i) "ArrowDown") (iota 60)))
  (let ([top (scroll-top)] [caret (row)])
    (check (> top 0))
    (evaluate "(async () => { const r = window.__relay; r.hold(null); const first = r.held.shift(); await Promise.all(r.held.splice(0).map((h) => h.send())); await first.send(); return true; })()")
    (wait-for-inputs!)
    (check-equal? (list 0 top caret) (list (questions) (scroll-top) (row))))
  (views:set-point! v (document:line-start (buffers:document (views:buffer v)) 100))
  (settle!)
  (check (< 0.3 (caret-in-view) 0.7)))

(define other (test-browser:open (page-options [width 700] [height 650]) early))

(test "each page's Down lands by its own rows, and one that starts from where the other page's left the cursor no more asks its page"
  (define (other! js) (views-test/settled:evaluate other js))
  (other! views-test/settled:install-js)
  (show! 120 20)
  (views-test/settled:settle! other (views:id v))
  (settle!)
  (evaluate "(window.__relay.log.splice(0), true)")
  (other! "(window.__relay.log.splice(0), true)")
  (test-browser:press! page "<down>")
  (settle!)
  (views-test/settled:settle! other (views:id v))
  (let ([wide (views:point v)])
    (views:set-point! v 20)
    (settle!)
    (views-test/settled:settle! other (views:id v))
    (test-browser:press! other "<down>")
    (views-test/settled:settle! other (views:id v))
    (check (< (views:point v) wide)))
  (check-equal? '(0 0) (list (questions) (other! "window.__relay.answers()")))
  (views:set-point! v 20)
  (settle!)
  (views-test/settled:settle! other (views:id v))
  (other! "window.__relay.hold('\"key\":\"ArrowDown\"')")
  (other! "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowDown', code: 'ArrowDown', bubbles: true, cancelable: true })), true)")
  (test-browser:press! page "<down>")
  (settle!)
  (other! "(window.__relay.hold(null), window.__relay.send(0))")
  (test-runner:wait-until (lambda () (= 1 (other! "window.__relay.answers()"))))
  (check-equal? 0 (questions)))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
