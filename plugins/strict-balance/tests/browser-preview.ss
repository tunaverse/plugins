#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (options) (modes) (views) (layout) (buffers) (document)
        (chez-scheme) (ion) (strict-balance) (web-test relay) (views-test previews) (views-test settled))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)
(options:set! strict-balance:mode #t)

(define b (buffers:make "early.ss" ""))
(modes:set-major-mode chez-scheme:mode b)
(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/previews:wait-for-inputs! page v)
  (test-browser:wait-for-applied page))

(define (with-cursor text point) (string-append (substring text 0 (- point 1)) "|" (substring text (- point 1) (string-length text))))

(define (in-tuna)
  (let ([doc (buffers:document b)])
    (with-cursor (document:text doc 1 (- (document:length doc) 1)) (views:point v))))

(define (on-page)
  (let ([seen (evaluate
                (string-append
                  "import('views-layer').then((m) => { const host = document.querySelector('.view-lines[contenteditable=\"true\"]');"
                  " return [[...host.querySelectorAll('.line')].map((l) => l.textContent).join('\\n'), m.displayed(host.parentElement)?.cursor?.point ?? null]; })"))])
    (with-cursor (vector-ref seen 0) (let ([p (vector-ref seen 1)]) (if (number? p) p (views:point v))))))

(define (show! marked)
  (let ([at (let loop ([i 0]) (if (char=? (string-ref marked i) #\|) i (loop (+ i 1))))])
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 1)
      (string-append (substring marked 0 at) (substring marked (+ at 1) (string-length marked))))
    (views:set-cursor! (car (views:cursors v)) (+ at 1) #f)
    (settle!)))

(define (press! . keys)
  (for-each (lambda (k) (test-browser:call (lambda () (page-press! page k)))) keys))

(define (early marked . keys)
  (show! marked)
  (evaluate "window.__relay.hold('\"event\"')")
  (apply press! keys)
  (let ([shown (on-page)])
    (evaluate "window.__relay.hold(null)")
    (let loop ()
      (when (> (evaluate "window.__relay.held.length") 0)
        (evaluate "window.__relay.send(0)")
        (loop)))
    (settle!)
    shown))

(define (check! marked keys shown after)
  (let ([early (apply early marked keys)])
    (check-equal? (list marked keys shown after after) (list marked keys early (in-tuna) (on-page)))))

(test "every character shows at once, and DEL, Delete and RET, and what strict-balance does more comes with Tuna's screen"
  (check! "(foo |)" '("a" "b" "1" " ") "(foo ab1 |)" "(foo ab1 |)")
  (check! "(a |)" '("(") "(a (|)" "(a (|))")
  (check! "(a |)" '("(" "f" " " "x") "(a (f x|)" "(a (f x|))")
  (check! "(a |)" '("\"" "s") "(a \"s|)" "(a \"s|\")")
  (check! "a |" '(";" "b") "a ;b|" "a ;b|")
  (check! "(foo b1|)" '("Backspace" "Backspace" "Backspace") "(foo|)" "(foo|)")
  (check! "(a (|))" '("Backspace") "(a |))" "(a |)")
  (check! "(f|oo)" '("Delete" "Delete") "(f|)" "(f|)")
  (check! "(f|)" '("Enter") "(f\n|)" "(f\n |)"))

(random-seed 7919)

(define (one-of s) (string-ref s (random (string-length s))))

(define (random-text n characters) (list->string (map (lambda (_) (one-of characters)) (iota n))))

(test "whatever the text and the keys, the page's text and cursor are Tuna's once every input has ended"
  (views-test/previews:delay! page 500)
  (for-each
    (lambda (mode characters)
      (modes:set-major-mode mode b)
      (do ([i 0 (+ i 1)]) ((= i 8))
        (let ([text (random-text (+ 1 (random 14)) characters)]
              [keys (map (lambda (_) (list-ref '("Backspace" "Delete" "Enter" " " "a" "(" ")" "\"" "Backspace" "a") (random 10))) (iota 8))])
          (show! (string-append "x\n|" text))
          (views:set-point! v (+ 3 (random (+ 1 (string-length text)))))
          (settle!)
          ;; Tuna refuses some of what the page shows.
          (test-runner:reports-during (lambda () (apply press! keys) (settle!)))
          (check-equal? (list text keys (in-tuna)) (list text keys (on-page))))))
    (list chez-scheme:mode ion:mode)
    '("ab1 -:'\"\\#|;()[] \n,@{}vu8" "ab \"';()[]{}\\-,| \n"))
  (modes:set-major-mode chez-scheme:mode b))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
