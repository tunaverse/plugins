#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (document) (options) (editing)
        (views-test settled) (views-test box) (views-test previews) (views-test text))

(define shown (make-parameter #f))

(define (page) (car (shown)))
(define (view) (cdr (shown)))

(define (evaluate js) (views-test/settled:evaluate (page) js))

(define (settle!) (views-test/settled:settle! (page) (views:id (view))))

(define narrow (test-browser:open (page-options [width 390] [height 700]) views-test/previews:script))
(define wide (test-browser:open (page-options [width 1000] [height 500]) views-test/previews:script))

(for-each
  (lambda (p)
    (views-test/box:install! p)
    (views-test/settled:evaluate p views-test/settled:install-js)
    ;; How far the part above is from its end, once each frame is drawn.
    (views-test/settled:evaluate p
      (string-append
        "(() => { let on = null; window.__watch = (id) => { on = document.getElementById('view-' + id); window.__offsets = []; };"
        " window.__watched = () => { on = null; return [...new Set(window.__offsets)]; };"
        " const frame = () => { requestAnimationFrame(frame); if (on === null) return; const c = new MessageChannel();"
        "   c.port1.onmessage = () => { if (on === null) return; const b = scrollBox(on); window.__offsets.push([b.scrollTop, Math.round(b.scrollHeight - b.clientHeight - b.scrollTop) <= 1].join()); };"
        "   c.port2.postMessage(0); };"
        " requestAnimationFrame(frame); return true; })()")))
  (list narrow wide))

;; Each page shows a layout of its own, so the test's view is the one the
;; page that types has selected.
(define (show! p lines typed)
  (let ([b (buffers:make (buffers:free-name "typed in the foot") (string-append (views-test/text:lines lines) typed))])
    (buffers:with-buffer b
      (options:set-local! views:foot-start
        (lambda (view) (document:line-start (buffers:document (views:buffer view)) (+ lines 1)))))
    (layout:switch-to-buffer b)
    (let ([v (layout:selected-view)])
      (views:set-point! v (document:length (buffers:document b)))
      (cons p v))))

(define (scroll-to! js)
  (evaluate (format "(() => { const box = scrollBox(document.getElementById('view-~a')); box.scrollTop = ~a; return true; })()" (views:id (view)) js))
  (settle!))

;; The frames of KEYS typed ahead of a slow Tuna in which the caret is
;; out of sight, and the offsets of the part above over all of them.
(define (typed-ahead keys)
  (views-test/previews:delay! (page) 150)
  (evaluate (format "(window.__watch(~a), true)" (views:id (view))))
  (let ([seen (vector->list (evaluate (format "window.__keys(~a, ~a, 3)" (views:id (view)) keys)))])
    (views-test/previews:wait-for-inputs! (page) (view))
    (views-test/previews:delay! (page) 0)
    (let ([offsets (vector->list (evaluate "window.__watched()"))])
      (values
        (let frames ([seen seen] [k 0] [hidden '()])
          (cond
            [(null? seen) (reverse hidden)]
            [(or (equal? (car seen) "unseen") (and (vector? (car seen)) (vector-ref (car seen) 2))) (frames (cdr seen) (+ k 1) hidden)]
            [else (frames (cdr seen) (+ k 1) (cons (list k (car seen)) hidden))]))
        offsets))))

(define lines "['Enter','a','Enter','Enter','b','c','Enter','d','Enter','Enter','Enter','Enter','Enter','Enter','Enter','Enter','Enter','e','f','Enter','i','Backspace','Backspace','Backspace']")

(define (long-word n) (format "[...'~a']" (make-string n #\w)))

(define (ends offsets) (filter (lambda (o) (not (equal? "true" (substring o (- (string-length o) 4) (string-length o))))) offsets))

(for-each
  (lambda (p name)
    (test (string-append "on " name ", lines typed ahead in the foot, past its limit, never hide the cursor or move the part above from where it was put")
      (parameterize ([shown (show! p 300 "")])
        (settle!)
        (scroll-to! 2000)
        (let-values ([(hidden offsets) (typed-ahead lines)])
          (check-equal? '() hidden)
          (check-equal? '() (filter (lambda (o) (not (string=? o (car offsets)))) offsets)))))

    (test (string-append "on " name ", nor do they take it from its end")
      (parameterize ([shown (show! p 300 "")])
        (settle!)
        (scroll-to! "box.scrollHeight")
        (let-values ([(hidden offsets) (typed-ahead lines)])
          (check-equal? '() hidden)
          (check-equal? '() (ends offsets)))))

    (test (string-append "on " name ", a word typed ahead over many rows of the foot never hides the cursor or takes the part above from its end")
      (parameterize ([shown (show! p 300 "")])
        (settle!)
        (scroll-to! "box.scrollHeight")
        (let-values ([(hidden offsets) (typed-ahead (long-word 90))])
          (check-equal? '() hidden)
          (check-equal? '() (ends offsets)))
        (check-equal? '#() (views-test/previews:errors p)))))
  (list narrow wide) '("a phone's width" "a desktop's width"))
