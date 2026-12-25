#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (hooks) (views) (layout) (buffers) (document) (editing) (completion)
        (completion-popup) (design-tokens) (web-test relay) (views-test settled) (completion-test sessions))

(define page (test-browser:open (page-options [width 700] [height 600]) web-test/relay:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (word-region)
  (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)] [s (editing:forward-word-position b p -1)])
    (and (< s p) (= (editing:forward-word-position b s 1) p)
         (completion:region s p (list (completion:source (candidates '#("alpha" "almond" "alpine"))))))))

(hooks:add! completion:find-region word-region)

(define b (buffers:make (buffers:free-name "words") "one\ntwo\nal\nfour\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (selected) (completion-test/sessions:selected-text (completion-test/sessions:session)))

(define (string-contains s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

;; The questions the page's scrollers have answered.
(define (answers)
  (length (filter (lambda (body) (and (string? body) (string-contains body "\"q\":")))
                  (vector->list (evaluate "window.__relay.log")))))

(test "Down and Up while a popup lists the completions at point select the next and the one before, the cursor stays in its line, and the page is asked nothing about rows: the popup takes the keys from the commands that move by rows"
  (let ([at (+ (document:line-start (buffers:document b) 3) 2)])
    (views:set-point! v at)
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-M-i")
    (check-equal? #f (selected))
    (let ([before (answers)])
      (check-equal? '()
        (test-runner:reports-during
          (lambda ()
            (test-browser:press! page "<down>")
            (check-equal? "alpha" (selected))
            (test-browser:press! page "<down>")
            (check-equal? "almond" (selected))
            (test-browser:press! page "<up>")
            (check-equal? "alpha" (selected)))))
      (check-equal? (list before at) (list (answers) (views:point v))))
    (test-browser:press! page "C-g")))

(define (rows-in p)
  (vector->list
    (views-test/settled:evaluate p
      "(() => { const r = document.querySelector('.completion-popup .completion-rows').getBoundingClientRect(); return [r.left, r.right, innerWidth]; })()")))

(test "a popup's rows are completion-popup:width wide, and in a window narrower than that as wide as the window"
  (let ([narrow (test-browser:open (page-options [width 300] [height 600]))])
    (views:set-point! v (+ (document:line-start (buffers:document b) 3) 2))
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-M-i")
    (test-browser:wait-for-applied narrow)
    (let ([wide (rows-in page)] [thin (rows-in narrow)])
      (check (> (- (cadr wide) (car wide)) 300))
      (check (<= 0 (car thin) (cadr thin) (caddr thin)))
      (check (> (- (cadr thin) (car thin)) 250)))
    (test-browser:press! page "C-g")))
