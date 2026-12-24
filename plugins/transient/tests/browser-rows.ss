#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (commands) (keys) (views) (layout) (buffers) (document) (editing)
        (transient) (views-test settled) (views-test reader) (views-test prose))

(transient:define-menu m "A menu of one entry.")

(commands:define-command (nothing) "Does nothing." (void))

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c v" show-m)

(transient:add! m "Entries" (transient:command "x" "Nothing" nothing))

(define page (test-browser:open (page-options [width 700] [height 600]) views-test/reader:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "prose") (views-test/prose:text 40)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (menus) (length (test-browser:call (lambda () (page-query page ".transient-menu")))))

(test "Down while a menu is open closes the menu, which does not bind it, and moves the cursor of the view the menu was shown from a row down, as the page lays the rows out"
  (let* ([doc (buffers:document b)] [start (+ (document:line-start doc 2) 30)])
    (views:set-point! v start)
    (test-browser:press! page "C-c v")
    (settle!)
    (check-equal? 1 (menus))
    (let ([want (cdr (assoc "pos" (evaluate (views-test/reader:call "move" (views:id v) (views-test/reader:plain b) start 1 'null 1))))])
      (check (< start want (document:line-start doc 3)))
      (check-equal? '()
        (test-runner:reports-during (lambda () (test-browser:press! page "<down>") (settle!))))
      (check-equal? (list 0 want) (list (menus) (views:point v))))))

;; The keys that reach COMMAND through the keymaps in force for a key
;; typed in the view the menu was shown from.
(define (keys-of command) (views:with-view v (keys:where-is (test-browser:client page) command)))

(test "every key that the keymaps in force while a menu is open give to the commands that move by rows closes the menu, moves the cursor of the view it was shown from to where the reader lands it, and reports nothing"
  (let* ([doc (buffers:document b)] [start (+ (document:line-start doc 4) 30)])
    (for-each
      (lambda (command rows)
        (let loop ([k 0])
          (views:set-point! v start)
          (test-browser:press! page "C-c v")
          (settle!)
          (check-equal? 1 (menus))
          (let ([keys (keys-of command)])
            (check (pair? keys))
            (if (< k (length keys))
                (let ([want (cdr (assoc "pos" (evaluate (views-test/reader:call "move" (views:id v) (views-test/reader:plain b) start 1 'null rows))))])
                  (check (not (= want start)))
                  (check-equal? '()
                    (test-runner:reports-during (lambda () (test-browser:press! page (list-ref keys k)) (settle!))))
                  (check-equal? (list 0 want) (list (menus) (views:point v)))
                  (loop (+ k 1)))
                (begin
                  (test-browser:press! page "C-g")
                  (settle!)
                  (check-equal? 0 (menus)))))))
      (list editing:next-line editing:previous-line)
      '(1 -1))))
