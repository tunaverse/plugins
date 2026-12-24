#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (tables) (hooks) (keys) (modes) (buffers) (document) (views) (layout)
        (layout-split) (editing) (files) (jump-history) (ui) (outline) (outline-list) (outline-test toy) (ui-test forest))

(options:set! outline:idle-delay 0.05)

(keys:bind! keys:global "C-c o s" outline-list:show)

(define cart-text "notes\nclass Cart\n  method total\n    body\n  method add\n    body\nfunction helper\n  body\n")

(define cart (buffers:make "cart.toy" cart-text))
(modes:set-major-mode outline-test/toy:mode cart)

(define (view) (layout:selected-view))

(define (cart-view) (find (lambda (v) (eq? (views:buffer v) cart)) (layout:views)))

(define (list-buffer) (buffers:find "*Outline cart.toy*"))

(define (list-view) (find (lambda (v) (eq? (views:buffer v) (list-buffer))) (layout:views)))

(define (place v)
  (let* ([doc (buffers:document (views:buffer v))] [p (views:point v)]) (list (document:line doc p) (document:column doc p 8))))

(define (selected-row) (ui-test/forest:at (list-view)))

(define (rows) (ui-test/forest:keys (list-buffer)))

(define (row? path) (and (member path (rows)) #t))

(define (open? path) (and (exists (lambda (row) (equal? path (ui:tree-row-key row))) (ui:tree-expanded-rows (list-buffer))) #t))

(define (select-row! path) (ui-test/forest:go! (list-view) path))

(define (start!)
  (layout:switch-to-buffer cart)
  (views:set-point! (view) (editing:line-position cart 4 6))
  (test-user:press! "C-c o s")
  (test-runner:wait-until (lambda () (and (list-buffer) (eq? (view) (list-view))))))

(define (finish!)
  (layout:select! (cart-view))
  (layout:reset-layout))

(test "show lists the outline in another view, which it selects, one row for each entry, the row of the entry at point selected"
  (start!)
  (check-equal? "*Outline cart.toy*" (buffers:name (views:buffer (view))))
  (check-equal? "Cart/total" (selected-row))
  (check-equal? '("Cart" "Cart/total" "Cart/add" "helper") (rows))
  (check-equal? '(("Cart" "class" "type") ("total" "method" "function.method") ("add" "method" "function.method")
                  ("helper" "function" "function"))
                (map (lambda (e) (list (test-user:element-text e) (test-user:element-attribute e "data-kind")
                                       (test-user:element-attribute e "data-face")))
                     (test-user:elements-with (test-user:screen) "data-kind")))
  (finish!))

(test "RET goes to the selected row's entry name in the listed buffer's view, selects it and records the place, so M-, returns"
  (start!)
  (select-row! "Cart/add")
  (test-user:press! "RET")
  (check (eq? (view) (cart-view)))
  (check-equal? '(5 9) (place (view)))
  (test-user:press! "M-,")
  (check-equal? '(4 6) (place (view)))
  (finish!))

(test "the middle button on an entry's name goes to its entry, as the left does"
  (start!)
  (test-user:click-element!
    (find (lambda (e) (equal? "helper" (test-user:element-text e))) (test-user:elements-with (test-user:screen) "data-kind"))
    "<mouse-2>")
  (check (eq? (view) (cart-view)))
  (check-equal? '(7 9) (place (view)))
  (finish!))

(test "SPC goes to the entry and leaves the list's view selected"
  (start!)
  (select-row! "helper")
  (test-user:press! "SPC")
  (check (eq? (view) (list-view)))
  (check-equal? '(7 9) (place (cart-view)))
  (finish!))

(test "n and p select the next and previous rows and show their entries, the list's view staying selected and nothing recorded"
  (start!)
  (let ([places (length (jump-history:places))])
    (test-user:press! "n")
    (check-equal? "Cart/add" (selected-row))
    (check-equal? '(5 9) (place (cart-view)))
    (test-user:press! "p")
    (check-equal? "Cart/total" (selected-row))
    (check-equal? '(3 9) (place (cart-view)))
    (check (eq? (view) (list-view)))
    (check-equal? places (length (jump-history:places))))
  (finish!))

(test "TAB on a parent folds its children and unfolds them; S-TAB cycles every section"
  (start!)
  (select-row! "Cart")
  (test-user:press! "TAB")
  (check (not (open? "Cart")))
  (test-user:press! "TAB")
  (check (open? "Cart"))
  (test-user:press! "S-TAB")
  (check (not (open? "Cart")))
  (test-user:press! "S-TAB")
  (check (open? "Cart"))
  (finish!))

(test "an edit of the listed buffer remakes the list once the outline is made again at idle, keeping folds and the selected entry"
  (start!)
  (select-row! "Cart")
  (test-user:press! "TAB")
  (select-row! "helper")
  (let ([add (editing:line-position cart 5 9)] [end (editing:line-position cart 9 0)])
    (buffers:replace! cart end end "function extra\n")
    (buffers:replace! cart add (+ add 3) "plus"))
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (row? "extra")))
  (check-equal? '(("Cart" "helper" "extra") "helper") (list (rows) (selected-row)))
  (select-row! "Cart")
  (test-user:press! "TAB")
  (check-equal? '("Cart" "Cart/total" "Cart/plus" "helper" "extra") (rows))
  (let ([plus (editing:line-position cart 5 9)] [extra (editing:line-position cart 9 0)])
    (buffers:replace! cart extra (+ extra 15) "")
    (buffers:replace! cart plus (+ plus 4) "add"))
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (row? "Cart/add")))
  (check-equal? '("Cart" "Cart/total" "Cart/add" "helper") (rows))
  (finish!))

(test "after a remake that changes no name, as an edit inside a body gives, the list still follows its buffer's renames"
  (start!)
  (let ([body (editing:line-position cart 4 4)] [asked (outline-test/toy:asked cart)])
    (buffers:replace! cart body body "x")
    (test-user:press! "C-l")
    (test-runner:wait-until (lambda () (> (outline-test/toy:asked cart) asked))))
  (let ([add (editing:line-position cart 5 9)])
    (buffers:replace! cart add (+ add 3) "plus"))
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (row? "Cart/plus")))
  (let ([plus (editing:line-position cart 5 9)] [body (editing:line-position cart 4 4)])
    (buffers:replace! cart plus (+ plus 4) "add")
    (buffers:replace! cart body (+ body 1) ""))
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (row? "Cart/add")))
  (finish!))

(test "after remakes that change no name, RET goes to an entry though the edits before the last of them are forgotten"
  (start!)
  ;; Room for the last few edits: each takes 32 beside its text.
  (options:set! buffers:log-limit 140)
  (let ([body (editing:line-position cart 4 4)])
    (do ([i 0 (+ i 1)]) ((= i 10))
      (buffers:replace! cart body body "x")
      (outline:get cart)
      (test-user:settle))
    (options:unset! buffers:log-limit)
    (select-row! "Cart/add")
    (check-equal? '() (test-runner:reports-during (lambda () (test-user:press! "RET"))))
    (check-equal? '(5 9) (place (cart-view)))
    (buffers:replace! cart body (+ body 10) "")
    (outline:get cart))
  (finish!))

(test "a remake that changes no name, kind or range gives the list no rows again"
  (start!)
  (let ([given 0] [asked (outline-test/toy:asked cart)])
    (define (note set-rows! tree key rows) (set! given (+ given 1)) (set-rows! tree key rows))
    (advice-add! ui:set-tree-rows! note)
    (outline:forget! cart)
    (outline:get cart)
    (test-user:settle)
    (test-user:press! "C-l")
    (check-equal? (list (+ asked 1) 0) (list (outline-test/toy:asked cart) given))
    (advice-remove! ui:set-tree-rows! note))
  (finish!))

(test "g forgets the outline and makes the list again at once"
  (options:set! outline:idle-delay 30)
  (start!)
  (let ([add (editing:line-position cart 5 9)])
    (buffers:replace! cart add (+ add 3) "plus"))
  (check (not (row? "Cart/plus")))
  (test-user:press! "g")
  (test-runner:wait-until (lambda () (row? "Cart/plus")))
  (let ([plus (editing:line-position cart 5 9)])
    (buffers:replace! cart plus (+ plus 4) "add"))
  (test-user:press! "g")
  (test-runner:wait-until (lambda () (row? "Cart/add")))
  (options:set! outline:idle-delay 0.05)
  (finish!))

(test "with outline-list:follow? the selected row follows point in the listed buffer after each command"
  (options:set! outline-list:follow? #t)
  (start!)
  (layout:select! (cart-view))
  (test-user:press! "C-n")
  (check-equal? "Cart/add" (selected-row))
  (test-user:press! "C-n C-n")
  (check-equal? "helper" (selected-row))
  (options:unset! outline-list:follow?)
  (finish!))

(test "a list no view draws is not remade, and is current on the screen that shows it again"
  (start!)
  (let ([list-buffer (list-buffer)] [asked (outline-test/toy:asked cart)] [end (editing:line-position cart 9 0)])
    (views:set-buffer! (list-view) (buffers:make " *elsewhere*" ""))
    (test-user:settle)
    (let ([version (buffers:version list-buffer)])
      (buffers:replace! cart end end "function extra\n")
      (outline:get cart)
      (test-user:settle)
      (check-equal? (list version (+ asked 1)) (list (buffers:version list-buffer) (outline-test/toy:asked cart)))
      (views:set-buffer! (layout:selected-view) list-buffer)
      (test-user:settle)
      (check-equal? '("Cart" "total" "add" "helper" "extra") (map test-user:element-text (test-user:elements-with (test-user:screen) "data-kind")))
      (buffers:replace! cart end (+ end 15) "")
      (outline:get cart)
      (test-user:settle)
      (check (not (row? "extra")))))
  (finish!))

(test "a name that holds a line break is one row, with a space in its place"
  (define (source b)
    (and (equal? "broken.txt" (buffers:name b))
         (outline:make-outline b (buffers:version b) (list (outline:make-entry "one\ntwo" 'heading 1 8 1)))))
  (hooks:add! outline:sources source)
  (layout:switch-to-buffer (buffers:make "broken.txt" "one\ntwo\n"))
  (test-user:press! "C-c o s")
  (check-equal? "one two\n" (document:text (buffers:document (views:buffer (view)))))
  (test-user:press! "RET")
  (check-equal? "broken.txt" (buffers:name (views:buffer (view))))
  (hooks:remove! outline:sources source)
  (layout:reset-layout))

(test "M-RET goes to the entry and quits the list's view"
  (start!)
  (select-row! "helper")
  (test-user:press! "M-RET")
  (check-equal? #f (list-view))
  (check (eq? (view) (cart-view)))
  (check-equal? '(7 9) (place (view))))

(test "a buffer with no outline raises This buffer has no outline"
  (layout:switch-to-buffer (buffers:make "plain.txt" "text"))
  (check-equal? '("This buffer has no outline")
                (map (lambda (c) (and (message-condition? c) (condition-message c)))
                     (test-runner:reports-during (lambda () (test-user:press! "C-c o s"))))))

(test "files:directory of an outline list is the folder of the buffer it lists"
  (let ([folder (string-append (getenv "HOME") "/notes/")])
    (mkdir folder)
    (call-with-output-file (string-append folder "plan.toy") (lambda (p) (put-string p cart-text)))
    (let ([plan (files:visit (string-append folder "plan.toy"))])
      (modes:set-major-mode outline-test/toy:mode plan)
      (layout:switch-to-buffer plan)
      (test-user:press! "C-c o s")
      (test-runner:wait-until (lambda () (buffers:find "*Outline plan.toy*")))
      (check-equal? folder (files:directory (buffers:find "*Outline plan.toy*"))))))
