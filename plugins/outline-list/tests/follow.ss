#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (layout-split)
        (layout-tabs) (editing) (ui) (ask) (minibuffer) (timers) (outline) (outline-list) (outline-test toy) (ui-test forest))

(options:set! outline:idle-delay 0.05)

(define (toy name text)
  (let ([b (buffers:make name text)])
    (modes:set-major-mode outline-test/toy:mode b)
    b))

(define cart (toy "cart.toy" "notes\nclass Cart\n  method total\n    body\n  method add\n"))
(define shop (toy "shop.toy" "function open\n  body\nfunction close\n"))
(define plain (buffers:make "plain.txt" "text\n"))

(define user (layout:selected-view))
(views:set-buffer! user cart)

(define place
  (layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))
    `((strip . ,(layout-tabs:strip left)) (labels . ,(layout-tabs:labels icon)) (collapsible . #t))))

(define panel (layout:display-buffer (outline-list:buffer) place))

(define (bar) (layout-tabs:side-tabs (layout:direction left)))

(define (rows)
  (map test-user:element-text (test-user:elements-with (test-user:screen) "data-kind")))

(define (shows? names)
  (lambda () (test-user:settle) (equal? names (rows))))

(define (selected-row) (ui-test/forest:at panel))

(define (line view) (document:line (buffers:document (views:buffer view)) (views:point view)))

(define cart-rows '("Cart" "total" "add"))
(define shop-rows '("open" "close"))

(define (start!)
  (layout:select! user)
  (views:set-buffer! user cart)
  (layout-tabs:set-collapsed! (bar) #f)
  (test-runner:wait-until (shows? cart-rows)))

(test "outline-list:buffer is one buffer titled Outline, and lists the outline of the buffer in the user's window, the entry at point selected"
  (check (eq? (outline-list:buffer) (outline-list:buffer)))
  (check-equal? "Outline" (layout:part-title (layout:view-node panel)))
  (views:set-point! user (editing:line-position cart 4 6))
  (start!)
  (check-equal? "Cart/total" (selected-row)))

(test "it follows the user's window from buffer to buffer, and from view to view"
  (start!)
  (layout:switch-to-buffer shop)
  (test-runner:wait-until (shows? shop-rows))
  (let ([other (layout-split:split-view! user (layout-split:direction row) cart)])
    (layout:select! other)
    (test-runner:wait-until (shows? cart-rows))
    (layout:select! user)
    (test-runner:wait-until (shows? shop-rows))
    (layout:delete-part! (layout:view-node other))))

(test "it does not follow into a panel, a prompt, an outline list or a buffer of Tuna's own, whichever view shows it"
  (start!)
  (let ([asked (outline-test/toy:asked cart)])
    (layout:select! panel)
    (check ((shows? cart-rows)))
    (layout:select! user)
    (spawn-task (lambda (restore) (guard (c [(cancelled? c) (void)]) (ask:line "Name: "))))
    (test-user:settle)
    (check (not (eq? user (layout:selected-view))))
    (check ((shows? cart-rows)))
    (test-user:press! "C-g")
    (layout:select! user)
    (layout:switch-to-buffer (buffers:make " *own*" ""))
    (check ((shows? cart-rows)))
    (layout:switch-to-buffer cart)
    (outline-list:show)
    (check-equal? "*Outline cart.toy*" (buffers:name (views:buffer (layout:selected-view))))
    (check-equal? "Cart/total" (selected-row))
    (check-equal? asked (outline-test/toy:asked cart))
    (test-user:press! "q")))

(test "a buffer with no outline and a killed one leave the list empty, and report nothing"
  (start!)
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (layout:switch-to-buffer plain)
        (test-runner:wait-until (shows? '()))
        (test-user:press! "C-n"))))
  (let ([doomed (toy "doomed.toy" "function last\n")])
    (layout:switch-to-buffer doomed)
    (test-runner:wait-until (shows? '("last")))
    (views:replace-buffer! user)
    (views:set-buffer! user plain)
    (views:set-buffer! user doomed)
    (test-runner:wait-until (shows? '("last")))
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (buffers:kill! doomed)
          (test-user:settle)
          (views:set-buffer! user plain)
          (test-runner:wait-until (shows? '())))))
    (check-equal? '((outline-list:refresh "This buffer has no outline") (outline-list:go-to-entry "Nothing at point"))
                  (map (lambda (r) (list (car r) (cadr r)))
                       (test-runner:shown-reports-during
                         (lambda ()
                           (layout:select! panel)
                           (test-user:press! "g")
                           (test-user:press! "RET")))))))

(test "a buffer whose outline goes, as with another major mode, leaves the list empty"
  (start!)
  (let ([b (toy "turns.toy" "function first\n")])
    (layout:switch-to-buffer b)
    (test-runner:wait-until (shows? '("first")))
    (modes:set-major-mode modes:fundamental b)
    (test-user:press! "C-n")
    (test-runner:wait-until (shows? '()))))

(test "an edit of the buffer remakes the list, the row the user selected kept"
  (start!)
  (ui-test/forest:go! panel "Cart/add")
  (let ([total (editing:line-position cart 3 9)])
    (buffers:replace! cart total (+ total 5) "sum")
    (test-user:press! "C-l")
    (test-runner:wait-until (shows? '("Cart" "sum" "add")))
    (check-equal? "Cart/add" (selected-row))
    (buffers:replace! cart total (+ total 3) "total")
    (test-user:press! "C-l")
    (test-runner:wait-until (shows? cart-rows))))

(test "with outline-list:follow? its selected row follows point in the user's window"
  (options:set! outline-list:follow? #t)
  (start!)
  (views:set-point! user (editing:line-position cart 1 3))
  (test-user:press! "C-n C-n")
  (check-equal? "Cart/total" (selected-row))
  (test-user:press! "C-n C-n")
  (check-equal? "Cart/add" (selected-row))
  (options:unset! outline-list:follow?))

(test "with outline-list:follow?, set in the list alone, an entry typed at point is selected once it is listed"
  (buffers:with-buffer (outline-list:buffer) (options:set-local! outline-list:follow? #t))
  (start!)
  (let ([end (editing:line-position cart 6 0)])
    (views:set-point! user end)
    (test-user:press! "C-l")
    (buffers:replace! cart end end "function typed")
    (views:set-point! user (+ end 14))
    (outline:get cart)
    (test-user:settle)
    (check-equal? "typed" (selected-row))
    (buffers:replace! cart end (+ end 14) "")
    (outline:get cart))
  (buffers:with-buffer (outline-list:buffer) (options:unset-local! outline-list:follow?)))

(test "RET goes to the entry in the window the user works in, though another shows the buffer too"
  (start!)
  (let ([first (layout-split:split-view! user (layout-split:direction row) cart)])
    (views:set-point! first (editing:line-position cart 1 0))
    (layout:select! first)
    (test-user:settle)
    (for-each
      (lambda (work other)
        (views:set-point! work (editing:line-position cart 1 0))
        (layout:select! work)
        (test-user:settle)
        (layout:select! panel)
        (ui-test/forest:go! panel "Cart/add")
        (test-user:press! "RET")
        (check (eq? work (layout:selected-view)))
        (check-equal? 5 (line work))
        (views:set-point! work (editing:line-position cart 1 0)))
      (list first user) (list user first))
    (layout:delete-part! (layout:view-node first))))

(test "undrawn it asks for no outline, and drawn again it lists the buffer the user went to meanwhile"
  (start!)
  (layout-tabs:set-collapsed! (bar) #t)
  (test-user:settle)
  (let ([fresh (toy "fresh.toy" "function one\n")])
    (layout:switch-to-buffer fresh)
    (test-user:press! "C-n")
    (let ([idle? #f])
      (timers:run-when-idle 0.1 (lambda () (set! idle? #t)))
      (test-runner:wait-until (lambda () idle?)))
    (check-equal? 0 (outline-test/toy:asked fresh))
    (layout-tabs:set-collapsed! (bar) #f)
    (test-runner:wait-until (shows? '("one")))))
