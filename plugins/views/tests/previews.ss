#!tuna
(import (tuna) (test) (test-user) (test-runner) (json) (options) (tables) (hooks) (commands) (keys) (modes) (layout)
        (views) (buffers) (editing) (editing-test scene))

(commands:define-command (test-move) "Does nothing." (void))
(commands:define-command (test-other) "Does nothing." (void))

(tables:define-table test-keymap)

(hooks:add! keys:find-keymaps (lambda (c posn) (list test-keymap)) -50)

(tables:set! views:previews test-move "test-move")

(define b (editing-test/scene:show! "hello world\n" 1))

(define (view) (layout:selected-view))

(define (preview-drawn)
  (test-user:settle)
  (let* ([id (number->string (views:id (view)))]
         [el (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
                   (test-user:elements-with (test-user:screen) "data-view"))]
         [p (test-user:element-attribute el "preview")])
    (and p (string->json p))))

(define (keys-drawn) (let ([p (preview-drawn)]) (and p (cdr (assoc "keys" p)))))

(define (drawn key) (let ([found (assoc key (or (keys-drawn) '()))]) (if found (cdr found) 'absent)))

(define (preview-field name) (cdr (assoc name (preview-drawn))))

(define (redraw!) (views:set-point! (view) (if (= (views:point (view)) 1) 2 1)))

(test "each key whose command has a kind is drawn by the page's name for it, and a remapped command's kind is the remapping's"
  (keys:bind! test-keymap "C-f" test-move)
  (keys:bind! test-keymap "<down>" test-move)
  (keys:bind! test-keymap "C-b" test-other)
  (keys:remap! test-keymap test-other test-move)
  (redraw!)
  (check-equal? "test-move" (drawn "C-f"))
  (check-equal? "test-move" (drawn "ArrowDown"))
  (check-equal? "test-move" (drawn "C-b"))
  (tables:remove! test-keymap test-other))

(test "a character key that runs another command than an unnamed character is drawn, with its kind or none, and a key with neither is not"
  (keys:bind! test-keymap "n" test-move)
  (keys:bind! test-keymap "q" test-other)
  (keys:bind! test-keymap "C-c" test-other)
  (redraw!)
  (check-equal? "test-move" (drawn "n"))
  (check-equal? 'null (drawn "q"))
  (check-equal? 'absent (drawn "C-c"))
  (check-equal? 'absent (drawn "x"))
  (tables:remove! test-keymap "n")
  (tables:remove! test-keymap "q")
  (tables:remove! test-keymap "C-c"))

(test "a character key that starts a sequence is drawn with no kind"
  (keys:bind! test-keymap "* m" test-move)
  (redraw!)
  (check-equal? 'null (drawn "*"))
  (tables:remove! test-keymap "* m")
  (tables:remove! test-keymap "*"))

(test "a key bound with Shift is drawn, with its kind or none, so the page does not take it for the key without Shift"
  (keys:bind! test-keymap "S-<down>" test-other)
  (redraw!)
  (check-equal? 'null (drawn "S-ArrowDown"))
  (check-equal? 'absent (drawn "S-ArrowUp"))
  (tables:remove! test-keymap "S-<down>"))

(test "a press is drawn by what it runs on text no keymap claims, not by what the cursor's keymaps bind"
  (keys:bind! test-keymap "<down-mouse-1>" test-other)
  (redraw!)
  (check-equal? 'null (drawn "<down-mouse-1>"))
  (tables:remove! test-keymap "<down-mouse-1>")
  (redraw!)
  (check-equal? "press" (drawn "<down-mouse-1>"))
  (check-equal? 'absent (drawn "S-<down-mouse-1>")))

(test "no preview is drawn while a prefix key or a prefix argument waits"
  (keys:bind! test-keymap "C-f" test-move)
  (test-user:press! "C-x")
  (check-equal? #f (preview-drawn))
  (test-runner:reports-during (lambda () (test-user:press! "C-g")))
  (test-user:press! "C-u")
  (check-equal? #f (preview-drawn))
  (test-user:press! "C-g")
  (check-equal? "test-move" (drawn "C-f")))

(test "with views:show-previews? off the keys are still drawn, and the page told to show nothing; a secret buffer has no preview"
  (options:set! views:show-previews? #f)
  (redraw!)
  (check-equal? "test-move" (drawn "C-f"))
  (check-equal? #f (preview-field "show"))
  (options:set! views:show-previews? #t)
  (redraw!)
  (check-equal? #t (preview-field "show"))
  (buffers:with-buffer b (options:set-local! keys:secret? #t))
  (redraw!)
  (check-equal? #f (preview-drawn))
  (buffers:with-buffer b (options:set-local! keys:secret? #f))
  (redraw!)
  (check-equal? "test-move" (drawn "C-f")))

(test "a plugin's advice decides a key's kind"
  (let ([advice (lambda (next view key command replaced) (if (eq? command test-move) #f (next view key command replaced)))])
    (advice-add! views:preview-kind advice)
    (redraw!)
    (check-equal? 'absent (drawn "C-f"))
    (advice-remove! views:preview-kind advice)
    (redraw!)
    (check-equal? "test-move" (drawn "C-f"))))

(test "a draw asks the kinds of only the commands that have one"
  (keys:bind! test-keymap "C-o" test-other)
  (let* ([asked '()] [advice (lambda (next view key command replaced) (set! asked (cons command asked)) (next view key command replaced))])
    (advice-add! views:preview-kind advice)
    (redraw!)
    (test-user:settle)
    (advice-remove! views:preview-kind advice)
    (check-equal? #t (and (memq test-move asked) #t))
    (check-equal? '() (filter (lambda (command) (not (tables:ref views:previews command #f))) asked)))
  (tables:remove! test-keymap "C-o"))

(test "a command that keys:remap! puts in the place of one with a kind is drawn with that one's kind; one with an entry, or #f, by its own; and advice is given both commands"
  (keys:remap! test-keymap test-move test-other)
  (keys:bind! test-keymap "C-f" test-move)
  (redraw!)
  (check-equal? "test-move" (drawn "C-f"))
  (tables:set! views:previews test-other #f)
  (redraw!)
  (check-equal? 'absent (drawn "C-f"))
  (tables:set! views:previews test-other "test-own")
  (redraw!)
  (check-equal? "test-own" (drawn "C-f"))
  (tables:remove! views:previews test-other)
  (let* ([asked '()] [advice (lambda (next view key command replaced) (set! asked (cons (list key command replaced) asked)) #f)])
    (advice-add! views:preview-kind advice)
    (redraw!)
    (check-equal? 'absent (drawn "C-f"))
    (advice-remove! views:preview-kind advice)
    (check-equal? #t (and (member (list "C-f" test-other test-move) asked) #t)))
  (tables:remove! test-keymap test-move))

(test "a kind that is not a name is reported and not drawn"
  (tables:set! views:previews test-other "Not a name")
  (keys:bind! test-keymap "C-o" test-other)
  (let* ([seen #f] [reported (test-runner:reports-during (lambda () (redraw!) (set! seen (drawn "C-o"))))])
    (check-equal? #t (and (pair? reported) (for-all (lambda (c) (eq? 'views:preview-kind (condition-who c))) reported)))
    (check-equal? 'absent seen))
  (tables:remove! views:previews test-other)
  (tables:remove! test-keymap "C-o"))

(test "a hundred screens of a view whose keymaps do not change take the keys from one walk"
  (redraw!)
  (test-user:settle)
  (let ([walked (views:call-with-view (view) (lambda () (keys:one-key-bindings (test-user:client))))])
    (do ([i 0 (+ i 1)]) ((= i 100))
      (redraw!)
      (test-user:settle))
    (check-equal? #t (for-all eq? walked (views:call-with-view (view) (lambda () (keys:one-key-bindings (test-user:client))))))))

(define (only-by? who reported) (and (pair? reported) (for-all (lambda (c) (eq? who (condition-who c))) reported)))


(test "the preview tells the cursor of a view that has one, with its point, side and mark, and what an advice tells of it"
  (views:set-mark! (view) #f)
  (views:set-point! (view) 3)
  (let ([c (preview-field "cursor")])
    (check-equal? '(3 1 null) (map (lambda (k) (cdr (assoc k c))) '("point" "side" "mark"))))
  (views:set-mark! (view) 5)
  (check-equal? 5 (cdr (assoc "mark" (preview-field "cursor"))))
  (let ([advice (lambda (next view cursor) (cons (cons "test-goal" 40) (next view cursor)))])
    (advice-add! views:preview-cursor advice)
    (redraw!)
    (check-equal? 40 (cdr (assoc "test-goal" (preview-field "cursor"))))
    (advice-remove! views:preview-cursor advice))
  (views:set-mark! (view) #f))

(test "a view with several cursors has no preview"
  (views:set-point! (view) 2)
  (let ([second (views:add-cursor! (view) 6)])
    (test-user:settle)
    (check-equal? #f (preview-drawn))
    (views:remove-cursor! (view) second))
  (redraw!)
  (check-equal? (views:point (view)) (cdr (assoc "point" (preview-field "cursor")))))

(test "an advice tells the kinds what they need of the view"
  (let ([advice (lambda (next view) (cons (cons "test-words" "_") (next view)))])
    (advice-add! views:preview-data advice)
    (redraw!)
    (check-equal? "_" (cdr (assoc "test-words" (preview-field "data"))))
    (advice-remove! views:preview-data advice)))

(test "an advice that tells what the page cannot be sent is reported, and the page told nothing of it"
  (define (seen-with advice-of bad read)
    (let* ([seen #f]
           [reported (test-runner:reports-during
                       (lambda ()
                         (advice-add! advice-of bad)
                         (redraw!)
                         (set! seen (read))
                         (advice-remove! advice-of bad)
                         (redraw!)
                         (test-user:settle)))])
      (cons seen reported)))
  (let ([found (seen-with views:preview-cursor (lambda (next view cursor) (list (cons "test-goal" (lambda () 1))))
                          (lambda () (preview-field "cursor")))])
    (check-equal? #f (assoc "test-goal" (car found)))
    (check-equal? #t (only-by? 'views:preview-cursor (cdr found)))))
