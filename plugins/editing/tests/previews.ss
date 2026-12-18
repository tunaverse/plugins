(import (tuna) (test) (test-user) (options) (tables) (hooks) (views) (buffers) (layout) (modes) (indentation) (syntax) (editing)
        (editing-test scene))

(define (kind key command) (views:call-with-view (layout:selected-view) (lambda () (views:preview-kind (layout:selected-view) key command))))

(define (data) (views:call-with-view (layout:selected-view) (lambda () (views:preview-data (layout:selected-view)))))

(test "typing, DEL, Delete, RET and the word commands preview by their kinds"
  (editing-test/scene:show! "abc" 2)
  (check-equal? "insert" (kind "<printing-char>" editing:self-insert))
  (check-equal? "erase-back" (kind "DEL" editing:delete-backward-char))
  (check-equal? "erase-forward" (kind "<delete>" editing:delete-forward-char))
  (check-equal? "erase-forward" (kind "C-d" editing:delete-char))
  (check-equal? "newline" (kind "RET" editing:newline))
  (check-equal? "word-forward" (kind "M-f" editing:forward-word))
  (check-equal? "word-back" (kind "M-b" editing:backward-word))
  (check-equal? "erase-word-back" (kind "M-DEL" editing:backward-kill-word))
  (check-equal? "erase-word-forward" (kind "M-d" editing:kill-word)))

(test "no text previews in a read-only buffer, and moves still preview there"
  (let ([b (editing-test/scene:show! "abc" 2)])
    (buffers:set-read-only! b #t)
    (check-equal? #f (kind "<printing-char>" editing:self-insert))
    (check-equal? #f (kind "RET" editing:newline))
    (check-equal? "word-forward" (kind "M-f" editing:forward-word))
    (buffers:set-read-only! b #f)))

(test "DEL does not preview where it may dedent"
  (let ([b (editing-test/scene:show! "abc" 2)])
    (buffers:with-buffer b (options:set-local! editing:delete-backward-dedents? #t))
    (check-equal? #f (kind "DEL" editing:delete-backward-char))
    (check-equal? "insert" (kind "<printing-char>" editing:self-insert))))

(test "no text previews where an active region would be replaced, and M-DEL none where it stops at blanks"
  (editing-test/scene:show! "abc def" 2)
  (views:set-mark! (layout:selected-view) 5)
  (check-equal? "insert" (kind "<printing-char>" editing:self-insert))
  (options:set! editing:delete-selection #t)
  (check-equal? #f (kind "<printing-char>" editing:self-insert))
  (check-equal? #f (kind "DEL" editing:delete-backward-char))
  (check-equal? "word-back" (kind "M-b" editing:backward-word))
  (options:set! editing:delete-selection #f)
  (views:set-mark! (layout:selected-view) #f)
  (options:set! editing:backward-kill-word-stops-at-whitespace? #t)
  (check-equal? #f (kind "M-DEL" editing:backward-kill-word))
  (options:set! editing:backward-kill-word-stops-at-whitespace? #f)
  (check-equal? "erase-word-back" (kind "M-DEL" editing:backward-kill-word)))

(tables:define-table indented-keymap)
(hooks:define-hook indented-hook)
(modes:define-major-mode indented (keymap indented-keymap) (hook indented-hook))

(tables:set! indentation:indenters indented (lambda (buffer position) (list 0)))

(test "the kinds are told the buffer's word characters, and how newline breaks a line: alone, as the line above, or by an indenter"
  (let ([b (editing-test/scene:show! "abc" 2)])
    (check-equal? (syntax:buffer-word-characters b) (cdr (assoc "words" (data))))
    (check-equal? "unindented" (cdr (assoc "newline" (data))))
    (buffers:with-buffer b (options:set-local! editing:electric-indent #f))
    (check-equal? "plain" (cdr (assoc "newline" (data))))
    (buffers:with-buffer b (options:set-local! editing:electric-indent #t))
    (modes:set-major-mode indented b)
    (check-equal? #f (assoc "newline" (data)))))

(test "a cursor's preview says whether a motion without Shift takes its mark away"
  (editing-test/scene:show! "abc def" 2)
  (let ([cursor (lambda () (views:call-with-view (layout:selected-view)
                             (lambda () (views:preview-cursor (layout:selected-view) (car (views:cursors (layout:selected-view)))))))])
    (check-equal? '(null #f) (map (lambda (k) (cdr (assoc k (cursor)))) '("goal" "temporary")))
    (test-user:press! "S-<right>")
    (check-equal? #t (cdr (assoc "temporary" (cursor))))
    (test-user:press! "<right>")
    (check-equal? #f (cdr (assoc "temporary" (cursor))))))
