#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (tables) (buffers) (document) (views) (chat) (chat conversation) (chat drawing) (chat source) (chat-test fake-talks)
        (chat-test fake-agents) (chat-test) (rich-text-test page))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! e)

(define b (chat/conversation:buffer e))

(define (opens)
  (map (lambda (el) (and (test-user:element-attribute el "data-open") #t))
       (test-user:elements (test-user:screen) "chat-thinking")))

(test "the thinking and tool-call kinds fold"
  (check (tables:ref chat/drawing:block-kinds chat/drawing:thinking #f))
  (check (tables:ref chat/drawing:block-kinds chat/drawing:tool-call #f)))

(test "TAB on a block's header unfolds it, and TAB again folds it; elsewhere in the conversation there is no block"
  (chat-test/fake-talks:add! e 'thinking "Pondering")
  (chat-test/fake-talks:add! e 'thinking "Weighing")
  (chat-test/fake-talks:reply! e "Answer")
  (test-user:settle)
  (check-equal? '(#f #f) (opens))
  (chat-test:at! b "Thinking")
  (test-user:press! "TAB")
  (check-equal? '(#t #f) (opens))
  (test-user:press! "TAB")
  (check-equal? '(#f #f) (opens))
  (chat-test:at! b "Answer")
  (check-equal? '("no block is at point") (chat-test:press! "TAB")))

(test "C-c C-o folds every block while any is unfolded, else unfolds every one"
  (chat-test:at! b "Thinking")
  (test-user:press! "TAB")
  (test-user:press! "C-c C-o")
  (check-equal? '(#f #f) (opens))
  (test-user:press! "C-c C-o")
  (check-equal? '(#t #t) (opens)))

(test "folds belong to the chat's session: a block of another session starts folded where an unfolded one was"
  (chat-test/fake-talks:move! e "another-session")
  (test-user:settle)
  (check-equal? '(#f #f) (opens)))

(test "chat:toggle-thinking turns chat/drawing:thinking-shown? over, says which, and every chat is drawn again"
  (check-equal? #f (chat/drawing:thinking-shown?))
  (check-equal? '("Finished thinking is shown") (chat-test:reports-during (lambda () (chat-test:run! chat:toggle-thinking))))
  (test-user:settle)
  (check-equal? #t (chat/drawing:thinking-shown?))
  (check-equal? '(#t #t) (opens))
  (check-equal? '("Finished thinking is folded") (chat-test:reports-during (lambda () (chat-test:run! chat:toggle-thinking))))
  (test-user:settle)
  (check-equal? #f (chat/drawing:thinking-shown?))
  (check-equal? '(#f #f) (opens)))

(test "chat/drawing:markdown-blocks keys each block with the part's key; a streaming text is read unfinished, a history text plain until chat's thread converts it"
  (check-equal? '((rich-text:paragraph ((key 3 . 0)) "Reply " (rich-text:strong () "49") "\n"))
    (chat/drawing:markdown-blocks "Reply **49**" (chat/drawing:text-state live) 3))
  (check-equal? '((rich-text:paragraph ((key 3 . 0)) "Some " (rich-text:strong () "bol") "\n"))
    (chat/drawing:markdown-blocks "Some **bol" (chat/drawing:text-state streaming) 3))
  (let ([text "History **50**"])
    (check-equal? '((rich-text:paragraph ((key 0 . 0)) "History **50**\n")) (chat/drawing:markdown-blocks text (chat/drawing:text-state history) 0))
    (test-runner:wait-until
      (lambda () (equal? '((rich-text:paragraph ((key 0 . 0)) "History " (rich-text:strong () "50") "\n"))
                         (chat/drawing:markdown-blocks text (chat/drawing:text-state history) 0))))))

(test "the closed sets are forms that refuse a misspelling"
  (check-equal? '(error history) (list (chat/source:level error) (chat/drawing:text-state history)))
  (check-raises syntax-violation? (load-module! '(chat-test bad-source level))))

(define (panel-opens)
  (map (lambda (el) (and (test-user:element-attribute el "data-open") #t))
       (test-user:elements (test-user:screen) "fake-panel")))

(test "a block the source draws above the prompt folds as the conversation's do: TAB, C-c C-o, and a fold of the session's own"
  (chat-test/fake-talks:move! e "panel-session")
  (chat-test/fake-talks:talk-above-set! e (list chat-test/fake-agents:panel))
  (chat/conversation:changed! e)
  (test-user:settle)
  (check-equal? '(#f) (panel-opens))
  (chat-test:at! b "Panel")
  (test-user:press! "TAB")
  (check-equal? '(#t) (panel-opens))
  (check-equal? '("PanelInside") (map test-user:element-text (test-user:elements (test-user:screen) "fake-panel")))
  (test-user:press! "C-c C-o")
  (check-equal? '((#f) (#f #f)) (list (panel-opens) (opens)))
  (test-user:press! "C-c C-o")
  (check-equal? '((#t) (#t #t)) (list (panel-opens) (opens)))
  (chat-test/fake-talks:move! e "another-panel-session")
  (test-user:settle)
  (check-equal? '(#f) (panel-opens)))

(test "every block kind is drawn with the class chat-block, which marks it folded or open"
  (check-equal? 3 (length (test-user:elements (test-user:screen) "chat-block"))))

(test "two conversations holding one item keep their own folds of it"
  (let ([other (chat-test/fake-talks:start 'echo (getenv "HOME"))])
    (chat-test/fake-talks:talk-items-set! other (chat-test/fake-talks:talk-items e))
    (chat-test:at! b "Thinking")
    (test-user:press! "TAB")
    (check-equal? '(#t #f) (opens))
    (chat/conversation:show! other)
    (test-user:settle)
    (check-equal? '(#f #f) (opens))
    (chat/conversation:show! e)
    (test-user:settle)
    (check-equal? '(#t #f) (opens))))

(test "chat/drawing:changed-lines gives an edit's removed lines, then its added ones, each ending its line"
  (check-equal? (list (chat/drawing:removed '() "a\n") (chat/drawing:removed '() "b\n") (chat/drawing:added '() "c\n")) (chat/drawing:changed-lines "a\nb" "c\n"))
  (check-equal? (list (chat/drawing:added '() "new\n")) (chat/drawing:changed-lines #f "new")))

;;; Groups of finished calls

(define talk (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! talk)

(define talk-buffer (chat/conversation:buffer talk))

(define (headers) (map test-user:element-text (test-user:elements (test-user:screen) "chat-header")))

(define (groups) (map (lambda (el) (and (test-user:element-attribute el "data-open") #t)) (test-user:elements (test-user:screen) "chat-group")))

(define (call! . spec)
  (chat-test/fake-talks:add! talk 'tool spec)
  (test-user:settle))

(define (command! subject . spec)
  (apply call! (cons 'subject subject) (cons 'output subject) spec))

(define (file! kind path)
  (call! (cons 'call-kind kind) (cons 'name "file") (cons 'subject path) (cons 'targets (list path))))

(define (ask! text)
  (chat-test/fake-talks:add! talk 'user text)
  (test-user:settle))

(define (click! header)
  (test-user:click-element! (find (lambda (el) (string=? (test-user:element-text el) header)) (test-user:elements (test-user:screen) "chat-header"))))

(test "finished calls next to each other fold into one row that says what they did, a file read twice once; one call stays as it is"
  (ask! "One")
  (command! "make")
  (check-equal? '("bash make") (headers))
  (file! (chat/drawing:call-kind read) "a.ss")
  (file! (chat/drawing:call-kind read) "a.ss")
  (file! (chat/drawing:call-kind edit) "a.ss")
  (command! "make test")
  (file! (chat/drawing:call-kind read) "b.ss")
  (check-equal? '("Ran 2 commands, read 2 files, edited 1 file") (headers))
  (check-equal? '(#f) (groups)))

(test "a call that runs, failed, shows pictures, or says no kind ends the run and stays out, in its place"
  (ask! "Two")
  (command! "a")
  (command! "b")
  (command! "c" '(state . running))
  (command! "d")
  (command! "e")
  (command! "f" '(state . failed))
  (command! "g")
  (command! "h" '(pictures . #t))
  (command! "i")
  (command! "j" '(call-kind . #f))
  (check-equal? '("Ran 2 commands, read 2 files, edited 1 file" "Ran 2 commands" "bash c" "Ran 2 commands" "bash f" "bash g" "bash h" "bash i" "bash j")
    (headers)))

(define (parts! . parts)
  (chat-test/fake-talks:add! talk 'parts parts)
  (test-user:settle))

(define (tool subject) `(tool (subject . ,subject) (output . ,subject)))

(test "a run crosses items; folded finished thinking between its calls goes with them, and text or shown thinking ends it"
  (ask! "Three")
  (parts! '(thinking . "Before") (tool "k") '(thinking . "Between"))
  (parts! (tool "l"))
  (parts! '(thinking . "After") "Some words" (tool "m") (tool "n"))
  (check-equal? '("Thinking" "Ran 2 commands" "Thinking" "Ran 2 commands") (list-tail (headers) 9))
  (chat-test:run! chat:toggle-thinking)
  (test-user:settle)
  (check-equal? '("Thinking" "bash k" "Thinking" "bash l" "Thinking" "Ran 2 commands") (list-tail (headers) 9))
  (chat-test:run! chat:toggle-thinking)
  (test-user:settle))

(define (at-last! string)
  (let ([text (chat-test:text talk-buffer)] [n (string-length string)])
    (let loop ([i (- (string-length text) n)])
      (if (string=? (substring text i (+ i n)) string)
          (views:set-point! (chat-test:view) (document:position (buffers:document talk-buffer) i (document:unit characters)))
          (loop (- i 1))))))

(define (last-headers n) (let ([all (headers)]) (list-tail all (- (length all) n))))

(define (outputs) (map rich-text-test/page:text (test-user:elements (test-user:screen) "chat-output")))

(test "TAB on a group's header opens it to its calls' rows, each of which opens; a call that finishes joins it, and it stays open"
  (ask! "Four")
  (parts! (tool "first call") (tool "second call"))
  (at-last! "Ran 2 commands")
  (test-user:press! "TAB")
  (check-equal? '("Ran 2 commands" "bash first call" "bash second call") (last-headers 3))
  (at-last! "first call")
  (test-user:press! "TAB")
  (check-equal? '("first call") (outputs))
  (command! "third call")
  (check-equal? '("Ran 3 commands" "bash first call" "bash second call" "bash third call") (last-headers 4))
  (check-equal? '("first call") (outputs)))

(test "a click on a group's header, or on a call's, folds and unfolds it"
  (click! "Ran 3 commands")
  (test-user:settle)
  (check-equal? #f (member "bash third call" (headers)))
  (click! "Ran 3 commands")
  (test-user:settle)
  (check (member "bash third call" (headers)))
  (click! "bash third call")
  (test-user:settle)
  (check-equal? '("first call" "third call") (outputs))
  (click! "bash third call")
  (test-user:settle)
  (check-equal? '("first call") (outputs)))

(define (opened class) (map (lambda (el) (and (test-user:element-attribute el "data-open") #t)) (test-user:elements (test-user:screen) class)))

(test "C-c C-o folds every group and call while any is unfolded, else unfolds every one, those in folded groups too"
  (test-user:press! "C-c C-o")
  (check-equal? '() (filter values (groups)))
  (test-user:press! "C-c C-o")
  (check (for-all values (groups)))
  (check (for-all values (opened "chat-tool-call")))
  (check (< 20 (length (opened "chat-tool-call"))))
  (test-user:press! "C-c C-o")
  (check-equal? '() (filter values (append (groups) (opened "chat-tool-call")))))

(test "with chat/drawing:group-calls? off every call is a row of its own"
  (options:set! chat/drawing:group-calls? #f)
  (test-runner:wait-until (lambda () (null? (groups))))
  (check (member "bash third call" (headers)))
  (options:unset! chat/drawing:group-calls?)
  (test-runner:wait-until (lambda () (pair? (groups)))))

(test "a call opened while it ran is not hidden when it finishes"
  (ask! "Five")
  (command! "quick")
  (command! "slow" '(state . running) '(output . "halfway"))
  (chat-test:at! talk-buffer "slow")
  (test-user:press! "TAB")
  (chat-test/fake-talks:talk-items-set! talk
    (map (lambda (item)
           (if (and (eq? (vector-ref item 1) 'tool) (equal? (cdr (assq 'subject (vector-ref item 2))) "slow"))
               (vector (vector-ref item 0) 'tool (cons '(state . done) (vector-ref item 2)))
               item))
      (chat-test/fake-talks:talk-items talk)))
  (chat/conversation:changed! talk)
  (test-user:settle)
  (check-equal? '("Ran 2 commands" "bash quick" "bash slow") (list-tail (headers) (- (length (headers)) 3))))

(test "where an item in a group starts: its own row while the group is open, its group's header while folded"
  (let* ([entry (chat/source:check-conversation 'test talk)]
         [item (car (reverse (chat-test/fake-talks:talk-items talk)))]
         [at (lambda ()
               (let ([start (chat/conversation:item-start entry talk talk-buffer item)])
                 (substring (buffers:text-between (buffers:document talk-buffer) start (+ start 12)) 0 4)))])
    ;; Open, as one of its calls is.
    (check-equal? "bash" (at))
    (at-last! "Ran 2 commands")
    (test-user:press! "TAB")
    (check-equal? "Ran " (at))))

;;; A group that forms where point is

(define (fresh-talk!)
  (set! talk (chat-test/fake-talks:start 'echo (getenv "HOME")))
  (chat/conversation:show! talk)
  (set! talk-buffer (chat/conversation:buffer talk))
  (ask! "Go"))

(define (finish! subject)
  (chat-test/fake-talks:talk-items-set! talk
    (map (lambda (item)
           (if (and (eq? (vector-ref item 1) 'tool) (equal? (cdr (assq 'subject (vector-ref item 2))) subject))
               (vector (vector-ref item 0) 'tool (cons '(state . done) (vector-ref item 2)))
               item))
      (chat-test/fake-talks:talk-items talk)))
  (chat/conversation:changed! talk)
  (test-user:settle))

(define (at-point n)
  (let ([at (views:point (chat-test:view))])
    (buffers:text-between (buffers:document talk-buffer) at (+ at n))))

(test "folding a call inside a group that is open for it leaves the group open and point on the call"
  (fresh-talk!)
  (command! "one")
  (command! "two" '(state . running))
  (chat-test:at! talk-buffer "one")
  (test-user:press! "TAB")
  (finish! "two")
  (check-equal? '("Ran 2 commands" "bash one" "bash two") (headers))
  (chat-test:at! talk-buffer "one")
  (test-user:press! "TAB")
  (check-equal? '("Ran 2 commands" "bash one" "bash two") (headers))
  (check-equal? '() (outputs))
  (check-equal? "one" (at-point 3)))

(test "point in an opened call's output stays there as the next call finishes and they group"
  (fresh-talk!)
  (call! '(subject . "one") '(output . "first\nTARGET line\nlast"))
  (command! "two" '(state . running))
  (chat-test:at! talk-buffer "one")
  (test-user:press! "TAB")
  (chat-test:at! talk-buffer "TARGET")
  (finish! "two")
  (check-equal? '("Ran 2 commands" "bash one" "bash two") (headers))
  (check-equal? "TARGET line" (at-point 11)))

(test "point in the words after the calls stays there as they group"
  (fresh-talk!)
  (command! "one")
  (command! "two" '(state . running))
  (chat-test/fake-talks:reply! talk "Some later words")
  (test-user:settle)
  (chat-test:at! talk-buffer "later")
  (finish! "two")
  (check-equal? '("Ran 2 commands") (headers))
  (check-equal? "later words" (at-point 11)))

(test "your message is drawn with the lines you typed, the rest of its Markdown holding; a reply's single line break is a space"
  (let ([t (chat-test/fake-talks:start 'echo (getenv "HOME"))])
    (chat/conversation:show! t)
    (chat-test/fake-talks:add! t 'user "one\ntwo **three**\n\n```\nfour\n```\n- five\n- six")
    (chat-test/fake-talks:reply! t "seven\neight")
    (test-user:settle)
    (let ([texts (lambda (class) (map rich-text-test/page:text (test-user:elements (test-user:screen) class)))])
      (check-equal? '("one" "two three" "four" "five" "six")
        (map test-user:element-text (test-user:elements (car (test-user:elements (test-user:screen) "chat-user-message")) "line")))
      (check-equal? '("seven eight") (texts "chat-reply")))))
