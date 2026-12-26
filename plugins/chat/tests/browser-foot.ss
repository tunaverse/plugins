#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (design-tokens) (agents) (views) (buffers) (document) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled) (views-test previews))

(define home (getenv "HOME"))

(define page #f)
(define talk #f)

(define (view) (chat-test:view))
(define (b) (chat/conversation:buffer talk))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

;; JS with the view's element, its scrolling box and its foot's box.
(define (in-view js)
  (evaluate
    (format (string-append
              "(() => { const view = document.getElementById('view-~a'); const box = view.shadowRoot.getElementById('scroller');"
              " const foot = view.shadowRoot.getElementById('foot');"
              " const within = (el, frame) => { const r = el.getBoundingClientRect(); const f = frame.getBoundingClientRect();"
              "   return r.height > 0 && r.top >= f.top - 1 && r.bottom <= f.bottom + 1; };"
              " const one = (s) => view.querySelector(s); return ~a; })()")
      (views:id (view)) js)))

(define (at-end?) (in-view "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))

(define (offset) (in-view "box.scrollTop"))

(define (message-above)
  (evaluate "(document.querySelector('.chat-message-above') || {}).textContent || false"))

(define (row-texts)
  (vector->list (in-view "[...view.querySelectorAll('.chat-ways .ui-button')].map(e => e.textContent)")))

(define (prompt-in-sight?) (in-view "within(one('.chat-prompt .line:last-of-type'), foot)"))

;; How far below the caret the prompt's bottom edge would end inside the
;; foot: its padding and border.
(define (prompt-bottom-whole?)
  (in-view "(() => { const c = view.shadowRoot.querySelector('#foot-carets > [part~=\"primary\"]:not([hidden])'); if (c === null) return false;
              const bottom = one('.chat-prompt').getBoundingClientRect().bottom;
              return c.getBoundingClientRect().bottom < bottom && bottom <= foot.getBoundingClientRect().bottom + 0.5; })()"))

(define (wheel! dy)
  (let ([at (in-view "(() => { const r = box.getBoundingClientRect(); return [r.left + 60, (r.top + r.bottom) / 2]; })()")])
    (test-browser:call (lambda () (page-wheel! page (make-point (vector-ref at 0) (vector-ref at 1)) 0 dy)))
    (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
    (settle!)))

(define (click! selector)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page selector)))))
  (settle!))

(define (press! . keys)
  (for-each (lambda (k) (test-browser:press! page k)) keys)
  (settle!))

(define (point-to! p)
  (views:set-point! (view) p)
  (settle!))

(define (reply! text)
  (chat-test/fake-talks:reply! talk text)
  (test-browser:wait-for-applied page)
  (settle!))

(define (long-reply i)
  (apply string-append (map (lambda (j) (format "Line ~a of answer ~a, with enough words to fill a phone's row.\n\n" j i)) (iota 6))))

(define (fill! messages)
  (for-each (lambda (i)
              (chat-test/fake-talks:add! talk 'user (format "Question ~a about the parser and why it fails on a very long input line\nAnd a second line" i))
              (chat-test/fake-talks:reply! talk (long-reply i)))
    (iota messages)))

(define (show! messages)
  (set! talk (chat-test/fake-talks:start 'echo home))
  (fill! messages)
  (chat/conversation:show! talk)
  (test-browser:wait-for-applied page)
  (settle!))

(define (open! width height)
  (set! page (test-browser:open (page-options [width width] [height height] [color-scheme (color-scheme light)]) views-test/previews:script))
  (test-browser:wait-for-applied page)
  (evaluate views-test/settled:install-js))

(define (close!)
  (test-browser:close! page))

(define (frames keys)
  (views-test/previews:delay! page 150)
  (let ([seen (vector->list (evaluate (format "window.__keys(~a, ~a, 3)" (views:id (view)) keys)))])
    (views-test/previews:wait-for-inputs! page (view))
    (views-test/previews:delay! page 0)
    (settle!)
    (filter (lambda (c) (not (or (equal? c "unseen") (and (vector? c) (vector-ref c 2))))) seen)))

(define new-lines
  "[['Enter',true],'a',['Enter',true],['Enter',true],'b','c',['Enter',true],'d',['Enter',true],['Enter',true],['Enter',true],['Enter',true],['Enter',true],['Enter',true],['Enter',true],['Enter',true],['Enter',true],'e','f']")

(define (tests width)
  (define (named name) (string-append (format "at ~a px, " width) name))

  (test (named "the prompt stays in sight at the end, in the middle and at the start of a long chat")
    (show! 12)
    (check (at-end?))
    (check (prompt-in-sight?))
    (wheel! -600)
    (check (not (at-end?)))
    (check (prompt-in-sight?))
    (wheel! -100000)
    (check (in-view "within(one('.chat-user-message .line'), box)"))
    (check (prompt-in-sight?)))

  (test (named "lines typed quickly with answers held back never hide the cursor, and past the foot's limit the prompt's bottom edge stays whole")
    (show! 12)
    (check-equal? '() (frames new-lines))
    (check (< (in-view "foot.clientHeight") (in-view "0.4 * view.clientHeight + 1.5")))
    (check (> (in-view "foot.scrollHeight - foot.clientHeight") 0))
    (check (prompt-bottom-whole?))
    (check (at-end?))
    (wheel! -600)
    (let ([before (offset)])
      (check-equal? '() (frames new-lines))
      (check-equal? before (offset))
      (check (prompt-bottom-whole?))))

  (test (named "moving up through a long prompt keeps the cursor in the foot, below its line, and its first line shows the prompt's edge")
    (show! 12)
    (frames new-lines)
    (wheel! -600)
    (check-equal? '("↓ Latest") (row-texts))
    (let up ([moves 0])
      (press! "<up>")
      (cond
        [(< (views:point (view)) (chat/conversation:prompt-start talk)) (check (> moves 8))]
        [else
         (check (in-view "within(view.shadowRoot.querySelector('#foot-carets > [part~=\"primary\"]:not([hidden])'), foot)"))
         (when (= (views:point (view)) (chat/conversation:prompt-start talk))
           (check (in-view "one('.chat-prompt').getBoundingClientRect().top >= foot.getBoundingClientRect().top")))
         (up (+ moves 1))])))

  (test (named "Up from the prompt's first row goes into the conversation, where typing is refused")
    (show! 12)
    (point-to! (chat/conversation:prompt-start talk))
    (press! "<up>")
    (check (< (views:point (view)) (chat/conversation:prompt-start talk)))
    (press! "<up>")
    (let ([version (buffers:version (b))])
      (check-equal? 1 (length (chat-test:reports-during (lambda () (test-user:type! "x")))))
      (check-equal? version (buffers:version (b)))))

  (test (named "C-v, M-v and the wheel from the prompt scroll the conversation")
    (show! 12)
    (let ([end (offset)])
      (press! "M-v")
      (check (< (offset) end))
      (let ([back (offset)])
        (press! "C-v")
        (check (> (offset) back))))
    (check (>= (views:point (view)) (chat/conversation:prompt-start talk))))

  (test (named "a streaming reply keeps a reader at the end there, and does not move one who scrolled back, whom Latest tells of it")
    (show! 6)
    (for-each (lambda (i) (reply! (long-reply i))) (iota 4))
    (check (at-end?))
    (check-equal? '() (row-texts))
    (wheel! -500)
    (check-equal? '("↓ Latest") (row-texts))
    (let ([before (offset)])
      (reply! "More of it.\n\n")
      (reply! "And more.\n\n")
      (check-equal? before (offset))
      (check-equal? '("↓ Latest · new") (row-texts))))

  (test (named "Latest goes to the end by a click and by M-> from the conversation or the prompt, and a reply then keeps the view there")
    (show! 12)
    (wheel! -600)
    (click! ".chat-ways .ui-button")
    (check (at-end?))
    (check-equal? '() (row-texts))
    (check-equal? (chat/conversation:prompt-end talk) (views:point (view)))
    (reply! (long-reply 100))
    (check (at-end?))
    (wheel! -600)
    (press! "M->")
    (check (at-end?))
    (reply! (long-reply 101))
    (check (at-end?))
    (wheel! -600)
    (point-to! 1)
    (press! "M->")
    (check (at-end?))
    (check-equal? (chat/conversation:prompt-end talk) (views:point (view))))

  (test (named "sending goes to the end, and the reply that follows keeps it there")
    (show! 12)
    (wheel! -600)
    (test-user:type! "go on")
    (press! "RET")
    (check (at-end?))
    (check-equal? '() (row-texts))
    (reply! (long-reply 102))
    (reply! (long-reply 103))
    (check (at-end?)))

  (test (named "scrolled back into a turn whose message of yours is above, a row at the top shows its first line, cut, which a click goes to")
    (show! 8)
    (check-equal? #f (message-above))
    ;; Point first, as a command moves it, which lets go of the end.
    (let ([p (chat-test:position-of (b) "Line 2 of answer 5" 0)])
      (views:set-point! (view) p)
      (views:place! (view) p (views:edge start)))
    (settle!)
    (check-equal? "↑ Question 5 about the parser and why it fails on a very long input line" (message-above))
    (when (< width 500)
      (check (evaluate "(() => { const e = document.querySelector('.chat-message-above > .chat-column > span'); return e.scrollWidth > e.clientWidth; })()")))
    (click! ".chat-message-above")
    (check (in-view "[...view.querySelectorAll('.chat-user-message')].some(e => e.textContent.startsWith('Question 5') && within(e.querySelector('.line'), box))"))
    (check-equal? #f (message-above))
    (wheel! -300)
    (check (string? (message-above)))
    (press! "M->")
    (check-equal? #f (message-above)))

  (test (named "a question out of sight has a row that goes to it by a click and by C-c C-q, and none while it is in sight")
    (show! 8)
    (chat-test/fake-talks:ask! talk "q1" "Drop the table?" 'buttons)
    (test-browser:wait-for-applied page)
    (settle!)
    (check-equal? '() (row-texts))
    (wheel! -100000)
    (check-equal? '("Waits for your answer" "↓ Latest") (row-texts))
    (click! ".chat-ways .ui-button:first-of-type")
    (check (in-view "within(one('.chat-question .chat-header'), box)"))
    (check (not (member "Waits for your answer" (row-texts))))
    (wheel! -100000)
    (press! "C-c C-q")
    (check (in-view "within(one('.chat-question .chat-header'), box)")))

  (test (named "a scroll of a few pixels back and forth ends at the end, with nothing to go to, as rows of the foot come and go")
    (define (rows! n)
      (chat-test/fake-talks:subagents! talk
        (map (lambda (i)
               (cons (number->string i)
                     (agents:facts [title (format "Part ~a" i)] [program "Sub"] [folder home] [activity (agents:activity working)]
                                   [doing #f] [subagents '()])))
          (iota n)))
      (test-browser:wait-for-applied page)
      (settle!))
    (show! 8)
    (wheel! -5)
    (wheel! 5)
    (for-each
      (lambda (n)
        (rows! n)
        (check (at-end?))
        (check-equal? '() (row-texts))
        (check-equal? #f (message-above)))
      '(0 2 0)))

  (test (named "a question gone to at the view's top stands below your message's row, its title in sight")
    (show! 8)
    (for-each (lambda (i) (chat-test/fake-talks:ask! talk (format "q~a" i) (format "Drop table ~a?" i) 'buttons)) (iota 12))
    (test-browser:wait-for-applied page)
    (settle!)
    (wheel! -100000)
    (click! ".chat-ways .ui-button:first-of-type")
    (check (string? (message-above)))
    (check (in-view "(() => { const t = one('.chat-question .chat-header .line'); const r = t.getBoundingClientRect(); const at = document.elementFromPoint(r.left + 4, (r.top + r.bottom) / 2); return t.contains(at); })()")))

  (test (named "a chat with little said has its prompt at the bottom of the window")
    (show! 1)
    (chat-test/fake-talks:reply! talk "Short.\n")
    (test-browser:wait-for-applied page)
    (settle!)
    (check (< (in-view "view.getBoundingClientRect().bottom - one('.chat-prompt').getBoundingClientRect().bottom") 40))))

(for-each (lambda (width)
            (open! width 700)
            (tests width)
            (close!))
  '(390 1000))

;; What lies over what it should not: each part of the chat owns the
;; pixels where it shows, and no part reaches into another's box.
(define (overlaps)
  (vector->list (in-view "(() => {
    const [s, f] = [box.getBoundingClientRect(), foot.getBoundingClientRect()]; const wrong = [];
    const inside = (r, b) => r.top >= b.top - 0.5 && r.bottom <= b.bottom + 0.5 && r.left >= b.left - 0.5 && r.right <= b.right + 0.5;
    const owns = (el, x, y) => { const at = document.elementFromPoint(x, y); return at !== null && (el.contains(at) || at.contains(el)); };
    const all = (selector) => [...view.querySelectorAll(selector)];
    if (s.bottom > f.top + 0.5) wrong.push('the conversation reaches into the foot');
    const floats = all('.chat-message-above, .chat-ways .ui-button').map((el) => [el, el.getBoundingClientRect()]);
    for (const [el, r] of floats) {
      const name = el.textContent.slice(0, 12);
      if (!inside(r, s)) wrong.push(`${name} leaves the conversation`);
      if (document.elementFromPoint((r.left + r.right) / 2, (r.top + r.bottom) / 2)?.closest('button') !== el) wrong.push(`${name} is covered`);
      if (floats.some(([other, o]) => other !== el && r.left < o.right && o.left < r.right && r.top < o.bottom && o.top < r.bottom)) wrong.push(`${name} meets another`);
    }
    const top = one('.chat-message-above')?.getBoundingClientRect().bottom ?? s.top;
    const rows = (part, from, to) => all(`${part} .line`).map((el) => [el, el.getClientRects()[0]]).filter(([el, r]) => r && r.top >= from - 0.5 && r.bottom <= to + 0.5);
    const above = rows('.chat-transcript', top, s.bottom); const below = rows('.chat-prompt', f.top, f.bottom);
    if (above.length === 0) wrong.push('no row of the conversation shows');
    if (below.length === 0) wrong.push('no row of the prompt shows');
    for (const [el, r] of [...above, ...below]) if (!owns(el, r.left + 3, (r.top + r.bottom) / 2)) wrong.push(`${el.textContent} is covered`);
    for (let x = f.left + 2; x < f.right; x += 20) for (const y of [f.top + 2, (f.top + f.bottom) / 2, f.bottom - 2])
      if (document.elementFromPoint(x, y)?.closest('.chat-transcript, .view-floats')) wrong.push(`the conversation shows in the foot at ${x} ${y}`);
    const caret = view.shadowRoot.querySelector('#foot-carets > [part~=\"primary\"]:not([hidden])');
    if (caret === null || !inside(caret.getBoundingClientRect(), f)) wrong.push('the cursor is not in the foot');
    return wrong; })()")))

(define (work-on! n)
  (chat-test/fake-talks:subagents! talk
    (map (lambda (i)
           (cons (number->string i)
                 (agents:facts [title (format "Review part ~a" i)] [program "Sub"] [folder home] [activity (agents:activity working)]
                               [doing "cargo test"] [subagents '()])))
      (iota n)))
  (test-browser:wait-for-applied page)
  (settle!))

(define (prompt! text)
  (chat/conversation:set-prompt! talk text)
  (point-to! (chat/conversation:prompt-end talk)))

(test "at any height, with a keyboard open or not, the message above, Latest, the conversation and the prompt keep to their own pixels"
  (for-each
    (lambda (height)
      (open! 390 height)
      (show! 1)
      (check-equal? '() (overlaps))
      (show! 12)
      (for-each
        (lambda (prompt)
          (prompt! prompt)
          (press! "M->")
          (check-equal? '() (overlaps))
          (for-each (lambda (dy) (wheel! dy) (check-equal? '() (overlaps))) '(-500 -100000 700)))
        '("" "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten"))
      (check-equal? '("↓ Latest") (row-texts))
      (check (string? (message-above)))
      (chat-test/fake-talks:ask! talk "q1" "Drop the table?" 'buttons)
      (work-on! 3)
      (check-equal? '("Waits for your answer" "↓ Latest · new") (row-texts))
      (check-equal? '() (overlaps))
      (prompt! "")
      (check-equal? '() (overlaps))
      (close!))
    '(844 480 330)))

(test "in a wide window the message above and Latest keep to the conversation's column"
  (open! 1000 700)
  (show! 12)
  (wheel! -600)
  (check-equal? '#(#t #t)
    (in-view "[['.chat-message-above > .chat-column > span', 'left'], ['.chat-ways', 'right']].map(([s, side]) => Math.abs(one(s).getBoundingClientRect()[side] - one('.chat-user-message').getBoundingClientRect()[side]) < 1)"))
  (close!))

(test "nothing in the text moves as the message above and Latest come and go"
  (open! 390 700)
  (show! 8)
  (let ([places (lambda ()
                  (in-view "[box.clientHeight, one('.chat-prompt').getBoundingClientRect().top, one('.chat-transcript').getBoundingClientRect().height,
                             [...view.querySelectorAll('.chat-transcript .line')].at(-1).getBoundingClientRect().top + box.scrollTop]"))])
    (let ([before (places)])
      (check (not (message-above)))
      (wheel! -400)
      (check (message-above))
      (check-equal? '("↓ Latest") (row-texts))
      (check-equal? before (places))))
  (close!))

(test "on a phone with its keyboard open, three rows of the conversation or more stay in sight and the prompt's cursor and Latest do"
  (open! 390 400)
  (show! 12)
  (work-on! 5)
  (frames new-lines)
  (wheel! -100)
  (check (>= (in-view "box.clientHeight / parseFloat(getComputedStyle(view).lineHeight)") 3))
  (check (in-view "within(one('.chat-ways .ui-button'), box)"))
  (check (prompt-bottom-whole?))
  (close!))

(test "a subagent's chat keeps its Back line in sight"
  (open! 390 700)
  (show! 2)
  (let ([child (chat-test/fake-talks:hidden 'echo home)])
    (chat-test/fake-talks:talk-items-set! child (map (lambda (i) (vector i 'reply (long-reply i))) (iota 12)))
    (chat-test/fake-talks:talk-views-set! talk (lambda (keys) (and (equal? keys '("w")) child)))
    (chat-test/fake-talks:subagents! talk
      (list (cons "w" (agents:facts [title "Review"] [program "Sub"] [folder home] [activity (agents:activity working)] [doing #f] [subagents '()]))))
    (test-browser:wait-for-applied page)
    (settle!)
    (click! ".chat-subagent-title")
    (check (in-view "within(one('.chat-parent-line'), foot)"))
    (wheel! -600)
    (check (in-view "within(one('.chat-parent-line'), foot)"))
    (check-equal? '("↓ Latest") (row-texts))
    (click! ".chat-ways .ui-button")
    (check (at-end?)))
  (close!))

(test "of two pages on one chat, one scrolled back shows the message above and Latest, and one at the end has nothing over its text"
  (open! 390 500)
  (let ([phone page])
    (show! 4)
    (open! 1000 900)
    (let ([desktop page])
      (define (floats p)
        (set! page p)
        (test-browser:wait-for-applied p)
        (settle!)
        (list (at-end?) (row-texts) (and (message-above) #t)))
      (set! page phone)
      (wheel! -250)
      (check-equal? '(#f ("↓ Latest") #t) (floats phone))
      (check-equal? '(#t () #f) (floats desktop))
      (close!)
      (set! page phone)
      (close!))))

(test "a finger that starts on the message above or on Latest scrolls the text under it"
  (open! 390 500)
  (test-browser:emulate-touch! page)
  (settle!)
  (show! 8)
  (wheel! -600)
  (for-each
    (lambda (selector)
      (let* ([at (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return [r.left + 10, (r.top + r.bottom) / 2]; })()" selector))]
             [from (make-point (vector-ref at 0) (vector-ref at 1))] [before (offset)])
        (test-browser:touch-down! page 1 from)
        (do ([k 1 (+ k 1)]) ((= k 11))
          (test-browser:touch-move! page 1 (make-point (point-x from) (+ (point-y from) (* 8 k))))
          (evaluate "new Promise((done) => requestAnimationFrame(() => done(true)))"))
        (test-browser:touch-up! page 1)
        (settle!)
        (check (< 40 (- before (offset))))))
    '(".chat-message-above" ".chat-ways .ui-button"))
  (close!))

(test "a finger that scrolls a block of code sideways leaves a chat at its end there as the reply goes on, and the block where it was"
  (open! 390 500)
  (test-browser:emulate-touch! page)
  (settle!)
  (show! 3)
  (let ([code (string-append "```\n" (make-string 100 #\x) "\nshort\n```\n\n")])
    (reply! code)
    (check (at-end?))
    (let* ([slid (lambda () (evaluate "document.querySelector('.rich-text-code-block').scrollLeft"))]
           [at (evaluate "(() => { const r = document.querySelector('.rich-text-code-block').getBoundingClientRect(); return [r.right - 60, (r.top + r.bottom) / 2]; })()")]
           [point (lambda (k) (make-point (- (vector-ref at 0) (* 15 k)) (vector-ref at 1)))])
      (evaluate "(window.__slid = new Promise((done) => document.querySelector('.rich-text-code-block').addEventListener('scrollend', () => done(true), { once: true })), true)")
      (test-browser:touch-down! page 1 (point 0))
      (do ([k 1 (+ k 1)]) ((= k 11))
        (test-browser:touch-move! page 1 (point k))
        (evaluate "new Promise((done) => requestAnimationFrame(() => done(true)))"))
      (test-browser:touch-up! page 1)
      (evaluate "window.__slid")
      (settle!)
      (let ([before (slid)])
        (check (< 40 before))
        (for-each (lambda (i) (reply! (format "More of it, ~a.\n\n" i))) (iota 4))
        (check (at-end?))
        (check-equal? before (slid)))))
  (close!))
