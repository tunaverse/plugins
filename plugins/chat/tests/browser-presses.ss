#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (agents) (views) (buffers) (document) (layout) (chat) (chat conversation) (chat source)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled))

(define home (getenv "HOME"))

(define page #f)

(define t (chat-test/fake-talks:start 'echo home))

(define child (chat-test/fake-talks:hidden 'echo home))

(chat-test/fake-talks:talk-items-set! child (list (vector 0 'reply "The child's answer")))

(chat-test/fake-talks:talk-views-set! t
  (lambda (keys)
    (cond
      [(equal? keys '("w")) child]
      [(equal? keys '("f")) (chat/source:subagent-summary "Fix the build" '() "It could not fetch.")]
      [else #f])))

(define (sub title)
  (agents:facts [title title] [program "Sub"] [folder home] [activity (agents:activity working)] [doing #f] [subagents '()]))

(define (view) (chat-test:view))

(define (b) (chat/conversation:buffer t))

(define (in-view js)
  (views-test/settled:evaluate page
    (format "(() => { const view = document.getElementById('view-~a'); const box = view.shadowRoot.getElementById('scroller'); return ~a; })()"
      (views:id (view)) js)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(define (long i)
  (apply string-append (map (lambda (j) (format "Line ~a of answer ~a, with enough words to fill a phone's row.\n\n" j i)) (iota 6))))

(define (item! kind what) (chat-test/fake-talks:add! t kind what))

(chat/conversation:show! t)

(for-each (lambda (i) (item! 'user (format "Question ~a" i)) (item! 'reply (long i))) (iota 3))

(item! 'thinking "Pondering")

(item! 'thinking "")

(item! 'user "Run them")

(item! 'reply (long 9))

(item! 'tool '((state . done) (subject . "make one") (output . "one")))

(item! 'tool '((state . done) (subject . "make two") (output . "two")))

(item! 'reply "```\nmake test\n```\n")

(item! 'tool '((state . running) (subject . "sleep") (output . "slept")))

(item! 'reply (long 10))

(chat-test/fake-talks:subagents! t
  (list (cons "w" (sub "Watched"))
        (cons "f" (agents:facts [title "Summed"] [program "Sub"] [folder home] [activity (agents:activity idle)]
                    [turn (agents:turn (agents:outcome failed) (current-time 'time-utc) "No network")]))))

(chat/conversation:set-prompt! t "hello there")

(define (point-in-prompt!)
  (views:set-point! (view) (+ (chat/conversation:prompt-start t) 3))
  (settle!))

(define (in-prompt) (- (views:point (view)) (chat/conversation:prompt-start t)))

(define (element selector)
  (car (test-browser:call (lambda () (page-query page selector)))))

(define (middle selector)
  (let ([p (in-view (format "(() => { const e = view.querySelector('~a') ?? document.querySelector('~a'); const r = e.getBoundingClientRect(); const at = (x) => [x, (r.top + r.bottom) / 2]; return at(r.left + Math.min(20, r.width / 2)); })()" selector selector))])
    (make-point (vector-ref p 0) (vector-ref p 1))))

(define (mouse! selector)
  ;; A block's copy button shows under a pointer alone.
  (when (string=? selector ".rich-text-code-block .ui-action")
    (let ([block (element ".rich-text-code-block")])
      (test-browser:call (lambda () (element-hover! block)))))
  (test-browser:click! page (element selector))
  (settle!))

(define (finger! selector)
  (let ([at (middle selector)])
    (test-browser:touch-down! page 1 at)
    (test-browser:touch-up! page 1)
    (settle!)))

(define (scroll-to! selector)
  (in-view (format "(view.querySelector('~a').scrollIntoView({ block: 'center' }), true)" selector))
  (settle!))

(define (scroll-back!)
  (test-browser:call (lambda () (page-wheel! page (make-point 200 200) 0 -300)))
  (settle!))

(define (texts selector)
  (vector->list (in-view (format "[...document.querySelectorAll('~a')].map(e => e.textContent)" selector))))

(define (count selector) (length (texts selector)))

(define (at-end?) (in-view "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))

(define (presses press!)
  (define (kept what)
    (check-equal? (list what 3) (list what (in-prompt))))

  (test "a press that folds or unfolds leaves point in the prompt: a group's header, a call's, the subagents'"
    (point-in-prompt!)
    (for-each
      (lambda (what selector shown)
        (unless (eq? what 'subagents) (scroll-to! selector))
        (let ([before (count shown)])
          (press! selector)
          (check (not (= before (count shown))))
          (kept what)
          (press! selector)
          (check-equal? before (count shown))
          (kept what)))
      '(group call subagents)
      '(".chat-group .chat-header" ".chat-tool-call[data-state=running] .chat-header" ".chat-subagents .chat-fold-header")
      '(".chat-tool-call" ".chat-output" ".chat-subagent")))

  (test "a press on thinking unfolds it, and one on thinking that holds nothing, which shows no mark, does nothing; both leave point in the prompt"
    (point-in-prompt!)
    (scroll-to! ".chat-thinking .chat-fold-header")
    (check-equal? '("\"▸\"" "none")
      (vector->list (in-view "[...document.querySelectorAll('.chat-thinking .chat-header')].map(e => getComputedStyle(e, '::before').content)")))
    (check-equal? '("Thinking" "Thinking") (texts ".chat-thinking"))
    (press! ".chat-thinking .chat-fold-header")
    (check-equal? '("ThinkingPondering" "Thinking") (texts ".chat-thinking"))
    (kept 'thinking)
    (press! ".chat-thinking .chat-fold-header")
    (check-equal? '("Thinking" "Thinking") (texts ".chat-thinking"))
    (press! ".chat-thinking .chat-empty-header")
    (check-equal? '("Thinking" "Thinking") (texts ".chat-thinking"))
    (kept 'empty))

  (test "a press on a subagent's row opens it, what is known or its chat, and leaves point; Back and q return to it where it was"
    (point-in-prompt!)
    (press! ".chat-subagent[data-status=working] .chat-subagent-title")
    (check (not (eq? (b) (views:buffer (view)))))
    (mouse! ".chat-parent-line .ui-button")
    (check (eq? (b) (views:buffer (view))))
    (kept 'back)
    (press! ".chat-subagent[data-status=working] .chat-subagent-title")
    (test-browser:press! page "q")
    (settle!)
    (kept 'q)
    (press! ".chat-subagent[data-status=failed] .chat-subagent-title")
    (check (pair? (texts ".chat-subagents .chat-output")))
    (kept 'summary)
    (press! ".chat-subagent[data-status=failed] .chat-subagent-title")
    (check-equal? '() (texts ".chat-subagents .chat-output"))
    (kept 'summary-closed))

  (test "a press on Latest or on your message at the top goes there and leaves point in the prompt"
    (point-in-prompt!)
    (scroll-back!)
    (press! ".chat-ways .ui-button")
    (check (at-end?))
    (kept 'latest)
    (scroll-back!)
    (let ([before (in-view "box.scrollTop")])
      (press! ".chat-message-above")
      (check (not (= before (in-view "box.scrollTop"))))
      (kept 'message))
    (press! ".chat-ways .ui-button")
    (kept 'latest-again))

  (test "a press on a block's copy button leaves point in the prompt"
    (point-in-prompt!)
    (scroll-to! ".rich-text-code-block")
    (press! ".rich-text-code-block .ui-action")
    (kept 'copy))

  (test "a press on Waits for your answer goes to the question, and one on an answer answers; point stays in the prompt"
    (chat-test/fake-talks:ask! t (format "q~a" (length (chat-test/fake-talks:talk-answered t))) "Allow rm?" '(((label . "Yes") (key . "y") (value . yes))))
    (settle!)
    (point-in-prompt!)
    (scroll-back!)
    (press! ".chat-ways .ui-button:first-of-type")
    (check (pair? (texts ".chat-question")))
    (kept 'waits)
    (scroll-to! ".chat-question")
    (press! ".chat-question .ui-label")
    (check-equal? '() (texts ".chat-question"))
    ;; The list put point on the answer, which left with its question, so
    ;; point is where one types again.
    (check (<= 0 (in-prompt)))))

(set! page (test-browser:open (page-options [width 1000] [height 500])))

(views-test/settled:evaluate page views-test/settled:install-js)

(settle!)

(presses mouse!)

(test-browser:close! page)

(set! page (test-browser:open (page-options [width 390] [height 500])))

(views-test/settled:evaluate page views-test/settled:install-js)

(test-browser:emulate-touch! page)

(settle!)

(presses finger!)

(define (opens-keyboard? selector)
  (views-test/settled:evaluate page "(document.activeElement?.blur(), window.__focused.splice(0), true)")
  (finger! selector)
  (and (member "mousedown" (vector->list (views-test/settled:evaluate page "window.__focused"))) #t))

(test "a tap opens the phone's keyboard only on text one types in, so none on what acts or on the conversation"
  ;; iOS opens it for a focus made while the touch's own event is handled.
  (views-test/settled:evaluate page
    "(() => { window.__focused = []; const focus = HTMLElement.prototype.focus; HTMLElement.prototype.focus = function (o) { window.__focused.push(window.event?.type ?? 'none'); focus.call(this, o) }; return true })()")
  (point-in-prompt!)
  (scroll-to! ".chat-group .chat-header")
  (check-equal? #f (opens-keyboard? ".chat-group .chat-header"))
  (finger! ".chat-group .chat-header")
  (scroll-to! ".rich-text-code-block")
  (check-equal? #f (opens-keyboard? ".rich-text-code-block .ui-action"))
  (scroll-back!)
  (check-equal? #f (opens-keyboard? ".chat-message-above"))
  (check-equal? #f (opens-keyboard? ".chat-ways .ui-button"))
  ;; A line of a reply in sight, not one drawn past the view.
  (in-view "(() => { const t = box.getBoundingClientRect(); [...view.querySelectorAll('.chat-reply .line')].find((l) => { const r = l.getBoundingClientRect(); return r.height > 0 && r.top > t.top + 60 && r.bottom < t.bottom - 60 }).id = 'seen'; return true })()")
  (check-equal? #f (opens-keyboard? "#seen"))
  (check (not (<= 0 (in-prompt))))
  (check-equal? #t (opens-keyboard? ".chat-prompt .line")))
