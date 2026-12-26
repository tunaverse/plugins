#!tuna
(import (tuna) (design-tokens) (test) (test-runner) (test-browser) (cdp page) (agents) (views) (buffers) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled))

(define home (getenv "HOME"))

(define t #f)

;; A chat of its own has no folds of yours.
(define (chat!)
  (set! t (chat-test/fake-talks:start 'echo home))
  (for-each (lambda (i) (chat-test/fake-talks:add! t 'user "Question") (chat-test/fake-talks:reply! t "Some words.\n\nMore words.\n\n"))
    (iota 8))
  (chat/conversation:show! t)
  (chat-test/fake-talks:subagents! t
    (map (lambda (i)
           (cons (number->string i)
                 (agents:facts [title (format "Part ~a" i)] [program "Sub"] [folder home] [activity (agents:activity working)] [doing #f] [subagents '()])))
      (iota 3))))

(chat!)

(define page #f)

(define (open! width height)
  (set! page (test-browser:open (page-options [width width] [height height])))
  (test-browser:wait-for-applied page)
  (views-test/settled:evaluate page views-test/settled:install-js)
  (settle!))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (chat-test:view))))

(define (shown)
  (vector->list
    (views-test/settled:evaluate page
      (format (string-append "(() => { const view = document.getElementById('view-~a'); const foot = view.shadowRoot.getElementById('foot').getBoundingClientRect();"
                             " const whole = (e) => { const r = e.getBoundingClientRect(); return r.height > 0 && r.top >= foot.top - 0.5 && r.bottom <= foot.bottom + 0.5; };"
                             " return [[...view.querySelectorAll('.chat-subagent')].filter((e) => e.getBoundingClientRect().height > 0).length, whole(view.querySelector('.chat-subagents .chat-header'))]; })()")
        (views:id (chat-test:view))))))

(define (press-header!)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".chat-subagents .chat-fold-header")))))
  (settle!))

(test "where the foot has no room, the subagents fold to their header; at any height one press turns over what the page shows, and TAB does"
  (let ([first
         (map (lambda (height)
                (chat!)
                (open! 390 height)
                (let ([rows (car (shown))])
                  (check-equal? (list height #t) (list height (cadr (shown))))
                  (press-header!)
                  (check-equal? (list height (- 3 rows)) (list height (car (shown))))
                  (press-header!)
                  (check-equal? (list height rows) (list height (car (shown))))
                  (test-browser:close! page)
                  rows))
           '(330 400 440 480 520 600))])
    (check-equal? '(0 3) (list (car first) (car (reverse first)))))
  (chat!)
  (open! 390 440)
  (let ([rows (car (shown))] [b (chat/conversation:buffer t)])
    (chat-test:at! b "Subagents ·")
    (settle!)
    (test-browser:press! page "TAB")
    (settle!)
    (check-equal? (- 3 rows) (car (shown))))
  (test-browser:close! page))

;; How far the first line shown whole starts below where a short prompt's
;; first does, and the last ends above where its last does.
(define (out-of-line)
  (vector->list
    (views-test/settled:evaluate page
      (format (string-append "(() => { const view = document.getElementById('view-~a'); const foot = view.shadowRoot.getElementById('foot');"
                             " const lines = [...view.querySelectorAll('.chat-prompt .line')].map((e) => e.getBoundingClientRect()); const f = foot.getBoundingClientRect();"
                             " const px = (name) => { const el = document.createElement('div'); el.style.blockSize = `var(${name})`; view.append(el); const h = el.getBoundingClientRect().height; el.remove(); return h; };"
                             " const [gap, below, border] = [px('--tuna-space-3'), px('--tuna-space-4'), px('--tuna-border-width')];"
                             " const [top, bottom] = [f.top + border + 2 * gap + border, f.bottom - below - gap - border];"
                             " const seen = lines.filter((r) => r.top >= top - 1 && r.bottom <= bottom + 1);"
                             " return [Math.round(seen[0].top - top), Math.round(bottom - seen.at(-1).bottom)]; })()")
        (views:id (chat-test:view))))))

(test "a prompt longer than the foot shows whole lines between its edges, at its end, its middle and its start"
  (chat-test/fake-talks:subagents! t '())
  (for-each
    (lambda (height)
      (open! 390 height)
      (chat/conversation:set-prompt! t "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten")
      (views:set-point! (chat-test:view) (chat/conversation:prompt-end t))
      (settle!)
      (check (for-all (lambda (off) (<= 0 off 1)) (out-of-line)))
      (for-each
        (lambda (rows)
          (test-browser:press! page (apply string-append (map (lambda (i) (if (= i 0) "C-p" " C-p")) (iota rows))))
          (settle!)
          (check (for-all (lambda (off) (<= 0 off 1)) (out-of-line))))
        '(6 1 2))
      (test-browser:close! page))
    '(480 330)))
