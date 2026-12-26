#!tuna
(import (tuna) (test) (test-browser) (cdp page) (options) (buffers) (document) (views) (layout) (modes) (ui) (agents) (design-tokens) (icons) (codicons) (modus)
        (rich-text) (chat) (chat conversation) (chat drawing) (chat pictures) (chat questions) (chat source) (pi) (pi drawing) (acp) (acp drawing)
        (markdown) (views-test settled))

;; The owner of a chat may read files with wrapping off.
(options:set! views:wrap-lines #f)

(define long (make-string 90 #\x))
(define words (string-append "Some words and " long " and `" long "`"))
(define path (string-append "plugins/" long "/" long ".sls"))
(define code (string-append "one two " long "\n    " long "\n"))

(define markdown
  (string-append "# " words "\n\n" words " **" long "** _" long "_ ~~" long "~~ [" long "](https://a.example/)\n\n```scheme\n" code "```\n\n```\n" code "```\n\n"
    "> " words "\n\n- " words "\n  - " words "\n    1. " words "\n\n- [x] " words "\n\n| one | two | three | four | five |\n|---|---|---|---|---|\n| "
    long " | words that wrap in a cell | " words " | 4 | 5 |\n\n---\n"))

(define next-key (let ([n 0]) (lambda () (set! n (+ n 1)) n)))

(define (keyed . attributes) (cons (cons 'key (next-key)) attributes))

(define (blocks) (markdown:blocks markdown))

(define (header) (chat/drawing:header '() (chat/drawing:name '() long) " " (chat/drawing:detail '() words) "\n"))

(define (call state subject . more)
  (apply chat/drawing:tool-call (keyed (cons 'state state) (cons 'open (pair? more)))
    (chat/drawing:call-header long subject '("12.3 s" "failed"))
    more))

(define (output text) (chat/drawing:output (keyed) text))

(define (item . content) (apply chat/drawing:item (keyed) content))

(define (transcript)
  (list
    (item (apply chat/drawing:user-message (keyed) (append (blocks) (list (chat/drawing:versions-foot '(1 . 2) long)))))
    (item (chat/drawing:user-message (keyed) (rich-text:code-block '((language . "scheme")) code)))
    (item (apply chat/drawing:reply (keyed)
            (append (blocks)
              (list (rich-text:paragraph (keyed) (rich-text:underline '() long) (rich-text:image (list (cons 'alt long))) "\n")
                    (apply chat/drawing:thinking (keyed '(open . #t)) (chat/drawing:header '() "Thinking\n") (blocks))
                    (call 'running words (output code))
                    (call 'failed (chat/drawing:path-subject path) (output code) (apply chat/drawing:diff (keyed) (chat/drawing:changed-lines code code)))
                    (call 'done (chat/drawing:path-subject path))
                    (chat/drawing:group (keyed '(open . #t) '(members)) (chat/drawing:fold-header '() (chat/drawing:subject '() words) "\n") (item (call 'done words)))
                    (chat/drawing:pictures (keyed) (chat/drawing:label '() long) " " words "\n")))))
    (item (pi/drawing:summary (keyed '(open . #t)) (header) (output code)))
    (item (apply pi/drawing:extension-message (keyed) (header) (blocks)))
    (item (acp/drawing:plan (keyed '(open . #t)) (header) (output words)))
    (item (chat/drawing:notice (keyed '(level . error)) words "\n"))))

(define (question)
  (chat/drawing:question (keyed)
    (chat/drawing:asker '() words "\n") (header) (chat/drawing:message '() words "\n") (chat/drawing:message (keyed '(code . #t)) code)
    (chat/drawing:field (keyed) words "\n") (chat/drawing:field (keyed '(lines . #t)) code)
    (chat/drawing:entry (chat/drawing:asked "a" words (list (chat/drawing:offer words 1 words words #t) (chat/drawing:offer long 2 #f #f #f)) #t words #f))
    (chat/drawing:answers (keyed '(answers)) (output words))
    (chat/drawing:actions '() (chat/questions:answer-button '((value . #t)) long) " " (chat/questions:cancel-button '() "Cancel") "\n")))

(define (subagent title state detail depth)
  (chat/drawing:subagent (keyed (cons 'status (agents:status-name working)) (cons 'depth depth))
    (chat/drawing:subagent-title '() title) " " (chat/drawing:subagent-state '() state) " " (chat/drawing:subagent-detail '() detail) " " (chat/drawing:subagent-age '() "12 min") "\n"))

(define (page-of-everything)
  (chat/drawing:conversation '()
    (apply chat/drawing:transcript '() (transcript))
    (chat/drawing:questions '() (question))
    (chat/drawing:queue '() (chat/drawing:queued-text (keyed) (chat/drawing:tag '() "Steer") " " words "\n"))
    (chat/drawing:subagent-list '()
      (chat/drawing:subagents (keyed '(open . #t)) (chat/drawing:fold-header '() (chat/drawing:subject '() words) "\n")
        (subagent long "Working, with 1 subagent" words 0) (subagent "delegate" "Working, with 1 subagent" long 2)
        (chat/drawing:more-subagents (keyed) words "\n")))
    (chat/drawing:places '()
      (chat/drawing:attachments (keyed) (chat/drawing:attachment (keyed) (chat/drawing:detail '() words) "\n"))
      (chat/drawing:place (keyed) words "\n") (chat/drawing:parent-line (keyed) words "\n"))
    (chat/drawing:source-parts '((placement . above)) (pi/drawing:widget (keyed) code) (chat/drawing:foot (keyed) words "\n"))
    (chat/drawing:prompt '() code)))

(define b (buffers:make "everything" (page-of-everything)))

(modes:set-major-mode chat:mode b)
(layout:switch-to-buffer b)

;; An atom's datum is a vector.
(define (kinds-in datum)
  (cond
    [(vector? datum) (list (vector-ref datum 0))]
    [(pair? datum) (cons (car datum) (apply append (map kinds-in (cddr datum))))]
    [else '()]))

;; A plugin's kinds are among the names it offers.
(define (kinds-of plugin) (filter buffers:kind (library-exports plugin)))

(test "the page holds every kind that chats and formatted text are drawn with"
  (let ([drawn (apply append (map kinds-in (document:datums (buffers:document b))))])
    (check-equal? '() (remp (lambda (kind) (memq kind drawn)) (apply append (map kinds-of '((rich-text) (chat drawing) (pi drawing) (acp drawing))))))))

;; What reaches past the column, but for what a box that scrolls or cuts
;; holds, as a block of code does its lines, which is that box's to show.
(define past-the-edge
  "(() => { const chat = [...document.querySelectorAll('.chat')]; const past = [];
     const name = (el) => { const names = []; for (let e = el; e !== null && !e.matches('.chat'); e = e.parentElement) if (e.className && e.className !== 'node') names.unshift(e.className); return names.join(' > '); };
     for (const column of chat) {
       const style = getComputedStyle(column); const right = column.getBoundingClientRect().right - parseFloat(style.paddingRight) + 1;
       const space = 10; // What a space that hangs past a row's end takes.
       const held = (el) => { for (let e = el; e !== column; e = e.parentElement) if (getComputedStyle(e).overflowX !== 'visible' && e !== el) return true; return false; };
       for (const el of column.querySelectorAll('*')) {
         if (held(el)) continue;
         if (getComputedStyle(el).display !== 'inline' && el.getBoundingClientRect().right > right) past.push(name(el));
         if (getComputedStyle(el).overflowX !== 'visible') continue;
         for (const text of el.childNodes) if (text.nodeType === 3 && text.data.trim() !== '') {
           const range = document.createRange(); range.selectNodeContents(text);
           if ([...range.getClientRects()].some((r) => r.right > right + space)) past.push('text of ' + name(el));
         } } }
     return [...new Set(past)]; })()")

;; Every block here holds a line longer than the column.
(define blocks-that-wrap
  "[...document.querySelectorAll('.rich-text-code-block')].filter((block) => {
     const lines = [...block.querySelectorAll('.line')].map((l) => l.getBoundingClientRect().height);
     return block.scrollWidth <= block.clientWidth || lines.some((h) => Math.abs(h - Math.min(...lines)) > 1); }).length")

(define (across page) (views-test/settled:evaluate page (format "(() => { const s = document.getElementById('view-~a').shadowRoot; return ['scroller', 'foot'].every((id) => { const e = s.getElementById(id); return e.scrollWidth <= e.clientWidth; }); })()" (views:id (layout:selected-view)))))

(define (widths page selector) (views-test/settled:evaluate page (format "[...document.querySelectorAll('~a')].map((e) => e.getBoundingClientRect().width)" selector)))

(for-each
  (lambda (width)
    (test (format "at ~a px nothing in a chat reaches past its column, no code wraps, and the chat does not scroll sideways, though views do not wrap" width)
      (let ([page (test-browser:open (page-options [width width] [height 6000]))])
        (test-browser:wait-for-applied page)
        (views-test/settled:evaluate page views-test/settled:install-js)
        (views-test/settled:settle! page (views:id (layout:selected-view)))
        ;; The transcript's last item is drawn, so all of it is.
        (check-equal? 1 (vector-length (widths page ".chat-notice")))
        (check-equal? '#() (views-test/settled:evaluate page past-the-edge))
        (check-equal? 0 (views-test/settled:evaluate page blocks-that-wrap))
        (check (across page))
        (check (for-all (lambda (w) (> w 20)) (vector->list (widths page ".chat-subagent-title, .chat-subagent-state, .chat-subagent-age, .chat-name, .chat-fold-header .chat-detail"))))
        (test-browser:close! page))))
  '(320 390))
