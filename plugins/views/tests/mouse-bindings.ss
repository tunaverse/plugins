(import (tuna) (test) (test-runner) (test-browser) (cdp page) (json) (hooks) (keys) (commands) (views) (layout) (buffers) (document) (editing)
        (markdown) (markdown-test page) (dired) (dired-test) (git) (git-status) (git-status-test) (views-test settled))

;; The page shows a press at once only on text with no keymap mark and
;; no click mark around it, and takes what the press runs there from a
;; place in the view that no keymap claims. That holds where every entry
;; of keys:find-keymaps gives the same binding for a press on such text
;; as for that place: so each press on each drawn text of these buffers
;; is looked up as Tuna looks it up, and where the page sees no mark the
;; binding must be the unclaimed place's.

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define press "<down-mouse-1>")

(define seen '())
(define looking? #f)

;; What a press there runs by the entries alone: a press takes no keymap a
;; drag pushed, which the release after it finds.
(define (record client posn)
  (when (and posn (not looking?) (views:posn-point posn) (eq? (views:posn-view posn) (layout:selected-view)))
    (set! looking? #t)
    (let ([keymaps (append (apply append (map (lambda (entry) (if (eq? entry record) '() (entry client posn)))
                                              (hooks:entries keys:find-keymaps)))
                           (list keys:global))])
      (set! seen (cons (cons (views:posn-point posn) (keys:lookup-in keymaps press)) seen)))
    (set! looking? #f))
  '())

(hooks:add! keys:find-keymaps record 1000)

;; Each text the view draws with no keymap mark or click mark around it,
;; pressed and released at its first character: where it is.
(define presses-js
  (string-append
    "(() => { const view = document.getElementById('view-~a'); const lines = view.children[1]; const found = [];"
    " const walk = document.createTreeWalker(lines, NodeFilter.SHOW_TEXT);"
    " for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {"
    "   if (t.data.trim() === '' || t.parentElement.closest('tuna-scroller') !== view) continue;"
    "   const mark = t.parentElement.closest('[data-tuna-at]');"
    "   const at = /(?:^| )t(\\d+)/.exec(mark?.getAttribute('data-tuna-at') ?? '');"
    "   if (at === null || mark.firstChild !== t) continue;"
    "   let claimed = false;"
    "   for (let e = t.parentElement; e !== lines; e = e.parentElement)"
    "     claimed ||= e.hasAttribute('data-click') || /(^| )k\\d/.test(e.getAttribute('data-tuna-at') ?? '');"
    "   if (claimed) continue;"
    "   const r = document.createRange(); r.setStart(t, 0); r.setEnd(t, 1); const b = r.getBoundingClientRect();"
    "   if (b.width === 0 || b.bottom < 0 || b.top > innerHeight) continue;"
    "   const x = b.left + b.width / 2; const y = (b.top + b.bottom) / 2; const target = document.elementFromPoint(x, y);"
    "   if (target === null || !t.parentElement.contains(target) && target !== t.parentElement) continue;"
    "   for (const type of ['mousedown', 'mouseup'])"
    "     target.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true, clientX: x, clientY: y, button: 0, buttons: type === 'mousedown' ? 1 : 0, detail: 1 }));"
    "   found.push([+at[1], claimed]); }"
    " return found; })()"))

;; The kind the page is told a press has, as the selected view's last
;; screen drew it.
(define (drawn-kind v)
  (let* ([prop (evaluate (format "document.getElementById('view-~a').getAttribute('preview')" (views:id v)))]
         [keys (and (string? prop) (cdr (assoc "keys" (string->json prop))))]
         [kind (and keys (assoc press keys))])
    (and kind (string? (cdr kind)) (cdr kind))))

(define (kind-of v command)
  (and (commands:command? command) (views:call-with-view v (lambda () (views:preview-kind v press command)))))

;; The presses on unclaimed text whose binding's kind is not the one the
;; page is told, and how many presses were looked up there.
(define (check-presses! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id v))
    (let ([told (drawn-kind v)])
      (set! seen '())
      (let ([presses (vector->list (evaluate (format presses-js (views:id v))))])
        (test-browser:wait-for-applied page)
        (let ([wrong (filter (lambda (p)
                               (and (not (vector-ref p 1))
                                    (exists (lambda (s) (and (eqv? (car s) (vector-ref p 0)) (not (equal? (kind-of v (cdr s)) told)))) seen)))
                             presses)]
              [looked (filter (lambda (p) (and (not (vector-ref p 1)) (assv (vector-ref p 0) seen))) presses)])
          (list told wrong (length looked)))))))

(test "a press on prose runs what a press at the view's unclaimed place runs"
  (check-equal? '("press" () 3) (check-presses! (buffers:make (buffers:free-name "prose") "one two three\nfour five six\nseven\n"))))

(test "in Markdown, a press on text no link or table mark claims runs the unclaimed place's binding"
  (check-equal? '("press" ())
    (list-head (check-presses! (markdown-test/page:make "*md*" "# Title\n\nSome [link](https://example.org) here.\n\n| a | b |\n|---|---|\n| one | two |\n\nAfter.\n")) 2)))

(test "in Dired, a press on text no name's keymap claims runs the unclaimed place's binding"
  (for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("alpha.txt" "beta.txt"))
  (check-equal? '("press" ()) (list-head (check-presses! (dired:visit (dired-test:home-path "d"))) 2)))

(test "in a Git status buffer, a press on text no section's keymap claims runs the unclaimed place's binding"
  (git-status:show (git-status-test:sample! "repo"))
  (git-status-test:settle!)
  (let ([found (check-presses! (views:buffer (layout:selected-view)))])
    (check-equal? '("press" ()) (list-head found 2))
    (check (> (caddr found) 3))))
