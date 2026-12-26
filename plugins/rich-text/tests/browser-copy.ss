#!tuna
(import (tuna) (ask) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (icons) (codicons) (buffers) (document) (views) (layout) (kill-ring) (echo-area)
        (clipboard) (rich-text) (rich-text-test page) (views-test settled))

(define code "(define (double x)\n  (* 2 x)) ; a line longer than a phone is wide, which scrolls on the page and is copied whole")

(define b
  (rich-text-test/page:make "code"
    (rich-text:paragraph '() "Before it.\n")
    (rich-text:code-block '((language . "scheme")) code "\n")
    (rich-text:paragraph '() "Between them.\n")
    (rich-text:code-block '() (make-string 90 #\x) "\n")))

(define (view) (layout:selected-view))

(define (point-at! text)
  (let ([doc (buffers:document b)] [n (string-length text)])
    (let loop ([p 0])
      (if (equal? text (buffers:text-between doc p (+ p n)))
          (views:set-point! (view) p)
          (loop (+ p 1))))))

(define (evaluate page js) (views-test/settled:evaluate page js))

(define (cdp page method . parameters) (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (open! width touch?)
  (let ([page (test-browser:open (page-options [width width] [height 700] [color-scheme (color-scheme light)]))])
    (when touch? (test-browser:emulate-touch! page))
    ;; A page is in a context of its own, which a permission names.
    (cdp page "Browser.grantPermissions" '("permissions" . #("clipboardReadWrite" "clipboardSanitizedWrite"))
      (cons "browserContextId" (cdr (assoc "browserContextId" (cdr (assoc "targetInfo" (cdp page "Target.getTargetInfo")))))))
    (cdp page "Emulation.setFocusEmulationEnabled" '("enabled" . #t))
    (layout:switch-to-buffer b)
    (views:set-point! (view) 1)
    (settle! page)
    page))

(define (settle! page)
  (test-browser:wait-for-applied page)
  (evaluate page views-test/settled:install-js)
  (views-test/settled:settle! page (views:id (view))))

(define (button page n)
  (list-ref (test-browser:call (lambda () (page-query page ".rich-text-copy .ui-action"))) n))

(define (seen page)
  (evaluate page "[...document.querySelectorAll('.rich-text-copy .ui-action')].map((e) => getComputedStyle(e).visibility === 'visible')"))

(define (ticks page) (evaluate page "document.querySelectorAll('.rich-text-copy[data-copied]').length"))

(define (clipboard-text page) (evaluate page "navigator.clipboard.readText()"))

(define (code-boxes page)
  (evaluate page "[...document.querySelectorAll('.rich-text-code-block')].map((e) => { const r = e.getBoundingClientRect(); return [r.top, r.height]; })"))

(define (hover! page selector)
  (test-browser:call (lambda () (element-hover! (car (page-query page selector))))))

(define (newest) (kill-ring:text (kill-ring:current)))

(define wide (open! 1000 #f))

(test "with a pointer the button shows over the block or with point in it, and moves nothing as it comes"
  (check-equal? '#(#f #f) (seen wide))
  (let ([before (code-boxes wide)])
    (hover! wide ".rich-text-code-block")
    (check-equal? '#(#t #f) (seen wide))
    (check-equal? before (code-boxes wide)))
  (hover! wide ".rich-text-paragraph")
  (check-equal? '#(#f #f) (seen wide))
  (point-at! "xxx")
  (settle! wide)
  (check-equal? '#(#f #t) (seen wide)))

(define (check-copies page push!)
  (push! page (button page 0))
  (test-runner:wait-until (lambda () (equal? code (newest))))
  (settle! page)
  (check-equal? 1 (ticks page))
  (check-equal? code (clipboard-text page))
  (check-equal? #f (views:mark (view)))
  (test-runner:wait-until (lambda () (test-browser:wait-for-applied page) (= 0 (ticks page)))))

(test "a click copies the block's text, no more, to the browser's clipboard and the kill ring, moves no point, and shows a tick for a moment"
  (let ([point (views:point (view))])
    (hover! wide ".rich-text-code-block")
    (check-copies wide test-browser:click!)
    (check-equal? point (views:point (view)))))

(test "a write the browser refuses in the tap is told once Tuna's text has come, which is on the kill ring"
  (evaluate wide "for (const name of ['write', 'writeText']) navigator.clipboard[name] = () => Promise.reject(new DOMException('no', 'NotAllowedError'))")
  (kill-ring:push! '("something else"))   (hover! wide ".rich-text-code-block")
  (test-browser:click! wide (button wide 0))
  (test-runner:wait-until (lambda () (equal? "Copy failed: the browser refused the clipboard (NotAllowedError)" (echo-area:current-message))) echo-area:current-message)
  (check-equal? code (newest)))

(define phone (open! 390 #t))

(test "a touch screen always shows the button, which code scrolled to its end stands clear of, and a tap copies"
  (check-equal? '#(#t #t) (seen phone))
  (check-equal? '#()
    (evaluate phone
      "[...document.querySelectorAll('.rich-text-code-block')].flatMap((block) => {
         block.scrollLeft = 1e6;
         const b = block.querySelector('.ui-action').getBoundingClientRect(); const range = document.createRange();
         return [...block.querySelectorAll('.line')].flatMap((line) => { range.selectNodeContents(line);
           return [...range.getClientRects()].filter((r) => r.right > b.left + 0.5 && r.top < b.bottom - 0.5).map((r) => [r.right, b.left, r.top, b.bottom]); }); })"))
  (check-copies phone test-browser:tap!))

;; Safari's rules: a write is made in a tap alone, and one under way is
;; refused as the next begins.
(define (taps-in-safari which)
  (let ([page (open! 1000 #f)])
    (evaluate page
      "window.__written = []; let under = null;
       const no = () => new DOMException('no', 'NotAllowedError');
       navigator.clipboard.write = (items) => new Promise((done, refuse) => {
         under?.(no()); under = refuse;
         items[0].getType('text/plain').then((b) => b.text()).then((t) => { if (under !== refuse) return; under = null; window.__written.push(t); done(); }, refuse) });
       navigator.clipboard.writeText = (t) => { window.__written.push('outside a tap: ' + t); return Promise.reject(no()) };")
    (kill-ring:push! '("before"))
    (ask:message "Nothing yet")
    (evaluate page
      (format "const all = document.querySelectorAll('.rich-text-copy .ui-action');
       for (const b of ~a.map((i) => all[i])) {
         const r = b.getBoundingClientRect(); const at = { bubbles: true, composed: true, button: 0, detail: 1, clientX: r.x + r.width / 2, clientY: r.y + r.height / 2 };
         for (const type of ['mousedown', 'mouseup', 'click']) b.dispatchEvent(new MouseEvent(type, at))
       }" which))
    (test-runner:wait-until (lambda () (test-browser:wait-for-applied page) (< 0 (evaluate page "window.__written.length"))))
    (settle! page)
    (list (evaluate page "window.__written") (newest) (echo-area:current-message))))

(test "of two taps before the first text has come, the later block's is copied, and nothing is said to have failed"
  (let ([second (make-string 90 #\x)])
    (check-equal? (list (vector second) second "Nothing yet") (taps-in-safari "[0, 1]"))
    (check-equal? (list (vector code) code "Nothing yet") (taps-in-safari "[0, 0]"))))
