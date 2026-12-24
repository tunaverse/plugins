#!tuna
(import (tuna) (test) (test-runner) (test-browser) (test-user) (cdp) (cdp page) (options) (buffers) (views) (layout) (sidebar) (outline-list) (design-tokens) (transient-test)
        (git-changes) (views-test box) (git-changes-test))

(define page (test-browser:open (page-options [width 390] [height 844])))

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer) (sidebar:collapsed outline-list:buffer))

(git-changes-test:init! "repo" "a.txt" "b.txt")
(git-changes-test:edit! "repo/a.txt")
(git-changes-test:git! "repo" "add" "a.txt")
(git-changes-test:visit! "repo/a.txt")
(git-changes-test:show!)

(define (settle!)
  (git-changes-test:settle!)
  (test-browser:wait-for-applied page))

(define (query selector) (test-browser:call (lambda () (car (page-query page selector)))))
(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))
(define (bottom b) (+ (rectangle-y b) (rectangle-height b)))
(define (right b) (+ (rectangle-x b) (rectangle-width b)))
(define (caret-inside?)
  (let* ([id (views:id (git-changes-test:box-view))] [caret (test-browser:call (lambda () (views-test/box:caret page id)))] [field (box ".ui-field")])
    (and caret (>= (rectangle-y caret) (rectangle-y field)) (<= (bottom caret) (bottom field)) (<= (right caret) (right field)))))

(define (type-lines! n)
  (for-each (lambda (i) (test-browser:press! page "l RET")) (iota n))
  (settle!))

(define (field-lines) (exact (round (/ (rectangle-height (box ".ui-field > .view")) 20))))

(define (middle b) (+ (rectangle-y b) (/ (rectangle-height b) 2)))

(test "the placeholder is in the middle of the box, also with the box's text made larger or smaller"
  (for-each
    (lambda (scale)
      (buffers:with-buffer (git-changes:message) (options:set-local! views:text-scale scale))
      (settle!)
      (check (< (abs (- (middle (box ".ui-field-placeholder")) (middle (box ".ui-field")))) 0.51)))
    '(4 -2 0)))

(test "at 390 px a click in the box types there; the box grows by the line to ten, then scrolls with the cursor in sight, and gives the room back"
  (settle!)
  (let ([list-top (rectangle-y (box ".ui-tree-row"))])
    (test-browser:click! page (query ".ui-field"))
    (settle!)
    (check-equal? 1 (field-lines))
    (type-lines! 3)
    (check-equal? 4 (field-lines))
    (check (caret-inside?))
    (type-lines! 14)
    (check-equal? 10 (field-lines))
    (check (caret-inside?))
    (check (< (bottom (box ".git-changes-buttons")) (rectangle-y (box ".ui-tree-row"))))
    (test-browser:press! page "M-<")
    (settle!)
    (check (caret-inside?))
    (test-browser:press! page "C-c C-k")
    (settle!)
    (check-equal? (list 1 list-top) (list (field-lines) (rectangle-y (box ".ui-tree-row"))))))

(test "the button and the menu beside it work by mouse, and the menu opens right under them"
  (test-browser:click! page (query ".ui-field"))
  (test-browser:type! page "By mouse")
  (settle!)
  (test-browser:click! page (query ".git-changes-commit-menu"))
  (test-runner:wait-until transient-test:menu)
  (test-browser:wait-for-applied page)
  (check (>= (rectangle-y (box ".transient-menu")) (bottom (box ".git-changes-buttons"))))
  (test-browser:press! page "C-g")
  (settle!)
  (test-browser:click! page (query ".git-changes-commit"))
  (test-runner:wait-for-value "By mouse\n\n" (lambda () (git-changes-test:last-message "repo")))
  (settle!)
  (check-equal? "" (git-changes-test:box-text)))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(test "the end of a commit changes the box, the button and the rows in one frame"
  (git-changes-test:edit! "repo/b.txt")
  (git-changes-test:git! "repo" "add" "b.txt")
  (git-changes:refresh)
  (settle!)
  (test-browser:click! page (query ".ui-field"))
  (test-browser:type! page "One frame")
  (settle!)
  (evaluate
    (string-append
      "window.__seen = []; window.__watching = true;"
      "(function look() { if (!window.__watching) return;"
      " const text = (s) => [...document.querySelectorAll(s)].map((e) => e.textContent.trim()).join(' ');"
      " const now = [text('.ui-field .line'), text('.git-changes-step'), text('.ui-tree-row .ui-tree-label')].join('|');"
      " if (window.__seen.at(-1) !== now) window.__seen.push(now); requestAnimationFrame(look); })(); true"))
  (test-browser:press! page "C-c C-c")
  (test-runner:wait-for-value "One frame\n\n" (lambda () (git-changes-test:last-message "repo")))
  (settle!)
  (let ([seen (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => { window.__watching = false; done(JSON.stringify(window.__seen.filter((s) => !s.includes('Committing')))) })))")])
    (check-equal? "[\"One frame|Commit|Staged b.txt\",\"|Commit|No changes\"]" seen)))
