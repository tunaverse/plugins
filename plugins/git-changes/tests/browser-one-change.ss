#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (views) (layout) (sidebar) (outline-list) (files) (file-watch) (ui) (git-mode) (git-changes)
        (git-changes-test))

(define page (test-browser:open (page-options [width 1200] [height 800])))
(sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed outline-list:buffer))

(for-each
  (lambda (name)
    (apply git-changes-test:init! name (map (lambda (i) (format "src/~a/~a~a.txt" (fxmod i 5) name i)) (iota 60)))
    (for-each (lambda (i) (git-changes-test:edit! (format "~a/src/~a/~a~a.txt" name (fxmod i 5) name i))) (iota 60)))
  '("one" "two"))

(git-changes-test:visit! "one/src/0/one0.txt")
(git-changes-test:show!)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

;; Every frame is looked at, and each that shows other rows, rows at
;; other heights, another header or another count than the one before it
;; is kept.
(define (watch!)
  (test-browser:wait-for-applied page)
  (evaluate
    (string-append
      "document.fonts.ready.then(() => { window.__frames = []; window.__watching = true;"
      " const texts = (selector) => [...document.querySelectorAll(selector)].map((e) => e.textContent.trim() + '@' + Math.round(e.getBoundingClientRect().top)).join(' ');"
      " const look = () => { if (!window.__watching) return;"
      "   const seen = [texts('.ui-tree-row .ui-tree-label'), texts('.git-changes-count'), texts('.git-changes-title'), texts('.layout-tabs-badge')].join('|');"
      "   if (window.__frames.at(-1) !== seen) window.__frames.push(seen);"
      "   requestAnimationFrame(look); };"
      " look(); return true; })")))

(define (changes-during act!)
  (git-changes-test:settle!)
  (watch!)
  (act!)
  (git-changes-test:settle!)
  (test-browser:wait-for-applied page)
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => { window.__watching = false; done(window.__frames.length - 1) })))"))

(define (press! keys) (lambda () (test-browser:press! page keys) (git-changes-test:settle!)))

(define (branch) (cadr (git-changes-test:title)))

(test "a change on disk, and a refresh before the disk tells of one, change the panel once: its rows, header and count together"
  (check-equal? 1
    (changes-during
      (lambda ()
        (git-changes-test:write! "one/src/0/new.txt" "x\n")
        (git-changes-test:git! "one" "checkout" "-q" "-b" "topic")
        (test-runner:wait-for-value "topic" branch))))
  (options:set! file-watch:delay 60 file-watch:longest-burst 60)
  (git-changes-test:write! "one/src/0/newer.txt" "x\n")
  (git-changes-test:git! "one" "checkout" "-q" "-b" "other")
  (check-equal? 1 (changes-during (press! "g"))))

(test "a stage, of a file and of a group, changes it once"
  (git-changes-test:go! 'changes "src/0/one5.txt")
  (check-equal? 1 (changes-during (press! "s")))
  (git-changes-test:go! 'changes)
  (check-equal? 1 (changes-during (press! "s"))))

(test "the tree and the list take each other's place at once"
  (check-equal? 1 (changes-during (press! "v")))
  (check-equal? 1 (changes-during (press! "v"))))

(test "turning to a file of another repository changes it once"
  (check-equal? 1 (changes-during (lambda () (git-changes-test:visit! "two/src/1/two1.txt")))))

(test "a panel opened again shows its rows as they are, with no old ones first"
  (layout:select! (git-changes-test:users-view))
  (sidebar:toggle)
  (git-changes-test:write! "two/later.txt" "x\n")
  (git-mode:refresh-repository (git-changes-test:repository))
  (check-equal? 1 (changes-during sidebar:toggle)))
