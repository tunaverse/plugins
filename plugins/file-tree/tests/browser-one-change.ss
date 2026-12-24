#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (options) (hooks) (buffers) (views) (layout) (sidebar) (files) (files-test) (ui) (file-tree) (file-tree-test))

(define (numbered folder name n) (map (lambda (i) (format "~a/~a~a.txt" folder name (+ 100 i))) (iota n)))

(apply file-tree-test:make!
  (append '("~/app/.git/" "~/app/one/two/three/deep.txt" "~/other/.git/" "~/other/in/side/there.txt")
          (numbered "~/app" "a" 60) (numbered "~/app/one" "b" 60) (numbered "~/app/one/two" "c" 60) (numbered "~/app/one/two/three" "d" 60)
          (numbered "~/other" "o" 60) '("~/third/.git/" "~/third/in/") (numbered "~/third" "t" 60)))

(define user (layout:selected-view))
(define below (buffers:make "*below*" "below\n"))
(sidebar:add! "Explorer" 'files file-tree:buffer (lambda () below))
(file-tree-test:visit! "~/app/a130.txt")

(define page (test-browser:open (page-options [width 1200] [height 800])))
(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(file-tree:show)
(layout:select! user)
(define tree (file-tree:buffer))
(define panel (car (views:showing tree)))
(define (at) (file-tree-test:at panel))

(define (rest!) (file-tree-test:quiet!) (test-browser:wait-for-applied page))

;; Every frame is looked at, and each that shows another title, other rows
;; or rows at other heights than the one before it is kept.
(define (watch!)
  (evaluate
    (format (string-append
              "(() => { const view = () => document.getElementById('view-~a'); window.__frames = []; window.__watching = true;"
              " const look = () => { if (!window.__watching) return;"
              "   const box = view().getBoundingClientRect();"
              "   const seen = [...view().querySelectorAll('.ui-tree-row')].map((r) => [r, r.getBoundingClientRect()])"
              "     .filter(([r, b]) => b.bottom > box.top && b.top < box.bottom)"
              "     .map(([r, b]) => r.querySelector('.ui-tree-label').textContent.trim() + '@' + Math.round(b.top))"
              "     .concat(document.querySelector('.split-header-title').textContent).join(' ');"
              "   if (window.__frames.at(-1) !== seen) window.__frames.push(seen);"
              "   requestAnimationFrame(look); };"
              " look(); return true; })()")
            (views:id panel))))

(define (changes)
  (rest!)
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => { window.__watching = false; done(window.__frames.length - 1) })))"))

(define (title) (evaluate "document.querySelector('.split-header-title').textContent"))

(define (changes-visiting path)
  (rest!)
  (watch!)
  (file-tree-test:visit! path)
  (test-runner:wait-for-value path at)
  (changes))

(define folder-of (make-eq-hashtable))
(hooks:add! files:directory-finders (lambda (b) (eq-hashtable-ref folder-of b #f)))

(define (changes-turning-to-folder path)
  (let ([b (buffers:make (string-append "*in " path "*") "no file\n")])
    (eq-hashtable-set! folder-of b (string-append (files-test:expand path) "/"))
    (rest!)
    (watch!)
    (layout:switch-to-buffer b)
    (test-runner:wait-for-value (list path) (lambda () (map file-tree-test:short (file-tree:shown-roots tree))))
    (changes)))

(test-runner:wait-for-value "~/app/a130.txt" at)

(test "turning to a file in closed folders changes the tree once: the folders open and the file is in sight"
  (check-equal? 1 (changes-visiting "~/app/one/two/three/deep.txt")))

(test "turning to a file of another project changes the tree once"
  (check-equal? 1 (changes-visiting "~/other/in/side/there.txt"))
  (check-equal? "other" (title)))

(test "turning to a buffer without a file in another project changes the tree and its title together, once"
  (check-equal? 1 (changes-turning-to-folder "~/third"))
  (check-equal? "third" (title)))

