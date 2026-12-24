#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (options) (buffers) (views) (layout) (layout-split) (ui) (git) (git-mode) (git-log)
        (git-log-test) (git-status-test) (git-test repositories))

;; Seven branches merged at once, so eight lanes, and four labels on the
;; last commit.
(git-test/repositories:run! "" "sh" "-c"
  (string-append
    "set -e; mkdir lanes; cd lanes; git init -q -b main; git config user.name Tuna; git config user.email tuna@example.org\n"
    "c() { git commit -q --allow-empty -m \"$1\"; }\n"
    "c 'The first commit'\n"
    "for i in 1 2 3 4 5 6 7; do git checkout -q -b b$i main; c \"Work on branch number $i, whose summary is long\"; done\n"
    "git checkout -q main; c Meanwhile\n"
    "git merge -q --no-ff -m 'Merge seven branches at once, as an octopus does' b1 b2 b3 b4 b5 b6 b7\n"
    "c 'A summary with more words than any panel is wide enough to show, so that it is cut'\n"
    "git tag v2.0; git tag stable; git branch release/with-a-rather-long-name; git update-ref refs/remotes/origin/main HEAD~1\n"))
(define repo (git:find-repository (git-test/repositories:path "lanes")))

(define user (layout:selected-view))
(views:set-buffer! user (buffers:make "text" "text\n"))
(define panel (git-log:panel-buffer " *Panel*"))
(define side (layout-split:split-view! user (layout-split:direction row) panel))
(define page (test-browser:open (page-options [width 1200] [height 500] [color-scheme (color-scheme light)])))
(git-log:show-in! panel repo '("HEAD"))
(test-runner:wait-until (lambda () (= 11 (length (ui:top-sections panel)))))

(define (columns! n)
  (layout:set-part-attribute! (layout:view-node side) 'size (list 'columns n))
  (git-status-test:settle!)
  (test-browser:wait-for-applied page))

(define (boxes selector) (test-browser:call (lambda () (map element-box (page-query page (format "#view-~a ~a" (views:id side) selector))))))
(define (left r) (rectangle-x r))
(define (right r) (+ (rectangle-x r) (rectangle-width r)))
(define (top r) (rectangle-y r))
(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))
(define (near? a b) (< (abs (- a b)) 1))
(define (view-box) (car (test-browser:call (lambda () (map element-box (page-query page (format "#view-~a" (views:id side))))))))

(define (in-sight labels row) (filter (lambda (l) (and (>= (top l) (top row)) (<= (bottom l) (+ (bottom row) 1)))) labels))

(for-each
  (lambda (n labels-shown)
    (test (format "at ~a columns each row is one line, its lanes meet the next's, its summary is cut before its labels, and as many of those show as fit" n)
      (columns! n)
      (let ([rows (boxes ".git-log-compact")] [graphs (boxes ".commit-graph-row")] [summaries (boxes ".git-log-compact-summary")]
            [first-labels (boxes ".git-log-head .git-mode-ref-label")] [view (view-box)])
        (check-equal? 11 (length rows))
        (check (for-all (lambda (r) (near? (rectangle-height r) (rectangle-height (car rows)))) rows))
        (check (for-all (lambda (g next) (near? (bottom g) (top next))) (list-head graphs 10) (cdr graphs)))
        (check (for-all (lambda (r) (and (<= (- (left r) (left view)) 6) (<= (- (right view) (right r)) 6))) rows))
        (check (for-all (lambda (s r) (and (>= (rectangle-width s) 60) (<= (right s) (right r)))) summaries rows))
        (check-equal? 4 (length first-labels))
        (let ([shown (in-sight first-labels (car rows))])
          (check-equal? labels-shown (length shown))
          (check (for-all (lambda (l) (and (>= (left l) (- (right (car summaries)) 0.5)) (<= (right l) (right (car rows))))) shown))))))
  '(28 40 90) '(1 3 4))
