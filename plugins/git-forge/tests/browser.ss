#!tuna
(import (tuna) (test) (test-browser) (cdp page) (test-runner) (design-tokens) (git) (git-status) (git-mode) (git-forge)
        (git-status-test) (git-forge-test github) (git-forge-test repositories))

(git-forge-test/github:install-gh!)
(git-forge-test/github:start!)
(git-forge-test/github:sign-in!)

(git-forge-test/repositories:forge! "octo/widget" "forker/widget")

(define repo (git:find-repository (git-forge-test/repositories:clone! "octo/widget" (string-append (getenv "HOME") "/clone"))))

(define (answer-file name)
  (call-with-input-file (string-append (path-parent (module-file '(git-forge-test github))) "/answers/" name ".json")
    get-string-all))

(define (replaced s old new)
  (let ([n (string-length s)] [m (string-length old)])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(> (+ i m) n) (apply string-append (reverse (cons (substring s start n) acc)))]
        [(string=? old (substring s i (+ i m))) (loop (+ i m) (+ i m) (cons* new (substring s start i) acc))]
        [else (loop (+ i 1) start acc)]))))

(git-forge-test/github:answer! '("pullRequests(states: OPEN") "pulls")
(git-forge-test/github:answer! '("issues(states: OPEN") "issues")
;; Longer than a view of half a screen holds in one line, and short enough
;; for a wide one.
(define long-title "Fix the lamp that flickers when the door of the hall is opened at night")
(git-forge-test/github:route! '("pullRequests(headRefName: $branch")
  (replaced (answer-file "branch") "Fix, open" long-title))
(git-forge-test/github:route! '("issueOrPullRequest")
  (replaced (answer-file "topic") "\"Renames it.\"" "\"Renames it, as #7 asks.\\n\\n---\\n\\nDone.\""))
(git-forge-test/github:answer! '("timelineItems(first: 100, after: $after" "\"after\":\"TL1\"") "timeline-2")
(git-forge-test/github:answer! '("reviewThreads(first: 100, after: $after)" "\"after\":\"TH1\"") "threads-2")
(git-forge-test/github:answer! '("comments(first: 100, after: $after)" "\"after\":\"TC1\"" "\"id\":\"T_1\"") "thread-comments-2")
(git-forge-test/github:answer! '("commits(first: 100, after: $after)" "\"after\":\"CO1\"") "commits-2")
(git-forge-test/github:answer! '("contexts(first: 100, after: $after)" "\"after\":\"CH1\"" "\"number\":2") "checks-2")

(define (wait-for text)
  (test-runner:wait-until
    (lambda () (exists (lambda (l) (git-status-test:contains? l text)) (git-status-test:status)))
    (lambda () (git-status-test:status)))
  (git-status-test:settle!))

(define (open-page width)
  (test-browser:open (page-options [width width] [height 900] [color-scheme (color-scheme light)])))

(git-status:show repo)
(wait-for "Rename the button")

(define wide (open-page 1400))
(define narrow (open-page 390))
(define half (open-page 700))

(define (elements page selector) (test-browser:call (lambda () (page-query page selector))))

(define (boxes page selector) (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (styles page selector property)
  (test-browser:call (lambda () (map (lambda (e) (element-style e property)) (page-query page selector)))))

(define (applied!)
  (test-browser:wait-for-applied wide)
  (test-browser:wait-for-applied narrow)
  (test-browser:wait-for-applied half))

(define row ".ui-section[data-type=\"forge-topic\"] .ui-section-heading > .line")

(define (one-line-each? page)
  (let ([heights (map rectangle-height (boxes page row))])
    (and (pair? heights) (for-all (lambda (h) (< h 30)) heights))))

(test "a row is one line naming its state, author and age; on a phone it wraps and leaves the author out"
  (applied!)
  (check (one-line-each? wide))
  (check (for-all (lambda (w) (equal? w "wrap")) (styles narrow row "text-wrap-mode")))
  (check (for-all (lambda (d) (not (string=? d "none"))) (styles wide ".git-forge-row-author" "display")))
  (check (for-all (lambda (d) (string=? d "none")) (styles narrow ".git-forge-row-author" "display")))
  (check (for-all (lambda (d) (not (string=? d "none"))) (styles narrow ".git-forge-row-state" "display"))))

(define branch-row ".ui-section[data-type=\"forge-topic\"]:not([data-type=\"forge-list\"] *) .ui-section-heading > .line")

(test "the line of the branch's pull request wraps wherever it does not fit"
  (applied!)
  (check (< (rectangle-height (car (boxes wide branch-row))) 30))
  (check (> (rectangle-height (car (boxes half branch-row))) 30)))

(test "a page colours a failed check apart from a passed one and draws the description's rule"
  (git-status-test:go-to! "Rename the button")
  (git-status-test:press! "RET")
  (wait-for "Review threads")
  (applied!)
  (let* ([colour (lambda (mark)
                   (test-browser:call
                     (lambda ()
                       (element-style (find (lambda (e) (string=? mark (element-text e))) (page-query wide "[data-face]"))
                         "color"))))])
    (check (not (string=? (colour "✗") (colour "✓")))))
  (check (pair? (elements wide ".rich-text-rule")))
  (check (pair? (elements narrow ".rich-text-rule"))))
