#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (modes) (buffers) (document) (views) (layout) (layout-split) (ui) (file-watch) (git) (git-mode) (git-diff)
        (git-status) (git-log) (git-log-test) (git-status-test) (git-test repositories))

(define git! git-log-test:git!)
(define path git-status-test:path)

(define repo (git-log-test:repository! "repo" 3))
(options:set! file-watch:delay 0.05)

(define user (layout:selected-view))
(layout:switch-to-buffer (buffers:make "text" "text\n"))
;; It reads logs of its own at each refresh.
(buffers:kill! (git-status-test:status-buffer))
(define panel (git-log:panel-buffer " *Panel*"))
(define side (layout-split:split-view! user (layout-split:direction row) panel))
(define revisions '("HEAD" "@{upstream}"))

(define (h r) (git-log-test:hash "repo" r))
(define (sections) (ui:top-sections panel))
(define (values-shown) (map ui:section-value (filter (lambda (s) (eq? (ui:section-type s) 'commit)) (sections))))
(define (wait-values . expected) (test-runner:wait-for-value expected values-shown) (git-status-test:settle!))
;; An atom's character stands for the graph.
(define (text) (list->string (remv #\xFFFC (string->list (document:text (buffers:document panel))))))

(define (labels) (apply append (map cadr (rows))))

(define (row-elements)
  (test-user:settle)
  (let ([id (number->string (views:id side))])
    (test-user:elements (find (lambda (e) (equal? id (test-user:element-attribute e "data-view"))) (test-user:elements-with (test-user:screen) "data-view"))
                        "git-log-compact")))
(define (part element class) (let ([found (test-user:elements element class)]) (and (pair? found) (test-user:element-text (car found)))))
(define (rows) (map (lambda (e) (list (part e "git-log-compact-summary") (map test-user:element-text (test-user:elements e "git-mode-ref-label")))) (row-elements)))

(define reads 0)
(advice-add! git:log (lambda (next . arguments) (set! reads (+ reads 1)) (apply next arguments)))
(define (reads-during thunk) (set! reads 0) (thunk) (git-status-test:settle!) reads)

(test "a panel's log is one buffer for its name, of no repository until one is shown in it"
  (check (eq? panel (git-log:panel-buffer " *Panel*")))
  (check-equal? (list #f "" git-log:panel-mode) (list (buffers:with-buffer panel (git-mode:repository)) (text) (modes:major-mode panel))))

(test "git-log:show-in! shows the revisions' log, a row the graph, the summary and the labels, with the author, the age and the hash in its tooltip"
  (git-log:show-in! panel repo revisions)
  (wait-values (h "main") (h "main~1") (h "main~2"))
  (check-equal? '(("long" ("main")) ("Second commit" ()) ("First commit" ("origin/main"))) (rows))
  (check-equal? "long main\nSecond commit\nFirst commit origin/main\n" (text))
  (check-equal? 3 (length (test-user:elements (test-user:screen) "commit-graph-row")))
  (let ([title (test-user:element-attribute (car (row-elements)) "title")])
    (check (for-all (lambda (part) (git-status-test:contains? title part))
                    (list "long • Tuna, " " ago • " (string-append (git-log-test:short "repo" "main") " • ") "main"))))
  (check-equal? '(#t #f #f) (map (lambda (e) (and (git-status-test:contains? (test-user:element-attribute e "class") "git-log-head") #t)) (row-elements))))

(test "RET shows the commit in the other view and selects it, a click shows it and leaves the log selected, on the row clicked; a double click selects it"
  (define (revision-view) (find (lambda (v) (equal? "*git-revision: repo*" (buffers:name (views:buffer v)))) (layout:views)))
  (define (shows? revision) (git-status-test:contains? (document:text (buffers:document (views:buffer (revision-view)))) (h revision)))
  (layout:select! side)
  (git-status-test:go-to-section! (cons 'commit (h "main~2")))
  (git-status-test:press! "RET")
  (check-equal? '(#t #t) (list (shows? "main~2") (eq? (revision-view) (layout:selected-view))))
  (layout:select! side)
  (test-user:click-element! (cadr (row-elements)))
  (test-runner:wait-until (lambda () (shows? "main~1")))
  (git-status-test:settle!)
  (check-equal? (list #t (h "main~1")) (list (eq? side (layout:selected-view)) (ui:section-value (ui:section-at side))))
  (test-user:click-element! (cadr (row-elements)) "<double-mouse-1>")
  (git-status-test:settle!)
  (check (eq? (revision-view) (layout:selected-view))))

(test "the repository's own log is another buffer, and stays as it was"
  (layout:select! side)
  (git-status-test:press! "l l")
  (check-equal? (list "*git-log: repo*" panel) (list (git-log-test:shown) (git-log:panel-buffer " *Panel*")))
  (check-equal? 0 (length (test-user:elements (git-status-test:drawn) "git-log-compact")))
  (views:set-buffer! side panel)
  (buffers:kill! (buffers:find "*git-log: repo*"))
  (git-status-test:settle!)
  (layout:select! side))

(test "+ and - change how many commits it shows, and stay when it is shown again; the last row asks for more"
  (options:set! git-log:arguments '("--graph" "-n1" "--decorate" "--color"))
  (let ([limited (git-log:panel-buffer " *Limited*")])
    (define (commits) (length (filter (lambda (s) (eq? (ui:section-type s) 'commit)) (ui:top-sections limited))))
    (define (wait-commits n) (test-runner:wait-for-value n commits) (git-status-test:settle!))
    (views:set-buffer! side limited)
    (git-log:show-in! limited repo '("main"))
    (wait-commits 1)
    (check (git-status-test:contains? (document:text (buffers:document limited)) "Type + to show more history"))
    (git-status-test:press! "+")
    (wait-commits 2)
    (check-equal? 1 (reads-during (lambda () (git-log:show-in! limited repo '("main")) (test-runner:wait-until (lambda () (= reads 1))))))
    (wait-commits 2)
    (git-status-test:press! "-")
    (wait-commits 1)
    (views:set-buffer! side panel)
    (buffers:kill! limited))
  (options:unset! git-log:arguments)
  (git-status-test:settle!))

(test "a revision that names no commit is left out, a branch without an upstream shows alone, and options and ranges are git's"
  (git-log:show-in! panel repo '("develop" "@{upstream}" "nowhere"))
  (test-runner:wait-until (lambda () (member (h "develop") (values-shown))))
  (git-log:show-in! panel repo '("main~2..main"))
  (wait-values (h "main") (h "main~1"))
  (git-log:show-in! panel repo '("--tags"))
  (wait-values)
  (git-log:show-in! panel repo '("nowhere"))
  (test-runner:wait-for-value "No commits\n" text))

(test "a detached HEAD shows its own commit in bold, and a repository without a commit says there is none"
  (git! "repo" "stash" "-q")
  (git! "repo" "checkout" "-q" "--detach" "main~1")
  (git-log:show-in! panel repo revisions)
  (wait-values (h "main~1") (h "main~2"))
  (check-equal? '(("Second commit" ("@")) ("First commit" ("origin/main"))) (rows))
  (check (git-status-test:contains? (test-user:element-attribute (car (row-elements)) "class") "git-log-head"))
  (git! "repo" "checkout" "-q" "main")
  (git! "" "init" "-q" "-b" "main" "empty")
  (git-log:show-in! panel (git:find-repository (path "empty")) revisions)
  (test-runner:wait-for-value "No commits\n" text)
  (git! "empty" "commit" "-q" "--allow-empty" "-m" "At last")
  (test-runner:wait-for-value "At last main\n" text))

(test "shown another repository, it starts at its first commit"
  (git-log:show-in! panel repo revisions)
  (wait-values (h "main") (h "main~1") (h "main~2"))
  (check-equal? (h "main") (ui:section-value (ui:section-at side))))

(test "a commit, a branch and a fetch by another program show, and one read serves each; a stage reads nothing"
  (wait-values (h "main") (h "main~1") (h "main~2"))
  (check-equal? 1 (reads-during (lambda () (git! "repo" "commit" "-q" "--allow-empty" "-m" "outside") (test-runner:wait-until (lambda () (equal? (h "main") (car (values-shown))))))))
  (check-equal? 1 (reads-during (lambda () (git! "repo" "branch" "made/outside") (test-runner:wait-until (lambda () (member "made/outside" (labels)))))))
  (git! "" "clone" "-q" "origin-repo.git" "other")
  (git! "other" "commit" "-q" "--allow-empty" "-m" "theirs")
  (git! "other" "push" "-q")
  (git! "repo" "fetch" "-q")
  (test-runner:wait-until (lambda () (member (h "origin/main") (values-shown))))
  (let ([heard #f])
    (let ([watch (git:watch! repo (lambda (parts time) (set! heard #t)))])
      (git-test/repositories:write-file! "repo/staged.txt" "x\n")
      (check-equal? 0 (reads-during (lambda () (git! "repo" "add" "staged.txt") (test-runner:wait-until (lambda () heard)))))
      (git:unwatch! watch))))

(test "a command run in Tuna is one read, though its change on disk is heard too"
  (let* ([heard #f] [watch (git:watch! repo (lambda (parts time) (set! heard #t)))])
    (check-equal? 1 (reads-during (lambda () (git-mode:run repo '("tag" "by-tuna")) (test-runner:wait-until (lambda () heard)))))
    (check (member "by-tuna" (labels)))
    (git:unwatch! watch)))

(test "while no view draws it it runs no git command and watches nothing, and it catches up once one does"
  (define before (length (values-shown)))
  (define watches 0)
  (define (count next repository handler) (set! watches (+ watches 1)) (next repository handler))
  (views:set-buffer! side (buffers:make "away" ""))
  (git-status-test:settle!)
  (check-equal? 0
    (reads-during
      (lambda ()
        (git-mode:run repo '("commit" "-q" "--allow-empty" "-m" "unseen"))
        (git-log:show-in! panel repo revisions))))
  (check-equal? before (length (values-shown)))
  (advice-add! git:watch! count)
  (views:set-buffer! side panel)
  (test-runner:wait-until (lambda () (equal? (h "main") (car (values-shown)))))
  (git-status-test:settle!)
  (advice-remove! git:watch! count)
  (check-equal? 1 watches))

(test "shown no repository it is empty, and hears of the last one no more"
  (git-log:show-in! panel #f '())
  (check-equal? (list "" #f) (list (text) (buffers:with-buffer panel (git-mode:repository))))
  (check-equal? 0 (reads-during (lambda () (git-mode:run repo '("tag" "unheard"))))))

(test "shown none, or another, while git still reads one, it never shows the one it left"
  (define held '())
  (define (hold next . arguments) (suspend (lambda (resume) (set! held (cons resume held)))) (apply next arguments))
  (define (while-reading change!)
    (advice-add! git:log hold)
    (git-log:show-in! panel repo revisions)
    (test-runner:wait-until (lambda () (pair? held)))
    (advice-remove! git:log hold)
    (change!)
    (for-each (lambda (resume) (resume void)) held)
    (set! held '()))
  (while-reading (lambda () (git-log:show-in! panel #f '())))
  (git-status-test:settle!)
  (check-equal? "" (text))
  (let ([texts '()])
    (define (note-text b edit) (set! texts (cons (text) texts)))
    (buffers:with-buffer panel (hooks:add-local! buffers:after-edit note-text))
    (while-reading (lambda () (git-log:show-in! panel (git:find-repository (path "empty")) revisions)))
    (test-runner:wait-for-value "At last main\n" text)
    (git-status-test:settle!)
    (check-equal? '("At last main\n") texts)))

(test "with git-log:compact? any log has such rows, with its own keys and no click of its own"
  (options:set! git-log:compact? #t)
  (git-log:show-in! panel repo revisions)
  (layout:select! side)
  (git-status-test:settle!)
  (git-status-test:press! "l l")
  (check-equal? "*git-log: repo*" (git-log-test:shown))
  (check (pair? (test-user:elements (git-status-test:drawn) "git-log-compact")))
  (check-equal? '() (test-user:elements (git-status-test:drawn) "git-log-panel-row"))
  (options:unset! git-log:compact?))

(test "a panel's log, a repository and strings are asked for"
  (check-raises (test-runner:raised-with 'git-log:panel-buffer "not a string") (git-log:panel-buffer 7))
  (check-raises (test-runner:raised-with 'git-log:show-in! "not a panel's log") (git-log:show-in! (buffers:find "text") repo '()))
  (check-raises (test-runner:raised-with 'git-log:show-in! "not a repository or #f") (git-log:show-in! panel "repo" '()))
  (check-raises (test-runner:raised-with 'git-log:show-in! "not a list of strings") (git-log:show-in! panel repo "HEAD")))
