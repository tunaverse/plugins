#!tuna
(import (tuna) (test) (test-user) (options) (tables) (buffers) (document) (views) (layout) (layout-split) (editing) (ui) (git) (git-mode)
        (git-status) (git-diff) (diff-sections) (transient-test) (git-status-test) (git-test repositories) (git-diff-test)
        (views-test page))

(views-test/page:stepping (test-user:client) 400)

(define repo (git-status-test:fresh! "repo"))

(define status-view (git-status-test:view))

(define (revision-buffer) (buffers:find "*git-revision: repo*"))

(define (segments) (map test-user:element-text (test-user:elements (test-user:screen) "status-line-segment")))

(define scrolled '())

(define (scroll-note next view direction . count)
  (set! scrolled (cons (list (if (eq? direction (views:direction forward)) 'up 'down) (buffers:name (views:buffer view))) scrolled)))

(advice-add! views:page! scroll-note)

;; A page whose view can step no further: it answers every step as
;; having met the text's end.
(define (limit-client)
  (let ([page (views-test/page:open 400)])
    (views-test/page:set-answer! page
      (lambda (name value)
        ((views-test/page:report-answer page (car (views:showing (revision-buffer))) 1 (cons "state" "end")) name value)))
    (views-test/page:client page)))

(test "SPC on a commit row shows its commit buffer in another view, unselected, point staying; SPC again scrolls that view up, S-SPC and DEL down"
  (git-status-test:go-to-in! "Second commit" '(unpushed . "@{upstream}"))
  (let ([point (views:point status-view)])
    (git-diff-test:press! "SPC")
    (check (eq? status-view (git-status-test:view)))
    (check-equal? point (views:point status-view))
    (check (pair? (views:showing (revision-buffer))))
    (check-equal? '() scrolled)
    (git-diff-test:press! "SPC")
    (git-diff-test:press! "S-SPC")
    (git-diff-test:press! "DEL")
    (check-equal? '((up "*git-revision: repo*") (down "*git-revision: repo*") (down "*git-revision: repo*")) (reverse scrolled))
    (check (eq? status-view (git-status-test:view)))))

(define (lines-of b)
  (let loop ([cs (string->list (document:text (buffers:document b)))] [line '()] [acc '()])
    (cond
      [(null? cs) (reverse acc)]
      [(char=? (car cs) #\newline) (loop (cdr cs) '() (cons (list->string (reverse line)) acc))]
      [else (loop (cdr cs) (cons (car cs) line) acc)])))

(test "SPC with no revision at point asks Show commit: "
  (git-status-test:go-to-section! '(untracked . #f))
  (git-diff-test:press! "C-p")
  (git-status-test:answer! "HEAD~2")
  (git-diff-test:press! "SPC")
  (check-equal? '("Show commit: ") (git-status-test:take-asked!))
  (check (member "First commit" (lines-of (revision-buffer)))))

(test "+, - and 0 in the status buffer change its diffs' context; - and 0 there are no prefix keys"
  (git-diff-test:back-to-status! status-view)
  (git-diff-test:press! "+ +")
  (check-equal? '("-U5") (buffers:with-buffer (git-status-test:status-buffer) (git:diff-arguments)))
  (git-diff-test:press! "-")
  (check-equal? '("-U4") (buffers:with-buffer (git-status-test:status-buffer) (git:diff-arguments)))
  (git-diff-test:press! "0")
  (check-equal? '() (buffers:with-buffer (git-status-test:status-buffer) (git:diff-arguments))))

(test "a second + pressed while the first waits on git for the default context adds to the first"
  (git-diff-test:back-to-status! status-view)
  (let ([wrapper (string-append (getenv "HOME") "/slow-config-git")])
    (call-with-output-file wrapper
      (lambda (p) (put-string p "#!/bin/sh\nfor a in \"$@\"; do [ \"$a\" = config ] && sleep 0.3 && break; done\nexec git \"$@\"\n"))
      'replace)
    (chmod wrapper #o755)
    (options:set! git:program wrapper)
    (git-diff-test:press! "+ +")
    (options:unset! git:program))
  (check-equal? '("-U5") (buffers:with-buffer (git-status-test:status-buffer) (git:diff-arguments)))
  (git-diff-test:press! "0"))

(test "SPC at the end of the commit buffer goes back to its start, and S-SPC at its start to its end"
  (let* ([limit (limit-client)])
    (advice-remove! views:page! scroll-note)
    (git-diff-test:back-to-status! status-view)
    (git-status-test:go-to-in! "Second commit" '(unpushed . "@{upstream}"))
    (git-diff-test:press! "SPC")
    (let ([v (car (views:showing (revision-buffer)))])
      (views:set-point! v 20)
      (set! scrolled '())
      (test-user:press! limit "SPC")
      (git-status-test:settle!)
      (check (<= (views:point v) (ui:section-heading-start (car (ui:top-sections (revision-buffer))))))
      (test-user:press! limit "S-SPC")
      (git-status-test:settle!)
      (check-equal? (views:previous-stop v (document:length (buffers:document (revision-buffer)))) (views:point v)))))

(test "with views:page-scroll-to-ends on, SPC at the end of the commit buffer still goes back to its start in one press, as Magit's scroll-up does"
  (let ([limit (limit-client)])
    (options:set! views:page-scroll-to-ends #t)
    (git-diff-test:back-to-status! status-view)
    (git-status-test:go-to-in! "Second commit" '(unpushed . "@{upstream}"))
    (git-diff-test:press! "SPC")
    (let ([v (car (views:showing (revision-buffer)))])
      (views:set-point! v 20)
      (test-user:press! limit "SPC")
      (git-status-test:settle!)
      (check (<= (views:point v) (ui:section-heading-start (car (ui:top-sections (revision-buffer)))))))
    (options:set! views:page-scroll-to-ends #f)))

(test "D in the status buffer or a commit buffer offers no Do group and no buffer lock"
  (git-diff-test:back-to-status! status-view)
  (git-diff-test:press! "D")
  (check (not (assoc "Do" (cdr (transient-test:menu)))))
  (check (not (member '("b" "buffer lock") (cdr (assoc "Toggle" (cdr (transient-test:menu)))))))
  (git-diff-test:press! "C-g")
  (git-diff:show-revision repo "HEAD" '())
  (layout:switch-to-buffer (revision-buffer))
  (git-diff-test:press! "D")
  (check (not (assoc "Do" (cdr (transient-test:menu)))))
  (check (member '("b" "buffer lock") (cdr (assoc "Toggle" (cdr (transient-test:menu))))))
  (git-diff-test:press! "C-g"))

(test "D r on a range with no merge base is refused and leaves the buffer's diff as it was"
  (git-diff-test:back-to-status! status-view)
  (let ([orphan (let ([out (git-status-test:git-out "repo" "commit-tree" "-m" "alone" "4b825dc642cb6eb9a060e54bf8d69288fbee4904")])
                  (substring out 0 (- (string-length out) 1)))])
    (git-status-test:answer! (string-append "HEAD.." orphan))
    (git-diff-test:press! "d r")
    (check-equal? (list (string-append "Changes in HEAD.." orphan)) (filter (lambda (s) (git-status-test:contains? s "Changes in")) (segments)))
    (check (pair? (git-status-test:press-reporting-messages! "D r")))
    (check-equal? (string-append "Changes in HEAD.." orphan) (git-diff:description (git-diff:buffer-spec (git-diff-test:diff-buffer))))
    (check-equal? '() (git-status-test:press-reporting-messages! "G"))))
