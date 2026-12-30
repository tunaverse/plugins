#!tuna
(plugin (git-forge page))
(import (git-forge model) (git-forge rows) (git-forge text) (git-mode) (ui) (buffers) (faces))

(ui:define-section-kind header-section)

(ui:define-section-kind part-section)

(ui:define-section-kind entry-section)

(ui:define-section-kind check-section)

(ui:define-section-kind commit-section)

(ui:define-section-kind thread-section)

(define (%label text)
  (git-mode:face-span "git-diff.header-label" (string-append text (make-string (fxmax 1 (fx- 11 (string-length text))) #\space))))

(define (%field name . content) (apply git-forge/rows:line (%label name) content))

(define (%faced words) (git-mode:face-span (cdr words) (car words)))

(define (%short oid) (if oid (substring oid 0 (fxmin 7 (string-length oid))) "?"))

(define (%ago time) (string-append (git-mode:age time #f) " ago"))

(define (%joined parts separator)
  (if (null? parts)
      '()
      (cons (car parts) (apply append (map (lambda (part) (list separator part)) (cdr parts))))))

(define (%state-field topic)
  (let ([state (git-forge/model:topic-state topic)])
    (%field "State:"
      (git-mode:face-span (case state [(open) faces:success] [(closed) faces:error] [else faces:shadow])
        (case state [(open) "Open"] [(closed) "Closed"] [(merged) "Merged"] [else (format "~a" state)]))
      (if (git-forge/model:topic-draft? topic) " draft" "")
      (let ([pull (git-forge/model:topic-pull topic)])
        (if (and pull (eq? state 'open) (eq? (git-forge/model:pull-mergeable pull) 'conflicting))
            (git-mode:face-span faces:error ", conflicts with its base")
            "")))))

(define (%branch-field topic)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [repository (git-forge/model:repository-full-name (git-forge/model:topic-repository topic))]
         [head (git-forge/model:pull-head-repository pull)])
    (%field "Branch:" (git-forge/model:pull-base-branch pull) " ← "
      (cond
        [(not head) (string-append (git-forge/model:pull-head-branch pull) " (its repository is gone)")]
        [(string-ci=? head repository) (git-forge/model:pull-head-branch pull)]
        [else (string-append head ":" (git-forge/model:pull-head-branch pull))]))))

;; Each reviewer's latest word, whether the head has moved past it, and who is
;; still asked.
(define (%reviews pull)
  (let ([asked (git-forge/model:pull-review-requests pull)]
        [reviews (git-forge/model:pull-reviews pull)])
    (define (line name . words) (apply git-forge/rows:line name "  " words))
    (define (older review)
      (let ([commit (git-forge/model:review-commit review)])
        (if (and commit (not (equal? commit (git-forge/model:pull-head-commit pull))))
            (list (git-forge/rows:shadow "  on an older commit"))
            '())))
    (define (again name)
      (if (member name asked) (list "  " (git-mode:face-span faces:warning "asked again")) '()))
    (if (and (null? reviews) (null? asked))
        '()
        (list (apply part-section '((type . forge-reviews) (value . "reviews")) "Reviews"
                (append
                  (map (lambda (review)
                         (let ([name (git-forge/model:review-author review)])
                           (apply line name (%faced (git-forge/rows:review-label (git-forge/model:review-state review)))
                             (append (older review) (again name)))))
                    reviews)
                  (map (lambda (name) (line name (git-mode:face-span faces:warning "requested")))
                    (remp (lambda (name) (exists (lambda (r) (equal? name (git-forge/model:review-author r))) reviews))
                      asked))
                  '("")))))))

(define (%header topic reference)
  (let* ([pull (git-forge/model:topic-pull topic)]
         [repository (git-forge/model:topic-repository topic)]
         [host (git-forge/model:host-name (git-forge/model:repository-host repository))]
         [full (git-forge/model:repository-full-name repository)]
         [labels (map car (git-forge/model:topic-labels topic))]
         [assignees (git-forge/model:topic-assignees topic)])
    (apply header-section `((type . forge-page) (value . ,(git-forge/model:topic-url topic)))
      (append (list (git-mode:face-span "git-status.hash" (string-append "#" (number->string (git-forge/model:topic-number topic)))) " ")
              (git-forge/text:inline (git-forge/model:topic-title topic) host full reference))
      (append
        (list (%field "Repository:" full)
              (%state-field topic)
              (%field "Author:" (git-forge/model:topic-author topic) ", " (%ago (git-forge/model:topic-created topic))))
        (if pull (list (%branch-field topic)) '())
        (if (null? labels) '() (list (apply %field "Labels:" (%joined labels ", "))))
        (if (null? assignees) '() (list (apply %field "Assignees:" (%joined assignees ", "))))
        (if pull
            (let ([additions (git-forge/model:pull-additions pull)])
              (if additions
                  (list (%field "Changes:"
                          (git-mode:face-span "diff.plus" (format "+~a" additions)) " "
                          (git-mode:face-span "diff.minus" (format "−~a" (git-forge/model:pull-deletions pull)))
                          (format " in ~a file~a" (git-forge/model:pull-changed-files pull)
                                  (if (eqv? (git-forge/model:pull-changed-files pull) 1) "" "s"))))
                  '()))
            '())
        '("")))))

(define (%blocks text repository reference)
  (git-forge/text:blocks text (git-forge/model:host-name (git-forge/model:repository-host repository))
    (git-forge/model:repository-full-name repository) reference))

(define (%description topic reference)
  (let ([body (or (git-forge/model:topic-body topic) "")])
    (apply part-section `((type . forge-description) (value . "description") (body . ,body)) "Description"
      (append
        (if (string=? body "")
            (list (git-forge/rows:line (git-forge/rows:shadow "No description.")))
            (%blocks body (git-forge/model:topic-repository topic) reference))
        '("")))))

(define %check-order '(failed pending cancelled neutral skipped passed))

(define (%check-mark state)
  (case state
    [(passed) (git-mode:face-span faces:success "✓")]
    [(failed) (git-mode:face-span faces:error "✗")]
    [(pending) (git-mode:face-span faces:warning "●")]
    [else (git-mode:face-span faces:shadow "−")]))

(define (%check check)
  (let ([workflow (git-forge/model:check-workflow check)]
        [description (git-forge/model:check-description check)]
        [state (git-forge/model:check-state check)])
    (check-section `((type . forge-check) (value . (,workflow ,(git-forge/model:check-name check) ,(git-forge/model:check-url check)))
                     (url . ,(git-forge/model:check-url check)))
      (append (list (%check-mark state) " " (git-forge/model:check-name check))
              (if (git-forge/model:check-required? check) (list (git-forge/rows:shadow " required")) '())
              (if workflow (list (git-forge/rows:shadow "  " workflow)) '())
              (if (memq state '(passed)) '() (list (git-forge/rows:shadow "  " (format "~a" state))))
              (if (and description (not (string=? description ""))) (list (git-forge/rows:shadow "  " description)) '())))))

(define (%count state checks) (length (filter (lambda (c) (eq? (git-forge/model:check-state c) state)) checks)))

(define (%checks checks)
  (if (null? checks)
      '()
      (let ([failed (%count 'failed checks)] [pending (%count 'pending checks)]
            [rank (lambda (c)
                    (let ([tail (memq (git-forge/model:check-state c) %check-order)])
                      (if tail (length tail) 0)))])
        (list
          (apply part-section
            `((type . forge-checks) (value . "checks") ,@(if (fx= (fx+ failed pending) 0) '((hidden . #t)) '()))
            (string-append "Checks (" (number->string (length checks))
                           (if (fx> failed 0) (format ", ~a failed" failed) "")
                           (if (fx> pending 0) (format ", ~a pending" pending) "")
                           ")")
            (append (map %check (list-sort (lambda (a b) (> (rank a) (rank b))) checks)) '("")))))))

(define (%commit commit)
  (let ([oid (git-forge/model:commit-oid commit)])
    (commit-section `((type . commit) (value . ,oid))
      (list (git-mode:margin oid (git-forge/model:commit-time commit) "")
            (git-mode:face-span "git-status.hash" (%short oid)) " " (git-forge/model:commit-headline commit)))))

(define (%commits commits)
  (if (null? commits)
      '()
      (list (apply part-section '((type . forge-commits) (value . "commits"))
              (format "Commits (~a)" (length commits))
              (append (map %commit commits) '(""))))))

(define (%verdict state)
  (case state
    [(approved) (list (git-mode:face-span faces:success "approved") " these changes")]
    [(changes-requested) (list (git-mode:face-span faces:error "requested changes"))]
    [(dismissed) '("reviewed (dismissed)")]
    [else '("reviewed")]))

(define (%sentence event reference repository)
  (let ([detail (git-forge/model:event-detail event)]
        [actor (git-forge/model:event-actor event)])
    (case (git-forge/model:event-kind event)
      [(comment) '("commented")]
      [(review) (%verdict (git-forge/model:review-state detail))]
      [(commit) (list "committed " (git-mode:face-span "git-status.hash" (%short (git-forge/model:commit-oid detail)))
                      " " (git-forge/model:commit-headline detail))]
      [(force-push) (list "force-pushed " (%short (car detail)) " → " (%short (cdr detail)))]
      [(review-requested) (list "asked " detail " for a review")]
      [(labeled) (list "added the label " detail)]
      [(unlabeled) (list "removed the label " detail)]
      [(assigned) (if (equal? detail actor) '("took this on") (list "assigned " detail))]
      [(unassigned) (if (equal? detail actor) '("unassigned themselves") (list "unassigned " detail))]
      [(renamed) (list "renamed this from “" (car detail) "” to “" (cdr detail) "”")]
      [(merged) (list "merged this as " (git-mode:face-span "git-status.hash" (%short detail)))]
      [(closed) '("closed this")]
      [(reopened) '("reopened this")]
      [(ready-for-review) '("marked this ready for review")]
      [(converted-to-draft) '("made this a draft")]
      [(cross-referenced)
       (let ([full (git-forge/model:repository-full-name repository)])
         (cons "mentioned this in "
           (git-forge/text:inline (format "#~a ~a" (car detail) (cdr detail))
             (git-forge/model:host-name (git-forge/model:repository-host repository)) full reference)))]
      [else (list (format "~a" (git-forge/model:event-kind event)))])))

(define (%entry event repository reference)
  (let* ([actor (git-forge/model:event-actor event)]
         [time (git-forge/model:event-time event)]
         [body (or (git-forge/model:event-body event) "")]
         [detail (git-forge/model:event-detail event)]
         [identity (list (git-forge/model:event-kind event) time actor (and (string? detail) detail))])
    (apply entry-section `((type . forge-entry) (value . ,identity) (body . ,body))
      (append (list (git-mode:margin (format "~s" identity) (or time 0) "") (git-mode:face-span "markdown.markup.heading" actor) " ")
              (%sentence event reference repository))
      (if (string=? body "")
          '()
          (append (%blocks body repository reference) '(""))))))

(define (%conversation topic reference)
  (let ([events (or (git-forge/model:topic-timeline topic) '())])
    (if (null? events)
        '()
        (list (apply part-section '((type . forge-conversation) (value . "conversation")) "Conversation"
                (append (map (lambda (e) (%entry e (git-forge/model:topic-repository topic) reference)) events)
                        '("")))))))

(define (%comment comment index repository reference)
  (apply entry-section `((type . forge-comment) (value . ,index) (body . ,(git-forge/model:comment-body comment)))
    (list (git-mode:margin (number->string index) (git-forge/model:comment-time comment) "")
          (git-mode:face-span "markdown.markup.heading" (git-forge/model:comment-author comment)))
    (append (%blocks (git-forge/model:comment-body comment) repository reference) '(""))))

(define (%thread-place thread)
  (let ([line (or (git-forge/model:thread-line thread) (git-forge/model:thread-original-line thread))])
    (if (and line (eq? (git-forge/model:thread-subject thread) 'line))
        (format "~a:~a" (git-forge/model:thread-path thread) line)
        (git-forge/model:thread-path thread))))

(define (%thread thread repository reference)
  (let ([resolved? (git-forge/model:thread-resolved? thread)]
        [comments (git-forge/model:thread-comments thread)])
    (apply thread-section
      `((type . forge-thread) (value . ,(git-forge/model:thread-id thread))
        (path . ,(git-forge/model:thread-path thread))
        (side . ,(git-forge/model:thread-side thread))
        (subject . ,(git-forge/model:thread-subject thread))
        (line . ,(git-forge/model:thread-line thread))
        ,@(if resolved? '((hidden . #t)) '()))
      (append (list (git-mode:face-span "git-diff.header-label" (%thread-place thread)))
              (if (git-forge/model:thread-outdated? thread) (list (git-forge/rows:shadow "  outdated")) '())
              (if resolved? (list (git-forge/rows:shadow "  resolved")) '())
              (list (git-forge/rows:shadow (format "  ~a comment~a" (length comments) (if (fx= (length comments) 1) "" "s")))))
      (map (lambda (c i) (%comment c i repository reference)) comments (iota (length comments))))))

(define (%threads threads repository reference)
  (if (null? threads)
      '()
      (let ([open (length (remp git-forge/model:thread-resolved? threads))])
        (list (apply part-section '((type . forge-threads) (value . "threads"))
                (format "Review threads (~a, ~a unresolved)" (length threads) open)
                (append (map (lambda (t) (%thread t repository reference)) threads) '("")))))))

(define (sections topic reference after-header)
  "Returns the sections of the page of TOPIC, a git-forge/model:topic read whole; REFERENCE makes the link to a #N from its attributes and label, and AFTER-HEADER is what stands below its header."
  (let ([pull (git-forge/model:topic-pull topic)]
        [repository (git-forge/model:topic-repository topic)])
    (append
      (list (%header topic reference))
      after-header
      (if pull (%reviews pull) '())
      (list (%description topic reference))
      (if pull
          (append (%checks (or (git-forge/model:pull-checks pull) '()))
                  (%commits (or (git-forge/model:pull-commits pull) '())))
          '())
      (%conversation topic reference)
      (if pull (%threads (or (git-forge/model:pull-threads pull) '()) repository reference) '()))))
