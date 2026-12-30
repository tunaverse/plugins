#!tuna
(plugin (git-forge rows))
(import (git-forge model) (git-mode) (ui) (buffers) (document) (faces) (haml))

(ui:define-section-kind topic-section)

(ui:define-section-kind list-section)

(ui:define-section-kind more-section)

(buffers:define-kind %line)

(define (line . content) (apply %line '() (append content '("\n"))))

(define (shadow . content) (apply git-mode:face-span faces:shadow content))

;; A place is a repository of a forge as plain data, which a section can hold
;; and equal? compares.
(define (place repository)
  (let ([host (git-forge/model:repository-host repository)])
    (list (git-forge/model:host-kind host) (git-forge/model:host-name host)
          (git-forge/model:repository-owner repository) (git-forge/model:repository-name repository))))

(define (place->repository place)
  (git-forge/model:make-repository (git-forge/model:make-host (car place) (cadr place)) (caddr place) (cadddr place)))

(define (checks-label pull)
  "Returns the words and the face for the checks of PULL, a git-forge/model:pull, or #f when it has none."
  (let ([counts (git-forge/model:pull-check-counts pull)])
    (and counts
         (let-values ([(passed failed total) (apply values counts)])
           (and (fx> total 0)
                (let ([running (fx- total (fx+ passed failed))])
                  (cons
                    (string-append "checks " (number->string passed) "/" (number->string total)
                                   (if (fx> failed 0) (string-append ", " (number->string failed) " failed") "")
                                   (if (fx> running 0) (string-append ", " (number->string running) " pending") ""))
                    (cond [(fx> failed 0) faces:error] [(fx> running 0) faces:warning] [else faces:success]))))))))

;; The forge decides nothing where a repository asks no reviews, so the
;; verdicts speak for themselves there.
(define (%decision pull)
  (or (git-forge/model:pull-review-decision pull)
      (let ([states (map git-forge/model:review-state (git-forge/model:pull-reviews pull))])
        (cond
          [(memq 'changes-requested states) 'changes-requested]
          [(memq 'approved states) 'approved]
          [else #f]))))

(define (%state-words topic)
  (let ([pull (git-forge/model:topic-pull topic)])
    (case (git-forge/model:topic-state topic)
      [(merged) (cons "merged" faces:shadow)]
      [(closed) (cons "closed" faces:error)]
      [else
       (cond
         [(git-forge/model:topic-draft? topic) (cons "draft" faces:shadow)]
         [(and pull (%decision pull))
          => (lambda (decision) (review-label decision))]
         [else #f])])))

(define (review-label decision)
  "Returns the words and the face for a review's DECISION or a reviewer's verdict."
  (case decision
    [(approved) (cons "approved" faces:success)]
    [(changes-requested) (cons "changes requested" faces:error)]
    [(review-required) (cons "review wanted" faces:warning)]
    [(commented) (cons "commented" faces:shadow)]
    [(dismissed) (cons "dismissed" faces:shadow)]
    [(pending) (cons "pending" faces:shadow)]
    [else (cons (format "~a" decision) faces:shadow)]))

(define (%draw-row-margin node view)
  (define (a name) (document:node-attribute node name))
  (haml (:span.git-mode-margin.git-forge-row-margin
          (when (not (string=? (a 'state) ""))
            (:span.git-forge-row-state ([data-face (a 'face)]) (a 'state)))
          (:span.git-forge-row-author (a 'author))
          (:span.git-mode-margin-date (git-mode:age (a 'time) #t)))))

;; Its own margin, as the margin of a Git buffer's mode is hidden in a status
;; buffer and names neither a review's state nor this author width.
(buffers:define-kind %row-margin (content atom) (draw %draw-row-margin))

(define (%margin topic)
  (let ([state (%state-words topic)])
    (%row-margin `((state . ,(if state (car state) "")) (face . ,(symbol->string (if state (cdr state) faces:shadow)))
                   (author . ,(git-forge/model:topic-author topic)) (time . ,(git-forge/model:topic-updated topic))))))

(define (%number-text topic named?)
  (string-append
    (if named? (git-forge/model:repository-full-name (git-forge/model:topic-repository topic)) "")
    "#" (number->string (git-forge/model:topic-number topic))))

(define (%attributes type topic)
  `((type . ,type) (value . ,(git-forge/model:topic-url topic))
    (forge . ,(place (git-forge/model:topic-repository topic))) (number . ,(git-forge/model:topic-number topic))))

(define (%row topic number-text width)
  (topic-section (%attributes 'forge-topic topic)
    (list (%margin topic) (git-mode:face-span "git-status.hash" number-text)
          (make-string (fx+ 2 (fx- width (string-length number-text))) #\space)
          (git-forge/model:topic-title topic))))

(define (branch-line topic)
  "Returns the header line of a status buffer for TOPIC, the current branch's pull request."
  (let* ([pull (git-forge/model:topic-pull topic)]
         [checks (and pull (checks-label pull))]
         [state (%state-words topic)])
    (topic-section (%attributes 'forge-topic topic)
      (append (list "Pull:     " (git-mode:face-span "git-status.hash" (%number-text topic #f)) " " (git-forge/model:topic-title topic))
              (if checks (list "   " (git-mode:face-span (cdr checks) (car checks))) '())
              (if state (list "   " (git-mode:face-span (cdr state) (car state))) '())))))

(define (rows-section key title listing named? folded?)
  "Returns the section of a list, TITLE over the rows of LISTING, with a row that brings more when the forge holds more; KEY is what that row passes on."
  (let ([topics (git-forge/model:listing-topics listing)]
        [total (git-forge/model:listing-total listing)])
    (apply list-section `((type . forge-list) (value . ,key) ,@(if folded? '((hidden . #t)) '()))
      (format "~a (~a)" title total)
      (append
        (let* ([numbers (map (lambda (topic) (%number-text topic named?)) topics)]
               [width (fold-left (lambda (widest number) (fxmax widest (string-length number))) 0 numbers)])
          (map (lambda (topic number) (%row topic number width)) topics numbers))
        (if (git-forge/model:listing-more? listing)
            (list (more-section `((type . forge-more) (value . ,key))
                    (list (shadow (format "More… (~a of ~a shown)" (length topics) total)))))
            '())
        (if (git-forge/model:listing-partial? listing)
            (list (line (shadow "Single sign-on left some out")))
            '())
        '("")))))
