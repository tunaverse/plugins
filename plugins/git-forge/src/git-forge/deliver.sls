#!tuna
(plugin (git-forge deliver))
(import (git-forge failure) (git-forge model) (git-forge drafts))

;; A forge may keep a text with other line ends or blanks than were sent.
(define (%plain text)
  (let ([lines
          (let loop ([i (string-length text)] [end (string-length text)] [lines '()])
            (define (line from)
              (let trim ([to end])
                (if (and (fx> to from) (char-whitespace? (string-ref text (fx- to 1))))
                    (trim (fx- to 1))
                    (substring text from to))))
            (cond
              [(fx= i 0) (cons (line 0) lines)]
              [(char=? (string-ref text (fx- i 1)) #\newline) (loop (fx- i 1) (fx- i 1) (cons (line i) lines))]
              [else (loop (fx- i 1) end lines)]))])
    (define (blank-first lines)
      (if (and (pair? lines) (string=? (car lines) "")) (blank-first (cdr lines)) lines))
    (reverse (blank-first (reverse (blank-first lines))))))

(define (same-text? a b)
  "Whether the texts A and B are one message, which differ at most in line ends and in the blanks that end a line or surround it all."
  (equal? (%plain a) (%plain b)))

(define (%of attempt key)
  (let ([entry (assoc key attempt)])
    (and entry (not (eq? (cdr entry) 'null)) (cdr entry))))

(define (%attempt standing body commit)
  (let ([posted (git-forge/model:standing-posted standing)])
    (list (cons "body" body)
          (cons "commit" (or commit 'null))
          (cons "seen" (list->vector (map git-forge/model:posted-id posted)))
          (cons "since" (if (null? posted) "" (git-forge/model:posted-time (car posted)))))))

(define (%review-state kind)
  (case kind
    [(approve) 'approved]
    [(request-changes) 'changes-requested]
    [(review) 'commented]))

;; What went out is told from what was there by its id and by the forge's own
;; times: never by this computer's clock.
(define (%arrived? standing attempt kind)
  (let ([body (%of attempt "body")]
        [commit (%of attempt "commit")]
        [since (%of attempt "since")]
        [seen (vector->list (%of attempt "seen"))])
    (exists (lambda (posted)
              (and (git-forge/model:posted-mine? posted)
                   (not (member (git-forge/model:posted-id posted) seen))
                   (not (string<? (git-forge/model:posted-time posted) since))
                   (same-text? body (git-forge/model:posted-body posted))
                   (or (eq? kind 'comment)
                       (and (memq (git-forge/model:posted-state posted) (list (%review-state kind) 'dismissed))
                            (or (not commit) (equal? commit (git-forge/model:posted-commit posted)))))))
      (git-forge/model:standing-posted standing))))

(define (%unclear? condition)
  (or (not (git-forge/failure:failure? condition))
      (eq? (git-forge/failure:failure-kind condition) 'unclear)))

;; Returns THUNK's value and #f, or #f and the condition that stopped it.
(define (%try thunk)
  (guard (c [(and (serious-condition? c) (not (cancelled? c))) (values #f c)])
    (values (thunk) #f)))

(define (%why condition)
  (if (message-condition? condition)
      (condition-message condition)
      (call-with-string-output-port (lambda (port) (display-condition condition port)))))

(define (deliver draft forge commit post? look send keep! drop! approve-moved)
  "Sends DRAFT, a git-forge/drafts:draft, to the forge named FORGE unless it already arrived, or with POST? #f only looks whether it did. COMMIT is the one a verdict names, or #f. (LOOK SINCE) returns a git-forge/model:standing; (SEND STANDING BODY COMMIT) sends; (KEEP! DRAFT) saves; (DROP!) forgets; (APPROVE-MOVED STANDING) returns #t to approve all the same, or the words to keep the draft with. Returns arrived, with #f or the draft kept for text that differs from what arrived, or held and the draft, whose note says why."
  (let ([kind (git-forge/drafts:draft-kind draft)]
        [body (git-forge/drafts:draft-body draft)]
        [attempt (git-forge/drafts:draft-attempt draft)])
    (define (with attempt note)
      (git-forge/drafts:make-draft (git-forge/drafts:draft-place draft) (git-forge/drafts:draft-number draft)
        kind body attempt note (git-forge/drafts:draft-head draft)))
    (define (hold attempt note)
      (let ([held (with attempt note)])
        (keep! held)
        (values 'held held)))
    (define (arrived sent)
      (if (same-text? body sent)
          (begin
            ;; A draft left behind is found again on the forge at its next
            ;; opening, and dropped then.
            (let-values ([(value failure) (%try drop!)])
              (when failure (report failure)))
            (values 'arrived #f))
          (let ([kept (with #f "The earlier text arrived. C-c C-c sends this one as another message.")])
            (keep! kept)
            (values 'arrived kept))))
    (define (may-have why)
      (string-append why ". It may have arrived; Tuna looks before the next send."))
    (define absent (string-append forge " does not have it. C-c C-c sends it again."))
    (let-values ([(standing failure) (%try (lambda () (look (and attempt (%of attempt "since")))))])
      (cond
        [failure
         (hold attempt (if attempt (may-have (%why failure)) (string-append (%why failure) "; nothing was sent")))]
        [(and attempt (%arrived? standing attempt kind)) (arrived (%of attempt "body"))]
        [(not post?) (hold attempt (if attempt absent (git-forge/drafts:draft-note draft)))]
        [(and (memq kind '(approve request-changes))
              (not (eq? (git-forge/model:topic-state (git-forge/model:standing-topic standing)) 'open)))
         (hold attempt (format "#~a is ~a; nothing was sent" (git-forge/drafts:draft-number draft)
                               (git-forge/model:topic-state (git-forge/model:standing-topic standing))))]
        [(let ([moved (and (eq? kind 'approve) commit
                           (not (equal? commit (git-forge/model:standing-head standing)))
                           (approve-moved standing))])
           (and (string? moved) moved))
         => (lambda (note) (hold attempt note))]
        [else
         (let ([sending (%attempt standing body commit)])
           ;; Kept first, so a Tuna that ends during the send looks for it.
           (keep! (with sending #f))
           (let-values ([(value failure) (%try (lambda () (send standing body commit)))])
             (cond
               [(not failure) (arrived body)]
               [(not (%unclear? failure)) (hold #f (%why failure))]
               [else
                (let-values ([(standing unseen) (%try (lambda () (look (%of sending "since"))))])
                  (cond
                    [unseen (hold sending (may-have (%why failure)))]
                    [(%arrived? standing sending kind) (arrived body)]
                    [else (hold sending absent)]))])))]))))
