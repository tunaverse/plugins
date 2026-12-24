#!tuna
(plugin (mail-test screens))
(import (eval-test caught-reports) (buffers) (document) (views) (layout) (layout-split) (editing) (echo-area) (minibuffer) (command-picker) (test-runner) (test-user)
        (modes) (ui) (mail) (mail store) (mail view) (mail-test maildir))

(define (view) (layout:selected-view))

(define (shown) (views:buffer (view)))

(define (shown-name) (let ([b (shown)]) (and b (buffers:name b))))

(define (text-of b)
  (let ([d (buffers:document b)]) (buffers:text-between d 1 (fx- (document:length d) 1))))

(define (lines-of b) (mail-test/maildir:split-lines (text-of b)))

(define (lines) (lines-of (shown)))

(define (line-at-point)
  (let* ([d (buffers:document (shown))] [end (fx- (document:length d) 1)] [point (views:point (view))]
         [before (mail-test/maildir:split-lines (string-append (buffers:text-between d 1 point) "|"))]
         [after (mail-test/maildir:split-lines (string-append (buffers:text-between d point end) "\n"))]
         [start (car (last-pair before))])
    (string-append (substring start 0 (fx- (string-length start) 1)) (car after))))

(define (position-of b part)
  (let* ([d (buffers:document b)] [end (document:length d)] [n (string-length part)])
    (let loop ([p 1])
      (cond
        [(fx> (fx+ p n) end) (error 'mail-test/screens:position-of "no such text" part)]
        [(string=? part (buffers:text-between d p (fx+ p n))) p]
        [else (loop (fx+ p 1))]))))

(define (goto! part) (views:set-point! (view) (position-of (shown) part)))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (row part)
  (or (find (lambda (r) (mail-test/maildir:contains? (test-user:element-text r) part)) (elements "mail-row"))
      (error 'mail-test/screens:row "no such row" part)))

(define (row-text part class) (map test-user:element-text (test-user:elements (row part) class)))

(define (wait-until done?)
  (test-runner:wait-until done? (lambda () (format "~s: ~s, said ~s" (shown-name) (and (shown) (lines)) (echo-area:current-message))))
  (test-user:settle))

(define (press-until! keys done?)
  (test-user:press! keys)
  (wait-until done?))

(define (press-until-shown! keys name) (press-until! keys (lambda () (equal? name (shown-name)))))

(define (press-until-said! keys message)
  (echo-area:message! "")
  (press-until! keys (lambda () (equal? message (echo-area:current-message)))))

;; A command's raise is reported, which would fail the test file, and the
;; echo area shows it, after the question the keys answered.
(define (refused-by keys)
  (let ([said #f])
    (eval-test/caught-reports:during
      (lambda ()
        (echo-area:message! "")
        (press-until! keys
          (lambda () (let ([said (echo-area:current-message)]) (and said (not (mail-test/maildir:contains? said "(y or n) "))))))
        (set! said (echo-area:current-message))))
    said))

(define (date-at seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds) 0)])
    (format "~2,'0d ~a ~a ~2,'0d:~2,'0d:~2,'0d +0000" (date-day d)
      (vector-ref '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (fx- (date-month d) 1))
      (date-year d) (date-hour d) (date-minute d) (date-second d))))

(define (letter id sender subject seconds . more)
  (apply mail-test/maildir:simple-message id (format "~a <~a@example.net>" sender id) "jay@example.org" subject (date-at seconds) more))

(define (open-thread! subject)
  (goto! subject)
  (press-until! "RET" (lambda () (thread?))))

(define (thread?) (and (shown) (eq? (modes:major-mode (shown)) mail/view:mode)))

(define (message-texts)
  (map (lambda (s) (buffers:text-between (buffers:document (shown)) (fx+ (document:node-start s) 1) (fx- (document:node-end s) 1)))
       (ui:top-sections (shown))))

(define (heading-of section)
  (let ([text (buffers:text-between (buffers:document (shown)) (ui:section-heading-start section) (document:node-end section))])
    (car (mail-test/maildir:split-lines text))))

(define (headings) (map heading-of (ui:top-sections (shown))))

(define (heading-at-point)
  (let ([message (mail/view:message-at (view))])
    (and message
         (heading-of (find (lambda (s) (equal? (ui:section-value s) (mail/store:message-id message))) (ui:top-sections (shown)))))))

(define (open-messages)
  (map (lambda (s) (string->symbol (if (ui:section-hidden? (view) s) "folded" "open"))) (ui:top-sections (shown))))

(define (at-heading?)
  (exists (lambda (s) (eqv? (views:point (view)) (buffers:stop (shown) (ui:section-heading-start s)))) (ui:top-sections (shown))))
