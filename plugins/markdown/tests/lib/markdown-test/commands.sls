#!tuna
(plugin (markdown-test commands))
(import (tuna) (test-user) (test-runner) (buffers) (document) (views) (layout) (modes) (options) (minibuffer) (kill-ring) (keys) (hooks)
        (commands) (completion) (markdown) (markdown-test source))

(define (%index text c)
  (let loop ([i 0]) (cond [(fx= i (string-length text)) #f] [(char=? (string-ref text i) c) i] [else (loop (fx+ i 1))])))

(define (%without text i) (string-append (substring text 0 i) (substring text (fx+ i 1) (string-length text))))

(define show!
  (case-lambda
    [(text) (show! text #\|)]
    [(text point-mark) (%show! text point-mark #t '())]))

;; Setting the mode drops local options, so they are set after it.
(define (%show! text point-mark marked? options)
  (let* ([mark (and marked? (%index text #\^))] [shown (if mark (%without text mark) text)] [point (%index text point-mark)])
    (test-user:show! shown point-mark)
    (let* ([view (layout:selected-view)] [b (views:buffer view)])
      (modes:set-major-mode markdown:mode b)
      (for-each (lambda (o) (buffers:with-buffer b (options:set-local! (car o) (cdr o)))) options)
      (when mark
        (let ([doc (buffers:document b)])
          (views:set-cursor! (car (views:cursors view)) (views:point view)
            (document:position doc (if (< mark point) mark (- mark 1)) (document:unit characters)))))
      (markdown-test/source:settled b)
      (test-user:settle)
      b)))

(define (marked-text point-mark)
  (let* ([view (layout:selected-view)] [c (car (views:cursors view))] [doc (buffers:document (views:buffer view))]
         [p (views:cursor-point c)] [m (views:cursor-mark c)] [n (document:length doc)])
    (define (between s e) (buffers:text-between doc s e))
    (cond
      [(or (not m) (= m p)) (string-append (between 0 p) (string point-mark) (between p n))]
      [(< m p) (string-append (between 0 m) "^" (between m p) (string point-mark) (between p n))]
      [else (string-append (between 0 p) (string point-mark) (between p m) "^" (between m n))])))

(define %began 0)
(define %ended 0)

;; A command that waits for the outline may end batches after its key, and
;; one that asks waits for the answer the case gives next.
(define (%quiet?) (or (fx= %began %ended) (minibuffer:current-prompt)))

;; Each key waits for the parse of the text the last left, so a command
;; meets the parse as a user who types slower than the job does. RET at a
;; prompt with candidates takes the first, so exit-input submits the empty
;; input as markdown-mode's empty answer; a character answers a prompt
;; that reads one key by pressing it. A table's text marks point with
;; another character than |.
(define run
  (case-lambda
    [(text keys answers options) (run text keys answers options #\|)]
    [(text keys answers options point-mark) (%run text keys answers options point-mark #t)]))

;; A footnote's text holds ^, so these tests mark no region.
(define run-unmarked
  (case-lambda
    [(text keys answers options) (run-unmarked text keys answers options #\|)]
    [(text keys answers options point-mark) (%run text keys answers options point-mark #f)]))

;; A list command waits for the parse of the text it left before it
;; renumbers, so a key is done once the parse holds and a batch more
;; changes nothing.
(define (quiet b)
  (let loop ()
    (markdown-test/source:settled b)
    (let ([version (buffers:version b)])
      (test-user:settle)
      (unless (eqv? version (buffers:version b)) (loop)))))

;; A case starts after a command that killed nothing, so its first kill
;; joins no kill of the case before, as markdown-mode's start from an empty
;; kill ring.
(define (%run text keys answers options point-mark marked?)
  (commands:run keys:ignore)
  (let ([b (%show! text point-mark marked? options)] [kill (kill-ring:current)] [initials '()] [remaining answers] [report #f])
    (for-each
      (lambda (key)
        (let ([reports (test-runner:reports-during (lambda () (test-user:press! key) (test-runner:wait-until %quiet?)))])
          (when (pair? reports) (set! report (car (last-pair reports)))))
        (let answer ()
          (let ([p (minibuffer:current-prompt)])
            (when (and p (pair? remaining))
              (set! initials (cons (minibuffer:input p) initials))
              (let ([answer (car remaining)])
                (set! remaining (cdr remaining))
                (let ([reports (test-runner:reports-during
                                 (lambda ()
                                   (case answer
                                     [(keep) (test-user:press! "RET")]
                                     [(exit-input) (minibuffer:set-input! p "") (test-user:press! "M-RET")]
                                     [else (if (char? answer)
                                               (test-user:press! (string answer))
                                               (begin (minibuffer:set-input! p answer) (test-user:press! "RET")))])
                                   (test-runner:wait-until %quiet?)))])
                  (when (pair? reports) (set! report (car (last-pair reports))))))
              (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt)))))
              (answer))))
        (quiet b))
      (keys:sequence-keys keys))
    (list (marked-text point-mark) (reverse initials)
          (if (eq? kill (kill-ring:current)) 'none (kill-ring:text (kill-ring:current)))
          (and report (condition-message report)))))

(define (run-command text command args options point-mark)
  (commands:run keys:ignore)
  (let* ([b (%show! text point-mark #t options)]
         [reports (test-runner:reports-during
                    (lambda ()
                      (views:with-view (layout:selected-view) (apply keys:run-as-input (test-user:client) command args))
                      (test-user:settle)))])
    (quiet b)
    (list (marked-text point-mark) (and (pair? reports) (condition-message (car (last-pair reports)))))))

(hooks:add! commands:before-command (lambda (command) (set! %began (fx+ %began 1))))
(hooks:add! commands:after-command (lambda (command) (set! %ended (fx+ %ended 1))))
