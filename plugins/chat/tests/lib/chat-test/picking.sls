#!tuna
(plugin (chat-test picking))
(import (completion) (completion-list) (minibuffer) (views) (layout) (test-runner) (test-user) (chat-test))

(define (session) (views:call-with-view (layout:selected-view) completion:current-session))

(define (settled) (test-runner:wait-until (lambda () (let ([s (session)]) (and s (not (completion:session-busy? s)))))))

(define (%matches s)
  (let ([ms (completion:session-matches s)])
    (map (lambda (k) (completion:matches-ref ms k)) (iota (completion:matches-count ms)))))

(define (%of-each of) (settled) (let ([s (session)]) (map (lambda (m) (of s m)) (%matches s))))

(define (texts) (%of-each completion:text))

;; Each match's text and its annotations, those with nothing to say left
;; out.
(define (rows)
  (%of-each (lambda (s m) (cons (completion:text s m) (remp (lambda (part) (string=? "" (cdr part))) (completion:annotation s m))))))

(define (titles) (%of-each completion:title))

(define (input) (minibuffer:input (minibuffer:current-prompt)))

(define (pick! typed)
  (settled)
  (test-user:type! typed)
  (settled)
  (test-user:press! "RET")
  (test-user:settle))
