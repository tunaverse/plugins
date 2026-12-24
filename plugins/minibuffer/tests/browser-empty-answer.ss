#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (editing) (ask) (minibuffer) (commands) (keys) (views-test settled))

(define page (test-browser:open (page-options [width 700] [height 600])))

(define (evaluate js) (views-test/settled:evaluate page js))

(commands:define-command (ask-name) "Reads a line." (ask:line "Name: "))
(keys:bind! keys:global "C-c l" ask-name)

(define (answer) (minibuffer:input (minibuffer:current-prompt)))

(define (typed-as s)
  (test-runner:wait-until (lambda () (equal? s (answer))) answer)
  (test-browser:wait-for-applied page))

;; Whether the page's own caret is in the answer, without which a phone
;; closes its keyboard.
(define (caret-in-answer?)
  (evaluate "(() => { const s = document.getSelection(); return document.activeElement.isContentEditable && s.anchorNode !== null && (s.anchorNode.nodeType === 3 ? s.anchorNode.parentElement : s.anchorNode).closest('.minibuffer-input') !== null })()"))

(define (insert! s) (test-browser:call (lambda () (cdp-call (page-session page) "Input.insertText" (list (cons "text" s))))))

(test "the caret is in an empty answer, as a prompt begins and after its text is deleted, and words go in it"
  (test-browser:press! page "C-c l")
  (test-runner:wait-until minibuffer:current-prompt)
  (typed-as "")
  (check (caret-in-answer?))
  (test-browser:type! page "a")
  (typed-as "a")
  (test-browser:press! page "DEL")
  (typed-as "")
  (check (caret-in-answer?))
  (insert! "dictated words")
  (typed-as "dictated words")
  (test-browser:press! page "C-a")
  (test-browser:press! page "C-k")
  (typed-as "")
  (check (caret-in-answer?)))
