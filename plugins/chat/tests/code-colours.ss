#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (languages) (chez-scheme) (python) (treesit) (treesit-test grammar) (syntax-highlighting) (diff-mode) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! e)

(define b (chat/conversation:buffer e))

(define (strings)
  (let ([doc (buffers:document b)])
    (filter values
      (map (lambda (s) (and (eq? 'string (cdr (assq 'face (caddr s)))) (buffers:text-between doc (car s) (cadr s))))
           (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length doc))))))

(define (says! text)
  (chat-test/fake-talks:talk-items-set! e (list (vector 0 'user "Why?") (vector 1 'reply text)))
  (chat-test/fake-talks:changed e)
  (test-user:settle))

(test "code in a reply is coloured as its language while the reply comes, and what has come keeps its colours"
  (says! "So:\n\n```scheme\n(f \"one\")\n")
  (test-runner:wait-until (lambda () (test-user:settle) (equal? '("\"one\"") (strings))) strings)
  (let loop ([rest (string->list "(g \"two\")\n```\n\nand **more** of it:\n\n- a\n- b\n")] [text "So:\n\n```scheme\n(f \"one\")\n"])
    (unless (null? rest)
      (let ([text (string-append text (string (car rest)))])
        (says! text)
        (check-equal? "\"one\"" (and (pair? (strings)) (car (strings))))
        (loop (cdr rest) text))))
  (test-runner:wait-until (lambda () (test-user:settle) (equal? '("\"one\"" "\"two\"") (strings))) strings))

(define blocks '("(f \"one\")\n" "(g\n (h \"two\"))\n" "(i \"three\")\n"))

(define all '("\"one\"" "\"two\"" "\"three\""))

(define (reply-in language)
  (apply string-append "So:\n\n"
    (map (lambda (code) (string-append "Words before it.\n\n```" language "\n" code "```\n\n")) blocks)))

(define (streams! text)
  (let loop ([n 0])
    (when (< n (string-length text))
      (let ([n (min (string-length text) (+ n 7))])
        (says! (substring text 0 n))
        (loop n)))))

(define (coloured?) (test-user:settle) (equal? all (strings)))

(test "every block of a reply that streams in is coloured, and an earlier reply taken back is no trouble"
  (says! "")
  (streams! (reply-in "scheme"))
  (test-runner:wait-until coloured? strings))

(define grammar (treesit:grammar-file python:python))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) grammar)

(define (nothing!)
  (says! "")
  (test-runner:wait-until (lambda () (test-user:settle) (null? (strings))) strings))

(test "blocks in a language whose grammar nothing has used yet are coloured, and those that come before their grammar is there, once it is"
  (nothing!)
  (streams! (reply-in "python"))
  (test-runner:wait-until coloured? strings)
  (nothing!)
  (rename-file grammar (string-append grammar ".away"))
  (syntax-highlighting:update!)
  (streams! (reply-in "python"))
  (test-user:settle)
  (check-equal? '() (strings))
  (rename-file (string-append grammar ".away") grammar)
  (syntax-highlighting:update!)
  (test-runner:wait-until coloured? strings))

(test "a prompt is no code, whatever is typed in it"
  (chat/conversation:set-prompt! e "```scheme\n(f \"three\")\n```")
  (test-user:settle)
  (check-equal? '("\"one\"" "\"two\"" "\"three\"") (strings)))

(define (diff-lines)
  (let ([doc (buffers:document b)])
    (filter values
      (map (lambda (s)
             (let ([face (cdr (assq 'face (caddr s)))])
               (and (memq face '(diff.plus diff.minus)) (cons (buffers:text-between doc (car s) (cadr s)) face))))
           (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length doc))))))

(define (diff-becomes expected)
  (test-runner:wait-until (lambda () (test-user:settle) (equal? expected (diff-lines))) diff-lines))

(test "a fenced diff in a reply is coloured while it streams in, and so is a piece with no header"
  (nothing!)
  (streams! "So:\n\n```diff\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n-old\n+new\n```\n")
  (diff-becomes '(("-old" . diff.minus) ("+new" . diff.plus)))
  (says! "So:\n\n```diff\n-gone\n")
  (diff-becomes '(("-gone" . diff.minus)))
  (says! "So:\n\n```diff\n-gone\n+come\n```\n")
  (diff-becomes '(("-gone" . diff.minus) ("+come" . diff.plus))))
