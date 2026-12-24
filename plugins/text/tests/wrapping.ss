#!tuna
(import (tuna) (test) (modes) (text) (markdown) (chez-scheme) (auto-mode) (buffers) (files) (views) (hooks) (options))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (visit! name)
  (call-with-output-file (home-file name) (lambda (p) (put-string p "some words\n")) 'replace)
  (files:visit (home-file name)))

(define (wraps? b) (buffers:with-buffer b (views:wrap-lines)))

(options:set! views:wrap-lines #f)

(test "files named *.txt and *.text open in text:mode"
  (check-equal? '(text:mode text:mode) (map (lambda (name) (modes:major-mode (visit! name))) '("notes.txt" "notes.text"))))

(test "with views:wrap-lines #f globally, a text buffer, a .txt file and a Markdown file wrap, and a Scheme file does not"
  (let ([plain (buffers:make (buffers:free-name "plain") "words\n")])
    (modes:set-major-mode text:mode plain)
    (let ([txt (visit! "wrapped.txt")] [md (visit! "wrapped.md")] [scheme (visit! "code.ss")])
      (check-equal? '(markdown:mode chez-scheme:mode) (map modes:major-mode (list md scheme)))
      (check-equal? '(#t #t #t #f) (map wraps? (list plain txt md scheme))))))

(test "a value the user sets in the buffer beats text's"
  (let ([b (visit! "own.txt")])
    (call-as-owner '(repl) (lambda () (buffers:with-buffer b (options:set-local! views:wrap-lines #f))))
    (check-equal? #f (wraps? b))))

(test "a value a mode hook sets beats text's: the configuration's on text:mode-hook, and one on a derived mode's hook"
  (let ([no-wrap (lambda () (options:set-local! views:wrap-lines #f))])
    (call-as-owner '(init) (lambda () (hooks:add! text:mode-hook no-wrap)))
    (check-equal? #f (wraps? (visit! "configured.txt")))
    (call-as-owner '(init) (lambda () (hooks:remove! text:mode-hook no-wrap)))
    (hooks:add! markdown:mode-hook no-wrap)
    (check-equal? '(#t #f) (map wraps? (list (visit! "after.txt") (visit! "after.md"))))
    (hooks:remove! markdown:mode-hook no-wrap)))
