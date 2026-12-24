#!tuna
(import (tuna) (test) (test-runner) (test-user) (eval-test caught-reports) (options) (ask) (files) (file-operations) (views) (buffers) (document) (layout)
        (layout-split) (dired) (dired-test))

(define (abbreviated path) (files:abbreviated-path path))

(define started #f)

(define (answer! name)
  (options:set! ask:file-name-reader
    (lambda (question folder . initial) (set! started (cons* question (abbreviated folder) initial)) (or name (string-append folder (car initial))))))

(define (headers)
  (let ([p (open-string-input-port (document:text (buffers:document (buffers:find "*Diff*"))))])
    (let* ([old (get-line p)] [new (get-line p)] [name (lambda (line) (abbreviated (substring line 4 (string-length line))))]) (list (name old) (name new)))))

(define (compared name)
  (dired-test:goto! name)
  (let ([old (buffers:find "*Diff*")])
    (when old (buffers:kill! old)))
  (test-user:press! "=")
  (test-runner:wait-until (lambda () (buffers:find "*Diff*")))
  (test-user:settle)
  (list started (headers)))

(for-each (lambda (file) (dired-test:touch! (string-append "d/" file) file "\n")) '("a.txt" "a.txt~" "b.txt" "c.txt" "sub/b.txt" "gone.txt~"))

(define b (dired:visit (dired-test:home-path "d")))
(define v (dired-test:view))
(layout:switch-to-buffer b)

(test "= asks for the file to compare the one at point with, in its folder; the file asked for is the old one, the file at point the new"
  (answer! "c.txt")
  (check-equal? '(("Diff b.txt with: " "~/d/") ("~/d/c.txt" "~/d/b.txt")) (compared "b.txt"))
  (check-equal? (list v b) (list (dired-test:view) (views:buffer v))))

(test "a file's latest backup is filled in, and a backup's original, and the backup is the old file either way; an original that is gone is not"
  (answer! #f)
  (check-equal? '(("Diff a.txt with: " "~/d/" "a.txt~") ("~/d/a.txt~" "~/d/a.txt")) (compared "a.txt"))
  (check-equal? '(("Diff a.txt~ with: " "~/d/" "a.txt") ("~/d/a.txt~" "~/d/a.txt")) (compared "a.txt~"))
  (answer! "c.txt")
  (check-equal? '("Diff gone.txt~ with: " "~/d/") (car (compared "gone.txt~"))))

(test "the file at the mark is filled in, before a backup, unless it is the file at point"
  (dired-test:goto! "c.txt")
  (test-user:press! "C-SPC")
  (answer! #f)
  (check-equal? '(("Diff a.txt with: " "~/d/" "c.txt") ("~/d/c.txt" "~/d/a.txt")) (compared "a.txt"))
  (dired-test:goto! "a.txt")
  (test-user:press! "C-SPC")
  (answer! "c.txt")
  (check-equal? '("Diff a.txt with: " "~/d/") (car (compared "a.txt")))
  (views:set-mark! v #f))

(test "a folder given stands for its file of the same name, and with target-in-other-view? the question starts in the other listing"
  (let ([other (layout-split:split-view! v (layout-split:direction row))])
    (views:set-buffer! other (dired:visit (dired-test:home-path "d/sub")))
    (options:set! file-operations:target-in-other-view? #t)
    (answer! "~/d/sub/")
    (check-equal? '(("Diff b.txt with: " "~/d/sub/") ("~/d/sub/b.txt" "~/d/b.txt")) (compared "b.txt"))
    (options:unset! file-operations:target-in-other-view?)))

(test "a file is not compared to itself, nor . to anything"
  (answer! "b.txt")
  (dired-test:goto! "b.txt")
  (check-equal? '("Cannot compare b.txt to itself" 1) (dired-test:refused "="))
  (dired-test:goto! ".")
  (check-equal? '("Cannot operate on . or .." 1) (dired-test:refused "=")))
