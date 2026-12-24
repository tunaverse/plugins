#!tuna
(plugin git-file-tree-test)
(import (test-runner) (test-user) (processes) (files) (file-tree-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define write! git-test/repositories:write-file!)

;; Tuna's own commits need the repository's identity, as a test's home has
;; no git configuration.
(define (repository! name . files)
  (git! "" "init" "-q" "-b" "main" name)
  (git! name "config" "user.name" "Tuna")
  (git! name "config" "user.email" "tuna@example.org")
  (for-each (lambda (file) (write! (string-append name "/" file) (string-append file "\n"))) files)
  (git! name "add" ".")
  (git! name "commit" "-q" "--allow-empty" "-m" "base"))

(define (%only elements) (and (pair? elements) (car elements)))

(define (%mark row)
  (let ([name (car (test-user:elements row "file-tree-name"))] [letter (%only (test-user:elements row "file-tree-letter"))])
    (list (test-user:element-text (car (test-user:elements row "ui-tree-label")))
          (and letter (test-user:element-text letter))
          (test-user:element-attribute name "data-face")
          (and letter (test-user:element-attribute letter "data-face"))
          (test-user:element-attribute name "title"))))

(define (marks) (map %mark (test-user:elements (test-user:screen) "ui-tree-row")))

(define %letters
  '(("conflicted" . "!") ("modified" . "M") ("added" . "A") ("renamed" . "R") ("type changed" . "T") ("untracked" . "U") ("ignored" . "I")))

(define (%state-letter title)
  (let loop ([i (- (string-length title) 1)])
    (cond
      [(< i 0) #f]
      [(char=? (string-ref title i) #\•)
       (cond [(assoc (substring title (+ i 2) (string-length title)) %letters) => cdr] [else #f])]
      [else (loop (- i 1))])))

;; By the tooltip, since a folder's row shows no letter.
(define (lettered)
  (map (lambda (m) (let ([letter (%state-letter (list-ref m 4))]) (if letter (string-append (car m) " " letter) (car m)))) (marks)))

(define (wait-lettered expected)
  (test-runner:wait-for-value expected lettered)
  (file-tree-test:quiet!)
  (test-runner:wait-for-value expected lettered))

(define %runs '())

(define (%note-run next program arguments . more)
  (when (string=? program "git")
    (set! %runs (cons (cons (files:abbreviated-path (processes:options-directory (cadr more))) arguments) %runs)))
  (apply next program arguments more))

(define (runs command) (map car (filter (lambda (run) (member command (cdr run))) (reverse %runs))))

(define (forget-runs!) (set! %runs '()))

(advice-add! processes:run %note-run)
