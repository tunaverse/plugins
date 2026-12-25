#!tuna
(import (tuna) (test) (jobs) (buffers) (document) (syntax-highlighting) (outline) (markdown) (markdown-test source)
        (buffers-test edits))

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)
(define spans markdown-test/source:spans)

(define fragments
  '("---\ntitle: x\n---\n" "# Title #\n" "\nA *b* __c__ ~~d~~ `e` \\* [f](https://g.example \"h\") <https://i.example>  \nnext\n\n"
    "Setext\n------\n\n" "> quote *em*\n> > nested\n\n" "- [ ] box\n- [x] done\n  1. inner\n\n" "```scheme x\n(code)\n```\n\n"
    "    indented\n\n" "***\n\n" "| a | b |\n|---|---|\n| *c* | `d` |\n\n" "## End\n"))

(define pieces '("x" "*" "_" "`" "#" "> " "- " "[" "]" "(" ")" "\n" " " "---" "```" "[ ] " "\\" "  \n" "|"))

(define (layers b p)
  (map (lambda (layer) (spans (settled b) layer)) (list syntax-highlighting:faces markdown:source-links markdown:task-boxes)))

(define (outline-entries b p)
  (let ([found '()])
    (outline:walk (outline:get (settled b))
      (lambda (e ancestors)
        (set! found (cons (list (length ancestors) (outline:entry-name e) (outline:entry-start e) (outline:entry-end e)
                                (outline:entry-point e))
                          found))))
    (reverse found)))

;; A code block's faces come from a second job.
(test "after any edits, a buffer's faces, links, boxes and outline become those of a buffer holding its text afresh"
  (buffers-test/edits:check-buffer-edits fragments pieces (lambda (text) (markdown-buffer "edited.md" text))
    (list layers outline-entries) 20000))

;; The job runs again only for an edit or a new input; data must not
;; change the input, or each version would be read twice.
(test "data arriving sends the job no new input, so it reads each version once"
  (let* ([b (settled (markdown-buffer "once.md" "# One\n"))] [inputs 0]
         [count-inputs (lambda (next job message)
                         (when (and (pair? message) (eq? (car message) 'input)) (set! inputs (+ inputs 1)))
                         (next job message))])
    (advice-add! jobs:send! count-inputs)
    (for-each
      (lambda (heading)
        (let ([before (syntax-highlighting:data-version b)])
          (buffers:insert! b (- (document:length (buffers:document b)) 1) heading)
          (settled b)
          (check (> (syntax-highlighting:data-version b) before))))
      '("# Two\n" "## Three\n" "text\n"))
    (advice-remove! jobs:send! count-inputs)
    (check-equal? 0 inputs)
    (check-equal? '("One" "Two") (map outline:entry-name (outline:roots (outline:get b))))))
