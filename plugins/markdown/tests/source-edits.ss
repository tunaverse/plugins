#!tuna
(import (tuna) (test) (test-runner) (jobs) (buffers) (document) (syntax-highlighting) (outline) (markdown) (markdown-test source))

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)
(define spans markdown-test/source:spans)

(define text
  (string-append
    "---\ntitle: x\n---\n# Title #\n\nA *b* __c__ ~~d~~ `e` \\* [f](https://g.example \"h\") <https://i.example>  \nnext\n\n"
    "Setext\n------\n\n> quote *em*\n> > nested\n\n- [ ] box\n- [x] done\n  1. inner\n\n```scheme x\n(code)\n```\n\n"
    "    indented\n\n***\n\n| a | b |\n|---|---|\n| *c* | `d` |\n\n## End\n"))

(define pieces '#("*" "_" "`" "#" "> " "- " "[" "]" "(" ")" "\n" " " "x" "---" "```" "[ ] " "\\" "  \n" "|"))

(define (layers b) (map (lambda (layer) (spans b layer)) (list syntax-highlighting:faces markdown:source-links markdown:task-boxes)))

(define (outline-entries b)
  (let ([found '()])
    (outline:walk (outline:get b)
      (lambda (e ancestors)
        (set! found (cons (list (length ancestors) (outline:entry-name e) (outline:entry-start e) (outline:entry-end e)
                                (outline:entry-point e))
                          found))))
    (reverse found)))

(define (same-as-fresh! b)
  (let ([fresh (markdown-buffer "fresh.md" (document:text (buffers:document b)))])
    (test-runner:wait-until
      (lambda ()
        (and (eqv? (syntax-highlighting:data-version b) (buffers:version b))
             (eqv? (syntax-highlighting:data-version fresh) (buffers:version fresh))
             (equal? (layers fresh) (layers b))))
      (lambda () (list (document:text (buffers:document b)) (layers fresh) (layers b))))
    (check-equal? (outline-entries fresh) (outline-entries b))
    (buffers:kill! fresh)))

(define (random-from seed)
  (lambda (n)
    (set! seed (fxmod (fx+ (fx* seed 1103) 12345) 65536))
    (fxmod seed n)))

(define (random-edits count seed)
  (let ([b (settled (markdown-buffer "edited.md" text))] [random! (random-from seed)])
    (do ([i 0 (fx+ i 1)]) ((fx= i count))
      (let* ([n (document:length (buffers:document b))]
             [p (fx+ 1 (random! (fx- n 2)))])
        (if (and (fx< p (fx- n 3)) (fx= (random! 3) 0))
            (buffers:replace! b p (fx+ p 1 (random! 2)) "")
            (buffers:insert! b p (vector-ref pieces (random! (vector-length pieces)))))
        (same-as-fresh! b)))))

;; Edits made in one batch reach the job while it reads the first of them,
;; so its next answer meets a record that several edits have moved.
(define (random-edit-batches rounds per-round seed)
  (let ([b (settled (markdown-buffer "batched.md" (apply string-append (make-list 20 text))))] [random! (random-from seed)])
    (do ([round 0 (fx+ round 1)]) ((fx= round rounds))
      (do ([i 0 (fx+ i 1)]) ((fx= i per-round))
        (let* ([n (document:length (buffers:document b))]
               [p (fx+ 1 (random! (fx- n 2)))])
          (case (random! 3)
            [(0) (when (fx< p (fx- n 3)) (buffers:replace! b p (fx+ p 1 (random! 2)) ""))]
            [(1) (buffers:insert! b p (vector-ref pieces (random! (vector-length pieces))))]
            [else (buffers:insert! b p (apply string-append (map (lambda (k) (vector-ref pieces (random! (vector-length pieces)))) (iota 4))))])))
      (same-as-fresh! b))))

(test "after random edits made together in one batch, an edited buffer's faces, links, boxes and outline become those of a buffer holding its text afresh"
  (random-edit-batches 12 8 11))

(test "after each random edit, an edited buffer's faces, links, boxes and outline become those of a buffer holding its text afresh"
  (random-edits 80 7))

(test "and from another seed"
  (random-edits 80 23))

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
