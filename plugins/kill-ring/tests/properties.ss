#!tuna
(import (tuna) (test) (property) (test-user) (options) (kill-ring) (editing) (editing-test scene) (buffers-test edits))
(property-cases 300)
(define kill (list-of (string-of (element-of (string->list "ab ")) 0 2) 1 2))

(define (show!) (buffers-test/edits:killed-after-case (editing-test/scene:show! "" 1)))

(define (joined entry) (fold-left (lambda (a s) (string-append a "\n" s)) (car entry) (cdr entry)))

(test "pushed and joined kills, rotating and yank-pop give what a list of entries and a pointer give"
  (check-property ([most (integer-in 1 4)] [skip? boolean])
    (show!)
    (editing-test/scene:with-setting kill-ring:max 0 (lambda () (kill-ring:push! (list ""))))
    (options:set! kill-ring:max most)
    (options:set! kill-ring:skip-duplicates skip?)
    (after-case (lambda () (options:unset! kill-ring:max) (options:unset! kill-ring:skip-duplicates)))
    (let ([ring '()] [at 0])
      (define (push! entry)
        (unless (and skip? (pair? ring) (string=? (joined entry) (joined (car ring))))
          (set! ring (cons entry ring))
          (set! ring (list-head ring (min most (length ring)))))
        (set! at 0))
      (define (add! entry join)
        (if (and (pair? ring) (= (length entry) (length (car ring))))
            (begin (set! ring (cons (map join (car ring) entry) (cdr ring))) (set! at 0))
            (push! entry)))
      (define (rotate! n) (set! at (mod (+ at n) (length ring))))
      (do-steps 12
        [(push [entry kill]) (kill-ring:push! entry) (push! entry)]
        [(append [entry kill]) (kill-ring:append! entry) (add! entry string-append)]
        [(prepend [entry kill]) (kill-ring:prepend! entry) (add! entry (lambda (a b) (string-append b a)))]
        [(rotate [n (integer-in -3 3)]) (where (pair? ring)) (kill-ring:rotate! n) (rotate! n)]
        [(yank [pops (integer-in 0 3)]) (where (pair? ring))
         (show!)
         (test-user:press! "C-y")
         (do ([i 0 (+ i 1)]) ((= i pops)) (test-user:press! "M-y") (rotate! 1))
         (check-equal? (joined (list-ref ring at)) (editing-test/scene:text))]
        [always
         (check-equal? (map joined ring) (map kill-ring:text (kill-ring:entries)))
         (check-equal? (and (pair? ring) (joined (list-ref ring at)))
                       (and (kill-ring:current) (kill-ring:text (kill-ring:current))))]))))
