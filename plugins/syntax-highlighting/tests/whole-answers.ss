#!tuna
(import (tuna) (test) (test-runner) (buffers) (options) (syntax-highlighting) (syntax-highlighting-test)
        (syntax-highlighting-test marks))

(define faces-become syntax-highlighting-test/marks:faces-become)

(define (gates name) (string-append (getenv "HOME") "/gates/" name))

(mkdir (string-append (getenv "HOME") "/gates"))

(define (answered? b) (eqv? (syntax-highlighting:data-version b) (buffers:version b)))

(define (ranges-set b thunk)
  (let* ([layer (buffers:layer b syntax-highlighting:faces)] [seen '()]
         [note (lambda (next l start end . rest)
                 (when (eq? l layer) (set! seen (cons (list start end) seen)))
                 (apply next l start end rest))])
    (advice-add! buffers:set-spans! note)
    (thunk)
    (test-runner:wait-until (lambda () (answered? b)))
    (advice-remove! buffers:set-spans! note)
    (reverse seen)))

(define (marked name)
  (let ([b (syntax-highlighting-test:marked name "#aa #bb #cc\n" syntax-highlighting-test/marks:mode)])
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))
    (test-runner:wait-until (lambda () (answered? b)))
    b))

;; The text is #aa #bb #cc and a line break, at positions 1 to 13; a range
;; set from position 0 or to the end of the document is the job's whole
;; text at that end.

(test "an edit before every span moves them all: only the inserted text is set again"
  (let ([b (marked "shift")])
    (check-equal? '((0 2)) (ranges-set b (lambda () (buffers:insert! b 1 " "))))
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))))

(test "text inserted at a span's start goes before it, so the span moves and only the inserted text is set again"
  (let ([b (marked "at-start")])
    (check-equal? '((5 7)) (ranges-set b (lambda () (buffers:insert! b 5 "q "))))
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))))

(test "text inserted at a span's end stays outside it, so only the inserted text is set again"
  (let ([b (marked "at-end")])
    (check-equal? '((4 5)) (ranges-set b (lambda () (buffers:insert! b 4 " "))))
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))))

(test "a deletion that empties a span drops it, so an answer without that span sets nothing"
  (let ([b (marked "emptied")])
    (check-equal? '() (ranges-set b (lambda () (buffers:replace! b 5 9 ""))))
    (faces-become b '(("#aa" comment) ("#cc" comment)))))

(test "a deletion across two spans' edges cuts both, and the merged span's whole range is set again"
  (let ([b (marked "across")])
    (check-equal? '((0 5)) (ranges-set b (lambda () (buffers:replace! b 3 6 ""))))
    (faces-become b '(("#abb" comment) ("#cc" comment)))))

(define (gated name)
  (mkdir (gates name))
  (syntax-highlighting-test:marked name "#aa #bb #cc\n" syntax-highlighting-test/marks:gated))

(define (open-gate! b n)
  (call-with-output-file (string-append (gates (buffers:name b)) "/gate-" (number->string n)) (lambda (p) (void))))

(define (started! b n)
  (test-runner:wait-until (lambda () (file-exists? (string-append (gates (buffers:name b)) "/started-" (number->string n))))))

;; The job is held inside its second call while the edits queue, so the
;; third call's whole answer meets a record that holds all of them.
(test "a whole answer after several edits held together sets only the edited text, the spans moved by every edit"
  (let ([b (gated "held")])
    (open-gate! b 1)
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))
    (buffers:insert! b 13 "\n")
    (started! b 2)
    (buffers:insert! b 1 " ")
    (buffers:replace! b 6 10 "")
    (buffers:insert! b 5 " ")
    (let ([after-first (buffers:version b)])
      (open-gate! b 2)
      (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (- after-first 3))))
      (check-equal? '((0 6)) (ranges-set b (lambda () (open-gate! b 3)))))
    (faces-become b '(("#aa" comment) ("#cc" comment)))))

(test "a ranged answer after several edits to a whole answer meets the spans moved by every edit"
  (let ([b (gated "ranged")])
    (open-gate! b 1)
    (faces-become b '(("#aa" comment) ("#bb" comment) ("#cc" comment)))
    (buffers:insert! b 13 "\n")
    (started! b 2)
    (buffers:replace! b 5 9 "")
    (buffers:insert! b 2 "x")
    (buffers:with-buffer b (options:set-local! syntax-highlighting-test/marks:gated-range '(0 10)))
    (syntax-highlighting:update! b)
    (let ([after-first (buffers:version b)])
      (open-gate! b 2)
      (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (- after-first 2))))
      (check-equal? '((0 5)) (ranges-set b (lambda () (open-gate! b 3)))))
    (faces-become b '(("#xaa" comment) ("#cc" comment)))))
