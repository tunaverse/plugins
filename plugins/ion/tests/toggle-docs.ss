#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (commands)
        (folding) (lsp) (ion) (ion-test server) (hooks) (jsonrpc))

(options:set! lsp:send-changes-delay 0.05)

(define-values (port live) (ion-test/server:listen!))

(define docs "set add {\n  'Adds two counts.'\n  both whole\n} {\n  sum\n}\nset twice {\n  'Doubles a count.'\n} {sum}\nset one {'One line.'} {sum}\n")

(define (project name)
  (let ([at (string-append (getenv "HOME") "/" name "/")])
    (ion-test/server:write-file! (string-append at ".git/HEAD") "ref: refs/heads/main\n")
    at))

(define proj (project "proj"))

(define other-proj (project "other"))

(define (write! folder name text)
  (ion-test/server:write-file! (string-append folder name) text)
  (string-append folder name))

(define a-path (write! proj "a.ion" docs))

(define b-path (write! proj "b.ion" docs))

(define other-path (write! other-proj "c.ion" docs))

(define (view) (layout:selected-view))

(define (served! b)
  (test-runner:wait-until
    (lambda ()
      (let ([c (ion-test/server:ion-connection b)]) (and c (lsp:connection-capability c "foldingRangeProvider"))))))

(define (show! b)
  (layout:switch-to-buffer b)
  (test-user:settle))

(define (open! path)
  (let ([b (ion-test/server:visit! path)])
    (served! b)
    b))

(define (by-start folds) (list-sort (lambda (x y) (< (views:fold-start x) (views:fold-start y))) folds))

(define (folded v)
  (let* ([b (views:buffer v)] [doc (buffers:document b)] [n (document:length doc)])
    (let loop ([p 0] [folds (by-start (views:folds v))] [acc '()])
      (if (null? folds)
          (apply string-append (reverse (cons (buffers:text-between doc p n) acc)))
          (let* ([f (car folds)] [before (buffers:text-between doc p (views:fold-start f))])
            (loop (views:fold-end f) (cdr folds) (cons* (string-append (or (views:fold-label f) "") "…") before acc)))))))

(define (labels v) (map views:fold-label (by-start (views:folds v))))

;; A view follows the choice once it is drawn.
(define (folds! v expected)
  (test-runner:wait-until (lambda () (test-user:screen) (equal? expected (labels v))))
  (test-user:settle))

(define both '("Adds two counts." "Doubles a count."))

(define (toggle!)
  (ion-test/server:press-until-ended! "C-c C-t" ion:toggle-docs)
  (test-user:settle))

(define (run! keys command)
  (ion-test/server:press-until-ended! keys command)
  (test-user:settle))

(define (position b needle)
  (let* ([text (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b)))] [n (string-length needle)])
    (+ 1 (let loop ([i 0]) (if (string=? needle (substring text i (+ i n))) i (loop (+ i 1))))) ))

(define a (open! a-path))

(define other (open! other-path))

(show! a)

(test "docs show by default"
  (check-equal? '() (labels (view))))

(test "docs folded before Ion first sees a buffer, as a view kept from an earlier Tuna holds them, show"
  (let ([b (files:visit (write! proj "kept.ion" docs))])
    ;; Folded before the view is first drawn.
    (layout:switch-to-buffer b)
    (views:fold! (view) (position b "\n  'Adds") (position b "} {\n  sum") "Adds two counts." (cons 'folding:block 'docs))
    (folds! (view) '()))
  (show! a))

(test "C-c C-t in a buffer no Ion server serves says why"
  (let ([loose (files:visit (write! proj "loose.txt" "x\n"))])
    (show! loose)
    (check-equal? '((ion:toggle-docs "No Ion server serves this buffer"))
      (ion-test/server:reports-of
        (lambda () (views:call-with-view (view) (lambda () (commands:run ion:toggle-docs)))))))
  (show! a))

(test "C-c C-t folds each block of docs of more than one line in the project's Ion buffers to its summary, and says so"
  (ion-test/server:said!)
  (toggle!)
  (check-equal? "set add {Adds two counts.…} {\n  sum\n}\nset twice {Doubles a count.…} {sum}\nset one {'One line.'} {sum}\n"
    (folded (view)))
  (check-equal? '("Docs are hidden in this project") (ion-test/server:said!))
  (show! other)
  (check-equal? '() (labels (view))))

(define b (begin (show! a) (open! b-path)))

(test "a buffer visited later follows"
  (folds! (view) both))

(test "a block the user opened stays open, also in a view split from its own, and through C-c M-c and C-c C-q"
  (show! a)
  (views:set-point! (view) (position a "Adds"))
  (test-user:settle)
  (check-equal? '("Doubles a count.") (labels (view)))
  (views:set-point! (view) 1)
  (test-user:press! "C-x 2")
  (test-user:settle)
  (check-equal? '(("Doubles a count.") ("Doubles a count.")) (map (lambda (v) (labels v)) (views:showing a)))
  (test-user:press! "C-x 1")
  (test-user:settle)
  (ion-test/server:answer! (number->string port))
  (run! "C-c M-c" ion:connect)
  (served! a)
  (folds! (view) '("Doubles a count."))
  (check (lsp:tcp-contact? (lsp:connection-contact (ion-test/server:ion-connection a))))
  (run! "C-c C-q" ion:disconnect)
  (served! a)
  (folds! (view) '("Doubles a count."))
  (show! b)
  (check-equal? both (labels (view))))

(test "a file visited while connected to ion live follows too"
  (ion-test/server:answer! (number->string port))
  (show! a)
  (run! "C-c M-c" ion:connect)
  (served! a)
  (let ([late (open! (write! proj "late.ion" docs))])
    (show! late)
    (folds! (view) both)
    (run! "C-c C-q" ion:disconnect)))

(test "a block holding point as a file is first shown stays open"
  (let ([late (files:visit (write! proj "jumped.ion" docs))])
    (layout:switch-to-buffer late)
    (views:set-point! (view) (position late "both"))
    (folds! (view) '("Doubles a count."))
    (check-equal? (position late "both") (views:point (view)))))

(test "typing, evaluating, saving, which formats, and undo keep docs hidden"
  (show! b)
  (served! b)
  (views:set-point! (view) (position b "sum"))
  (test-user:type! "  ")
  (test-user:settle)
  (check-equal? both (labels (view)))
  (run! "C-c C-k" ion:evaluate-buffer)
  (check-equal? both (labels (view)))
  (ion-test/server:press-until-ended! "C-x C-s" files:save-buffer)
  (test-user:settle)
  (check (not (buffers:modified? b)))
  (check-equal? "set add {Adds two counts.…} {\nsum\n}\nset twice {Doubles a count.…} {sum}\nset one {'One line.'} {sum}\n"
    (folded (view)))
  (test-user:press! "C-/")
  (test-user:settle)
  (check-equal? both (labels (view))))

(test "C-c C-t again shows them, and a view that turns back to a buffer hidden before shows its docs"
  (show! b)
  (ion-test/server:said!)
  (show! a)
  (show! b)
  (toggle!)
  (check-equal? '() (labels (view)))
  (check-equal? '("Docs are shown in this project") (ion-test/server:said!))
  (show! a)
  (folds! (view) '()))

(test "a block the user opened is hidden again once docs are shown and hidden again"
  (show! a)
  (toggle!)
  (folds! (view) both))

(test "a text the server cannot read keeps its folds, and hides its docs once it can"
  (let ([broken (open! (write! proj "broken.ion" (string-append "!!\n" docs)))])
    (show! broken)
    (test-user:settle)
    (check-equal? '() (labels (view)))
    (ion-test/server:said!)
    (toggle!)
    (toggle!)
    (check-equal? '("Docs are shown in this project"
                    "Docs are hidden in this project; they fold here once Ion can read this file")
      (ion-test/server:said!))
    (buffers:replace! broken 1 3 "")
    (folds! (view) both)))

(define (split! b)
  (show! b)
  (test-user:press! "C-x 1")
  (test-user:press! "C-x 3")
  (test-user:settle)
  (values (view) (find (lambda (v) (not (eq? v (view)))) (views:showing b))))

(define (unsplit!)
  (test-user:press! "C-x 1")
  (test-user:settle))

(define (replace-needle! b needle text)
  (let ([at (position b needle)])
    (buffers:replace! b at (+ at (string-length needle)) text)
    (test-user:settle)))

(define (shown!)
  (ion-test/server:said!)
  (toggle!)
  (unless (member "Docs are shown in this project" (ion-test/server:said!)) (toggle!)))

(define (hidden!)
  (show! a)
  (shown!)
  (toggle!)
  (folds! (view) both))

(test "an edit in the view where a block is open changes the label and range another view hides it by"
  (hidden!)
  (let ([b (open! (write! proj "split.ion" docs))])
    (let-values ([(left right) (split! b)])
      (folds! right both)
      (views:set-point! left (position b "Adds"))
      (test-user:settle)
      (replace-needle! b "Adds two counts." "Short.")
      (folds! right '("Short." "Doubles a count."))
      (check-equal? "set add {Short.…} {\n  sum\n}\nset twice {Doubles a count.…} {sum}\nset one {'One line.'} {sum}\n"
        (folded right)))
    (unsplit!)))

(test "a fold whose docs a revert takes away opens"
  (hidden!)
  (let* ([path (write! proj "reverted.ion" docs)] [b (open! path)])
    (show! b)
    (folds! (view) both)
    (ion-test/server:write-file! path "set add {\n  fs remove 'x'\n} {\n  sum\n}\nset twice {\n  'Doubles a count.'\n} {sum}\n")
    (files:revert-changed-buffers (lambda (x) (eq? x b)))
    (test-user:settle)
    (folds! (view) '("Doubles a count."))
    (check-equal? "set add {\n  fs remove 'x'\n} {\n  sum\n}\nset twice {Doubles a count.…} {sum}\n" (folded (view)))))

(test "a fold an edit reaches opens while the server cannot read the text, and is hidden again once it can"
  (hidden!)
  (let ([b (open! (write! proj "unread.ion" docs))])
    (let-values ([(left right) (split! b)])
      (folds! right both)
      (replace-needle! b "both whole" "both !!")
      (folds! right '("Doubles a count."))
      (replace-needle! b "both !!" "both whole")
      (folds! right both))
    (unsplit!)))

(test "two views of a buffer whose docs were folded before Ion first saw it both show them, as views kept from an earlier Tuna"
  (show! a)
  (shown!)
  (let-values ([(left right) (split! a)])
    (let ([kept (files:visit (write! proj "kept-split.ion" docs))])
      (views:set-buffer! left kept)
      (views:set-buffer! right kept)
      (for-each (lambda (v)
                  (views:fold! v (position kept "\n  'Adds") (position kept "} {\n  sum") "Adds two counts."
                               (cons 'folding:block 'docs)))
        (list left right))
      (folds! left '())
      (folds! right '())))
  (unsplit!))

(test "one C-c C-t hides the docs of every Ion buffer on screen"
  (show! a)
  (shown!)
  (let ([beside (open! (write! proj "beside.ion" docs))])
    (let-values ([(left right) (split! a)])
      (views:set-buffer! right beside)
      (test-user:settle)
      (ion-test/server:press-until-ended! "C-c C-t" ion:toggle-docs)
      (check-equal? (list both both) (list (labels left) (labels right)))))
  (unsplit!))

(define (asked-ranges) (length (ion-test/server:of-method "textDocument/foldingRange")))

(define (holding thunk)
  (ion-test/server:configure! '(fold-holds . #t))
  (thunk)
  (ion-test/server:configure!))

(define toggles 0)

(hooks:add! commands:after-command (lambda (command) (when (eq? command ion:toggle-docs) (set! toggles (+ toggles 1)))))

(test "docs shown again while the server has not answered a hide stay shown"
  (show! a)
  (shown!)
  (holding
    (lambda ()
      (ion-test/server:said!)
      (set! toggles 0)
      (let ([before (asked-ranges)])
        (ion-test/server:start! "C-c C-t")
        (test-runner:wait-until (lambda () (> (asked-ranges) before))))
      (printf "4 asked ~s\n" toggles)
      (ion-test/server:press-until-ended! "C-c C-t" ion:toggle-docs)
      (printf "5 ~s\n" toggles)
      (lsp:notify (ion-test/server:ion-connection a) "fake/release" '())
      (test-runner:wait-until (lambda () (= toggles 2)))))
  (test-user:settle)
  (check-equal? '() (labels (view)))
  (check-equal? '("Docs are shown in this project" "Docs are shown in this project") (ion-test/server:said!)))

(test "a server that does not answer C-c C-t is reported, and the docs fold once it answers"
  (show! a)
  (shown!)
  (options:set! jsonrpc:request-timeout 0.2)
  (holding
    (lambda ()
      (ion-test/server:said!)
      (test-runner:reports-during (lambda () (toggle!)))
      (check (member "Docs are hidden in this project; Ion did not answer, so they fold as it does"
                     (ion-test/server:said!)))))
  (options:unset! jsonrpc:request-timeout)
  (buffers:replace! a 1 1 " ")
  (folds! (view) both))
