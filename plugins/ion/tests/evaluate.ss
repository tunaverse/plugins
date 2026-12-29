#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (keys) (buffers) (document) (views) (layout) (commands) (files) (undo)
        (docs-at-point-display) (lsp) (ion) (ion-test server))

(options:set! lsp:send-changes-delay 0.05)

(define path (ion-test/server:in-project "demo.ion"))

(define uri (lsp:path->uri path))

(ion-test/server:write-file! (ion-test/server:in-project ".git/HEAD") "ref: refs/heads/main\n")

(ion-test/server:write-file! path "set x 21\n+ $x 1\nlist sum [1 2 3]\n")

(define b (ion-test/server:visit! path))

(ion-test/server:wait-for "textDocument/didOpen" 1)

(test-runner:wait-until (lambda () (let ([c (ion-test/server:ion-connection b)]) (and c (lsp:connection-capability c "codeLensProvider")))))

(define (view) (layout:selected-view))

(define (go! line column) (views:set-point! (view) (+ (document:line-start (buffers:document b) (+ line 1)) column)))

(define (set-text! text)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) text)
  (test-user:settle))

(define (evaluations) (length (ion-test/server:of-method "ion/evaluate")))

(define (run! keys command)
  (let ([before (evaluations)])
    (ion-test/server:press-until-ended! keys command)
    (test-runner:wait-until (lambda () (> (evaluations) before)))
    (ion-test/server:last-params "ion/evaluate")))

(define (position line character) `(("line" . ,line) ("character" . ,character)))

(define (document-id) `(("uri" . ,uri) ("version" . ,(buffers:version b))))

;; The line of each hint, from the buffer's layers.
(define (hint-lines)
  (let ([doc (buffers:document b)])
    (list-sort <
      (apply append
        (map (lambda (layer)
               (map (lambda (s) (document:line doc (car s)))
                    (filter (lambda (s) (let ([v (format "~s" (caddr s))]) (and (> (string-length v) 0) (memv #\⇒ (string->list v)))))
                            (buffers:spans layer 0 (document:length doc)))))
             (buffers:layers b))))))

(test "opening starts the local server with Ion's passive options, and nothing is evaluated on opening, typing or saving"
  (check-equal? '(("ionPassive" . #t) ("ionInteractive" . #t))
                (ion-test/server:ref (car (ion-test/server:of-method "initialize")) "params" "initializationOptions"))
  (check-equal? 1 (length (ion-test/server:of-method "initialize")))
  (go! 0 0)
  (test-user:type! "x")
  (test-user:press! "DEL")
  (ion-test/server:press-until-ended! "C-x C-s" files:save-buffer)
  (test-user:settle)
  (check-equal? 0 (evaluations)))

(test "C-c C-e evaluates the form at point at the buffer's version; its value shows at the end of its line and in the echo area, and the file is not edited"
  (go! 1 3)
  (ion-test/server:said!)
  (check-equal? `(("textDocument" ,@(document-id)) ("position" . ,(position 1 3))) (run! "C-c C-e" ion:evaluate-form))
  (ion-test/server:wait-to-say "+ $X 1")
  (check-equal? '((" ⇒ + $X 1" #f)) (ion-test/server:hints))
  (check-equal? '(2) (hint-lines))
  (check-equal? "set x 21\n+ $x 1\nlist sum [1 2 3]\n" (ion-test/server:text b)))

(test "C-c C-k evaluates the whole buffer, and evaluating again replaces each line's hint"
  (check-equal? `(("textDocument" ,@(document-id))) (run! "C-c C-k" ion:evaluate-buffer))
  (test-runner:wait-for-value '((" ⇒ SET X 21" #f) (" ⇒ + $X 1" #f) (" ⇒ LIST SUM [1 2 3]" #f)) ion-test/server:hints)
  (run! "C-c C-k" ion:evaluate-buffer)
  (ion-test/server:wait-to-say "LIST SUM [1 2 3]")
  (check-equal? '(1 2 3) (hint-lines)))

(test "editing a line removes its hint; an edit elsewhere, or a line break at a line's start or end, moves the others"
  (go! 1 0)
  (test-user:type! "y")
  (test-user:press! "DEL")
  (check-equal? '(1 3) (hint-lines))
  (go! 0 0)
  (test-user:press! "RET")
  (check-equal? '(2 4) (hint-lines))
  (go! 1 8)
  (test-user:press! "RET")
  (check-equal? '(2 5) (hint-lines))
  (test-user:press! "DEL")
  (check-equal? '(2 4) (hint-lines))
  (check-equal? '((" ⇒ SET X 21" #f) (" ⇒ LIST SUM [1 2 3]" #f)) (ion-test/server:hints))
  (set-text! "set x 21\n+ $x 1\nlist sum [1 2 3]\n"))

(test "C-c C-r evaluates the region by its range; C-c C-c the region, or the form at point without one"
  (views:set-mark! (view) #f)
  (check-equal? '((ion:evaluate-region "Select Ion code to evaluate"))
                (ion-test/server:reports-of (lambda () (ion-test/server:press-until-ended! "C-c C-r" ion:evaluate-region))))
  (go! 2 0)
  (views:set-mark! (view) 1)
  (let ([region `(("textDocument" ,@(document-id)) ("range" ("start" . ,(position 0 0)) ("end" . ,(position 2 0))))])
    (check-equal? region (run! "C-c C-r" ion:evaluate-region))
    (check-equal? region (run! "C-c C-c" ion:evaluate)))
  (views:set-mark! (view) #f)
  (go! 2 4)
  (check-equal? `(("textDocument" ,@(document-id)) ("position" . ,(position 2 4))) (run! "C-c C-c" ion:evaluate)))

(test "values of one line are joined, and a long or many-line value is shortened with the whole text as its tooltip"
  (set-text! "a; b\nlong\nmulti\n")
  (run! "C-c C-k" ion:evaluate-buffer)
  (test-runner:wait-for-value
    `((" ⇒ A; B" #f) (,(string-append " ⇒ " (make-string 59 #\x) "…") ,(make-string 200 #\x)) (" ⇒ first" "first\nsecond"))
    ion-test/server:hints))

(test "a failure shows the values before it and its message on its line, then is raised as the server's message"
  (set-text! "set x 1\nboom\nset y 2\n")
  (check-equal? '((ion:evaluate-buffer "boom: no such command"))
                (ion-test/server:reports-of (lambda () (ion-test/server:press-until-ended! "C-c C-k" ion:evaluate-buffer))))
  (check-equal? '((" ⇒ SET X 1" #f) (" ⇒ boom: no such command" #f)) (ion-test/server:hints)))

(test "C-u writes Ion's ;; => comments in place of the hints, the blank line after each kept, and evaluating again changes nothing; one undo takes them back"
  (set-text! "set x 21\n+ $x 1\n")
  (run! "C-c C-k" ion:evaluate-buffer)
  (test-runner:wait-for-value '((" ⇒ SET X 21" #f) (" ⇒ + $X 1" #f)) ion-test/server:hints)
  (run! "C-u C-c C-k" ion:evaluate-buffer)
  (test-user:settle)
  (check-equal? '() (ion-test/server:hints))
  (check-equal? "set x 21\n;; => SET X 21\n\n+ $x 1\n;; => + $X 1\n" (ion-test/server:text b))
  (let ([version (buffers:version b)])
    (run! "C-u C-c C-k" ion:evaluate-buffer)
    (test-user:settle)
    (check-equal? version (buffers:version b)))
  (ion-test/server:press-until-ended! "C-/" undo:undo)
  (check-equal? "set x 21\n+ $x 1\n" (ion-test/server:text b)))

(test "a comment replaces the one an earlier evaluation left, continued lines included, and keeps the line's indentation"
  (set-text! "    multi\n    ;; => OLD\n    ;;    older\nnext\n")
  (go! 0 6)
  (run! "C-u C-c C-e" ion:evaluate-form)
  (test-user:settle)
  (check-equal? "    multi\n    ;; => first\n    ;;    second\n\nnext\n" (ion-test/server:text b))
  (check-equal? '() (ion-test/server:hints)))

(test "with ion:comment-values? on, evaluating writes comments and C-u shows hints"
  (options:set! ion:comment-values? #t)
  (set-text! "set x 21\n")
  (run! "C-c C-k" ion:evaluate-buffer)
  (test-user:settle)
  (check-equal? "set x 21\n;; => SET X 21\n" (ion-test/server:text b))
  (set-text! "set x 21\n")
  (run! "C-u C-c C-k" ion:evaluate-buffer)
  (test-runner:wait-for-value '((" ⇒ SET X 21" #f)) ion-test/server:hints)
  (check-equal? "set x 21\n" (ion-test/server:text b))
  (options:set! ion:comment-values? #f))

(test "comments are not written when the buffer changed while the server evaluated"
  (set-text! "set x 21\nslow\n")
  (let ([before (evaluations)])
    (ion-test/server:start! "C-u C-c C-k")
    (test-runner:wait-until (lambda () (> (evaluations) before))))
  (go! 0 0)
  (test-user:type! "z")
  (check-equal? '((ion:evaluate-buffer "Ion evaluated an earlier version; the buffer was left unchanged"))
                (ion-test/server:reports-of
                  (lambda ()
                    (lsp:notify (ion-test/server:ion-connection b) "fake/release" '())
                    (ion-test/server:wait-for-end ion:evaluate-buffer))))
  (check-equal? "zset x 21\nslow\n" (ion-test/server:text b)))

(test "a lens click sends the lens's own version, and a lens the buffer has passed is refused by the server, as said"
;; Four lenses are drawn only once the server has answered for this text.
  (set-text! "set x 21\n+ $x 1\nset y 2\n")
  (test-runner:wait-until (lambda () (= 4 (length (test-user:elements (test-user:screen) "ui-button")))))
  (let ([version (buffers:version b)] [before (evaluations)])
    (test-user:click-element! (caddr (test-user:elements (test-user:screen) "ui-button")))
    (test-runner:wait-until (lambda () (> (evaluations) before)))
    (check-equal? `(("textDocument" ("uri" . ,uri) ("version" . ,version)) ("position" . ,(position 1 0)))
                  (ion-test/server:last-params "ion/evaluate"))
    (test-runner:wait-for-value '((" ⇒ + $X 1" #f)) ion-test/server:hints)
    (buffers:insert! b 1 "\n")
    (check-equal? '(ion "Document changed")
                  (guard (e [(error? e) (list (condition-who e) (condition-message e))])
                    (lsp:execute-command (ion-test/server:ion-connection b)
                      `(("command" . "ion.evaluateForm")
                        ("arguments" . ,(vector `(("textDocument" ("uri" . ,uri) ("version" . ,version)) ("position" . ,(position 1 0))))))))))
  (set-text! "set x 21\n+ $x 1\n"))

(test "C-c C-d shows in *Docs* what the server says of the thing at point: the binding, how it fits its argument, the signature, the argument table, examples and errors"
  (go! 1 0)
  (ion-test/server:press-until-ended! "C-c C-d" ion:describe)
  (test-runner:wait-until (lambda () (buffers:find "*Docs*")))
  (check-equal? `(("textDocument" ("uri" . ,uri)) ("position" . ,(position 1 0))) (ion-test/server:last-params "ion/describe"))
  (test-runner:wait-until
    (lambda ()
      (for-all (lambda (part) (ion-test/server:contains? (ion-test/server:text (buffers:find "*Docs*")) part))
               '("$x i64 · set at line 1" "Fits items, which takes [i64]." "list sum items:$numbers → i64"
                 "The sum of an i64 list." "items\n[i64]\nthe numbers to add" "list sum [1 2]\n=> 3" "list/empty\ninvalid")))))

(define (docs-text) (let ([d (buffers:find "*Docs*")]) (if d (ion-test/server:text d) "")))

(define (occurrences s part)
  (let loop ([i 0] [n 0])
    (cond
      [(> (+ i (string-length part)) (string-length s)) n]
      [else (loop (+ i 1) (if (string=? part (substring s i (+ i (string-length part)))) (+ n 1) n))])))

(test "the server's hover says nothing twice beside ion/describe, and lsp does not add it of its own"
  (check (not (ion-test/server:contains? (docs-text) "Words of the hover.")))
  (check-equal? 1 (occurrences (docs-text) "list sum items:$numbers → i64")))

(test "with hover among lsp:ignored-capabilities, C-c C-d asks no hover"
  (go! 1 0)
  (options:set! lsp:ignored-capabilities (lsp:capabilities hover))
  (let ([hovers (lambda () (length (ion-test/server:of-method "textDocument/hover")))]
        [described (lambda () (length (ion-test/server:of-method "ion/describe")))])
    (let ([before (hovers)] [asked (described)])
      (ion-test/server:press-until-ended! "C-c C-d" ion:describe)
      (test-runner:wait-until (lambda () (> (described) asked)))
      (test-user:settle)
      (check-equal? before (hovers))))
  (options:unset! lsp:ignored-capabilities))

(define (session-value) (let ([n (evaluations)]) (string-append "Current session value evaluation " (number->string n))))

(test "an evaluation asks the docs again at the same point, so *Docs* shows the value it just made; closed, it stays closed"
  (check (ion-test/server:contains? (docs-text) "Current session value"))
  (go! 1 0)
  (run! "C-c C-e" ion:evaluate-form)
  (test-runner:wait-until (lambda () (ion-test/server:contains? (docs-text) (session-value))))
  (let ([shown? (lambda () (exists (lambda (v) (eq? (views:buffer v) (buffers:find "*Docs*"))) (layout:views)))])
    (check (shown?))
    (test-user:press! "C-x 1")
    (check (not (shown?)))
    (run! "C-c C-e" ion:evaluate-form)
    (test-runner:wait-until (lambda () (ion-test/server:contains? (docs-text) (session-value))))
    (check (not (shown?)))))

(define (save!) (ion-test/server:press-until-ended! "C-x C-s" files:save-buffer))

(define (saved) (call-with-input-file path get-string-all))

(test "a save applies the server's willSaveWaitUntil, the edits C-c C-f makes, and formats no other way; a failing or silent server leaves the text"
  (set-text! "set  x   21\n")
  (let ([formatted (length (ion-test/server:of-method "textDocument/formatting"))])
    (save!)
    (check-equal? "set x 21\n" (saved))
    (check-equal? formatted (length (ion-test/server:of-method "textDocument/formatting"))))
  (set-text! "set  x   21\n")
  (ion-test/server:press-until-ended! "C-c C-f" lsp:format-buffer)
  (check-equal? "set x 21\n" (ion-test/server:text b))
  (check-equal? 2 (ion-test/server:ref (ion-test/server:last-params "textDocument/formatting") "options" "tabSize"))
  (ion-test/server:configure! '(format-fails . #t))
  (set-text! "set  y 2\n")
  (save!)
  (check-equal? "set  y 2\n" (saved))
  (ion-test/server:configure! '(format-hangs . #t))
  (set-text! "set  z 3\n")
  (save!)
  (check-equal? "set  z 3\n" (saved))
  (check (not (buffers:modified? b)))
  (ion-test/server:configure!))

(test "lsp:ignored-capabilities with save-edits saves an Ion buffer as it is"
  (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities save-edits)))
  (set-text! "set  w 4\n")
  (save!)
  (check-equal? "set  w 4\n" (saved))
  (buffers:with-buffer b (options:unset-local! lsp:ignored-capabilities)))
