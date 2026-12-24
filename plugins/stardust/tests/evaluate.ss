#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (keys) (buffers) (document) (views) (layout) (commands) (lsp) (stardust)
        (stardust-test server))

(options:set! lsp:send-changes-delay 0.05)

(define in-project stardust-test/server:in-project)

(define path (in-project "namespaces/live/demo.dust"))

(define uri (lsp:path->uri path))

(stardust-test/server:configure!
  '(values ("(double 2)" . "4") ("(double 7)" . "14") ("(def s 'é')" . "s") ("(defn double [x] (* 2 x))" . "double")))

(define port (stardust-test/server:listen!))

(stardust-test/server:write-file! path "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n")

(define b (stardust-test/server:visit! path))

(stardust:connect b (lsp:make-tcp-contact "127.0.0.1" port))

(stardust-test/server:wait-for "textDocument/didOpen" 1)

(test-runner:wait-until (lambda () (lsp:connection-capability (stardust-test/server:stardust-connection b) "executeCommandProvider")))

(define (view) (layout:selected-view))

(define (go! line column)
  (views:set-point! (view) (+ (document:line-start (buffers:document b) line) column)))

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (set-text! text) (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) text))

(define (sent) (length (stardust-test/server:commands-sent)))

(define (run! keys command)
  (let ([before (sent)])
    (stardust-test/server:press-until-ended! keys command)
    (test-runner:wait-until (lambda () (> (sent) before)))
    (stardust-test/server:last-command)))

(define (position line character) `(("line" . ,line) ("character" . ,character)))

(define (hints)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (test-user:screen) "lsp-inlay-hint")))

(test "C-c C-e sends the buffer's unsaved text, then evaluates the form before point with comment false; the value shows as a hint and in the echo area, and the file is not edited"
  (options:set! lsp:send-changes-delay 60)
  (buffers:insert! b (- (document:length (buffers:document b)) 1) "(double 7)\n")
  (go! 3 10)
  (stardust-test/server:said!)
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("position" . ,(position 2 10)) ("form" . "last") ("comment" . #f)))
                (run! "C-c C-e" stardust:evaluate-last-form))
  (options:set! lsp:send-changes-delay 0.05)
  (let ([methods (map (lambda (m) (stardust-test/server:ref m "method")) (stardust-test/server:received))])
    (check (< (length (member "workspace/executeCommand" methods)) (length (member "textDocument/didChange" methods)))))
  (check-equal? "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n"
                (stardust-test/server:ref (car (reverse (stardust-test/server:of-method "textDocument/didChange"))) "params" "contentChanges" 0 "text"))
  (stardust-test/server:wait-to-say "stardust: => 14")
  (test-runner:wait-until (lambda () (member " ⇒ 14" (hints))))
  (check-equal? "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n" (stardust-test/server:text b)))

(test "C-M-x evaluates the top-level form around point, its position counted in UTF-8 bytes"
  (go! 2 22)
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("position" . ,(position 1 23)) ("form" . "outermost")
                                             ("comment" . #f)))
                (run! "C-M-x" stardust:evaluate-top-level-form))
  (stardust-test/server:wait-to-say "stardust: => 4"))

(test "with C-u, an evaluate key asks the server to write the value after its form as a comment"
  (go! 3 10)
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("position" . ,(position 2 10)) ("form" . "last") ("comment" . #t)))
                (run! "C-u C-c C-e" stardust:evaluate-last-form))
  (test-runner:wait-for-value "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n; => 14\n"
    (lambda () (stardust-test/server:text b)))
  (set-text! "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n"))

(test "with stardust:comment-values? on, evaluating writes comments, C-u shows hints, and the server's commands gain comment true"
  (options:set! stardust:comment-values? #t)
  (go! 3 10)
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("position" . ,(position 2 10)) ("form" . "last") ("comment" . #f)))
                (run! "C-u C-c C-e" stardust:evaluate-last-form))
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("position" . ,(position 2 10)) ("form" . "last") ("comment" . #t)))
                (run! "C-c C-e" stardust:evaluate-last-form))
  (test-runner:wait-for-value "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n; => 14\n"
    (lambda () (stardust-test/server:text b)))
  (set-text! "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n")
  (let ([c (stardust-test/server:stardust-connection b)] [before (sent)])
    (lsp:execute-command c `(("command" . "stardust.forms.evaluate") ("arguments" . ,(vector `(("uri" . ,uri) ("position" . ,(position 2 0)))))))
    (test-runner:wait-until (lambda () (> (sent) before)))
    (check-equal? #t (stardust-test/server:ref (cadr (stardust-test/server:last-command)) "comment")))
  (test-runner:wait-for-value "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n; => 14\n"
    (lambda () (stardust-test/server:text b)))
  (set-text! "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n")
  (options:set! stardust:comment-values? #f))

(test "C-c C-r evaluates the region's forms by its range, and with no mark says there is no region"
  (views:set-mark! (view) #f)
  (check-equal? '((stardust:evaluate-region "The mark is not set now, so there is no region"))
                (reports-of (lambda () (stardust-test/server:press-until-ended! "C-c C-r" stardust:evaluate-region))))
  (go! 1 0)
  (views:set-mark! (view) (document:line-start (buffers:document b) 3))
  (check-equal? `("stardust.forms.evaluate" (("uri" . ,uri) ("range" ("start" . ,(position 0 0)) ("end" . ,(position 2 0)))
                                             ("comment" . #f)))
                (run! "C-c C-r" stardust:evaluate-region))
  (views:set-mark! (view) #f))

(test "C-c C-b evaluates the whole buffer with Evaluate All"
  (stardust-test/server:said!)
  (check-equal? `("stardust.forms.evaluateAll" (("uri" . ,uri) ("comment" . #f)))
                (run! "C-c C-b" stardust:evaluate-buffer))
  (stardust-test/server:wait-to-say "stardust: => 14"))

(test "the server's Evaluate lens, clicked, is sent with comment false and its own version and position"
  (test-runner:wait-until (lambda () (pair? (test-user:elements (test-user:screen) "ui-button"))))
  (let ([before (sent)]
        [version (let ([last (car (reverse (append (stardust-test/server:of-method "textDocument/didOpen")
                                                   (stardust-test/server:of-method "textDocument/didChange"))))])
                   (stardust-test/server:ref last "params" "textDocument" "version"))])
    (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
    (test-runner:wait-until (lambda () (> (sent) before)))
    (check-equal? "stardust.forms.evaluate" (car (stardust-test/server:last-command)))
    (check-equal? '(#f (("line" . 0) ("character" . 0)))
                  (list (stardust-test/server:ref (cadr (stardust-test/server:last-command)) "comment")
                        (stardust-test/server:ref (cadr (stardust-test/server:last-command)) "position")))
    (check-equal? version (stardust-test/server:ref (cadr (stardust-test/server:last-command)) "version"))))

(define base "(defn double [x] (* 2 x))\n(def s 'é') (double 2)\n(double 7)\n")

(define (after-form text) (string-append (substring text 0 (- (string-length text) 1)) "\n; => 14\n"))

(test "a server command run through lsp:execute-command keeps the comment it names, and gains comment false without one, also with C-u"
  (let* ([c (stardust-test/server:stardust-connection b)]
         [argument (lambda more `(("uri" . ,uri) ("position" . ,(position 2 0)) ,@more))]
         [run (lambda (a) (lsp:execute-command c `(("command" . "stardust.forms.evaluate") ("arguments" . ,(vector a)))))])
    (check-equal? base (stardust-test/server:text b))
    (run (argument '("comment" . #t)))
    (check-equal? (argument '("comment" . #t)) (cadr (stardust-test/server:last-command)))
    (test-runner:wait-for-value (after-form base) (lambda () (stardust-test/server:text b)))
    (set-text! base)
    (run (argument))
    (check-equal? (argument '("comment" . #f)) (cadr (stardust-test/server:last-command)))
    (parameterize ([commands:prefix-argument '(4)]) (run (argument)))
    (check-equal? (argument '("comment" . #f)) (cadr (stardust-test/server:last-command)))
    (test-user:settle)
    (check-equal? base (stardust-test/server:text b))))

(keys:bind! keys:global "C-c a" lsp:code-actions)

(define (code-action! title)
  (go! 3 0)
  (stardust-test/server:answer! "source" title)
  (let ([before (sent)])
    (stardust-test/server:press-until-ended! "C-u C-c a" lsp:code-actions)
    (test-runner:wait-until (lambda () (> (sent) before))))
  (check-equal? (list (list "Action kind: " #f)
                      '("Code action: " "Evaluate top-level form" "Evaluate All" "Evaluate into a comment" "Subscribe to query"))
                (stardust-test/server:asked!))
  (cadr (stardust-test/server:last-command)))

(test "C-u, which lsp:code-actions takes for an action kind, does not make the server's Evaluate code action write a comment"
  (check-equal? #f (stardust-test/server:ref (code-action! "Evaluate top-level form") "comment"))
  (test-user:settle)
  (check-equal? base (stardust-test/server:text b)))

(test "the server's Evaluate into a comment code action keeps its comment"
  (check-equal? #t (stardust-test/server:ref (code-action! "Evaluate into a comment") "comment"))
  (test-runner:wait-for-value (after-form base) (lambda () (stardust-test/server:text b)))
  (set-text! base))

(test "C-c C-l loads the namespace into this connection and says it is not published"
  (stardust-test/server:said!)
  (check-equal? `("stardust.namespaces.load" (("uri" . ,uri))) (run! "C-c C-l" stardust:load-namespace))
  (stardust-test/server:wait-to-say "Loaded live/demo as demo in this connection only; not published"))

(test "C-c C-s publishes the namespace and says every client sees it"
  (check-equal? `("stardust.namespaces.save" (("uri" . ,uri))) (run! "C-c C-s" stardust:publish))
  (stardust-test/server:wait-to-say "Published live/demo at revision 158 for every client"))

(test "after a conflict the server asks whether to save anyway, and its answer, not a failure, is what the user is told"
  (stardust-test/server:configure! '(conflict . #t))
  (stardust-test/server:said!)
  (stardust-test/server:answer! "Save anyway")
  (check-equal? '() (reports-of (lambda () (run! "C-c C-s" stardust:publish))))
  (check-equal? '(("stardust: Another client saved live/demo first (revision 225). " "Save anyway" "Reload from database"))
                (stardust-test/server:asked!))
  (stardust-test/server:wait-to-say "stardust: Saved live/demo at revision 292")
  (check (not (exists (lambda (m) (and (>= (string-length m) 9) (string=? "Published" (substring m 0 9)))) (stardust-test/server:said!)))))

(test "Reload from database replaces the buffer's text with the database's"
  (stardust-test/server:configure! '(conflict . #t) '(database-text . "(defn double [x] (+ x x))\n"))
  (stardust-test/server:answer! "Reload from database")
  (run! "C-c C-s" stardust:publish)
  (test-runner:wait-for-value "(defn double [x] (+ x x))\n" (lambda () (stardust-test/server:text b)))
  (stardust-test/server:configure! '(values ("(double 7)" . "14"))))

(test "stardust:reset-session clears the session"
  (stardust-test/server:said!)
  (buffers:with-buffer b (stardust:reset-session))
  (check-equal? `("stardust.sessions.reset" (("uri" . ,uri))) (stardust-test/server:last-command))
  (stardust-test/server:wait-to-say "stardust: The session is reset"))

(test "a DUST file outside namespaces/ is served, but the server's refusal of it says the endpoint does not serve the project"
  (let ([play (in-project "scratch/play.dust")])
    (stardust-test/server:write-file! play "(* 6 7)\n")
    (let ([p (stardust-test/server:visit! play)])
      (test-runner:wait-until (lambda () (stardust-test/server:stardust-connection p)))
      (views:set-point! (view) 7)
      (check-equal? `((stardust:evaluate-last-form
                        ,(format "The Stardust at 127.0.0.1:~a does not serve ~~/proj/; C-c M-c connects to another" port)))
                    (reports-of (lambda () (stardust-test/server:press-until-ended! "C-c C-e" stardust:evaluate-last-form)))))))
