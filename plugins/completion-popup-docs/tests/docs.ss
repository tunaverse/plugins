#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (timers) (buffers) (document) (views) (layout) (editing)
        (completion) (completion-popup) (completion-popup-docs) (completion-list) (echo-area) (completion-test sessions) (minibuffer-test reading))

(define (session) (completion-test/sessions:session))

(define (selected) (completion-test/sessions:selected-text (session)))

(define asked '())
(define cancelled '())

(define (answer-of word)
  (case word
    [("alpha") "The first letter.\nIts second line."]
    [("almond") '(markdown . "A **nut**, see [shells](https://example.com/shells).")]
    [("alpine") #f]
    [("alphabet") "  \n\n"]
    [("apple") '(markdown . "")]
    [else (assertion-violation 'test "no such word" word)]))

(define (documentation word)
  (set! asked (cons word asked))
  (answer-of word))

;; Never answers, so a test sees what a move does to an ask under way.
(define (never-answering word)
  (set! asked (cons word asked))
  (guard (c [(cancelled? c) (set! cancelled (cons word cancelled)) (raise c)])
    (timers:sleep 1000)
    (answer-of word)))

(define (word-region proc)
  (lambda ()
    (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)] [s (editing:forward-word-position b p -1)])
      (and (< s p) (= (editing:forward-word-position b s 1) p)
           (completion:region s p
             (list (if proc
                       (completion:source (candidates '#("alpha" "almond" "alpine" "alphabet" "apple")) (documentation proc))
                       (completion:source (candidates '#("alpha" "almond" "alpine" "alphabet" "apple"))))))))))

(define (with-words proc thunk)
  (let ([entry (word-region proc)])
    (set! asked '())
    (set! cancelled '())
    (hooks:add! completion:find-region entry)
    (thunk)
    (when (session) (test-user:press! "C-g"))
    (hooks:remove! completion:find-region entry)))

(define (panels) (test-user:elements (test-user:screen) "completion-popup-docs"))

(define (panel-text) (let ([ps (panels)]) (and (pair? ps) (test-user:element-text (car ps)))))

(define (shown!) (test-runner:wait-until (lambda () (pair? (panels)))))

(define (string-contains? s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

(define (wait-asked word)
  (test-runner:wait-until (lambda () (and (pair? asked) (equal? (car asked) word)))))

(define (start! word-start)
  (test-user:show! word-start)
  (test-user:press! "C-M-i"))

(options:set! completion-popup-docs:delay 0.01)

(test "no documentation is asked while no suggestion is selected, and the selected one's shows beside the popup once the selection has rested, going with the popup"
  (options:set! completion-popup-docs:delay 1000)
  (with-words documentation
    (lambda ()
      (start! "al|")
      (check-equal? '(() #f) (list asked (panel-text)))
      (test-user:press! "M-n")
      (check-equal? '(() #f) (list asked (panel-text)))
      (options:set! completion-popup-docs:delay 0.01)
      (test-user:press! "M-n M-p")
      (shown!)
      (check-equal? '(("alpha") #t) (list asked (string-contains? (panel-text) "Its second line.")))
      (test-user:press! "C-g")
      (check-equal? '() (panels)))))

(test "Markdown documentation is drawn as rich text, its links as rich-text's links"
  (with-words documentation
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n M-n")
      (wait-asked "almond")
      (shown!)
      (check-equal? #f (string-contains? (panel-text) "**"))
      (check-equal? '(("nut") ("shells"))
        (let ([panel (car (panels))])
          (list (map test-user:element-text (test-user:elements panel "rich-text-strong"))
                (map test-user:element-text (test-user:elements panel "ui-link"))))))))

(test "a suggestion whose source answers nothing, a blank text or Markdown with no blocks shows no box"
  (with-words documentation
    (lambda ()
      (start! "a|")
      (test-user:press! "M-n")
      (wait-asked "alpha")
      (shown!)
      (for-each (lambda (word shown?)
                  (test-user:press! "M-n")
                  (wait-asked word)
                  (test-user:settle)
                  (check-equal? (list word shown?) (list (selected) (pair? (panels)))))
                '("apple" "almond" "alpine" "alphabet") '(#f #t #f #f)))))

(test "a source with no documentation clause shows no box"
  (with-words #f
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n")
      (timers:sleep 0.2)
      (test-user:settle)
      (check-equal? '() (panels)))))

(test "moving to another suggestion cancels the ask under way, and only the selected one is asked about"
  (with-words never-answering
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n")
      (test-runner:wait-until (lambda () (pair? asked)))
      (test-user:press! "M-n")
      (test-runner:wait-until (lambda () (= (length asked) 2)))
      (test-runner:wait-until (lambda () (pair? cancelled)))
      (check-equal? '(("almond" "alpha") ("alpha")) (list asked cancelled))
      (test-user:press! "C-g")
      (test-runner:wait-until (lambda () (= (length cancelled) 2)))
      (check-equal? '("almond" "alpha") cancelled))))

(test "M-t hides the documentation for the rest of the session and shows it at once again, and the next session starts from completion-popup-docs:shown?"
  (with-words documentation
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n")
      (shown!)
      (test-user:press! "M-t")
      (check-equal? '() (panels))
      (test-user:press! "M-n M-p")
      (timers:sleep 0.2)
      (test-user:settle)
      (check-equal? '(() ("alpha")) (list (panels) asked))
      (options:set! completion-popup-docs:delay 1000)
      (test-user:press! "M-t")
      (shown!)
      (check-equal? "al|" (test-user:text))
      (options:set! completion-popup-docs:delay 0.01)
      (test-user:press! "M-t C-g")
      (start! "al|")
      (test-user:press! "M-n")
      (shown!))))

(test "with completion-popup-docs:shown? off nothing is asked until M-t, which says so where there is nothing to show"
  (options:set! completion-popup-docs:shown? #f)
  (with-words documentation
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n")
      (timers:sleep 0.2)
      (test-user:settle)
      (check-equal? '(() ()) (list asked (panels)))
      (test-user:press! "M-t")
      (shown!)
      (test-user:press! "M-n M-n")
      (test-runner:wait-until (lambda () (null? (panels))))
      (test-user:press! "M-t")
      (test-runner:wait-until (lambda () (equal? (echo-area:current-message) "No documentation")))
      (check-equal? '() (panels))))
  (options:unset! completion-popup-docs:shown?))

(test "with no documentation shown, C-M-v scrolls the other view as usual"
  (with-words (lambda (word) #f)
    (lambda ()
      (start! "al|")
      (test-user:press! "M-n")
      (check-equal? '("no other view")
        (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-M-v"))))))))

(test "M-d kills the word ahead as usual while a suggestion is selected"
  (with-words documentation
    (lambda ()
      (start! "al| x")
      (test-user:press! "M-n")
      (shown!)
      (test-user:press! "M-d")
      (check-equal? "al|" (test-user:text)))))

(define (popup-nodes)
  (map (lambda (v) (document:node-start (layout:popup-node v)))
       (list (completion-popup:shown-view (session))
             (let ([around (filter (lambda (e) (pair? (test-user:elements e "completion-popup-docs")))
                                   (test-user:elements-with (test-user:screen) "data-view"))])
               (views:find (string->number (test-user:element-attribute (car (last-pair around)) "data-view")))))))

(test "the documentation comes after the popup in the page, where the page can place it beside the popup, also once the popup changes size"
  (options:set! completion:point-preselect 'first)
  (with-words documentation
    (lambda ()
      (start! "al|")
      (shown!)
      (check (apply < (popup-nodes)))
      (test-user:type! "p")
      (test-runner:wait-until (lambda () (not (completion:session-busy? (session)))))
      (check-equal? "alpha" (selected))
      (check (apply < (popup-nodes)))))
  (options:unset! completion:point-preselect))

(test "a source whose documentation fails is reported and shows no box"
  (with-words (lambda (word) (error 'docs-test "the server is gone"))
    (lambda ()
      (start! "al|")
      (check-equal? 1
        (length (test-runner:reports-during
                  (lambda ()
                    (test-user:press! "M-n")
                    (timers:sleep 0.2)
                    (test-user:settle)))))
      (check-equal? '() (panels)))))

(test "a minibuffer read asks nothing and shows no box"
  (set! asked '())
  (let ([r (minibuffer-test/reading:start!
             (lambda ()
               (completion:read "Word: "
                 (list (completion:source (candidates '#("alpha" "almond")) (documentation documentation))))))])
    (test-user:press! "<down>")
    (timers:sleep 0.2)
    (test-user:settle)
    (check-equal? '(() ()) (list asked (panels)))
    (test-user:press! "C-g")
    (check-raises cancelled? (minibuffer-test/reading:result r))))
