#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (completion) (completion-test picking) (completion-test sessions) (undo) (markdown) (auto-mode)
        (completion-popup) (denote) (denote notes) (denote-test commands))

(denote-test/commands:setup!)

(define (write! name title) (denote-test/commands:write! name (string-append "---\ntitle: \"" title "\"\n---\n\n")))

(write! "20240101T000000--reading-list.md" "Reading list")
(write! "20240102T000000--bread-plan.md" "Bread [draft] plan")
(write! "20240103T000000--shopping.md" "Shopping")
(for-each denote-test/commands:set-modified!
          '("20240101T000000--reading-list.md" "20240102T000000--bread-plan.md" "20240103T000000--shopping.md")
          '(3000000 2000000 1000000))
(denote/notes:refresh!)

(define (open! name)
  (layout:switch-to-buffer (files:visit (denote-test/commands:home name)))
  (views:set-point! (layout:selected-view) (- (document:length (buffers:document (denote-test/commands:current))) 1)))

(define (discard!)
  (let ([b (denote-test/commands:current)])
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(define (session) (completion-test/picking:session))

(define (titles)
  (list-sort string<? (completion-test/picking:choices)))

(define (text) (denote-test/commands:text))

(test "typing [[ in a note lists every note but this one, by title, the date beside it, and words narrow in any order"
  (open! "20240104T000000--here.md")
  (test-user:type! "[")
  (check-equal? #f (session))
  (test-user:type! "[")
  (check-equal? '("Bread [draft] plan" "Reading list" "Shopping") (titles))
  (let ([s (session)])
    (completion-test/sessions:wait-matches s)
    (check-equal? '((shadow . "2024-01-01"))
                  (completion:annotation s (car (filter (lambda (m) (equal? "Reading list" (completion:text s m)))
                                                        (completion-test/sessions:matches s))))))
  (test-user:type! "plan bread")
  (check-equal? '("Bread [draft] plan") (titles))
  (test-user:press! "C-g")
  (check-equal? "[[plan bread" (text))
  (check-equal? #f (session))
  (discard!))

(test "nothing is selected, so RET types a newline; C-n then RET puts the link where [[ and its query were, and one undo gives them back"
  (open! "20240104T000000--here.md")
  (test-user:type! "[[read")
  (check-equal? #f (completion-test/picking:selected))
  (test-user:press! "RET")
  (check-equal? "[[read\n" (text))
  (discard!)
  (open! "20240104T000000--here.md")
  (test-user:type! "see [[read")
  (test-user:press! "C-n RET")
  (check-equal? "see [Reading list](denote:20240101T000000)" (text))
  (check-equal? (- (document:length (buffers:document (denote-test/commands:current))) 1)
                (views:point (layout:selected-view)))
  (test-user:press! "C-/")
  (check-equal? "see [[read" (text))
  (discard!))

(test "TAB completes, and a sole match becomes the link; a title with brackets is linked too"
  (open! "20240104T000000--here.md")
  (test-user:type! "[[draft")
  (test-user:press! "TAB")
  (check-equal? "[Bread [draft] plan](denote:20240102T000000)" (text))
  (discard!))

(test "a ]] after point, as a pairing mode leaves, is taken with the [["
  (open! "20240104T000000--here.md")
  (buffers:replace! (denote-test/commands:current) 1 1 "]]")
  (views:set-point! (layout:selected-view) 1)
  (test-user:type! "[[shop")
  (check-equal? "[[shop]]" (text))
  (test-user:press! "C-n RET")
  (check-equal? "[Shopping](denote:20240103T000000)" (text))
  (discard!))

(test "in Org and text notes never saved the link takes the Org form"
  (open! "20240104T000001--here.org")
  (test-user:type! "[[shop")
  (test-user:press! "C-n RET")
  (check-equal? "[[denote:20240103T000000][Shopping]]" (text))
  (discard!)
  (open! "20240104T000002--here.txt")
  (test-user:type! "[[shop")
  (test-user:press! "<down> RET")
  (check-equal? "[[denote:20240103T000000][Shopping]]" (text))
  (discard!))

(test "outside the note folders [[ lists nothing"
  (files-test:write-text! "~/outside.md" "")
  (layout:switch-to-buffer (files:visit (files-test:expand "~/outside.md")))
  (test-user:type! "[[")
  (check-equal? #f (session))
  (discard!))
