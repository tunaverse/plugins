#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (markdown) (auto-mode) (docs-at-point) (denote) (denote notes) (denote marks) (denote-test commands))

(denote-test/commands:setup!)

(define (write! name text) (denote-test/commands:write! name text))

(write! "20240101T000000--reading-list.md" "---\ntitle: \"Reading list\"\n---\n\nfirst line\n\nsecond line\nthird line\nfourth line\n")
(write! "20240102T000000--bread-plan.org" "#+title: Bread plan\n\n[[denote:20240101T000000][list]]\n[[denote:19990101T000000][gone]]\n[[denote:20240101T000000]]\n[[denote:query-contents:x][q]]\n")
(write! "20240103T000000--links.md" "[a](denote:20240101T000000) and [[denote:20240101T000000]] and [b](denote:19990101T000000)\n")
(write! "20240104T000000.md" "no title here\n")
(write! "plain.md" "[[denote:20240101T000000]]\n")
(denote/notes:refresh!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (string-search needle hay)
  (let ([n (string-length needle)] [h (string-length hay)])
    (let loop ([i 0])
      (and (<= (+ i n) h)
           (or (string=? needle (substring hay i (+ i n))) (loop (+ i 1)))))))

(define (visit! name) (files:visit (denote-test/commands:home name)))

;; Each span of TYPE's layer as its text, face, tooltip and the title chip's.
(define (marks b type)
  (map (lambda (span)
         (let* ([value (caddr span)]
                [part (lambda (key) (cond [(assq key value) => cdr] [else #f]))])
           (list (document:text (buffers:document b) (car span) (cadr span)) (part 'face) (part 'title)
                 (let ([chip (part 'after)])
                   (and chip (cdr (assq 'text (vector-ref chip 1))))))))
       (buffers:spans (buffers:layer b type) 0 (document:length (buffers:document b)))))

(define (links b) (marks b denote/marks:links))

(test "a note's links are drawn with their faces, markup shown, a tooltip of the target's title, and dead links apart"
  (let ([b (visit! "20240102T000000--bread-plan.org")])
    (check-equal?
      '(("[[denote:20240101T000000][list]]" denote.link "Reading list" #f)
        ("[[denote:19990101T000000][gone]]" denote.dead-link "No note with identifier 19990101T000000" #f)
        ("[[denote:20240101T000000]]" denote.link "Reading list" "Reading list")
        ("[[denote:query-contents:x][q]]" denote.query-link #f #f))
      (links b))))

(test "Markdown's own form is marked in a layer without keys, the Org form in one with them, and both only under a note folder"
  (let ([b (visit! "20240103T000000--links.md")])
    (check-equal? '(("[[denote:20240101T000000]]" denote.link "Reading list" "Reading list")) (links b))
    (check-equal? '(("[a](denote:20240101T000000)" denote.link "Reading list" #f)
                    ("[b](denote:19990101T000000)" denote.dead-link "No note with identifier 19990101T000000" #f))
                  (marks b denote/marks:markdown-links))
    (check (buffers:layer-keymap (buffers:layer b denote/marks:links)))
    (check-equal? #f (buffers:layer-keymap (buffers:layer b denote/marks:markdown-links))))
  (files-test:write-text! "~/outside.md" "[[denote:20240101T000000]]\n")
  (check-equal? '() (links (files:visit (files-test:expand "~/outside.md")))))

(test "an id-only link shows the title after it, which is drawn and is not text"
  (layout:switch-to-buffer (visit! "20240102T000000--bread-plan.org"))
  (test-user:press! "C-a")
  (let ([chips (test-user:elements (test-user:screen) "denote-link-title")])
    (check-equal? '("Reading list") (map test-user:element-text chips)))
  (let ([b (denote-test/commands:current)])
    (check (not (string-search "Reading list" (document:text (buffers:document b)))))))

(test "marks follow edits of their lines"
  (let ([b (visit! "20240104T000000.md")])
    (check-equal? '() (links b))
    (buffers:replace! b 1 1 "[[denote:20240101T000000][x]] ")
    (check-equal? '(("[[denote:20240101T000000][x]]" denote.link "Reading list" #f)) (links b))
    (buffers:replace! b 4 5 "")
    (check-equal? '() (links b))
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "a change of the index redraws the marks: a note made is no longer dead, and one removed is"
  (let ([b (visit! "20240102T000000--bread-plan.org")])
    (write! "19990101T000000--found.md" "x\n")
    (test-runner:wait-until (lambda () (equal? 'denote.link (cadr (cadr (links b))))))
    (delete-file (denote-test/commands:home "19990101T000000--found.md"))
    (test-runner:wait-until (lambda () (equal? 'denote.dead-link (cadr (cadr (links b))))))))

(test "a note never saved is a live target until its buffer goes"
  (let ([here (visit! "20240102T000000--bread-plan.org")]
        [new (visit! "19990101T000000--unsaved.md")])
    (buffers:replace! new 1 1 "x")
    ;; Editing the link's line draws it again.
    (let ([at (document:line-start (buffers:document here) 4)])
      (buffers:replace! here (+ at 1) (+ at 1) " ")
      (buffers:replace! here (+ at 1) (+ at 2) ""))
    (test-runner:wait-until (lambda () (equal? 'denote.link (cadr (cadr (links here))))))
    (buffers:set-modified! new #f)
    (buffers:kill! new)
    (test-runner:wait-until (lambda () (equal? 'denote.dead-link (cadr (cadr (links here))))))
    (buffers:set-modified! here #f)
    (buffers:kill! here)))

(test "the buffer of a note is called its title, and a second of one title takes <2>"
  (let ([b (visit! "20240101T000000--reading-list.md")])
    (check-equal? "Reading list" (buffers:name b))
    (write! "20240105T000000--copy.md" "---\ntitle: \"Reading list\"\n---\n")
    (denote/notes:refresh!)
    (let ([c (visit! "20240105T000000--copy.md")])
      (check-equal? "Reading list<2>" (buffers:name c))
      (files:save-buffer c)
      (check-equal? "Reading list<2>" (buffers:name c))
      (buffers:kill! c))
    (delete-file (denote-test/commands:home "20240105T000000--copy.md"))))

(test "the name follows the title after a save, a write to another file and a revert, and files' own rename"
  (write! "20240106T000000--changing.md" "---\ntitle: \"One\"\n---\n")
  (let ([b (visit! "20240106T000000--changing.md")])
    (check-equal? "One" (buffers:name b))
    (buffers:replace! b 13 16 "Two")
    (files:save-buffer b)
    (test-runner:wait-until (lambda () (equal? "Two" (buffers:name b))))
    (files:rename-file (denote-test/commands:home "20240106T000000--changing.md")
                       (denote-test/commands:home "20240106T000000--renamed.md"))
    (check-equal? "Two" (buffers:name b))
    (buffers:kill! b)
    (delete-file (denote-test/commands:home "20240106T000000--renamed.md"))))

(test "a buffer the user renamed keeps his name, an empty title keeps the file name, and name-buffers? off names none"
  (let ([b (visit! "20240101T000000--reading-list.md")])
    (buffers:rename! b "mine")
    (buffers:replace! b 1 1 " ")
    (buffers:replace! b 1 2 "")
    (files:save-buffer b)
    (check-equal? "mine" (buffers:name b))
    (buffers:kill! b))
  (let ([b (visit! "20240104T000000.md")])
    (check-equal? "20240104T000000.md" (buffers:name b))
    (buffers:kill! b))
  (options:set! denote/marks:name-buffers? #f)
  (let ([b (visit! "20240101T000000--reading-list.md")])
    (check-equal? "20240101T000000--reading-list.md" (buffers:name b))
    (buffers:kill! b))
  (options:unset! denote/marks:name-buffers?))

(define (docs)
  (let ([view (layout:selected-view)])
    (exists (lambda (entry) (entry view)) (hooks:entries docs-at-point:sources))))

(test "with point on a link, the docs are the target's title and first three lines"
  (layout:switch-to-buffer (visit! "20240102T000000--bread-plan.org"))
  (test-user:press! "M-<")
  (test-user:press! "C-n C-n C-f")
  (let ([doc (docs)])
    (check-equal? "Reading list" (docs-at-point:doc-thing doc))
    (check-equal? "first line\nsecond line\nthird line" (docs-at-point:doc-echo doc)))
  (test-user:press! "M-<")
  (check-equal? #f (docs)))

(test "RET on a link types a newline"
  (layout:switch-to-buffer (visit! "20240103T000000--links.md"))
  (test-user:press! "M-<")
  (test-user:press! "C-f C-f")
  (test-user:press! "RET")
  (check-equal? "[a\n](denote:20240101T000000)" (substring (denote-test/commands:text) 0 28))
  (let ([b (denote-test/commands:current)])
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "C-c C-o and a click follow a link"
  (layout:switch-to-buffer (visit! "20240102T000000--bread-plan.org"))
  (test-user:press! "M-<")
  (test-user:press! "C-n C-n C-f")
  (denote-test/commands:finish! "C-c C-o" denote:follow-link)
  (check-equal? "Reading list" (buffers:name (denote-test/commands:current)))
  (layout:switch-to-buffer (visit! "20240102T000000--bread-plan.org"))
  (test-user:press! "M-<")
  (let ([b (denote-test/commands:current)])
    (test-user:click! (layout:selected-view) (+ (document:line-start (buffers:document b) 3) 2)))
  (test-runner:wait-until (lambda () (equal? "Reading list" (buffers:name (denote-test/commands:current))))))
