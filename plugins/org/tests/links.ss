#!tuna
(import (tuna) (test) (test-user) (test-runner) (org) (buffers) (layout) (views) (document) (files) (files-test)
        (syntax-highlighting) (modes) (auto-mode) (denote) (denote notes) (denote marks) (denote-test commands))

(define (view) (layout:selected-view))
(define (buffer) (views:buffer (view)))
(define (settle! b)
  (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
  (test-user:settle))
(define (show! s)
  (test-user:show! s)
  (modes:set-major-mode org:mode (buffer))
  (settle! (buffer)))

(define (opened)
  (map cdr (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!))))

(test "a click on a description, and C-c C-o on angle and plain links, open the address in the right browser"
  (show! "|[[https://example.org/a][page]]\n<http://example.org/b>\nhttps://example.org/c\n")
  (opened)
  (test-user:click! (view) 27)
  (check-equal? '("https://example.org/a") (opened))
  (test-user:press! "C-n C-a C-c C-o C-n C-a C-c C-o")
  (check-equal? '("http://example.org/b" "https://example.org/c") (opened)))

(test "a key reads the address as edited, without waiting for colours"
  (show! "[[https://example.org/|]]")
  (test-user:press-together! "x C-c C-o")
  (test-user:settle)
  (check-equal? '("https://example.org/x") (opened)))

(test "a custom ID and a title go to their heading, not the property or a mention in prose"
  (show! "|[[#HERE]]\n[[*trip]]\n* A\n** Here\n:PROPERTIES:\n:CUSTOM_ID: here\n:END:\n* TODO Trip :cat:\n")
  (test-user:press! "C-c C-o")
  (check-equal? 4 (document:line (buffers:document (buffer)) (views:point (view))))
  (test-user:press! "M-< C-n C-c C-o")
  (check-equal? 8 (document:line (buffers:document (buffer)) (views:point (view)))))

(test "unsupported links and missing targets report the reason without opening anything"
  (for-each
    (lambda (text reason)
      (show! text)
      (let ([b (buffer)])
        (check-equal? (list reason)
          (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-c C-o")))))
        (check (eq? b (buffer)))
        (check-equal? '() (opened))))
    '("|[[javascript:alert(1)]]" "|[[elisp:(error)]]" "|[[#absent]]" "|[[*absent]]" "|plain"
      "|[[file:leg.org::/foo/]]" "|[[file:/ssh:other:/tmp/a]]")
    '("Unsupported Org link" "Unsupported Org link" "No heading has this CUSTOM_ID" "No heading has this title"
      "Point is not on an Org link" "Expected a local file link without a search" "Expected a local file link without a search")))

(test "file links visit the path relative to the source buffer"
  (files-test:folder! "~/maps")
  (files-test:write-text! "~/maps/road.org" "[[file:a path.org][open]]\n")
  (files-test:write-text! "~/maps/a path.org" "* Hill\n")
  (layout:switch-to-buffer (files:visit (files-test:expand "~/maps/road.org")))
  (settle! (buffer))
  (test-user:click! (view) 21)
  (test-runner:wait-until (lambda () (equal? (files-test:expand "~/maps/a path.org") (files:path (buffer))))))

(test "Denote's title and click survive the Org layer; outside its folders the Org layer reaches the same note"
  (denote-test/commands:setup!)
  (denote-test/commands:write! "20250101T090000--hills.org" "#+title: Hills\n")
  (denote-test/commands:write! "20250102T090000--notes.org" "[[denote:20250101T090000]]\n")
  (denote/notes:refresh!)
  (denote-test/commands:visit! "20250102T090000--notes.org")
  (settle! (buffer))
  (check-equal? '("Hills") (map test-user:element-text (test-user:elements (test-user:screen) "denote-link-title")))
  (for-each (lambda (layer) (check (pair? (buffers:spans (buffers:layer (buffer) layer) 1 5))))
            (list org:links denote/marks:links))
  (test-user:click! (view) 4)
  (test-runner:wait-until (lambda () (equal? "Hills" (buffers:name (buffer)))))
  (show! "|[[denote:20250101T090000][there]]")
  (check-equal? '() (buffers:spans (buffers:layer (buffer) denote/marks:links) 1 5))
  (test-user:click! (view) 4)
  (test-runner:wait-until (lambda () (equal? "Hills" (buffers:name (buffer))))))
