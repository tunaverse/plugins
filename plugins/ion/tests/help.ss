#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (keys) (modes) (buffers) (document) (views) (layout) (commands) (files)
        (ask) (docs-at-point-display) (ion) (ion names) (ion-test server))

(define home (getenv "HOME"))

;; A program file of the test's own, so that changing it looks like a new
;; release.
(define program (string-append home "/ion.sh"))

(define (write-program! note)
  (ion-test/server:write-file! program
    (string-append "#!/bin/sh\n# " note "\nexec"
      (apply string-append (map (lambda (a) (string-append " '" a "'")) (ion-test/server:program)))
      " \"$@\"\n"))
  (chmod program #o755))

(define (asked-names)
  (let ([path (string-append home "/ion.record.help")])
    (if (file-exists? path)
        (call-with-input-file path (lambda (p) (let loop ([acc '()]) (let ([l (get-line p)]) (if (eof-object? l) acc (loop (cons l acc)))))))
        '())))

(write-program! "one")

(options:set! ion:program (list program))

(define offered #f)

(define answer "geo box")

(options:set! ask:line-with-candidates-reader
  (lambda (question candidates default)
    (set! offered (list question candidates default))
    answer))

(define path (ion-test/server:in-project "help.ion"))

(ion-test/server:write-file! path "set x (geo box 1)\n")

(define b (ion-test/server:visit! path))

(define (docs-text) (let ([d (buffers:find "*Docs*")]) (if d (ion-test/server:text d) "")))

(define (help!) (ion-test/server:press-until-ended! "C-c C-a" ion:help))

(define (point! column) (views:set-point! (layout:selected-view) (+ (document:line-start (buffers:document b) 1) column)))

(test "C-c C-a offers every name ion help lists once, with its kinds and summary, the name at point the default, and shows the chosen one's docs in *Docs*"
  (point! 12)
  (help!)
  (check-equal?
    (list "Ion help (default geo box): "
          (list (vector "geo" "library   Shapes.") (vector "geo box" "command, handle Makes a box.") (vector "set" "command   Binds."))
          "geo box")
    offered)
  (test-runner:wait-until (lambda () (ion-test/server:contains? (docs-text) "Of any size.")))
  (check (ion-test/server:contains? (docs-text) "geo box command"))
  (check (exists (lambda (v) (eq? (views:buffer v) (buffers:find "*Docs*"))) (layout:views))))

(test "the names are asked for once, in a folder with no modules of its own, and again once the program's file changes"
  (help!)
  (check-equal? '("/") (asked-names))
  (write-program! "two")
  (help!)
  (check-equal? '("/" "/") (asked-names))
  (help!)
  (check-equal? '("/" "/") (asked-names)))

(test "a name with no docs, and a program that is missing or fails, say so in one line"
  (set! answer "nope")
  (check-equal? '((ion:help "ion help failed: There are no docs of nope"))
                (ion-test/server:reports-of help!))
  (options:set! ion:program '("/nonexistent/ion"))
  (check-equal? '((ion:help "No Ion program /nonexistent/ion; ion:program names it"))
                (ion-test/server:reports-of help!))
  (options:set! ion:program (list program))
  (set! answer "geo box"))

(test "ion:help takes the name as a string"
  (check-raises (lambda (c) (and (who-condition? c) (eq? 'ion:help (condition-who c)))) (ion:help 'geo)))

(test "ion:help is offered everywhere, not only in Ion buffers"
  (layout:switch-to-buffer (buffers:make "plain" "x\n"))
  (check (modes:command-for-view? ion:help (layout:selected-view))))

(test "the name at a column is the longest run of words there that is a name, a reference's dots as spaces"
  (define names (map (lambda (n) (vector n "")) '("geo" "geo box" "set" "tools limit" "math clamp" "v3")))
  (define (at line column) (name-at line column names))
  (check-equal? "geo box" (at "set x (geo box 1)" 7))
  (check-equal? "geo box" (at "set x (geo box 1)" 11))
  (check-equal? "geo box" (at "geo box" 7))
  (check-equal? "set" (at "set x (geo box 1)" 0))
  (check-equal? "math clamp" (at "math clamp 15" 5))
  (check-equal? "tools limit" (at "+ $tools.limit 1" 6))
  (check-equal? "v3" (at "set a #v3 [1]" 7))
  (check-equal? #f (at "math clamp 15" 12))
  (check-equal? #f (at "" 0)))
