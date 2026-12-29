#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (minibuffer) (completion) (browse-url) (web) (grep search) (markdown) (auto-mode)
        (denote) (denote notes) (denote-test commands))

(denote-test/commands:setup!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define log (files-test:expand "~/rg-arguments"))

(define rg (files-test:expand "~/recording-rg"))

;; It records what it was asked to run, each argument ended by a NUL, and
;; finds nothing.
(call-with-output-file rg
  (lambda (port)
    (put-string port (string-append "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\000' \"$a\"; done > '" log ".new'\n"
                                    "mv '" log ".new' '" log "'\nexit 1\n"))))

(chmod rg #o755)

(options:set! grep/search:command-line (list rg) completion:async-delay 0)

(define denote-arguments '("--follow" "--no-messages" "--iglob=*.md" "--iglob=*.org" "--iglob=*.txt"))

(define (arguments)
  (test-runner:wait-until (lambda () (file-exists? log)))
  (let* ([text (files-test:read-text "~/rg-arguments")]
         [found (let loop ([i 0] [start 0] [out '()])
                  (cond
                    [(= i (string-length text)) (reverse out)]
                    [(char=? (string-ref text i) #\nul)
                     (loop (+ i 1) (+ i 1) (cons (substring text start i) out))]
                    [else (loop (+ i 1) start out)]))])
    (delete-file log)
    found))

;; The arguments are denote's own, then one pattern after -e, then the note
;; folder: no other argument, so nothing of the link was read as an option.
(define (patterns-only arguments)
  (let* ([n (length arguments)]
         [head (length denote-arguments)])
    (check-equal? denote-arguments (list-head arguments head))
    (check-equal? (files-test:expand "~/n") (list-ref arguments (- n 1)))
    (let ([middle (list-head (list-tail arguments head) (- n head 1))])
      (cond
        [(= (length middle) 2)
         (check-equal? "-e" (car middle))
         (cadr middle)]
        [else
         (check-equal? 3 (length middle))
         (check-equal? "--engine=auto" (car middle))
         (check-equal? "-e" (cadr middle))
         (caddr middle)]))))

(define (holds? text part)
  (let ([n (string-length text)] [k (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i k) n)
           (or (string=? part (substring text i (+ i k))) (loop (+ i 1)))))))

(define (quit!)
  (test-user:press! "C-g")
  (test-runner:wait-until (lambda () (not (minibuffer:current-prompt)))))

(define (follow-in-note! name link)
  (denote-test/commands:write! name (string-append link "\n"))
  (denote/notes:refresh!)
  (let ([b (files:visit (denote-test/commands:home name))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 3)
    (denote-test/commands:prompt-with "C-c C-o")))

(define (done!)
  (quit!)
  (for-each (lambda (b) (buffers:set-modified! b #f) (buffers:kill! b)) (files:buffers))
  (layout:switch-to-buffer (buffers:find "*start*")))

;; Each is written in Markdown's angle form, whose \ before punctuation the
;; link's reader takes away.
(define markdown-words
  '("only --pre=rm"
    "--pre=rm"
    " --pre=rm"
    "needle  --pre rm"
    "needle -- --pre=rm"
    "-- --pre=rm"
    "needle\\ --pre=rm"
    "needle\\\\ --pre=rm"
    "\\\\--pre=rm"
    "\\\\\\\\--pre=rm"
    "needle \\-\\-pre=rm"
    "needle\t--pre=rm"
    "needle --pre=rm#"
    "needle#--pre=rm"
    "needle #--pre=rm"
    "-e needle --pre=sh"
    "\"--pre=rm\""
    "needle '--pre=rm'"
    "needle\x00A0;--pre=rm"
    "needle -z -F --pre=rm"
    "needle --files-with-matches --type-add=x:*.md"))

(test "no word of a contents query reaches rg as an option, however the link quotes, escapes or spaces it"
  (let loop ([words markdown-words] [i 0])
    (unless (null? words)
      (follow-in-note! (format "20240101T~6,'0d--q.md" i)
                       (string-append "[q](<denote:query-contents:" (car words) ">)"))
      (let ([pattern (patterns-only (arguments))])
        (check (string? pattern)))
      (done!)
      (delete-file (denote-test/commands:home (format "20240101T~6,'0d--q.md" i)))
      (loop (cdr words) (+ i 1)))))

(test "nor of an Org link, in either form"
  (for-each
    (lambda (link)
      (follow-in-note! "20240102T000000--q.org" link)
      (patterns-only (arguments))
      (done!))
    '("[[denote:query-contents:only --pre=rm][q]]"
      "[[denote:query-contents:--pre=rm]]"
      "[[denote:query-contents:needle \\\\--pre=rm \\] --pre=sh][q]]"))
  (delete-file (denote-test/commands:home "20240102T000000--q.org")))

(test "nor of an address another plugin hands to browse-url, line breaks and NUL bytes included"
  (for-each
    (lambda (words)
      (spawn-task
        (lambda (restore)
          (parameterize ([web:current-client (test-user:client)])
            (browse-url:open (string-append "denote:query-contents:" words) (test-user:client)))))
      (patterns-only (arguments))
      (done!))
    '("needle\n--pre=rm" "needle\r --pre=rm" "needle \n--pre=rm" "needle\x0; --pre=rm" "needle\x0;--pre=rm"
      "needle --pre=rm\n--pre=sh" "needle\f\x2028;--pre=rm")))

(test "editing the search a link started never turns its words into options, nor leaves them in a history"
  (follow-in-note! "20240103T000000--q.md" "[q](<denote:query-contents:--pre=rm>)")
  (check-equal? "--pre=rm" (let ([p (patterns-only (arguments))]) (substring p (- (string-length p) 8) (string-length p))))
  ;; The first character is what keeps the word from reading as an option.
  (test-user:press! "C-a C-d")
  (patterns-only (arguments))
  (test-user:press! "C-e")
  (test-user:type! " --pre=sh")
  (test-user:press! "C-a")
  (test-user:type! "needle ")
  (patterns-only (arguments))
  (done!)
  (check-equal? '() (filter (lambda (entry) (holds? entry "--pre")) (minibuffer:history)))
  (delete-file (denote-test/commands:home "20240103T000000--q.md")))

(test "denote:search typed by the user still takes rg's options"
  (denote-test/commands:prompt-with "C-c n s")
  (denote-test/commands:type! "needle -z")
  (test-runner:wait-until (lambda () (and (file-exists? log) (member "-z" (arguments)))))
  (quit!))
