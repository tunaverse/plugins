#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (minibuffer) (completion) (completion-test picking) (markdown) (auto-mode) (denote) (denote notes)
        (denote-test commands))

(denote-test/commands:setup!)

(define (home name) (denote-test/commands:home name))

(define here "20240101T000000--here.md")

(define here-text "---\ntitle:      \"Here\"\ntags:       []\n---\n\nbody\n")

(denote-test/commands:write! here here-text)

(layout:switch-to-buffer (buffers:make "*start*" ""))

;; Each test sends all its keys at once, as a fast typist's arrive, while the
;; command is still reading what it asks about.
(define (from-here!)
  (for-each (lambda (b) (buffers:set-modified! b #f) (buffers:kill! b)) (files:buffers))
  (denote-test/commands:write! here here-text)
  (denote/notes:refresh!)
  (denote-test/commands:visit! here)
  (views:set-point! (layout:selected-view) 1)
  (denote-test/commands:take-said!))

(define (here-buffer) (files:buffer-visiting (home here)))

(define (text b) (document:text (buffers:document b)))

(define (prompting? question)
  (let ([p (minibuffer:current-prompt)])
    (and p (equal? question (minibuffer:prompt-question p)))))

(define (holds? s part)
  (let ([n (string-length s)] [k (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i k) n)
           (or (string=? part (substring s i (+ i k))) (loop (+ i 1)))))))

(define (words-elsewhere?)
  (let ([b (denote-test/commands:current)])
    (and (files:path b) (not (eq? b (here-buffer))) (holds? (text b) "word"))))

(define (file-text name)
  (and (file-exists? (home name)) (files-test:read-text (home name))))

(test "keys typed at once after C-c n r reach its prompt"
  (from-here!)
  (test-user:press-together! "C-c n r N e w")
  (test-runner:wait-until (lambda () (and (prompting? "New title: ") (equal? "HereNew" (denote-test/commands:input)))))
  (check-equal? here-text (text (here-buffer)))
  (denote-test/commands:quit!))

(test "keys typed at once after C-c n R answer its question"
  (from-here!)
  (denote-test/commands:write! here "---\ntitle:      \"There\"\n---\n\nbody\n")
  (files:revert-changed-buffers (lambda (b) #t))
  (let ([b (here-buffer)])
    (test-user:press-together! "C-c n R y")
    (test-runner:wait-until (lambda () (file-exists? (home "20240101T000000--there.md"))))
    (test-runner:wait-until (lambda () (not (minibuffer:current-prompt))))
    (check-equal? "---\ntitle:      \"There\"\n---\n\nbody\n" (text b))
    (delete-file (home "20240101T000000--there.md"))))

(test "keys typed at once after C-c n + and C-c n - reach their prompts and question"
  (from-here!)
  (test-user:press-together! "C-c n + k RET y")
  (test-runner:wait-for-value "---\ntitle:      \"Here\"\ntags:       [\"k\"]\n---\n\nbody\n"
    (lambda () (file-text "20240101T000000--here__k.md")))
  ;; The first rename ends before the second is typed.
  (test-runner:wait-until (lambda () (member "Renamed 1 file" (denote-test/commands:take-said!))))
  (test-user:press-together! "C-c n - k RET y")
  (test-runner:wait-for-value here-text (lambda () (file-text here))))

(test "keys typed at once after the last prompt of C-c n n are written in the new note"
  (from-here!)
  (test-user:press-together! "C-c n n N e w RET RET w o r d")
  (test-runner:wait-until words-elsewhere?)
  (check-equal? here-text (text (here-buffer))))

(test "keys typed at once after C-c n j are written in today's note, made or visited"
  (from-here!)
  (test-user:press-together! "C-c n j w o r d")
  (test-runner:wait-until words-elsewhere?)
  (check-equal? here-text (text (here-buffer)))
  (from-here!)
  (test-user:press-together! "C-c n j w o r d")
  (test-runner:wait-until words-elsewhere?)
  (check-equal? here-text (text (here-buffer))))

(define found "20240103T000000--found.md")

(define (lines-found?)
  (and (minibuffer:current-prompt) (pair? (completion-test/picking:choices))))

(define (note-written? name)
  (let ([b (files:buffer-visiting (home name))])
    (and b (eq? b (denote-test/commands:current)) (holds? (text b) "word"))))

(test "keys typed at once after RET on a line C-c n s found are written in the found note"
  (from-here!)
  (denote-test/commands:write! found "zebra\n")
  (denote/notes:refresh!)
  (denote-test/commands:prompt-with "C-c n s")
  (denote-test/commands:type! "zebra")
  (test-runner:wait-until lines-found?)
  (test-user:press-together! "RET w o r d")
  (test-runner:wait-until (lambda () (note-written? found)))
  (check-equal? here-text (text (here-buffer)))
  (delete-file (home found)))

(test "keys typed at once after RET on a line a followed query link found are written in the found note"
  (from-here!)
  (let ([linking "20240102T000000--linking.md"]
        [linking-text "[q](<denote:query-contents:zebra>)\n"])
    ;; The link holds the word too; the found note's later date lists it first.
    (denote-test/commands:write! found "zebra\n")
    (denote-test/commands:write! linking linking-text)
    (denote/notes:refresh!)
    (denote-test/commands:visit! linking)
    (let ([b (denote-test/commands:current)])
      (views:set-point! (layout:selected-view) 3)
      (denote-test/commands:prompt-with "C-c C-o")
      (test-runner:wait-until lines-found?)
      (test-user:press-together! "RET w o r d")
      (test-runner:wait-until (lambda () (note-written? found)))
      (check-equal? linking-text (text b)))
    (delete-file (home found))
    (delete-file (home linking))))

(test "keys typed at once after the answer that renames one file are written after its front matter is"
  (from-here!)
  (let ([b (here-buffer)]
        [new "20240101T000000--herenew.md"]
        [new-text "---\ntitle:      \"HereNew\"\ntags:       []\n---\n\nbody\n"])
    (test-user:press-together! "C-c n r N e w")
    (test-runner:wait-until (lambda () (and (prompting? "New title: ") (equal? "HereNew" (denote-test/commands:input)))))
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (prompting? "New keywords: ")))
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (and (buffers:find "*Rename*") (minibuffer:current-prompt))))
    (test-user:press-together! "y w o r d")
    (test-runner:wait-until (lambda () (member "Renamed 1 file" (denote-test/commands:take-said!))))
    (test-runner:wait-until (lambda () (holds? (text b) "word")))
    (check-equal? new-text (file-text new))
    (check-equal? (string-append "word" new-text) (text b))
    (delete-file (home new))))
