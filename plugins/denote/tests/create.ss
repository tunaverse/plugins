#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (hooks) (buffers) (document) (views) (files) (files-test)
        (denote notes) (denote marks) (denote-test))

(options:set! denote/notes:folders '("~/n"))

(define (home name) (files-test:expand (string-append "~/" name)))

(define (text b) (document:text (buffers:document b)))

(define (value alist key) (denote-test:value alist key))

(define date (make-date 0 9 30 14 5 3 2024))

(define (close b)
  (buffers:set-modified! b #f)
  (buffers:kill! b))

(define (offset-of date)
  (let* ([minutes (quotient (date-zone-offset date) 60)] [m (abs minutes)])
    (format "~a~2,'0d:~2,'0d" (if (< minutes 0) "-" "+") (quotient m 60) (remainder m 60))))

(define made '())

(hooks:add! denote/notes:created (lambda (note) (set! made (cons (denote/notes:note-title note) made))))

(test "a new note visits a named file in a folder made for it, holds its front matter, template and body, is not saved, and puts point at its end"
  (options:set! denote/notes:templates
                (list (cons "t" (lambda (note) (string-append "* " (denote/notes:note-title note) " "
                                                              (car (denote/notes:note-keywords note)) "\n")))))
  (let ([b (denote/notes:create (list (cons 'title "  My\tNew  Note ") (cons 'keywords '("Beta" "alpha" "beta" "!!"))
                                      (cons 'signature "1 a") (cons 'date date) (cons 'template "t")
                                      (cons 'body "body\n")))])
    (check-equal? (home "n/20240305T143009==1=a--my-new-note__alpha_beta.md") (files:path b))
    (check-equal? (string-append "---\ntitle:      \"My New Note\"\ndate:       2024-03-05T14:30:09"
                                 (offset-of date) "\ntags:       [\"alpha\", \"beta\"]\nidentifier: \"20240305T143009\"\n"
                                 "signature:  \"1=a\"\n---\n\n* My New Note alpha\nbody\n")
                  (text b))
    (check (buffers:modified? b))
    (check-equal? #f (file-exists? (files:path b)))
    (check-equal? (- (document:length (buffers:document b)) 1) (views:last-point b))
    (check-equal? '("My New Note") made)
    (check-equal? "My New Note" (denote/notes:note-title (denote/notes:find "20240305T143009")))
    (check-equal? #t (denote/notes:note-unsaved? (denote/notes:find "20240305T143009")))))

(test "a taken identifier, by a file or an open note not yet saved, moves on a second"
  (let ([b (denote/notes:create (list (cons 'date date) (cons 'file-type 'org)))])
    (check-equal? (home "n/20240305T143010.org") (files:path b))
    (files-test:write-text! "~/n/20240305T143011--a-file.pdf" "%PDF")
    (denote/notes:refresh!)
    (let ([c (denote/notes:create (list (cons 'date date)))])
      (check-equal? (home "n/20240305T143012.md") (files:path c))
      (close c))
    (close b)))

(test "a folder not starting with / is inside the first note folder, and save-new? saves a note as it is made"
  (options:set! denote/notes:save-new? #t)
  (let ([b (denote/notes:create (list (cons 'folder "journal/2024") (cons 'title "Saved") (cons 'file-type 'text)))])
    (check (file-exists? (files:path b)))
    (check-equal? #f (buffers:modified? b))
    (check (file-exists? (string-append (home "n/journal/2024/") (path-last (files:path b)))))
    (check-equal? #f (denote/notes:note-unsaved? (denote/notes:note-at (files:path b))))
    (buffers:kill! b))
  (options:set! denote/notes:save-new? #f))

(test "keywords keep their order when sort-keywords? is off"
  (options:set! denote/notes:sort-keywords? #f)
  (let ([b (denote/notes:create (list (cons 'keywords '("zeta" "alpha")) (cons 'date date)))])
    (check-equal? '("zeta" "alpha") (denote/notes:note-keywords (denote/notes:note-at (files:path b))))
    (close b))
  (options:set! denote/notes:sort-keywords? #t))

(test "a template key no template has raises, and no buffer is made"
  (let ([count (length (buffers:all))])
    (check-raises assertion-violation? (denote/notes:create (list (cons 'template "none"))))
    (check-equal? count (length (buffers:all)))))

(define (content-rows)
  (filter (lambda (row) (assq 'content (car row)))
          (append (denote-test:cases "link-org") (denote-test:cases "link-markdown-yaml")
                  (denote-test:cases "link-markdown-toml") (denote-test:cases "link-text"))))

(test "a link to a note says its signature and title as Denote 4 was observed to, but a signature alone without spaces after it"
  (files-test:folder! "~/links")
  (options:set! denote/notes:folders '("~/links"))
  (for-each
    (lambda (row) (files-test:write-text! (string-append "~/links/" (value (car row) 'file)) (value (car row) 'content)))
    (content-rows))
  (denote/notes:refresh!)
  (for-each
    (lambda (kind type)
      (for-each
        (lambda (row)
          (let* ([file (value (car row) 'file)]
                 [note (denote/notes:note-at (home (string-append "links/" file)))])
            (check-equal?
              (cons file (if (string=? file "20240106T000000==s1.org")
                             (if (memq type '(org text)) "[[denote:20240106T000000][s1]]" "[s1](denote:20240106T000000)")
                             (cdr row)))
              (cons file (denote/notes:link-to note type)))))
        (filter (lambda (row) (assq 'content (car row))) (denote-test:cases (string-append "link-" kind)))))
    '("org" "text" "markdown-yaml" "markdown-toml")
    '(org text markdown-yaml markdown-toml))
  (options:set! denote/notes:folders '("~/n")))

(test "a link takes a description, or only the identifier, and the link-text option says what a link says"
  (files-test:write-text! "~/n/20240201T000000--target.org" "#+title: Target\n")
  (denote/notes:refresh!)
  (let ([note (denote/notes:note-at (home "n/20240201T000000--target.org"))])
    (check-equal? "[x](denote:20240201T000000)" (denote/notes:link-to note 'markdown-yaml "x"))
    (check-equal? "[[denote:20240201T000000]]" (denote/notes:link-to note 'org #f #t))
    (options:set! denote/notes:link-text (lambda (note) (string-upcase (denote/notes:note-title note))))
    (check-equal? "[[denote:20240201T000000][TARGET]]" (denote/notes:link-to note 'text))
    (options:unset! denote/notes:link-text)))

(test "two notes made at once take two identifiers, though neither is listed yet"
  (let* ([date (make-date 0 0 0 9 1 6 2024)]
         [made '()]
         [make (lambda (title)
                 (spawn-task
                   (lambda (restore)
                     (let ([b (denote/notes:create (list (cons 'title title) (cons 'date date)))])
                       (set! made (cons b made))))))])
    (let ([first (make "One")] [second (make "Two")])
      (join-task first)
      (join-task second))
    (check-equal? 2 (length made))
    (check-equal? '("20240601T090000" "20240601T090001")
                  (list-sort string<? (map (lambda (b) (substring (path-last (files:path b)) 0 15)) made)))
    (for-each close made)))
