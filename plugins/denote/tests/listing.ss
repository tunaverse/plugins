#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (views) (layout) (files) (files-test) (dired)
        (denote) (denote notes) (denote-test commands))

(denote-test/commands:setup!)

(define (write! name) (denote-test/commands:write! name "x\n"))

(write! "20240101T000000==1a--a-title__one_two.md")
(write! "@@abc--odd.txt")
(write! "plain.md")
(files-test:folder! "~/n/20240102T000000--folder")
(denote/notes:refresh!)

(files-test:folder! "~/other")
(files-test:write-text! "~/other/20240101T000000--outside.md" "x\n")

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (parts listing)
  (let ([doc (buffers:document listing)])
    (map (lambda (span) (list (document:text doc (car span) (cadr span)) (cdr (assq 'face (caddr span)))))
         (buffers:spans (buffers:layer listing 'denote/marks:listed-names) 0 (document:length doc)))))

(test "in a listing under a note folder each part of a note's name is coloured, the text unchanged, and other names are not"
  (let ([listing (dired:visit (files-test:expand "~/n"))])
    (check-equal?
      '(("20240101T000000" denote.identifier) ("==" denote.delimiter) ("1a" denote.signature)
        ("--" denote.delimiter) ("a-title" denote.title) ("__" denote.delimiter) ("one" denote.keyword)
        ("_" denote.delimiter) ("two" denote.keyword)
        ("@@" denote.delimiter) ("abc" denote.identifier) ("--" denote.delimiter) ("odd" denote.title))
      (parts listing))
    (check-equal? '("20240101T000000==1a--a-title__one_two.md" "20240102T000000--folder" "@@abc--odd.txt" "plain.md")
                  (map (lambda (entry) (path-last (dired:entry-path entry))) (dired:entries listing)))
    (check-equal? "20240101T000000==1a--a-title__one_two.md"
                  (let ([entry (car (dired:entries listing))])
                    (document:text (buffers:document listing) (+ (document:node-start entry) 1)
                                   (- (document:node-end entry) 2))))))

(test "a listing outside the note folders is not coloured"
  (check-equal? '() (parts (dired:visit (files-test:expand "~/other")))))

(test "a listing read again colours what is there then"
  (let ([listing (dired:visit (files-test:expand "~/n"))])
    (delete-file (denote-test/commands:home "@@abc--odd.txt"))
    (dired:refresh listing)
    (check-equal? 9 (length (parts listing)))))
