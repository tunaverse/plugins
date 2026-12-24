#!tuna
(import (tuna) (test) (test-runner) (files paths) (files attributes) (files reading) (files-test))

(files-test:folder! "~/d")
(files-test:folder! "~/d/folder")
(files-test:write-text! "~/d/file" "f\n")
(files-test:write-text! "~/d/folder/inside" "i\n")
(files-test:symlink! "~/d/folder" "~/d/to-folder")
(files-test:symlink! "~/d/file" "~/d/to-file")
(files-test:symlink! "~/d/to-folder" "~/d/to-link-to-folder")
(files-test:symlink! "~/d/to-file" "~/d/to-link-to-file")
(files-test:symlink! "~/d/nowhere" "~/d/dangling")
(files-test:symlink! "~/d/loop" "~/d/loop")
(files-test:symlink! "~/d" "~/d/to-own-folder")

(define entries (vector->list (folder-read-entries (read-folder (string-append (true-path "~/d") "/")))))

(define (named? predicate) (list-sort string<? (map listed-name (filter predicate entries))))

(test "listed-folder? is true for a folder and for a link that leads to one, directly or through links"
  (check-equal? '("." ".." "folder" "to-folder" "to-link-to-folder" "to-own-folder") (named? listed-folder?)))

(test "listed-broken? is true for a link that leads nowhere, and for no other entry"
  (check-equal? '("dangling" "loop") (named? listed-broken?)))

(test "the attributes of a link to a folder are the link's own"
  (check-equal? '("dangling" "loop" "to-file" "to-folder" "to-link-to-file" "to-link-to-folder" "to-own-folder")
    (named? (lambda (e) (eq? (file-attributes-type (listed-attributes e)) (file-type link))))))

(test "folder-fullness tells a folder that holds files from an empty one, and is #f for a link, a file and a missing path"
  (files-test:folder! "~/d/empty")
  (check-equal? '(full empty #f #f #f)
    (map (lambda (path) (folder-fullness (files-test:expand path))) '("~/d/folder" "~/d/empty" "~/d/file" "~/d/to-folder" "~/d/none"))))

(define c-geteuid (begin (load-shared-object #f) (foreign-procedure "geteuid" () unsigned-32)))

(if (zero? (c-geteuid))
    (test-runner:skip-test "folder-fullness of a folder that cannot be read" "root may read any folder")
    (test "folder-fullness says when a folder cannot be read"
      (files-test:set-mode! "~/d/empty" #o300)
      (let ([fullness (folder-fullness (files-test:expand "~/d/empty"))])
        (files-test:set-mode! "~/d/empty" #o700)
        (check-equal? 'unreadable fullness))))

(test "a folder that cannot be read comes back as a failure, whose condition says whether it is missing"
  (let ([missing (read-folder (files-test:expand "~/none/"))] [file (read-folder (files-test:expand "~/d/file"))])
    (check (and (failure? missing) (failure? file)))
    (check-equal? '(#t #f) (map (lambda (f) (i/o-file-does-not-exist-error? (failure-base-condition f values))) (list missing file)))))
