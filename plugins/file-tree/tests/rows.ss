(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (ask) (tables) (commands) (buffers) (views) (layout) (files) (files attributes) (ui)
        (file-operations) (file-tree) (files-test) (file-tree-test))

(define make! file-tree-test:make!)
(define write! files-test:write-text!)
(define shown file-tree-test:shown)
(define wait-shown file-tree-test:wait-shown)
(define press! file-tree-test:press!)
(define go! file-tree-test:go!)
(define plant! file-tree-test:plant!)

(define touch (begin (load-shared-object #f) (foreign-procedure "utimes" (string u8*) int)))

;; Two timevals, access and modification, of two 64-bit numbers each.
(define (age! path seconds)
  (let ([times (make-bytevector 32 0)] [then (- (time-second (current-time)) seconds)])
    (for-each (lambda (at) (bytevector-s64-native-set! times at then)) '(0 16))
    (assert (= 0 (touch (files-test:expand path) times)))))

(define (names b) (map path-last (shown b)))

(define (wait-names b expected) (test-runner:wait-for-value expected (lambda () (names b))) (file-tree-test:quiet!))

(define (set-option! b option value) (buffers:with-buffer b (options:set-local! option value)))

(make! "~/o/Zoo/" "~/o/beta/")
(write! "~/o/a.txt" "12345")
(write! "~/o/B.md" "1")
(write! "~/o/c.txt" "123")
(for-each age! '("~/o/a.txt" "~/o/B.md" "~/o/c.txt" "~/o/Zoo" "~/o/beta") '(100 300 200 400 500))

(define o (plant! "Orders" '("~/o") '("~/o/beta" "~/o/Zoo" "~/o/a.txt" "~/o/B.md" "~/o/c.txt")))

(test "folders come first, and names are ordered without regard to case; each order and s sort the tree again"
  (set-option! o file-tree:sort (file-tree:sorting time))
  (wait-names o '("Zoo" "beta" "a.txt" "c.txt" "B.md"))
  (set-option! o file-tree:sort (file-tree:sorting size))
  (test-runner:wait-for-value '("a.txt" "c.txt" "B.md") (lambda () (list-tail (names o) 2)))
  (set-option! o file-tree:sort (file-tree:sorting extension))
  (wait-names o '("beta" "Zoo" "B.md" "a.txt" "c.txt"))
  (set-option! o file-tree:folders-first? #f)
  (set-option! o file-tree:sort (file-tree:sorting name))
  (wait-names o '("a.txt" "B.md" "beta" "c.txt" "Zoo"))
  (press! "s")
  (wait-names o '("a.txt" "c.txt" "B.md" "Zoo" "beta"))
  (press! "s")
  (wait-names o '("a.txt" "B.md" "beta" "c.txt" "Zoo"))
  (options:set! ask:line-reader (files-test:answer "extension"))
  (press! "C-u s")
  (wait-names o '("beta" "Zoo" "B.md" "a.txt" "c.txt"))
  (check-equal? (file-tree:sorting name) (file-tree:sort)))

(make! "~/n/dir10/" "~/n/dir9/" "~/n/file10" "~/n/File3" "~/n/file2" "~/n/file02" "~/n/file1")

(test "names with numbers are in the order of the numbers, folders too, and so are rows an order finds equal"
  (let ([b (plant! "Numbers" '("~/n") '("~/n/dir9" "~/n/dir10" "~/n/file1" "~/n/file2" "~/n/file02" "~/n/File3" "~/n/file10"))])
    (for-each age! '("~/n/file10" "~/n/File3" "~/n/file2" "~/n/file02" "~/n/file1" "~/n/dir9" "~/n/dir10") '(100 100 100 100 100 100 100))
    (set-option! b file-tree:sort (file-tree:sorting extension))
    (press! "g")
    (check-equal? '("dir9" "dir10" "file1" "file2" "file02" "File3" "file10") (names b))))

(make! "~/h/.git/" "~/h/.hg/" "~/h/.svn/" "~/h/.DS_Store" "~/h/.#lock" "~/h/#auto#" "~/h/.env" "~/h/#1.txt" "~/h/x.txt" "~/h/drop.me")

(test "version control folders, .DS_Store and Emacs's lock and auto-save files are left out; C-x M-o shows them, and a marked one stays"
  (let ([b (plant! "Hidden" '("~/h") '("~/h/#1.txt" "~/h/.env" "~/h/drop.me" "~/h/x.txt"))])
    (press! "C-x M-o")
    (wait-names b '(".git" ".hg" ".svn" "#1.txt" "#auto#" ".#lock" ".DS_Store" ".env" "drop.me" "x.txt"))
    (go! "~/h/.hg")
    (press! "m d")
    (check-equal? '(("~/h/.hg") ("~/h/.svn")) (list (file-tree-test:marked b #\*) (file-tree-test:marked b #\D)))
    (press! "C-x M-o")
    (wait-names b '(".hg" ".svn" "#1.txt" ".env" "drop.me" "x.txt"))
    (press! "U g")
    (wait-names b '("#1.txt" ".env" "drop.me" "x.txt"))))

(test "file-tree:omitted takes entries of the user's, given a path and its attributes"
  (let ([b (file-tree:buffer "Hidden")])
    (define (drop? path attributes) (and (string=? (path-last path) "drop.me") (= 8 (file-attributes-size attributes))))
    (hooks:add! file-tree:omitted drop?)
    (hooks:remove! file-tree:omitted file-tree:default-omitted?)
    (press! "g")
    (wait-names b '(".git" ".hg" ".svn" "#1.txt" "#auto#" ".#lock" ".DS_Store" ".env" "x.txt"))
    (hooks:remove! file-tree:omitted drop?)
    (hooks:add! file-tree:omitted file-tree:default-omitted?)))

(make! "~/l/real/x.txt" "~/l/file.txt")
(files-test:symlink! "~/l/real" "~/l/into")
(files-test:symlink! "~/l" "~/l/real/up")
(files-test:symlink! "~/l/nowhere" "~/l/lost")
(files-test:symlink! "~/l/file.txt" "~/l/other.txt")

(test "a link to a folder opens under its own name, one that leads back above opens a level at a time, and a dangling one is a leaf"
  (let ([b (plant! "Links" '("~/l") '("~/l/into" "~/l/real" "~/l/file.txt" "~/l/lost" "~/l/other.txt"))])
    (go! "~/l/into")
    (press! "TAB")
    (wait-shown b '("~/l/into" "~/l/into/up" "~/l/into/x.txt" "~/l/real" "~/l/file.txt" "~/l/lost" "~/l/other.txt"))
    (go! "~/l/into/up")
    (press! "TAB")
    (wait-shown b '("~/l/into" "~/l/into/up" "~/l/into/up/into" "~/l/into/up/real" "~/l/into/up/file.txt" "~/l/into/up/lost"
                    "~/l/into/up/other.txt" "~/l/into/x.txt" "~/l/real" "~/l/file.txt" "~/l/lost" "~/l/other.txt"))
    (press! "g")
    (check-equal? 12 (length (shown b)))
    (go! "~/l/lost")
    (press! "TAB")
    (check-equal? 12 (length (shown b)))
    (let ([drawn (map (lambda (name) (cons (test-user:element-attribute name "title") (test-user:element-attribute name "data-face")))
                      (test-user:elements (test-user:screen) "file-tree-name"))])
      (check-equal? '("file-tree.broken-link" #f)
        (map (lambda (path target) (cdr (assoc (string-append path " → " (files-test:expand target)) drawn)))
             '("~/l/lost" "~/l/other.txt") '("~/l/nowhere" "~/l/file.txt"))))))

(define broken "~/b/two\nlines.txt")

(write! (begin (make! "~/b/") broken) "text\n")
(make! "~/b/dir\nline/in.txt")

(test "a name with a line break is one row, opens, is renamed and is deleted"
  (let ([b (plant! "Breaks" '("~/b") (list "~/b/dir\nline" broken))])
    (check-equal? '("dir\\nline" "two\\nlines.txt") (file-tree-test:labels b))
    (go! "~/b/dir\nline")
    (press! "TAB")
    (wait-shown b (list "~/b/dir\nline" "~/b/dir\nline/in.txt" broken))
    (go! broken)
    (press! "RET")
    (file-tree-test:wait-visiting broken)
    (check-equal? "text\n" (files-test:text (file-tree-test:shown-buffer)))
    (layout:switch-to-buffer b)
    (file-tree-test:wait-at broken)
    (options:set! ask:file-name-reader (files-test:answer "~/b/one\nmore.txt"))
    (press! "R")
    (wait-shown b '("~/b/dir\nline" "~/b/dir\nline/in.txt" "~/b/one\nmore.txt"))
    (check-equal? "~/b/one\nmore.txt" (file-tree-test:at))
    (options:set! file-operations:deletion-confirmer (files-test:answer #t))
    (press! "D")
    (wait-shown b '("~/b/dir\nline" "~/b/dir\nline/in.txt"))))

(make! "~/v/real/x.txt" "~/v/other/deep/y.txt")
(files-test:symlink! "~/v" "~/v/real/up")
(files-test:symlink! "~/v/other" "~/v/real/side")
(files-test:symlink! "~/v/real" "~/v/other/back")

(test "1 to 4 show the tree down to a level, through a link to another folder and not one that leads back; S-TAB closes everything, and again does nothing"
  (let ([b (plant! "Levels" '("~/v") '("~/v/other" "~/v/real"))])
    (press! "2")
    (wait-shown b '("~/v/other" "~/v/other/back" "~/v/other/deep" "~/v/real" "~/v/real/side" "~/v/real/up" "~/v/real/x.txt"))
    (press! "1")
    (wait-shown b '("~/v/other" "~/v/real"))
    (press! "3")
    (wait-shown b '("~/v/other" "~/v/other/back" "~/v/other/back/side" "~/v/other/back/up" "~/v/other/back/x.txt" "~/v/other/deep"
                    "~/v/other/deep/y.txt" "~/v/real" "~/v/real/side" "~/v/real/side/back" "~/v/real/side/deep" "~/v/real/up" "~/v/real/x.txt"))
    (press! "S-TAB")
    (wait-shown b '("~/v/other" "~/v/real"))
    (check-equal? '() (map condition-message (test-runner:reports-during (lambda () (press! "S-TAB")))))
    (check-equal? 2 (length (shown b)))))

(make! "~/k/dir/" "~/k/plain" "~/k/run")
(files-test:set-mode! "~/k/run" #o755)
(files-test:symlink! "~/k/dir" "~/k/link")

(test "* /, * @ and * * mark the folders, links and executables shown, and C-u unmarks them"
  (let ([b (plant! "Kinds" '("~/k") '("~/k/dir" "~/k/link" "~/k/plain" "~/k/run"))])
    (define (marking keys) (files-test:take-said!) (press! "U") (press! keys) (list (file-tree-test:marked b #\*) (files-test:take-said!)))
    (check-equal? '(("~/k/dir") ("1 folder marked")) (marking "* /"))
    (check-equal? '(("~/k/link") ("1 symbolic link marked")) (marking "* @"))
    (check-equal? '(("~/k/run") ("1 executable file marked")) (marking "* *"))
    (press! "C-u * *")
    (check-equal? '(() ("1 executable file unmarked")) (list (file-tree-test:marked b #\*) (files-test:take-said!)))))

(test "each command of a tree is offered by M-x in trees alone, but those that work anywhere"
  (check (for-all (lambda (command) (equal? (list file-tree:mode) (tables:ref commands:command-modes command #f)))
                  (list file-tree:refresh file-tree:find-file file-tree:find-file-other-view file-tree:display-file file-tree:unpin-folder file-tree:sort-by
                        file-tree:toggle-omit file-tree:flag-deletion file-tree:delete-flagged file-tree:mark-folders file-tree:mark-links
                        file-tree:mark-executables)))
  (check-equal? '(#f #f #f) (map (lambda (command) (tables:ref commands:command-modes command #f))
                                 (list file-tree:show file-tree:reveal-file file-tree:pin-folder))))
