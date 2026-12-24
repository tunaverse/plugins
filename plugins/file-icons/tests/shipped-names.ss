#!tuna
(import (tuna) (test) (tables) (icons) (codicons) (material-icons) (auto-mode) (mode-icons) (file-icons)
        (c) (chez-scheme) (clojure) (cpp) (css) (d2) (dingo) (djot) (dockerfile) (dotenv) (dust) (emacs-lisp) (fish)
        (gitattributes) (gitignore) (go) (hcl) (html) (ini) (javascript) (json-language) (kdl) (lua) (makefile)
        (markdown) (nix) (python) (racket) (ron) (rust) (scribble) (sh-script) (sql) (ssh-config) (swift) (templ) (text)
        (toml) (typescript) (typst) (xml) (yaml) (zig) (diff-mode))

(define shipped (tables:entries file-icons:names))

(define (sample pattern)
  (list->string (map (lambda (c) (if (char=? c #\*) #\x c)) (string->list pattern))))

(test "the example configuration's sets draw every icon file-icons gives, and a plain file and folder where it gives none"
  (check-equal? '() (filter (lambda (entry) (not (icons:has-file-icon? (cdr entry)))) shipped))
  (check-equal? '(#f folder folder) (list (file-icons:for-file "x") (file-icons:for-folder "x" #f) (file-icons:for-folder "x" #t)))
  (check (for-all icons:has? '(file folder))))

(test "each entry gives its icon to a file it names, and one other than its mode's"
  (check-equal? (map cdr shipped) (map (lambda (entry) (file-icons:for-file (sample (car entry)))) shipped))
  (check-equal? '()
    (filter (lambda (entry) (eq? (cdr entry) (mode-icons:for-mode (auto-mode:mode-for-name (sample (car entry)))))) shipped)))

(test "a file with no entry takes its language's icon"
  (check-equal? '(python markdown toml dockerfile)
                (map file-icons:for-file '("main.py" "notes.md" "Cargo.toml" "Dockerfile"))))

(test "Stardust's .ron files take no icon of Rust's"
  (check-equal? #f (file-icons:for-file "x.ron")))

(define shipped-folders (tables:entries file-icons:folder-names))

(test "each folder entry gives an icon the example's sets draw, open or closed, to a folder that has no picture by its own name"
  (check-equal? '() (filter (lambda (entry) (not (icons:has-file-icon? (cdr entry)))) shipped-folders))
  (check-equal? (map cdr shipped-folders) (map (lambda (entry) (file-icons:for-folder (car entry) #f)) shipped-folders))
  (check-equal? (map cdr shipped-folders) (map (lambda (entry) (file-icons:for-folder (car entry) #t)) shipped-folders))
  (check-equal? '()
    (filter (lambda (entry) (icons:has-file-icon? (string->symbol (string-append "folder-" (path-last (car entry)))))) shipped-folders))
  (check-equal? '(folder-git folder-test folder-node folder-gh-workflows folder-images)
    (map (lambda (name) (file-icons:for-folder name #f)) '("/p/.git" "tests" "node_modules" "/p/.github/workflows/" "Pictures"))))
