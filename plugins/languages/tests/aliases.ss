#!tuna
(import (tuna) (test) (languages) (tables)
        (c) (chez-scheme) (clojure) (cpp) (css) (d2) (dingo) (djot) (dockerfile) (dotenv) (dust) (emacs-lisp) (fish)
        (gitattributes) (gitignore) (go) (hcl) (html) (ini) (javascript) (json-language) (kdl) (lua) (makefile) (markdown)
        (nix) (python) (racket) (ron) (rust) (scribble) (sh-script) (sql) (ssh-config) (swift) (templ) (text) (toml)
        (typescript) (typst) (xml) (yaml) (zig))

(define claims
  (apply append
    (map (lambda (entry) (map (lambda (alias) (cons (string-downcase alias) (car entry))) (cdr entry)))
         (tables:entries languages:aliases))))

(define identifiers (map car (tables:entries languages:mode)))

(test "no alias of the shipped languages is claimed twice or is another language's identifier"
  (check-equal? '()
                (filter (lambda (claim) (exists (lambda (other) (and (string=? (car other) (car claim)) (not (eq? other claim)))) claims))
                        claims))
  (check-equal? '() (filter (lambda (claim) (member (car claim) identifiers)) claims)))

(test "a code block's usual names stand for the shipped languages"
  (check-equal? '("python" "shellscript" "shellscript" "javascript" "typescript" "typescriptreact" "yaml" "cpp" "rust"
                  "go" "markdown" "sql" "plaintext")
                (map languages:of-name '("py" "bash" "sh" "js" "ts" "tsx" "yml" "C++" "rs" "golang" "md" "sqlite" "text"))))
