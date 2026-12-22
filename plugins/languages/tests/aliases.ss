(import (tuna) (test) (languages) (tables)
        (c) (chez-scheme) (clojure) (cpp) (css) (dockerfile) (dotenv) (dust) (gitattributes) (gitignore) (go) (hcl) (html)
        (ini) (javascript) (json-language) (kdl) (lua) (makefile) (markdown) (nix) (python) (ron) (rust) (sh-script) (sql)
        (ssh-config) (templ) (text) (toml) (typescript) (typst) (xml) (yaml))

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
