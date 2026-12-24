#!tuna
(import (tuna) (test) (test-runner) (options) (outline) (markdown) (markdown-test source))

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)
(define faces markdown-test/source:faces)

(test "YAML between --- lines at the start is metadata, keys and values faced as markdown-mode faces them, and the text after it Markdown"
  (let ([b (settled (markdown-buffer "yaml.md" "---\ntitle: Sample\n- tags: x\nnot metadata\n---\n# H\n"))])
    (check-equal? '(("---" markdown.markup) ("title" variable) (": " markdown.markup) ("Sample" string) ("tags" variable)
                    (": " markdown.markup) ("x" string) ("---" markdown.markup) ("#" (markdown.markup.heading markup.heading.1)) ("H" markup.heading.1))
                  (faces b))
    (check-equal? '("H") (map outline:entry-name (outline:roots (outline:get b))))))

(test "TOML between +++ lines is metadata too, as tree-sitter-markdown reads it"
  (check-equal? '(("+++" markdown.markup) ("title " variable) ("= " markdown.markup) ("\"x\"" string) ("+++" markdown.markup))
                (faces (settled (markdown-buffer "toml.md" "+++\ntitle = \"x\"\n+++\n")))))

(test "--- not on the first line, or with no closing line, is Markdown, as markdown-mode reads it"
  (check-equal? '(("---" markdown.markup.rule) ("title: x" markup.heading.2) ("---" (markdown.markup.heading markup.heading.2)))
                (faces (settled (markdown-buffer "later.md" "\n---\ntitle: x\n---\n"))))
  (check-equal? '(("---" markdown.markup.rule))
                (faces (settled (markdown-buffer "open.md" "---\ntitle: x\n")))))

(test "with markdown:front-matter off, the first lines are Markdown: a rule and a heading"
  (options:set! markdown:front-matter #f)
  (check-equal? '(("---" markdown.markup.rule) ("title: x" markup.heading.2) ("---" (markdown.markup.heading markup.heading.2)))
                (faces (settled (markdown-buffer "off.md" "---\ntitle: x\n---\n"))))
  (options:set! markdown:front-matter #t))

(test "turning markdown:front-matter off reads an open buffer again"
  (let ([b (settled (markdown-buffer "again.md" "---\ntitle: x\n---\n"))])
    (check-equal? '(("---" markdown.markup) ("title" variable) (": " markdown.markup) ("x" string) ("---" markdown.markup)) (faces b))
    (options:set! markdown:front-matter #f)
    (test-runner:wait-until (lambda () (equal? '(("---" markdown.markup.rule) ("title: x" markup.heading.2) ("---" (markdown.markup.heading markup.heading.2))) (faces b))))
    (options:set! markdown:front-matter #t)))
