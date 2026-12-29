#!tuna
(import (tuna) (test) (markdown) (ion describe))

;; Answers in the shapes ion/describe gives, with text of the tests' own.
(define (signature active result . parts+args)
  `(("active" . ,active) ("result" . ,result)
    ("parts" . ,(list->vector (map (lambda (p) `(("text" . ,(car p)) ("name" . ,(cadr p)) ("marker" . ,(caddr p)))) (car parts+args))))
    ("args" . ,(list->vector (map (lambda (a) `(("name" . ,(car a)) ("type" . ,(cadr a)) ("fallback" . ,(caddr a)) ("marker" . #f)
                                               ("many" . ,(cadddr a)) ("optional" . ,(car (cddddr a)))))
                                  (cadr parts+args))))))

(define limit-command
  `(("path" . "num limit") ("package" . "num") ("name" . "limit")
    ("doc" . "Keeps x between lo and hi. Fails when lo > hi.\n\n- one *item*\n  wrapped\n- two\n\n  shown as code\nlo: the least value\nhi: the greatest value\nexample: num limit 9 0 5\n  => 5\n  => more\nsee: num wrap\nnote: x is | kept\n")
    ("grant" . "")
    ("signatures" . ,(vector (signature #t "i64" '(("x:i64" "x" #f) ("lo:i64" "lo" #f) ("hi:i64" "hi" #f))
                                        '(("x" "i64" "" #f #f) ("lo" "i64" "" #f #f) ("hi" "i64" "" #f #f)))
                             (signature #f "f64" '(("x:f64" "x" #f) ("lo:f64" "lo" #f) ("hi:f64" "hi" #f))
                                        '(("x" "f64" "" #f #f) ("lo" "f64" "" #f #f) ("hi" "f64" "" #f #f)))))
    ("schemas" . #()) ("argument" . "lo") ("reasons" . #())))

(test "a doc comment is prose blocks and fields: a field's indented lines continue it, a list item's join it, others are code"
  (let-values ([(blocks fields) (doc-comment (cdr (assoc "doc" limit-command)))])
    (check-equal? '((text "Keeps x between lo and hi. Fails when lo > hi.") (list "one *item* wrapped" "two") (code "shown as code")) blocks)
    (check-equal? '(("lo" "the least value") ("hi" "the greatest value") ("example" "num limit 9 0 5" "=> 5" "=> more")
                    ("see" "num wrap") ("note" "x is | kept"))
                  fields)))

(test "a command: its active signature, once, with the argument the cursor fills marked, its prose, an argument table described by the fields, its example, its other overloads, see and other fields"
  (check-equal?
    (string-append
      "**`num limit`** `x:i64` **`lo:i64`** `hi:i64` → `i64`\n\n"
      "Keeps x between lo and hi. Fails when lo \\> hi.\n\n"
      "- one \\*item\\* wrapped\n- two\n\n"
      "```ion\nshown as code\n```\n\n"
      "| Argument | Type | Description |\n| --- | --- | --- |\n"
      "| x | i64 |  |\n| **lo** | i64 | the least value |\n| hi | i64 | the greatest value |\n\n"
      "```ion\nnum limit 9 0 5\n=> 5\n=> more\n```\n\n"
      "Other overload:\n\n"
      "- `num limit` `x:f64` `lo:f64` `hi:f64` → `f64`\n\n"
      "See `num wrap`.\n\n"
      "**note**: x is \\| kept\n\n")
    (describe-markdown `(("token" ("text" . "limit") ("kind" . "Word")) ("command" . ,limit-command) ("focus" . "command")))))

(test "several other overloads are a tight list, so they take no more room than their lines"
  (define (overload type) (signature #f type `((,(string-append "x:" type) "x" #f)) `(("x" ,type "" #f #f))))
  (check-equal? "**`num sign`** → `i64`\n\nOther overloads:\n\n- `num sign` `x:f64` → `f64`\n- `num sign` `x:u8` → `u8`\n\n"
    (describe-markdown
      `(("token" ("text" . "sign") ("kind" . "Word"))
        ("command" ("path" . "num sign") ("signatures" . ,(vector (signature #t "i64" '() '()) (overload "f64") (overload "u8"))) ("argument" . ""))
        ("focus" . "command")))))

(test "a binding: its name and type and where it was set in one line, its value and how it fits the argument it fills"
  (define (binding fits outside mismatch)
    `(("token" ("text" . "$v") ("kind" . "Reference"))
      ("binding" ("name" . "v") ("line" . 3) ("value" . "(pick)") ("parameter" . #f) ("type" . "i64 | f64") ("argument" . "x")
                 ("accepts" . "i64") ("fits" . ,fits) ("outside" . ,outside) ("mismatch" . ,mismatch))
      ("focus" . "binding")))
  (check-equal? "**`$v`** `i64 | f64` · set at line 4\n\n```ion\n(pick)\n```\n\nFits `x`, which takes `i64`.\n\n"
                (describe-markdown (binding "i64" "" #f)))
  (check-equal? "**`$v`** `i64 | f64` · set at line 4\n\n```ion\n(pick)\n```\n\n`x` takes `i64`; of `i64 | f64` only `i64` fits, `f64` does not.\n\n"
                (describe-markdown (binding "i64" "f64" #f)))
  (check-equal? "**`$v`** `i64 | f64` · set at line 4\n\n```ion\n(pick)\n```\n\n`x` takes `i64`; `i64 | f64` does not fit.\n\n"
                (describe-markdown (binding "" "i64 | f64" #t))))

(test "a command's grant, optional and repeated arguments, a schema type in its argument's row, its result schema, other record schemas and its errors"
  (check-equal?
    (string-append
      "**`keys make`** `[kind:utf8 = plain]` `[extra:map]` `parts…` `seed:$seed` → `$key`\n\n"
      "Makes a key.\n\n"
      "| Argument | Type |\n| --- | --- |\n"
      "| kind | utf8 = plain |\n| extra | map, optional |\n| parts | any… |\n| seed | \\[i64\\] |\n\n"
      "#### Returns $key\n\nA key.\n\n| Member | Type |\n| --- | --- |\n| `kind` | plain \\| fancy |\n| `id` | utf8, optional |\n\n"
      "Needs the `entropy` grant.\n\n"
      "#### $options\n\n| Member | Type |\n| --- | --- |\n| `size` | i64 |\n\nOther members are allowed.\n\n"
      "#### Errors\n\n| Error | Class |\n| --- | --- |\n| `keys/badKind` | invalid |\n\n")
    (describe-markdown
      `(("token" ("text" . "make") ("kind" . "Word"))
        ("command" ("path" . "keys make") ("package" . "keys") ("name" . "make") ("doc" . "Makes a key.") ("grant" . "entropy")
                   ("signatures" . ,(vector (signature #t "$key" '(("[kind:utf8 = plain]" "kind" #f) ("[extra:map]" "extra" #f) ("parts…" "parts" #f) ("seed:$seed" "seed" #f))
                                                      '(("kind" "utf8" "plain" #f #t) ("extra" "map" "" #f #t) ("parts" "any" "" #t #f) ("seed" "$seed" "" #f #f)))))
                   ("schemas" . #((("name" . "key") ("doc" . "A key.") ("closed" . #t)
                                   ("fields" . #((("name" . "kind") ("type" . "plain | fancy")) (("name" . "id") ("type" . "utf8, optional")))))
                                  (("name" . "seed") ("doc" . "") ("type" . "[i64]"))
                                  (("name" . "options") ("doc" . "") ("closed" . #f) ("fields" . #((("name" . "size") ("type" . "i64")))))))
                   ("argument" . "") ("reasons" . #((("code" . "keys/badKind") ("class" . "invalid")))))
        ("focus" . "command")))))

(test "a keyword of a signature is code and never the marked argument, each part of the argument's name is marked, and brackets are text"
  (check-equal?
    "**`when`** `test:bool` **`arm`** \\[ `otherwise` **`arm`** \\] → `any`\n\nRuns arm.\n\n| Argument | Type | Description |\n| --- | --- | --- |\n| test | bool |  |\n| **arm** | any | what runs |\n\n"
    (describe-markdown
      `(("command" ("path" . "when") ("doc" . "Runs arm.\narm: what runs") ("grant" . "")
                   ("signatures" . #((("active" . #t) ("result" . "any")
                                      ("parts" . #((("text" . "test:bool") ("name" . "test") ("marker" . #f)) (("text" . "arm") ("name" . "arm") ("marker" . #f))
                                                   (("text" . "[") ("name" . "") ("marker" . #f)) (("text" . "otherwise") ("name" . "otherwise") ("marker" . #t))
                                                   (("text" . "arm") ("name" . "arm") ("marker" . #f)) (("text" . "]") ("name" . "") ("marker" . #f))))
                                      ("args" . #((("name" . "test") ("type" . "bool") ("fallback" . "") ("marker" . #f) ("many" . #f) ("optional" . #f))
                                                  (("name" . "arm") ("type" . "any") ("fallback" . "") ("marker" . #f) ("many" . #f) ("optional" . #f))
                                                  (("name" . "otherwise") ("type" . "word") ("fallback" . "") ("marker" . #t) ("many" . #f) ("optional" . #t))
                                                  (("name" . "arm") ("type" . "any") ("fallback" . "") ("marker" . #f) ("many" . #f) ("optional" . #f)))))))
                   ("schemas" . #()) ("argument" . "arm") ("reasons" . #()))))))

(test "a type, and a package with its commands and the packages below it"
  (check-equal? "**`#box`** type `box` of `geo`\n\nA box.\n\n"
                (describe-markdown '(("token" ("text" . "#box") ("kind" . "Tag")) ("type" ("name" . "box") ("tag" . "#box") ("package" . "geo") ("doc" . "A box.")) ("focus" . "type"))))
  (check-equal?
    (string-append
      "**`geo`** *package*\n\nShapes.\n\n| Command | Summary |\n| --- | --- |\n| `geo area` | The area. |\n\n"
      "#### geo box\n\nBoxes.\n\n| Command | Summary |\n| --- | --- |\n| `geo box grow` | Grows a box. |\n\n")
    (describe-markdown
      '(("package" ("path" . "geo") ("doc" . "Shapes.") ("commands" . #((("name" . "area") ("summary" . "The area."))))
                   ("packages" . #((("path" . "geo box") ("summary" . "Boxes.") ("commands" . #((("name" . "grow") ("summary" . "Grows a box.")))))))))))
  (check-equal? "" (describe-markdown '(("token" ("text" . "double") ("kind" . "Word")) ("focus" . "none")))))

(test "Markdown reads what it writes: a bar in code or in a table cell is text"
  (let ([blocks (markdown:blocks (describe-markdown
                                   '(("binding" ("name" . "v") ("line" . 0) ("value" . "1") ("parameter" . #t) ("type" . "a | b") ("argument" . "")
                                                ("schema" ("name" . "v") ("doc" . "") ("closed" . #t) ("fields" . #((("name" . "k") ("type" . "x | y")))))))))])
    (check-equal? '(rich-text:paragraph ((key . 0)) (rich-text:strong () (rich-text:code () "$v")) " " (rich-text:code () "a | b") " · parameter, line 1\n") (car blocks))
    (check-equal? '(rich-text:code-block ((key . 1) (language . "ion")) "1\n") (cadr blocks))
    (check-equal? '(rich-text:table-row ((key . 1)) (rich-text:table-cell ((key . 0)) (rich-text:code () "k") "\n")
                                        (rich-text:table-cell ((key . 1)) "x | y\n"))
                  (cadddr (list-ref blocks 3)))))

(define (command . fields)
  (describe-markdown `(("command" ("path" . "geo draw") ("doc" . ,(cdr (assoc "doc" fields))) ("grant" . "") ("signatures" . #()) ("schemas" . #())
                                  ("argument" . "") ("reasons" . ,(cdr (assoc "reasons" (append fields '(("reasons" . #()))))))))))

(define (kinds markdown) (map (lambda (b) (if (pair? b) (car b) b)) (markdown:blocks markdown)))

(test "code that holds backquotes stays whole: its fence, and the marks around it, are longer than any run in it"
  (check-equal? "**`geo draw`**\n\n````ion\ndraw\n```\n**not bold**\n````\n\n" (command '("doc" . "example: draw\n  ```\n  **not bold**")))
  (check-equal? '(rich-text:paragraph rich-text:code-block) (kinds (command '("doc" . "example: draw\n  ```\n  **not bold**"))))
  (check-equal? "**`geo draw`**\n\nSee ``` a``b ```, `` ` ``.\n\n" (command '("doc" . "see: a``b\nsee: `"))))

(test "a line break in a table's cell is a space"
  (check-equal? "**`geo`** *package*\n\n| Command | Summary |\n| --- | --- |\n| `geo a b` | One. Two. |\n\n"
    (describe-markdown '(("package" ("path" . "geo") ("doc" . "") ("commands" . #((("name" . "a\nb") ("summary" . "One.\nTwo.")))) ("packages" . #()))))))

(test "what the server leaves out leaves no empty code"
  (define (empty-code? s)
    (let loop ([i 0]) (and (< (+ i 1) (string-length s)) (or (string=? "``" (substring s i (+ i 2))) (loop (+ i 1))))))
  (check-equal? "**`#box`** type `box`\n\n" (describe-markdown '(("type" ("name" . "box") ("tag" . "#box")))))
  (check-equal? "**`#box`**\n\n" (describe-markdown '(("type" ("tag" . "#box")))))
  (check-equal? "**`$v`**\n\n`i64` does not fit `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("argument" . "x") ("outside" . "i64")))))
  (check-equal? "**`$v`** `i64`\n\nFits `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("type" . "i64") ("argument" . "x")))))
  (check-equal? "**`$v`**\n\nDoes not fit `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("argument" . "x") ("mismatch" . #t)))))
  (for-each
    (lambda (result) (check (not (empty-code? (describe-markdown result)))))
    '((("command" ("signatures" . #((("active" . #t) ("parts" . #((("name" . "x"))))  ("args" . #(()))) ())) ("doc" . "see:") ("reasons" . #(()))))
      (("command" ("path" . "a") ("schemas" . #((("fields" . #(()))))) ("signatures" . #((("parts" . #(())))))))
      (("package" ("commands" . #(())) ("packages" . #(()))))
      (("type")) (("binding" ("line" . 1))))))

(test "what a long doc comment allocates grows with its length, not with its square"
  (define (allocated start line count)
    (let ([doc (apply string-append start (map (lambda (i) line) (iota count)))] [before (sstats-bytes (statistics))])
      (command (cons "doc" doc))
      (- (sstats-bytes (statistics)) before)))
  (for-each
    (lambda (part) (check (< (/ (allocated (car part) (cdr part) 16000) (allocated (car part) (cdr part) 2000)) 16)))
    '(("" . "prose of a line\n") ("- item\n" . "  wrapped\n") ("" . "- item\n") ("" . "  code of a line\n") ("note: long\n" . "  more\n"))))

;; Entries are given in the shapes ion/describe and ion help --json give.
(define (entry . fields) `(("name" . "geo box") ("kind" . "command") ,@fields))

(define (entry-signature args result) `(("args" . ,(list->vector args)) ("result" . ,result)))

(define (argument name . fields) `(("name" . ,name) ,@fields))

(define (text-block s) `(("kind" . "text") ("body" . ,s)))

(define (plain-entry docs) (describe-markdown `(("entry" ("path" . "geo box") ("argument" . "") ("docs" . ,docs)))))

(test "an entry: its signature once, the summary right under it, its body, then a table of the arguments its docs describe"
  (check-equal?
    "**`geo box`** `w:i64` `h:i64` → `$box` *command*\n\nA box.\n\nIt has two sides.\n\n| Argument | Type | Description |\n| --- | --- | --- |\n| w | i64 | the width |\n| h | i64 |  |\n\n"
    (plain-entry
      (entry `("signatures" . ,(vector (entry-signature (list (argument "w" '("type" . "i64")) (argument "h" '("type" . "i64"))) "$box")))
        '("summary" . "A box.") `("body" . ,(vector (text-block "It has two sides.")))
        `("args" . ,(vector `(("name" . "w") ("body" . ,(vector (text-block "the width"))))))))))

(test "an argument table that would only repeat the signature is left out, and so is a missing section"
  (check-equal? "**`geo box`** `w:i64` → `i64` *command*\n\nA box.\n\n"
    (plain-entry
      (entry `("signatures" . ,(vector (entry-signature (list (argument "w" '("type" . "i64"))) "i64")))
        '("summary" . "A box.") '("body" . #()) '("args" . #()) '("examples" . #()) '("errors" . #()) '("see" . #())))))

(test "a signature shows the rest argument, defaults, optional arguments, repeated groups and, after a rest, named arguments"
  (define (line args) (car (string-split-lines (plain-entry (entry `("signatures" . ,(vector (entry-signature args ""))))))))
  (define (string-split-lines s) (let loop ([i 0]) (if (char=? (string-ref s i) #\newline) (list (substring s 0 i)) (loop (+ i 1)))))
  (check-equal? "**`geo box`** `name` `[size:i64 = 2]` `[tag]` `...rest` *command*"
    (line (list (argument "name") (argument "size" '("type" . "i64") '("default" . "2")) (argument "tag" '("optional" . #t))
                (argument "rest" '("many" . #t)))))
  (check-equal? "**`geo box`** `...rest` `key` *command*"
    (line (list (argument "rest" '("many" . #t)) (argument "key" '("named" . #t)))))
  (check-equal? "**`geo box`** `a` ... `key` *command*" (line (list (argument "a") (argument "key" '("named" . #t)))))
  (check-equal? "**`geo box`** `test:bool` \\[ `else` `arm` \\] *command*"
    (line (list (argument "test" '("type" . "bool"))
                `(("group" . ,(vector (argument "else" '("word" . #t)) (argument "arm" '("type" . "any")))) ("minimum" . 0) ("maximum" . 1))))))

(test "deprecated, experimental and draft entries say so, and an entry without a summary says it has no documentation"
  (check-equal? "**`geo box`** *command*\n\n> **Deprecated:** use `geo cube`\n\n*Experimental*\n\n*No documentation*\n\n"
    (plain-entry (entry '("deprecated" . "use `geo cube`") '("experimental" . #t))))
  (check-equal? "**`geo box`** *command*\n\n*Draft*\n\nA box.\n\n" (plain-entry (entry '("draft" . #t) '("summary" . "A box.")))))

(define (body . blocks) (plain-entry (entry '("summary" . "A box.") `("body" . ,(list->vector blocks)))))

(define head "**`geo box`** *command*\n\nA box.\n\n")

(test "an entry's text shows only its own marks: other Markdown in it is text, and a line break is a space but before an indented line"
  (check-equal? (string-append head "**bold** *it* ~~no~~ `a | b` `geo box` [a\\_b](https://x.test) 1 \\< 2\n\n")
    (body (text-block "**bold** *it* ~~no~~ `a | b` [[geo box]] [a_b](https://x.test) 1 < 2")))
  (check-equal? (string-append head "\\# no heading \\* no list\n\n") (body (text-block "# no heading * no list")))
  (check-equal? (string-append head "\\- a dash\n\n") (body (text-block "- a dash")))
  (check-equal? (string-append head "wrapped prose\\\n  an indented line\n\n") (body (text-block "wrapped\nprose\n  an indented line"))))

(test "sections, tables, lists, quotes, alerts and terms are Markdown"
  (check-equal? (string-append head "#### Sizes\n\n| Name | \\# |\n| :--- | ---: |\n| `tea` | 1 \\| 2 |\n\n")
    (body `(("kind" . "section") ("title" . "Sizes")
            ("body" . #((("kind" . "table") ("head" . #("Name" "#")) ("align" . #("left" "right")) ("rows" . #(#("`tea`" "1 | 2")))))))))
  (check-equal? (string-append head "1. one\n2. two\n\n   still two\n\n")
    (body `(("kind" . "list") ("start" . 1) ("items" . #((("body" . #((("kind" . "text") ("body" . "one")))))
                                                        (("body" . #((("kind" . "text") ("body" . "two")) (("kind" . "text") ("body" . "still two"))))))))))
  (check-equal? (string-append head "> said\n>\n> *Ada*\n\n> **note**\n>\n> careful\n\n")
    (body '(("kind" . "quote") ("by" . "Ada") ("body" . #((("kind" . "text") ("body" . "said")))))
          '(("kind" . "alert") ("name" . "note") ("body" . #((("kind" . "text") ("body" . "careful")))))))
  (check-equal? (string-append head "- **a**: one\n- **b**: two\n\n")
    (body '(("kind" . "terms") ("terms" . #((("name" . "a") ("body" . #((("kind" . "text") ("body" . "one")))))
                                           (("name" . "b") ("body" . #((("kind" . "text") ("body" . "two")))))))))))

(test "code is coloured as Ion only where it is Ion, and a block of a kind not known shows its text"
  (check-equal? (string-append head "```ion\nf 1\n```\n\n```\nls\n```\n\nnew words\n\nnew body\n\n")
    (body '(("kind" . "code") ("language" . "ion") ("text" . "f 1"))
          '(("kind" . "code") ("language" . "sh") ("text" . "ls"))
          '(("kind" . "hologram") ("text" . "new words"))
          '(("kind" . "poem") ("body" . "new body")))))

(test "examples show ;; => their result, error or match, share a block until one has a title, and more than one block is headed"
  (define (example . fields) `(("kind" . "example") ,@fields))
  (check-equal? (string-append head "```ion\nf 1\n;; => 2\n```\n\n")
    (plain-entry (entry '("summary" . "A box.") `("examples" . ,(vector (example '("body" . "f 1") '("result" . "2")))))))
  (check-equal?
    (string-append head "#### Examples\n\n```ion\nf 1\n;; => error invalid\nf 2\n;; => a value that matches i64\n```\n\nTwo lines\n\n```ion\ng\n;; => a\n;;    b\n```\n\n")
    (plain-entry (entry '("summary" . "A box.")
                   `("examples" . ,(vector (example '("body" . "f 1") '("error" . "invalid")) (example '("body" . "f 2") '("matches" . "i64"))
                                           (example '("title" . "Two lines") '("body" . "g") '("result" . "a\nb"))))))))

(test "errors, fields, see also, linked from, used in, since, why, guide and a module's names; one error or field takes one line"
  (check-equal?
    (string-append head "**Field** `x`: across\n\n**Error** `invalid`: too small\n\n"
      "Why? `speed`\\\nGuide: `boxes`\\\nNames `geo a`, `geo b`\\\nSee also `geo cube`\\\nLinked from `geo`\\\nUsed in `a.ion`\\\nSince 2026\n\n")
    (plain-entry
      (entry '("summary" . "A box.")
        `("fields" . ,(vector `(("name" . "x") ("body" . ,(vector (text-block "across"))))))
        `("errors" . ,(vector `(("name" . "invalid") ("body" . ,(vector (text-block "too small"))))))
        '("why" . "speed") '("guide" . "boxes") '("names" . #("geo a" "geo b")) '("see" . #("geo cube")) '("linkedFrom" . #("geo"))
        '("files" . #("a.ion")) '("since" . "2026"))))
  (check-equal? (string-append head "#### Errors\n\n| Error | Description |\n| --- | --- |\n| `a` | one |\n| `b` | two |\n\n")
    (plain-entry (entry '("summary" . "A box.")
                   `("errors" . ,(vector `(("name" . "a") ("body" . ,(vector (text-block "one")))) `(("name" . "b") ("body" . ,(vector (text-block "two"))))))))))

(test "an entry replaces the doc comment for the same command; another command's stays"
  (define result
    `(("entry" ("path" . "geo box") ("argument" . "") ("docs" . ,(entry '("summary" . "The entry."))))
      ("command" ("path" . "geo box") ("doc" . "The comment.") ("signatures" . #()))))
  (check-equal? "**`geo box`** *command*\n\nThe entry.\n\n" (describe-markdown result))
  (check-equal? "**`geo box`** *command*\n\nThe entry.\n\n---\n\n**`set`**\n\nThe comment.\n\n"
    (describe-markdown `(,(assoc "entry" result) ("command" ("path" . "set") ("doc" . "The comment.") ("signatures" . #()))))))

(test "a doc comment's args: and fields: groups are its arguments' and fields' descriptions, and errors: a table, continued lines included"
  (check-equal?
    (string-append "**`geo box`** `w` `h`\n\nA box.\n\n| Argument | Description |\n| --- | --- |\n| w | how wide it is |\n| h | how high |\n\n"
                   "**Field** `area`: width by height\n\n#### Errors\n\n| Error | Description |\n| --- | --- |\n| `geo/small` | too small |\n| `geo/big` | too big |\n\n")
    (describe-markdown
      `(("command" ("path" . "geo box")
                   ("doc" . "A box.\n\nargs:\n  w: how wide\n    it is\n  h: how high\n\nfields:\n  area: width by height\n\nerrors:\n  geo/small: too small\n  geo/big: too big")
                   ("signatures" . ,(vector (signature #t "" '(("w" "w" #f) ("h" "h" #f)) '(("w" "" "" #f #f) ("h" "" "" #f #f)))))
                   ("argument" . "") ("schemas" . #()) ("reasons" . #()))))))

(define (runtime name value) `("runtime" ("name" . ,name) ("value" . ,value)))

(define (leaf type value) `(("type" . ,type) ("text" . ,value)))

(test "a $name's current session value shows in place of an equal expression, and maps and lists as an indented list, cut where the server cut it"
  (define (binding name value) `("binding" ("name" . ,name) ("type" . "i64") ("line" . 0) ("value" . ,value)))
  (check-equal? "**`$n`** `i64` · set at line 1\n\n```ion\n(pick)\n```\n\nCurrent session value `36`\n\n"
    (describe-markdown `(,(binding "n" "(pick)") ,(runtime "n" (leaf "i64" "36")))))
  (check-equal? "**`$n`** `i64` · set at line 1\n\nCurrent session value `36`\n\n"
    (describe-markdown `(,(binding "n" "36") ,(runtime "n" (leaf "i64" "36")))))
  (check-equal?
    (string-append "**`$m`** `map`\n\nCurrent session value\n\n- `tea` `2`\n- `box` *map*\n  - `sizes` *list*\n    - `0` `small`\n    - … *preview truncated*\n  - `price` `31`\n  - `none` `#{}`\n\n")
    (describe-markdown
      `(,(runtime "m" `(("type" . "map")
                        ("children" . ,(vector `(("key" . "tea") ("value" . ,(leaf "i64" "2")))
                                               `(("key" . "box") ("value" ("type" . "map")
                                                                        ("children" . ,(vector `(("key" . "sizes") ("value" ("type" . "list") ("truncated" . #t)
                                                                                                                         ("children" . ,(vector `(("key" . 0) ("value" . ,(leaf "utf8" "small")))))))
                                                                                               `(("key" . "price") ("value" . ,(leaf "i64" "31")))
                                                                                               `(("key" . "none") ("value" ("type" . "map") ("children" . #()))))))))))))))
  (check-equal? "**`$e`** `list`\n\nCurrent session value `[]`\n\n"
    (describe-markdown `(,(runtime "e" '(("type" . "list") ("children" . #())))))))

(define (docs-of result hover) (call-with-values (lambda () (describe-docs result hover)) list))

(define clamp-result
  `(("focus" . "command")
    ("entry" ("path" . "num limit") ("argument" . "") ("docs" . ,(entry '("summary" . "Keeps x.") `("signatures" . ,(vector (entry-signature (list (argument "x" '("type" . "i64"))) "i64"))))))))

(define clamp-docs "**`num limit`** `x:i64` → `i64` *command*\n\nKeeps x.\n\n")

(test "where the hover says what ion/describe says, its words are left out, its result type kept when the signature does not say it, and the echo is the signature"
  (check-equal? (list clamp-docs "num limit x:i64 → i64")
    (docs-of clamp-result "```ion\nnum limit x:i64 -> i64\n```\n\nKeeps x.\n\nResult type i64"))
  (check-equal? (list (string-append clamp-docs "Result type `u8`\n\n") "num limit x:i64 → i64")
    (docs-of clamp-result "```ion\nnum limit x:i64 -> i64\n```\n\nKeeps x.\n\nResult type u8")))

(test "where the hover speaks of something ion/describe does not, both show, the hover first"
  (check-equal? (list (string-append "```ion\ndouble x\n```\n\nNo documentation\n\n---\n\n" clamp-docs) "double x")
    (docs-of clamp-result "```ion\ndouble x\n```\n\nNo documentation")))

(test "where ion/describe has nothing, the hover's result type is all there is; with neither there is no doc"
  (check-equal? '("Result type utf8" "Result type utf8") (docs-of '(("focus" . "none")) "Result type utf8"))
  (check-equal? '(#f #f) (docs-of '(("focus" . "none")) #f))
  (check-equal? '(#f #f) (docs-of #f "")))

(define (part text name) `(("text" . ,text) ("name" . ,name)))

(test "the echo of a signature with a group has no space inside its brackets"
  (define parts (vector (part "test:bool" "test") (part "[" "") (part "else" "else") (part "arm" "arm") (part "]" "")))
  (define signature `(("active" . #t) ("result" . "i64") ("args" . #()) ("parts" . ,parts)))
  (check-equal? "num pick test:bool [else arm] → i64"
    (cadr (docs-of `(("focus" . "command") ("command" ("path" . "num pick") ("signatures" . ,(vector signature)))) #f))))

(test "the echo of a binding in focus is its name, type and current value"
  (check-equal? "$n i64 = 36"
    (cadr (docs-of `(("focus" . "binding") ("binding" ("name" . "n") ("type" . "i64") ("value" . "(pick)")) ,(runtime "n" (leaf "i64" "36"))) #f))))
