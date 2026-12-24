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

(test "a command: its active signature with the argument the cursor fills marked, its other overloads, prose, an argument table described by the fields, examples, see and other fields"
  (check-equal?
    (string-append
      "### num limit\n\n"
      "`num limit` `x:i64` **`lo:i64`** `hi:i64` → `i64`\n\n"
      "Other overload:\n\n"
      "- `num limit` `x:f64` `lo:f64` `hi:f64` → `f64`\n\n"
      "Keeps x between lo and hi. Fails when lo \\> hi.\n\n"
      "- one \\*item\\* wrapped\n- two\n\n"
      "```ion\nshown as code\n```\n\n"
      "| Argument | Type | Description |\n| --- | --- | --- |\n"
      "| x | i64 |  |\n| **lo** | i64 | the least value |\n| hi | i64 | the greatest value |\n\n"
      "#### Example\n\n```ion\nnum limit 9 0 5\n=> 5\n=> more\n```\n\n"
      "See `num wrap`.\n\n"
      "**note**: x is \\| kept\n\n")
    (describe-markdown `(("token" ("text" . "limit") ("kind" . "Word")) ("command" . ,limit-command) ("focus" . "command")))))

(test "several other overloads are a tight list, so they take no more room than their lines"
  (define (overload type) (signature #f type `((,(string-append "x:" type) "x" #f)) `(("x" ,type "" #f #f))))
  (check-equal? "### num sign\n\n`num sign` → `i64`\n\nOther overloads:\n\n- `num sign` `x:f64` → `f64`\n- `num sign` `x:u8` → `u8`\n\n"
    (describe-markdown
      `(("token" ("text" . "sign") ("kind" . "Word"))
        ("command" ("path" . "num sign") ("signatures" . ,(vector (signature #t "i64" '() '()) (overload "f64") (overload "u8"))) ("argument" . ""))
        ("focus" . "command")))))

(test "a binding: its type, where it was set, its value and how it fits the argument it fills"
  (define (binding fits outside mismatch)
    `(("token" ("text" . "$v") ("kind" . "Reference"))
      ("binding" ("name" . "v") ("line" . 3) ("value" . "(pick)") ("parameter" . #f) ("type" . "i64 | f64") ("argument" . "x")
                 ("accepts" . "i64") ("fits" . ,fits) ("outside" . ,outside) ("mismatch" . ,mismatch))
      ("focus" . "binding")))
  (check-equal? "### $v `i64 | f64`\n\nSet at line 4.\n\n```ion\n(pick)\n```\n\nFits `x`, which takes `i64`.\n\n"
                (describe-markdown (binding "i64" "" #f)))
  (check-equal? "### $v `i64 | f64`\n\nSet at line 4.\n\n```ion\n(pick)\n```\n\n`x` takes `i64`; of `i64 | f64` only `i64` fits, `f64` does not.\n\n"
                (describe-markdown (binding "i64" "f64" #f)))
  (check-equal? "### $v `i64 | f64`\n\nSet at line 4.\n\n```ion\n(pick)\n```\n\n`x` takes `i64`; `i64 | f64` does not fit.\n\n"
                (describe-markdown (binding "" "i64 | f64" #t))))

(test "a command's grant, optional and repeated arguments, a schema type in its argument's row, its result schema, other record schemas and its errors"
  (check-equal?
    (string-append
      "### keys make\n\n"
      "`keys make` `[kind:utf8 = plain]` `[extra:map]` `parts…` `seed:$seed` → `$key`\n\n"
      "Makes a key.\n\n"
      "| Argument | Type | Description |\n| --- | --- | --- |\n"
      "| kind | utf8 = plain |  |\n| extra | map, optional |  |\n| parts | any… |  |\n| seed | \\[i64\\] |  |\n\n"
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
    "### when\n\n`when` `test:bool` **`arm`** \\[ `otherwise` **`arm`** \\] → `any`\n\nRuns arm.\n\n| Argument | Type | Description |\n| --- | --- | --- |\n| test | bool |  |\n| **arm** | any |  |\n\n"
    (describe-markdown
      `(("command" ("path" . "when") ("doc" . "Runs arm.") ("grant" . "")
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
  (check-equal? "### \\#box\n\nType `box` of `geo`.\n\nA box.\n\n"
                (describe-markdown '(("token" ("text" . "#box") ("kind" . "Tag")) ("type" ("name" . "box") ("tag" . "#box") ("package" . "geo") ("doc" . "A box.")) ("focus" . "type"))))
  (check-equal?
    (string-append
      "### geo\n\nShapes.\n\n| Command | Summary |\n| --- | --- |\n| `geo area` | The area. |\n\n"
      "#### geo box\n\nBoxes.\n\n| Command | Summary |\n| --- | --- |\n| `geo box grow` | Grows a box. |\n\n")
    (describe-markdown
      '(("package" ("path" . "geo") ("doc" . "Shapes.") ("commands" . #((("name" . "area") ("summary" . "The area."))))
                   ("packages" . #((("path" . "geo box") ("summary" . "Boxes.") ("commands" . #((("name" . "grow") ("summary" . "Grows a box.")))))))))))
  (check-equal? "" (describe-markdown '(("token" ("text" . "double") ("kind" . "Word")) ("focus" . "none")))))

(test "Markdown reads what it writes: a bar in code or in a table cell is text"
  (let ([blocks (markdown:blocks (describe-markdown
                                   '(("binding" ("name" . "v") ("line" . 0) ("value" . "1") ("parameter" . #t) ("type" . "a | b") ("argument" . "")
                                                ("schema" ("name" . "v") ("doc" . "") ("closed" . #t) ("fields" . #((("name" . "k") ("type" . "x | y")))))))))])
    (check-equal? '(rich-text:heading ((key . 0) (level . 3)) "$v " (rich-text:code () "a | b") "\n") (car blocks))
    (check-equal? '(rich-text:paragraph ((key . 1)) "Parameter at line 1.\n") (cadr blocks))
    (check-equal? '(rich-text:table-row ((key . 1)) (rich-text:table-cell ((key . 0)) (rich-text:code () "k") "\n")
                                        (rich-text:table-cell ((key . 1)) "x | y\n"))
                  (cadddr (list-ref blocks 4)))))

(define (command . fields)
  (describe-markdown `(("command" ("path" . "geo draw") ("doc" . ,(cdr (assoc "doc" fields))) ("grant" . "") ("signatures" . #()) ("schemas" . #())
                                  ("argument" . "") ("reasons" . ,(cdr (assoc "reasons" (append fields '(("reasons" . #()))))))))))

(define (kinds markdown) (map (lambda (b) (if (pair? b) (car b) b)) (markdown:blocks markdown)))

(test "code that holds backquotes stays whole: its fence, and the marks around it, are longer than any run in it"
  (check-equal? "### geo draw\n\n#### Example\n\n````ion\ndraw\n```\n**not bold**\n````\n\n" (command '("doc" . "example: draw\n  ```\n  **not bold**")))
  (check-equal? '(rich-text:heading rich-text:heading rich-text:code-block) (kinds (command '("doc" . "example: draw\n  ```\n  **not bold**"))))
  (check-equal? "### geo draw\n\nSee ``` a``b ```, `` ` ``.\n\n" (command '("doc" . "see: a``b\nsee: `"))))

(test "a line break in a table's cell is a space"
  (check-equal? "### geo\n\n| Command | Summary |\n| --- | --- |\n| `geo a b` | One. Two. |\n\n"
    (describe-markdown '(("package" ("path" . "geo") ("doc" . "") ("commands" . #((("name" . "a\nb") ("summary" . "One.\nTwo.")))) ("packages" . #()))))))

(test "what the server leaves out leaves no empty code"
  (define (empty-code? s)
    (let loop ([i 0]) (and (< (+ i 1) (string-length s)) (or (string=? "``" (substring s i (+ i 2))) (loop (+ i 1))))))
  (check-equal? "### \\#box\n\nType `box`.\n\n" (describe-markdown '(("type" ("name" . "box") ("tag" . "#box")))))
  (check-equal? "### \\#box\n\n" (describe-markdown '(("type" ("tag" . "#box")))))
  (check-equal? "### $v\n\n`i64` does not fit `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("argument" . "x") ("outside" . "i64")))))
  (check-equal? "### $v `i64`\n\nFits `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("type" . "i64") ("argument" . "x")))))
  (check-equal? "### $v\n\nDoes not fit `x`.\n\n" (describe-markdown '(("binding" ("name" . "v") ("argument" . "x") ("mismatch" . #t)))))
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
