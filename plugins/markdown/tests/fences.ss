#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (modes) (options) (tables) (languages) (views) (layout)
        (echo-area) (syntax-highlighting) (markdown) (chez-scheme) (chez-scheme-test scheme-buffers)
        (markdown-test source) (markdown-test commands) (syntax-highlighting-test embedding))

;; Which blocks markdown-mode colours as their language comes from
;; markdown-mode 1f72cef with markdown-fontify-code-blocks-natively set,
;; by font-lock-ensure in emacs --batch: python, Python, {.python},
;; ~~~ python and a fence in a list item are; a fence with no language,
;; an indented block, a fence in a block quote and an unclosed fence are
;; not. Tuna reads Scheme for Python here, since chez-scheme needs no
;; grammar.

(define code "(car x) ; c\n")

(define (text-of b) (document:text (buffers:document b)))

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (faces-at b offset)
  (let* ([p (position b offset)]
         [span (find (lambda (s) (and (<= (car s) p) (< p (cadr s))))
                     (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length (buffers:document b))))])
    (if span
        (let ([f (cdr (assq 'face (caddr span)))]) (if (symbol? f) (list f) f))
        '())))

(define (index-of text part)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) #f]
      [(string=? part (substring text i (+ i (string-length part)))) i]
      [else (loop (+ i 1))])))

(define scheme-own
  (let ([b (chez-scheme-test/scheme-buffers:scheme-buffer "own.ss" code)])
    (test-runner:wait-until (lambda () (equal? '(function.builtin) (faces-at b 1))))
    b))

(define (scheme-faces k) (append (faces-at scheme-own k) '(markdown.code-block)))

(define (coloured-as-scheme? b start prefix)
  (let loop ([k 0] [at start])
    (cond
      [(= k (string-length code)) #t]
      [(not (equal? (scheme-faces k) (faces-at b at))) #f]
      [(char=? (string-ref code k) #\newline) (loop (+ k 1) (+ at 1 prefix))]
      [else (loop (+ k 1) (+ at 1))])))

(define (block-becomes b text prefix)
  (let ([start (index-of (text-of b) text)])
    (test-runner:wait-until (lambda () (coloured-as-scheme? b start prefix))
      (lambda () (map (lambda (k) (faces-at b (+ start k))) (iota (string-length text)))))))

(define (markdown name text . options)
  (let ([b (markdown-test/source:markdown-buffer name text)])
    (for-each (lambda (o) (buffers:with-buffer b (options:set-local! (car o) (cdr o)))) options)
    b))

(define (all-faces b) (map (lambda (k) (faces-at b k)) (iota (string-length (text-of b)))))

(define (settled-faces b)
  (markdown-test/source:settled b)
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (all-faces b))

(test "a fenced block naming its language, written as markdown-mode reads it, is coloured as that language"
  (for-each
    (lambda (opener)
      (let ([b (markdown "named.md" (string-append "Intro\n\n" opener "\n" code (substring opener 0 3) "\n"))])
        (block-becomes b code 0)
        (check-equal? '(markdown.markup markup.raw.block) (faces-at b 7))))
    '("```scheme" "```Scheme" "```{.scheme}" "~~~ scheme" "``` scheme extra")))

(define (faces-off text part)
  (let ([off (markdown "off.md" text (cons markdown:fontify-code-blocks-natively #f))])
    (settled-faces off)
    (map (lambda (k) (faces-at off (+ (index-of text part) k))) (iota (string-length part)))))

(test "a block in a list item reads its code without the item's indentation, which keeps the host's faces"
  (let* ([text (string-append "1. item\n\n   ```scheme\n   " code "   ```\n")] [b (markdown "item.md" text)])
    (block-becomes b code 3)
    (check-equal? (list-head (faces-off text "   (") 3) (map (lambda (k) (faces-at b (+ (index-of text "   (") k))) (iota 3)))))

;; md4c reads a fence inside a block quote, as CommonMark does, where
;; markdown-mode reads its backquotes as inline code.
(test "a block in a block quote reads its code without the > markers"
  (let* ([text (string-append "> ```scheme\n> " code "> ```\n")] [b (markdown "quoted.md" text)])
    (block-becomes b code 2)
    (check-equal? (list-head (faces-off text "> (") 2) (map (lambda (k) (faces-at b (+ (index-of text "> (") k))) (iota 2)))))

;; markdown-mode gives a block whose language it cannot find no colour;
;; Tuna keeps such a block in the code face, as with the option off.
(test "a block with an unknown language, no language, indented, or with no closing fence, is coloured as with the option off"
  (for-each
    (lambda (text)
      (let ([on (markdown "on.md" text)]
            [off (markdown "off.md" text (cons markdown:fontify-code-blocks-natively #f))])
        (check-equal? (settled-faces off) (settled-faces on))))
    (list (string-append "```nosuch\n" code "```\n") (string-append "```\n" code "```\n")
          (string-append "Para\n\n    " code) (string-append "```scheme\n" code))))

(test "with the option off, a block naming a known language keeps the code face"
  (let ([b (markdown "off.md" (string-append "```scheme\n" code "```\n") (cons markdown:fontify-code-blocks-natively #f))])
    (settled-faces b)
    (check-equal? '(markup.raw.block) (faces-at b (index-of (text-of b) "car")))))

(test "a block naming no language is coloured as the default language, when one is set"
  (let ([b (markdown "default.md" (string-append "```\n" code "```\n")
                     (cons markdown:fontify-code-block-default-language "scheme"))])
    (block-becomes b code 0)))

(test "C-c C-x C-f switches colouring blocks as their language; a prefix turns it on when positive and off otherwise"
  (let ([b (markdown-test/commands:show! (string-append "```scheme\n" code "```\n|"))])
    (block-becomes b code 0)
    (test-user:press! "C-c C-x C-f")
    (check-equal? #f (markdown:fontify-code-blocks-natively))
    (check-equal? "Code blocks not coloured as their language" (echo-area:current-message))
    (test-runner:wait-until (lambda () (equal? '(markup.raw.block) (faces-at b (index-of (text-of b) "car")))))
    (test-user:press! "C-u")
    (test-user:press! "C-c C-x C-f")
    (check-equal? #t (markdown:fontify-code-blocks-natively))
    (block-becomes b code 0)
    (test-user:press! "C-u")
    (test-user:press! "-")
    (test-user:press! "C-c C-x C-f")
    (check-equal? #f (markdown:fontify-code-blocks-natively))
    (test-user:press! "C-c C-x C-f")
    (check-equal? #t (markdown:fontify-code-blocks-natively))
    (check-equal? "Code blocks coloured as their language" (echo-area:current-message))))

(test "RET in a list item's block keeps its colours while the block is read again"
  (let* ([b (markdown-test/commands:show! (string-append "1. item\n\n   ```scheme\n   (car x)| ; c\n   ```\n"))]
         [car-at (lambda () (+ 1 (index-of (text-of b) "car")))]
         [lost #f]
         [watch (lambda (set layer start end spans . version)
                  (let ([result (apply set layer start end spans version)])
                    (when (and (eq? layer (buffers:layer b syntax-highlighting:faces))
                               (member 'markup.raw.block (faces-at b (car-at))))
                      (set! lost #t))
                    result))])
    (test-runner:wait-until (lambda () (equal? '(function.builtin markdown.code-block) (faces-at b (car-at))))
      (lambda () (parameterize ([print-length #f] [print-level #f]) (format "~s" (list (text-of b) (all-faces b))))))
    (advice-add! buffers:set-spans! watch)
    (test-user:press! "RET")
    (test-user:type! "(cdr y)")
    (test-runner:wait-until
      (lambda () (equal? '(function.builtin markdown.code-block) (faces-at b (+ 1 (index-of (text-of b) "cdr")))))
      (lambda () (parameterize ([print-length #f] [print-level #f]) (format "~s" (list (text-of b) (all-faces b))))))
    (advice-remove! buffers:set-spans! watch)
    (check-equal? "1. item\n\n   ```scheme\n   (car x)\n   (cdr y); c\n   ```\n" (text-of b))
    (check-equal? #f lost)
    (check-equal? (list-head (faces-off (text-of b) "   (cdr") 3)
                  (map (lambda (k) (faces-at b (+ (index-of (text-of b) "   (cdr") k))) (iota 3)))))

(test "typing a block key by key, then undoing to empty, colours as a fresh buffer of each text does"
  (let ([b (markdown-test/commands:show! "|")] [typed (string-append "```scheme\n" code "```\n")])
    ;; A fresh buffer's names come after its guest's data returns, so
    ;; both buffers are read until they agree and stay so for a while.
    (define (as-fresh ready?)
      (let ([fresh (markdown "fresh.md" (text-of b))] [last #f] [since #f])
        (test-runner:wait-until
          (lambda ()
            (let ([now (list (all-faces fresh) (all-faces b))])
              (unless (equal? now last)
                (set! last now)
                (set! since (current-time 'time-monotonic)))
              (and (equal? (car now) (cadr now)) (ready? (car now))
                   (time>? (current-time 'time-monotonic) (add-duration since (make-time 'time-duration 500000000 0))))))
          (lambda () (parameterize ([print-length #f] [print-level #f]) (format "~s" (list (text-of b) last)))))
        (buffers:kill! fresh)
        (car last)))
    ;; The third backquote would ask for a language and write the block
    ;; itself, where this types every character of it.
    (buffers:with-buffer b (options:set-local! markdown:gfm-use-electric-backquote #f))
    (string-for-each (lambda (c) (if (char=? c #\newline) (test-user:press! "RET") (test-user:type! (string c)))) typed)
    (check-equal? typed (text-of b))
    (as-fresh (lambda (faces) (member '(function.builtin markdown.code-block) faces)))
    (let loop ([left 100])
      (unless (or (string=? "" (text-of b)) (= left 0))
        (test-user:press! "C-/")
        (as-fresh (lambda (faces) #t))
        (loop (- left 1))))
    (check-equal? "" (text-of b))))

(define echo-mode syntax-highlighting-test/embedding:echo)

(languages:define-language "yaml" (mode echo-mode))
(languages:define-language "toml" (mode echo-mode))

(test "front matter is coloured as YAML between --- lines and as TOML between +++ lines"
  (for-each
    (lambda (delimiter)
      (let ([b (markdown "front.md" (string-append delimiter "\ntitle: x\n" delimiter "\n\n# Head\n"))])
        (test-runner:wait-until (lambda () (equal? '(number) (faces-at b 4))))
        (check-equal? '(number) (faces-at b 11))
        (check-equal? '(markdown.markup) (faces-at b 0))))
    '("---" "+++")))

(test "front matter is read per line, as markdown-mode does, with its option off, and is Markdown with markdown:front-matter off"
  (let* ([text "---\ntitle: x\n---\n\n# Head\n"]
         [natively-off (markdown "front-off.md" text (cons markdown:fontify-front-matter-natively #f))]
         [none (markdown "front-none.md" text (cons markdown:front-matter #f))])
    (settled-faces natively-off)
    (check-equal? '(variable) (faces-at natively-off 4))
    (settled-faces none)
    (check (not (member 'number (apply append (all-faces none)))))))

(test "a block in a file with CRLF line ends is coloured as its language"
  (let ([b (markdown "crlf.md" "Intro\r\n\r\n```scheme\r\n(car x) ; c\r\n```\r\n")])
    (test-runner:wait-until (lambda () (equal? '(function.builtin markdown.code-block) (faces-at b (index-of (text-of b) "car")))))
    (check-equal? '(comment markdown.code-block) (faces-at b (index-of (text-of b) "; c")))))
