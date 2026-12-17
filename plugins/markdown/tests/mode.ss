(import (tuna) (test) (test-user) (modes) (text) (markdown) (languages) (auto-mode) (buffers) (layout) (views) (files)
        (lsp) (comment) (tables) (hooks) (echo-area))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (show-markdown! text)
  (test-user:show! text)
  (modes:set-major-mode markdown:mode (views:buffer (layout:selected-view))))

(test "markdown:mode derives from text:mode, with the keymap markdown:keymap, the hook markdown:mode-hook and the lighter Markdown"
  (check-equal? '(markdown:mode text:mode) (modes:ancestry markdown:mode))
  (check (eq? markdown:keymap (tables:ref modes:keymaps markdown:mode #f)))
  (check (eq? markdown:mode-hook (tables:ref modes:hooks markdown:mode #f)))
  (check-equal? "Markdown" (modes:lighter markdown:mode)))

(test "text:mode-hook runs before markdown:mode-hook"
  (let* ([calls '()] [text-entry (lambda () (set! calls (cons 'text calls)))]
         [markdown-entry (lambda () (set! calls (cons 'markdown calls)))])
    (hooks:add! text:mode-hook text-entry)
    (hooks:add! markdown:mode-hook markdown-entry)
    (modes:set-major-mode markdown:mode (buffers:make (buffers:free-name "order.md") "x\n"))
    (check-equal? '(text markdown) (reverse calls))
    (hooks:remove! text:mode-hook text-entry)
    (hooks:remove! markdown:mode-hook markdown-entry)))

(test "the markdown language is the mode's, and markdown-mode's file names choose it, in any case"
  (check-equal? "markdown" (languages:of markdown:mode))
  (let ([b (buffers:make (buffers:free-name "names") "")])
    (check-equal? '(markdown:mode markdown:mode markdown:mode markdown:mode markdown:mode markdown:mode markdown:mode markdown:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/a/x.md" "/a/x.markdown" "/a/x.mkd" "/a/x.mdown" "/a/x.mkdn" "/a/x.mdwn" "/a/x.mdx" "/a/README.MD")))))

(test "visiting a .md file turns on markdown:mode"
  (call-with-output-file (home-file "visit.md") (lambda (p) (put-string p "# Title\n")) 'replace)
  (check-equal? 'markdown:mode (modes:major-mode (files:visit (home-file "visit.md")))))

(test "M-; on an empty line writes an HTML comment, and after text starts one a space after it, as markdown-mode's comment-column 0"
  (show-markdown! "|")
  (test-user:press! "M-;")
  (check-equal? "<!-- | -->" (test-user:text))
  (show-markdown! "text|")
  (test-user:press! "M-;")
  (check-equal? "text <!--" (substring (test-user:text) 0 9)))

(test "an apostrophe is no part of a word, as in markdown-mode's syntax table"
  (show-markdown! "|don't stop")
  (test-user:press! "M-f")
  (check-equal? "don|'t stop" (test-user:text)))

(test "a tab is four columns wide, as markdown-mode sets tab-width"
  (show-markdown! "|x")
  (check-equal? 4 (buffers:with-buffer (views:buffer (layout:selected-view)) (views:tab-width))))

(test "the language's servers are lsp's, marksman first"
  (check-equal? (list (list lsp:marksman lsp:vscode-markdown-language-server))
                (tables:ref lsp:language-servers (languages:of markdown:mode) #f)))
