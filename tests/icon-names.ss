#!tuna
(import (tuna) (test) (test-runner) (haml) (tables) (icons) (codicons) (lucide) (material-icons))

(define (sources folder)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)])
             (cond
               [(file-directory? path) (sources path)]
               [(string=? (path-extension path) "sls") (list path)]
               [else '()])))
         (directory-list folder))))

(define (forms-of path)
  (call-with-input-file path
    (lambda (p)
      (when (eqv? (peek-char p) #\#)
        (get-line p))
      (let loop ([forms '()])
        (let ([form (read p)])
          (if (eof-object? form) (reverse forms) (loop (cons form forms))))))))

(define plugin-forms
  (apply append
    (map (lambda (plugin)
           (let ([src (format "~a/~a/src" (test-runner:plugins-folder) plugin)])
             (if (file-directory? src) (apply append (map forms-of (sources src))) '())))
         (directory-list (test-runner:plugins-folder)))))

(define example-forms (forms-of (string-append (path-parent (test-runner:plugins-folder)) "/init.example.ss")))

;; A name that reaches icons:icon through a variable is not found in the
;; sources. outline-list tests the icons of outline's kinds.
(define computed
  '(arrow-small-down arrow-small-up check chevron-left chevron-right close cloud-upload debug-pause
    file floats folder list-tree menu play region repo-pull repo-push sort-precedence split-horizontal split-vertical sync tabs target))

(define (quoted x) (and (pair? x) (eq? (car x) 'quote) (pair? (cdr x)) (symbol? (cadr x)) (cadr x)))

(define (names-in forms)
  (let loop ([x forms] [names '()])
    (if (pair? x)
        (let* ([next (and (pair? (cdr x)) (cdr x))]
               [name (cond
                       [(memq (car x) '(icons:icon layout-tabs:icon icon)) (and next (quoted (car next)))]
                       [(eq? (car x) 'sidebar:add!) (and next (pair? (cdr next)) (quoted (cadr next)))]
                       [else #f])])
          (loop (cdr x) (loop (car x) (if name (cons name names) names))))
        names)))

(define asked-for (append computed (names-in plugin-forms) (names-in example-forms)))

(define (undrawn-by set)
  (tables:set! icons:ranks set 1)
  (let ([undrawn (filter (lambda (name)
                           (let ([h (icons:icon name)])
                             (not (and (html? h) (equal? (symbol->string set) (cadr (assq 'data-icon-set (cdadr (cadr (html->sxml h))))))))))
                         asked-for)])
    (tables:remove! icons:ranks set)
    undrawn))

(test "either set of interface icons alone draws every name the plugins and the example configuration ask for"
  (check (for-all (lambda (name) (memq name asked-for)) '(close robot add chevron-down source-control)))
  (check-equal? '(() ()) (map undrawn-by (list codicons:codicons lucide:lucide))))

(define languages
  (map (lambda (form) (string->symbol (cadr form)))
       (filter (lambda (form) (and (pair? form) (eq? (car form) 'languages:define-language))) plugin-forms)))

(test "every language a plugin defines has a picture, but for those the theme has none for"
  (check (memq 'shellscript languages))
  (check-equal? '("d2" "dingo" "djot" "dotenv" "dust" "emacs-lisp" "gitattributes" "gitignore" "go.mod" "go.work" "ion" "kdl" "org"
                  "ron" "scribble" "terraform-vars")
                (sort string<? (map symbol->string (remp icons:has-file-icon? languages)))))
